# detect the archive type from the file's contents, falling back to the
# file extension when the path is not a readable file (e.g. a directory,
# or a file which hasn't been downloaded yet) or the contents aren't
# recognized. repositories don't always name binaries by their contents:
# a ZIP binary may be served as '.tar.xz' and vice versa, as with Windows
# custom binary types (#2422), and new extensions appear as repositories
# adopt new compressions. R-devel (r90464) sniffs its custom binaries the
# same way.
#
# https://github.com/rstudio/renv/issues/2424
renv_archive_type <- function(archive) {

  type <- renv_archive_type_sniff(archive)
  if (!is.null(type))
    return(type)

  ext <- fileext(archive)

  # both R's internal tar and system tar detect the compression used
  # (gzip, bzip2, xz, zstd, or none) from the archive contents, so any
  # tarball can be handled uniformly here
  if (ext %in% c(".tar", ".tgz") || startsWith(ext, ".tar."))
    return("tar")
  else if (ext %in% c(".zip"))
    return("zip")
  else
    return("unknown")

}

renv_archive_type_sniff <- function(archive) {

  info <- renv_file_info(archive)
  if (!identical(info$isdir, FALSE))
    return(NULL)

  # gzfile() detects gzip, bzip2, xz and (when R was built with it) zstd
  # compression from the file's own magic bytes and decompresses on the fly;
  # anything else, including uncompressed data, is read as-is. see ?connections.
  # a compressed stream isn't necessarily a tarball -- PACKAGES.gz and .rds
  # files are gzip or xz streams too, and R's internal tar errors when asked
  # to list them (#2428) -- so look for the tar magic in the decompressed data
  con <- catch(suppressWarnings(gzfile(archive, open = "rb")))
  if (inherits(con, "error"))
    return(NULL)
  defer(close(con))

  # 'ustar' sits at offset 257 in a tar header
  bytes <- catch(suppressWarnings(readBin(con, what = "raw", n = 262L)))
  if (!is.raw(bytes))
    return(NULL)

  # a ZIP archive starts with 'PK' and two bytes saying what follows: a
  # local file header (03 04), the end of an empty archive (05 06), or
  # the marker of a spanned archive (07 08). 'PK' alone isn't enough, as
  # a tarball starts with the name of its first entry (#2604)
  signatures <- c("504b0304", "504b0506", "504b0708")
  if (length(bytes) >= 4L && paste(bytes[1:4], collapse = "") %in% signatures)
    return("zip")

  if (length(bytes) >= 262L && identical(bytes[258:262], charToRaw("ustar")))
    return("tar")

  NULL

}

# report whether one of the first 'limit' entries of a tarball has a name
# matching 'pattern', by reading its headers in this process. that saves
# starting tar, which is most of the time tar takes to list a small archive;
# but reading headers in R is slower than tar past a few hundred entries. so,
# NULL is returned for an archive with more entries than 'limit', as for one
# that can't be read this way, for the caller to list it with tar instead
renv_archive_tar_contains <- function(archive, pattern, limit = 100L) {

  # gzfile() reads tarballs compressed with gzip, bzip2, xz and (when R was
  # built with it) zstd, and uncompressed ones; see ?connections. without zstd
  # support, a zstd archive is read as it is, and fails the header checksum
  con <- gzfile(archive, open = "rb")
  defer(close(con))

  # a name too long for an entry's header, given by the entry before it
  longname <- NULL

  for (i in seq_len(limit)) {

    # an archive ends with blocks of zeroes; without them, it was cut short
    header <- readBin(con, what = "raw", n = 512L)
    if (length(header) == 512L && all(header == 0L))
      return(FALSE)

    if (length(header) < 512L || !renv_archive_tar_header_valid(header))
      return(NULL)

    size <- renv_archive_tar_header_octal(header[125:136])
    if (is.null(size))
      return(NULL)

    # an entry's contents fill whole blocks
    remaining <- 512 * ceiling(size / 512)

    # a GNU long name, or a pax header, describes the entry that follows it
    type <- rawToChar(header[157L])
    if (type %in% c("L", "x")) {
      data <- readBin(con, what = "raw", n = remaining)
      if (length(data) < remaining)
        return(NULL)
      longname <- renv_archive_tar_longname(type, data[seq_len(size)]) %||% longname
      next
    }

    # as do pax global headers and GNU long link names, which hold no name
    if (!type %in% c("g", "K")) {
      name <- longname %||% renv_archive_tar_header_name(header)
      longname <- NULL
      if (grepl(pattern, name, useBytes = TRUE))
        return(TRUE)
    }

    # no entry is read after this one, so neither are its contents
    if (i == limit)
      break

    while (remaining > 0) {
      n <- length(readBin(con, what = "raw", n = min(remaining, 1048576)))
      if (n == 0L)
        return(NULL)
      remaining <- remaining - n
    }

  }

  NULL

}

# the name given by a GNU long-name entry, or the path in a pax header's
# "<length> <key>=<value>" records; NULL for a pax header without one
renv_archive_tar_longname <- function(type, data) {

  if (identical(type, "L"))
    return(renv_archive_tar_header_string(data))

  text <- rawToChar(data[data != 0L])
  records <- strsplit(text, "\n", fixed = TRUE, useBytes = TRUE)[[1L]]
  paths <- grep("^[0-9]+ path=", records, value = TRUE, useBytes = TRUE)
  if (length(paths) == 0L)
    return(NULL)

  sub("^[0-9]+ path=", "", paths[[length(paths)]], useBytes = TRUE)

}

renv_archive_tar_header_valid <- function(header) {

  stored <- renv_archive_tar_header_octal(header[149:156])
  if (is.null(stored))
    return(FALSE)

  # the checksum sums the header's bytes, counting its own field as spaces;
  # some old writers summed them as signed bytes
  bytes <- as.integer(header[-(149:156)])
  unsigned <- sum(bytes) + 8L * 32L
  signed <- unsigned - 256L * sum(bytes > 127L)
  stored %in% c(unsigned, signed)

}

renv_archive_tar_header_name <- function(header) {

  name <- renv_archive_tar_header_string(header[1:100])

  # a POSIX header holds the start of a longer name in its prefix field;
  # GNU headers use those bytes for other things
  magic <- c(charToRaw("ustar"), as.raw(0L))
  if (!identical(header[258:263], magic))
    return(name)

  prefix <- renv_archive_tar_header_string(header[346:500])
  if (!nzchar(prefix))
    return(name)

  paste(prefix, name, sep = "/")

}

# numeric fields hold octal digits, padded with spaces and NULs. GNU tar
# writes values too large for that in binary, which strtoi() rejects
renv_archive_tar_header_octal <- function(bytes) {

  digits <- bytes[bytes != as.raw(0x00) & bytes != as.raw(0x20)]
  value <- strtoi(rawToChar(digits), base = 8L)
  if (is.na(value))
    return(NULL)

  value

}

# a string field ends at its first NUL, or fills the field
renv_archive_tar_header_string <- function(bytes) {
  end <- match(as.raw(0L), bytes, nomatch = length(bytes) + 1L)
  rawToChar(bytes[seq_len(end - 1L)])
}

renv_archive_list <- function(archive) {
  suppressWarnings(renv_archive_list_impl(archive))
}

renv_archive_list_impl <- function(archive) {

  switch(
    renv_archive_type(archive),
    tar = untar(archive, list = TRUE),
    zip = unzip(archive, list = TRUE)[["Name"]],
    stopf("don't know how to list files in archive '%s'", basename(archive))
  )

}

renv_archive_decompress <- function(archive, files = NULL, exdir = ".", ...) {

  switch(
    renv_archive_type(archive),
    tar = renv_archive_decompress_tar(archive, files = files, exdir = exdir, ...),
    zip = renv_archive_decompress_zip(archive, files = files, exdir = exdir, ...),
    stopf("don't know how to decompress archive '%s'", basename(archive))
  )

}

renv_archive_decompress_tar <- function(archive, files = NULL, exdir = ".", ...) {

  # if an appropriate system tar is available, use it
  tar <- renv_tar_exe()
  if (nzchar(tar))
    return(renv_tar_decompress(tar, archive = archive, files = files, exdir = exdir, ...))

  # when using internal TAR, we want to suppress warnings
  # (otherwise we get noise about global PAX headers)
  suppressWarnings(untar(archive, files = files, exdir = exdir, tar = "internal", ...))
  return(TRUE)

}

renv_archive_decompress_zip <- function(archive, files = NULL, exdir = ".", ...) {

  # the default unzip tool will give warnings rather than
  # errors if R was unable to extract from a zip archive
  status <- tryCatch(
    unzip(archive, files = files, exdir = exdir, ...),
    condition = identity
  )

  if (inherits(status, "condition")) {
    fmt <- "failed to decompress '%s' [%s]"
    stopf(fmt, basename(archive), conditionMessage(status))
  }

  TRUE

}

renv_archive_find <- function(archive, pattern) {
  files <- renv_archive_list(archive)
  grep(pattern, files, value = TRUE)
}

renv_archive_read <- function(archive, file) {

  type <- renv_archive_type(archive)
  case(
    type == "tar" ~ renv_archive_read_tar(archive, file),
    type == "zip" ~ renv_archive_read_zip(archive, file),
    ~ stopf("don't know how to read file from archive %s", renv_path_pretty(archive))
  )

}

renv_archive_read_tar <- function(archive, file) {

  # if an appropriate tar is available, use it
  tar <- renv_tar_exe()
  if (nzchar(tar)) {
    args <- c("xf", renv_shell_path(archive), "-O", renv_shell_path(file))
    return(renv_system_exec(tar, args, action = "reading file from archive"))
  }

  # create extraction directory
  exdir <- renv_scope_tempfile("renv-archive-")
  ensure_directory(exdir)

  # unpack the requested file
  suppressWarnings(untar(archive, files = file, exdir = exdir, tar = "internal"))

  # and read it
  archive <- file.path(exdir, file)
  readLines(archive, warn = FALSE)

}

renv_archive_read_zip <- function(archive, file) {
  renv_scope_tempdir()
  conn <- unz(archive, file, encoding = "native.enc")
  defer(close(conn))
  readLines(conn, warn = FALSE)
}

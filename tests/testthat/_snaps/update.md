# update() waits for binaries of the types a project names

    Code
      . <- update(check = TRUE)
    Output
      - Querying repositories for available source packages ... Done!
      - Querying repositories for available <type> packages ... Done!
      - Checking for updated packages ... Done!
      The following package(s) have updates whose binaries are not yet available:
      - tahini [1.0.0 -> 2.0.0]: <type>
      These updates are held back by the 'update.binary.types' project setting.
      Use `renv::install()` to install them anyway.
      
      - No other updates are available.


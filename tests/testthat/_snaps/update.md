# update() waits for binaries of the types a project names

    Code
      . <- update(check = TRUE)
    Output
      - Querying repositories for available source packages ... Done!
      - Querying repositories for available <type> packages ... Done!
      - Checking for updated packages ... Done!
      The following package(s) have updates that are waiting for binaries:
      - baba [1.0.0 -> 2.0.0]: requires tahini (>= 2.0.0)
      - fattoush [1.0.0 -> 2.0.0]: requires baba (>= 2.0.0)
      - tahini [1.0.0 -> 2.0.0]: <type>
      These updates are held back by the 'update.filter' project setting.
      Use `renv::install(c("baba@2.0.0", "fattoush@2.0.0", "tahini@2.0.0"))` to install them anyway.
      
      - No other updates are available.


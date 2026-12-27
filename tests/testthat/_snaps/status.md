# reports if status not possible

    Code
      . <- status()
    Output
      This project does not appear to be using renv.
      Use `renv::init()` to initialize the project.

---

    Code
      . <- status()
    Output
      This project does not contain a lockfile.
      Use `renv::snapshot()` to create a lockfile.

---

    Code
      . <- status()
    Output
      There are no packages installed in the project library.
      Use `renv::restore()` to install the packages defined in lockfile.

# reports when project is synchronised

    Code
      . <- status()
    Output
      No issues found -- the project is in a consistent state.

# reports installation problems with non-installed packages

    Code
      . <- status()
    Output
      The following package(s) are in an inconsistent state:
      
       package installed recorded used
       bread   n         n        y   
       egg     n         y        y   
       oatmeal n         y        ?   
      
      Use `renv::restore()` to install the packages recorded in the lockfile.
      Use `renv::install()` to install the packages not recorded in the lockfile,
      then `renv::snapshot()` to record them.
      
      See `?renv::status` for advice on resolving these issues.

# suggests restore() for missing packages recorded in the lockfile

    Code
      . <- status()
    Output
      The following package(s) are used in this project, but are not installed:
      - egg
      Use `renv::restore()` to install the packages recorded in the lockfile.
      
      See `?renv::status` for advice on resolving these issues.

# suggests install() for missing packages not in the lockfile

    Code
      . <- status()
    Output
      The following package(s) are used in this project, but are not installed:
      - egg
      Use `renv::install()` to install the packages not recorded in the lockfile,
      then `renv::snapshot()` to record them.
      
      See `?renv::status` for advice on resolving these issues.

# does not suggest restore() for a missing package that is not used

    Code
      . <- status()
    Output
      The following package(s) are in an inconsistent state:
      
       package installed recorded used
       egg     n         y        n   
      
      See `?renv::status` for advice on resolving these issues.

# reports synchronisation problems with installed packages

    Code
      . <- status()
    Output
      The following package(s) are in an inconsistent state:
      
       package installed recorded used
       bread   y         n        y   
       egg     y         y        n   
      
      See `?renv::status` for advice on resolving these issues.

# reports version differences

    Code
      . <- status()
    Output
      The following package(s) are out of sync [lockfile != library]:
      
      # CRAN ---
      - egg       downgrade [2.0.0 != 1.0.0]
      - oatmeal   upgrade   [0.9.0 != 1.0.0]
      
      See `?renv::status` for advice on resolving these issues.

# status() notifies user if R version does not match

    Code
      . <- status()
    Output
      The lockfile was generated with R 1.0.0, but you're using R <r-version>.
      
      See `?renv::status` for advice on resolving these issues.

# status() notifies user if packages are missing and inconsistent

    Code
      . <- status()
    Output
      The following package(s) are used in this project, but are not installed:
      - breakfast
      Use `renv::install()` to install the packages not recorded in the lockfile,
      then `renv::snapshot()` to record them.
      
      The following package(s) are out of sync [lockfile != library]:
      
      # CRAN ---
      - bread   downgrade [1.0.0 != 0.1.0]
      
      See `?renv::status` for advice on resolving these issues.

# status() version check can be disabled

    Code
      . <- renv::status()
    Output
      The lockfile was generated with R 1.0.0, but you're using R <r-version>.
      
      See `?renv::status` for advice on resolving these issues.

---

    Code
      . <- renv::status()
    Output
      No issues found -- the project is in a consistent state.


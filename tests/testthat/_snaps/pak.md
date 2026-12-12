# pak stays in the lockfile for a collaborator without pak enabled (#2625)

    Code
      . <- status()
    Output
      The following package(s) are used in this project, but are not installed:
      - pak
      Use `renv::restore()` to install the packages recorded in the lockfile.
      
      See `?renv::status` for advice on resolving these issues.


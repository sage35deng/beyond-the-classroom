# Keep renv's installed packages OUT of the project folder (it sits in OneDrive, which would try to sync
# thousands of package files). renv.lock in this folder still records the exact versions.
# This must run BEFORE renv/activate.R.
Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(
  Sys.getenv("LOCALAPPDATA", unset = path.expand("~/.local/share")), "renv", "project-libraries"
))
source("renv/activate.R")

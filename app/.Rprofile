# On Posit Connect (Cloud) the server installs the packages from manifest.json itself; switching to renv's
# project library there would hide them, so renv is only switched on everywhere else.
on_posit_connect <- nzchar(Sys.getenv("CONNECT_SERVER")) ||
  Sys.getenv("RSTUDIO_PRODUCT") == "CONNECT" || Sys.getenv("POSIT_PRODUCT") == "CONNECT"
if (!on_posit_connect) {
  # Keep renv's installed packages OUT of the project folder (it sits in OneDrive, which would try to sync
  # thousands of package files). renv.lock in this folder still records the exact versions.
  # This must run BEFORE renv/activate.R.
  Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(
    Sys.getenv("LOCALAPPDATA", unset = path.expand("~/.local/share")), "renv", "project-libraries"
  ))
  source("renv/activate.R")
}
rm(on_posit_connect)

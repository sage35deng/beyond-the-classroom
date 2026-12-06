# Entry point for Posit Connect Cloud (and for `shiny::runApp("app")`).
# Loads this folder as the btcexplorer package and starts the app in production mode.
pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE, quiet = TRUE)
options("golem.app.prod" = TRUE)
btcexplorer::run_app()

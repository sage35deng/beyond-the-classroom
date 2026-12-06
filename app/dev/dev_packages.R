# Development tools the project relies on. This file is never run by the app; it exists so that renv records
# these packages in renv.lock and every contributor (and CI) gets the same versions.
# Excluded from the deployed bundle by .rscignore, so they are not installed on Connect Cloud.
library(testthat)
library(shinytest2)
library(lintr)
library(styler)
library(rsconnect)
library(roxygen2)
library(pkgload)

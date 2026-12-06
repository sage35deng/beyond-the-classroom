#' Read the app settings
#'
#' Reads `inst/app-config.yml` (or another file, for tests) and checks it, so a typo in the settings
#' stops the app at start-up with a clear message instead of breaking a chart later.
#'
#' @param file Path to a settings file. Defaults to the app's own `app-config.yml`.
#' @param config Which section of the file to use (`"default"` or `"production"`).
#' @return A list of settings.
#' @noRd
load_app_config <- function(file = app_sys("app-config.yml"),
                            config = Sys.getenv("R_CONFIG_ACTIVE", "default")) {
  cfg <- config::get(file = file, config = config, use_parent = FALSE)
  validate_app_config(cfg)
  cfg
}

#' Check the app settings
#'
#' @param cfg A settings list as returned by `config::get()`.
#' @return `cfg`, invisibly. Stops with a message naming the first problem found.
#' @noRd
validate_app_config <- function(cfg) {
  need <- c("subjects", "default_subject", "variables", "default_variable", "rules", "theme", "layout")
  missing <- setdiff(need, names(cfg))
  if (length(missing) > 0) stop("app-config.yml is missing: ", paste(missing, collapse = ", "), call. = FALSE)

  subject_ids <- ids_of(cfg$subjects)
  if (!cfg$default_subject %in% subject_ids) {
    stop("default_subject '", cfg$default_subject, "' is not one of the subjects", call. = FALSE)
  }
  variable_ids <- ids_of(cfg$variables)
  if (!cfg$default_variable %in% variable_ids) {
    stop("default_variable '", cfg$default_variable, "' is not one of the variables", call. = FALSE)
  }
  if (!cfg$rules$peer$languages %in% c("same_as_a", "English", "French", "both")) {
    stop("rules$peer$languages must be same_as_a, English, French or both", call. = FALSE)
  }

  unknown <- setdiff(layout_module_names(cfg$layout), names(module_registry()))
  if (length(unknown) > 0) {
    stop("layout names modules that are not in R/registry.R: ", paste(unknown, collapse = ", "), call. = FALSE)
  }

  colours <- unlist(cfg$theme[setdiff(names(cfg$theme), "font")])
  bad <- colours[!grepl("^#[0-9A-Fa-f]{6}$", colours)]
  if (length(bad) > 0) stop("theme colours must be #RRGGBB: ", paste(names(bad), collapse = ", "), call. = FALSE)
  invisible(cfg)
}

#' Ids of a list of settings entries (subjects, variables)
#' @noRd
ids_of <- function(entries) vapply(entries, function(e) e$id, character(1))

#' Label for an id in a list of settings entries
#' @noRd
label_of <- function(entries, id) {
  hit <- Filter(function(e) identical(e$id, id), entries)
  if (length(hit) == 0) id else hit[[1]]$label
}

#' Every module name mentioned anywhere in the layout
#' @noRd
layout_module_names <- function(layout) unique(unlist(layout, use.names = FALSE))

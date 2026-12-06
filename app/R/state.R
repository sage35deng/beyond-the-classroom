#' App state: one shared object, changed only through the action functions below
#'
#' Every module receives the same `state` (a `reactiveValues`). Modules READ it freely but CHANGE it only by
#' calling an action (`select_region()`, `pin_school()`, ...), so there is one place to look when something
#' behaves unexpectedly and one place for rules such as "choosing B opens Compare".
#'
#' @param cfg App settings from `load_app_config()`.
#' @param years School-year ids available in the data (oldest first); the state starts on the latest.
#' @return A `shiny::reactiveValues`.
#' @noRd
new_app_state <- function(cfg, years = NULL) {
  do.call(shiny::reactiveValues, default_state(cfg, years))
}

#' The starting values of the app state (a plain list; also used for links and tests)
#' @noRd
default_state <- function(cfg, years = NULL) {
  list(
    tab = "explore",                       # "explore" | "compare"
    subject = cfg$default_subject,         # a subject id from app-config.yml
    year = if (length(years)) utils::tail(years, 1) else NULL,   # Explore: one year (latest by default)
    year_from = NULL,                      # Compare: start of the year range
    x_variable = cfg$default_variable,
    peer_languages = c("English", "French"), # replaced by A's language when A is pinned (rules$peer$languages)
    region_id = NULL,                      # Ontario -> region -> city
    place_id = NULL,
    school_a = NULL,
    school_b = NULL,
    profile_sort = "median",               # "median" | "need" | "resid" | "trend" (matches the first map view)
    map_measure = "median"                 # "median" | "need" | "resid"
  )
}

#' How far the user has drilled in: "ontario", "region" or "city"
#' @noRd
current_level <- function(state) {
  if (!is.null(state$place_id)) "city" else if (!is.null(state$region_id)) "region" else "ontario"
}

# ---- Actions ------------------------------------------------------------------------------------------------
# Each action takes the state first, validates its input against the settings, and changes only what it should.

#' @noRd
set_tab <- function(state, tab) {
  stopifnot(tab %in% c("explore", "compare"))
  state$tab <- tab
  invisible(state)
}

#' @noRd
set_subject <- function(state, subject, cfg) {
  stopifnot(subject %in% ids_of(cfg$subjects))
  state$subject <- subject
  invisible(state)
}

#' Explore uses one year; Compare uses a range (`from` -> `to`).
#' @noRd
set_years <- function(state, to, from = NULL) {
  state$year <- to
  state$year_from <- from
  invisible(state)
}

#' @noRd
set_x_variable <- function(state, variable, cfg) {
  stopifnot(variable %in% ids_of(cfg$variables))
  state$x_variable <- variable
  invisible(state)
}

#' Which languages count as peers. At least one must stay selected, so an empty choice is refused.
#' @return TRUE if the change was applied, FALSE if it was refused.
#' @noRd
set_peer_languages <- function(state, languages) {
  languages <- intersect(languages, c("English", "French"))
  if (length(languages) == 0) return(invisible(FALSE))
  state$peer_languages <- languages
  invisible(TRUE)
}

#' Drilling into a region clears any city chosen in another region.
#' @noRd
select_region <- function(state, region_id) {
  state$region_id <- region_id
  state$place_id <- NULL
  invisible(state)
}

#' @noRd
select_place <- function(state, place_id, region_id) {
  state$region_id <- region_id
  state$place_id <- place_id
  invisible(state)
}

#' Back up one level (city -> region -> Ontario).
#' @noRd
go_up <- function(state) {
  if (!is.null(state$place_id)) state$place_id <- NULL else state$region_id <- NULL
  invisible(state)
}

#' Pin school A. Its language becomes the default comparison language when the rule says `same_as_a`.
#' @param language A's language ("English" or "French"); known once data is loaded.
#' @noRd
pin_school <- function(state, school_id, language = NULL, cfg = NULL) {
  state$school_a <- school_id
  rule <- if (is.null(cfg)) "same_as_a" else cfg$rules$peer$languages
  state$peer_languages <- switch(rule,
    same_as_a = if (is.null(language)) state$peer_languages else language,
    both = c("English", "French"),
    rule
  )
  invisible(state)
}

#' Choosing B opens the Compare tab.
#' @noRd
pin_school_b <- function(state, school_id) {
  if (is.null(state$school_a)) stop("pin school A before choosing B", call. = FALSE)
  state$school_b <- school_id
  state$tab <- "compare"
  invisible(state)
}

#' @noRd
clear_schools <- function(state) {
  state$school_a <- NULL
  state$school_b <- NULL
  state$tab <- "explore"
  invisible(state)
}

#' @noRd
set_profile_sort <- function(state, sort) {
  stopifnot(sort %in% c("need", "resid", "median", "trend"))
  state$profile_sort <- sort
  invisible(state)
}

#' @noRd
set_map_measure <- function(state, measure) {
  stopifnot(measure %in% c("median", "need", "resid"))
  state$map_measure <- measure
  invisible(state)
}

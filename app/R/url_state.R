#' Links: write the state into the address bar and read it back
#'
#' Short keys keep links readable, e.g. `?s=g6_math&y=2023-2024&r=3&p=3525005&a=548172&lang=en`.
#' Values equal to the defaults are left out. Anything unknown or invalid in a link is ignored, so an old or
#' hand-edited link never crashes the app. Every change adds a browser-history entry, so Back and Forward
#' step through what the user did.
#' @noRd
URL_KEYS <- c(
  tab = "tab", subject = "s", year = "y", year_from = "yf", x_variable = "x", peer_languages = "lang",
  region_id = "r", place_id = "p", school_a = "a", school_b = "b", profile_sort = "sort", map_measure = "m"
)
LANG_CODES <- c(English = "en", French = "fr")

#' State (a plain list) -> query string such as "?s=g6_math&r=3" ("" when everything is at its default)
#' @param years Year ids in the data, so the default (latest) year is left out of links.
#' @noRd
state_to_query <- function(st, cfg, years = NULL) {
  defaults <- default_state(cfg, years)
  parts <- character(0)
  for (field in names(URL_KEYS)) {
    value <- st[[field]]
    # the comparison languages default to A's language once A is pinned, so with A they are always written out
    keep_lang <- field == "peer_languages" && !is.null(st$school_a)
    if (is.null(value) || (!keep_lang && identical(value, defaults[[field]]))) next
    if (field == "peer_languages") value <- paste(LANG_CODES[value], collapse = ",")
    parts <- c(parts, paste0(URL_KEYS[[field]], "=", utils::URLencode(as.character(value), reserved = TRUE)))
  }
  if (length(parts) == 0) "" else paste0("?", paste(parts, collapse = "&"))
}

#' Query string -> list of valid state fields (only the fields present and valid in the link)
#' @param data The loaded data (`load_app_data()`); when given, years, regions, places and schools in the link
#'   must exist in it. Without data only their format is checked.
#' @noRd
query_to_state <- function(query, cfg, data = NULL) {
  q <- shiny::parseQueryString(sub("^\\?", "", query %||% ""))
  known <- function(value, ids) is.null(data) || value %in% ids
  out <- list()
  for (field in names(URL_KEYS)) {
    value <- q[[URL_KEYS[[field]]]]
    if (is.null(value) || !nzchar(value)) next
    value <- utils::URLdecode(value)
    ok <- switch(field,
      tab = value %in% c("explore", "compare"),
      subject = value %in% ids_of(cfg$subjects),
      x_variable = value %in% ids_of(cfg$variables),
      profile_sort = value %in% c("need", "resid", "median", "trend"),
      map_measure = value %in% c("median", "need", "resid"),
      peer_languages = {
        value <- names(LANG_CODES)[LANG_CODES %in% strsplit(value, ",")[[1]]]
        length(value) > 0
      },
      year = , year_from = grepl("^\\d{4}-\\d{4}$", value) && known(value, data$years),
      region_id = known(value, data$regions$region_id),
      place_id = known(value, data$places$place_id),
      school_a = , school_b = known(value, data$schools$school_id),
      FALSE
    )
    if (isTRUE(ok)) out[[field]] <- value
  }
  # a city must sit inside the region in the link (fill the region in if it is missing)
  if (!is.null(out$place_id) && !is.null(data)) {
    out$region_id <- data$places$region_id[match(out$place_id, data$places$place_id)]
  }
  if (!is.null(out$school_b) && is.null(out$school_a)) out$school_b <- NULL
  # a link with A but no languages compares A with schools in its own language (rules$peer$languages)
  if (!is.null(out$school_a) && is.null(out$peer_languages) && !is.null(data) &&
        identical(cfg$rules$peer$languages, "same_as_a")) {
    lang <- data$schools$language[match(out$school_a, data$schools$school_id)]
    if (isTRUE(lang %in% names(LANG_CODES))) out$peer_languages <- lang
  }
  out
}

#' Apply a link to the state: fields in the link are set; fields missing from it go back to their defaults.
#' @noRd
apply_query <- function(state, query, cfg, data = NULL) {
  from_link <- query_to_state(query, cfg, data)
  defaults <- default_state(cfg, data$years)
  for (field in names(URL_KEYS)) {
    value <- if (!is.null(from_link[[field]])) from_link[[field]] else defaults[[field]]
    if (!identical(shiny::isolate(state[[field]]), value)) state[[field]] <- value
  }
  invisible(state)
}

#' "" and "?" both mean "no parameters".
#' @noRd
normalise_query <- function(q) {
  q <- sub("^\\?", "", q %||% "")
  if (nzchar(q)) paste0("?", q) else ""
}

#' Keep the address bar in step with the state.
#'
#' * At start-up a shared link is applied before anything is drawn.
#' * Each later change adds a history entry (the first one replaces the entry, so a cleaned-up link doesn't
#'   leave a duplicate behind).
#' * Back/Forward: a small script in app_ui reports the restored address as `input$url_popstate`.
#' @noRd
sync_state_with_url <- function(state, cfg, session = shiny::getDefaultReactiveDomain(), data = NULL) {
  last <- normalise_query(shiny::isolate(session$clientData$url_search))
  apply_query(state, last, cfg, data)
  first <- TRUE
  shiny::observe({
    q <- state_to_query(shiny::reactiveValuesToList(state), cfg, data$years)
    if (!identical(q, last)) {
      last <<- q
      shiny::updateQueryString(if (nzchar(q)) q else "?", mode = if (first) "replace" else "push",
                               session = session)
    }
    first <<- FALSE
  })
  shiny::observeEvent(session$input$url_popstate, {
    last <<- normalise_query(session$input$url_popstate)
    apply_query(state, last, cfg, data)
  })
}

`%||%` <- function(x, y) if (is.null(x)) y else x

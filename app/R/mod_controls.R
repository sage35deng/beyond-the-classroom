#' Controls bar (shared by both tabs): subject, year(s), x variable, comparison languages, location, search
#'
#' Not a layout module: the shell owns it (it sits under the navbar). It reads and changes state only through
#' the action functions in state.R.
#' @noRd
mod_controls_ui <- function(id, cfg) {
  ns <- shiny::NS(id)
  subjects <- stats::setNames(ids_of(cfg$subjects), vapply(cfg$subjects, function(s) s$label, ""))
  shiny::div(
    class = "btc-controls",
    shiny::div(class = "btc-ctl",
      shiny::tags$label(class = "btc-ctl-label", `for` = ns("subject"), "Grade 6 subject"),
      shinyWidgets::radioGroupButtons(ns("subject"), NULL, choices = subjects, selected = cfg$default_subject,
                                      size = "sm", status = "light")
    ),
    shiny::div(class = "btc-ctl btc-ctl-year", shiny::uiOutput(ns("year_ui"))),
    shiny::uiOutput(ns("x_ui"), class = "btc-ctl"),
    shiny::uiOutput(ns("lang_ui"), class = "btc-ctl"),
    shiny::div(class = "btc-ctl btc-ctl-grow",
      shiny::span(class = "btc-ctl-label", "Location"),
      shiny::uiOutput(ns("crumbs"), class = "btc-crumbs")
    )
  )
}

#' The search box (same module and namespace as the controls bar; placed in the navbar by app_ui)
#' @noRd
mod_controls_search_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "btc-search", role = "search",
    shiny::tags$label(class = "visually-hidden", `for` = ns("q"), "Search schools, cities or regions"),
    shiny::textInput(ns("q"), NULL, placeholder = "Search a school, city or region…", width = "100%"),
    shiny::uiOutput(ns("results"), class = "btc-results")
  )
}

#' @noRd
mod_controls_server <- function(id, state, data, config) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    years <- data$years
    carried <- carried_forward_years(data)
    year_label <- function(y) paste0(substr(y, 1, 4), "–", substr(y, 8, 9), ifelse(y %in% carried, "*", ""))
    labels <- year_label(years)
    to_id <- function(lbl) years[match(lbl, labels)]

    # ---- subject ------------------------------------------------------------------------------------------
    shiny::observeEvent(input$subject, set_subject(state, input$subject, config), ignoreInit = TRUE)
    shiny::observeEvent(state$subject, {
      if (!identical(input$subject, state$subject)) {
        shinyWidgets::updateRadioGroupButtons(session, "subject", selected = state$subject)
      }
    })

    # ---- year (one year in Explore; a from-to range in Compare) --------------------------------------------
    output$year_ui <- shiny::renderUI({
      compare <- identical(state$tab, "compare")
      sel <- shiny::isolate(
        if (compare) year_label(c(state$year_from %||% state$year, state$year)) else year_label(state$year)
      )
      shiny::tagList(
        shiny::tags$label(class = "btc-ctl-label", `for` = ns("year"),
                          if (compare) "School years (from → to)" else "School year"),
        shinyWidgets::sliderTextInput(ns("year"), NULL, choices = labels, selected = sel, grid = TRUE,
                                      force_edges = TRUE, hide_min_max = TRUE, width = "100%"),
        if (length(carried)) shiny::div(class = "btc-note", "* repeats 2018–19 results (no EQAO testing)")
      )
    })
    shiny::observeEvent(input$year, {
      ids <- to_id(input$year)
      if (length(ids) == 2) {
        set_years(state, to = ids[2], from = ids[1])
      } else {
        set_years(state, to = ids[1], from = state$year_from)
      }
    }, ignoreInit = TRUE)
    shiny::observe({
      want <- if (identical(state$tab, "compare")) {
        year_label(c(state$year_from %||% state$year, state$year))
      } else {
        year_label(state$year)
      }
      if (!is.null(input$year) && length(input$year) == length(want) && !identical(input$year, want)) {
        shinyWidgets::updateSliderTextInput(session, "year", selected = want)
      }
    })

    # ---- x variable (only matters for the expectation ribbon, at city level) ---------------------------------
    output$x_ui <- shiny::renderUI({
      if (current_level(state) != "city" || identical(state$tab, "compare")) return(NULL)
      vars <- stats::setNames(ids_of(config$variables), vapply(config$variables, function(v) v$label, ""))
      shiny::tagList(
        shiny::tags$label(class = "btc-ctl-label", `for` = ns("x_variable"), "Demographic (x axis)"),
        shiny::selectInput(ns("x_variable"), NULL, choices = vars, selected = shiny::isolate(state$x_variable),
                           width = "250px", selectize = FALSE)
      )
    })
    shiny::observeEvent(input$x_variable, set_x_variable(state, input$x_variable, config), ignoreInit = TRUE)

    # ---- comparison languages (once school A is pinned) ------------------------------------------------------
    output$lang_ui <- shiny::renderUI({
      if (is.null(state$school_a)) return(NULL)
      shiny::tagList(
        shiny::span(class = "btc-ctl-label", "Compare A with"),
        shiny::checkboxGroupInput(ns("languages"), NULL, inline = TRUE,
                                  choices = c("English" = "English", "French" = "French"),
                                  selected = shiny::isolate(state$peer_languages))
      )
    })
    shiny::observeEvent(input$languages, {
      if (!set_peer_languages(state, input$languages)) {
        shiny::updateCheckboxGroupInput(session, "languages", selected = state$peer_languages)
        shiny::showNotification("Keep at least one language selected.", type = "warning", duration = 3)
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    shiny::observeEvent(state$peer_languages, {
      if (!is.null(input$languages) && !setequal(input$languages, state$peer_languages)) {
        shiny::updateCheckboxGroupInput(session, "languages", selected = state$peer_languages)
      }
    })

    # ---- breadcrumb ------------------------------------------------------------------------------------------
    output$crumbs <- shiny::renderUI({
      bc <- breadcrumb(data, state$region_id, state$place_id)
      items <- lapply(seq_len(nrow(bc)), function(i) {
        if (i == nrow(bc)) return(shiny::tags$strong(bc$label[i], `aria-current` = "location"))
        shiny::tags$a(href = "#", bc$label[i],
                      onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'});return false;",
                                        ns("crumb"), bc$level[i]))
      })
      join <- function(a, b) shiny::tagList(a, shiny::span(class = "sep", "›"), b)
      shiny::tags$nav(`aria-label` = "Location", Reduce(join, items))
    })
    shiny::observeEvent(input$crumb, {
      if (input$crumb == "ontario") select_region(state, NULL) else if (input$crumb == "region") {
        state$place_id <- NULL
      }
    })

    # ---- search ------------------------------------------------------------------------------------------------
    index <- build_search_index(data)
    query <- shiny::debounce(shiny::reactive(input$q), 250)
    output$results <- shiny::renderUI({
      q <- query()
      if (is.null(q) || nchar(trimws(q)) < 2) return(NULL)
      res <- search_index(index, q, limit = 8)
      if (nrow(res) == 0) {
        return(shiny::div(class = "btc-results-list", shiny::div(class = "btc-result-none", "No matches")))
      }
      shiny::div(
        class = "btc-results-list", role = "listbox",
        lapply(seq_len(nrow(res)), function(i) {
          shiny::tags$button(
            type = "button", class = "btc-result", role = "option",
            onclick = sprintf("Shiny.setInputValue('%s','%s|%s',{priority:'event'})",
                              ns("pick"), res$type[i], res$id[i]),
            shiny::span(class = paste("btc-result-type", res$type[i]), res$type[i]),
            shiny::span(class = "btc-result-label", res$label[i]),
            shiny::span(class = "btc-result-detail", res$detail[i])
          )
        })
      )
    })
    shiny::observeEvent(input$pick, {
      parts <- strsplit(input$pick, "|", fixed = TRUE)[[1]]
      hit <- index[index$type == parts[1] & index$id == parts[2], ][1, ]
      switch(parts[1],
        region = select_region(state, hit$region_id),
        city = select_place(state, hit$place_id, hit$region_id),
        school = {
          if (!is.na(hit$place_id)) select_place(state, hit$place_id, hit$region_id)
          pin_school(state, hit$id, data$schools$language[match(hit$id, data$schools$school_id)], config)
          set_tab(state, "explore")
        }
      )
      shiny::updateTextInput(session, "q", value = "")
    })
  })
}

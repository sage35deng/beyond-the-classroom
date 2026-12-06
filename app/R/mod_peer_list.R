#' Find school B (Figure 2 right, below the card): every school in the comparison language(s), with three
#' independent filters (similar low income, similar first-language share, same region)
#'
#' The income filter is on by default, so the list starts as A's income peers. Schools closest to A on the
#' active similarity filters come first. Clicking a row sets it as B and opens the Compare tab. The filters only
#' narrow this list: the income-peer median used in the card and the comet strips keeps the income rule.
#' @noRd
mod_peer_list_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("panel"))
}

#' @noRd
mod_peer_list_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    rule <- config$rules$peer
    filters <- shiny::reactiveVal("income")
    shiny::observeEvent(input$filters, filters(input$filters %||% character(0)), ignoreNULL = FALSE,
                        ignoreInit = TRUE)

    found <- shiny::reactive({
      if (is.null(state$school_a)) return(NULL)
      peer_finder(data, state$year, state$school_a, state$peer_languages, filters(), rule$window)
    })

    # the filter labels show A's own windows, so they depend on A and the year but not on which filters are on
    output$panel <- shiny::renderUI({
      if (is.null(state$school_a) || is.null(state$year)) return(NULL)
      f <- shiny::isolate(found())
      a <- f$a
      if (is.null(a)) return(NULL)
      region <- data$regions$region[data$regions$region_id == a$region_id][1]
      range_label <- function(what, r) {
        if (is.na(r[1])) return(sprintf("Similar %s (A has no value)", what))
        sprintf("Similar %s: %g–%g%% (A ±%d)", what, max(r[1], 0), min(r[2], 100), rule$window)
      }
      choices <- stats::setNames(
        c("income", "language", "region"),
        c(range_label("low income", f$ranges$income), range_label("first language not English", f$ranges$language),
          sprintf("Same region: %s", region %||% "–"))
      )
      bslib::card(
        class = "btc-panel",
        bslib::card_header(
          shiny::strong("Find a school B"),
          shiny::div(class = "btc-sub-block", shiny::textOutput(session$ns("sub"), inline = TRUE))
        ),
        bslib::card_body(
          fillable = FALSE,
          shiny::div(
            class = "btc-peer-filters",
            shiny::checkboxGroupInput(session$ns("filters"), "Only show schools with", choices = choices,
                                      selected = shiny::isolate(filters()), inline = TRUE)
          ),
          reactable::reactableOutput(session$ns("table"))
        )
      )
    })

    output$sub <- shiny::renderText({
      f <- found()
      shiny::req(f)
      n_valid <- sum(!is.na(f$rows[[state$subject]]))
      sprintf("%s · %s school%s, %s with a %s result · click a row to set it as B",
              paste(state$peer_languages, collapse = " + "), format(nrow(f$rows), big.mark = ","),
              if (nrow(f$rows) == 1) "" else "s",
              format(n_valid, big.mark = ","), label_of(config$subjects, state$subject))
    })

    output$table <- reactable::renderReactable({
      f <- found()
      shiny::req(f)
      r <- f$rows
      tbl <- data.frame(school_id = r$school_id, name = r$name, city = r$municipality, income = r$pct_low_income,
                        language = r$pct_first_lang_not_english, result = r[[state$subject]])
      click_js <- "function(rowInfo) { Shiny.setInputValue('%s', rowInfo.original.school_id, {priority: 'event'}) }"
      pct <- function(name, width) {
        reactable::colDef(name = name, align = "right", minWidth = width, na = "–",
                          format = reactable::colFormat(suffix = "%"))
      }
      reactable::reactable(
        tbl, compact = TRUE, highlight = TRUE, sortable = TRUE, searchable = TRUE, pagination = TRUE,
        defaultPageSize = 8,
        onClick = reactable::JS(sprintf(click_js, session$ns("pick"))),
        rowStyle = function(i) if (identical(tbl$school_id[i], state$school_b)) list(fontWeight = 600) else NULL,
        columns = list(
          school_id = reactable::colDef(show = FALSE),
          name = reactable::colDef(name = "School", minWidth = 190),
          city = reactable::colDef(name = "City", minWidth = 90),
          income = pct("Low inc.", 62),
          language = pct("Not English", 74),
          result = pct(label_of(config$subjects, state$subject), 70)
        ),
        language = reactable::reactableLang(searchPlaceholder = "Search schools…", noData = "No schools match")
      )
    })

    shiny::observeEvent(input$pick, pin_school_b(state, input$pick))
  })
}

#' A's income peers (Figure 2 right, below the card): pick school B from here
#'
#' Ordered by |difference in the matching variable|, then name, then school number. Clicking a row sets
#' it as B and opens the Compare tab.
#' @noRd
mod_peer_list_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("panel"))
}

#' @noRd
mod_peer_list_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    rule <- config$rules$peer
    peers <- shiny::reactive({
      if (is.null(state$school_a)) return(NULL)
      tryCatch(peer_group(data, state$year, state$subject, state$school_a, state$peer_languages, rule),
               error = function(e) NULL)
    })

    output$panel <- shiny::renderUI({
      p <- peers()
      if (is.null(p)) return(NULL)
      var_label <- tolower(Filter(function(v) v$id == rule$variable, config$variables)[[1]]$short)
      sub <- sprintf("%s %g–%g%% (A's value ±%d) · %s · %d schools, %d with a %s result · click a row to set it as B",
                     var_label, p$lo, p$hi, rule$window, paste(state$peer_languages, collapse = " + "),
                     nrow(p$candidates), p$n_valid, label_of(config$subjects, state$subject))
      bslib::card(
        class = "btc-panel",
        bslib::card_header(
          shiny::strong("Income peers of A"),
          shiny::div(class = "btc-sub-block", sub)
        ),
        bslib::card_body(fillable = FALSE, reactable::reactableOutput(session$ns("table")))
      )
    })

    output$table <- reactable::renderReactable({
      p <- peers()
      shiny::req(p)
      c <- p$candidates
      tbl <- data.frame(school_id = c$school_id, name = c$name, city = c$municipality,
                        value = c[[rule$variable]], diff = c$difference, result = c[[state$subject]])
      click_js <- "function(rowInfo) { Shiny.setInputValue('%s', rowInfo.original.school_id, {priority: 'event'}) }"
      reactable::reactable(
        tbl, compact = TRUE, highlight = TRUE, sortable = TRUE, searchable = nrow(tbl) > 8, pagination = TRUE,
        defaultPageSize = 8,
        onClick = reactable::JS(sprintf(click_js, session$ns("pick"))),
        rowStyle = function(i) if (identical(tbl$school_id[i], state$school_b)) list(fontWeight = 600) else NULL,
        columns = list(
          school_id = reactable::colDef(show = FALSE),
          name = reactable::colDef(name = "School", minWidth = 190),
          city = reactable::colDef(name = "City", minWidth = 90),
          value = reactable::colDef(name = "Low inc.", align = "right", minWidth = 62,
                                    format = reactable::colFormat(suffix = "%")),
          diff = reactable::colDef(name = "|Δ|", align = "right", minWidth = 40),
          result = reactable::colDef(name = label_of(config$subjects, state$subject), align = "right", minWidth = 70,
                                     format = reactable::colFormat(suffix = "%"))
        ),
        language = reactable::reactableLang(searchPlaceholder = "Filter peers…")
      )
    })

    shiny::observeEvent(input$pick, pin_school_b(state, input$pick))
  })
}

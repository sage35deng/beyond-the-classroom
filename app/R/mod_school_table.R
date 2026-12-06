#' Schools in the current area (Figure 1b right, below the profile; city level)
#'
#' Exact rates for every school, since the map's four classes hide differences within a class. Sortable and
#' searchable; click a row to pin the school as A.
#' @noRd
mod_school_table_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    class = "btc-panel",
    bslib::card_header(shiny::uiOutput(ns("title"))),
    bslib::card_body(fillable = FALSE, reactable::reactableOutput(ns("table")))
  )
}

#' @noRd
mod_school_table_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    theme <- config$theme
    rows <- shiny::reactive({
      r <- schools_in_area(data, state$year, region_id = state$region_id, place_id = state$place_id)
      r[r$has_g6_results, ]
    })

    output$title <- shiny::renderUI({
      where <- utils::tail(breadcrumb(data, state$region_id, state$place_id)$label, 1)
      shiny::tagList(shiny::strong(sprintf("Schools in %s", where)),
                     shiny::span(class = "btc-sub", sprintf("%d · click a row to pin it as A", nrow(rows()))))
    })

    output$table <- reactable::renderReactable({
      r <- rows()
      subj <- state$subject
      cls <- school_class_colours(r[[subj]], theme, config$rules$school_classes)
      tbl <- data.frame(
        school_id = r$school_id, dot = cls$fill, ring = cls$stroke, name = r$name,
        city = r$municipality, board = sub(" DSB$", "", r$board_name),
        reading = r$g6_reading, writing = r$g6_writing, math = r$g6_math, low_income = r$pct_low_income
      )
      pct_col <- function(name) {
        reactable::colDef(name = name, align = "right", minWidth = 50, format = reactable::colFormat(suffix = "%"))
      }
      a <- state$school_a
      click_js <- "function(rowInfo) { Shiny.setInputValue('%s', rowInfo.original.school_id, {priority: 'event'}) }"
      reactable::reactable(
        tbl, compact = TRUE, highlight = TRUE, searchable = nrow(tbl) > 12, pagination = nrow(tbl) > 12,
        defaultPageSize = 12, defaultSorted = stats::setNames(list("desc"), sort_col(subj)),
        onClick = reactable::JS(sprintf(click_js, session$ns("row_clicked"))),
        rowStyle = function(i) {
          if (!is.null(a) && tbl$school_id[i] == a) list(background = theme$highlight_bg, fontWeight = 600)
        },
        columns = list(
          school_id = reactable::colDef(show = FALSE), ring = reactable::colDef(show = FALSE),
          dot = reactable::colDef(name = "", width = 26, sortable = FALSE, cell = function(value, index) {
            htmltools::span(class = "btc-dot", style = sprintf("background:%s;border-color:%s", value, tbl$ring[index]))
          }),
          name = reactable::colDef(name = "School", minWidth = 160),
          city = reactable::colDef(name = "City", minWidth = 85, show = is.null(state$place_id)),
          board = reactable::colDef(name = "Board", minWidth = 95),
          reading = pct_col("Reading"), writing = pct_col("Writing"), math = pct_col("Math"),
          low_income = pct_col("Low inc.")
        ),
        language = reactable::reactableLang(searchPlaceholder = "Filter schools…")
      )
    })

    shiny::observeEvent(input$row_clicked, {
      sid <- input$row_clicked
      pid <- data$schools$place_id[match(sid, data$schools$school_id)]
      if (!is.na(pid) && !identical(pid, state$place_id)) select_place(state, pid, region_of_place(data, pid))
      pin_school(state, sid, data$schools$language[match(sid, data$schools$school_id)], config)
    })
  })
}

#' reactable column id for a subject id
#' @noRd
sort_col <- function(subject) c(g6_reading = "reading", g6_writing = "writing", g6_math = "math")[[subject]]

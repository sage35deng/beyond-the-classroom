#' Region profile panel (Figure 1 right, Figure 1b right)
#'
#' Ontario level: one row per region. Region level: one row per city in the region. Sort buttons re-order the
#' rows and recolour the map by the same measure. Hover a row -> its area is outlined on the map (and the other
#' way round); click a row -> drill in. The Trend column (and sorting by it) is hidden until the user turns on
#' "Show trend over time", to keep the chart readable.
#' @noRd
mod_region_profile_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    class = "btc-panel",
    bslib::card_header(
      shiny::uiOutput(ns("title")),
      # rendered by the server so it always starts from the current sort (the panel is re-created on drill-down)
      shiny::uiOutput(ns("sort_ui"), class = "btc-sort"),
      shiny::uiOutput(ns("trend_ui"), class = "btc-trend-toggle")
    ),
    bslib::card_body(
      fillable = FALSE,
      ggiraph::girafeOutput(ns("plot"), height = NULL),
      shiny::uiOutput(ns("note"), class = "btc-footnote"),
      shiny::tags$details(class = "btc-table-view",
                          shiny::tags$summary("Table view"), shiny::uiOutput(ns("table")))
    )
  )
}

#' @noRd
mod_region_profile_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    level <- shiny::reactive(if (is.null(state$region_id)) "region" else "city")
    measure_for <- c(need = "need", resid = "resid", median = "median", trend = "median")
    # the Trend column is off until asked for; a link that sorts by trend turns it on
    show_trend <- shiny::reactiveVal(FALSE)

    rows <- shiny::reactive({
      profile_rows(data, state$subject, state$year, state$region_id, sort = state$profile_sort)
    })
    ref <- shiny::reactive({
      if (level() == "region") {
        ontario_summary(data, state$year, state$subject)
      } else {
        s <- area_summaries(data, "region", state$year, state$subject)
        s[s$area_id == state$region_id, ]
      }
    })
    ref_label <- shiny::reactive({
      if (level() == "region") "Ontario" else data$regions$region[match(state$region_id, data$regions$region_id)]
    })

    output$title <- shiny::renderUI({
      what <- if (level() == "region") {
        "Where are schools struggling, and is it more than their setting explains?"
      } else {
        paste("Cities in", ref_label())
      }
      shiny::tagList(
        shiny::strong(what),
        shiny::div(class = "btc-sub-block", sprintf("Grade 6 %s · %s · %s schools with results",
                                                    label_of(config$subjects, state$subject), fmt_year(state$year),
                                                    format(sum(rows()$n), big.mark = ",")))
      )
    })

    output$plot <- ggiraph::renderGirafe({
      r <- rows()
      shiny::validate(shiny::need(nrow(r) > 0, "No schools with results here for this subject and year."))
      tr <- if (show_trend()) area_trend(data, level(), r$area_id, state$subject) else NULL
      badges <- if (level() == "region") r$area_id else NULL
      p <- profile_plot(r, tr, ref(), ref_label(), config, badges)
      girafe_btc(p, width = 6.4, height = 0.79 + 0.34 * nrow(r), cfg = config)
    }) |>
      # the chart is the same for everyone who asks for the same view: draw it once per R process
      shiny::bindCache(state$subject, state$year, state$region_id, state$profile_sort, show_trend())

    output$note <- shiny::renderUI({
      rf <- ref()
      text <- paste0(
        "Dotted lines: %s (school median %s; %s of schools below %d%%). ",
        "¹ Each school's rate minus the typical rate of same-language schools with a similar low-income ",
        "share (±%d pts); the row shows the median gap. <b class='btc-pos'>Blue</b> = better than similar ",
        "settings, <b class='btc-neg'>red</b> = worse.",
        if (show_trend()) " Trend: hollow points = repeated 2018–19 results."
      )
      shiny::p(shiny::HTML(sprintf(
        text, htmltools::htmlEscape(ref_label()), fmt_pct(rf$p50), fmt_pct(100 * rf$share_below),
        config$rules$struggling_threshold, config$rules$peer$window
      )))
    })

    output$table <- shiny::renderUI({
      r <- rows()
      shiny::tags$table(
        class = "table table-sm btc-small-table",
        shiny::tags$thead(shiny::tags$tr(lapply(
          c("Area", "Schools", "Median", "Middle 50%", "Below 50%", "Gap vs similar"), shiny::tags$th
        ))),
        shiny::tags$tbody(lapply(seq_len(nrow(r)), function(i) {
          shiny::tags$tr(
            shiny::tags$td(r$name[i]), shiny::tags$td(r$n[i]), shiny::tags$td(fmt_pct(r$p50[i])),
            shiny::tags$td(paste0(fmt_pct(r$p25[i]), "–", fmt_pct(r$p75[i]))),
            shiny::tags$td(fmt_pct(100 * r$share_below[i], 1)), shiny::tags$td(fmt_signed(r$gap_median[i]))
          )
        }))
      )
    })

    # ---- sort (also recolours the map by the same measure) ----------------------------------------------------
    output$sort_ui <- shiny::renderUI({
      # The panel's HTML is rebuilt whenever the area changes (registry.R re-renders the slot), but Shiny only
      # re-sends an output that was invalidated: without this dependency the new buttons would show the sort from
      # the first page load, report it back, and undo the user's choice. So redraw with the same triggers.
      current_level(state)
      choices <- c("Median" = "median", "Need (<50%)" = "need", "Gap vs similar" = "resid")
      if (show_trend()) choices <- c(choices, "Trend" = "trend")
      shiny::tagList(
        shiny::span(class = "btc-ctl-label", "Sort by · colours the map"),
        shinyWidgets::radioGroupButtons(
          session$ns("sort"), NULL, size = "xs", status = "light", selected = shiny::isolate(state$profile_sort),
          choices = choices
        )
      )
    })

    # ---- optional Trend column ------------------------------------------------------------------------------------
    output$trend_ui <- shiny::renderUI({
      current_level(state)                                   # redrawn with the panel, like the sort buttons
      bslib::input_switch(session$ns("show_trend"), "Show trend over time", value = shiny::isolate(show_trend()))
    })
    shiny::observeEvent(input$show_trend, {
      if (identical(input$show_trend, show_trend())) return()
      show_trend(isTRUE(input$show_trend))
      # hiding the column also takes away its sort: fall back to the default view
      if (!show_trend() && identical(state$profile_sort, "trend")) {
        set_profile_sort(state, "median")
        set_map_measure(state, "median")
      }
    }, ignoreInit = TRUE)
    shiny::observeEvent(state$profile_sort, {
      if (identical(state$profile_sort, "trend") && !show_trend()) {
        show_trend(TRUE)
        bslib::update_switch("show_trend", value = TRUE, session = session)
      }
    })
    shiny::observeEvent(input$sort, {
      if (identical(input$sort, state$profile_sort)) return()    # the buttons' first value is not a user choice
      set_profile_sort(state, input$sort)
      set_map_measure(state, measure_for[[input$sort]])
    }, ignoreInit = TRUE)
    shiny::observeEvent(state$profile_sort, {
      if (!identical(input$sort, state$profile_sort)) {
        shinyWidgets::updateRadioGroupButtons(session, "sort", selected = state$profile_sort)
      }
    })

    # ---- click a row: drill in ----------------------------------------------------------------------------------
    shiny::observeEvent(input$plot_selected, {
      id <- input$plot_selected
      if (length(id) == 0 || !nzchar(id)) return()
      if (level() == "region") select_region(state, id) else select_place(state, id, state$region_id)
      session$sendCustomMessage(paste0(session$ns("plot"), "_set"), character(0))
    })

    # ---- hover: tell the map; show what the map hovers ------------------------------------------------------------
    shiny::observeEvent(input$plot_hovered, {
      id <- input$plot_hovered
      if (length(id) == 0 || !nzchar(id)) hover(NULL)
      else hover(list(type = if (level() == "region") "region" else "city", id = id, from = "profile"))
    }, ignoreNULL = FALSE)
    shiny::observe({
      h <- hover()
      if (!is.null(h) && identical(h$from, "profile")) return()
      ids <- if (is.null(h)) character(0) else h$id
      session$sendCustomMessage(paste0(session$ns("plot"), "_hovered_set"), ids)
    })
  })
}

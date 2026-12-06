#' The application server
#'
#' Wires settings -> data -> state -> modules. Nothing else belongs here: calculations live in `fct_*.R`,
#' drawing lives in `mod_*.R`.
#'
#' @param input,output,session Internal parameters for `{shiny}`. DO NOT REMOVE.
#' @noRd
app_server <- function(input, output, session) {
  config <- load_app_config()
  data <- load_app_data()                 # data contract from the pipeline; read once per R process, then cached
  state <- new_app_state(config, data$years)
  hover <- shiny::reactiveVal(NULL)       # linked highlighting; kept out of `state` so hovering is cheap

  sync_state_with_url(state, config, session, data)   # a shared link is applied before anything is drawn

  # tabs <-> state (the navbar is the one control the shell owns directly)
  shiny::observeEvent(input$tab, set_tab(state, input$tab), ignoreInit = TRUE)   # first value: the default tab
  shiny::observeEvent(state$tab, {
    if (!identical(input$tab, state$tab)) bslib::nav_select("tab", state$tab, session = session)
    # Compare shows a year range: from the year being explored to the latest (see default_compare_range)
    if (identical(state$tab, "compare") && is.null(state$year_from)) {
      rng <- default_compare_range(data, state$year)
      set_years(state, to = rng[["to"]], from = rng[["from"]])
    }
  })

  mod_controls_server("controls", state, data, config)

  # one call per layout slot; each starts the module(s) the settings name for it
  lay <- config$layout
  mount_slot_servers("explore_left", lay$explore$left, state, data, config, hover, output)
  mount_slot_servers("explore_right", lay$explore$right, state, data, config, hover, output)
  mount_slot_servers("compare_main", lay$compare$main, state, data, config, hover, output)
  mount_slot_servers("compare_side", lay$compare$side, state, data, config, hover, output)
}

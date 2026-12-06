#' How to read the comet strips (Compare tab, under the school cards)
#' @noRd
mod_comet_guide_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    class = "btc-panel btc-guide",
    bslib::card_header(shiny::strong("Reading the comets")),
    bslib::card_body(
      fillable = FALSE,
      shiny::tags$ul(
        shiny::tags$li(shiny::strong("Position"), "is the school's rate; the dots behind it are schools with a",
                       "similar low-income share (A's income peers)."),
        shiny::tags$li(shiny::strong("Comet length and direction"), "show the change between the two selected years."),
        shiny::tags$li("A comet moving", shiny::strong("slower than the ◆ peer median"),
                       "is losing ground, even if it moves right."),
        shiny::tags$li("Drag either end of the year range to change the comparison. Click a dot to make that",
                       "school B; click a strip to switch subject.")
      ),
      shiny::actionLink(ns("back"), "← Back to Explore (keeps A, B and the controls)")
    )
  )
}

#' @noRd
mod_comet_guide_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$back, set_tab(state, "explore"))
  })
}

#' Placeholder module (until each milestone replaces it)
#'
#' Shows which module will fill the panel and a live readout of the shared state, which proves the wiring:
#' settings -> state -> module. It follows the same contract as every real module.
#'
#' @param title Panel name. @param milestone Milestone that delivers it. @param blurb One-line description.
#' @return `list(ui = function(id), server = function(id, state, data, config, hover))`.
#' @noRd
placeholder_module <- function(title, milestone, blurb) {
  list(
    ui = function(id) {
      ns <- shiny::NS(id)
      bslib::card(
        class = "btc-placeholder",
        bslib::card_header(title, shiny::span(class = "btc-milestone", milestone)),
        shiny::p(class = "text-muted", blurb),
        shiny::uiOutput(ns("readout"))
      )
    },
    server = function(id, state, data, config, hover) {
      shiny::moduleServer(id, function(input, output, session) {
        output$readout <- shiny::renderUI({
          shiny::tags$dl(
            class = "btc-readout",
            shiny::tags$dt("Subject"), shiny::tags$dd(label_of(config$subjects, state$subject)),
            shiny::tags$dt("Year"), shiny::tags$dd(state$year %||% "-"),
            shiny::tags$dt("Level"), shiny::tags$dd(current_level(state)),
            shiny::tags$dt("Peer languages"), shiny::tags$dd(paste(state$peer_languages, collapse = " + ")),
            shiny::tags$dt("Data loaded"), shiny::tags$dd(
              if (is.null(data)) "none" else sprintf(
                "%s schools · %s school-years · %d places · %d regions",
                format(nrow(data$schools), big.mark = ","), format(nrow(data$measures), big.mark = ","),
                nrow(data$places), nrow(data$regions)
              )
            )
          )
        })
      })
    }
  )
}

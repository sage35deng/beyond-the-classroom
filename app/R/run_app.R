#' Run the Shiny Application
#'
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
# The camelCase argument names below are Shiny's own (shiny::shinyApp), so they are kept as they are.
run_app <- function(onStart = NULL, # nolint: object_name_linter.
                    options = list(),
                    enableBookmarking = NULL, # nolint: object_name_linter.
                    uiPattern = "/", # nolint: object_name_linter.
                    ...) {
  with_golem_options(
    app = shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}

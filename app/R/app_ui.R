#' The application user interface
#'
#' The page is built from `layout:` in app-config.yml: each panel ("slot") is filled by the modules the
#' settings name, so this file never needs to change when a panel is swapped.
#'
#' @param request Internal parameter for `{shiny}`. DO NOT REMOVE.
#' @noRd
app_ui <- function(request) {
  cfg <- load_app_config()
  lay <- cfg$layout
  # page_navbar() is returned directly (not inside a tagList) so that lang = "en" reaches the <html> tag;
  # the <head> resources sit in the header and Shiny moves them into <head>.
  bslib::page_navbar(
    id = "tab",
    lang = "en",
    title = shiny::span(class = "btc-brand", "Beyond the Classroom",
                        shiny::tags$small("Ontario school achievement explorer")),
    theme = btc_bs_theme(cfg),
    fillable = TRUE,
    header = shiny::tagList(golem_add_external_resources(cfg), mod_controls_ui("controls", cfg)),
    bslib::nav_panel(
      "Explore", value = "explore",
      bslib::layout_columns(
        col_widths = bslib::breakpoints(lg = c(7, 5), md = c(12, 12)),   # desktop-first; stacks on tablets
        class = "btc-columns",
        shiny::div(class = "btc-col btc-col-map", slot_ui("explore_left", lay$explore$left)),
        shiny::div(class = "btc-col btc-col-side", slot_ui("explore_right", lay$explore$right))
      )
    ),
    bslib::nav_panel(
      "Compare", value = "compare",
      bslib::layout_columns(
        col_widths = bslib::breakpoints(lg = c(8, 4), md = c(12, 12)),
        class = "btc-columns",
        shiny::div(class = "btc-col", slot_ui("compare_main", lay$compare$main)),
        shiny::div(class = "btc-col btc-col-side", slot_ui("compare_side", lay$compare$side))
      )
    ),
    bslib::nav_spacer(),
    bslib::nav_item(mod_controls_search_ui("controls"))
  )
}

#' Add external resources (favicon, CSS, design tokens, Back/Forward support) to the page
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function(cfg) {
  add_resource_path("www", app_sys("app/www"))
  shiny::tags$head(
    favicon(),
    bundle_resources(path = app_sys("app/www"), app_title = "Beyond the Classroom"),
    btc_css_tokens(cfg),
    # Back/Forward: tell the server which address the browser restored (see sync_state_with_url()).
    shiny::tags$script(shiny::HTML(
      "window.addEventListener('popstate', function () {
         if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('url_popstate', window.location.search,
                                                                      {priority: 'event'});
       });"
    ))
  )
}

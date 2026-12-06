#' bslib theme built from the colours in app-config.yml
#'
#' The same `theme:` values feed the ggplot theme (`theme_btc()`) and the leaflet palettes, so changing a colour
#' in the settings changes it everywhere.
#' @noRd
btc_bs_theme <- function(cfg) {
  t <- cfg$theme
  bslib::bs_theme(
    version = 5,
    bg = t$surface, fg = t$ink,
    primary = t$point, secondary = t$ink_2,
    base_font = t$font, heading_font = t$font,
    "border-color" = t$rule,
    "navbar-bg" = t$panel
  )
}

#' CSS custom properties (design tokens) from the same settings, for the few hand-written styles
#' @noRd
btc_css_tokens <- function(cfg) {
  t <- cfg$theme
  flat <- c(
    surface = t$surface, page = t$page, panel = t$panel, ink = t$ink, "ink-2" = t$ink_2, "ink-3" = t$ink_3,
    rule = t$rule, grid = t$grid, "highlight-bg" = t$highlight_bg, point = t$point,
    "school-a" = t$school_a, "school-b" = t$school_b
  )
  shiny::tags$style(shiny::HTML(paste0(
    ":root{", paste0("--btc-", names(flat), ":", flat, ";", collapse = ""), "}"
  )))
}

#' Quiet ggplot theme for all charts: recessive grid, text in the theme's ink colours.
#' @noRd
theme_btc <- function(cfg, base_size = 10) {
  t <- cfg$theme
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = t$ink_2),
      axis.text = ggplot2::element_text(colour = t$ink_3, size = base_size - 1),
      axis.title = ggplot2::element_text(colour = t$ink_2, size = base_size - 0.5),
      panel.grid.major = ggplot2::element_line(colour = t$grid, linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(colour = t$ink, size = base_size + 0.5, face = "bold"),
      plot.title.position = "plot",
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      panel.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.position = "none"
    )
}

#' Shared ggiraph options: hover/selection styles, toolbar off, responsive width.
#' @noRd
girafe_btc <- function(plot, width, height, cfg, selection = "single") {
  ggiraph::girafe(
    ggobj = plot, width_svg = width, height_svg = height,
    options = list(
      ggiraph::opts_hover(css = sprintf("fill:%s;fill-opacity:0.10;stroke:%s;stroke-opacity:0.25;cursor:pointer;",
                                        cfg$theme$point, cfg$theme$point), reactive = TRUE),
      ggiraph::opts_hover_inv(css = ""),
      ggiraph::opts_selection(type = selection, only_shiny = TRUE, css = ""),
      ggiraph::opts_tooltip(css = paste0(
        "background:#fff;border:1px solid ", cfg$theme$rule, ";border-radius:8px;padding:0;",
        "box-shadow:0 6px 24px rgba(0,0,0,.14);font-family:inherit;"
      ), use_fill = FALSE, opacity = 1),
      ggiraph::opts_toolbar(hidden = c("selection", "zoom", "misc"), saveaspng = FALSE),
      ggiraph::opts_sizing(rescale = TRUE, width = 1)
    )
  )
}

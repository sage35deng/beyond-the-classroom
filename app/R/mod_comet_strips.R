#' Comet strips panel (Figure 3, Compare tab)
#' @noRd
mod_comet_strips_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    class = "btc-panel",
    bslib::card_header(shiny::uiOutput(ns("title"))),
    bslib::card_body(
      fillable = FALSE,
      shiny::uiOutput(ns("key"), class = "btc-key"),
      shiny::uiOutput(ns("body")),
      shiny::uiOutput(ns("summary"), class = "btc-sr")
    )
  )
}

#' @noRd
mod_comet_strips_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    rule <- config$rules$peer
    subjects <- vapply(config$subjects, `[[`, "", "id")
    labels <- stats::setNames(vapply(config$subjects, `[[`, "", "label"), subjects)

    cd <- shiny::reactive({
      shiny::req(state$school_a)
      from <- state$year_from %||% state$year
      comet_data(data, from, state$year, subjects, state$school_a, state$school_b, state$peer_languages, rule)
    })

    output$title <- shiny::renderUI({
      d <- if (is.null(state$school_a)) NULL else cd()
      lang <- paste(state$peer_languages, collapse = "- and ")
      fmt <- paste("Income peers: %s-language schools with %g–%g%% low-income households (A's %s value ± %d)",
                   "· one dot per school, %s")
      sub <- if (is.null(d)) {
        "Pin school A in Explore first."
      } else {
        sprintf(fmt, lang, d$lo, d$hi, fmt_year(d$from), rule$window, fmt_year(d$to))
      }
      shiny::tagList(shiny::strong("How A and B compare with schools like A"),
                     shiny::div(class = "btc-sub-block", sub))
    })

    output$key <- shiny::renderUI({
      if (is.null(state$school_a)) return(NULL)
      d <- cd()
      t <- config$theme
      chip <- function(style, text) {
        shiny::span(class = "btc-key-item", shiny::span(class = "btc-key-sw", style = style), text)
      }
      if (!is.null(d)) {
        shiny::tagList(
          chip(sprintf("background:linear-gradient(90deg,transparent,%s);height:8px;width:26px", t$school_a),
               sprintf("hollow tail = %s, solid head = %s", fmt_year(d$from), fmt_year(d$to))),
          chip(sprintf("background:%s;transform:rotate(45deg);width:8px;height:8px", t$ink), "peer median"),
          chip(sprintf("background:%s;border-radius:50%%", t$school_classes[[1]]), "one income peer (hover for name)"),
          if (is.null(state$school_b)) shiny::div(class = "btc-info", "Click a peer dot to set it as school B."),
          big_group_note(d, rule$window)
        )
      }
    })

    output$body <- shiny::renderUI({
      if (is.null(state$school_a)) return(shiny::p("Pin a school as A (Explore tab), then choose B from its peers."))
      label <- paste("Comet strips: schools A and B and the median of A's income peers in each subject, from the",
                     "first to the second selected year. A text summary follows.")
      shiny::div(role = "figure", `aria-label` = label, ggiraph::girafeOutput(session$ns("plot"), height = NULL))
    })

    output$plot <- ggiraph::renderGirafe({
      d <- cd()
      shiny::req(d)
      ids <- unique(unlist(lapply(d$strips, function(s) s$field$school_id)))
      rows <- school_year_rows(data, d$to)
      rows <- rows[match(ids, rows$school_id), ]
      tips <- stats::setNames(school_tooltips(data, rows, d$to, config), ids)
      p <- comet_plot(d, tips, labels, state$subject, config)
      girafe_btc(p, width = 7.8, height = 0.8 + 1.95 * length(d$strips), cfg = config)
    }) |>
      shiny::bindCache(state$year_from, state$year, state$subject, state$school_a, state$school_b,
                       state$peer_languages)

    output$summary <- shiny::renderUI({
      if (is.null(state$school_a)) return(NULL)
      shiny::p(comet_summary(cd(), labels))
    })

    # click a subject band -> focus it; click a peer dot -> set it as B
    shiny::observeEvent(input$plot_selected, {
      sel <- input$plot_selected
      if (length(sel) == 0 || !nzchar(sel)) return()
      if (startsWith(sel, "subject:")) set_subject(state, sub("^subject:", "", sel), config)
      if (startsWith(sel, "school:")) pin_school_b(state, sub("^school:", "", sel))
      session$sendCustomMessage(paste0(session$ns("plot"), "_set"), character(0))
    })
  })
}

#' A note when A's income-peer group is very large, so the packed dots are not a surprise.
#' Low-income shares come in 5-point steps and since 2022-23 most schools sit at 0-10%, so a school in that range
#' has peers across much of the province.
#' @noRd
big_group_note <- function(cd, window, at_least = 300) {
  n <- max(vapply(cd$strips, function(s) s$n_to, 0))
  if (n < at_least) return(NULL)
  shiny::div(class = "btc-info", sprintf(paste(
    "A's income peers are a large group (%s schools): low-income shares are reported in 5-point steps and most",
    "schools are at 0–10%%, so the ±%d-point window takes in much of the province. The dots are packed to fit."
  ), format(n, big.mark = ","), window))
}

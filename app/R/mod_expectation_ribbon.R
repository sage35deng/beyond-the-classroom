#' Expectation ribbon panel (Figure 2 right): the city's schools against what similar settings achieve
#' @noRd
mod_expectation_ribbon_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    class = "btc-panel",
    bslib::card_header(shiny::uiOutput(ns("title"))),
    bslib::card_body(
      fillable = FALSE,
      shiny::uiOutput(ns("key"), class = "btc-key"),
      shiny::div(role = "figure",
                 `aria-label` = paste("Scatter of this area's schools against a ribbon showing what schools with a",
                                      "similar setting achieve. A text summary follows."),
                 ggiraph::girafeOutput(ns("plot"), height = NULL)),
      shiny::uiOutput(ns("warning")),
      shiny::uiOutput(ns("summary"), class = "btc-sr")
    )
  )
}

#' @noRd
mod_expectation_ribbon_server <- function(id, state, data, config, hover) {
  shiny::moduleServer(id, function(input, output, session) {
    rule <- config$rules$peer
    min_n <- config$rules$ribbon_min_n
    var_info <- shiny::reactive(Filter(function(v) v$id == state$x_variable, config$variables)[[1]])
    languages <- shiny::reactive(state$peer_languages)

    rib <- shiny::reactive(ribbon_for(data, state$year, state$subject, languages(), state$x_variable, rule, min_n))
    local <- shiny::reactive({
      r <- schools_in_area(data, state$year, region_id = state$region_id, place_id = state$place_id)
      r[r$has_g6_results & !is.na(r[[state$subject]]) & !is.na(r[[state$x_variable]]), ]
    })
    peers <- shiny::reactive({
      a <- state$school_a
      if (is.null(a)) return(NULL)
      tryCatch(peer_group(data, state$year, state$subject, a, languages(), rule), error = function(e) NULL)
    })

    output$title <- shiny::renderUI({
      where <- utils::tail(breadcrumb(data, state$region_id, state$place_id)$label, 1)
      lang <- switch(language_set_key(languages()), both = "English- and French-language",
                     English = "English-language", French = "French-language")
      sub <- sprintf(paste("%s · Grade 6 %s · ribbon = %s Ontario schools with a similar %s (±%d pts)",
                           "· dots = the %d schools here"),
                     fmt_year(state$year), label_of(config$subjects, state$subject), lang, tolower(var_info()$short),
                     rule$window, nrow(local()))
      shiny::tagList(
        shiny::strong(sprintf("%s's schools against what similar settings achieve", where)),
        shiny::div(class = "btc-sub-block", sub)
      )
    })

    output$key <- shiny::renderUI({
      t <- config$theme
      chip <- function(style, text) {
        shiny::span(class = "btc-key-item", shiny::span(class = "btc-key-sw", style = style), text)
      }
      shiny::tagList(
        chip(sprintf("background:%s", t$ribbon$inner), "middle 50% of similar schools"),
        chip(sprintf("background:%s", t$ribbon$outer), "middle 80%"),
        chip(sprintf("height:0;border-top:2.5px solid %s", t$ribbon$line), "typical (median)"),
        chip(sprintf("background:%s;border-radius:50%%", t$ink_2), "school in this area"),
        if (!is.null(state$school_a)) {
          chip(sprintf("height:0;border-top:2px dashed %s", t$school_a), "A's gap to typical")
        }
      )
    })

    a_info <- shiny::reactive({
      sid <- state$school_a
      if (is.null(sid)) return(NULL)
      rec <- school_record(data, sid, state$year)
      if (is.null(rec) || is.na(rec[[state$x_variable]])) return(NULL)
      x <- rec[[state$x_variable]]
      y <- rec[[state$subject]]
      matching <- identical(state$x_variable, rule$variable)
      typical <- typical_at(rib(), x)
      p <- peers()
      label <- if (is.na(y)) {
        "A: no result"
      } else if (matching && !is.null(p) && !is.na(p$median)) {
        sprintf("A: %s\n%s pts vs typical (%s)\n%s percentile of %d peers", fmt_pct(y), fmt_signed(y - p$median),
                fmt_pct(p$median), ordinal(p$percentile), p$n_valid)
      } else {
        sprintf("A: %s\n%s pts vs typical (%s)", fmt_pct(y), fmt_signed(y - typical), fmt_pct(typical))
      }
      list(x = x, y = y, typical = if (matching && !is.null(p)) p$median else typical, label = label,
           lo = if (matching && !is.null(p)) p$lo else NULL, hi = if (matching && !is.null(p)) p$hi else NULL)
    })

    output$plot <- ggiraph::renderGirafe({
      r <- rib()
      loc <- local()
      tips <- if (nrow(loc)) school_tooltips(data, loc, state$year, config) else character(0)
      pts <- data.frame(school_id = loc$school_id, x = loc[[state$x_variable]], y = loc[[state$subject]], tip = tips)
      pts <- pts[!pts$school_id %in% state$school_a, ]
      g <- gradient(r, 5, 35)
      grad <- ""
      if (all(!is.na(g))) {
        grad <- sprintf("Typical %s: %s at 5%% %s → %s at 35%%", label_of(config$subjects, state$subject),
                        fmt_pct(g[["from"]]), tolower(var_info()$short), fmt_pct(g[["to"]]))
      }
      y_label <- sprintf("Grade 6 %s: %% at standard", label_of(config$subjects, state$subject))
      p <- ribbon_plot(r, pts, a_info(), var_info()$label, y_label, var_info()$axis_max, var_info()$axis_step,
                       grad, config)
      girafe_btc(p, width = 6.4, height = 3.9, cfg = config)
    }) |>
      shiny::bindCache(state$year, state$subject, state$peer_languages, state$x_variable, state$region_id,
                       state$place_id, state$school_a)

    output$warning <- shiny::renderUI({
      p <- peers()
      small <- sprintf("Only %d schools in A's peer group have a result: treat the typical rate as a rough guide.",
                       if (is.null(p)) 0L else p$n_valid)
      mixed <- paste("English- and French-language schools write EQAO in their own language,",
                     "so this mixes results from two tests.")
      shiny::tagList(
        if (!is.null(p) && p$small) shiny::div(class = "btc-warn", small),
        if (identical(language_set_key(languages()), "both")) shiny::div(class = "btc-info", mixed),
        if (nrow(rib()) == 0) shiny::div(class = "btc-warn", "Too few similar schools to draw a ribbon.")
      )
    })

    output$summary <- shiny::renderUI({
      a <- a_info()
      shiny::p(sprintf("Chart of %d schools in this area against the typical rate for similar settings.%s",
                       nrow(local()), if (is.null(a)) "" else paste(" School A:", gsub("\n", ", ", a$label))))
    })

    # click a school dot -> pin it as A; hover -> tell the map
    shiny::observeEvent(input$plot_selected, {
      sid <- input$plot_selected
      if (length(sid) == 0 || !nzchar(sid)) return()
      pin_school(state, sid, data$schools$language[match(sid, data$schools$school_id)], config)
      session$sendCustomMessage(paste0(session$ns("plot"), "_set"), character(0))
    })
  })
}

#' 1st, 2nd, 3rd, 4th ... 20th, 21st
#' @noRd
ordinal <- function(n) {
  if (is.na(n)) return("–")
  suffix <- if (n %% 100 %in% 11:13) "th" else switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(n, suffix)
}

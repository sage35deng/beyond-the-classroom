#' School card (A or B): the school's details and, for A, its gap to its income peers
#' @noRd
mod_school_card_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("card"))
}

#' Server for card "a" or "b" (both follow the module contract).
#' @noRd
school_card_server <- function(which) {
  force(which)
  function(id, state, data, config, hover) {
    shiny::moduleServer(id, function(input, output, session) {
      theme <- config$theme
      colour <- if (which == "a") theme$school_a else theme$school_b
      letter <- toupper(which)

      output$card <- shiny::renderUI({
        sid <- if (which == "a") state$school_a else state$school_b
        if (is.null(sid)) {
          hint <- if (which == "a") {
            "Pin a school as A: click it on the map, in a table, or search for it."
          } else {
            "Choose school B from A's income peers (Explore tab), then compare them here."
          }
          return(bslib::card(class = "btc-panel btc-card-empty",
                             bslib::card_body(shiny::span(class = "btc-badge", style = sprintf("background:%s", colour),
                                                          letter), hint)))
        }
        rec <- school_record(data, sid, state$year)
        meta <- data$schools[match(sid, data$schools$school_id), ]
        if (is.null(rec)) {
          msg <- sprintf("%s has no data for %s.", meta$name, fmt_year(state$year))
          return(bslib::card(class = "btc-panel", bslib::card_body(msg)))
        }
        subj <- profile_rows_spec(config)
        cell <- function(label, value) shiny::div(class = "btc-kv-cell", shiny::span(label), shiny::strong(value))
        base_year <- if (identical(state$tab, "compare")) state$year_from %||% state$year else state$year
        p <- if (!is.null(state$school_a)) {
          tryCatch(peer_group(data, state$year, state$subject, state$school_a, state$peer_languages, config$rules$peer,
                              base_year = base_year),
                   error = function(e) NULL)
        }
        subj_label <- label_of(config$subjects, state$subject)
        value <- rec[[state$subject]]
        gap_html <- if (which == "a" && !is.null(p) && !is.na(p$gap)) {
          sprintf("%s: <b>%s</b> · income peers %s · <b>%s pts</b> · %s percentile of %d", subj_label,
                  fmt_pct(value), fmt_pct(p$median), fmt_signed(p$gap), ordinal(p$percentile), p$n_valid)
        } else if (which == "b" && !is.null(p) && !is.na(value)) {
          sprintf("%s: <b>%s</b> · vs A's peers <b>%s pts</b>", subj_label, fmt_pct(value),
                  fmt_signed(value - p$median))
        }
        gap_line <- if (!is.null(gap_html)) shiny::div(class = "btc-card-gap", shiny::HTML(gap_html))
        bslib::card(
          class = "btc-panel btc-school-card",
          bslib::card_header(
            shiny::span(class = "btc-badge", style = sprintf("background:%s", colour), letter),
            shiny::strong(rec$name),
            shiny::actionLink(session$ns("clear"), if (which == "a") "Clear" else "Remove",
                              class = "btc-card-action", `aria-label` = paste("Clear school", letter))
          ),
          bslib::card_body(
            fillable = FALSE,
            shiny::div(class = "btc-sub-block", paste(rec$community, rec$board_name, rec$region, sep = " · ")),
            gap_line,
            shiny::div(class = "btc-kv",
              lapply(seq_len(nrow(subj)), function(j) cell(subj$label[j], fmt_pct(rec[[subj$id[j]]]))),
              cell("Enrolment", if (is.na(rec$enrolment)) "–" else format(rec$enrolment, big.mark = ","))
            )
          )
        )
      })

      shiny::observeEvent(input$clear, {
        if (which == "a") clear_schools(state) else state$school_b <- NULL
      })
    })
  }
}

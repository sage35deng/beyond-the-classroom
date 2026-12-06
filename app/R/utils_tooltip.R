#' The school profile shown when hovering a school: a small table of the school's results and demographics.
#'
#' Rows: the subjects, then `school_profile:` from app-config.yml. Each row has a bar for the school's value on
#' 0-100% with a grey tick at the Ontario median, then the concrete numbers: the school's value, the Ontario
#' median, and (subjects only) the gap to similar-income schools and the change since the previous EQAO year.

#' Ontario medians of the given columns for one year (cached per year).
#' @noRd
ontario_medians <- function(data, year, columns) {
  key <- paste("medians", year, paste(columns, collapse = ","))
  if (!is.null(.data_cache[[key]])) return(.data_cache[[key]])
  m <- data$measures[data$measures$year == year & data$measures$has_g6_results, columns, drop = FALSE]
  out <- vapply(m, stats::median, numeric(1), na.rm = TRUE)
  .data_cache[[key]] <- out
  out
}

#' Which EQAO results a year shows, and the results year before them.
#'
#' 2019-20 and 2020-21 had no testing: the data carry 2018-19 results forward, so their "source" is 2018-19 and
#' the comparison year is 2017-18. For other years the source is the year itself.
#' @return list(source, previous); `previous` is NA for the first year with results.
#' @noRd
results_years <- function(data, year) {
  cf <- tapply(data$measures$eqao_carried_forward, data$measures$year, any)
  own <- sort(names(cf)[!cf])
  source <- utils::tail(own[own <= year], 1)
  if (length(source) == 0) return(list(source = NA_character_, previous = NA_character_))
  previous <- utils::tail(own[own < source], 1)
  list(source = source, previous = if (length(previous)) previous else NA_character_)
}

#' Rows (id, label, kind) shown in a school profile.
#' @noRd
profile_rows_spec <- function(config) {
  subj <- data.frame(id = ids_of(config$subjects),
                     label = vapply(config$subjects, function(s) s$label, ""), kind = "subject")
  demo <- data.frame(id = vapply(config$school_profile, function(v) v$id, ""),
                     label = vapply(config$school_profile, function(v) v$label, ""), kind = "context")
  rbind(subj, demo)
}

#' HTML tooltips for several schools (one string each).
#' @param rows Rows from `school_year_rows()`.
#' @noRd
school_tooltips <- function(data, rows, year, config) {
  spec <- profile_rows_spec(config)
  med <- ontario_medians(data, year, spec$id)
  subjects <- spec$id[spec$kind == "subject"]
  rule <- config$rules$peer
  gaps <- vapply(subjects, function(s) school_gaps(data, rows, year, s, rule, config$rules$ribbon_min_n),
                 numeric(nrow(rows)))
  ry <- results_years(data, year)
  change <- matrix(NA_real_, nrow(rows), length(subjects), dimnames = list(NULL, subjects))
  if (!is.na(ry$previous)) {
    prev <- data$measures[data$measures$year == ry$previous, ]
    prev <- prev[match(rows$school_id, prev$school_id), subjects, drop = FALSE]
    change[] <- as.matrix(rows[, subjects, drop = FALSE]) - as.matrix(prev)
  }
  gaps <- matrix(gaps, nrow(rows), length(subjects), dimnames = list(NULL, subjects))
  vapply(seq_len(nrow(rows)), function(i) {
    school_tooltip_html(rows[i, ], spec, med, year, gaps[i, ], change[i, ], ry)
  }, character(1))
}

#' @param gap,change Named by subject id: gap to similar schools, change since `ry$previous` (points).
#' @param ry From `results_years()`.
#' @noRd
school_tooltip_html <- function(row, spec, med, year, gap = NULL, change = NULL, ry = NULL) {
  esc <- htmltools::htmlEscape
  signed <- function(x) {
    if (is.null(x) || is.na(x)) return("<span>–</span>")
    cls <- if (round(x) > 0) "btc-pos" else if (round(x) < 0) "btc-neg" else ""
    sprintf('<span class="%s">%s%%</span>', cls, fmt_signed(x))
  }
  prev_label <- if (is.null(ry) || is.na(ry$previous)) "vs prev." else paste("vs", fmt_year_short(ry$previous))
  head <- sprintf(paste0('<div class="btc-tip-row btc-tip-head"><span></span><span></span><span>School</span>',
                         "<span>Ontario</span><span>vs similar</span><span>%s</span></div>"), esc(prev_label))
  bars <- vapply(seq_len(nrow(spec)), function(j) {
    id <- spec$id[j]
    v <- row[[id]]
    m <- med[[id]]
    subject <- spec$kind[j] == "subject"
    gap_cls <- if (j > 1 && spec$kind[j] != spec$kind[j - 1]) " btc-tip-gap" else ""
    sprintf(paste0('<div class="btc-tip-row%s"><span>%s</span><span class="btc-tip-track">%s',
                   '<i class="btc-tip-med" style="left:%.1f%%"></i></span><b>%s</b><span class="btc-tip-on">%s</span>',
                   "%s%s</div>"),
            gap_cls, esc(spec$label[j]),
            if (is.na(v)) "" else sprintf('<i class="btc-tip-fill %s" style="width:%.1f%%"></i>', spec$kind[j], v),
            if (is.na(m)) -10 else m, fmt_pct(v), fmt_pct(m),
            if (subject) signed(gap[[id]]) else "<span></span>",
            if (subject) signed(change[[id]]) else "<span></span>")
  }, character(1))
  facts <- c(row$language, row$school_type, row$grade_range,
             if (!is.null(row$enrolment) && !is.na(row$enrolment) && !isTRUE(row$enrolment_suppressed)) {
               sprintf("%s students", format(row$enrolment, big.mark = ","))
             })
  facts <- facts[!is.na(facts) & nzchar(facts)]
  carried <- if (!is.null(ry) && !is.na(ry$source) && ry$source != year) {
    sprintf("<div>No EQAO testing this year: results carried forward from %s.</div>", fmt_year(ry$source))
  } else {
    ""
  }
  sprintf(paste0('<div class="btc-tip"><div class="btc-tip-name">%s</div><div class="btc-tip-meta">%s · %s · %s',
                 "%s</div>%s%s",
                 '<div class="btc-tip-foot"><div><i class="btc-tip-med-key"></i> Ontario school median.',
                 " <b>vs similar</b>: gap to the typical result of same-language schools with similar low income.",
                 "</div>%s</div></div>"),
          esc(row$name), esc(row$community %||% ""), esc(row$board_name %||% ""), fmt_year(year),
          if (length(facts)) paste0("<br>", esc(paste(facts, collapse = " · "))) else "",
          head, paste(bars, collapse = ""), carried)
}

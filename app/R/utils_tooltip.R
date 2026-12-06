#' The condensed school profile shown when hovering a school: a small horizontal bar chart of the school's
#' results and demographics, with a grey marker for the Ontario median of each.
#'
#' Rows: the subjects, then `school_profile:` from app-config.yml. Each bar is the school's value on 0-100%;
#' the grey tick is the Ontario median among schools with Grade 6 results that year.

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
  vapply(seq_len(nrow(rows)), function(i) school_tooltip_html(rows[i, ], spec, med, year), character(1))
}

#' @noRd
school_tooltip_html <- function(row, spec, med, year) {
  esc <- htmltools::htmlEscape
  bars <- vapply(seq_len(nrow(spec)), function(j) {
    v <- row[[spec$id[j]]]
    m <- med[[spec$id[j]]]
    gap <- if (j > 1 && spec$kind[j] != spec$kind[j - 1]) " btc-tip-gap" else ""
    sprintf(paste0('<div class="btc-tip-row%s"><span>%s</span><span class="btc-tip-track">%s',
                   '<i class="btc-tip-med" style="left:%.1f%%"></i></span><b>%s</b></div>'),
            gap, esc(spec$label[j]),
            if (is.na(v)) "" else sprintf('<i class="btc-tip-fill %s" style="width:%.1f%%"></i>', spec$kind[j], v),
            if (is.na(m)) -10 else m, fmt_pct(v))
  }, character(1))
  sprintf(paste0('<div class="btc-tip"><div class="btc-tip-name">%s</div><div class="btc-tip-meta">%s · %s',
                 ' · %s</div>%s<div class="btc-tip-foot"><i class="btc-tip-med-key"></i>Ontario school median',
                 "</div></div>"),
          esc(row$name), esc(row$community %||% ""), esc(row$board_name %||% ""), fmt_year(year),
          paste(bars, collapse = ""))
}

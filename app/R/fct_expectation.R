#' What schools in a similar setting achieve (the expectation ribbon)
#'
#' Reads the ribbons the pipeline precomputed: for each value v of the matching variable, the 10/25/50/75/90th
#' percentiles of schools within +/- window points of v. At A's value the ribbon IS A's peer group.
#'
#' @param languages "English", "French" or both: which schools form the comparison group.
#' @param min_n Rows with fewer schools are dropped (the ribbon stops there), `config$rules$ribbon_min_n`.
#' @return data.frame(v, n, p10, p25, p50, p75, p90), ordered by v.
#' @noRd
expectation_ribbon <- function(data, year, subject, languages, min_n) {
  r <- data$ribbons
  r <- r[r$year == year & r$subject == subject & r$languages == language_set_key(languages) & r$n >= min_n, ]
  r <- r[order(r$v), c("v", "n", "p10", "p25", "p50", "p75", "p90")]
  rownames(r) <- NULL
  r
}

#' The ribbon for ANY demographic variable on the x axis
#'
#' The pipeline precomputes it for the peer-matching variable (low income); for the other x-axis choices it is
#' computed here with the same rule (+/- `window` points of v, same languages).
#' @noRd
ribbon_for <- function(data, year, subject, languages, variable, rule, min_n) {
  if (identical(variable, rule$variable)) return(expectation_ribbon(data, year, subject, languages, min_n))
  key <- paste("ribbon", year, subject, paste(sort(languages), collapse = "+"), variable, rule$window, min_n)
  if (!is.null(.data_cache[[key]])) return(.data_cache[[key]])
  rows <- school_year_rows(data, year)
  keep <- rows$has_g6_results & rows$language %in% languages & !is.na(rows[[subject]]) & !is.na(rows[[variable]])
  rows <- rows[keep, ]
  x <- rows[[variable]]
  y <- rows[[subject]]
  out <- do.call(rbind, lapply(0:100, function(v) {
    sel <- abs(x - v) <= rule$window
    if (sum(sel) < min_n) return(NULL)
    q <- stats::quantile(y[sel], c(.1, .25, .5, .75, .9), names = FALSE, type = 7)
    data.frame(v = v, n = sum(sel), p10 = q[1], p25 = q[2], p50 = q[3], p75 = q[4], p90 = q[5])
  }))
  if (is.null(out)) out <- data.frame(v = integer(0), n = integer(0), p10 = numeric(0), p25 = numeric(0),
                                      p50 = numeric(0), p75 = numeric(0), p90 = numeric(0))
  .data_cache[[key]] <- out
  out
}

#' The key the pipeline uses for a set of comparison languages.
#' @noRd
language_set_key <- function(languages) {
  languages <- sort(unique(languages))
  if (identical(languages, c("English", "French"))) "both" else if (length(languages) == 1) languages else
    stop("languages must be English, French or both", call. = FALSE)
}

#' The typical (median) rate at a value of the matching variable; NA where the ribbon has too few schools.
#' @noRd
typical_at <- function(ribbon, value) {
  ribbon$p50[match(round_half_up(value), ribbon$v)]
}

#' How strongly results fall with the matching variable, e.g. typical rate at 5% vs 35% low income.
#' @return c(from = typical rate at `from`, to = typical rate at `to`), NA where unavailable.
#' @noRd
gradient <- function(ribbon, from = 5, to = 35) {
  c(from = typical_at(ribbon, from), to = typical_at(ribbon, to))
}

#' A school's gap to the typical rate of same-language schools in a similar setting (points).
#' @noRd
school_gap <- function(data, school_id, year, subject, rule, min_n) {
  row <- school_year_rows(data, year)
  row <- row[row$school_id == school_id, ]
  if (nrow(row) == 0) return(NA_real_)
  school_gaps(data, row[1, ], year, subject, rule, min_n)
}

#' The same gap for many schools at once (the map's "Gap vs similar" view); the pipeline's region medians are
#' medians of exactly these values.
#' @param rows School rows for `year` (from `school_year_rows()`), with language, the subject and `rule$variable`.
#' @return One gap per row, NA without a result or where fewer than `min_n` similar schools exist.
#' @noRd
school_gaps <- function(data, rows, year, subject, rule, min_n) {
  lang <- ifelse(rows$language %in% c("English", "French"), rows$language, "English")
  typical <- rep(NA_real_, nrow(rows))
  for (l in unique(lang)) {
    rib <- expectation_ribbon(data, year, subject, l, min_n)
    typical[lang == l] <- typical_at(rib, rows[[rule$variable]][lang == l])
  }
  rows[[subject]] - typical
}

#' Round half up, as the pipeline does when looking up a value in the ribbon table.
#' @noRd
round_half_up <- function(x) floor(x + 0.5)

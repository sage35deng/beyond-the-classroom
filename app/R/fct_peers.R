#' School A's income peers
#'
#' Schools in a similar socioeconomic setting: same comparison language(s), and a value of the matching variable
#' (low-income share) within +/- `rule$window` points of A's, inclusive. A is excluded. The matching basis is
#' A's value in `base_year`, so it stays fixed when the year or the x-axis variable changes.
#'
#' @param data Loaded data (`load_app_data()`).
#' @param year School year whose results are compared.
#' @param subject Subject id, e.g. "g6_math".
#' @param school_id School A.
#' @param languages "English", "French" or both.
#' @param rule `config$rules$peer` (variable, window, min_peers).
#' @param base_year Year whose value of the matching variable defines the window (default: `year`).
#' @return A list:
#'   * `school`: A's row (or NULL if A has no row that year);
#'   * `base`, `lo`, `hi`: the matching window;
#'   * `candidates`: every peer school with Grade 6 results, ordered by |difference|, then name, then id;
#'   * `valid`: the candidates with a result in `subject`, plus `n_valid` and `median`;
#'   * `gap`: A's result minus the peer median;
#'   * `percentile`: the share of valid peers below A, 0-100;
#'   * `small`: fewer valid peers than `rule$min_peers`;
#'   * `mixed_languages`: both languages selected.
#' @noRd
peer_group <- function(data, year, subject, school_id, languages, rule, base_year = year) {
  var <- rule$variable
  rows <- school_year_rows(data, year)
  base_row <- school_year_rows(data, base_year)
  base <- base_row[[var]][base_row$school_id == school_id][1]
  if (length(base) == 0 || is.na(base)) {
    stop("School ", school_id, " has no ", var, " value in ", base_year, call. = FALSE)
  }
  lo <- base - rule$window
  hi <- base + rule$window

  cand <- rows[rows$has_g6_results & rows$school_id != school_id & rows$language %in% languages &
                 !is.na(rows[[var]]) & rows[[var]] >= lo & rows[[var]] <= hi, ]
  cand$difference <- abs(cand[[var]] - base)
  cand <- cand[order(cand$difference, cand$name, cand$school_id, method = "radix"), ]
  valid <- cand[!is.na(cand[[subject]]), ]

  a <- rows[rows$school_id == school_id, ]
  a <- if (nrow(a) == 0) NULL else a[1, ]
  a_value <- if (is.null(a)) NA_real_ else a[[subject]]
  med <- if (nrow(valid) > 0) stats::median(valid[[subject]]) else NA_real_

  list(
    school = a, base = base, lo = lo, hi = hi,
    candidates = cand, valid = valid, n_valid = nrow(valid), median = med,
    gap = a_value - med,
    percentile = if (nrow(valid) > 0 && !is.na(a_value)) round(100 * mean(valid[[subject]] < a_value)) else NA_real_,
    small = nrow(valid) < rule$min_peers,
    mixed_languages = all(c("English", "French") %in% languages)
  )
}

#' One year's school rows: measures joined to the fixed school facts (name, language, board ...).
#' @noRd
school_year_rows <- function(data, year) {
  m <- data$measures[data$measures$year == year, ]
  keep <- c("school_id", "name", "language", "board_name", "community", "municipality", "school_type", "grade_range",
            "latitude", "longitude")
  s <- data$schools[, intersect(keep, names(data$schools))]
  merge(m, s, by = "school_id", all.x = TRUE, sort = FALSE)
}

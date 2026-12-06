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

#' Schools to pick B from: every school with Grade 6 results in the comparison language(s), narrowed by any of
#' three independent filters
#'
#' * `"income"`: low-income share within +/- `window` points of A's (the income-peer rule);
#' * `"language"`: share whose first language is not English within +/- `window` points of A's;
#' * `"region"`: in A's Discover Ontario region.
#'
#' With no filter every school is listed. A is excluded. Schools closest to A on the active similarity filters
#' come first (sum of the absolute differences), then by name and school number.
#' @param filters Any of "income", "language", "region".
#' @return A list: `rows` (the schools), `a` (A's row, NULL if A has no row that year) and `ranges`, the
#'   inclusive c(lo, hi) window of each similarity variable (NA where A has no value).
#' @noRd
peer_finder <- function(data, year, school_id, languages, filters, window,
                        variables = c(income = "pct_low_income", language = "pct_first_lang_not_english")) {
  rows <- school_year_rows(data, year)
  a <- rows[rows$school_id == school_id, ]
  a <- if (nrow(a) == 0) NULL else a[1, ]
  ranges <- lapply(variables, function(v) {
    base <- if (is.null(a)) NA_real_ else a[[v]]
    c(base - window, base + window)
  })
  out <- rows[rows$has_g6_results & rows$school_id != school_id & rows$language %in% languages, ]
  distance <- rep(0, nrow(out))
  for (f in intersect(filters, names(variables))) {
    v <- out[[variables[[f]]]]
    r <- ranges[[f]]
    keep <- !is.na(v) & !is.na(r[1]) & v >= r[1] & v <= r[2]
    out <- out[keep, ]
    distance <- distance[keep] + abs(v[keep] - mean(r))
  }
  if ("region" %in% filters) {
    keep <- !is.null(a) & out$region_id %in% a$region_id
    out <- out[keep, ]
    distance <- distance[keep]
  }
  out <- out[order(distance, out$name, out$school_id, method = "radix"), ]
  rownames(out) <- NULL
  list(rows = out, a = a, ranges = ranges)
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

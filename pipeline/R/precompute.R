# Everything that doesn't depend on the user's clicks is computed here, once, so the app only looks it up.

#' Expectation ribbons: for each year x subject x comparison language set x low-income value v (0-100),
#' the rates of schools whose low-income share is within +/- window points of v.
#' At A's low-income value this IS A's income-peer group (same rule, same window).
#' @return tibble(year, subject, languages, v, n, p10, p25, p50, p75, p90). Quantiles are kept for every n;
#'   the app and the summaries only use rows with n >= rules$ribbon_min_n.
compute_ribbons <- function(df, subjects, rules) {
  var <- rules$peer$variable
  w <- rules$peer$window
  sets <- list(English = "English", French = "French", both = c("English", "French"))
  grid <- expand.grid(year = sort(unique(df$year)), subject = subjects, languages = names(sets),
                      stringsAsFactors = FALSE)
  rows <- lapply(seq_len(nrow(grid)), function(k) {
    g <- grid[k, ]
    d <- df[df$year == g$year & df$school_language %in% sets[[g$languages]] &
              !is.na(df[[g$subject]]) & !is.na(df[[var]]), ]
    x <- d[[var]]
    y <- d[[g$subject]]
    stats <- t(vapply(0:100, function(v) {
      sel <- abs(x - v) <= w
      c(v = v, n = sum(sel), q5(y[sel]))
    }, numeric(7)))
    tibble::tibble(year = g$year, subject = g$subject, languages = g$languages, tibble::as_tibble(stats))
  })
  out <- dplyr::bind_rows(rows)
  out$v <- as.integer(out$v)
  out$n <- as.integer(out$n)
  out
}

#' Each school's rate minus the typical rate of same-language schools in a similar setting (points).
#' NA where the ribbon has fewer than ribbon_min_n schools.
gap_to_similar <- function(df, ribbons, subject, rules) {
  var <- rules$peer$variable
  lang <- ifelse(df$school_language %in% c("English", "French"), df$school_language, "English")
  v <- round_half_up(df[[var]])
  rib <- ribbons[ribbons$subject == subject & ribbons$n >= rules$ribbon_min_n, ]
  typical <- rib$p50[match(paste(df$year, lang, v), paste(rib$year, rib$languages, rib$v))]
  df[[subject]] - typical
}

#' Summaries per area (Ontario, each region, each city) x year x subject:
#' quantiles of school rates, share below the threshold, median gap to similar settings, weighted mean, context.
compute_summaries <- function(df, ribbons, subjects, rules) {
  thr <- rules$struggling_threshold
  var <- rules$peer$variable
  long <- dplyr::bind_rows(lapply(subjects, function(s) {
    tibble::tibble(year = df$year, subject = s, value = df[[s]], gap = gap_to_similar(df, ribbons, s, rules),
                   enrolment = df$enrolment, context = df[[var]], region_id = df$region_id, place_id = df$place_id)
  }))
  long <- long[!is.na(long$value), ]
  by_level <- list(
    ontario = dplyr::mutate(long, area_id = "ON"),
    region = dplyr::mutate(long, area_id = .data$region_id),
    city = dplyr::mutate(long, area_id = .data$place_id)
  )
  dplyr::bind_rows(lapply(names(by_level), function(level) {
    by_level[[level]] |>
      dplyr::filter(!is.na(.data$area_id)) |>
      dplyr::group_by(.data$area_id, .data$year, .data$subject) |>
      dplyr::summarise(
        n = dplyr::n(),
        p10 = stats::quantile(.data$value, .1, type = 7, names = FALSE),
        p25 = stats::quantile(.data$value, .25, type = 7, names = FALSE),
        p50 = stats::median(.data$value),
        p75 = stats::quantile(.data$value, .75, type = 7, names = FALSE),
        p90 = stats::quantile(.data$value, .9, type = 7, names = FALSE),
        n_below = sum(.data$value < thr),
        share_below = mean(.data$value < thr),
        gap_median = stats::median(.data$gap, na.rm = TRUE),
        enrolment_weighted_mean = {
          ok <- !is.na(.data$enrolment)
          if (any(ok)) sum(.data$value[ok] * .data$enrolment[ok]) / sum(.data$enrolment[ok]) else NA_real_
        },
        context_median = stats::median(.data$context, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::mutate(level = level, .before = 1)
  })) |>
    dplyr::mutate(gap_median = ifelse(is.nan(.data$gap_median), NA_real_, .data$gap_median))
}

#' A's income peers (the app's fct_peers() in M2 must give the same numbers; used here as a check).
peer_group <- function(df, year, subject, school_id, base, languages, rules) {
  var <- rules$peer$variable
  w <- rules$peer$window
  d <- df[df$year == year & df$school_number != school_id & df$school_language %in% languages &
            !is.na(df[[var]]) & df[[var]] >= base - w & df[[var]] <= base + w, ]
  valid <- d[[subject]][!is.na(d[[subject]])]
  list(candidates = nrow(d[d$has_g6_results, ]), n_valid = length(valid), median = stats::median(valid))
}

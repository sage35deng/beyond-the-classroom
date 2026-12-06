#' Rows of the region profile (Figure 1 right panel), for Ontario's regions or one region's cities
#'
#' Reads the summaries the pipeline precomputed and adds names and a trend.
#'
#' @param region_id NULL = all regions; a region id = the cities (places) in that region.
#' @param sort "median" (low first), "need" (share below the threshold, high first), "resid" (gap to similar
#'   settings, low first) or "trend" (change in median since the first year, low first). Ties go by name.
#' @return data.frame(area_id, name, short, n, p10, p25, p50, p75, p90, n_below, share_below, gap_median,
#'   enrolment_weighted_mean, context_median, trend_change), one row per area with results.
#' @noRd
profile_rows <- function(data, subject, year, region_id = NULL, sort = c("median", "need", "resid", "trend")) {
  sort <- match.arg(sort)
  level <- if (is.null(region_id)) "region" else "city"
  s <- area_summaries(data, level, year, subject)
  if (level == "city") s <- s[s$area_id %in% places_in_region(data, region_id), ]
  if (nrow(s) == 0) return(s)

  names_tbl <- area_names(data, level)
  s$name <- names_tbl$name[match(s$area_id, names_tbl$area_id)]
  s$short <- names_tbl$short[match(s$area_id, names_tbl$area_id)]
  tr <- area_trend(data, level, s$area_id, subject)
  first <- tr[!duplicated(tr$area_id), ]
  s$trend_change <- s$p50 - first$p50[match(s$area_id, first$area_id)]

  key <- switch(sort,
    need = -s$share_below,
    resid = s$gap_median,
    median = s$p50,
    trend = s$trend_change
  )
  s <- s[order(key, s$name, method = "radix", na.last = TRUE), ]
  rownames(s) <- NULL
  s
}

#' Precomputed summaries for every area at one level ("ontario", "region", "city").
#' @noRd
area_summaries <- function(data, level, year, subject) {
  s <- data$summaries
  s[s$level == level & s$year == year & s$subject == subject, setdiff(names(s), c("level", "year", "subject"))]
}

#' Ontario-wide reference values (the dotted lines in the profile).
#' @noRd
ontario_summary <- function(data, year, subject) {
  area_summaries(data, "ontario", year, subject)
}

#' Median per year for some areas (sparklines, trend sorting). Years with repeated results are flagged.
#' @return data.frame(area_id, year, p50, n, carried_forward), ordered by area and year.
#' @noRd
area_trend <- function(data, level, area_ids, subject) {
  s <- data$summaries
  t <- s[s$level == level & s$area_id %in% area_ids & s$subject == subject, c("area_id", "year", "p50", "n")]
  t$carried_forward <- t$year %in% carried_forward_years(data)
  t <- t[order(t$area_id, t$year), ]
  rownames(t) <- NULL
  t
}

#' Display names for areas at a level.
#' @noRd
area_names <- function(data, level) {
  if (level == "region") {
    data.frame(area_id = data$regions$region_id, name = data$regions$region, short = data$regions$short)
  } else if (level == "city") {
    data.frame(area_id = data$places$place_id, name = data$places$name, short = data$places$name)
  } else {
    data.frame(area_id = "ON", name = "Ontario", short = "Ontario")
  }
}

# Data checks. The export step depends on these, so files for the app are never written if a check fails.
# The expected numbers come from a worked example checked by hand and from an earlier, independent Python build.

run_checks <- function(df, places, summaries, ribbons, cfg) {
  rules <- cfg$rules
  pct <- unname(unlist(cfg$columns))
  out <- list()
  add <- function(check, expected, actual, tol = 0) {
    pass <- isTRUE(all(abs(as.numeric(actual) - as.numeric(expected)) <= tol))
    out[[length(out) + 1]] <<- tibble::tibble(check = check, expected = paste(expected, collapse = " / "),
                                              actual = paste(round(actual, 2), collapse = " / "), pass = pass)
  }

  add("percentages outside 0-100", 0, sum(df[pct] < 0 | df[pct] > 100, na.rm = TRUE))
  results <- grep(cfg$result_columns, pct, value = TRUE)
  add("EQAO results still stored as proportions (0 < value <= 1)", 0,
      sum(as.matrix(df[results]) > 0 & as.matrix(df[results]) <= 1, na.rm = TRUE))
  # 2019-20 repeats 2018-19 (no testing): once every result is on the same scale the two years agree
  same <- function(yr) {
    m <- merge(df[df$year == "2018-2019", c("school_number", "g6_math")],
               df[df$year == yr, c("school_number", "g6_math")], by = "school_number")
    m <- m[!is.na(m$g6_math.x) & !is.na(m$g6_math.y), ]
    mean(m$g6_math.x == m$g6_math.y)
  }
  add("2019-20 Grade 6 math identical to 2018-19 (share, at least 0.99)", 1, same("2019-2020"), tol = 0.01)
  add("census subdivisions (places) in Ontario", 577, nrow(places))
  add("places without a region", 0, sum(is.na(places$region_id)))
  add("school rows without a region", 0, sum(is.na(df$region_id)))
  add("located rows outside every place (snapped to nearest)", 0, sum(df$geo_method %in% "nearest place (shoreline)"))
  add("regions with at least one place", 15, dplyr::n_distinct(places$region_id))

  # the worked example: Queen Victoria (A, Hamilton) and Valley Park (B, Toronto), Grade 6 Math
  a <- "548172"
  b <- "569135"
  val <- function(id, yr, s) df[[s]][df$school_number == id & df$year == yr]
  add("A math 2023-24 / 2024-25", c(15, 14), c(val(a, "2023-2024", "g6_math"), val(a, "2024-2025", "g6_math")))
  add("B math 2023-24 / 2024-25", c(24, 28), c(val(b, "2023-2024", "g6_math"), val(b, "2024-2025", "g6_math")))
  base <- val(a, "2023-2024", rules$peer$variable)
  add("A low income 2023-24 (peer window centre)", 28, base)
  for (spec in list(list("English", 2023, 79, 26), list("English", 2024, 86, 32),
                    list(c("English", "French"), 2023, 84, 26.5), list(c("English", "French"), 2024, 92, 33))) {
    yr <- sprintf("%d-%d", spec[[2]], spec[[2]] + 1)
    p <- peer_group(df, yr, "g6_math", a, base, spec[[1]], rules)
    add(sprintf("peers of A, %s, %s: valid n / median", paste(spec[[1]], collapse = "+"), yr),
        c(spec[[3]], spec[[4]]), c(p$n_valid, p$median))
  }

  # expectation ribbon and region profile numbers shown in the figures
  rib <- ribbons[ribbons$year == "2023-2024" & ribbons$subject == "g6_math" & ribbons$languages == "English", ]
  add("typical Math 2023-24 at 5% / 35% low income", c(50, 22), rib$p50[match(c(5, 35), rib$v)], tol = 0.5)
  gap <- function(region) {
    summaries$gap_median[summaries$level == "region" & summaries$area_id == region &
                           summaries$year == "2024-2025" & summaries$subject == "g6_reading"]
  }
  add("Reading 2024-25 gap vs similar: Northeast / Niagara", c(-7, 8), c(gap("13a"), gap("2")), tol = 0.5)

  res <- dplyr::bind_rows(out)
  if (!all(res$pass)) {
    print(res[!res$pass, ], width = Inf)
    stop(sum(!res$pass), " data check(s) failed - nothing exported. See above.", call. = FALSE)
  }
  res
}

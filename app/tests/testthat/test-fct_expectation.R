d <- load_app_data()
cfg <- load_app_config()
min_n <- cfg$rules$ribbon_min_n

test_that("the ribbon gives the Figure 2 gradient (typical Math 50% at 5% low income -> 22% at 35%)", {
  rib <- expectation_ribbon(d, "2023-2024", "g6_math", "English", min_n)
  expect_equal(unname(gradient(rib)), c(50, 22))
  expect_true(all(rib$n >= min_n))
  expect_equal(range(rib$v), c(0, 35))                 # stops where fewer than 15 similar schools exist
  expect_true(all(rib$p10 <= rib$p25 & rib$p25 <= rib$p50 & rib$p50 <= rib$p75 & rib$p75 <= rib$p90))
})

test_that("at A's low-income value the ribbon median IS A's peer median", {
  rib <- expectation_ribbon(d, "2023-2024", "g6_math", "English", min_n)
  p <- peer_group(d, "2023-2024", "g6_math", "548172", "English", cfg$rules$peer)
  # the ribbon at v = 28 includes A itself; the peer group excludes A, so compare with A added back
  with_a <- stats::median(c(p$valid$g6_math, p$school$g6_math))
  expect_equal(typical_at(rib, 28), with_a)
})

test_that("a school's gap uses same-language schools", {
  expect_equal(school_gap(d, "548172", "2023-2024", "g6_math", cfg$rules$peer, min_n), -11)
})

test_that("comparison language sets map to the pipeline's keys", {
  expect_equal(language_set_key("English"), "English")
  expect_equal(language_set_key(c("French", "English")), "both")
  expect_error(language_set_key(character(0)))
})

test_that("round half up matches the pipeline", {
  expect_equal(round_half_up(c(27.5, 28.4, 0.5, 2.5)), c(28, 28, 1, 3))
})

test_that("ribbon_for uses the precomputed ribbon for the peer variable and computes others live", {
  d <- load_app_data()
  cfg <- load_app_config()
  rule <- cfg$rules$peer
  pre <- ribbon_for(d, "2023-2024", "g6_math", "English", rule$variable, rule, cfg$rules$ribbon_min_n)
  expect_equal(pre, expectation_ribbon(d, "2023-2024", "g6_math", "English", cfg$rules$ribbon_min_n))
  live <- ribbon_for(d, "2023-2024", "g6_math", "English", "pct_parents_no_degree", rule, cfg$rules$ribbon_min_n)
  expect_named(live, c("v", "n", "p10", "p25", "p50", "p75", "p90"))
  expect_true(nrow(live) > 20)
  expect_true(all(live$n >= cfg$rules$ribbon_min_n))
  expect_true(all(live$p10 <= live$p50 & live$p50 <= live$p90))
  # cached: the second call returns the identical object
  expect_identical(ribbon_for(d, "2023-2024", "g6_math", "English", "pct_parents_no_degree", rule,
                              cfg$rules$ribbon_min_n), live)
})

test_that("school gaps for many schools match the one-school gap and the pipeline's region medians", {
  rows <- school_year_rows(d, "2023-2024")
  g <- school_gaps(d, rows, "2023-2024", "g6_math", cfg$rules$peer, min_n)
  expect_equal(g[rows$school_id == "548172"], -11)                     # Queen Victoria, the worked example
  some <- rows$school_id[which(!is.na(g))[1:5]]
  expect_equal(g[match(some, rows$school_id)],
               vapply(some, function(id) school_gap(d, id, "2023-2024", "g6_math", cfg$rules$peer, min_n), 0),
               ignore_attr = TRUE)
  # the map's region colours (median gap) and its school colours (each gap) come from the same numbers
  s <- area_summaries(d, "region", "2023-2024", "g6_math")
  for (r in c("3", "13c", "5")) {
    in_r <- rows$region_id %in% r
    expect_equal(stats::median(g[in_r], na.rm = TRUE), s$gap_median[s$area_id == r], info = r)
  }
})

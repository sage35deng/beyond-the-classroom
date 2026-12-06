d <- load_app_data()
cfg <- load_app_config()

test_that("results years skip the carried-forward pandemic years", {
  expect_equal(results_years(d, "2024-2025"), list(source = "2024-2025", previous = "2023-2024"))
  expect_equal(results_years(d, "2021-2022"), list(source = "2021-2022", previous = "2018-2019"))
  expect_equal(results_years(d, "2020-2021"), list(source = "2018-2019", previous = "2017-2018"))
  expect_true(is.na(results_years(d, "2017-2018")$previous))
})

test_that("the school tooltip shows concrete values: school, Ontario median, gap vs similar, change", {
  rows <- school_year_rows(d, "2024-2025")
  rows <- rows[rows$has_g6_results & !is.na(rows$g6_reading), ][1:3, ]
  tips <- school_tooltips(d, rows, "2024-2025", cfg)
  expect_length(tips, 3)
  med <- ontario_medians(d, "2024-2025", "g6_reading")
  expect_match(tips[1], fmt_pct(med[["g6_reading"]]), fixed = TRUE)
  gap <- school_gaps(d, rows[1, ], "2024-2025", "g6_reading", cfg$rules$peer, cfg$rules$ribbon_min_n)
  expect_match(tips[1], paste0(fmt_signed(gap), "%"), fixed = TRUE)
  prev <- d$measures[d$measures$year == "2023-2024" & d$measures$school_id == rows$school_id[1], "g6_reading"]
  change <- paste0(fmt_signed(rows$g6_reading[1] - prev), "%")
  if (length(prev) == 1 && !is.na(prev)) expect_match(tips[1], change, fixed = TRUE)
  expect_match(tips[1], "vs ’23–24", fixed = TRUE)
  expect_match(tips[1], rows$language[1], fixed = TRUE)
  expect_no_match(tips[1], "carried forward")
})

test_that("carried-forward years say so", {
  rows <- school_year_rows(d, "2020-2021")
  rows <- rows[rows$has_g6_results, ][1, ]
  tip <- school_tooltips(d, rows, "2020-2021", cfg)
  expect_match(tip, "carried forward from 2018–19", fixed = TRUE)
  expect_match(tip, "vs ’17–18", fixed = TRUE)
})

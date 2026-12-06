test_that("ordinal suffixes follow English rules", {
  expect_equal(vapply(c(1, 2, 3, 4, 11, 12, 13, 20, 21, 22, 101, 111), ordinal, ""),
               c("1st", "2nd", "3rd", "4th", "11th", "12th", "13th", "20th", "21st", "22nd", "101st", "111th"))
  expect_equal(ordinal(NA), "–")
})

test_that("the ribbon plot builds with and without school A", {
  d <- load_app_data()
  cfg <- load_app_config()
  rib <- expectation_ribbon(d, "2023-2024", "g6_math", "English", cfg$rules$ribbon_min_n)
  pts <- data.frame(school_id = c("1", "2"), x = c(10, 30), y = c(60, 30), tip = c("a", "b"))
  p0 <- ribbon_plot(rib, pts, NULL, "Low income", "Math", 75, 15, "", cfg)
  expect_s3_class(p0, "ggplot")
  a <- list(x = 28, y = 15, typical = 26, label = "A: 15%", lo = 23, hi = 33)
  p1 <- ribbon_plot(rib, pts, a, "Low income", "Math", 75, 15, "Typical Math: 50% -> 22%", cfg)
  expect_gt(length(p1$layers), length(p0$layers))
  expect_no_error(ggplot2::ggplot_build(p1))
  # an empty ribbon (too few schools) still draws the axes and the dots
  expect_no_error(ggplot2::ggplot_build(ribbon_plot(rib[0, ], pts, a, "x", "y", 75, 15, "", cfg)))
})

test_that("the chart zooms to what it draws", {
  # French reading, high results (Iroquois Falls 2022-23): ribbon 92-100% up to 25% low income, one school at 88%
  rib <- data.frame(v = 0:25, n = 20, p10 = 92, p25 = 95, p50 = 98, p75 = 100, p90 = 100)
  pts <- data.frame(school_id = "1", x = 15, y = 88, tip = "")
  a <- list(x = 15, y = 88, typical = 97, lo = 10, hi = 20)
  v <- ribbon_view(rib, pts, a, 75, 15)
  expect_equal(v$x, c(0, 30))
  expect_equal(v$y, c(80, 100))
  expect_equal(v$y_breaks, seq(80, 100, 5))
  expect_no_warning(ggplot2::ggplot_build(ribbon_plot(rib, pts, a, "x", "y", 75, 15, "", cfg <- load_app_config())))

  # English math spreads over most of the range: the full 0-100% stays
  d <- load_app_data()
  wide <- expectation_ribbon(d, "2023-2024", "g6_math", "English", cfg$rules$ribbon_min_n)
  pts2 <- data.frame(school_id = c("1", "2"), x = c(10, 60), y = c(2, 97), tip = "")
  v2 <- ribbon_view(wide, pts2, NULL, 75, 15)
  expect_equal(v2$y, c(0, 100))
  expect_equal(v2$x, c(0, 75))                                         # a dot at 60% needs the full width
  # nothing to draw: the full axes
  expect_equal(ribbon_view(rib[0, ], pts[0, ], NULL, 75, 15)$y, c(0, 100))
})

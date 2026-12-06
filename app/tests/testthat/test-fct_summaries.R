d <- load_app_data()

test_that("the region profile reproduces Figure 1 (Grade 6 Reading, 2024-25)", {
  pr <- profile_rows(d, "g6_reading", "2024-2025", sort = "need")
  expect_equal(nrow(pr), 15)
  expect_equal(pr$area_id[1], "13b")                         # Algoma: most schools below 50%
  row <- function(id) pr[pr$area_id == id, ]
  expect_equal(row("13b")$n, 42)
  expect_equal(round(100 * row("13b")$share_below), 7)
  expect_equal(row("13a")$gap_median, -7)                     # Northeast: below similar settings
  expect_equal(row("2")$gap_median, 8)                        # Niagara: above similar settings
  expect_equal(row("2")$p50, 95)
})

test_that("Ontario reference values match Figure 1's dotted lines", {
  on <- ontario_summary(d, "2024-2025", "g6_reading")
  expect_equal(on$p50, 88)
  expect_equal(round(100 * on$share_below), 1)
  expect_equal(on$n, 3234)
})

test_that("drilling into a region lists its cities (Figure 1b)", {
  pc <- profile_rows(d, "g6_reading", "2024-2025", region_id = "5")
  expect_setequal(pc$name, c("Toronto", "Mississauga", "Brampton"))
  expect_equal(pc$n[match(c("Toronto", "Mississauga", "Brampton"), pc$name)], c(485, 112, 102))
  expect_equal(pc$gap_median[match(c("Toronto", "Brampton"), pc$name)], c(1, -4))
})

test_that("every sort order works and is deterministic", {
  for (s in c("need", "resid", "median", "trend")) {
    a <- profile_rows(d, "g6_math", "2023-2024", sort = s)
    b <- profile_rows(d, "g6_math", "2023-2024", sort = s)
    expect_identical(a$area_id, b$area_id, info = s)
  }
  r <- profile_rows(d, "g6_math", "2023-2024", sort = "resid")
  expect_false(is.unsorted(r$gap_median, na.rm = TRUE))
})

test_that("trends cover every year and flag the repeated COVID years", {
  t <- area_trend(d, "region", "3", "g6_reading")
  expect_equal(t$year, d$years)
  expect_equal(t$year[t$carried_forward], c("2019-2020", "2020-2021"))
})

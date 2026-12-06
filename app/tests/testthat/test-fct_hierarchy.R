d <- load_app_data()

test_that("places belong to one region and the breadcrumb follows Ontario > region > city", {
  expect_equal(region_of_place(d, "3525005"), "3")
  bc <- breadcrumb(d, place_id = "3525005")
  expect_equal(bc$level, c("ontario", "region", "city"))
  expect_equal(bc$label, c("Ontario", "Hamilton, Halton and Brant", "Hamilton"))
  expect_equal(breadcrumb(d)$label, "Ontario")
})

test_that("a region's places all have schools, and Hamilton Township is not in Hamilton's region", {
  ids <- places_in_region(d, "3")
  expect_true("3525005" %in% ids)
  expect_false("3514019" %in% ids)                       # Hamilton Township, Northumberland (region 8)
  expect_true(all(ids %in% d$schools$place_id))
})

test_that("schools in an area are filtered by place, region and subject", {
  gta <- schools_in_area(d, "2024-2025", region_id = "5", with_results_in = "g6_reading")
  expect_equal(nrow(gta), 699)
  ham <- schools_in_area(d, "2023-2024", place_id = "3525005")
  expect_true("548172" %in% ham$school_id)
  expect_true(all(ham$place_id == "3525005"))
})

test_that("a school record has everything the school card needs", {
  r <- school_record(d, "548172", "2023-2024")
  expect_equal(r$name, "Queen Victoria Elementary Public School")
  expect_equal(r$municipality, "Hamilton")
  expect_equal(r$region, "Hamilton, Halton and Brant")
  expect_equal(c(r$g6_reading, r$g6_writing, r$g6_math, r$pct_low_income), c(70, 63, 15, 28))
  expect_null(school_record(d, "548172", "1999-2000"))
})

test_that("zoom-out excess counts zoom steps past the area (one step = twice as wide)", {
  area <- c(-80, 43, -79, 44)
  expect_equal(zoom_out_excess(area, area), 0)
  # a view twice as wide and twice as tall (in Mercator) is one step out
  merc <- function(lat) log(tan(pi / 4 + lat * pi / 360))
  inv <- function(y) (2 * atan(exp(y)) - pi / 2) * 180 / pi
  mid <- (merc(43) + merc(44)) / 2
  h <- merc(44) - merc(43)
  view <- c(-80.5, inv(mid - h), -78.5, inv(mid + h))
  expect_equal(zoom_out_excess(view, area), 1, tolerance = 1e-9)
  # the tighter dimension decides: wide but not tall is not "zoomed out"
  expect_equal(zoom_out_excess(c(-84, 43, -75, 44), area), 0, tolerance = 1e-9)
  expect_lt(zoom_out_excess(c(-79.6, 43.4, -79.4, 43.6), area), 0)
  expect_true(is.na(zoom_out_excess(c(NA, 1, 2, 3), area)))
})

test_that("zooming out past the threshold goes up, never above Ontario", {
  th <- list(region = 1.25, city = 1.5)
  area <- c(-80, 43, -79, 44)
  far <- c(-83, 41.5, -76, 45.5)          # about 2.4 steps out
  near <- c(-80.4, 42.8, -78.6, 44.2)     # under one step out
  expect_true(zoom_out_goes_up("city", far, area, th))
  expect_true(zoom_out_goes_up("region", far, area, th))
  expect_false(zoom_out_goes_up("city", near, area, th))
  expect_false(zoom_out_goes_up("ontario", far, area, th))
  # at the minimum zoom, half the threshold is enough (large regions on small screens)
  mid <- c(-80.9, 42.6, -78.1, 44.4)
  expect_false(zoom_out_goes_up("region", mid, area, th))
  expect_true(zoom_out_goes_up("region", mid, area, th, at_min_zoom = TRUE))
})

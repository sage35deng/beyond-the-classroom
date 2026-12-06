d <- load_app_data()
cfg <- load_app_config()

test_that("the region profile builds for regions and for a region's cities", {
  r <- profile_rows(d, "g6_reading", "2024-2025")
  p <- profile_plot(r, area_trend(d, "region", r$area_id, "g6_reading"), ontario_summary(d, "2024-2025", "g6_reading"),
                    "Ontario", cfg, badges = r$area_id)
  expect_s3_class(p, "patchwork")
  expect_silent(ggplot2::ggplot_build(p[[2]]))

  c5 <- profile_rows(d, "g6_math", "2023-2024", region_id = "5")
  ref <- area_summaries(d, "region", "2023-2024", "g6_math")
  p2 <- profile_plot(c5, area_trend(d, "city", c5$area_id, "g6_math"), ref[ref$area_id == "5", ], "GTA", cfg)
  expect_s3_class(p2, "patchwork")
})

test_that("the Trend column is only drawn when asked for", {
  r <- profile_rows(d, "g6_reading", "2024-2025")
  ref <- ontario_summary(d, "2024-2025", "g6_reading")
  without <- profile_plot(r, NULL, ref, "Ontario", cfg, badges = r$area_id)
  with <- profile_plot(r, area_trend(d, "region", r$area_id, "g6_reading"), ref, "Ontario", cfg, badges = r$area_id)
  expect_length(without, 4)
  expect_length(with, 5)
  expect_equal(with[[5]]$labels$title, "Trend")
})

test_that("every row is a hover/click target carrying its area id", {
  r <- profile_rows(d, "g6_reading", "2024-2025")
  p <- profile_plot(r, area_trend(d, "region", r$area_id, "g6_reading"), ontario_summary(d, "2024-2025", "g6_reading"),
                    "Ontario", cfg, badges = r$area_id)
  layer_ids <- lapply(p[[2]]$layers, function(l) l$data$area_id)
  expect_true(any(vapply(layer_ids, function(ids) setequal(ids, r$area_id), logical(1))))
})

test_that("the dotted reference lines carry their values", {
  r <- profile_rows(d, "g6_reading", "2024-2025")
  ref <- ontario_summary(d, "2024-2025", "g6_reading")
  p <- profile_plot(r, NULL, ref, "Ontario", cfg, badges = r$area_id)
  labels_in <- function(panel) {
    unlist(lapply(panel$layers, function(l) if (inherits(l$geom, "GeomText")) l$aes_params$label))
  }
  expect_true(paste("Ontario", fmt_pct(ref$p50)) %in% labels_in(p[[2]]))
  expect_true(any(startsWith(labels_in(p[[3]]), "Ontario ")))
  # listing a region's cities: the reference is the region
  c3 <- profile_rows(d, "g6_reading", "2024-2025", region_id = "3")
  s <- area_summaries(d, "region", "2024-2025", "g6_reading")
  p3 <- profile_plot(c3, NULL, s[s$area_id == "3", ], "Hamilton, Halton and Brant", cfg)
  expect_true(any(startsWith(labels_in(p3[[2]]), "Region ")))
  expect_no_warning(ggplot2::ggplot_build(p[[2]]))
})

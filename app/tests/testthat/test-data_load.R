test_that("the data contract loads with the expected shape", {
  d <- load_app_data()
  m <- d$manifest
  expect_s3_class(d, "btc_data")
  expect_equal(nrow(d$schools), m$counts$schools)
  expect_equal(nrow(d$measures), m$counts$measures)
  expect_equal(nrow(d$places), 577)
  expect_equal(nrow(d$regions), 15)
  expect_equal(d$years[1], "2017-2018")
  expect_equal(latest_year(d), "2024-2025")
  expect_setequal(carried_forward_years(d), c("2019-2020", "2020-2021"))
  expect_true(all(c("school_id", "language", "place_id", "region_id") %in% names(d$schools)))
  expect_true(all(c("school_id", "year", "g6_math", "pct_low_income") %in% names(d$measures)))
  expect_true(all(d$places$region_id %in% d$regions$region_id))
  expect_equal(sf::st_crs(d$places)$epsg, 4326L)
})

test_that("every subject and variable in the app settings exists in the data", {
  d <- load_app_data()
  cfg <- load_app_config()
  expect_true(all(ids_of(cfg$subjects) %in% names(d$measures)))
  expect_true(all(ids_of(cfg$variables) %in% names(d$measures)))
  expect_true(all(ids_of(cfg$subjects) %in% unique(d$ribbons$subject)))
})

test_that("the worked example is in the data", {
  d <- load_app_data()
  rate <- function(id, yr) d$measures$g6_math[d$measures$school_id == id & d$measures$year == yr]
  expect_equal(c(rate("548172", "2023-2024"), rate("548172", "2024-2025")), c(15, 14))
  expect_equal(c(rate("569135", "2023-2024"), rate("569135", "2024-2025")), c(24, 28))
})

test_that("a data contract from a different schema version is refused", {
  tmp <- withr::local_tempdir()
  file.copy(list.files(app_sys("extdata"), full.names = TRUE), tmp)
  m <- yaml::read_yaml(file.path(tmp, "manifest.yml"))
  m$schema_version <- 99L
  yaml::write_yaml(m, file.path(tmp, "manifest.yml"))
  expect_error(load_app_data(tmp, refresh = TRUE), "schema version")
})

test_that("a data file edited after export is refused", {
  tmp <- withr::local_tempdir()
  file.copy(list.files(app_sys("extdata"), full.names = TRUE), tmp)
  cat("x", file = file.path(tmp, "ribbons.parquet"), append = TRUE)
  expect_error(load_app_data(tmp, refresh = TRUE), "changed since")
})

test_that("links only accept years, places and schools that exist in the data", {
  d <- load_app_data()
  cfg <- load_app_config()
  got <- query_to_state("?y=2023-2024&yf=1999-2000&r=3&p=9999999&a=548172&b=000000", cfg, d)
  expect_equal(got, list(year = "2023-2024", region_id = "3", school_a = "548172", peer_languages = "English"))
})

test_that("Compare opens on the explored year -> latest, or one real year back from the latest", {
  d <- load_app_data()
  expect_equal(default_compare_range(d, "2023-2024"), c(from = "2023-2024", to = "2024-2025"))
  expect_equal(default_compare_range(d, "2024-2025"), c(from = "2023-2024", to = "2024-2025"))
  expect_equal(default_compare_range(d, "2021-2022")[["to"]], "2024-2025")
})

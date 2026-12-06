# The worked example: school A = Queen Victoria Elementary PS (Hamilton), Grade 6 Mathematics.
d <- load_app_data()
rule <- load_app_config()$rules$peer
a <- "548172"

peers <- function(year, languages) peer_group(d, year, "g6_math", a, languages, rule, base_year = "2023-2024")

test_that("English-language peers reproduce the worked example (79 -> 86 schools, median 26% -> 32%)", {
  p23 <- peers("2023-2024", "English")
  expect_equal(c(p23$base, p23$lo, p23$hi), c(28, 23, 33))
  expect_equal(c(p23$n_valid, p23$median), c(79, 26))
  expect_equal(p23$gap, -11)
  expect_equal(p23$percentile, 20)
  p24 <- peers("2024-2025", "English")
  expect_equal(c(p24$n_valid, p24$median, p24$gap), c(86, 32, -18))
})

test_that("including French-language schools gives 84 -> 92 peers", {
  both23 <- peers("2023-2024", c("English", "French"))
  both24 <- peers("2024-2025", c("English", "French"))
  expect_equal(c(both23$n_valid, both23$median), c(84, 26.5))
  expect_equal(c(both24$n_valid, both24$median), c(92, 33))
  expect_true(both23$mixed_languages)
})

test_that("a tiny peer group is flagged", {
  fr <- peers("2023-2024", "French")
  expect_equal(fr$n_valid, 5)
  expect_true(fr$small)
  expect_false(peers("2023-2024", "English")$small)
})

test_that("the window is fixed by the base year", {
  p <- peers("2024-2025", "English")
  expect_equal(c(p$lo, p$hi), c(23, 33))
  expect_true(all(p$candidates$pct_low_income >= 23 & p$candidates$pct_low_income <= 33))
  expect_false(a %in% p$candidates$school_id)
})

test_that("the window includes schools exactly on its edges, and only the chosen languages", {
  # a made-up mini data set: A at 28%, peers at 22, 23, 33, 34 (English) and 28 (French)
  ids <- c("A", "p22", "p23", "p33", "p34", "fr28")
  fake <- list(
    measures = data.frame(school_id = ids, year = "Y", has_g6_results = TRUE,
                          pct_low_income = c(28, 22, 23, 33, 34, 28), g6_math = c(10, 20, 30, 40, 50, 60)),
    schools = data.frame(school_id = ids, name = ids, language = c(rep("English", 5), "French"),
                         board_name = "b", community = "c", municipality = "m", latitude = 0, longitude = 0)
  )
  p <- peer_group(fake, "Y", "g6_math", "A", "English", rule)
  expect_setequal(p$candidates$school_id, c("p23", "p33"))
  expect_equal(p$median, 35)
  expect_setequal(peer_group(fake, "Y", "g6_math", "A", c("English", "French"), rule)$candidates$school_id,
                  c("p23", "p33", "fr28"))
})

test_that("candidates are ordered by income difference, then name, then school number", {
  p <- peers("2023-2024", "English")
  expect_equal(utils::head(p$candidates$name, 3),
               c("Valley Park Middle School", "Central Public School", "Grenoble Public School"))
  expect_false(is.unsorted(p$candidates$difference))
})

test_that("a school without a value for the matching variable gives a clear error", {
  expect_error(peer_group(d, "2023-2024", "g6_math", "no-such-school", "English", rule), "no pct_low_income")
})

test_that("the peer finder lists every school without filters and narrows with each filter independently", {
  yr <- "2023-2024"
  all <- peer_finder(d, yr, a, "English", character(0), rule$window)
  rows <- school_year_rows(d, yr)
  expect_equal(nrow(all$rows), sum(rows$has_g6_results & rows$language == "English" & rows$school_id != a))
  expect_false(a %in% all$rows$school_id)
  expect_equal(all$rows$name, sort(all$rows$name, method = "radix"))         # no similarity filter: by name

  inc <- peer_finder(d, yr, a, "English", "income", rule$window)
  expect_equal(inc$ranges$income, c(23, 33))
  expect_setequal(inc$rows$school_id, peers(yr, "English")$candidates$school_id)  # same set as the income peers
  expect_true(all(diff(abs(inc$rows$pct_low_income - 28)) >= 0))           # closest first

  lang <- peer_finder(d, yr, a, "English", "language", rule$window)
  r <- lang$ranges$language
  expect_true(all(lang$rows$pct_first_lang_not_english >= r[1] & lang$rows$pct_first_lang_not_english <= r[2]))

  reg <- peer_finder(d, yr, a, "English", "region", rule$window)
  expect_true(all(reg$rows$region_id == all$a$region_id))

  both <- peer_finder(d, yr, a, "English", c("income", "language", "region"), rule$window)
  expect_setequal(both$rows$school_id,
                  Reduce(intersect, list(inc$rows$school_id, lang$rows$school_id, reg$rows$school_id)))
})

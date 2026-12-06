cfg <- load_app_config()

test_that("every area gets a colour and the legend lists each class once", {
  for (m in c("median", "need", "resid")) {
    vals <- switch(m, median = c(80, 84, 88, 91, 95), need = c(0, .01, .03, .07, .2), resid = c(-7, -2, 0, 3, 8))
    s <- area_colour_scale(c(vals, NA), m, cfg$theme, centre = 0.05)
    expect_length(s$fill, 6)
    expect_equal(s$fill[6], cfg$theme$grid, info = m)                        # missing -> neutral grey
    expect_equal(length(s$colours), length(s$labels), info = m)
    expect_true(all(s$fill[1:5] %in% s$colours), info = m)
  }
})

test_that("the median scale uses 3-point classes over the observed range (Figure 1)", {
  s <- area_colour_scale(c(80, 95), "median", cfg$theme)
  expect_equal(rev(s$labels)[1], "< 81%")
  expect_equal(rev(s$labels)[length(s$labels)], "≥ 93%")
})

test_that("gaps are diverging: below similar settings is red, above is blue", {
  s <- area_colour_scale(c(-7, 0, 8), "resid", cfg$theme)
  expect_equal(s$fill[c(1, 3)], c(cfg$theme$diverging$negative, cfg$theme$diverging$positive))
})

test_that("schools below 50% are coloured against Ontario: grey near it, green below, red above", {
  pal <- cfg$theme$need_diverging
  # math-like: about half of schools below 50%; steps of 5 points
  s <- area_colour_scale(c(.20, .38, .45, .49, .55, .64, .74), "need", cfg$theme, centre = .463)
  expect_equal(s$step, 5)
  expect_equal(s$fill[3:4], rep(pal$centre, 2))                         # within 5 pts of Ontario
  expect_equal(s$fill[c(1, 7)], c(pal$better, pal$worse))                # 15+ pts away: full colour
  expect_true(s$fill[2] != pal$better && s$fill[2] != pal$centre)        # 5-10 below: a paler green
  expect_true(s$fill[5] != pal$worse && s$fill[5] != pal$centre)        # 5-10 above: a paler red
  expect_length(s$colours, 7)
  expect_equal(s$labels[c(1, 4, 7)], c("15 pts or more above", "within 5 pts of Ontario", "15 pts or more below"))
  # reading-like: ~1% of schools below 50%; the same 7 colours spread over a much smaller step
  r <- area_colour_scale(c(0, 0, .004, .01, .02, .03, .07), "need", cfg$theme, centre = .008)
  expect_equal(r$step, 1)
  expect_equal(r$fill[7], pal$worse)
  expect_equal(r$fill[3], pal$centre)
  # classes that would need fewer than 0% of schools are not in the legend
  expect_false(any(grepl("or more below", r$labels)))
  expect_true(all(r$fill %in% r$colours))
  expect_error(area_colour_scale(.1, "need", cfg$theme))                # needs Ontario's value
})

test_that("in the below-50% view a school is red below 50%, green at or above, palest next to 50%", {
  pal <- cfg$theme$need_diverging
  col <- school_need_colours(c(10, 30, 45, 50, 55, 70, 90, NA), cfg$theme)
  expect_equal(col$fill[c(1, 7)], c(pal$worse, pal$better))
  expect_length(unique(col$fill[1:7]), 7 - 1)                            # 50 and 55 share the pale-green class
  expect_equal(col$fill[4], col$fill[5])
  expect_false(col$fill[3] %in% c(pal$worse, pal$centre))                # 45%: pale red
  expect_equal(col$fill[8], "#ffffff")
  expect_equal(col$labels, c("75–100%", "60–<75%", "50–<60%", "40–<50%", "25–<40%", "0–<25%"))
  expect_true(all(col$fill[1:7] %in% col$colours))
})

test_that("school classes follow the four fixed bins; no result is an open marker", {
  col <- school_class_colours(c(10, 25, 60, 100, NA), cfg$theme, cfg$rules$school_classes)
  expect_equal(col$fill[1:4], unlist(cfg$theme$school_classes))
  expect_equal(col$fill[5], "#ffffff")
  expect_equal(school_class_labels(cfg$rules$school_classes),
               c("0–<25%", "25–<50%", "50–<75%", "75–100%"))
})

test_that("number formats", {
  expect_equal(fmt_signed(c(4.4, -11, 0.2, NA)), c("+4", "−11", "±0", "–"))
  expect_equal(fmt_pct(c(88, NA)), c("88%", "–"))
  expect_equal(fmt_year("2024-2025"), "2024–25")
})

test_that("the school tooltip shows every profile row with an Ontario-median tick", {
  d <- load_app_data()
  rows <- school_year_rows(d, "2023-2024")
  html <- school_tooltips(d, rows[rows$school_id == "548172", ], "2023-2024", cfg)
  expect_match(html, "Queen Victoria Elementary Public School")
  expect_equal(lengths(regmatches(html, gregexpr("btc-tip-med\"", html))), nrow(profile_rows_spec(cfg)))
  expect_match(html, "15%")
})

test_that("in the gap view a school is coloured by its own gap: red below similar schools, blue above", {
  col <- school_gap_colours(c(-20, -8, 0, 4, 9, 30, NA), cfg$theme)
  expect_equal(col$fill[c(1, 6)], c(cfg$theme$diverging$negative, cfg$theme$diverging$positive))
  expect_equal(col$fill[3], col$fill[4])                                 # within 4 pts: the pale centre
  expect_false(col$fill[2] %in% c(col$fill[1], col$fill[3]))
  expect_equal(col$fill[7], "#ffffff")                                   # no result / too few similar schools
  expect_equal(col$labels, c("≥ +15 pts", "+5 to +14", "−4 to +4", "−14 to −5", "≤ −15 pts"))
})

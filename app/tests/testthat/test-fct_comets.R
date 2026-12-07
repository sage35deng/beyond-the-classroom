subjects <- function(cfg) vapply(cfg$subjects, `[[`, "", "id")

test_that("comet data reproduces the worked example (Queen Victoria vs Valley Park, 2023-24 -> 2024-25)", {
  d <- load_app_data()
  cfg <- load_app_config()
  cd <- comet_data(d, "2023-2024", "2024-2025", subjects(cfg), "548172", "569135", "English", cfg$rules$peer)
  expect_equal(c(cd$lo, cd$hi), c(23, 33))
  math <- cd$strips$g6_math
  expect_equal(c(math$n_from, math$n_to), c(79, 86))
  l <- math$ledger
  expect_equal(l$key, c("a", "peers", "b"))
  expect_equal(l$from, c(15, 26, 24))                   # plain results, not gaps to the peer median
  expect_equal(l$to, c(14, 32, 28))
  expect_equal(math$comets$from[math$comets$who == "a"], 15)
  expect_equal(math$comets$to[math$comets$who == "b"], 28)
  read <- cd$strips$g6_reading$ledger
  expect_equal(read$from, c(70, 67, 47))
  expect_equal(read$to, c(64, 76, 60))
  # B is drawn as its own comet, not as a peer dot
  expect_false("569135" %in% math$field$school_id)
  expect_equal(nrow(math$field), math$n_to - 1)
})

test_that("comet data works without B and returns NULL when A has no matching value", {
  d <- load_app_data()
  cfg <- load_app_config()
  cd <- comet_data(d, "2023-2024", "2024-2025", subjects(cfg), "548172", NULL, "English", cfg$rules$peer)
  expect_setequal(cd$strips$g6_math$comets$who, c("peers", "a"))
  expect_true(is.na(cd$strips$g6_math$ledger$to[3]))
  expect_null(comet_data(d, "2023-2024", "2024-2025", subjects(cfg), "no-such-school", NULL, "English",
                         cfg$rules$peer))
})

test_that("dots in the same bin stack alternately above and below the centre line", {
  s <- dot_stack(c(10, 10.5, 11, 50))
  expect_equal(s$x, c(11, 11, 11, 51))
  expect_setequal(s$k[1:3], c(0, 1, -1))
  expect_equal(s$k[4], 0)
  expect_equal(nrow(dot_stack(numeric(0))), 0)
})

test_that("the comet plot builds, and the summary states the results", {
  d <- load_app_data()
  cfg <- load_app_config()
  subj <- subjects(cfg)
  labs <- stats::setNames(vapply(cfg$subjects, `[[`, "", "label"), subj)
  cd <- comet_data(d, "2023-2024", "2024-2025", subj, "548172", "569135", "English", cfg$rules$peer)
  p <- comet_plot(cd, character(0), labs, "g6_math", cfg)
  expect_s3_class(p, "patchwork")
  expect_no_error(patchwork::patchworkGrob(p))
  txt <- comet_summary(cd, labs)
  expect_match(txt, "Mathematics: A 15% to 14%; peer median 26% to 32%; B 24% to 28%.", fixed = TRUE)
  expect_no_match(txt, "minus")
  expect_equal(fmt_year_short("2023-2024"), "’23–24")
})

test_that("a very large peer group is packed inside its strip instead of spilling over the others", {
  d <- load_app_data()
  cfg <- load_app_config()
  subj <- subjects(cfg)
  labs <- stats::setNames(vapply(cfg$subjects, `[[`, "", "label"), subj)
  # R M Moore PS: 5% low income, so the 0-10% window holds ~2,300 English schools (low income comes in 5-pt steps)
  cd <- comet_data(d, "2023-2024", "2024-2025", subj, "468339", NULL, "English", cfg$rules$peer)
  expect_gt(cd$strips$g6_reading$n_to, 2000)
  p <- comet_plot(cd, character(0), labs, "g6_reading", cfg)
  b <- expect_no_warning(ggplot2::ggplot_build(p[[1]]))      # no "Removed N rows": every dot is on the chart
  pts <- b$data[[which(vapply(b$plot$layers, function(l) inherits(l$geom, "GeomInteractivePoint"), TRUE))]]
  n <- length(cd$strips)
  centres <- (n - seq_len(n)) * 3.3
  off_centre <- vapply(pts$y, function(y) min(abs(y - centres)), 0)
  expect_lte(max(off_centre), 0.9 + 1e-9)                      # within +/-0.9 of a strip's centre line
  expect_s3_class(big_group_note(cd, cfg$rules$peer$window), "shiny.tag")

  small <- comet_data(d, "2023-2024", "2024-2025", subj, "548172", "569135", "English", cfg$rules$peer)
  expect_null(big_group_note(small, cfg$rules$peer$window))   # the worked example's 86 peers: no note
})

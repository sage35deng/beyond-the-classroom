cfg <- load_app_config()

test_that("default state gives an empty link", {
  expect_equal(state_to_query(default_state(cfg), cfg), "")
})

test_that("a state survives a round trip through the link", {
  st <- modifyList(default_state(cfg), list(
    subject = "g6_math", year = "2023-2024", region_id = "3", place_id = "3525005",
    school_a = "548172", peer_languages = "English", tab = "compare"
  ))
  q <- state_to_query(st, cfg)
  expect_match(q, "s=g6_math")
  expect_match(q, "lang=en")
  back <- query_to_state(q, cfg)
  for (f in names(back)) expect_equal(back[[f]], st[[f]], info = f)
})

test_that("unknown or invalid link values are ignored, not fatal", {
  got <- query_to_state("?s=g6_art&tab=sideways&lang=de&y=2024&sort=need&zzz=1", cfg)
  expect_equal(names(got), "profile_sort")
})

test_that("comparison languages follow A: written out whenever A is pinned, A's own language when a link omits them", {
  d <- load_app_data()
  st <- modifyList(default_state(cfg), list(school_a = "548172", peer_languages = c("English", "French")))
  expect_match(state_to_query(st, cfg), "lang=en%2Cfr|lang=en,fr")   # both, kept even though it equals the default
  got <- query_to_state("?a=548172&b=569135", cfg, d)                 # Queen Victoria is an English-language school
  expect_equal(got$peer_languages, "English")
  got <- query_to_state("?a=548172&lang=en,fr", cfg, d)                # an explicit choice wins
  expect_equal(got$peer_languages, c("English", "French"))
  expect_null(query_to_state("?r=3", cfg, d)$peer_languages)          # no A: nothing to follow
})

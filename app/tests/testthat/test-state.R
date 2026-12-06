cfg <- load_app_config()

test_that("the state starts from the settings' defaults at the Ontario level", {
  st <- new_app_state(cfg)
  shiny::isolate({
    expect_equal(st$subject, cfg$default_subject)
    expect_equal(current_level(st), "ontario")
    expect_setequal(st$peer_languages, c("English", "French"))
  })
})

test_that("drilling in and back up moves through Ontario -> region -> city", {
  st <- new_app_state(cfg)
  shiny::isolate({
    select_place(st, "3525005", "3")
    expect_equal(current_level(st), "city")
    select_region(st, "5")                 # another region clears the city
    expect_null(st$place_id)
    expect_equal(current_level(st), "region")
    go_up(st)
    expect_equal(current_level(st), "ontario")
  })
})

test_that("pinning A sets the comparison language to A's; choosing B opens Compare", {
  st <- new_app_state(cfg)
  shiny::isolate({
    expect_error(pin_school_b(st, "569135"), "school A")
    pin_school(st, "548172", language = "English", cfg = cfg)
    expect_equal(st$peer_languages, "English")
    pin_school_b(st, "569135")
    expect_equal(st$tab, "compare")
    clear_schools(st)
    expect_equal(st$tab, "explore")
  })
})

test_that("the last comparison language cannot be unticked", {
  st <- new_app_state(cfg)
  shiny::isolate({
    expect_false(set_peer_languages(st, character(0)))
    expect_setequal(st$peer_languages, c("English", "French"))
    expect_true(set_peer_languages(st, "French"))
    expect_equal(st$peer_languages, "French")
  })
})

test_that("actions refuse values the settings don't know", {
  st <- new_app_state(cfg)
  shiny::isolate({
    expect_error(set_subject(st, "g6_art", cfg))
    expect_error(set_profile_sort(st, "alphabetical"))
  })
})

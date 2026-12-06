test_that("the server starts, follows the tab control, and fills the right panel by level", {
  shiny::testServer(app_server, {
    session$setInputs(tab = "explore")
    session$setInputs(tab = "compare")
    expect_equal(state$tab, "compare")
    expect_equal(state$year_from, "2023-2024")            # Compare starts one year back
    expect_match(as.character(output$explore_right$html), "explore_right-region_profile")
    select_place(state, "3525005", "3")
    session$flushReact()
    expect_equal(current_level(state), "city")
    expect_match(as.character(output$explore_right$html), "explore_right-expectation_ribbon")
  })
})

test_that("a change to the state after start-up is written to the address bar", {
  written <- character(0)
  shiny::testServer(app_server, {
    session$updateQueryString <- function(query_string, ...) written <<- c(written, query_string)
    session$flushReact()
    set_subject(state, "g6_math", config)
    session$flushReact()
  })
  expect_true(any(grepl("s=g6_math", written)))
})

test_that("Back/Forward restores the state from the address", {
  shiny::testServer(app_server, {
    session$flushReact()
    set_subject(state, "g6_math", config)
    select_region(state, "3")
    session$flushReact()
    session$setInputs(url_popstate = "?r=5")               # the browser went back to an older address
    expect_equal(state$region_id, "5")
    expect_equal(state$subject, config$default_subject)    # fields missing from the address return to defaults
  })
})

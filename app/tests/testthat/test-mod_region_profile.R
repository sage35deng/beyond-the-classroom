# The right-hand panel is rebuilt each time the user drills in (registry.R), so its sort buttons are drawn again.
# They must show the sort the user picked, not the one from the first page load: otherwise the new buttons report
# the old value back and the map switches view on its own.
selected_sort <- function(html) {
  m <- regmatches(html, regexpr('value="[a-z]+"[^>]*checked', html))
  sub('value="([a-z]+)".*', "\\1", m)
}

test_that("drilling into a region keeps the sort (and map view) the user picked", {
  cfg <- load_app_config()
  d <- load_app_data()
  st <- new_app_state(cfg, d$years)
  args <- list(state = st, data = d, config = cfg, hover = shiny::reactiveVal(NULL))
  shiny::testServer(mod_region_profile_server, args = args, {
    expect_equal(selected_sort(output$sort_ui$html), "median")
    session$setInputs(sort = "median")                    # the buttons' first value
    session$setInputs(sort = "need")                      # the user picks Need (<50%)
    expect_equal(state$profile_sort, "need")
    expect_equal(state$map_measure, "need")

    select_region(state, "13c")                           # click Northwest Ontario: the panel is rebuilt
    session$flushReact()
    expect_equal(selected_sort(output$sort_ui$html), "need")
    expect_equal(state$map_measure, "need")

    select_region(state, "3")                             # another region at the same level
    session$flushReact()
    expect_equal(selected_sort(output$sort_ui$html), "need")
  })
})

test_that("the Trend column and its sort only appear once the user turns on 'Show trend over time'", {
  cfg <- load_app_config()
  d <- load_app_data()
  st <- new_app_state(cfg, d$years)
  args <- list(state = st, data = d, config = cfg, hover = shiny::reactiveVal(NULL))
  shiny::testServer(mod_region_profile_server, args = args, {
    expect_false(grepl('value="trend"', output$sort_ui$html))    # off by default: no Trend button
    session$setInputs(show_trend = FALSE)                          # the switch's first value
    session$setInputs(show_trend = TRUE)
    expect_true(show_trend())
    expect_true(grepl('value="trend"', output$sort_ui$html))

    session$setInputs(sort = "trend")
    expect_equal(state$profile_sort, "trend")
    session$setInputs(show_trend = FALSE)                          # hiding it falls back to Median
    expect_false(show_trend())
    expect_equal(state$profile_sort, "median")
    expect_equal(state$map_measure, "median")

    set_profile_sort(state, "trend")                               # e.g. a link with sort=trend
    session$flushReact()
    expect_true(show_trend())
  })
})

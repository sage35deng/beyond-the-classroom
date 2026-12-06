test_that("Find school B starts with the income filter and keeps the filters when A changes", {
  cfg <- load_app_config()
  d <- load_app_data()
  st <- new_app_state(cfg, d$years)
  args <- list(state = st, data = d, config = cfg, hover = shiny::reactiveVal(NULL))
  shiny::testServer(mod_peer_list_server, args = args, {
    pin_school(state, "548172", "English", cfg)
    session$flushReact()
    expect_match(output$panel$html, 'value="income" checked', fixed = TRUE)
    n_income <- nrow(found()$rows)

    session$setInputs(filters = character(0))              # the user unticks everything: all schools
    expect_gt(nrow(found()$rows), n_income)
    session$setInputs(filters = c("income", "region"))
    expect_lt(nrow(found()$rows), n_income)
    expect_match(output$sub, "with a Reading result")

    pin_school(state, "328197", "English", cfg)   # another A: the panel is redrawn, same filters
    session$flushReact()
    expect_match(output$panel$html, 'value="region" checked', fixed = TRUE)
    expect_match(output$panel$html, "Same region: Northeastern Ontario", fixed = TRUE)
  })
})

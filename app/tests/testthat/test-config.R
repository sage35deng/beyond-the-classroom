test_that("the app settings load and pass validation", {
  cfg <- load_app_config()
  expect_true(cfg$default_subject %in% ids_of(cfg$subjects))
  expect_true(cfg$default_variable %in% ids_of(cfg$variables))
  expect_equal(cfg$rules$peer$window, 5)
  expect_length(cfg$theme$school_classes, length(cfg$rules$school_classes) + 1)
})

test_that("every module named in the layout exists in the registry", {
  cfg <- load_app_config()
  expect_true(all(layout_module_names(cfg$layout) %in% names(module_registry())))
})

test_that("every registry entry follows the module contract", {
  for (name in names(module_registry())) {
    m <- module_registry()[[name]]
    expect_named(m, c("ui", "server"), ignore.order = TRUE)
    expect_equal(names(formals(m$server)), c("id", "state", "data", "config", "hover"), info = name)
  }
})

test_that("a broken settings file is refused with a clear message", {
  cfg <- load_app_config()
  bad <- cfg
  bad$default_subject <- "g6_art"
  expect_error(validate_app_config(bad), "default_subject")
  bad <- cfg
  bad$layout$explore$left <- list("no_such_module")
  expect_error(validate_app_config(bad), "no_such_module")
  bad <- cfg
  bad$theme$point <- "blue"
  expect_error(validate_app_config(bad), "point")
})

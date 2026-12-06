d <- load_app_data()
idx <- build_search_index(d)

test_that("the index covers every region, every city with schools, and every school", {
  expect_equal(sum(idx$type == "region"), 15)
  expect_equal(sum(idx$type == "school"), nrow(d$schools))
  expect_true(all(idx$id[idx$type == "city"] %in% d$schools$place_id))
})

test_that("partial, multi-word and accent-free queries find schools", {
  expect_equal(search_index(idx, "queen vic", 5)$id[1], "548172")
  expect_equal(search_index(idx, "ecole elementaire le flambeau")$label[1], "École élémentaire Le Flambeau")
  expect_equal(search_index(idx, "VALLEY park middle")$id[1], "569135")
})

test_that("names that start with the query come first, regions before cities before schools", {
  res <- search_index(idx, "hamilton", 4)
  expect_equal(res$type, c("region", "city", "city", "school"))
  expect_setequal(res$id[res$type == "city"], c("3525005", "3514019"))   # city and township both shown...
  expect_false(identical(res$detail[2], res$detail[3]))                  # ...told apart by their region
})

test_that("an empty query returns nothing and the limit is respected", {
  expect_equal(nrow(search_index(idx, "   ")), 0)
  expect_lte(nrow(search_index(idx, "public", limit = 7)), 7)
})

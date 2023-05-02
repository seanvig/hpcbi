test_that("iLab API is accessible", {
  # response <- queryIlab(core_url)
  expect_no_error(queryIlab(core_url))
})

test_that("iLab token is valid", {
  response <- queryIlab(core_url)
  expect_false("error" %in% names(response))
})

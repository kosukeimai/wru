test_that("failed Census requests report the query without the API key", {
  request <- get_census_api_2
  calls <- character()
  readLines <- function(con, ...) {
    calls <<- c(calls, con)
    warning("Cannot open ", con)
    stop("Failed to read ", con)
  }
  environment(request) <- environment()

  diagnostics <- capture.output(expect_no_warning({
    error <- tryCatch(
      request("https://api.census.gov/data/2020/dec/pl?", "fake-key",
              "NAME", "for=county:*", retry = 1),
      error = identity
    )
  }), type = "message")

  expect_length(calls, 2)
  expect_true(all(grepl("key=fake-key", calls, fixed = TRUE)))
  expect_s3_class(error, "error")
  expect_false(any(grepl("fake-key", c(diagnostics, conditionMessage(error)))))
  expect_match(conditionMessage(error), "get=NAME&for=county:*", fixed = TRUE)
})

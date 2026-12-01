## predict_race(unmatched.fill = ): "mean" (default) fills an unmatched name with
## the column mean of the matched names; "uniform" gives it the same value for every
## race, so its prediction equals that of a name whose dictionary row is uniform.

fixture_last <- data.frame(
  last_name  = c("SMITH", "EVEN"),
  c_whi_last = c(0.60, 0.2), c_bla_last = c(0.10, 0.2), c_his_last = c(0.10, 0.2),
  c_asi_last = c(0.10, 0.2), c_oth_last = c(0.10, 0.2),
  stringsAsFactors = FALSE
)

run_fill <- function(fill, model = "BISG") {
  testthat::local_mocked_bindings(
    wru_data_preflight = function(...) invisible(tempdir()),
    load_name_dictionaries = function(...) list(first = NULL, middle = NULL, last = fixture_last),
    .package = "wru"
  )
  census <- readRDS(test_path("data/census_test_nj_block_2020.rds"))
  vf <- data.frame(surname = c("Smith", "Even", "Zzxqv"), state = "NJ", county = "021",
                   tract = "004000", stringsAsFactors = FALSE)
  args <- list(voter.file = vf, census.geo = "tract", census.data = census, model = model)
  if (!is.null(fill)) args$unmatched.fill <- fill
  if (model == "fBISG") args$control <- list(iter = 200, burnin = 100, verbose = FALSE, seed = 1)
  suppressMessages(suppressWarnings(do.call(predict_race, args)))
}
pc <- paste0("pred.", c("whi", "bla", "his", "asi", "oth"))

test_that("uniform fill: an unmatched name is predicted like a uniform dictionary row", {
  out <- run_fill("uniform")
  expect_equal(unlist(out[3, pc]), unlist(out[2, pc]), tolerance = 1e-10)
})

test_that("default is the column mean and differs from uniform", {
  d <- run_fill(NULL); m <- run_fill("mean"); u <- run_fill("uniform")
  expect_equal(d[, pc], m[, pc])
  expect_false(isTRUE(all.equal(unlist(m[3, pc]), unlist(u[3, pc]))))
  expect_equal(unlist(m[1:2, pc]), unlist(u[1:2, pc]))  # matched names unaffected
})

test_that("the option is restored after the call and invalid values fail", {
  old <- getOption("wru.unmatched_fill")
  run_fill("uniform")
  expect_identical(getOption("wru.unmatched_fill"), old)
  expect_error(run_fill("zero"))
  expect_equal(run_fill("flat")[, pc], run_fill("uniform")[, pc])  # earlier name, kept as an alias
})

test_that("fBISG runs with the uniform fill", {
  out <- run_fill("uniform", model = "fBISG")
  expect_equal(nrow(out), 3)
  expect_true(all(abs(rowSums(out[, pc]) - 1) < 1e-8))
})

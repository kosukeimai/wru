## ebisg_name_similarity(type = "full", reference = "census"): the less familiar
## of the surname and the first name. The Python side is mocked: the fake module
## returns a fixed percentile per name, so the test runs offline.

fake_pct <- c(GARCIA = 80, NGUYEN = 10, MARIA = 30, JOHN = 90)

with_fake_similarity <- function(code) {
  ref_s <- tempfile(fileext = ".npz"); ref_f <- tempfile(fileext = ".npz")
  file.create(ref_s, ref_f)
  model <- list(transformer = "fake", dim = 2, surname_mlp = "x",
                surname_ref = ref_s, firstname_ref = ref_f)
  testthat::local_mocked_bindings(
    ensure_ebisg_python = function(...) invisible(TRUE),
    get_ebisg_module = function(...) list(name_similarity = function(u, ...) {
      u <- unlist(u); list(fake_pct[u] / 100, fake_pct[u])
    }),
    embed_string = function(x) toupper(x),
    .package = "wru"
  )
  code(model)
}

test_that("census reference takes the less familiar part", {
  with_fake_similarity(function(model) {
    vf <- data.frame(first = c("MARIA", "JOHN", "JOHN"), surname = c("GARCIA", "NGUYEN", NA))
    out <- ebisg_name_similarity(vf, type = "full", ebisg.model = model, reference = "census")
    expect_equal(out$percentile, c(30, 10, 90))       # first, surname, first (surname missing)
    expect_equal(out$similarity, c(.30, .10, .90))
    expect_equal(out$surname_percentile, c(80, 10, NA))
    expect_equal(out$first_percentile, c(30, 90, 90))
    expect_equal(out$name, c("MARIA GARCIA", "JOHN NGUYEN", "JOHN"))
  })
})

test_that("census reference needs a data frame; training reference needs a full-name file", {
  with_fake_similarity(function(model) {
    expect_error(ebisg_name_similarity("MARIA GARCIA", type = "full", ebisg.model = model,
                                       reference = "census"), "data frame")
    expect_error(ebisg_name_similarity("MARIA GARCIA", type = "full", ebisg.model = model),
                 "reference = 'census'")
    ## reference is ignored for surnames
    expect_equal(ebisg_name_similarity("NGUYEN", type = "surname", ebisg.model = model,
                                       reference = "census")$percentile, 10)
  })
})

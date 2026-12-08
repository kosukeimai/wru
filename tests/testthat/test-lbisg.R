skip_if_no_lbisg <- function() {
  skip_if_not_installed("reticulate")
  for (m in c("sklearn", "scipy", "torch", "sentence_transformers")) {
    skip_if_not(reticulate::py_module_available(m), paste("Python module", m, "not available"))
  }
}

## Two exclusive lists over 40 geographies with known group shares
sim_lists <- function(n = 8000, seed = 1) {
  set.seed(seed)
  geo <- sample(sprintf("g%02d", 1:40), n, replace = TRUE)
  share_a <- stats::setNames(seq(0.1, 0.9, length.out = 40), sprintf("g%02d", 1:40))
  grp <- ifelse(stats::runif(n) < share_a[geo], "a", "b")
  pool_a <- sprintf("A%03d", 1:200); pool_b <- sprintf("B%03d", 1:200)
  nm <- ifelse(grp == "a", sample(pool_a, n, TRUE), sample(pool_b, n, TRUE))
  list(names = nm, geo = geo, grp = grp, share_a = share_a,
       lists = list(a = pool_a[1:100], b = pool_b[1:120]),
       prior = cbind(a = share_a[geo], b = 1 - share_a[geo]))
}

test_that("lbisg_list_quality recovers coverage without labels", {
  skip_if_no_lbisg()
  s <- sim_lists()
  q <- lbisg_list_quality(s$names, s$geo, s$lists, s$prior)
  expect_equal(unname(q$coverage), c(0.5, 0.6), tolerance = 0.05)
  expect_equal(unname(q$precision), c(1, 1), tolerance = 0.05)
  expect_gt(q$D, 0.4)
})

test_that("lbisg_recover_prevalence recovers shares with and without a coarse prior", {
  skip_if_no_lbisg()
  s <- sim_lists()
  expect_error(lbisg_recover_prevalence(s$names, s$geo, s$lists), "exhaustive = TRUE")
  r <- lbisg_recover_prevalence(s$names, s$geo, s$lists, exhaustive = TRUE)
  expect_equal(unname(r$coverage), c(0.5, 0.6), tolerance = 0.05)
  expect_gt(stats::cor(r$prevalence$a, s$share_a[r$prevalence$geo]), 0.95)
  expect_equal(rowSums(r$prevalence[, c("a", "b")]), rep(1, 40), ignore_attr = TRUE)
  cp <- cbind(AB = rep(1, length(s$names)))
  r2 <- lbisg_recover_prevalence(s$names, s$geo, s$lists, coarse.prior = cp, coarse.map = c(a = "AB", b = "AB"),
                                 exhaustive = TRUE)
  expect_equal(r2$prevalence$a, r$prevalence$a, tolerance = 1e-6)
})

test_that("lbisg requires a list for every group but one residual", {
  skip_if_no_lbisg()
  s <- sim_lists()
  pr <- cbind(s$prior * 0.9, c = 0.05, d = 0.05)
  expect_error(lbisg(s$names, s$geo, s$lists, prior = pr), "only one residual group")
})

test_that("a coarse group without a list retains the coarse share", {
  skip_if_no_lbisg()
  s <- sim_lists()
  cp <- cbind(AB = rep(0.9, length(s$names)), Z = 0.1)
  r <- lbisg_recover_prevalence(s$names, s$geo, s$lists, coarse.prior = cp,
                                coarse.map = c(a = "AB", b = "AB"), exhaustive = TRUE)
  expect_equal(r$prevalence$Z, rep(0.1, 40))
  expect_equal(r$prevalence$a + r$prevalence$b, rep(0.9, 40), tolerance = 1e-8)
  cp2 <- cbind(cp, Y = 0)
  expect_error(
    lbisg_recover_prevalence(s$names, s$geo, s$lists, coarse.prior = cp2,
                             coarse.map = c(a = "AB", b = "AB"), exhaustive = TRUE),
    "only one coarse group"
  )
})

test_that("lbisg accepts any embedding model ID and checks a fixed K", {
  expect_equal(lbisg_transformer("sentence-transformers/LaBSE"),
               "sentence-transformers/LaBSE")
  expect_equal(lbisg_transformer(list(transformer = "x/y", dim = 1L)), "x/y")
  expect_error(lbisg_transformer(1), "HuggingFace model ID")
  skip_if_no_lbisg()
  s <- sim_lists()
  expect_error(lbisg(s$names, s$geo, s$lists, prior = s$prior, K = 1),
               "at least the number of groups")
})

test_that("lbisg_control sets and checks the options for K and the sensitivity analysis", {
  ctl <- lbisg_control()
  expect_equal(ctl$K.method, "split")
  expect_equal(ctl$val.frac, 0.2)
  expect_equal(ctl$split.seed, 0)
  expect_equal(ctl$gamma, 0)
  expect_equal(lbisg_control(K.method = "crossfit")$K.method, "crossfit")
  expect_error(lbisg_control(K.method = "other"))
  expect_error(lbisg_control(val.frac = 1), "between 0 and 1")
  expect_error(lbisg_control(lambda = 0.01, gamma = 0.02), "between 0 and 'lambda'")
  expect_error(lbisg_control(lambda = 1), "in \\[0, 1\\)")
})

test_that("lbisg_control presets set options that explicit arguments override", {
  def <- lbisg_control()
  expect_equal(def$preset, "default")
  expect_equal(def$list.method, "mlp")
  fast <- lbisg_control(preset = "fast")
  expect_equal(fast$preset, "fast")
  expect_equal(fast$list.method, "ridge")
  expect_equal(fast$ridge.power, 0.5)
  expect_equal(fast$cluster.method, "auto")
  expect_equal(fast$embedding.backend, "fast")
  expect_null(def$embedding.backend)
  expect_error(lbisg_control(embedding.backend = "gpu"), "embedding.backend")
  expect_equal(lbisg_control(preset = "fast", list.method = "mlp")$list.method,
               "mlp")
  expect_equal(lbisg_control(preset = "fast", ridge.power = 0.25)$ridge.power,
               0.25)
  expect_equal(lbisg_control(3, preset = "fast")$n.folds, 3)
  expect_error(lbisg_control(preset = "other"))
  # A plain list with a preset is expanded as by lbisg_control().
  res <- lbisg_resolve_control(list(preset = "fast", n.folds = 3))
  expect_equal(res$list.method, "ridge")
  expect_equal(res$n.folds, 3)
  expect_equal(lbisg_resolve_control(fast), fast)
  expect_equal(lbisg_resolve_control(NULL), def)
})

test_that("lbisg_control sets and checks the training options", {
  ctl <- lbisg_control()
  expect_equal(ctl$max.epochs, 3)
  expect_null(ctl$patience)
  expect_null(ctl$batch.size)
  expect_null(ctl$epochs)
  expect_null(ctl$ema)
  expect_equal(ctl$sampling, "people")
  expect_equal(ctl$precision, "auto")
  expect_equal(ctl$cluster.method, "auto")
  expect_equal(lbisg_control(epochs = 2, precision = "bf16")$epochs, 2)
  expect_error(lbisg_control(epochs = 0), "epochs")
  expect_error(lbisg_control(ema = 1), "ema")
  expect_error(lbisg_control(sampling = "voters"))
  expect_error(lbisg_control(precision = "fp8"))
})

test_that("lbisg_control checks the shrinkage weight", {
  expect_equal(lbisg_control()$shrink, 0)
  expect_equal(lbisg_control(shrink = "auto")$shrink, "auto")
  expect_equal(lbisg_control(shrink = 0.1, shrink.grid = c(0, 0.1))$shrink.grid,
               c(0, 0.1))
  expect_error(lbisg_control(shrink = 1), "shrink")
  expect_error(lbisg_control(shrink = -0.1), "shrink")
  expect_error(lbisg_control(shrink = "yes"), "shrink")
})

test_that("priors whose rows do not sum to one are rejected", {
  skip_if_no_lbisg()
  s <- sim_lists()
  expect_error(lbisg(s$names, s$geo, s$lists, prior = s$prior * 0.8),
               "must sum to 1")
  cp <- cbind(AB = rep(0.7, length(s$names)))
  expect_error(
    lbisg_recover_prevalence(s$names, s$geo, s$lists, coarse.prior = cp,
                             coarse.map = c(a = "AB", b = "AB"), exhaustive = TRUE),
    "must sum to 1"
  )
})

test_that("predict_race lBISG checks its inputs", {
  expect_error(
    predict_race(voter.file = data.frame(surname = "SMITH", state = "NJ"), model = "lBISG",
                 surname.only = TRUE, lists = list(whi = "SMITH")),
    "requires geography"
  )
  expect_error(
    predict_race(voter.file = data.frame(surname = "SMITH", state = "NJ"), model = "lBISG"),
    "requires 'lists'"
  )
})

test_that("each cluster from kmeans_occupied has a fitting observation", {
  skip_if_no_lbisg()
  mod <- get_lbisg_module()
  set.seed(3)
  Z <- round(matrix(stats::rnorm(9000), ncol = 3), 1)
  rows <- sort(sample.int(3000, 2000)) - 1L
  res <- mod$kmeans_occupied(Z, rows, 300L, 0L)
  labels <- as.integer(res[[1]])
  K_used <- as.integer(res[[2]])
  expect_setequal(unique(labels[rows + 1L]), seq_len(K_used) - 1L)
  expect_true(all(labels < K_used))
})

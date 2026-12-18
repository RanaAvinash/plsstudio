same_tables <- function(a, b) {
  num <- vapply(a$table, is.numeric, TRUE)
  ok <- is.finite(a$table$t) & is.finite(b$table$t)
  expect_equal(a$table[!num], b$table[!num])
  expect_equal(as.matrix(a$table[ok, num]), as.matrix(b$table[ok, num]), tolerance = 1e-10)
  expect_equal(a$draws, b$draws, tolerance = 1e-10)
}
slow <- function(...) { op <- options(plsstudio.boot_fast = FALSE); on.exit(options(op)); pl_bootstrap(...) }

test_that("fast resample estimator equals the native engine for every weighting scheme", {
  est_new <- plsstudio:::boot_fast_estimator
  for (sch in c("path", "factorial", "centroid")) {
    s <- pl_settings(weighting_scheme = sch, missing_value = -99)
    X <- plsstudio:::prepare_data(models$extended, corp, s); s$missing_value <- NA
    orig <- plsstudio:::flatten_estimates(pl_estimate(models$extended, X, s, "native"))
    old <- plsstudio:::boot_estimator(models$extended, s, "native", length(orig))
    new <- est_new(models$extended, s, orig)
    Xm <- as.matrix(X)
    expect_equal(new(Xm), unname(orig), tolerance = 1e-12, ignore_attr = TRUE)
    set.seed(3)
    for (k in 1:5) {
      i <- sample.int(nrow(X), replace = TRUE)
      expect_equal(new(Xm[i, ]), unname(old(X[i, ])), tolerance = 1e-10)
    }
  }
})

test_that("fast bootstrap gives the same tables as re-estimating each resample", {
  a <- pl_bootstrap(models$extended, corp, set99, nboot = 100, seed = 11)
  b <- slow(models$extended, corp, set99, nboot = 100, seed = 11)
  expect_true(a$fast); expect_false(b$fast)
  same_tables(a, b)
  a <- pl_bootstrap(models$simple, corp, set99, nboot = 60, seed = 5, ci = "bca", engine = "native")
  b <- slow(models$simple, corp, set99, nboot = 60, seed = 5, ci = "bca", engine = "native")
  same_tables(a, b)
  pr <- pl_sample_project("ecsi_mobile")
  a <- pl_bootstrap(pr$models[[1]], pr$data, nboot = 60, seed = 2)
  b <- slow(pr$models[[1]], pr$data, nboot = 60, seed = 2)
  same_tables(a, b)
})

test_that("models the fast path cannot handle fall back to full re-estimation", {
  expect_false(pl_bootstrap(moderation_model, corp, set99, nboot = 5, seed = 1)$fast)
  expect_false(pl_bootstrap(hoc_model("embedded_two_stage"), corp, set99, nboot = 5, seed = 1)$fast)
  expect_false(pl_bootstrap(models$simple, corp, set99, nboot = 5, seed = 1, engine = "seminr")$fast)
})

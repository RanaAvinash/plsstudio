simple_spec <- function() { m <- models$simple; pl_spec(m$constructs, m$paths) }

test_that("PCA matches eigen() and psych", {
  s <- simple_spec()
  x <- pl_pca(corp, spec = s, settings = set99, rotation = "varimax", nsim = 50)
  X <- plsstudio:::pca_data(corp, x$variables, set99)
  R <- cor(X); e <- eigen(R, symmetric = TRUE)
  expect_equal(x$eigenvalues$eigenvalue, e$values, tolerance = 1e-10)
  expect_equal(sum(x$eigenvalues$percent), 100)
  expect_equal(x$n_components, sum(e$values > 1))
  k <- x$n_components
  # unrotated loadings are eigenvectors scaled by sqrt(eigenvalue), up to sign
  L0 <- e$vectors[, 1:k] %*% diag(sqrt(e$values[1:k]))
  expect_equal(abs(as.matrix(x$loadings[-1])), abs(L0), tolerance = 1e-8, ignore_attr = TRUE)
  for (rot in c("varimax", "promax", "oblimin", "quartimax", "equamax")) {
    y <- pl_pca(corp, spec = s, settings = set99, rotation = rot, nsim = 0, scores = FALSE)
    ps <- psych::principal(R, nfactors = k, rotate = rot, n.obs = nrow(X))
    expect_equal(as.matrix(y$rotated[-1]), unclass(ps$loadings)[, 1:k], tolerance = 1e-8, ignore_attr = TRUE)
    expect_equal(y$communalities$communality, unname(ps$communality), tolerance = 1e-8)
  }
  expect_false(is.null(pl_pca(corp, spec = s, settings = set99, rotation = "promax", nsim = 0)$correlations))
  # communalities equal row sums of squared unrotated loadings (orthogonal rotation preserves them)
  expect_equal(x$communalities$communality, rowSums(L0^2), tolerance = 1e-8)
  expect_equal(x$kmo$msa[1], psych::KMO(R)$MSA, tolerance = 1e-10)
  expect_equal(x$bartlett$chi_square, suppressWarnings(psych::cortest.bartlett(R, n = nrow(X)))$chisq, tolerance = 1e-10)
  ps <- psych::principal(X, nfactors = k, rotate = "varimax", scores = TRUE)
  expect_equal(as.matrix(x$scores), unclass(ps$scores), tolerance = 1e-8, ignore_attr = TRUE)
})

test_that("parallel analysis is reproducible and drives retention", {
  s <- simple_spec()
  a <- pl_pca(corp, spec = s, settings = set99, retain = "parallel", nsim = 200, seed = 9)
  b <- pl_pca(corp, spec = s, settings = set99, retain = "parallel", nsim = 200, seed = 9)
  expect_identical(a$eigenvalues, b$eigenvalues)
  ev <- a$eigenvalues
  expect_equal(a$n_components, which(ev$eigenvalue <= ev$parallel_quantile)[1] - 1)
  # by hand
  set.seed(9); p <- nrow(ev); N <- a$n
  E <- replicate(200, eigen(cor(matrix(rnorm(N * p), N, p)), symmetric = TRUE, only.values = TRUE)$values)
  expect_equal(ev$parallel_mean, rowMeans(E))
  expect_equal(ev$parallel_quantile, apply(E, 1, quantile, 0.95, names = FALSE))
  # random-data eigenvalues straddle 1
  expect_true(ev$parallel_mean[1] > 1 && ev$parallel_mean[p] < 1)
  f <- pl_pca(corp, spec = s, settings = set99, retain = "fixed", n = 3, rotation = "none", nsim = 0)
  expect_equal(f$n_components, 3); expect_null(f$rotated)
  expect_error(pl_pca(corp, spec = s, settings = set99, retain = "fixed", n = 99), "between")
})

test_that("PCA handles missing values and bad input", {
  d <- corp[c("comp_1", "comp_2", "comp_3", "like_1")]
  d$comp_1[1:5] <- -99
  cw <- pl_pca(d, names(d), pl_settings(missing = "casewise", missing_value = -99), nsim = 0)
  expect_equal(cw$n, nrow(d) - sum(!complete.cases(replace(d, d == -99, NA))))
  mn <- pl_pca(d, names(d), pl_settings(missing = "mean", missing_value = -99), nsim = 0)
  expect_equal(mn$n, nrow(d))
  expect_error(pl_pca(d, "comp_1", nsim = 0), "two variables")
  expect_error(pl_pca(d, c("comp_1", "nope"), nsim = 0), "Not in the data")
})

test_that("PCA runs from jobs, reports and the app", {
  out <- pl_run_job(list(spec = simple_spec(), data = corp, settings = set99, engine = "native",
                         pca = list(rotation = "promax", nsim = 100)))
  expect_s3_class(out$pca, "pl_pca")
  tb <- pl_report_tables(out$result, pca = out$pca)
  expect_true(all(c("PCA: eigenvalues", "PCA: loadings", "PCA: rotated loadings (promax)", "PCA: KMO and Bartlett",
                    "PCA: component correlations") %in% names(tb)))
  expect_silent(pl_plot_pca(out$pca))
  bad <- pl_run_job(list(spec = simple_spec(), data = corp, settings = set99, engine = "native",
                         pca = list(retain = "fixed", n = 50, nsim = 0)))
  expect_match(bad$pca_error, "between")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-alpha` = "0.05", `run-seed` = 1, `run-nboot` = 50,
                      `run-pca` = TRUE, `run-pca_vars` = "model", `run-pca_retain` = "parallel", `run-pca_n` = 2,
                      `run-pca_rotation` = "varimax", `run-pca_nsim` = 100, `run-pca_q` = "0.95", `run-run` = 1)
    expect_s3_class(state$pca, "pl_pca")
    expect_equal(state$pca$n_components, 2)
  })
})

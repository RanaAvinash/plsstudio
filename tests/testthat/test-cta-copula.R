test_that("CTA tetrads and bootstrap SDs reproduce seminrExtras' assess_cta", {
  skip_if_not_installed("seminrExtras")
  m <- models$extended
  mm <- do.call(seminr::constructs, lapply(m$constructs, function(k)
    seminr::composite(k$name, k$indicators, weights = if (k$mode == "A") seminr::mode_A else seminr::mode_B)))
  E <- do.call(rbind, lapply(m$paths, as.data.frame))
  sm <- do.call(seminr::relationships, lapply(unique(E$to), function(t) seminr::paths(from = E$from[E$to == t], to = t)))
  f <- suppressMessages(seminr::estimate_pls(corp, mm, sm, missing_value = -99))
  ref <- suppressMessages(seminrExtras::assess_cta(f, constructs = "PERF", nboot = 200, seed = 9, borrow = FALSE))
  ours <- pl_cta(m, corp, set99, constructs = "PERF", nboot = 200, seed = 9)
  rd <- ref$tetrad_details$PERF
  k <- match(ours$details$tetrad, rd$Tetrad)
  expect_false(anyNA(k))
  expect_equal(ours$details$original, as.numeric(rd$Estimate[k]), tolerance = 1e-6)
  expect_equal(ours$details$sd, as.numeric(rd$Boot_SD[k]), tolerance = 1e-6)
})

test_that("CTA uses p(p-3)/2 non-redundant tetrads and skips small constructs", {
  for (p in 4:7) expect_equal(nrow(nonredundant_tetrads(paste0("x", seq_len(p)))), p * (p - 3) / 2)
  ct <- pl_cta(models$extended, corp, set99, nboot = 50, seed = 1)
  expect_true(all(ct$summary$indicators >= 4))
  expect_true(length(ct$skipped) > 0)
  expect_equal(ct$summary$tetrads, ct$summary$indicators * (ct$summary$indicators - 3) / 2)
  expect_error(pl_cta(models$simple, corp, set99, nboot = 10), "four or more")
})

test_that("Gaussian copulas recover the true effect of an endogenous regressor", {
  set.seed(42); n <- 2000
  a <- rnorm(n); e <- 0.5 * a + sqrt(0.75) * rnorm(n)   # Gaussian copula linking x and the error
  x <- stats::qexp(stats::pnorm(a))                     # non-normal regressor
  y <- 0.5 * x + e
  b <- copula_regression(y, cbind(x = x), "x")
  ols <- unname(coef(lm(y ~ x))[2])
  expect_lt(abs(b["x"] - 0.5), abs(ols - 0.5))
  expect_lt(abs(b["x"] - 0.5), 0.1)
  expect_gt(cvm_p(rnorm(300)), 0.01)
  expect_lt(cvm_p(rexp(300)), 0.001)
})

test_that("Gaussian copula models cover every predictor combination", {
  cp <- pl_copula(models$simple, corp, set99, nboot = 30, seed = 1)
  expect_s3_class(cp, "pl_copula")
  r <- cp$results[cp$results$construct == "CUSL", ]
  expect_equal(length(unique(r$model)), 7)  # 3 predictors: 2^3 - 1 combinations
  expect_true(all(r$p >= 0 & r$p <= 1))
  expect_equal(sort(cp$normality$construct), sort(unique(spec_edges(models$simple)$from)))
})

test_that("CTA and copulas flow through jobs, reports and the app", {
  a <- list(nboot = 30, alpha = 0.05, seed = 1)
  out <- pl_run_job(list(spec = models$extended, data = corp, settings = set99, engine = "native", cta = a, copula = a))
  expect_s3_class(out$cta, "pl_cta"); expect_s3_class(out$copula, "pl_copula")
  tb <- pl_report_tables(out$result, cta = out$cta, copula = out$copula)
  expect_true(all(c("CTA: summary", "CTA: tetrads", "Gaussian copulas: normality", "Gaussian copulas: models") %in% names(tb)))
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "e", `model-m_example` = "extended")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-nboot` = 30, `run-alpha` = "0.05", `run-seed` = 1,
                      `run-cta` = TRUE, `run-copula` = TRUE, `run-run` = 1)
    expect_s3_class(state$cta, "pl_cta")
    expect_s3_class(state$copula, "pl_copula")
  })
})

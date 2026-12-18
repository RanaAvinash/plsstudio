csem_model <- function(spec) {
  mm <- vapply(spec$constructs, function(k) paste(k$name, if (k$mode == "A") "=~" else "<~", paste(k$indicators, collapse = " + ")), "")
  E <- do.call(rbind, lapply(spec$paths, as.data.frame))
  sm <- vapply(unique(E$to), function(t) paste(t, "~", paste(E$from[E$to == t], collapse = " + ")), "")
  paste(c(mm, sm), collapse = "\n")
}

test_that("model fit equals cSEM's (mode A common factors, mode B composites)", {
  skip_if_not_installed("cSEM")
  X <- plsstudio:::prepare_data(models$extended, corp, set99)
  for (m in c("simple", "extended")) {
    r <- pl_estimate(models[[m]], X, pl_settings(), "native")
    cs <- cSEM::csem(X, csem_model(models[[m]]), .disattenuate = FALSE)
    f <- r$model_fit
    for (sat in c(TRUE, FALSE)) {
      col <- if (sat) "saturated" else "estimated"
      v <- stats::setNames(f[[col]], f$measure)
      expect_equal(v[["SRMR"]], cSEM::calculateSRMR(cs, .saturated = sat), tolerance = 1e-6)
      expect_equal(v[["d_ULS"]], cSEM::calculateDL(cs, .saturated = sat), tolerance = 1e-6)
      # cSEM takes base-10 logarithms in d_G; SmartPLS and Dijkstra-Henseler natural ones
      expect_equal(v[["d_G"]], cSEM::calculateDG(cs, .saturated = sat) * log(10)^2, tolerance = 1e-6)
      expect_equal(v[["Chi-square"]], cSEM::calculateChiSquare(cs, .saturated = sat), tolerance = 1e-6)
    }
    expect_equal(f$estimated[f$measure == "NFI"], cSEM::calculateNFI(cs), tolerance = 1e-6)
    expect_equal(f$saturated[f$measure == "rms_theta"], cSEM::calculateRMSTheta(cs), tolerance = 1e-6)
  }
  # a model whose structural part is saturated fits the same either way
  f <- pl_estimate(models$simple, corp, set99)$model_fit
  expect_equal(f$saturated[1:5], f$estimated[1:5])
})

test_that("the Bollen-Stine fit bootstrap is reproducible and close to cSEM's testOMF", {
  skip_if_not_installed("cSEM")
  X <- plsstudio:::prepare_data(models$extended, corp, set99)
  b <- pl_fit_bootstrap(models$extended, X, pl_settings(), nboot = 300, seed = 1)
  expect_identical(b$table, pl_fit_bootstrap(models$extended, X, pl_settings(), nboot = 300, seed = 1)$table)
  expect_true(all(b$table$hi99 >= b$table$hi95))
  cs <- cSEM::csem(X, csem_model(models$extended), .disattenuate = FALSE)
  t <- cSEM::testOMF(cs, .R = 300, .seed = 1, .alpha = 0.05)
  est <- b$table[b$table$model == "Estimated", ]
  cv <- t$Critical_value
  expect_equal(est$hi95[est$measure == "SRMR"], unname(cv["SRMR", 1]), tolerance = 0.1)
  expect_equal(est$hi95[est$measure == "d_ULS"], unname(cv["dL", 1]), tolerance = 0.1)
  expect_equal(est$hi95[est$measure == "d_G"], unname(cv["dG", 1]) * log(10)^2, tolerance = 0.1)
  expect_error(pl_fit_bootstrap(moderation_model, corp, set99, nboot = 10), "interaction")
})

test_that("data diagnostics match psych::mardia and stats::mahalanobis", {
  skip_if_not_installed("psych")
  d <- pl_diagnostics(models$simple, corp, set99)
  X <- plsstudio:::prepare_data(models$simple, corp, set99)
  ind <- unique(unlist(lapply(models$simple$constructs, `[[`, "indicators")))
  m <- psych::mardia(X[ind], plot = FALSE)
  expect_equal(d$mardia$coefficient[c(1, 3)], c(m$b1p, m$b2p))
  expect_equal(d$mardia$statistic, c(m$skew, m$small.skew, m$kurtosis))
  expect_equal(d$mardia$p[3], m$p.kurt)
  md <- stats::mahalanobis(X[ind], colMeans(X[ind]), stats::cov(X[ind]))
  expect_equal(d$outliers$mahalanobis_d2[order(d$outliers$case)], unname(md))
  expect_equal(d$n_outliers, sum(stats::pchisq(md, length(ind), lower.tail = FALSE) < 0.001))
  expect_equal(d$univariate$shapiro_wilk_p[1], stats::shapiro.test(X[[ind[1]]])$p.value)
})

test_that("CB-SEM reports admissibility checks and residual correlations", {
  skip_if_not_installed("lavaan")
  cb <- pl_cbsem(models$simple, corp, set99)
  ck <- cb$diagnostics$checks
  expect_true(all(ck$status == "ok"))
  rs <- lavaan::lavResiduals(cb$lavaan, type = "cor.bentler")
  top <- cb$diagnostics$residuals[1, ]
  expect_equal(top$residual_correlation, rs$cov[top$indicator_1, top$indicator_2])
  expect_equal(abs(top$z), max(abs(rs$cov.z[lower.tri(rs$cov.z)])))
  # a Heywood case: two indicators that are almost the same variable
  set.seed(1)
  n <- 200; f <- stats::rnorm(n)
  d <- data.frame(a1 = f + stats::rnorm(n, 0, .01), a2 = f + stats::rnorm(n, 0, .01), a3 = f + stats::rnorm(n, 0, .01),
                  b1 = stats::rnorm(n), b2 = stats::rnorm(n), b3 = stats::rnorm(n))
  d$a3 <- -0.2 * d$a1 + stats::rnorm(n)
  s <- pl_spec(list(pl_construct("A", c("a1", "a2", "a3")), pl_construct("B", c("b1", "b2", "b3"))), list(pl_path("A", "B")))
  cb2 <- suppressWarnings(pl_cbsem(s, d))
  expect_s3_class(cb2, "pl_cbsem")
  expect_true(all(c("check", "result", "detail", "status") %in% names(cb2$diagnostics$checks)))
})

test_that("jobs and reports include model fit and diagnostics", {
  out <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native", diagnostics = TRUE,
                         boot = list(nboot = 100, ci = "percentile", alpha = 0.05, seed = 1, cores = 1, fit = TRUE),
                         cbsem = list(cfa = FALSE)))
  tb <- pl_report_tables(out$result, out$boot, cbsem = out$cbsem)
  expect_true(all(c("Model fit", "Model fit: bootstrap (HI95, HI99)", "Diagnostics: univariate normality",
                    "Diagnostics: multivariate normality (Mardia)", "CB-SEM: admissibility checks",
                    "CB-SEM: largest residual correlations") %in% names(tb)))
  expect_true(any(grepl("^Diagnostics: outliers", names(tb))))
  f <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, f); expect_true(file.exists(f))
  out2 <- pl_run_job(list(spec = moderation_model, data = corp, settings = set99, engine = "native",
                          boot = list(nboot = 20, ci = "percentile", alpha = 0.05, seed = 1, cores = 1, fit = TRUE)))
  expect_null(out2$boot$fit_boot)
  expect_false(is.null(out2$result$model_fit))
})

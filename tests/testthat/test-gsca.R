csem_gsca <- function(m, X) {
  E <- do.call(rbind, lapply(m$paths, as.data.frame))
  mm <- paste(c(vapply(m$constructs, function(k) sprintf("%s %s %s", k$name, if (k$mode == "A") "=~" else "<~",
                                                          paste(k$indicators, collapse = "+")), ""),
                vapply(unique(E$to), function(t) sprintf("%s ~ %s", t, paste(E$from[E$to == t], collapse = "+")), "")),
              collapse = "\n")
  o <- cSEM::csem(X, mm, .approach_weights = "GSCA", .disattenuate = FALSE, .iter_max = 3000, .tolerance = 1e-10)
  cSEM::summarize(o)$Estimates
}
cc <- function(m) { d <- corp; ind <- unlist(lapply(m$constructs, `[[`, "indicators")); d[ind][d[ind] == -99] <- NA
                    d[stats::complete.cases(d[ind]), ind] }
setc <- pl_settings(missing_value = -99, missing = "casewise")

test_that("GSCA matches cSEM's GSCA for reflective models", {
  skip_if_not_installed("cSEM")
  m <- models$simple
  r <- pl_gsca(m, corp, setc)
  ref <- csem_gsca(m, cc(m))
  expect_true(r$converged)
  expect_equal(r$paths$estimate, ref$Path_estimates$Estimate, tolerance = 1e-6)
  expect_equal(r$weights$estimate, ref$Weight_estimates$Estimate, tolerance = 1e-6)
  expect_equal(r$loadings$estimate, ref$Loading_estimates$Estimate, tolerance = 1e-6)
  expect_equal(unname(apply(r$scores, 2, stats::var)) * (r$n - 1) / r$n, rep(1, 4))
})

test_that("GSCA reaches the least squares minimum with formative constructs, from any start", {
  m <- models$extended
  r <- pl_gsca(m, corp, setc)
  ind <- unlist(lapply(m$constructs, `[[`, "indicators")); nm <- spec_names(m)
  Z <- gsca_normalize(as.matrix(cc(m)))
  W0 <- matrix(0, length(ind), length(nm), dimnames = list(ind, nm))
  C0 <- matrix(0, length(nm), length(ind), dimnames = list(nm, ind))
  for (k in m$constructs) { W0[k$indicators, k$name] <- 1; if (k$mode == "A") C0[k$name, k$indicators] <- 1 }
  E <- spec_edges(m); B0 <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm)); B0[cbind(E$from, E$to)] <- 1
  f <- gsca_fit(Z, W0, C0, B0, 3000, 1e-9)$f
  set.seed(3)
  for (s in 1:3) {
    Wr <- W0 * matrix(stats::runif(length(W0), 0.1, 1), nrow(W0))
    expect_equal(gsca_fit(Z, Wr, C0, B0, 5000, 1e-9)$f, f, tolerance = 1e-8)
  }
  if (requireNamespace("cSEM", quietly = TRUE)) {
    # cSEM's ALS stops at a higher criterion here; check ours is not worse
    ref <- csem_gsca(m, cc(m))
    parts <- strsplit(ref$Weight_estimates$Name, " [<=]~ ")
    Wc <- W0
    Wc[cbind(match(vapply(parts, `[`, "", 2), ind), match(vapply(parts, `[`, "", 1), nm))] <- ref$Weight_estimates$Estimate
    expect_lte(f, gsca_fit(Z, Wc, C0, B0, 1, 1e-9)$f + 1e-6)
  }
  fit <- stats::setNames(r$fit$value, r$fit$index)
  expect_true(all(fit[c("FIT", "AFIT", "FIT_M", "FIT_S", "GFI")] > 0 & fit[c("FIT", "AFIT", "FIT_M", "FIT_S", "GFI")] < 1))
  expect_lt(fit["AFIT"], fit["FIT"])
  expect_equal(unname(fit["FIT"]), 1 - f / sum((Z %*% cbind(diag(length(ind)), gsca_fit(Z, W0, C0, B0, 3000, 1e-9)$W))^2),
               tolerance = 1e-6)
  expect_equal(r$loadings$type[r$loadings$construct == "QUAL"][1], "correlation")
  expect_error(pl_gsca(moderation_model, corp, set99), "interaction")
})

test_that("GSCA bootstrap gives standard errors and intervals, reproducibly", {
  a <- pl_gsca(models$simple, corp, set99, nboot = 60, seed = 7)
  b <- pl_gsca(models$simple, corp, set99, nboot = 60, seed = 7)
  expect_equal(a$paths$se, b$paths$se)
  expect_true(all(a$paths$se > 0))
  expect_true(all(a$paths$lower <= a$paths$upper))
  expect_equal(a$nboot, 60)
  expect_true(all(c("se", "lower", "upper") %in% names(a$fit)))
})

test_that("GSCA flows through jobs, reports and the app", {
  out <- pl_run_job(list(spec = models$extended, data = corp, settings = set99, engine = "native",
                         gsca = list(nboot = 30, seed = 1)))
  expect_s3_class(out$gsca, "pl_gsca")
  tb <- pl_report_tables(out$result, gsca = out$gsca)
  expect_true(all(c("GSCA: model fit", "GSCA: path coefficients", "GSCA: weights", "GSCA: loadings",
                    "GSCA: R-square", "GSCA: total effects", "GSCA: reliability and validity") %in% names(tb)))
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-alpha` = "0.05", `run-seed` = 1, `run-nboot` = 30,
                      `run-gsca` = TRUE, `run-gsca_boot` = TRUE, `run-gsca_iter` = 3000, `run-run` = 1)
    expect_s3_class(state$gsca, "pl_gsca")
    expect_equal(state$gsca$nboot, 30)
  })
})

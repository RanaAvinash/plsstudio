seminr_fit <- function(m) {
  mm <- do.call(seminr::constructs, lapply(m$constructs, function(k)
    seminr::composite(k$name, k$indicators, weights = if (k$mode == "A") seminr::mode_A else seminr::mode_B)))
  E <- do.call(rbind, lapply(m$paths, as.data.frame))
  sm <- do.call(seminr::relationships, lapply(unique(E$to), function(t) seminr::paths(from = E$from[E$to == t], to = t)))
  suppressMessages(seminr::estimate_pls(corp, mm, sm, missing_value = -99))
}

test_that("FIMIX-PLS reproduces seminrExtras' assess_fimix from the same seed", {
  skip_if_not_installed("seminrExtras")
  ref <- seminrExtras::assess_fimix(seminr_fit(models$simple), K = 2, nstart = 3, seed = 11)
  ours <- pl_fimix(models$simple, corp, set99, K = 2, nstart = 3, seed = 11)
  s <- ours$solutions[["2"]]
  expect_equal(ours$fit$lnL, unname(ref$info_criteria["lnL"]), tolerance = 1e-8)
  for (k in c("AIC", "AIC3", "AIC4", "BIC", "CAIC", "HQ", "EN"))
    expect_equal(ours$fit[[k]], unname(ref$info_criteria[k]), tolerance = 1e-8, info = k)
  expect_equal(unname(s$proportions), unname(ref$segment_proportions), tolerance = 1e-8)
  co <- s$paths[s$paths$segment == 1 & s$paths$from == "LIKE" & s$paths$to == "CUSL", "coef"]
  expect_equal(co, ref$segment_paths[[1]]["LIKE", "CUSL"], tolerance = 1e-8)
  expect_equal(s$assignment, unname(ref$segment_assignment))
})

test_that("FIMIX criteria behave: NFI and EN in [0, 1], parameters counted", {
  f <- pl_fimix(models$simple, corp, set99, K = 2:3, nstart = 2, seed = 1)
  expect_equal(f$fit$K, 2:3)
  expect_true(all(f$fit$EN >= 0 & f$fit$EN <= 1))
  expect_true(all(f$fit$NFI >= 0 & f$fit$NFI <= 1))
  expect_equal(f$fit$parameters, c(2 * (4 + 5) + 1, 3 * (4 + 5) + 2))  # (k + 2) per equation and segment, plus K - 1 shares
  expect_equal(f$fit$MDL5, -2 * f$fit$lnL + 5 * f$fit$parameters * log(344))
})

test_that("PLS-POS reproduces seminrExtras' assess_pos from the same seed", {
  skip_if_not_installed("seminrExtras")
  ref <- seminrExtras::assess_pos(seminr_fit(models$simple), K = 2, nstart = 1, seed = 4)
  ours <- pl_pos(models$simple, corp, set99, K = 2, nstart = 1, seed = 4)
  expect_equal(ours$objective, ref$objective, tolerance = 1e-8)
  expect_equal(ours$assignment, ref$segment_assignment)
  expect_equal(ours$segments[[1]]$r2$r2, unname(ref$segment_rsquared[, 1]), tolerance = 1e-8)
})

test_that("segmentation flows through jobs, reports and the app", {
  out <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native",
                         fimix = list(K = 2:3, nstart = 2, seed = 1), pos = list(K = 2, nstart = 1, seed = 1)))
  tb <- pl_report_tables(out$result, fimix = out$fimix, pos = out$pos)
  expect_true(all(c("FIMIX: fit indices", "FIMIX: segment sizes", "FIMIX: path coefficients", "FIMIX: R-square",
                    "POS: segments", "POS: path coefficients", "POS: R-square", "POS: segment membership") %in% names(tb)))
  f <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, f); expect_true(file.exists(f))
  expect_error(pl_fimix(moderation_model, corp, set99), "interaction")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-seed` = 1, `run-fimix` = TRUE, `run-fimix_k` = c(2, 3),
                      `run-pos` = FALSE, `run-seg_starts` = 2, `run-run` = 1)
    expect_s3_class(state$fimix, "pl_fimix")
    expect_equal(state$fimix$K, 2:3)
  })
})

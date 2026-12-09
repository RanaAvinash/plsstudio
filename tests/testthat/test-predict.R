seminr_model <- function(m) {
  mm <- do.call(seminr::constructs, lapply(m$constructs, function(k)
    seminr::composite(k$name, k$indicators, weights = if (k$mode == "A") seminr::mode_A else seminr::mode_B)))
  E <- do.call(rbind, lapply(m$paths, as.data.frame))
  sm <- do.call(seminr::relationships, lapply(unique(E$to), function(t) seminr::paths(from = E$from[E$to == t], to = t)))
  suppressMessages(seminr::estimate_pls(corp, mm, sm, missing_value = -99))
}

test_that("PLSpredict matches SEMinR's predict_pls on the same folds (DA and EA)", {
  skip_if_not_installed("seminr")
  f <- seminr_model(models$extended)
  for (tech in c("DA", "EA")) {
    set.seed(42)
    s <- summary(seminr::predict_pls(f, technique = get(paste0("predict_", tech), asNamespace("seminr")), noFolds = 10, reps = 3))
    p <- pl_predict(models$extended, corp, set99, reps = 3, approach = tech, seed = 42, cvpat = FALSE)
    expect_equal(p$items$pls_rmse, unname(s$PLS_out_of_sample["RMSE", p$items$indicator]), tolerance = 1e-10)
    expect_equal(p$items$pls_mae, unname(s$PLS_out_of_sample["MAE", p$items$indicator]), tolerance = 1e-10)
    expect_equal(p$items$lm_rmse, unname(s$LM_out_of_sample["RMSE", p$items$indicator]), tolerance = 1e-10)
    expect_equal(p$items$lm_mae, unname(s$LM_out_of_sample["MAE", p$items$indicator]), tolerance = 1e-10)
  }
})

test_that("CVPAT losses match seminrExtras and the t test is the paired t test", {
  skip_if_not_installed("seminrExtras")
  f <- seminr_model(models$extended)
  cv <- suppressWarnings(seminrExtras::assess_cvpat(f, seed = 7, technique = seminr::predict_DA, noFolds = 10, reps = 2, nboot = 20))
  p <- pl_predict(models$extended, corp, set99, reps = 2, approach = "DA", seed = 7)
  lm <- p$cvpat[p$cvpat$benchmark == "Linear model (LM)", ]
  ref <- unclass(cv$CVPAT_compare_LM)  # seminrExtras keeps 7 significant digits
  expect_equal(lm$pls_loss, unname(ref[, "PLS Loss"]), tolerance = 1e-6)
  expect_equal(lm$benchmark_loss, unname(ref[, "LM Loss"]), tolerance = 1e-6)
  expect_equal(lm$loss_difference, unname(ref[, "Diff"]), tolerance = 1e-6)
  expect_equal(lm$construct, c("COMP", "LIKE", "CUSA", "CUSL", "Overall"))
  # IA benchmark: training-sample means; PLS-SEM clearly beats it here
  ia <- p$cvpat[p$cvpat$benchmark == "Indicator average (IA)", ]
  expect_true(all(ia$loss_difference < 0))
  expect_true(all(ia$p < 0.001))
})

test_that("Q2predict uses the training-sample mean benchmark", {
  p <- pl_predict(models$simple, corp, set99, folds = 5, reps = 1, seed = 1, cvpat = FALSE)
  expect_true(all(p$items$q2_predict > 0 & p$items$q2_predict < 1))
  expect_true(all(p$constructs$q2_predict > 0))
  expect_equal(p$constructs$construct, c("CUSA", "CUSL"))
  # one-sided p values are half the two-sided ones when t > 0
  a <- pl_predict(models$simple, corp, set99, folds = 5, reps = 1, seed = 1)$cvpat
  b <- pl_predict(models$simple, corp, set99, folds = 5, reps = 1, seed = 1, cvpat_alternative = "greater")$cvpat
  pos <- a$t > 0
  expect_equal(b$p[pos], a$p[pos] / 2)
})

test_that("unsupported models give a clear error, and reports include prediction tables", {
  expect_error(pl_predict(moderation_model, corp, set99, reps = 1), "interaction")
  expect_error(pl_predict(hoc_model("disjoint_two_stage"), corp, set99, reps = 1), "higher-order")
  out <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native",
                         predict = list(folds = 5, reps = 1, approach = "EA", seed = 1, alternative = "two.sided")))
  tb <- pl_report_tables(out$result, NULL, out$predict)
  expect_true(all(c("PLSpredict: indicators", "PLSpredict: constructs", "CVPAT") %in% names(tb)))
  f <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, f); expect_true(file.exists(f))
  bad <- pl_run_job(list(spec = moderation_model, data = corp, settings = set99, engine = "native",
                         predict = list(folds = 5, reps = 1, approach = "EA", seed = 1, alternative = "two.sided")))
  expect_s3_class(bad$result, "pl_result")
  expect_null(bad$predict)
  expect_match(bad$predict_error, "interaction")
})

test_that("the app runs PLSpredict from the Calculate tab", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-seed` = 1, `run-predict` = TRUE, `run-p_folds` = 5, `run-p_reps` = 1,
                      `run-p_approach` = "EA", `run-p_alt` = "two.sided", `run-run` = 1)
    expect_s3_class(state$predict, "pl_predict")
    expect_equal(state$predict$folds, 5)
  })
})

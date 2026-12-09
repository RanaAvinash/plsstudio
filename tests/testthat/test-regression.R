m4 <- pl_spec(list(pl_construct("X", paste0("comp_", 1:3)), pl_construct("M", "cusa"), pl_construct("Y", paste0("cusl_", 1:3))),
              list(pl_path("X", c("M", "Y")), pl_path("M", "Y")), name = "m4")
m7 <- pl_spec(list(pl_construct("X", paste0("comp_", 1:3)), pl_construct("W", paste0("like_", 1:3)),
                   pl_construct("M", "cusa"), pl_construct("Y", paste0("cusl_", 1:3))),
              list(pl_path(c("X", "W", "X*W"), "M"), pl_path(c("X", "M"), "Y")), name = "m7",
              interactions = pl_interaction("X", "W"))
logit_model <- pl_spec(list(pl_construct("TYPE", "servicetype"), pl_construct("CUSA", "cusa"),
                            pl_construct("COMP", paste0("comp_", 1:3)), pl_construct("LIKE", paste0("like_", 1:3))),
                       pl_path(c("COMP", "LIKE", "CUSA"), "TYPE"), name = "logit")

test_that("linear regression matches lm, sandwich, lmtest and car", {
  r <- pl_regression(models$simple, corp, set99, se_type = "HC3")
  X <- reg_variables(models$simple, corp, set99)
  expect_equal(X$COMP, rowMeans(prepare_data(models$simple, corp, set99)[paste0("comp_", 1:3)]))
  f <- stats::lm(CUSL ~ COMP + LIKE + CUSA, X)
  co <- r$coefficients[r$coefficients$dependent == "CUSL", ]
  expect_equal(co$coef, unname(stats::coef(f)))
  expect_equal(co$se, unname(sqrt(diag(sandwich::vcovHC(f, "HC3")))))
  for (hc in c("HC0", "HC4")) {
    r2 <- pl_regression(models$simple, corp, set99, target = "CUSL", se_type = hc)
    expect_equal(r2$coefficients$se, unname(sqrt(diag(sandwich::vcovHC(f, hc)))), info = hc)
  }
  rc <- pl_regression(models$simple, corp, set99, target = "CUSL")
  expect_equal(rc$coefficients$se, unname(summary(f)$coefficients[, 2]))
  s <- r$summary[r$summary$dependent == "CUSL", ]
  expect_equal(s$r2, summary(f)$r.squared); expect_equal(s$r2_adj, summary(f)$adj.r.squared)
  expect_equal(s$F, unname(summary(f)$fstatistic[1]))
  expect_equal(s$breusch_pagan, unname(lmtest::bptest(f)$statistic))
  expect_equal(s$durbin_watson, unname(lmtest::dwtest(f)$statistic))
  expect_equal(r$collinearity$VIF[r$collinearity$dependent == "CUSL"], unname(car::vif(f)))
  expect_equal(co$std_coef[-1], unname(stats::coef(f)[-1] * sapply(X[c("COMP", "LIKE", "CUSA")], stats::sd) / stats::sd(X$CUSL)))
  a <- r$anova[r$anova$dependent == "CUSL", ]
  expect_equal(a$sum_of_squares[2], sum(stats::resid(f)^2))
  z <- pl_regression(models$simple, corp, set99, metric = "standardized")
  expect_equal(z$coefficients$coef[z$coefficients$term != "(Intercept)"], z$coefficients$std_coef[z$coefficients$term != "(Intercept)"])
})

test_that("logistic regression matches glm and pROC", {
  lg <- pl_logistic(logit_model, corp, set99, target = "TYPE")
  X <- reg_variables(logit_model, corp, set99)
  g <- stats::glm(I(TYPE == 2) ~ COMP + LIKE + CUSA, stats::binomial(), X)
  expect_equal(lg$coefficients$coef, unname(stats::coef(g)), tolerance = 1e-6)
  expect_equal(lg$coefficients$se, unname(summary(g)$coefficients[, 2]), tolerance = 1e-6)
  expect_equal(lg$fit$value[lg$fit$measure == "Log-likelihood"], as.numeric(stats::logLik(g)), tolerance = 1e-8)
  expect_equal(lg$fit$value[lg$fit$measure == "AIC"], stats::AIC(g), tolerance = 1e-8)
  expect_equal(lg$classification$value[lg$classification$measure == "AUC"],
               as.numeric(pROC::auc(X$TYPE, stats::fitted(g), quiet = TRUE)))
  expect_equal(sum(lg$confusion[, 2:3]), 344)
  expect_error(pl_logistic(models$simple, corp, set99, target = "CUSL"), "binary")
})

test_that("PROCESS reproduces simple mediation (model 4) and moderated mediation (model 7)", {
  p4 <- pl_process(m4, corp, set99, nboot = 200, seed = 1)
  X <- reg_variables(m4, corp, set99)
  a <- unname(stats::coef(stats::lm(M ~ X, X))[2]); b <- unname(stats::coef(stats::lm(Y ~ X + M, X))[3])
  ind <- p4$effects[p4$effects$path == "X -> M -> Y", ]
  expect_equal(ind$effect, a * b)
  expect_true(ind$lower < ind$effect && ind$effect < ind$upper)
  expect_equal(p4$effects$effect[p4$effects$path == "X -> Y"], unname(stats::coef(stats::lm(Y ~ X + M, X))[2]))
  expect_null(p4$index)
  p7 <- pl_process(m7, corp, set99, metric = "mean_centered", nboot = 200, seed = 1)
  X7 <- reg_variables(m7, corp, set99, metric = "mean_centered")
  expect_equal(mean(X7$X), 0)
  f1 <- stats::coef(stats::lm(M ~ X + W + I(X * W), X7)); b7 <- stats::coef(stats::lm(Y ~ X + M, X7))[["M"]]
  idx <- p7$index[p7$index$path == "X -> M -> Y", ]
  expect_equal(idx$index, unname(f1[4] * b7)); expect_equal(idx$moderator, "W")
  w <- stats::quantile(X7$W, c(0.16, 0.5, 0.84), type = 6)
  cie <- p7$effects[p7$effects$path == "X -> M -> Y", ]
  expect_equal(cie$effect, unname((f1[2] + f1[4] * w) * b7))
  sd7 <- pl_process(m7, corp, set99, metric = "mean_centered", probe = "sd", nboot = 0)
  w2 <- c(-1, 0, 1) * stats::sd(X7$W)
  expect_equal(sd7$effects$effect[sd7$effects$path == "X -> M -> Y"], unname((f1[2] + f1[4] * w2) * b7))
  again <- pl_process(m7, corp, set99, metric = "mean_centered", nboot = 200, seed = 1)
  expect_equal(again$effects$lower, p7$effects$lower)
})

test_that("regression, logistic and PROCESS flow through jobs, reports and the app", {
  out <- pl_run_job(list(spec = m7, data = corp, settings = set99, engine = "native",
                         regression = list(se_type = "HC3"), process = list(nboot = 50, metric = "mean_centered")))
  expect_s3_class(out$regression, "pl_regression"); expect_s3_class(out$process, "pl_process")
  out2 <- pl_run_job(list(spec = logit_model, data = corp, settings = set99, engine = "native",
                          logistic = list(target = "TYPE")))
  expect_s3_class(out2$logistic, "pl_logistic")
  tb <- pl_report_tables(out$result, regression = out$regression, logistic = out2$logistic, process = out$process)
  expect_true(all(c("Regression: summary", "Regression: coefficients", "Regression: ANOVA", "Logistic: coefficients",
                    "Logistic: confusion matrix", "PROCESS: equations", "PROCESS: direct and indirect effects",
                    "PROCESS: index of moderated mediation") %in% names(tb)))
  f <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, f); expect_true(file.exists(f))
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-alpha` = "0.05", `run-seed` = 1, `run-nboot` = 50,
                      `run-regression` = TRUE, `run-process` = TRUE, `run-logistic` = FALSE,
                      `run-reg_scores` = "mean", `run-reg_metric` = "unstandardized", `run-reg_se` = "classic",
                      `run-reg_probe` = "percentiles", `run-run` = 1)
    expect_s3_class(state$regression, "pl_regression")
    expect_s3_class(state$process, "pl_process")
  })
})

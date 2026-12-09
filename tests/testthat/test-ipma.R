ipma_ext <- function(...) suppressWarnings(pl_ipma(models$extended, corp, set99, target = "CUSL", scale_min = 1, scale_max = 7, ...))

test_that("IPMA importance is the unstandardised total effect on rescaled scores", {
  ip <- ipma_ext()
  res <- pl_estimate(models$extended, corp, set99, "native")
  # rescaled scores are exact linear transformations of the standardised scores
  sc <- run_engine(models$extended, prepare_data(models$extended, corp, set99), pl_settings(), "native")$scores
  for (k in colnames(ip$scores)) expect_equal(abs(cor(ip$scores[, k], sc[, k])), 1, tolerance = 1e-10)
  # unstandardised paths: OLS on the rescaled scores, and std paths times SD ratios
  S <- as.data.frame(ip$scores)
  b <- coef(lm(CUSL ~ COMP + LIKE + CUSA, S))
  expect_equal(unname(ip$unstd_paths[c("COMP", "LIKE", "CUSA"), "CUSL"]), unname(b[-1]), tolerance = 1e-10)
  p <- res$paths
  expect_equal(ip$unstd_paths["LIKE", "CUSL"],
               p$coef[p$from == "LIKE" & p$to == "CUSL"] * sd(S$CUSL) / sd(S$LIKE), tolerance = 1e-10)
  # standardised importance = total effects of the model
  te <- res$total_effects
  expect_equal(ip$constructs$importance_std, unname(te[ip$constructs$construct, "CUSL"]), tolerance = 1e-10)
  expect_setequal(ip$constructs$construct, c("QUAL", "PERF", "CSOR", "ATTR", "COMP", "LIKE", "CUSA"))
  expect_true(all(ip$constructs$performance > 0 & ip$constructs$performance < 100))
  # indicator importances add up to the construct importance
  agg <- tapply(ip$indicators$importance, ip$indicators$construct, sum)
  expect_equal(as.numeric(agg[ip$constructs$construct]), ip$constructs$importance, tolerance = 1e-10)
})

test_that("IPMA is close to seminrExtras (which approximates the rescaled weights)", {
  skip_if_not_installed("seminrExtras")
  mm <- do.call(seminr::constructs, lapply(models$extended$constructs, function(k)
    seminr::composite(k$name, k$indicators, weights = if (k$mode == "A") seminr::mode_A else seminr::mode_B)))
  E <- do.call(rbind, lapply(models$extended$paths, as.data.frame))
  sm <- do.call(seminr::relationships, lapply(unique(E$to), function(t) seminr::paths(from = E$from[E$to == t], to = t)))
  f <- suppressMessages(seminr::estimate_pls(corp, mm, sm, missing_value = -99))
  ref <- suppressWarnings(seminrExtras::assess_ipma(f, "CUSL", 1, 7))
  ip <- ipma_ext()
  k <- ip$constructs$construct
  expect_equal(ip$constructs$importance_std, unname(ref$importance_std[k]), tolerance = 1e-6)
  expect_lt(max(abs(ip$constructs$performance - ref$performance[k])), 2)
  expect_lt(max(abs(ip$constructs$importance - ref$importance_unstd[k])), 0.02)
})

test_that("IPMA options: direct predecessors, observed ranges, per-indicator ranges, errors", {
  d <- ipma_ext(predecessors = "direct")
  expect_setequal(d$constructs$construct, c("COMP", "LIKE", "CUSA"))
  obs <- suppressWarnings(pl_ipma(models$extended, corp, set99, target = "CUSL"))
  expect_equal(obs$scale_source, "observed")
  expect_equal(min(obs$scale$min), 1)
  items <- obs$scale$indicator
  per <- suppressWarnings(pl_ipma(models$extended, corp, set99, target = "CUSL",
                                  scale_min = setNames(rep(1, length(items)), items),
                                  scale_max = setNames(rep(7, length(items)), items)))
  expect_equal(per$constructs$performance, ipma_ext()$constructs$performance)
  expect_warning(pl_ipma(models$extended, corp, set99, target = "CUSL", scale_min = 1, scale_max = 7), "Negative outer weights")
  expect_error(pl_ipma(models$extended, corp, set99, target = "QUAL"), "endogenous")
  expect_error(pl_ipma(models$extended, corp, set99, target = "CUSL", scale_min = 2, scale_max = 7), "outside")
  expect_error(pl_ipma(moderation_model, corp, set99, target = "CUSL"), "interaction")
})

test_that("IPMA flows through jobs, reports and the app", {
  out <- pl_run_job(list(spec = models$extended, data = corp, settings = set99, engine = "native",
                         ipma = list(target = "CUSL", scale_min = 1, scale_max = 7, predecessors = "all")))
  tb <- pl_report_tables(out$result, ipma = out$ipma)
  expect_true(all(c("IPMA: constructs", "IPMA: indicators") %in% names(tb)))
  expect_true("IPMA warning" %in% tb$Overview$item)
  f <- tempfile(fileext = ".png"); grDevices::png(f); pl_plot_ipma(out$ipma); pl_plot_ipma(out$ipma, "indicators"); grDevices::dev.off()
  expect_true(file.exists(f))
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "e", `model-m_example` = "extended")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-seed` = 1, `run-predict` = FALSE,
                      `run-ipma` = TRUE, `run-ipma_target` = "CUSL", `run-ipma_pred` = "all",
                      `run-ipma_range` = "fixed", `run-ipma_min` = 1, `run-ipma_max` = 7, `run-run` = 1)
    expect_s3_class(state$ipma, "pl_ipma")
    expect_equal(state$ipma$target, "CUSL")
  })
})

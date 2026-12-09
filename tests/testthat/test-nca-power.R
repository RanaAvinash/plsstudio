nca_ref_test <- function(S, k, target, nperm, seed, skip_offsets = 0) {
  ld <- NCA:::p_create_loop_data(S[k], S[target], NCA:::p_scope(S[k], NULL), FALSE, FALSE, 1, 0.95, NULL)
  an <- list(ce_fdh = NCA:::p_nca_wrapper("ce_fdh", ld, NULL, 1))
  ld$ce_fdh_ceiling <- an$ce_fdh$ceiling
  an$cr_fdh <- NCA:::p_nca_wrapper("cr_fdh", ld, NULL, 1)
  set.seed(seed)
  for (i in seq_len(skip_offsets)) sample.int(2^24, 1)
  utils::capture.output(tt <- NCA:::p_test(an, ld, list(rep = nperm, p_confidence = 0.95, p_threshold = 0.05), 1))
  tt$test
}

test_that("NCA effect sizes and bottlenecks equal the NCA package, permutation tests reproduce its scheme", {
  skip_if_not_installed("NCA")
  r <- pl_nca(models$extended, corp, set99, target = "CUSL", conditions = c("QUAL", "CUSA"),
              scale_min = 1, scale_max = 7, nperm = 200, seed = 5)
  S <- r$scores
  utils::capture.output(ref <- NCA::nca_analysis(S, c("QUAL", "CUSA"), "CUSL", ceilings = c("ce_fdh", "cr_fdh"),
                                                 bottleneck.x = "percentage.range", bottleneck.y = "percentage.range"))
  for (k in c("QUAL", "CUSA")) for (cl in c("ce_fdh", "cr_fdh")) {
    lab <- toupper(sub("_", "-", cl))
    expect_equal(r$effects$effect_size[r$effects$condition == k & r$effects$ceiling == lab],
                 as.numeric(ref$summaries[[k]]$params["Effect size", cl]))
    # the native effect sizes used for the permutations agree with the package
    th <- c(range(S[[k]]), range(S$CUSL))
    expect_equal(unname(nca_effects(S[[k]], S$CUSL, th)[cl]), as.numeric(ref$summaries[[k]]$params["Effect size", cl]))
  }
  expect_equal(r$bottlenecks[["CE-FDH"]][["QUAL"]], as.data.frame(ref$bottlenecks$ce_fdh)[["QUAL"]])
  for (j in 1:2) {
    k <- c("QUAL", "CUSA")[j]
    tt <- nca_ref_test(S, k, "CUSL", 200, 5, skip_offsets = j - 1)
    expect_equal(unname(r$permutations[[k]]["ce_fdh", ]), tt$ce_fdh$data)
    expect_equal(unname(r$permutations[[k]]["cr_fdh", ][!is.na(r$permutations[[k]]["cr_fdh", ])]), tt$cr_fdh$data)
    expect_equal(r$effects$p[r$effects$condition == k], c(tt$ce_fdh$p_value, tt$cr_fdh$p_value))
  }
})

test_that("NCA options: score types, theoretical scope, d benchmarks", {
  skip_if_not_installed("NCA")
  r <- pl_nca(models$extended, corp, set99, target = "CUSL", scale_min = 1, scale_max = 7, scope = "theoretical", nperm = 0)
  expect_equal(r$conditions, c("QUAL", "PERF", "CSOR", "ATTR", "COMP", "LIKE", "CUSA"))
  expect_true(all(is.na(r$effects$p)))
  S <- r$scores
  expect_equal(unname(nca_effects(S$CUSA, S$CUSL, c(0, 100, 0, 100))["ce_fdh"]),
               r$effects$effect_size[r$effects$condition == "CUSA" & r$effects$ceiling == "CE-FDH"])
  u <- pl_nca(models$extended, corp, set99, target = "CUSA", scores = "unstandardized", nperm = 0)
  expect_true(all(u$scores$CUSA >= 1 & u$scores$CUSA <= 7))
  s <- pl_nca(models$extended, corp, set99, target = "CUSA", scores = "standardized", nperm = 0)
  expect_equal(mean(s$scores$CUSA), 0, tolerance = 1e-8)
  expect_equal(nca_size(c(0.05, 0.2, 0.4, 0.6)), c("small", "medium", "large", "very large"))
  expect_error(pl_nca(models$extended, corp, set99, target = "QUAL"), "endogenous")
  expect_error(pl_nca(models$extended, corp, set99, target = "CUSA", scores = "standardized", scope = "theoretical"), "rescaled")
})

test_that("power analysis matches pwr and the inverse square root constants", {
  p <- pl_power(models$extended, corp, set99)
  e <- p$equations
  expect_equal(e$n_medium[e$predictors == 4][1], 85)    # G*Power: f2 = 0.15, 4 predictors, 80%
  expect_equal(e$n_large[e$predictors == 2][1], 31)
  if (requireNamespace("pwr", quietly = TRUE)) {
    for (i in seq_len(nrow(e))) {
      expect_equal(e$power[i], pwr::pwr.f2.test(u = e$predictors[i], v = 344 - e$predictors[i] - 1, f2 = e$f2[i])$power)
      ref <- pwr::pwr.f2.test(u = e$predictors[i], f2 = 0.02, power = 0.8)
      expect_equal(e$n_small[i], ceiling(ref$v) + e$predictors[i] + 1)
    }
  }
  expect_equal(p$isr$z_sum, 2.486, tolerance = 1e-3)    # Kock and Hadaya (2018), 5%, 80%
  expect_equal(pl_power(models$simple, alpha = 0.01, pmin = 0.2)$isr$n_min, ceiling((3.168 / 0.2)^2))
  expect_equal(pl_power(models$simple, alpha = 0.10, pmin = 0.2)$isr$n_min, ceiling((2.123 / 0.2)^2))
  expect_equal(p$isr$pmin, min(abs(p$paths$coef)[abs(p$paths$coef) >= 0.1]))
  expect_null(pl_power(models$simple)$paths)
})

test_that("NCA and power flow through jobs, reports and the app", {
  skip_if_not_installed("NCA")
  out <- pl_run_job(list(spec = models$extended, data = corp, settings = set99, engine = "native",
                         nca = list(target = "CUSL", nperm = 50, scale_min = 1, scale_max = 7), power = list(power = 0.9)))
  expect_s3_class(out$nca, "pl_nca"); expect_s3_class(out$power, "pl_power")
  tb <- pl_report_tables(out$result, nca = out$nca, power = out$power)
  expect_true(all(c("NCA: effect sizes", "NCA: bottlenecks (CE-FDH)", "Power: equations", "Power: paths",
                    "Power: inverse square root") %in% names(tb)))
  f <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, f); expect_true(file.exists(f))
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "e", `model-m_example` = "extended")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-alpha` = "0.05", `run-seed` = 1, `run-ipma_range` = "fixed",
                      `run-ipma_min` = 1, `run-ipma_max` = 7, `run-nca` = TRUE, `run-nca_target` = "CUSL",
                      `run-nca_scores` = "rescaled", `run-nca_ceilings` = c("ce_fdh", "cr_fdh"),
                      `run-nca_scope` = "empirical", `run-nca_nperm` = 50, `run-nca_steps` = 10,
                      `run-nca_bottleneck` = "percentage.range", `run-power` = TRUE, `run-power_target` = 0.8,
                      `run-power_pmin` = NA, `run-run` = 1)
    expect_s3_class(state$nca, "pl_nca")
    expect_equal(state$nca$target, "CUSL")
    expect_s3_class(state$power, "pl_power")
  })
})

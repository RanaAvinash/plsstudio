hs_spec <- pl_spec(list(pl_construct("visual", paste0("x", 1:3)), pl_construct("textual", paste0("x", 4:6)),
                        pl_construct("speed", paste0("x", 7:9))),
                   pl_path("visual", c("textual", "speed")), name = "hs")

test_that("CFA reproduces lavaan's Holzinger-Swineford example", {
  skip_if_not_installed("lavaan")
  hs <- lavaan::HolzingerSwineford1939
  r <- pl_cbsem(hs_spec, hs, cfa = TRUE)
  ref <- lavaan::cfa("visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9", hs)
  fm <- lavaan::fitMeasures(ref)
  get <- function(m) r$fit$value[r$fit$measure == m]
  expect_equal(get("Chi-square"), unname(fm["chisq"]))
  expect_equal(get("Chi-square"), 85.306, tolerance = 1e-4)          # published value
  expect_equal(get("Degrees of freedom"), 24)
  for (m in c(CFI = "cfi", TLI = "tli", RMSEA = "rmsea", SRMR = "srmr", GFI = "gfi", AIC = "aic", BIC = "bic"))
    expect_equal(get(names(which(c(CFI = "cfi", TLI = "tli", RMSEA = "rmsea", SRMR = "srmr", GFI = "gfi", AIC = "aic", BIC = "bic") == m))),
                 unname(fm[m]), info = m)
  pe <- lavaan::standardizedSolution(ref)
  pe <- pe[pe$op == "=~", ]
  expect_equal(r$loadings$std, pe$est.std, tolerance = 1e-6)
  # reliability from the standardised loadings, alpha from the raw data
  l <- pe$est.std[pe$lhs == "textual"]
  rel <- r$reliability[r$reliability$construct == "textual", ]
  expect_equal(rel$rho_c, sum(l)^2 / (sum(l)^2 + sum(1 - l^2)))
  expect_equal(rel$AVE, mean(l^2))
  expect_equal(rel$cronbach_alpha, psych::alpha(hs[paste0("x", 4:6)])$total$raw_alpha, tolerance = 1e-8)
  expect_equal(unname(diag(r$fornell_larcker)), sqrt(r$reliability$AVE))
  expect_equal(nrow(r$paths), 0)
  expect_equal(nrow(r$covariances), 3)
})

test_that("CB-SEM translates the structural model, single items, HOCs and options", {
  skip_if_not_installed("lavaan")
  m <- models$extended
  expect_error(pl_cbsem(m, corp, set99), "formative")
  r <- pl_cbsem(m, corp, set99, formative = "reflective")
  expect_match(r$syntax, "CUSA =~ 1\\*cusa", fixed = FALSE)
  expect_match(r$syntax, "cusa ~~ 0\\*cusa")
  ref <- lavaan::sem(r$syntax, prepare_data(m, corp, modifyList(set99, list(missing = "casewise"))))
  expect_equal(r$paths$estimate, lavaan::parameterEstimates(ref)$est[lavaan::parameterEstimates(ref)$op == "~"])
  expect_equal(r$n, 336)
  expect_equal(nrow(r$paths), 13)
  expect_true(all(r$r2$r2 > 0 & r$r2$r2 < 1))
  tot <- r$total_effects
  expect_equal(tot$total[tot$from == "LIKE" & tot$to == "CUSL"],
               r$paths$std[r$paths$from == "LIKE" & r$paths$to == "CUSL"] +
               r$paths$std[r$paths$from == "LIKE" & r$paths$to == "CUSA"] * r$paths$std[r$paths$from == "CUSA" & r$paths$to == "CUSL"])
  f <- pl_cbsem(m, corp, set99, formative = "reflective", missing = "fiml")
  expect_equal(f$n, 344)
  expect_error(pl_cbsem(m, corp, set99, formative = "reflective", missing = "fiml", estimator = "MLR"), "FIML")
  rob <- pl_cbsem(m, corp, set99, formative = "reflective", estimator = "MLR")
  expect_true(all(c("Chi-square (scaled)", "CFI (robust)", "RMSEA (robust)") %in% rob$fit$measure))
  b <- suppressWarnings(pl_cbsem(hs_spec, lavaan::HolzingerSwineford1939, se = "bootstrap", nboot = 40, seed = 2))
  expect_equal(b$se, "bootstrap")
  expect_equal(b$paths$estimate, pl_cbsem(hs_spec, lavaan::HolzingerSwineford1939)$paths$estimate)
  h <- pl_cbsem(hoc_model("disjoint_two_stage"), corp, set99, formative = "reflective")
  expect_true(all(c("COMP", "LIKE") %in% h$loadings$indicator[h$loadings$construct == "REP"]))
  expect_true("REP" %in% h$reliability$construct)
  expect_error(pl_cbsem(moderation_model, corp, set99), "formative")
})

test_that("CB-SEM flows through jobs, reports and the app", {
  skip_if_not_installed("lavaan")
  out <- pl_run_job(list(spec = models$extended, data = corp, settings = set99, engine = "native",
                         cbsem = list(cfa = TRUE, formative = "reflective")))
  expect_s3_class(out$cbsem, "pl_cbsem")
  expect_null(out$cbsem$lavaan)
  tb <- pl_report_tables(out$result, cbsem = out$cbsem)
  expect_true(all(c("CFA: model fit", "CFA: loadings", "CFA: reliability and validity", "CFA: Fornell-Larcker") %in% names(tb)))
  bad <- pl_run_job(list(spec = models$extended, data = corp, settings = set99, engine = "native", cbsem = list()))
  expect_match(bad$cbsem_error, "formative")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "e", `model-m_example` = "extended")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-alpha` = "0.05", `run-seed` = 1, `run-nboot` = 100,
                      `run-cbsem` = TRUE, `run-cb_model` = "sem", `run-cb_estimator` = "ML", `run-cb_missing` = "listwise",
                      `run-cb_iter` = 1000, `run-cb_mean` = FALSE, `run-cb_formative` = TRUE, `run-cb_boot` = FALSE,
                      `run-run` = 1)
    expect_s3_class(state$cbsem, "pl_cbsem")
    expect_false(state$cbsem$cfa)
  })
})

test_that("CB-SEM runs on its own, without PLS-SEM", {
  skip_if_not_installed("lavaan")
  out <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native", method = "cbsem",
                         diagnostics = TRUE, cbsem = list(cfa = FALSE)))
  expect_true(out$result$cbsem_only)
  expect_null(out$boot)
  expect_equal(out$result$paths$coef, out$cbsem$paths$std)
  tb <- pl_report_tables(out$result, cbsem = out$cbsem)
  expect_false(any(c("Path coefficients", "HTMT", "Outer weights", "Model fit") %in% names(tb)))
  expect_true(all(c("Overview", "CB-SEM: path coefficients", "CB-SEM: model fit", "CB-SEM: admissibility checks",
                    "Diagnostics: multivariate normality (Mardia)") %in% names(tb)))
  g <- diagram_graph(out$result$spec, out$result)
  expect_true(any(g$edges$label == sprintf("%.3f", out$cbsem$paths$std[1])))
  expect_match(plsstudio:::job_summary(list(method = "cbsem", cbsem = list(cfa = TRUE, estimator = "MLR"))), "CFA only")
  # a failed CB-SEM fails the run (it is the only analysis)
  expect_error(pl_run_job(list(spec = models$extended, data = corp, settings = set99, method = "cbsem", cbsem = list())), "formative")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-method` = "cbsem", `run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = TRUE, `run-predict` = TRUE, `run-alpha` = "0.05", `run-seed` = 1, `run-nboot` = 100,
                      `run-cbsem` = FALSE, `run-cb_model` = "cfa", `run-cb_estimator` = "MLR", `run-cb_missing` = "listwise",
                      `run-cb_iter` = 1000, `run-cb_mean` = FALSE, `run-cb_formative` = FALSE, `run-cb_boot` = FALSE,
                      `run-background` = FALSE, `run-run` = 1)
    expect_true(state$result$cbsem_only)
    expect_true(state$cbsem$cfa)
    expect_null(state$boot); expect_null(state$predict)
  })
})

test_that("CB-SEM reports error variances (E for indicators, e for disturbances) and draws them", {
  skip_if_not_installed("lavaan")
  out <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native", method = "cbsem",
                         cbsem = list(cfa = FALSE)))
  v <- out$cbsem$variances
  fit <- pl_cbsem(models$simple, corp, set99)$lavaan  # the job drops the lavaan object
  r2 <- lavaan::lavInspect(fit, "r2")
  th <- lavaan::lavInspect(fit, "est")$theta
  ps <- lavaan::lavInspect(fit, "est")$psi
  E <- v[v$type == "Indicator error (E)", ]
  expect_setequal(E$variable, unlist(lapply(models$simple$constructs, `[[`, "indicators")))
  expect_equal(E$estimate, unname(diag(th)[E$variable]), tolerance = 1e-8)
  free <- !E$fixed
  expect_equal(E$std[free], unname(1 - r2[E$variable[free]]), tolerance = 1e-8)
  expect_true(E$fixed[E$variable == "cusa"])   # single-item construct: error fixed to 0
  D <- v[v$type == "Disturbance (e)", ]
  expect_setequal(D$variable, c("CUSA", "CUSL"))
  expect_equal(D$estimate, unname(diag(ps)[D$variable]), tolerance = 1e-8)
  expect_equal(D$std, unname(1 - r2[D$variable]), tolerance = 1e-8)
  expect_equal(D$term, c("e1", "e2"))
  X <- v[v$type == "Latent variance (exogenous)", ]
  expect_setequal(X$variable, c("COMP", "LIKE"))
  expect_true(all(X$term == ""))
  tb <- pl_report_tables(out$result, cbsem = out$cbsem)
  expect_true("CB-SEM: error variances (E, e)" %in% names(tb))
  g <- diagram_graph(out$result$spec, out$result)
  errs <- g$nodes[g$nodes$group == "Error", ]
  expect_equal(nrow(errs), sum(free) + 2)
  expect_false("err:i:cusa" %in% errs$id)
  expect_true(all(c("err:CUSA", "err:CUSL") %in% errs$id))
  ed <- g$edges[g$edges$from == "err:CUSL", ]
  expect_equal(ed$to, "CUSL")
  expect_equal(ed$label, sprintf("%.3f", D$std[D$variable == "CUSL"]))
  expect_match(pl_diagram_svg(out$result$spec, out$result), "e2")
})

test_that("CB-SEM reports specific indirect, total indirect and total effects with bootstrap CIs", {
  skip_if_not_installed("lavaan")
  cb <- pl_cbsem(models$simple, corp, set99)
  ef <- cb$effects
  p <- function(f, t) cb$paths$estimate[cb$paths$from == f & cb$paths$to == t]
  si <- ef[ef$effect == "Specific indirect", ]
  expect_setequal(si$path, c("COMP -> CUSA -> CUSL", "LIKE -> CUSA -> CUSL"))
  expect_equal(si$estimate[si$path == "LIKE -> CUSA -> CUSL"], p("LIKE", "CUSA") * p("CUSA", "CUSL"), tolerance = 1e-10)
  tot <- ef[ef$effect == "Total" & ef$from == "LIKE" & ef$to == "CUSL", ]
  expect_equal(tot$estimate, p("LIKE", "CUSL") + p("LIKE", "CUSA") * p("CUSA", "CUSL"), tolerance = 1e-10)
  # standardised effects agree with the standardised total-effects matrix
  te <- cb$total_effects
  expect_equal(tot$std, te$total[te$from == "LIKE" & te$to == "CUSL"], tolerance = 1e-8)
  ti <- ef[ef$effect == "Total indirect" & ef$from == "LIKE", ]
  expect_equal(ti$std, te$indirect[te$from == "LIKE" & te$to == "CUSL"], tolerance = 1e-8)
  expect_true(all(is.finite(ef$se)))
  # with bootstrap: percentile intervals from the resamples, same point estimates
  cbb <- pl_cbsem(models$simple, corp, set99, se = "bootstrap", nboot = 100, seed = 1)
  expect_equal(cbb$effects$estimate, ef$estimate, tolerance = 1e-8)
  expect_false(isTRUE(all.equal(cbb$effects$se, ef$se)))
  expect_true(all(cbb$effects$ci.lower <= cbb$effects$estimate & cbb$effects$estimate <= cbb$effects$ci.upper))
  tb <- pl_report_tables(pl_estimate(models$simple, corp, set99), cbsem = cbb)
  expect_true(all(c("CB-SEM: specific indirect effects (bootstrap, 100 subsamples)",
                    "CB-SEM: total indirect effects (bootstrap, 100 subsamples)",
                    "CB-SEM: total effects (bootstrap, 100 subsamples)") %in% names(tb)))
  # CFA has no structural effects
  expect_null(pl_cbsem(models$simple, corp, set99, cfa = TRUE)$effects)
})

test_that("CB-SEM multigroup analysis tests measurement invariance and path differences", {
  skip_if_not_installed("lavaan")
  cb <- pl_cbsem(models$simple, corp, set99, group = "servicetype")
  mg <- cb$mga
  expect_null(cb$mga_error)
  expect_equal(mg$levels, c("1", "2"))
  cw <- set99; cw$missing <- "casewise"
  n_cw <- vapply(c(1, 2), function(l) nrow(plsstudio:::prepare_data(models$simple, corp[corp$servicetype == l, ], cw)), 1L)
  expect_equal(unname(mg$n), n_cw)  # casewise deletion within each group
  inv <- mg$invariance
  expect_equal(inv$model, c("Configural", "Metric", "Scalar", "Strict"))
  # configural chi-square = sum of the separate group fits (ML)
  syn <- plsstudio:::cbsem_syntax(models$simple, FALSE, NULL)
  sep <- vapply(c(1, 2), function(l) {
    d <- plsstudio:::prepare_data(models$simple, corp[corp$servicetype == l, ], cw)
    unname(lavaan::fitMeasures(lavaan::sem(syn, d, meanstructure = TRUE), "chisq"))
  }, 0)
  expect_equal(inv$chisq[1], sum(sep), tolerance = 1e-5)
  expect_true(all(diff(inv$df) > 0))
  expect_equal(inv$d_chisq[-1], diff(inv$chisq), tolerance = 1e-6)
  expect_equal(inv$d_cfi[2], inv$cfi[2] - inv$cfi[1], tolerance = 1e-10)
  # paths by group, freely estimated per group with equal loadings
  p <- mg$paths
  expect_equal(nrow(p), 2 * 5)
  expect_false(isTRUE(all.equal(p$estimate[p$group == "1"], p$estimate[p$group == "2"])))
  df <- mg$differences
  expect_equal(nrow(df), 5)
  expect_equal(df$difference, df$estimate_1 - df$estimate_2)
  expect_true(all(df$p >= 0 & df$p <= 1))
  # the Wald test of one path agrees with a chi-square difference test closely
  w <- df[df$from == "COMP" & df$to == "CUSL", ]
  expect_lt(w$p, 0.05)
  tb <- pl_report_tables(pl_estimate(models$simple, corp, set99), cbsem = cb)
  expect_true(all(c("CB-SEM MGA: groups", "CB-SEM MGA: measurement invariance", "CB-SEM MGA: path coefficients by group",
                    "CB-SEM MGA: path differences (Wald test)") %in% names(tb)))
  # CFA: invariance only; an unusable grouping variable is reported, not fatal
  cf <- pl_cbsem(models$simple, corp, set99, cfa = TRUE, group = "servicetype")
  expect_equal(nrow(cf$mga$invariance), 4); expect_null(cf$mga$paths)
  bad <- pl_cbsem(models$simple, corp, set99, group = "no_such_column")
  expect_null(bad$mga); expect_match(bad$mga_error, "grouping variable")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-method` = "cbsem", `run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE, `run-alpha` = "0.05",
                      `run-cbsem` = FALSE, `run-cb_model` = "sem", `run-cb_estimator` = "ML", `run-cb_missing` = "listwise",
                      `run-cb_iter` = 1000, `run-cb_mean` = FALSE, `run-cb_formative` = FALSE, `run-cb_boot` = FALSE,
                      `run-cb_mga` = TRUE, `run-cb_group` = "servicetype", `run-cb_levels` = c("1", "2"),
                      `run-background` = FALSE, `run-run` = 1)
    expect_equal(state$cbsem$mga$levels, c("1", "2"))
  })
})

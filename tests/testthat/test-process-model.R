sim_proc <- function(n = 300, seed = 1) {
  set.seed(seed)
  d <- data.frame(x = rnorm(n), w = rnorm(n), z = rbinom(n, 1, .5), c1 = rnorm(n), c2 = rnorm(n))
  d$m1 <- .4 * d$x + .3 * d$w + .25 * d$x * d$w + .2 * d$c1 + rnorm(n)
  d$m2 <- .3 * d$x + .2 * d$m1 + rnorm(n)
  d$y <- .3 * d$x + .5 * d$m1 + .3 * d$m2 + .2 * d$m1 * d$z + .2 * d$c2 + rnorm(n)
  d
}

test_that("model 7 equations, conditional effects, Johnson-Neyman and indirect effects are right", {
  d <- sim_proc()
  r <- pl_process_model(d, 7, x = "x", y = "y", m = "m1", w = "w", cov = c("c1", "c2"), nboot = 500, seed = 2)
  f <- lm(m1 ~ x + w + x:w + c1 + c2, d); fy <- lm(y ~ x + m1 + c1 + c2, d)
  em <- r$equations[r$equations$outcome == "m1", ]
  expect_equal(em$term, c("constant", "x", "w", "x x w", "c1", "c2"))
  expect_equal(em$coef, unname(coef(f)[c(1, 2, 3, 6, 4, 5)]), tolerance = 1e-10)
  expect_equal(em$se, unname(sqrt(diag(vcov(f)))[c(1, 2, 3, 6, 4, 5)]), tolerance = 1e-10)
  expect_equal(r$summary$R2[1], summary(f)$r.squared, tolerance = 1e-10)
  expect_equal(r$summary$F[1], unname(summary(f)$fstatistic[1]), tolerance = 1e-8)
  # R2-change test of the interaction = nested-model F test
  a <- anova(lm(m1 ~ x + w + c1 + c2, d), f)
  expect_equal(r$interaction_tests$F, a$F[2], tolerance = 1e-8)
  expect_equal(r$interaction_tests$R2_change, summary(f)$r.squared - summary(lm(m1 ~ x + w + c1 + c2, d))$r.squared, tolerance = 1e-10)
  # probe values: 16th, 50th, 84th percentiles of W
  wq <- unname(quantile(d$w, c(.16, .5, .84), type = 6))
  expect_equal(r$probes$W, wq)
  b <- coef(f); V <- vcov(f)
  ce <- b["x"] + b["x:w"] * wq
  expect_equal(r$conditional$effect, unname(ce), tolerance = 1e-10)
  expect_equal(r$conditional$se, unname(sqrt(V["x", "x"] + 2 * wq * V["x", "x:w"] + wq^2 * V["x:w", "x:w"])), tolerance = 1e-10)
  # Johnson-Neyman: p = alpha exactly at each boundary
  jt <- r$jn_table; bd <- r$jn_points$value
  expect_true(length(bd) >= 1)
  expect_equal(jt$p[match(bd, jt$value)], rep(0.05, length(bd)), tolerance = 1e-8)
  # indirect effect at W = a1 + a3 W times b; index = a3 * b
  bm <- coef(fy)["m1"]
  expect_equal(r$indirect$effect, unname(ce * bm), tolerance = 1e-10)
  expect_equal(r$index$effect, unname(b["x:w"] * bm), tolerance = 1e-10)
  expect_equal(r$direct$effect, unname(coef(fy)["x"]), tolerance = 1e-10)
  expect_true(all(r$indirect$boot_LLCI < r$indirect$effect & r$indirect$effect < r$indirect$boot_ULCI))
  # same seed, same resamples: reproducible
  r2 <- pl_process_model(d, 7, x = "x", y = "y", m = "m1", w = "w", cov = c("c1", "c2"), nboot = 500, seed = 2)
  expect_equal(r2$indirect$boot_LLCI, r$indirect$boot_LLCI)
})

test_that("model 7 agrees with the model-based PROCESS path analysis on the same resamples", {
  d <- sim_proc()
  ks <- lapply(c("x", "w", "m1", "y", "c1", "c2"), function(v) pl_construct(v, v))
  spec <- pl_spec(ks, list(pl_path(c("x", "w", "x*w"), "m1"), pl_path(c("x", "m1"), "y"),
                           pl_path("c1", c("m1", "y")), pl_path("c2", c("m1", "y"))),
                  interactions = pl_interaction("x", "w"))
  old <- pl_process(spec, d, pl_settings(), nboot = 300, seed = 5)
  new <- pl_process_model(d, 7, x = "x", y = "y", m = "m1", w = "w", cov = c("c1", "c2"), nboot = 300, seed = 5)
  oi <- old$effects[old$effects$path == "x -> m1 -> y", ]
  expect_equal(new$indirect$effect, oi$effect, tolerance = 1e-10)
  expect_equal(new$indirect$boot_LLCI, oi$lower, tolerance = 1e-10)
  expect_equal(new$index$effect, old$index$index[old$index$path == "x -> m1 -> y"], tolerance = 1e-10)
})

test_that("serial, three-way and two-moderator models give the right effects and indices", {
  d <- sim_proc()
  r6 <- pl_process_model(d, 6, x = "x", y = "y", m = c("m1", "m2"), nboot = 200, seed = 1)
  a1 <- coef(lm(m1 ~ x, d))["x"]; f2 <- coef(lm(m2 ~ x + m1, d)); fy <- coef(lm(y ~ x + m1 + m2, d))
  expect_equal(r6$indirect$path, c("x -> m1 -> y", "x -> m2 -> y", "x -> m1 -> m2 -> y"))
  expect_equal(r6$indirect$effect, unname(c(a1 * fy["m1"], f2["x"] * fy["m2"], a1 * f2["m1"] * fy["m2"])), tolerance = 1e-10)
  expect_equal(r6$total_indirect$effect, sum(r6$indirect$effect), tolerance = 1e-12)
  expect_equal(r6$total$effect + 0, unname(coef(lm(y ~ x, d))["x"]), tolerance = 1e-10)
  expect_equal(r6$total$effect, r6$direct$effect + r6$total_indirect$effect, tolerance = 1e-10)
  expect_equal(nrow(r6$contrasts), 3)
  expect_equal(r6$standardized_indirect$effect[4], r6$total_indirect$effect * sd(d$x) / sd(d$y), tolerance = 1e-10)
  # model 3: three-way interaction and its test
  r3 <- pl_process_model(d, 3, x = "x", y = "y", w = "w", z = "z", nboot = 0)
  f3 <- lm(y ~ x * w * z, d)
  expect_equal(r3$interaction_tests$F, anova(update(f3, . ~ . - x:w:z), f3)$F[2], tolerance = 1e-8)
  expect_equal(nrow(r3$conditional), 3 * 2)   # W percentiles x the two values of a dichotomous Z
  # model 14: second-stage moderation by a dichotomous W
  r14 <- pl_process_model(d, 14, x = "x", y = "y", m = "m1", w = "z", nboot = 200, seed = 1)
  fa <- coef(lm(m1 ~ x, d))["x"]; fb <- coef(lm(y ~ x + m1 + z + m1:z, d))
  expect_equal(r14$indirect$effect, unname(fa * (fb["m1"] + fb["m1:z"] * c(0, 1))), tolerance = 1e-10)
  expect_equal(r14$index$effect, unname(fa * fb["m1:z"]), tolerance = 1e-10)
  # model 11: index of moderated moderated mediation = a7 * b
  r11 <- pl_process_model(d, 11, x = "x", y = "y", m = "m1", w = "w", z = "z", nboot = 100, seed = 1)
  a <- coef(lm(m1 ~ x * w * z, d)); bb <- coef(lm(y ~ x + m1, d))["m1"]
  expect_equal(r11$index$effect, unname(a["x:w:z"] * bb), tolerance = 1e-10)
  expect_equal(r11$conditional_index$effect, unname((a["x:w"] + a["x:w:z"] * c(0, 1)) * bb), tolerance = 1e-10)
  # model 9: partial indices
  r9 <- pl_process_model(d, 9, x = "x", y = "y", m = "m1", w = "w", z = "z", nboot = 100, seed = 1)
  a9 <- coef(lm(m1 ~ x + w + z + x:w + x:z, d))
  expect_equal(r9$index$effect, unname(c(a9["x:w"], a9["x:z"]) * bb), tolerance = 1e-10)
  # model 58: indirect is quadratic in W, so no index
  r58 <- pl_process_model(d, 58, x = "x", y = "y", m = "m1", w = "w", nboot = 50)
  expect_null(r58$index)
})

test_that("options: HC standard errors, centring, probe values, covariate placement, errors", {
  d <- sim_proc()
  r <- pl_process_model(d, 1, x = "x", y = "y", w = "w", se_type = "HC3", nboot = 0)
  f <- lm(y ~ x + w + x:w, d); X <- model.matrix(f); e <- resid(f); h <- hatvalues(f)
  XtXi <- solve(crossprod(X)); V3 <- XtXi %*% crossprod(X * (e / (1 - h))) %*% XtXi
  expect_equal(r$equations$se, unname(sqrt(diag(V3)))[c(1, 2, 3, 4)], tolerance = 1e-10)
  rc <- pl_process_model(d, 1, x = "x", y = "y", w = "w", center = "all", nboot = 0)
  expect_equal(rc$equations$coef[2], unname(coef(lm(y ~ I(x - mean(x)) * I(w - mean(w)), d))[2]), tolerance = 1e-10)
  rv <- pl_process_model(d, 1, x = "x", y = "y", w = "w", probe = "values", w_values = c(-1, 0, 1), nboot = 0)
  expect_equal(rv$probes$W, c(-1, 0, 1))
  rs <- pl_process_model(d, 1, x = "x", y = "y", w = "w", probe = "sd", nboot = 0)
  expect_equal(rs$probes$W, mean(d$w) + c(-1, 0, 1) * sd(d$w))
  ry <- pl_process_model(d, 4, x = "x", y = "y", m = "m1", cov = "c1", cov_in = "y", nboot = 0)
  expect_false("c1" %in% ry$equations$term[ry$equations$outcome == "m1"])
  expect_true("c1" %in% ry$equations$term[ry$equations$outcome == "y"])
  d$y[1:5] <- -99
  rm <- pl_process_model(d, 4, x = "x", y = "y", m = "m1", missing_value = -99, nboot = 0)
  expect_equal(rm$n_dropped, 5)
  expect_error(pl_process_model(d, 80, x = "x", y = "y", m = "m1", w = "w"), "not available")
  expect_error(pl_process_model(d, 7, x = "x", y = "y", m = "m1"), "moderator W")
  expect_error(pl_process_model(d, 4, x = "x", y = "x", m = "m1"), "one role")
  tb <- pl_process_tables(pl_process_model(d, 7, x = "x", y = "y", m = "m1", w = "w", nboot = 50))
  expect_true(all(c("Model", "Model summaries", "Outcome: m1", "Outcome: y", "Conditional effects of the focal predictor",
                    "Johnson-Neyman table", "Indirect effects of X on Y", "Index of moderated mediation",
                    "Data for visualizing interactions") %in% names(tb)))
})

test_that("the PROCESS tab runs a numbered model on data columns and construct means", {
  d <- process_variables(corp, models$simple, -99)
  expect_true(all(c("COMP (mean)", "LIKE (mean)", "CUSL (mean)") %in% names(d)))
  expect_true(is.na(d$cusa[which(corp$cusa == -99)[1]]) || !any(corp$cusa == -99))
  shiny::testServer(mod_process_server, args = list(state = shiny::reactiveValues(data = corp, spec = models$simple,
                                                                                   missing_value = -99, theme = "light")), {
    session$setInputs(model = "7", x = "COMP (mean)", y = "CUSL (mean)", m = "cusa", w = "LIKE (mean)", cov = character(),
                      cov_in = "all", center = "none", probe = "percentiles", w_values = "", z_values = "", se = "classic",
                      nboot = 200, boot_ci = "percentile", conf = "0.05", seed = 1, jn = TRUE, contrast = TRUE, total = TRUE)
    session$setInputs(run = 1)
    expect_null(err())
    expect_s3_class(res(), "pl_process_model")
    expect_equal(res()$model, 7L)
    expect_true("Index of moderated mediation" %in% names(tables()))
    expect_true(all(c("model", "interaction:1", "jn:1", "cie:1") %in% plot_types()$id))
    session$setInputs(model = "7", w = "")
    session$setInputs(run = 2)
    expect_match(err(), "moderator W")
  })
})

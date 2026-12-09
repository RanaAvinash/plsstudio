mga_small <- local({
  r <- NULL
  function() { if (is.null(r)) r <<- pl_mga(models$extended, corp, set99, group = "servicetype", nboot = 100, nperm = 100, seed = 5); r }
})

test_that("group estimates match separate estimations and SEMinR's estimate_pls_mga", {
  r <- mga_small()
  expect_equal(r$sizes$n, c(125, 219))
  g1 <- pl_estimate(models$extended, corp[corp$servicetype == 1, ], set99, "native")
  p <- r$comparisons[r$comparisons$type == "path", ]
  expect_equal(p$group1, g1$paths$coef, tolerance = 1e-10)
  skip_if_not_installed("seminr")
  mm <- do.call(seminr::constructs, lapply(models$extended$constructs, function(k)
    seminr::composite(k$name, k$indicators, weights = if (k$mode == "A") seminr::mode_A else seminr::mode_B)))
  E <- do.call(rbind, lapply(models$extended$paths, as.data.frame))
  sm <- do.call(seminr::relationships, lapply(unique(E$to), function(t) seminr::paths(from = E$from[E$to == t], to = t)))
  f <- suppressMessages(seminr::estimate_pls(corp, mm, sm, missing_value = -99))
  sg <- suppressMessages(seminr::estimate_pls_mga(f, corp$servicetype == 1, nboot = 20))
  k <- match(paste(sg$source, sg$target), paste(p$from, p$to))
  expect_equal(p$group1[k], sg$group1_beta, tolerance = 1e-10)
  expect_equal(p$group2[k], sg$group2_beta, tolerance = 1e-10)
})

test_that("PLS-MGA, parametric and Welch tests follow their formulas", {
  set.seed(3); b1 <- rnorm(60, 0.3, 0.1); b2 <- rnorm(50, 0.1, 0.1)
  J <- 50; a1 <- b1[1:J]; a2 <- b2[1:J]
  brute <- 1 - sum(outer(2 * mean(a1) - a1 - 2 * mean(a2), a2, "+") > 0) / J^2  # SEMinR's formula
  expect_equal(henseler_p(a1, a2), brute)
  r <- mga_small()
  p <- r$comparisons[r$comparisons$type == "path", ][1, ]
  key <- paste("path", p$from, p$to, sep = "|")
  s1 <- sd(r$boots[[1]]$draws[, key]); s2 <- sd(r$boots[[2]]$draws[, key]); n1 <- 125; n2 <- 219
  expect_equal(p$t_parametric, p$difference / (sqrt((n1 - 1)^2 / (n1 + n2 - 2) * s1^2 + (n2 - 1)^2 / (n1 + n2 - 2) * s2^2) * sqrt(1 / n1 + 1 / n2)))
  expect_equal(p$t_welch, p$difference / sqrt((n1 - 1) / n1 * s1^2 + (n2 - 1) / n2 * s2^2))
  cmp <- r$comparisons
  expect_true(all(cmp$p_permutation > 0 & cmp$p_permutation <= 1))
  expect_true(all(cmp$p_mga >= 0 & cmp$p_mga <= 1))
  expect_true(all(c("path", "total", "loading", "weight", "r2") %in% cmp$type))
})

test_that("MICOM step 3 matches cSEM and step 2 is the pooled-data correlation", {
  r <- mga_small()
  s2 <- r$micom$step2
  expect_equal(s2$c[s2$construct == "CUSA"], 1)
  expect_true(all(s2$c > 0.9 & s2$c <= 1 + 1e-12))
  # step 2 by hand for QUAL
  gd <- group_data(models$extended, corp, set99, "servicetype")
  ind <- models$extended$constructs[[1]]$indicators
  Z <- scale(as.matrix(gd$X[ind]))
  w <- function(f) f$outer_weights$value[f$outer_weights$construct == "QUAL"]
  expect_equal(s2$c[s2$construct == "QUAL"], cor(Z %*% w(r$fits[[1]]), Z %*% w(r$fits[[2]]))[1, 1])
  skip_if_not_installed("cSEM")
  dd <- cbind(gd$X, servicetype = gd$g)
  E <- do.call(rbind, lapply(models$extended$paths, as.data.frame))
  model <- paste(c(sapply(models$extended$constructs, function(k) paste(k$name, "<~", paste(k$indicators, collapse = "+"))),
                   sapply(unique(E$to), function(t) paste(t, "~", paste(E$from[E$to == t], collapse = "+")))), collapse = "\n")
  modes <- setNames(lapply(models$extended$constructs, function(k) if (k$mode == "A") "modeA" else "modeB"),
                    vapply(models$extended$constructs, `[[`, "", "name"))
  cs <- suppressWarnings(cSEM::csem(dd, model, .id = "servicetype", .PLS_modes = modes))
  mi <- cSEM::testMICOM(cs, .R = 20, .seed = 1, .verbose = FALSE)
  s3 <- r$micom$step3
  expect_equal(s3$mean_diff, unname(mi$Step3$Mean$Test_statistic[[1]][s3$construct]), tolerance = 1e-6)
  expect_equal(s3$logvar_diff, unname(mi$Step3$Var$Test_statistic[[1]][s3$construct]), tolerance = 1e-6)
})

test_that("MGA options and errors", {
  expect_error(pl_mga(models$simple, corp, set99, group = "nope"), "grouping variable")
  expect_error(pl_mga(models$simple, corp, set99, group = "servicetype", levels = "1"), "two groups")
  m <- pl_mga(moderation_model, corp, set99, group = "servicetype", nboot = 20, nperm = 20)
  expect_null(m$micom)  # MICOM needs a model without interaction terms
  expect_true(any(m$comparisons$from == "CUSA*SC"))
  mi <- pl_micom(models$simple, corp, set99, group = "servicetype", nperm = 30)
  expect_named(mi, c("step2", "step3"))
})

test_that("MGA flows through jobs, reports and the app", {
  out <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native",
                         mga = list(group = "servicetype", levels = NULL, nboot = 30, nperm = 30, seed = 1, alpha = 0.05, cores = 1)))
  tb <- pl_report_tables(out$result, mga = out$mga)
  expect_true(all(c("MGA: groups", "MGA: path coefficients", "MGA: outer loadings", "MICOM: step 2", "MICOM: step 3") %in% names(tb)))
  f <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, f); expect_true(file.exists(f))
  bad <- pl_run_job(list(spec = models$simple, data = corp, settings = set99, engine = "native",
                         mga = list(group = "nope", nboot = 10, nperm = 10, seed = 1, alpha = 0.05, cores = 1)))
  expect_match(bad$mga_error, "grouping variable")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-nboot` = 30, `run-seed` = 1, `run-alpha` = "0.05", `run-cores` = 1,
                      `run-mga` = TRUE, `run-mga_group` = "servicetype", `run-mga_levels` = c("1", "2"),
                      `run-mga_nperm` = 30, `run-run` = 1)
    expect_s3_class(state$mga, "pl_mga")
    expect_equal(state$mga$levels, c("1", "2"))
  })
})

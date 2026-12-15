test_that("assumption checks agree with lmtest, car and stats", {
  skip_if_not_installed("lmtest"); skip_if_not_installed("car")
  d <- read.csv(test_path("fixtures", "process", "Data_Model21.csv")); d$y[3] <- NA
  r <- pl_process_model(d, 7, x = "x", y = "y", m = "m1", w = "w", cov = "q", nboot = 0)
  f <- lm(m1 ~ x + w + x:w + q, d[!is.na(d$y), ])
  a <- r$assumptions[r$assumptions$outcome == "m1", ]
  st <- function(t) a$statistic[a$test == t]
  expect_equal(st("Shapiro-Wilk W"), unname(shapiro.test(resid(f))$statistic), tolerance = 1e-10)
  expect_equal(st("Breusch-Pagan (Koenker)"), unname(lmtest::bptest(f)$statistic), tolerance = 1e-8)
  expect_equal(a$p[a$test == "Breusch-Pagan (Koenker)"], unname(lmtest::bptest(f)$p.value), tolerance = 1e-8)
  expect_equal(st("Ramsey RESET (fitted^2, fitted^3)"), unname(lmtest::resettest(f, power = 2:3, type = "fitted")$statistic), tolerance = 1e-8)
  expect_equal(st("Durbin-Watson"), unname(lmtest::dwtest(f)$statistic), tolerance = 1e-10)
  cd <- cooks.distance(f)
  expect_equal(st("Cook's distance > 4/n"), sum(cd > 4 / nobs(f)))
  expect_equal(st("|studentized deleted residual| > 3"), sum(abs(rstudent(f)) > 3))
  v <- r$vif[r$vif$outcome == "m1", ]
  expect_equal(v$VIF, unname(suppressMessages(car::vif(f, type = "terms")))[c(1, 2, 4, 3)], tolerance = 1e-8)
  inf <- r$influential[r$influential$outcome == "m1", ]
  expect_equal(inf$cooks_d, unname(sort(cd, decreasing = TRUE)[1:5]), tolerance = 1e-10)
  expect_equal(inf$case, as.integer(names(sort(cd, decreasing = TRUE)[1:5])))   # rows of the original data
  expect_equal(inf$studentized_residual, unname(rstudent(f)[names(sort(cd, decreasing = TRUE)[1:5])]), tolerance = 1e-10)
  expect_true(all(c("Assumption checks", "Collinearity (VIF)", "Most influential cases") %in% names(pl_process_tables(r))))
  expect_true(all(c("diag:1", "diag:2") %in% pl_process_plot_types(r)$id))
})

test_that("model previews and equations need no data", {
  expect_equal(pl_process_equations(7, labels = list(X = "sat", W = "age")),
               c("M1 = constant + sat + age + sat x age", "Y = constant + sat + M1"))
  expect_equal(pl_process_equations(6, m = c("a", "b")), c("a = constant + X", "b = constant + X + a", "Y = constant + X + a + b"))
  expect_equal(pl_process_equations(1), "Y = constant + X + W + X x W")
  f <- tempfile(fileext = ".pdf"); grDevices::pdf(f); on.exit({ grDevices::dev.off(); unlink(f) })
  for (k in pl_process_models()$model) expect_no_error(pl_process_preview(k))
  expect_no_error(pl_process_preview(4, m = c("m1", "m2", "m3"), labels = list(X = "x", Y = "y")))
})

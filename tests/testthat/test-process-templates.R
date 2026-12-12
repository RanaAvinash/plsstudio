fx <- function(f) read.csv(test_path("fixtures", "process", f))

test_that("model 21 reproduces PROCESS 5 (HC3): coefficients, tests, conditional effects and indices", {
  d <- fx("Data_Model21.csv")
  r <- pl_process_model(d, 21, x = "x", y = "y", m = c("m1", "m2"), w = "w", z = "v", se_type = "HC3", nboot = 300, seed = 1)
  ey <- r$equations[r$equations$outcome == "y", ]
  expect_equal(ey$coef[match(c("x", "m1", "m2", "v", "m1 x v", "m2 x v"), ey$term)],
               c(1.048152, 0.969366, 0.956323, 0.992850, 1.016765, 1.023367), tolerance = 1e-6)
  expect_equal(ey$se[match(c("x", "m1 x v"), ey$term)], c(0.047812, 0.023504), tolerance = 1e-5)
  s <- r$summary[r$summary$outcome == "y", ]
  expect_equal(c(s$R2, s$F), c(0.951100, 3379.251357), tolerance = 1e-6)
  it <- r$interaction_tests
  expect_equal(it$term, c("X*W", "X*W", "M1*Z", "M2*Z"))
  expect_equal(it$R2_change[3], 0.091571, tolerance = 1e-4)
  expect_equal(it$F[3], 1871.329008, tolerance = 1e-8)
  expect_equal(r$probes$W, c(-0.020790, 0.987449, 1.988648), tolerance = 1e-5)
  i1 <- r$indirect[r$indirect$path == "x -> m1 -> y", ]
  expect_equal(i1$effect, c(0.890756, 1.885067, 2.839944, 1.852707, 3.920802, 5.906875, 2.807943, 5.942325, 8.952395), tolerance = 1e-6)
  mmm <- r$index[r$index$path == "x -> m1 -> y", ]
  expect_equal(mmm$type, "Index of moderated moderated mediation")
  expect_equal(mmm$effect, 1.021874, tolerance = 1e-6)
  expect_equal(mmm$boot_se, 0.039304, tolerance = 0.15)
  ci <- r$conditional_index[r$conditional_index$path == "x -> m1 -> y", ]
  expect_equal(ci$effect, c(0.954091, 2.019101, 3.041872), tolerance = 1e-6)
  cc <- r$conditional_contrasts[r$conditional_contrasts$path == "x -> m1 -> y", ]
  expect_equal(nrow(cc), 36)
  expect_equal(cc$effect[1:2], c(0.994311, 1.949188), tolerance = 1e-5)
})

test_that("multicategorical X (model 7) and W (model 1) reproduce PROCESS 5", {
  d <- fx("Data_MC.csv")
  r <- pl_process_model(d, 7, x = "xcat", y = "y", m = "m", w = "w", mcx = "indicator", se_type = "HC3", nboot = 300, seed = 1)
  expect_equal(unname(as.matrix(r$coding$X[-1])), rbind(0, diag(3)))
  em <- r$equations[r$equations$outcome == "m", ]
  expect_equal(em$coef, c(-0.031137, 0.618039, 1.208144, 0.468315, 0.392469, 0.151418, -0.308196, 0.187410), tolerance = 1e-5)
  expect_equal(r$interaction_tests$df1, 3)
  expect_equal(r$interaction_tests$F, 7.608205, tolerance = 1e-6)
  expect_equal(r$equality_tests$F, c(51.739744, 51.095433, 13.846248), tolerance = 1e-6)
  expect_equal(r$conditional_means$mean[1:4], c(-0.409361, 0.062756, 1.095793, -0.121654), tolerance = 1e-5)
  expect_equal(r$omnibus$F, 0.807035, tolerance = 1e-5)
  expect_equal(r$indirect$effect[r$indirect$code == "X2"], c(1.393487, 1.106608, 0.831023), tolerance = 1e-5)
  expect_equal(r$index$effect, c(0.140184, -0.285331, 0.173506), tolerance = 1e-5)
  r1 <- pl_process_model(d, 1, x = "x", y = "y", w = "wcat", mcw = "indicator", se_type = "HC3", nboot = 0)
  expect_equal(r1$probes$W, c("1", "2", "3"))
  expect_equal(r1$conditional$effect, c(0.521171, 1.473425, 0.258114), tolerance = 1e-5)
  expect_equal(r1$interaction_tests$F, 39.350996, tolerance = 1e-6)
  # codings: sequential, Helmert, effect
  expect_equal(unname(proc_codes(1:4, "sequential", "X")), rbind(0, c(1, 0, 0), c(1, 1, 0), 1))
  expect_equal(unname(proc_codes(1:4, "helmert", "X"))[, 1], c(-0.75, 0.25, 0.25, 0.25))
  expect_equal(unname(proc_codes(1:4, "effect", "X"))[1, ], c(-1, -1, -1))
  r4 <- pl_process_model(d, 4, x = "xcat", y = "y", m = "m", mcx = "indicator", se_type = "HC3", nboot = 200, seed = 1)
  expect_equal(r4$total$effect, c(0.683903, 1.207722, 0.355814), tolerance = 1e-5)
  expect_equal(r4$omnibus$F[1], 24.410119, tolerance = 1e-6)
  expect_equal(r4$indirect$effect, c(0.582845, 1.124508, 0.448762), tolerance = 1e-5)
})

test_that("model 74 (X moderates M -> Y) and the retired four-moderator models work", {
  d <- fx("Data_Model21.csv")
  r <- pl_process_model(d, 74, x = "x", y = "y", m = "m1", nboot = 200, seed = 1)
  a <- coef(lm(m1 ~ x, d))["x"]; b <- coef(lm(y ~ x + m1 + x:m1, d))
  xv <- unname(quantile(d$x, c(.16, .5, .84), type = 6))
  expect_equal(r$indirect$effect, unname(a * (b["m1"] + b["x:m1"] * xv)), tolerance = 1e-10)
  expect_equal(r$direct$effect, unname(b["x"] + b["x:m1"] * quantile(d$m1, c(.16, .5, .84), type = 6)), tolerance = 1e-10)
  expect_null(r$index)
  expect_false(r$in_process5)
  r57 <- pl_process_model(d, 57, x = "x", y = "y", m = c("m1", "m2"), w = "w", z = "z", v = "v", q = "q", nboot = 20)
  expect_equal(nrow(r57$indirect), 2 * 81)
  expect_error(pl_process_model(d, 57, x = "x", y = "y", m = "m1", w = "w", z = "z", v = "v"), "fourth moderator Q")
  expect_equal(nrow(pl_process_models()), 76)
})

test_that("every plot of a PROCESS model draws", {
  d <- fx("Data_MC.csv")
  rs <- list(pl_process_model(d, 7, x = "xcat", y = "y", m = "m", w = "w", mcx = "indicator", nboot = 100),
             pl_process_model(d, 1, x = "x", y = "y", w = "wcat", mcw = "helmert", nboot = 0),
             pl_process_model(fx("Data_Model21.csv"), 21, x = "x", y = "y", m = c("m1", "m2"), w = "w", z = "v", nboot = 100),
             pl_process_model(d, 6, x = "x", y = "y", m = c("m", "m2"), nboot = 100))
  f <- tempfile(fileext = ".pdf"); grDevices::pdf(f); on.exit({ grDevices::dev.off(); unlink(f) })
  for (r in rs) {
    ty <- pl_process_plot_types(r)
    expect_true("model" %in% ty$id)
    for (id in ty$id) expect_no_error(pl_process_plot(r, id))
  }
  ty <- pl_process_plot_types(rs[[3]])
  expect_true(all(c("jn:1", "cie:1", "boot:indirect", "boot:index") %in% ty$id))
})

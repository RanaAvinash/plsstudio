# PROCESS models 80-92: one equation per mediator. No PROCESS reference
# output is available, so each equation is checked against lm() and the
# indirect effects against products of lm() coefficients.

mixed_data <- function(n = 250) {
  set.seed(42)
  d <- data.frame(x = rnorm(n), w = rnorm(n), cv = rnorm(n))
  d$m1 <- 0.5 * d$x + 0.3 * d$x * d$w + rnorm(n)
  d$m2 <- 0.4 * d$m1 + 0.2 * d$x + 0.2 * d$m1 * d$w + rnorm(n)
  d$m3 <- 0.3 * d$m1 + 0.2 * d$x + rnorm(n)
  d$m4 <- 0.3 * d$m2 + rnorm(n)
  d$y <- 0.3 * d$m2 + 0.2 * d$m1 + 0.2 * d$m3 + 0.1 * d$x * d$w + rnorm(n)
  d
}

test_that("every equation of models 80-92 equals lm()", {
  d <- mixed_data()
  for (k in 80:92) {
    mm <- switch(as.character(k), "80" = , "81" = c("m1", "m2", "m3"), "82" = c("m1", "m2", "m3", "m4"), c("m1", "m2"))
    r <- pl_process_model(d, k, x = "x", y = "y", m = mm, w = if (k >= 83) "w", cov = "cv", nboot = 0)
    spec <- proc_templates[[as.character(k)]]$eq(length(mm))
    map <- c(X = "x", W = "w", stats::setNames(mm, paste0("M", seq_along(mm))), Y = "y")
    for (o in names(spec)) {
      rhs <- vapply(spec[[o]], function(t) paste(map[strsplit(t, "*", fixed = TRUE)[[1]]], collapse = ":"), "")
      f <- stats::lm(stats::reformulate(c(rhs, "cv"), map[[o]]), d)
      e <- r$equations[r$equations$outcome == map[[o]], ]
      expect_equal(length(e$coef), length(coef(f)), info = paste(k, o))
      expect_equal(sort(unname(e$coef)), sort(unname(coef(f))), tolerance = 1e-10, info = paste(k, o))
    }
  }
})

test_that("indirect effects follow the model's paths", {
  d <- mixed_data()
  r <- pl_process_model(d, 92, x = "x", y = "y", m = c("m1", "m2"), w = "w", nboot = 300)
  expect_equal(unique(r$indirect$path), c("x -> m1 -> y", "x -> m2 -> y", "x -> m1 -> m2 -> y"))
  b1 <- coef(lm(m1 ~ x * w, d)); b2 <- coef(lm(m2 ~ x + m1 + w + x:w + m1:w, d))
  by <- coef(lm(y ~ x + m1 + m2 + w + m1:w + m2:w + x:w, d))
  wv <- unname(quantile(d$w, c(.16, .5, .84), type = 6))
  serial <- (b1[["x"]] + b1[["x:w"]] * wv) * (b2[["m1"]] + b2[["m1:w"]] * wv) * (by[["m2"]] + by[["m2:w"]] * wv)
  expect_equal(r$indirect$effect[r$indirect$path == "x -> m1 -> m2 -> y"], serial, tolerance = 1e-10)
  expect_null(r$index)  # W enters the serial path more than once: no linear index

  r85 <- pl_process_model(d, 85, x = "x", y = "y", m = c("m1", "m2"), w = "w", nboot = 300)
  a <- coef(lm(m1 ~ x * w, d)); b <- coef(lm(m2 ~ x + m1 + w + x:w, d)); cy <- coef(lm(y ~ x + m1 + m2 + w + x:w, d))
  ix <- r85$index
  expect_equal(ix$effect, c(a[["x:w"]] * cy[["m1"]], b[["x:w"]] * cy[["m2"]], a[["x:w"]] * b[["m1"]] * cy[["m2"]]), tolerance = 1e-10)
  expect_equal(nrow(r85$direct), 3)

  r81 <- pl_process_model(d, 81, x = "x", y = "y", m = c("m1", "m2", "m3", "m4"), nboot = 200)
  expect_equal(unique(r81$indirect$path), c("x -> m1 -> y", "x -> m2 -> y", "x -> m3 -> y", "x -> m4 -> y",
                                            "x -> m1 -> m2 -> y", "x -> m1 -> m3 -> y", "x -> m1 -> m4 -> y"))
  tot <- coef(lm(y ~ x, d))[["x"]]
  expect_equal(r81$total$effect, tot, tolerance = 1e-10)
  expect_equal(sum(r81$indirect$effect) + r81$direct$effect, tot, tolerance = 1e-10)
  r82 <- pl_process_model(d, 82, x = "x", y = "y", m = c("m1", "m2", "m3", "m4"), nboot = 0)
  expect_equal(unique(r82$indirect$path)[5:6], c("x -> m1 -> m3 -> y", "x -> m2 -> m4 -> y"))
})

test_that("models 80-92 check the number of mediators and draw", {
  d <- mixed_data()
  expect_error(pl_process_model(d, 83, x = "x", y = "y", m = c("m1", "m2", "m3"), w = "w"), "needs 2 mediators")
  expect_error(pl_process_model(d, 82, x = "x", y = "y", m = c("m1", "m2")), "needs 4 mediators")
  r <- pl_process_model(d, 89, x = "x", y = "y", m = c("m1", "m2"), w = "w", nboot = 200)
  for (id in pl_process_plot_types(r)$id) {
    grDevices::pdf(NULL); expect_no_error(pl_process_plot(r, id)); grDevices::dev.off()
  }
  expect_equal(pl_process_equations(91, c("A", "B"), list(W = "Age"))[2], "B = constant + X + A + Age + A x Age")
  expect_length(pl_process_equations(80, 5), 6)
})

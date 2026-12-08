test_that("bootstrap t values are close to published ones (Hair et al. 2021 ch. 6)", {
  b <- pl_bootstrap(models$extended, corp, set99, nboot = 1000, seed = 1, cores = 2)
  p <- b$table[b$table$type == "path", ]
  pub <- data.frame(from = c("QUAL", "QUAL", "PERF", "PERF", "CSOR", "CSOR", "ATTR", "ATTR"),
                    to = rep(c("COMP", "LIKE"), 4),
                    t = c(6.603, 5.699, 4.611, 1.613, 1.084, 3.205, 1.565, 2.573))
  got <- merge(pub, p, by = c("from", "to"))
  expect_equal(nrow(got), 8)
  # bootstrap t values vary with the random draws; allow 15%
  expect_true(all(abs(got$t.y / got$t.x - 1) < 0.15), info = paste(round(got$t.y, 3), collapse = ", "))
  expect_equal(b$valid, 1000)
})

test_that("bootstrap is reproducible with a seed and BCa intervals bracket the estimate", {
  b1 <- pl_bootstrap(models$simple, corp, set99, nboot = 200, seed = 7)
  b2 <- pl_bootstrap(models$simple, corp, set99, nboot = 200, seed = 7)
  expect_identical(b1$table, b2$table)
  bc <- pl_bootstrap(models$simple, corp, set99, nboot = 200, seed = 7, ci = "bca")
  p <- bc$table[bc$table$type == "path", ]
  expect_true(all(p$lower <= p$original & p$original <= p$upper))
})

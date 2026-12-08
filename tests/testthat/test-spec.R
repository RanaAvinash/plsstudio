test_that("specs reject broken models", {
  a <- pl_construct("A", c("x1", "x2")); b <- pl_construct("B", "x3")
  expect_error(pl_spec(list(a, pl_construct("A", "x4")), list(pl_path("A", "A"))), "Duplicate")
  expect_error(pl_spec(list(a, pl_construct("B", "x2")), list(pl_path("A", "B"))), "more than one")
  expect_error(pl_spec(list(a, b), list(pl_path("A", "C"))), "unknown construct")
  expect_error(pl_spec(list(a, b), list(pl_path("A", "B"), pl_path("B", "A"))), "cycle")
  expect_error(pl_spec(list(a, b, pl_construct("C", "x5")), list(pl_path("A", "B"))), "without any path")
  s <- pl_spec(list(a, b), list(pl_path("A", "B")))
  expect_error(pl_validate_spec(s, data.frame(x1 = 1, x2 = 2)), "not found")
})

test_that("specs survive a JSON round trip", {
  s <- models$extended
  s2 <- pl_spec_from_json(pl_spec_to_json(s))
  expect_equal(unclass(s2), unclass(s))
})

test_that("missing-value code and casewise deletion work", {
  r1 <- pl_estimate(models$simple, corp, set99, "native")
  expect_equal(r1$n, 344)
  r2 <- pl_estimate(models$simple, corp, pl_settings(missing_value = -99, missing = "casewise"), "native")
  expect_lt(r2$n, 344)
})

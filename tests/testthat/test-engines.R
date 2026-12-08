for (m in names(models)) {
  test_that(paste("native, seminr and cSEM agree on", m), {
    cmp <- pl_compare(models[[m]], corp, set99)
    expect_true(all(cmp$max_abs_diff < 1e-6), info = paste(names(cmp$max_abs_diff), cmp$max_abs_diff, collapse = "; "))
    expect_true(all(vapply(cmp$fits, `[[`, TRUE, "converged")))
  })
}

test_that("factorial scheme agrees across engines", {
  cmp <- pl_compare(models$extended, corp, pl_settings(weighting_scheme = "factorial", missing_value = -99))
  expect_true(all(cmp$max_abs_diff < 1e-6))
})

test_that("centroid scheme agrees between native and cSEM", {
  cmp <- pl_compare(models$extended, corp, pl_settings(weighting_scheme = "centroid", missing_value = -99),
                    engines = c("native", "cSEM"))
  expect_true(all(cmp$max_abs_diff < 1e-6))
})

test_that("consistent PLS agrees between seminr and cSEM", {
  s <- models$simple
  s$constructs <- lapply(s$constructs, function(k) { if (length(k$indicators) > 1) k$type <- "factor"; k })
  cmp <- pl_compare(s, corp, pl_settings(missing_value = -99, consistent = TRUE), engines = c("seminr", "cSEM"))
  expect_lt(max(abs(cmp$tables$paths$seminr - cmp$tables$paths$cSEM)), 1e-4)
})

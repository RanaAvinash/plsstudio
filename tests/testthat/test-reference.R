test_that("all engines reproduce published Hair et al. (2021) results to 3 decimals", {
  r <- pl_validate_reference()
  bad <- r[!r$match, ]
  expect_equal(nrow(bad), 0, info = paste(capture.output(print(bad)), collapse = "\n"))
  expect_gte(nrow(r), 49)
})

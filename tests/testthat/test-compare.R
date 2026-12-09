test_that("reports are compared side by side", {
  a <- pl_estimate(models$simple, corp, set99)
  b <- pl_estimate(models$simple, corp, pl_settings(missing_value = -99, weighting_scheme = "factorial"))
  cmp <- pl_compare_tables(a, b)
  expect_true(all(c("Path coefficients", "R-square", "Outer loadings") %in% names(cmp)))
  p <- cmp[["Path coefficients"]]
  ta <- pl_report_tables(a)[["Path coefficients"]]; tb <- pl_report_tables(b)[["Path coefficients"]]
  expect_equal(nrow(p), nrow(ta))
  num <- names(ta)[vapply(ta, is.numeric, TRUE)][1]
  expect_equal(p[[sprintf("%s [A]", num)]], ta[[num]])
  expect_equal(p[[sprintf("%s [B]", num)]], tb[[num]][match(paste(ta$from, ta$to), paste(tb$from, tb$to))])
  expect_equal(p[[sprintf("%s [B - A]", num)]], p[[sprintf("%s [B]", num)]] - p[[sprintf("%s [A]", num)]])
  # identical runs differ by zero
  z <- pl_compare_tables(a, a)[["Path coefficients"]]
  expect_true(all(z[grep("\\[B - A\\]$", names(z))] == 0))
})

test_that("rows in only one run are kept", {
  a <- pl_estimate(models$simple, corp, set99)
  b <- pl_estimate(models$extended, corp, set99)
  p <- pl_compare_tables(a, b, labels = c("simple", "extended"))[["Path coefficients"]]
  tb <- pl_report_tables(b)[["Path coefficients"]]
  expect_equal(nrow(p), nrow(tb))   # simple's paths are a subset of extended's
  only_b <- is.na(p[[grep("\\[simple\\]$", names(p))[1]]])
  expect_equal(sum(!only_b), nrow(pl_report_tables(a)[["Path coefficients"]]))
  expect_true(any(grepl("[extended - simple]", names(p), fixed = TRUE)))
  # tables without text columns are matched by row
  x <- data.frame(v = 1:3); y <- data.frame(v = c(2, 2))
  d <- compare_table(x, y)
  expect_equal(d$`v [B - A]`, c(1, 0, NA))
  expect_null(compare_table(data.frame(a = "x"), data.frame(a = "y")))
})

test_that("the app compares the shown run with another", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "s", `model-m_example` = "simple")
    base <- list(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7", `run-missing` = "mean",
                 `run-engine` = "native", `run-consistent` = FALSE, `run-boot` = FALSE, `run-alpha` = "0.05",
                 `run-seed` = 1, `run-nboot` = 50, `run-background` = FALSE)
    do.call(session$setInputs, c(base, list(`run-run` = 1)))
    first <- state$shown_job
    base$`run-scheme` <- "factorial"
    do.call(session$setInputs, c(base, list(`run-run` = 2)))
    expect_length(state$runs, 2)
    expect_false(identical(state$shown_job, first))
    session$setInputs(`results-table` = "Path coefficients", `results-compare` = first)
    f <- output[["results-cmp_xlsx"]]
    expect_true(file.exists(f))
    sh <- openxlsx::getSheetNames(f)
    expect_true(all(c("Runs", "Path coefficients") %in% sh))
    p <- openxlsx::read.xlsx(f, "Path coefficients", sep.names = " ")
    expect_true(any(abs(p[[grep("\\[B - A\\]$", names(p))[1]]]) > 0))
  })
})

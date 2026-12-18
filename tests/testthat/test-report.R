test_that("report tables and exports are produced", {
  res <- pl_estimate(models$extended, corp, set99)
  b <- pl_bootstrap(models$extended, corp, set99, nboot = 100, seed = 1)
  tb <- pl_report_tables(res, b)
  expect_true(all(c("Path coefficients", "Reliability and validity", "HTMT",
                    "Bootstrap: path coefficients") %in% names(tb)))
  expect_true(all(vapply(tb, is.data.frame, TRUE)))
  x <- tempfile(fileext = ".xlsx"); pl_export_excel(tb, x)
  expect_true(file.size(x) > 1000)
  expect_setequal(openxlsx::getSheetNames(x), plsstudio:::sheet_name(names(tb)))
  h <- tempfile(fileext = ".html"); pl_export_html(tb, h, "test")
  html <- paste(readLines(h), collapse = "")
  expect_match(html, "Bootstrap: path coefficients")
  expect_match(html, "0.430")
})

test_that("data files are read and described", {
  f <- tempfile(fileext = ".csv")
  write.table(data.frame(a = c(1, 2, -99), b = c(3.5, 4, 5)), f, sep = ";", dec = ",", row.names = FALSE)
  d <- pl_read_data(f)
  expect_equal(d$b, c(3.5, 4, 5))
  st <- pl_describe(d, missing_value = -99)
  expect_equal(st$missing, c(1, 0))
  expect_equal(st$mean[1], 1.5)
})

test_that("diagram builds with and without results", {
  expect_s3_class(pl_diagram(models$extended), "visNetwork")
  expect_s3_class(pl_diagram(models$extended, pl_estimate(models$extended, corp, set99)), "visNetwork")
})

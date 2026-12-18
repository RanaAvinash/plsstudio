job_for <- function(boot = NULL) {
  list(spec = models$simple, data = corp, settings = set99, engine = "native", boot = boot)
}

test_that("pl_run_job matches pl_estimate and reports progress", {
  seen <- numeric()
  out <- pl_run_job(job_for(list(nboot = 50, ci = "percentile", alpha = 0.05, seed = 1, cores = 1)),
                    progress = function(f, msg) seen <<- c(seen, f))
  ref <- pl_estimate(models$simple, corp, set99)
  expect_equal(out$result$paths$coef, ref$paths$coef)
  expect_s3_class(out$boot, "pl_boot")
  expect_equal(range(seen), c(0, 1))
  expect_true(all(diff(seen) >= 0))
})

test_that("background jobs finish with the same result as the foreground", {
  h <- pl_job_start(job_for(list(nboot = 50, ci = "percentile", alpha = 0.05, seed = 1, cores = 1)))
  expect_equal(h$status, "running")
  h <- pl_job_wait(h, timeout = 120)
  expect_equal(h$status, "done")
  fg <- pl_run_job(job_for(list(nboot = 50, ci = "percentile", alpha = 0.05, seed = 1, cores = 1)))
  expect_equal(h$value$result$paths$coef, fg$result$paths$coef)
  expect_equal(h$value$boot$table$sd, fg$boot$table$sd)
})

test_that("background jobs can be cancelled and report errors", {
  h <- pl_job_start(job_for(list(nboot = 5000, ci = "percentile", alpha = 0.05, seed = 1, cores = 1)))
  Sys.sleep(1)
  h <- pl_job_cancel(h)
  expect_equal(h$status, "cancelled")
  Sys.sleep(0.5)
  expect_false(h$process$is_alive())
  bad <- job_for(); bad$engine <- "no_such_engine"
  h <- pl_job_wait(pl_job_start(bad), timeout = 60)
  expect_equal(h$status, "failed")
  expect_match(h$error, ".+")
})

test_that("the app runs calculations in the background and shows the result", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99")
    session$setInputs(`model-m_name` = "extended", `model-m_example` = "extended")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = TRUE, `run-nboot` = 50, `run-ci` = "percentile",
                      `run-alpha` = "0.05", `run-seed` = 1, `run-cores` = 1,
                      `run-background` = TRUE, `run-run` = 1)
    expect_null(state$result)  # the server is free while the job runs
    t0 <- Sys.time()
    while (is.null(state$result) && difftime(Sys.time(), t0, units = "secs") < 120) {
      Sys.sleep(0.3); session$elapse(500)
    }
    expect_s3_class(state$result, "pl_result")
    expect_s3_class(state$boot, "pl_boot")
    expect_match(state$shown_label, "extended")
  })
})

test_that("background processes get this session's libraries and a self-contained loader", {
  s <- plsstudio:::child_setup()
  expect_identical(s$lib, .libPaths())
  f <- plsstudio:::child_loader_fn()
  expect_identical(environment(f), globalenv())
  # under devtools::load_all/test_local the source folder is loaded instead
  src <- plsstudio:::plsstudio_source()
  if (!is.null(src)) expect_true(file.exists(file.path(src, "DESCRIPTION")))
  expect_true(callr::r(function(f, s) f(s), list(f = f, s = s)))
})

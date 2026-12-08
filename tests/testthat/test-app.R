test_that("app flow works: example data, example model, calculate", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1)
    expect_equal(nrow(state$data), 344)
    session$setInputs(`data-missing` = "-99")
    expect_equal(state$missing_value, -99)
    session$setInputs(`model-m_name` = "extended", `model-m_example` = "extended")
    expect_s3_class(state$spec, "pl_spec")
    expect_length(state$spec$constructs, 8)
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = TRUE, `run-nboot` = 100, `run-ci` = "percentile",
                      `run-alpha` = "0.05", `run-seed` = 1, `run-cores` = 1, `run-run` = 1)
    expect_s3_class(state$result, "pl_result")
    expect_equal(round(state$result$paths$coef[state$result$paths$from == "QUAL" & state$result$paths$to == "COMP"], 3), 0.430)
    expect_s3_class(state$boot, "pl_boot")
  })
})

test_that("model builder adds and removes constructs and paths", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99")
    session$setInputs(`model-c_name` = "COMP", `model-c_ind` = paste0("comp_", 1:3), `model-c_mode` = "A", `model-c_add` = 1)
    session$setInputs(`model-c_name` = "CUSA", `model-c_ind` = "cusa", `model-c_mode` = "A", `model-c_add` = 2)
    expect_length(state$constructs, 2)
    session$setInputs(`model-p_from` = "COMP", `model-p_to` = "CUSA", `model-p_add` = 1, `model-m_name` = "m")
    expect_s3_class(state$spec, "pl_spec")
    session$setInputs(`model-c_del` = 1)
    expect_length(state$constructs, 1)
    expect_length(state$paths, 0)
  })
})

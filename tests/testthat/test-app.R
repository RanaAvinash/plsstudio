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

test_that("moderation can be added in the model builder and estimated", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99")
    session$setInputs(`model-m_name` = "m", `model-m_example` = "extended")
    session$setInputs(`model-c_name` = "SC", `model-c_ind` = paste0("switch_", 1:4), `model-c_mode` = "A", `model-c_add` = 1)
    session$setInputs(`model-i_iv` = "CUSA", `model-i_mod` = "SC", `model-i_out` = "CUSL", `model-i_add` = 1)
    expect_length(state$interactions, 1)
    expect_s3_class(state$spec, "pl_spec")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-run` = 1)
    p <- state$result$paths
    expect_equal(round(p$coef[p$from == "CUSA*SC"], 3), -0.071)
    tb <- pl_report_tables(state$result)
    expect_true(all(c("Simple slopes", "Specific indirect effects") %in% names(tb)))
    sc <- which(vapply(state$constructs, `[[`, "", "name") == "SC")
    session$setInputs(`model-c_del` = sc)  # removing SC also removes the interaction
    expect_length(state$interactions, 0)
  })
})

test_that("higher-order constructs can be built in the model builder", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "h")
    add <- function(n, items, mode, k) session$setInputs(`model-c_name` = n, `model-c_ind` = items, `model-c_mode` = mode, `model-c_add` = k)
    add("COMP", paste0("comp_", 1:3), "A", 1); add("LIKE", paste0("like_", 1:3), "A", 2); add("CUSA", "cusa", "A", 3)
    session$setInputs(`model-h_name` = "REP", `model-h_dims` = c("COMP", "LIKE"), `model-h_type` = "reflective",
                      `model-h_method` = "disjoint_two_stage", `model-h_add` = 1)
    expect_length(state$hocs, 1)
    session$setInputs(`model-p_from` = "REP", `model-p_to` = "CUSA", `model-p_add` = 1)
    expect_s3_class(state$spec, "pl_spec")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-run` = 1)
    expect_true("Lower-order: outer loadings" %in% names(pl_report_tables(state$result)))
    session$setInputs(`model-c_del` = 1)  # removing COMP removes REP and its path
    expect_length(state$hocs, 0)
    expect_length(state$paths, 0)
  })
})

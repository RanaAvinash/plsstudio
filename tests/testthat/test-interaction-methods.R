small_mod <- function(method, product = "standardized") {
  pl_spec(list(pl_construct("COMP", paste0("comp_", 1:3)), pl_construct("LIKE", paste0("like_", 1:3)),
               pl_construct("CUSA", "cusa"), pl_construct("SC", paste0("switch_", 1:4)),
               pl_construct("CUSL", paste0("cusl_", 1:3))),
          list(pl_path(c("COMP", "LIKE"), "CUSA"), pl_path(c("CUSA", "SC", "CUSA*SC"), "CUSL")),
          interactions = pl_interaction("CUSA", "SC", method = method, product = product))
}
coef_of <- function(r, f, t = "CUSL") r$paths$coef[r$paths$from == f & r$paths$to == t]

test_that("product-indicator and orthogonal terms match SEMinR in every engine", {
  skip_if_not_installed("seminr")
  # SEMinR 2.6.0 (product_indicator / orthogonal, same model and data)
  ref <- list(product_indicator = c(CUSA = 0.5563, SC = 0.2348, `CUSA*SC` = -0.0638),
              orthogonal = c(CUSA = 0.5809, SC = 0.2379, `CUSA*SC` = -0.1086))
  for (m in names(ref)) for (e in pl_engines()) {
    r <- pl_estimate(small_mod(m), corp, set99, e)
    got <- vapply(names(ref[[m]]), function(f) coef_of(r, f), 0)
    expect_equal(round(got, 4), ref[[m]], info = paste(m, e))
  }
})

test_that("product indicators are built and scaled as asked", {
  X <- prepare_data(small_mod("product_indicator"), corp, set99)
  it <- pl_interaction("CUSA", "SC", method = "product_indicator", product = "mean_centered")
  pi <- interaction_indicators(it, small_mod("product_indicator"), X)
  expect_equal(names(pi), paste0("cusa*switch_", 1:4))
  expect_equal(pi[[1]], (X$cusa - mean(X$cusa)) * (X$switch_1 - mean(X$switch_1)))
  it$method <- "orthogonal"
  pi <- interaction_indicators(it, small_mod("orthogonal"), X)
  expect_lt(max(abs(cor(pi, X[c("cusa", paste0("switch_", 1:4))]))), 1e-10)
  # standardized, mean-centred and raw products give the same main effects
  a <- pl_estimate(small_mod("product_indicator", "standardized"), corp, set99, "native")
  for (p in c("mean_centered", "unstandardized")) {
    b <- pl_estimate(small_mod("product_indicator", p), corp, set99, "native")
    expect_true(is.finite(coef_of(b, "CUSA*SC")))
    expect_equal(coef_of(b, "COMP", "CUSA"), coef_of(a, "COMP", "CUSA"))
  }
})

test_that("product-indicator terms bootstrap, report and round-trip through JSON", {
  s <- small_mod("product_indicator", "mean_centered")
  expect_equal(pl_spec_from_json(pl_spec_to_json(s))$interactions[[1]]$product, "mean_centered")
  b <- pl_bootstrap(s, corp, set99, nboot = 50, seed = 1)
  expect_true(any(b$table$type == "path" & b$table$from == "CUSA*SC"))
  tb <- pl_report_tables(pl_estimate(s, corp, set99, "native"), b)
  expect_true("Simple slopes" %in% names(tb))
  expect_output(print(s), "product indicator, mean-centered")
})

test_that("the moderation panel can add a product-indicator term", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "m", `model-m_example` = "extended")
    session$setInputs(`model-c_name` = "SC", `model-c_ind` = paste0("switch_", 1:4), `model-c_mode` = "A", `model-c_add` = 1)
    session$setInputs(`model-i_iv` = "CUSA", `model-i_mod` = "SC", `model-i_out` = "CUSL",
                      `model-i_method` = "orthogonal", `model-i_add` = 1)
    expect_equal(state$interactions[[1]]$method, "orthogonal")
    session$setInputs(`run-scheme` = "path", `run-max_iter` = 3000, `run-stop` = "7",
                      `run-missing` = "mean", `run-engine` = "native", `run-consistent` = FALSE,
                      `run-boot` = FALSE, `run-run` = 1)
    expect_true(is.finite(coef_of(state$result, "CUSA*SC")))
  })
})

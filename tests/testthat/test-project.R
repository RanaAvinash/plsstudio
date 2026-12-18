test_that("projects round-trip through a .plproj file", {
  m <- models$simple
  s <- pl_spec(m$constructs, m$paths, name = "simple", layout = list(COMP = list(x = 1, y = 2)),
               style = list(LIKE = list(color = "rose")), notes = list(list(id = "1", text = "hi", x = 0, y = 0)))
  pr <- pl_project("My study", corp, "corp", -99, list(s, models$extended), active = "extended",
                   settings = list(weighting_scheme = "path"))
  f <- tempfile(fileext = ".plproj")
  pl_save_project(pr, f)
  expect_true(file.exists(f))
  expect_setequal(zip::zip_list(f)$filename, c("project.json", "data.csv", "models/001.json", "models/002.json"))
  back <- pl_read_project(f)
  expect_s3_class(back, "pl_project")
  expect_equal(back$name, "My study"); expect_equal(back$missing_value, -99); expect_equal(back$active, "extended")
  expect_equal(names(back$models), c("simple", "extended"))
  expect_equal(back$models$simple$layout$COMP$y, 2)
  expect_equal(back$models$simple$style$LIKE$color, "rose")
  expect_equal(back$settings$weighting_scheme, "path")
  expect_equal(dim(back$data), dim(corp))
  expect_equal(as.matrix(back$data), as.matrix(corp), ignore_attr = TRUE)
  # same estimates from the reopened project
  expect_equal(pl_estimate(back$models$extended, back$data, pl_settings(missing_value = back$missing_value))$paths$coef,
               pl_estimate(models$extended, corp, set99)$paths$coef)
  expect_output(print(back), "2 model")
})

test_that("project checks and bad files", {
  expect_error(pl_project("x", models = list(models$simple, models$simple)), "unique")
  expect_error(pl_project("x", models = list(models$simple), active = "nope"), "active")
  bad <- tempfile(fileext = ".plproj"); writeLines("hello", bad)
  expect_error(pl_read_project(bad), "not a PLS Studio project")
  empty <- pl_project("empty")
  f <- tempfile(fileext = ".plproj"); pl_save_project(empty, f)
  e2 <- pl_read_project(f); expect_null(e2$data); expect_length(e2$models, 0); expect_true(is.na(e2$missing_value))
})

test_that("sample projects estimate", {
  expect_equal(nrow(pl_sample_projects()), 2)
  cr <- pl_sample_project("corporate_reputation")
  expect_equal(cr$active, "extended"); expect_length(cr$models, 4)
  ec <- pl_sample_project("ecsi_mobile")
  r <- pl_estimate(ec$models$ecsi, ec$data, pl_settings())
  expect_true(r$converged)
  expect_equal(nrow(r$paths), 12)
  # cross-check with seminr on the same model
  rs <- pl_estimate(ec$models$ecsi, ec$data, pl_settings(), engine = "seminr")
  expect_equal(r$paths$coef, rs$paths$coef, tolerance = 1e-5)
})

test_that("the app saves, opens and switches project models", {
  f <- tempfile(fileext = ".plproj")
  shiny::testServer(app_server, {
    session$setInputs(`data-p_sample` = "corporate_reputation", `data-p_sample_open` = 1)
    expect_equal(nrow(state$data), 344)
    expect_length(state$models, 4)
    session$setInputs(`data-missing` = "-99")
    expect_equal(state$missing_value, -99)
    expect_equal(length(state$constructs), 8)  # extended opened
    session$setInputs(`model-m_name` = "extended")
    expect_equal(state$spec$name, "extended")
    session$setInputs(`model-m_project` = "simple", `model-m_switch` = 1)
    expect_length(state$constructs, 4)
    session$setInputs(`model-m_name` = "simple2")
    session$setInputs(`model-m_store` = 1)
    expect_true("simple2" %in% names(state$models))
    session$setInputs(`model-m_project` = "higher_order", `model-m_drop` = 1)
    expect_false("higher_order" %in% names(state$models))
    session$setInputs(`data-p_name` = "Study")
    file.copy(output[["data-p_save"]], f)
  })
  pr <- pl_read_project(f)
  expect_equal(pr$name, "Study")
  expect_setequal(names(pr$models), c("simple", "extended", "moderation", "simple2"))
  expect_equal(pr$active, "simple2"); expect_equal(pr$missing_value, -99)
  shiny::testServer(app_server, {
    session$setInputs(`data-p_open` = list(datapath = f, name = "Study.plproj"))
    expect_length(state$models, 4)
    expect_length(state$constructs, 4)
    expect_equal(nrow(state$data), 344)
  })
})

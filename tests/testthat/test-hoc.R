methods <- c("disjoint_two_stage", "embedded_two_stage", "repeated_indicators")

test_that("all engines agree on every higher-order approach", {
  for (m in methods) for (type in c("reflective", "formative")) {
    cmp <- pl_compare(hoc_model(m, type), corp, set99)
    expect_true(all(cmp$max_abs_diff < 1e-6), info = paste(m, type))
  }
})

test_that("disjoint two-stage matches seminr's higher_composite()", {
  sm <- seminr::estimate_pls(corp,
    seminr::constructs(
      seminr::composite("QUAL", seminr::multi_items("qual_", 1:8), weights = seminr::mode_B),
      seminr::composite("PERF", seminr::multi_items("perf_", 1:5), weights = seminr::mode_B),
      seminr::composite("CSOR", seminr::multi_items("csor_", 1:5), weights = seminr::mode_B),
      seminr::composite("ATTR", seminr::multi_items("attr_", 1:3), weights = seminr::mode_B),
      seminr::composite("COMP", seminr::multi_items("comp_", 1:3)),
      seminr::composite("LIKE", seminr::multi_items("like_", 1:3)),
      seminr::composite("CUSA", seminr::single_item("cusa")),
      seminr::composite("CUSL", seminr::multi_items("cusl_", 1:3)),
      seminr::higher_composite("REP", c("COMP", "LIKE"), method = seminr::two_stage, weights = seminr::mode_A)),
    seminr::relationships(
      seminr::paths(from = c("QUAL", "PERF", "CSOR", "ATTR"), to = "REP"),
      seminr::paths(from = "REP", to = c("CUSA", "CUSL")),
      seminr::paths(from = "CUSA", to = "CUSL")),
    missing = seminr::mean_replacement, missing_value = "-99")
  r <- pl_estimate(hoc_model("disjoint_two_stage"), corp, set99, "native")
  for (i in seq_len(nrow(r$paths)))
    expect_equal(r$paths$coef[i], unname(sm$path_coef[r$paths$from[i], r$paths$to[i]]), tolerance = 1e-6)
  w <- r$outer_weights[r$outer_weights$construct == "REP", ]
  expect_equal(w$value, unname(sm$outer_weights[w$indicator, "REP"]), tolerance = 1e-6)
})

test_that("embedded two-stage uses the repeated indicators model as stage 1", {
  ri <- pl_estimate(hoc_model("repeated_indicators"), corp, set99, "native")
  emb <- pl_estimate(hoc_model("embedded_two_stage"), corp, set99, "native")
  s1 <- emb$hoc_stage1
  expect_equal(s1$outer_weights$value, ri$outer_weights$value)
  # stage 2: the HOC is measured by the LOC scores
  expect_setequal(emb$outer_loadings$indicator[emb$outer_loadings$construct == "REP"], c("COMP", "LIKE"))
  # repeated indicators: REP -> COMP and REP -> LIKE are part of the model
  expect_true(all(c("COMP", "LIKE") %in% ri$paths$to[ri$paths$from == "REP"]))
  f <- pl_estimate(hoc_model("repeated_indicators", "formative"), corp, set99, "native")
  expect_true(all(c("COMP", "LIKE") %in% f$paths$from[f$paths$to == "REP"]))
})

test_that("higher-order models bootstrap and validate", {
  b <- pl_bootstrap(hoc_model("disjoint_two_stage"), corp, set99, nboot = 100, seed = 1)
  expect_equal(b$valid, 100)
  expect_true(any(b$table$type == "path" & b$table$from == "QUAL" & b$table$to == "REP"))
  m <- models$extended
  expect_error(pl_spec(m$constructs, c(m$paths, pl_path("COMP", "CUSL")), hocs = pl_hoc("REP", c("COMP", "LIKE"))),
               "part of a higher-order construct")
  expect_error(pl_hoc("REP", "COMP"))
  s <- hoc_model("embedded_two_stage", "formative")
  expect_equal(unclass(pl_spec_from_json(pl_spec_to_json(s))), unclass(s))
})

test_that("total indirect effects match Hair et al. (2021) ch. 7", {
  r <- pl_estimate(models$extended, corp, set99, "native")
  ti <- r$total_indirect
  expect_equal(round(ti$effect[ti$from == "COMP" & ti$to == "CUSL"], 3), 0.074)
  expect_equal(round(ti$effect[ti$from == "LIKE" & ti$to == "CUSL"], 3), 0.220)
  ind <- r$indirect
  expect_true("COMP -> CUSA -> CUSL" %in% ind$path)
  # total effect = direct + total indirect
  d <- r$paths$coef[r$paths$from == "LIKE" & r$paths$to == "CUSL"]
  expect_equal(r$total_effects["LIKE", "CUSL"], d + ti$effect[ti$from == "LIKE" & ti$to == "CUSL"])
  # all specific indirect effects sum to the total indirect effects
  agg <- aggregate(effect ~ from + to, ind, sum)
  m <- merge(agg, ti, by = c("from", "to"))
  expect_equal(m$effect.x, m$effect.y)
})

test_that("direct effect intervals match Hair et al. (2021) ch. 7 within bootstrap noise", {
  b <- pl_bootstrap(models$extended, corp, set99, nboot = 1000, seed = 123, cores = 2)$table
  row <- function(f, t) b[b$type == "path" & b$from == f & b$to == t, ]
  # different random resamples: allow 0.02 on each bound
  expect_lt(max(abs(c(row("COMP", "CUSL")$lower, row("COMP", "CUSL")$upper) - c(-0.104, 0.115))), 0.02)
  expect_lt(max(abs(c(row("LIKE", "CUSL")$lower, row("LIKE", "CUSL")$upper) - c(0.231, 0.449))), 0.02)
  expect_true(any(b$type == "indirect" & b$from == "COMP -> CUSA -> CUSL"))
})

test_that("two-stage moderation matches Hair et al. (2021) ch. 8 and seminr", {
  for (e in pl_engines()) {
    r <- pl_estimate(moderation_model, corp, set99, e)
    p <- r$paths
    expect_equal(round(p$coef[p$from == "CUSA*SC"], 3), -0.071, info = e)
    expect_equal(round(p$coef[p$from == "CUSA" & p$to == "CUSL"], 3), 0.467, info = e)
    sl <- r$simple_slopes
    # the book rounds first: 0.467 - 0.071 = 0.396 and 0.467 + 0.071 = 0.538
    expect_lt(abs(sl$slope[sl$moderator_level_sd == 1] - 0.396), 0.001)
    expect_lt(abs(sl$slope[sl$moderator_level_sd == -1] - 0.538), 0.001)
  }
  # seminr's own two-stage implementation, built independently
  sm <- seminr::estimate_pls(corp,
    seminr::constructs(
      seminr::composite("QUAL", seminr::multi_items("qual_", 1:8), weights = seminr::mode_B),
      seminr::composite("PERF", seminr::multi_items("perf_", 1:5), weights = seminr::mode_B),
      seminr::composite("CSOR", seminr::multi_items("csor_", 1:5), weights = seminr::mode_B),
      seminr::composite("ATTR", seminr::multi_items("attr_", 1:3), weights = seminr::mode_B),
      seminr::composite("COMP", seminr::multi_items("comp_", 1:3)),
      seminr::composite("LIKE", seminr::multi_items("like_", 1:3)),
      seminr::composite("CUSA", seminr::single_item("cusa")),
      seminr::composite("SC", seminr::multi_items("switch_", 1:4)),
      seminr::composite("CUSL", seminr::multi_items("cusl_", 1:3)),
      seminr::interaction_term(iv = "CUSA", moderator = "SC", method = seminr::two_stage)),
    seminr::relationships(
      seminr::paths(from = c("QUAL", "PERF", "CSOR", "ATTR"), to = c("COMP", "LIKE")),
      seminr::paths(from = c("COMP", "LIKE"), to = c("CUSA", "CUSL")),
      seminr::paths(from = c("CUSA", "SC", "CUSA*SC"), to = "CUSL")),
    missing = seminr::mean_replacement, missing_value = "-99")
  r <- pl_estimate(moderation_model, corp, set99, "native")
  for (f in c("COMP", "LIKE", "CUSA", "SC", "CUSA*SC"))
    expect_equal(r$paths$coef[r$paths$from == f & r$paths$to == "CUSL"], unname(sm$path_coef[f, "CUSL"]), tolerance = 1e-6)
})

test_that("bootstrapped interaction effect matches Hair et al. (2021) ch. 8", {
  b <- pl_bootstrap(moderation_model, corp, set99, nboot = 1000, seed = 123, cores = 2)$table
  i <- b[b$type == "path" & b$from == "CUSA*SC", ]
  expect_lt(abs(i$t / -2.277 - 1), 0.15)
  expect_lt(max(abs(c(i$lower, i$upper) - c(-0.134, -0.013))), 0.02)
})

test_that("interaction specs are validated and survive JSON", {
  m <- models$extended
  expect_error(pl_spec(m$constructs, c(m$paths, pl_path("CUSA*XX", "CUSL")),
                       interactions = pl_interaction("CUSA", "XX")), "unknown construct")
  expect_error(pl_spec(m$constructs, c(m$paths, pl_path("QUAL*PERF", "CUSA")),
                       interactions = pl_interaction("QUAL", "PERF")), "also needs the paths")
  s2 <- pl_spec_from_json(pl_spec_to_json(moderation_model))
  expect_equal(unclass(s2), unclass(moderation_model))
})

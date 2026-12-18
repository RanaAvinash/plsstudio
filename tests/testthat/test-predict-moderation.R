seminr_moderation <- function(method, data = corp, missing_value = -99) {
  mm <- seminr::constructs(
    seminr::composite("QUAL", paste0("qual_", 1:8), weights = seminr::mode_B),
    seminr::composite("PERF", paste0("perf_", 1:5), weights = seminr::mode_B),
    seminr::composite("CSOR", paste0("csor_", 1:5), weights = seminr::mode_B),
    seminr::composite("ATTR", paste0("attr_", 1:3), weights = seminr::mode_B),
    seminr::composite("COMP", paste0("comp_", 1:3)), seminr::composite("LIKE", paste0("like_", 1:3)),
    seminr::composite("CUSA", "cusa"), seminr::composite("SC", paste0("switch_", 1:4)),
    seminr::composite("CUSL", paste0("cusl_", 1:3)),
    seminr::interaction_term(iv = "CUSA", moderator = "SC", method = get(method, asNamespace("seminr"))))
  sm <- seminr::relationships(seminr::paths(c("QUAL", "PERF", "CSOR", "ATTR"), c("COMP", "LIKE")),
                              seminr::paths(c("COMP", "LIKE"), c("CUSA", "CUSL")),
                              seminr::paths(c("CUSA", "SC", "CUSA*SC"), "CUSL"))
  suppressMessages(seminr::estimate_pls(data, mm, sm, missing_value = missing_value))
}
with_method <- function(m) { s <- moderation_model; s$interactions[[1]]$method <- m; s }

test_that("PLSpredict with product-indicator and orthogonal terms reproduces SEMinR on the same folds", {
  skip_if_not_installed("seminr")
  op <- options(plsstudio.predict_seminr_scaling = TRUE); on.exit(options(op))
  for (m in c("product_indicator", "orthogonal")) {
    f <- seminr_moderation(m)
    for (tech in c("DA", "EA")) {
      set.seed(42)
      s <- summary(seminr::predict_pls(f, technique = get(paste0("predict_", tech), asNamespace("seminr")), noFolds = 10, reps = 2))
      p <- pl_predict(with_method(m), corp, set99, reps = 2, approach = tech, seed = 42, cvpat = FALSE)
      expect_equal(p$items$pls_rmse, unname(s$PLS_out_of_sample["RMSE", p$items$indicator]), tolerance = 1e-10)
      expect_equal(p$items$pls_mae, unname(s$PLS_out_of_sample["MAE", p$items$indicator]), tolerance = 1e-10)
      # SEMinR's direct-antecedent LM benchmark matches; its EA benchmark builds
      # the product columns from the full sample, plsstudio from the training cases
      if (tech == "DA") expect_equal(p$items$lm_rmse, unname(s$LM_out_of_sample["RMSE", p$items$indicator]), tolerance = 1e-10)
    }
  }
})

test_that("two-stage interaction scores for new cases come from the training stage 1, as in SEMinR", {
  skip_if_not_installed("seminr")
  op <- options(plsstudio.predict_seminr_scaling = TRUE); on.exit(options(op))
  X <- plsstudio:::prepare_data(moderation_model, corp, set99); rownames(X) <- NULL
  f <- seminr_moderation("two_stage", X, missing_value = NA)
  tr <- seq(1, 344, by = 1)[-(seq(5, 344, by = 7))]; te <- seq(5, 344, by = 7)
  sm_tr <- suppressMessages(seminr::estimate_pls(X[tr, ], f$measurement_model, f$smMatrix))
  core <- plsstudio:::fit_core(moderation_model, X[tr, ], pl_settings(), "native")
  s2 <- core$spec; nm <- plsstudio:::spec_names(s2); E <- plsstudio:::spec_edges(s2)
  endo <- intersect(nm, unique(E$to)); exo <- setdiff(nm, endo)
  ind_of <- function(k) s2$constructs[[match(k, nm)]]$indicators
  ei <- unlist(lapply(endo, ind_of))
  for (tech in c("DA", "EA")) {
    # test cases without the full-sample interaction column, which SEMinR
    # would otherwise use in place of the out-of-sample one
    ref <- stats::predict(sm_tr, X[te, ], technique = get(paste0("predict_", tech), asNamespace("seminr")))
    got <- plsstudio:::predict_fold(moderation_model, X, tr, te, pl_settings(), "native", tech, endo, exo, ei, ind_of)
    expect_equal(unname(got$items), unname(as.matrix(ref$predicted_items[, ei])), tolerance = 1e-10)
  }
})

test_that("interaction effects are scaled correctly in predictions", {
  # In-sample direct-antecedent predictions of CUSL scores leave residual
  # variance 1 - R2 only when the interaction path is applied to the
  # standardised interaction score
  X <- plsstudio:::prepare_data(moderation_model, corp, set99)
  for (m in c("two_stage", "product_indicator")) {
    spec <- with_method(m)
    core <- plsstudio:::fit_core(spec, X, pl_settings(), "native")
    s2 <- core$spec; nm <- plsstudio:::spec_names(s2); E <- plsstudio:::spec_edges(s2)
    endo <- intersect(nm, unique(E$to)); exo <- setdiff(nm, endo)
    ind_of <- function(k) s2$constructs[[match(k, nm)]]$indicators
    ei <- unlist(lapply(endo, ind_of))
    all <- seq_len(nrow(X))
    got <- plsstudio:::predict_fold(spec, X, all, all, pl_settings(), "native", "DA", endo, exo, ei, ind_of)
    y <- core$fit$scores[, "CUSL"]
    r2 <- core$res$r2$r2[core$res$r2$construct == "CUSL"]
    expect_equal(sum((y - got$lv[, "CUSL"])^2) / (nrow(X) - 1), 1 - r2, tolerance = 1e-10)
  }
})

test_that("PLSpredict runs for moderation models in jobs and reports", {
  p <- pl_predict(moderation_model, corp, set99, folds = 5, reps = 1, seed = 1)
  expect_equal(p$constructs$construct, c("COMP", "LIKE", "CUSA", "CUSL"))
  expect_false(any(grepl("\\*", p$items$indicator)))
  expect_true(all(is.finite(p$items$q2_predict)))
  expect_true(all(c("Linear model (LM)", "Indicator average (IA)") %in% p$cvpat$benchmark))
  out <- pl_run_job(list(spec = moderation_model, data = corp, settings = set99, engine = "native",
                         predict = list(folds = 5, reps = 1, approach = "DA", seed = 1, alternative = "two.sided")))
  expect_s3_class(out$predict, "pl_predict")
  expect_null(out$predict_error)
})

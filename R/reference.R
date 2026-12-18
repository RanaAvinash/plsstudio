# Reference models and published results used for validation

pl_reference_models <- function() {
  A <- function(n, i) pl_construct(n, i)
  B <- function(n, i) pl_construct(n, i, mode = "B")
  simple <- pl_spec(list(
    A("COMP", paste0("comp_", 1:3)), A("LIKE", paste0("like_", 1:3)),
    A("CUSA", "cusa"), A("CUSL", paste0("cusl_", 1:3))),
    list(pl_path(c("COMP", "LIKE"), c("CUSA", "CUSL")), pl_path("CUSA", "CUSL")),
    name = "simple")
  extended <- pl_spec(list(
    B("QUAL", paste0("qual_", 1:8)), B("PERF", paste0("perf_", 1:5)),
    B("CSOR", paste0("csor_", 1:5)), B("ATTR", paste0("attr_", 1:3)),
    A("COMP", paste0("comp_", 1:3)), A("LIKE", paste0("like_", 1:3)),
    A("CUSA", "cusa"), A("CUSL", paste0("cusl_", 1:3))),
    list(pl_path(c("QUAL", "PERF", "CSOR", "ATTR"), c("COMP", "LIKE")),
         pl_path(c("COMP", "LIKE"), c("CUSA", "CUSL")), pl_path("CUSA", "CUSL")),
    name = "extended")
  red <- function(k, items, global) pl_spec(list(
    B(k, items), A(paste0(k, "_G"), global)), list(pl_path(k, paste0(k, "_G"))),
    name = paste0("redundancy_", tolower(k)))
  moderation <- pl_spec(c(extended$constructs, list(A("SC", paste0("switch_", 1:4)))),
    c(extended$paths, pl_path(c("SC", "CUSA*SC"), "CUSL")),
    name = "moderation", interactions = pl_interaction("CUSA", "SC"))
  higher_order <- pl_spec(extended$constructs,
    list(pl_path(c("QUAL", "PERF", "CSOR", "ATTR"), "REP"), pl_path("REP", c("CUSA", "CUSL")), pl_path("CUSA", "CUSL")),
    name = "higher_order", hocs = pl_hoc("REP", c("COMP", "LIKE")))
  list(simple = simple, extended = extended, moderation = moderation, higher_order = higher_order,
       redundancy_attr = red("ATTR", paste0("attr_", 1:3), "attr_global"),
       redundancy_csor = red("CSOR", paste0("csor_", 1:5), "csor_global"),
       redundancy_perf = red("PERF", paste0("perf_", 1:5), "perf_global"),
       redundancy_qual = red("QUAL", paste0("qual_", 1:8), "qual_global"))
}

# Look up one statistic in a pl_result, in the reference table's terms
pl_stat <- function(res, statistic, from, to) {
  pick <- function(d, col, ...) { k <- list(...); i <- rep(TRUE, nrow(d))
    for (nm in names(k)) i <- i & d[[nm]] == k[[nm]]; d[[col]][i] }
  switch(statistic,
    alpha = , rho_a = , rho_c = , ave = pick(res$reliability, statistic, construct = to),
    loading = pick(res$outer_loadings, "value", construct = from, indicator = to),
    weight = pick(res$outer_weights, "value", construct = from, indicator = to),
    vif_outer = pick(res$vif_outer, "value", construct = from, indicator = to),
    fornell_larcker = res$fornell_larcker[from, to],
    htmt = res$htmt[from, to],
    path = pick(res$paths, "coef", from = from, to = to),
    r2 = pick(res$r2, "r2", construct = to),
    f2 = pick(res$f2, "f2", from = from, to = to),
    vif_inner = pick(res$vif_inner, "vif", from = from, to = to),
    total_effect = res$total_effects[from, to],
    total_indirect = pick(res$total_indirect, "effect", from = from, to = to),
    simple_slope = pick(res$simple_slopes, "slope", iv = from, moderator_level_sd = as.numeric(to)),
    stop("Unknown statistic: ", statistic))
}

#' Check estimates against published results
#'
#' Returns one row per published number with the app's estimate for every
#' engine and whether it matches to the published number of decimals.
pl_validate_reference <- function(engines = pl_engines(), tol = 0.0005 + 1e-9) {
  if (!requireNamespace("seminr", quietly = TRUE)) stop("seminr provides the reference data.")
  e <- new.env(); utils::data("corp_rep_data", package = "seminr", envir = e)
  data <- e$corp_rep_data
  ref <- utils::read.csv(system.file("validation", "reference", "hair2021_corp_rep.csv",
                                     package = "plsstudio"), stringsAsFactors = FALSE)
  ref$from[is.na(ref$from)] <- ""
  models <- pl_reference_models()
  set <- pl_settings(missing_value = -99)
  fits <- list()
  for (m in unique(ref$model)) for (e in engines)
    fits[[paste(m, e)]] <- pl_estimate(models[[m]], data, set, e)
  for (e in engines) {
    ref[[e]] <- mapply(function(m, s, f, t) pl_stat(fits[[paste(m, e)]], s, f, t),
                       ref$model, ref$statistic, ref$from, ref$to)
  }
  ref$match <- apply(abs(as.matrix(ref[engines]) - ref$published) <= tol, 1, all)
  ref
}

# cSEM engine adapter

engine_csem <- function(spec, X, settings) {
  if (!requireNamespace("cSEM", quietly = TRUE)) stop("Package cSEM is not installed.")
  nm <- spec_names(spec)
  mm <- vapply(spec$constructs, function(k) {
    op <- if (settings$consistent && k$type == "factor") "=~" else "<~"
    paste(k$name, op, paste(k$indicators, collapse = " + "))
  }, "")
  E <- spec_edges(spec)
  sm <- vapply(unique(E$to), function(t) paste(t, "~", paste(E$from[E$to == t], collapse = " + ")), "")
  modes <- lapply(spec$constructs, function(k) if (k$mode == "B") "modeB" else "modeA")
  names(modes) <- nm
  fit <- cSEM::csem(
    .data = X, .model = paste(c(sm, mm), collapse = "\n"),
    .approach_weights = "PLS-PM",
    .PLS_weight_scheme_inner = settings$weighting_scheme,
    .PLS_modes = modes,
    .disattenuate = settings$consistent,
    .iter_max = settings$max_iter, .tolerance = settings$stop_criterion,
    .conv_criterion = "diff_absolute")
  W <- fit$Estimates$Weight_estimates
  w <- lapply(spec$constructs, function(k) { v <- W[k$name, k$indicators]; names(v) <- k$indicators; v })
  names(w) <- nm
  Y <- fit$Estimates$Construct_scores[, nm, drop = FALSE]
  list(engine = "cSEM", iterations = fit$Information$Weight_info$Number_iterations,
       converged = isTRUE(fit$Information$Weight_info$Convergence_status),
       weights = w, scores = Y, data_std = scale(as.matrix(X)), native = fit)
}

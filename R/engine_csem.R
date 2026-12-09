# cSEM engine adapter

engine_csem <- function(spec, X, settings) {
  if (!requireNamespace("cSEM", quietly = TRUE)) stop("Package cSEM is not installed.")
  # cSEM reads lavaan syntax and allows each indicator in one block only.
  # When names are not syntax-safe (such as "CUSA*SC") or an indicator is
  # repeated (repeated indicators for higher-order constructs), every
  # construct and indicator is renamed (and repeated columns copied) for the
  # call, and the results are mapped back.
  cn <- spec_names(spec)
  ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
  ok <- function(x) all(grepl("^[A-Za-z][A-Za-z0-9_.]*$", x))
  if (ok(cn) && ok(ind) && !anyDuplicated(ind)) return(engine_csem_raw(spec, X, settings))
  if (settings$consistent) stop("Consistent PLS in the cSEM engine needs plain construct and indicator names; use seminr.")
  s2 <- spec
  X2 <- list()
  for (j in seq_along(spec$constructs)) {
    k <- spec$constructs[[j]]
    new <- sprintf("x%d_%d", j, seq_along(k$indicators))
    for (i in seq_along(new)) X2[[new[i]]] <- X[[k$indicators[i]]]
    s2$constructs[[j]]$name <- sprintf("c%d", j)
    s2$constructs[[j]]$indicators <- new
  }
  rc <- stats::setNames(sprintf("c%d", seq_along(cn)), cn)
  s2$paths <- lapply(spec$paths, function(p) list(from = rc[[p$from]], to = rc[[p$to]]))
  fit <- engine_csem_raw(s2, as.data.frame(X2), settings)
  fit$weights <- stats::setNames(lapply(seq_along(cn), function(j) {
    v <- fit$weights[[rc[[j]]]]; names(v) <- spec$constructs[[j]]$indicators; v }), cn)
  colnames(fit$scores) <- cn
  fit$data_std <- scale(as.matrix(X))
  fit
}

engine_csem_raw <- function(spec, X, settings) {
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

# cSEM engine adapter

engine_csem <- function(spec, X, settings) {
  if (!requireNamespace("cSEM", quietly = TRUE)) stop("Package cSEM is not installed.")
  # cSEM reads lavaan syntax, so names such as "CUSA*SC" are renamed for the
  # call and mapped back afterwards
  safe <- function(x) make.unique(gsub("[^A-Za-z0-9_.]", "_", x), sep = "_")
  cn <- spec_names(spec); cs <- safe(cn)
  ind <- names(X); is <- safe(ind)
  if (identical(cn, cs) && identical(ind, is)) return(engine_csem_raw(spec, X, settings))
  is <- paste0("x_", is)  # keep indicator names apart from construct names
  rc <- stats::setNames(cs, cn); ri <- stats::setNames(is, ind)
  s2 <- spec
  s2$constructs <- lapply(spec$constructs, function(k) { k$name <- rc[[k$name]]; k$indicators <- unname(ri[k$indicators]); k })
  s2$paths <- lapply(spec$paths, function(p) list(from = rc[[p$from]], to = rc[[p$to]]))
  X2 <- X; names(X2) <- is
  fit <- engine_csem_raw(s2, X2, settings)
  fit$weights <- stats::setNames(lapply(seq_along(cn), function(j) {
    v <- fit$weights[[cs[j]]]; names(v) <- spec$constructs[[j]]$indicators; v }), cn)
  colnames(fit$scores) <- cn
  colnames(fit$data_std) <- ind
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

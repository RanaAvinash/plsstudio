# seminr engine adapter

engine_seminr <- function(spec, X, settings) {
  if (!requireNamespace("seminr", quietly = TRUE)) stop("Package seminr is not installed.")
  comps <- lapply(spec$constructs, function(k) {
    wts <- if (k$mode == "B") seminr::mode_B else seminr::mode_A
    if (settings$consistent && k$type == "factor")
      seminr::reflective(k$name, k$indicators)
    else seminr::composite(k$name, k$indicators, weights = wts)
  })
  mm <- do.call(seminr::constructs, comps)
  E <- spec_edges(spec)
  sm <- do.call(seminr::relationships,
                lapply(seq_len(nrow(E)), function(i) seminr::paths(from = E$from[i], to = E$to[i])))
  scheme <- switch(settings$weighting_scheme,
                   path = seminr::path_weighting, factorial = seminr::path_factorial,
                   centroid = stop("seminr does not offer the centroid scheme; use the native engine."))
  fit <- suppressMessages(seminr::estimate_pls(
    data = X, measurement_model = mm, structural_model = sm,
    inner_weights = scheme, maxIt = settings$max_iter,
    stopCriterion = round(-log10(settings$stop_criterion))))
  nm <- spec_names(spec)
  W <- fit$outer_weights
  w <- lapply(spec$constructs, function(k) { v <- W[k$indicators, k$name]; names(v) <- k$indicators; v })
  names(w) <- nm
  Y <- fit$construct_scores[, nm, drop = FALSE]
  list(engine = "seminr", iterations = fit$iterations, converged = fit$iterations < settings$max_iter,
       weights = w, scores = Y, data_std = scale(as.matrix(X)), native = fit)
}

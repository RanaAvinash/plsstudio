#' Estimate a PLS path model
#'
#' Runs the chosen engine and builds one result object with the same
#' tables whatever the engine, so the interface and reports never depend
#' on a package's own output format.

pl_engines <- function() c("native", "seminr", "cSEM")

pl_estimate <- function(spec, data, settings = pl_settings(), engine = "seminr") {
  engine <- match.arg(engine, pl_engines())
  X <- prepare_data(spec, data, settings)
  if (settings$consistent && engine == "native")
    stop("Consistent PLS is not in the native engine yet; use seminr or cSEM.")
  if (settings$consistent && length(spec$interactions))
    stop("Consistent PLS with interaction terms is not supported yet.")
  core <- fit_core(spec, X, settings, engine)
  res <- core$res
  fit <- core$fit
  res$engine <- fit$engine
  res$iterations <- fit$iterations
  res$converged <- fit$converged && (is.null(core$stage1) || core$stage1$converged)
  res$settings <- settings
  res$n <- nrow(X)
  res$spec <- spec
  res$spec_estimated <- core$spec
  res$native <- fit$native
  if (!is.null(core$hoc_stage1)) {
    res$hoc_stage1 <- pl_assess(core$hoc_stage1$spec, core$hoc_stage1$fit)
    res$hoc_stage1_iterations <- core$hoc_stage1$fit$iterations
  }
  if (length(spec$interactions)) {
    res$stage1_iterations <- core$stage1$iterations
    res$simple_slopes <- simple_slopes(spec, res$paths)
  }
  if (settings$consistent) res <- pl_take_consistent(res, fit, spec)
  structure(res, class = "pl_result")
}

run_engine <- function(spec, X, settings, engine) {
  switch(engine,
         native = engine_native(spec, X, settings),
         seminr = engine_seminr(spec, X, settings),
         cSEM = engine_csem(spec, X, settings))
}

# Estimate, including the two-stage approach for interaction terms:
# stage 1 estimates the main-effects model; each interaction term is the
# product of the standardised stage-1 scores of its two constructs, and
# enters stage 2 as a single-indicator construct.
fit_core <- function(spec, X, settings, engine, light = FALSE) {
  hoc_stage1 <- NULL
  if (length(spec$hocs)) {
    h <- resolve_hocs(spec, X, settings, engine)
    spec <- h$spec; X <- h$X; hoc_stage1 <- h$stage1
  }
  out <- fit_core_interactions(spec, X, settings, engine, light)
  out$hoc_stage1 <- hoc_stage1
  out
}

# Turn higher-order constructs into an ordinary model (and data)
resolve_hocs <- function(spec, X, settings, engine) {
  ri <- Filter(function(h) h$method == "repeated_indicators", spec$hocs)
  ts <- Filter(function(h) h$method != "repeated_indicators", spec$hocs)
  if (length(ri)) spec <- spec_hoc_repeated(spec, ri)
  stage1 <- NULL
  if (length(ts)) {
    emb <- Filter(function(h) h$method == "embedded_two_stage", ts)
    dis <- Filter(function(h) h$method == "disjoint_two_stage", ts)
    s1 <- spec
    if (length(emb)) s1 <- spec_hoc_repeated(s1, emb)
    if (length(dis)) s1 <- spec_hoc_disjoint_stage1(s1, dis)
    s1 <- spec_main_effects(s1)
    f1 <- run_engine(s1, X, settings, engine)
    locs <- unlist(lapply(ts, `[[`, "dimensions"))
    clash <- intersect(locs, names(X))
    if (length(clash)) stop("Data columns have the same names as lower-order constructs: ", paste(clash, collapse = ", "))
    for (d in locs) X[[d]] <- f1$scores[, d]
    stage1 <- list(spec = s1, fit = f1)
    spec <- spec_hoc_stage2(spec, ts)
  }
  list(spec = spec, X = X, stage1 = stage1)
}

fit_core_interactions <- function(spec, X, settings, engine, light = FALSE) {
  if (!length(spec$interactions)) {
    fit <- run_engine(spec, X, settings, engine)
    return(list(res = pl_assess(spec, fit, light), fit = fit, spec = spec, X = X))
  }
  meth <- vapply(spec$interactions, function(it) if (is.null(it$method)) "two_stage" else it$method, "")
  X2 <- X
  items <- list()
  f1 <- NULL
  if (any(meth == "two_stage")) {
    s1 <- spec_main_effects(spec)
    f1 <- run_engine(s1, X, settings, engine)
  }
  std <- function(v) (v - mean(v)) / stats::sd(v)
  for (k in seq_along(spec$interactions)) {
    it <- spec$interactions[[k]]
    if (meth[k] == "two_stage") {
      X2[[it$name]] <- std(f1$scores[, it$iv]) * std(f1$scores[, it$moderator])
    } else {
      pi <- interaction_indicators(it, spec, X)
      clash <- intersect(names(pi), names(X))
      if (length(clash)) stop("Data columns clash with product indicator names: ", paste(clash, collapse = ", "))
      X2[names(pi)] <- pi
      items[[it$name]] <- names(pi)
    }
  }
  s2 <- spec_expand_interactions(spec, items)
  fit <- run_engine(s2, X2, settings, engine)
  res <- pl_assess(s2, fit, light)
  # Report each two-stage interaction coefficient for the product of
  # standardised scores itself (not re-standardised), as SmartPLS, SEMinR
  # and Hair et al. (2021) do, so that a simple slope is b_iv + b_int * m.
  # For product-indicator and orthogonal terms the construct score is put
  # back on the scale of the products, as SEMinR does: it is multiplied by
  # the loading-weighted mean SD of the product indicators.
  for (k in seq_along(spec$interactions)) {
    it <- spec$interactions[[k]]
    scale <- if (meth[k] == "two_stage") stats::sd(X2[[it$name]]) else {
      l <- res$outer_loadings[res$outer_loadings$construct == it$name, ]
      sum(vapply(X2[l$indicator], stats::sd, 0) * abs(l$value)) / sum(abs(l$value))
    }
    i <- res$paths$from == it$name
    res$paths$coef[i] <- res$paths$coef[i] / scale
  }
  eff <- structural_effects(res$paths, spec_names(s2))
  res[c("total_effects", "indirect", "total_indirect")] <- eff[c("total", "indirect", "total_indirect")]
  list(res = res, fit = fit, spec = s2, stage1 = f1, X = X2)
}

#' Simple slopes for each interaction term and outcome
#'
#' With standardised scores the slope of the independent variable at a
#' moderator level m (in standard deviations) is b_iv + b_interaction * m.
simple_slopes <- function(spec, paths, levels = c(-1, 0, 1)) {
  coef <- function(f, t) paths$coef[paths$from == f & paths$to == t]
  out <- list()
  for (it in spec$interactions) for (t in paths$to[paths$from == it$name]) {
    b <- coef(it$iv, t); g <- coef(it$name, t); m <- coef(it$moderator, t)
    out[[length(out) + 1]] <- data.frame(interaction = it$name, iv = it$iv, moderator = it$moderator,
                                         outcome = t, moderator_level_sd = levels,
                                         intercept = m * levels, slope = b + g * levels)
  }
  if (length(out)) do.call(rbind, out) else NULL
}

# Total, specific indirect and total indirect effects from the path coefficients
structural_effects <- function(paths, nm) {
  B <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  B[cbind(match(paths$from, nm), match(paths$to, nm))] <- paths$coef
  total <- solve(diag(length(nm)) - B) - diag(length(nm))
  dimnames(total) <- list(nm, nm)
  indirect <- indirect_effects(paths)
  total_indirect <- if (nrow(indirect)) stats::aggregate(effect ~ from + to, indirect, sum)
    else indirect[c("from", "to", "effect")]
  list(total = total, indirect = indirect, total_indirect = total_indirect)
}

#' Specific indirect effects: every directed path with one or more mediators
indirect_effects <- function(paths) {
  succ <- split(paths$to, paths$from)
  coef <- function(f, t) paths$coef[paths$from == f & paths$to == t]
  out <- list()
  walk <- function(chain, prod) {
    last <- chain[length(chain)]
    for (nx in succ[[last]]) {
      ch <- c(chain, nx); pr <- prod * coef(last, nx)
      if (length(ch) >= 3) out[[length(out) + 1]] <<- data.frame(
        path = paste(ch, collapse = " -> "), from = ch[1], to = nx, effect = pr)
      walk(ch, pr)
    }
  }
  for (start in unique(paths$from)) walk(start, 1)
  if (!length(out)) return(data.frame(path = character(), from = character(), to = character(), effect = numeric()))
  d <- do.call(rbind, out)
  d[order(d$to, d$from, d$path), ]
}

pl_assess <- function(spec, fit, light = FALSE) {
  nm <- spec_names(spec)
  Xs <- fit$data_std
  Y <- apply(fit$scores, 2, function(v) (v - mean(v)) / stats::sd(v))
  n <- nrow(Xs)
  blocks <- lapply(spec$constructs, `[[`, "indicators"); names(blocks) <- nm
  modes <- vapply(spec$constructs, `[[`, "", "mode"); names(modes) <- nm
  E <- spec_edges(spec)
  R <- stats::cor(Y)
  S <- stats::cor(Xs)

  long <- function(f) do.call(rbind, lapply(nm, function(j) {
    data.frame(construct = j, indicator = blocks[[j]], value = f(j), row.names = NULL)
  }))
  weights <- long(function(j) unname(fit$weights[[j]]))
  loadings <- long(function(j) drop(stats::cor(Xs[, blocks[[j]], drop = FALSE], Y[, j])))
  cross <- if (light) NULL else stats::cor(Xs, Y)

  # Structural model
  endo <- unique(E$to)
  paths <- E; paths$coef <- NA_real_
  r2 <- data.frame(construct = endo, r2 = NA_real_, r2_adj = NA_real_)
  vif_inner <- E; vif_inner$vif <- NA_real_
  f2 <- E; f2$f2 <- NA_real_
  r2fun <- function(y, x) if (!length(x)) 0 else
    drop(R[y, x, drop = FALSE] %*% solve(R[x, x, drop = FALSE], R[x, y]))
  for (t in endo) {
    p <- E$from[E$to == t]
    b <- solve(R[p, p, drop = FALSE], R[p, t])
    paths$coef[paths$to == t] <- b[match(paths$from[paths$to == t], p)]
    r2t <- r2fun(t, p)
    r2[r2$construct == t, c("r2", "r2_adj")] <- c(r2t, 1 - (1 - r2t) * (n - 1) / (n - length(p) - 1))
    if (!light) for (q in p) {
      i <- E$from == q & E$to == t
      f2$f2[i] <- (r2t - r2fun(t, setdiff(p, q))) / (1 - r2t)
      vif_inner$vif[i] <- 1 / (1 - r2fun(q, setdiff(p, q)))
    }
  }
  eff <- structural_effects(paths, nm)
  total <- eff$total; indirect <- eff$indirect; total_indirect <- eff$total_indirect
  inter <- vapply(spec$constructs, function(k) isTRUE(k$interaction) || isTRUE(k$hoc), TRUE)

  if (light) {
    return(list(outer_weights = weights, outer_loadings = loadings, paths = paths, r2 = r2,
                total_effects = total, indirect = indirect, total_indirect = total_indirect,
                htmt = assess_htmt(nm[!inter], blocks, modes, S)))
  }
  # Measurement model quality
  rel <- do.call(rbind, lapply(nm, function(j) {
    b <- blocks[[j]]; k <- length(b)
    l <- loadings$value[loadings$construct == j]
    Sj <- S[b, b, drop = FALSE]
    w <- fit$weights[[j]]
    alpha <- if (k > 1) k / (k - 1) * (1 - k / sum(Sj)) else 1
    rhoc <- sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
    rhoa <- if (k > 1) {
      ww <- tcrossprod(w)
      drop(crossprod(w))^2 * drop(t(w) %*% (Sj - diag(diag(Sj))) %*% w) /
        drop(t(w) %*% (ww - diag(diag(ww))) %*% w)
    } else 1
    data.frame(construct = j, mode = modes[[j]], alpha = alpha, rho_a = rhoa,
               rho_c = rhoc, ave = mean(l^2))
  }))
  htmt <- assess_htmt(nm[!inter], blocks, modes, S)
  fl <- R; diag(fl) <- sqrt(rel$ave[match(nm, rel$construct)])
  vif_outer <- long(function(j) {
    b <- blocks[[j]]
    if (length(b) == 1) return(1)
    diag(solve(S[b, b]))
  })

  list(outer_weights = weights, outer_loadings = loadings, cross_loadings = cross,
       paths = paths, r2 = r2, f2 = f2, vif_inner = vif_inner, vif_outer = vif_outer,
       total_effects = total, indirect = indirect, total_indirect = total_indirect,
       construct_cor = R, reliability = rel, htmt = htmt,
       model_fit = assess_model_fit(spec, S, loadings, weights, R, paths, n),
       fornell_larcker = fl, scores = Y)
}

# For PLSc, take the disattenuated estimates from the engine itself
pl_take_consistent <- function(res, fit, spec) {
  if (fit$engine == "seminr") {
    s <- summary(fit$native)
    P <- s$paths
    res$paths$coef <- mapply(function(f, t) P[f, t], res$paths$from, res$paths$to)
    L <- fit$native$outer_loadings
    res$outer_loadings$value <- mapply(function(j, i) L[i, j], res$outer_loadings$construct, res$outer_loadings$indicator)
    res$r2$r2 <- P["R^2", res$r2$construct]
    res$r2$r2_adj <- P["AdjR^2", res$r2$construct]
  } else if (fit$engine == "cSEM") {
    pe <- fit$native$Estimates$Path_estimates
    res$paths$coef <- mapply(function(f, t) pe[t, f], res$paths$from, res$paths$to)
    le <- fit$native$Estimates$Loading_estimates
    res$outer_loadings$value <- mapply(function(j, i) le[j, i], res$outer_loadings$construct, res$outer_loadings$indicator)
    res$r2$r2 <- fit$native$Estimates$R2[res$r2$construct]
    res$r2$r2_adj <- fit$native$Estimates$R2adj[res$r2$construct]
  }
  res$consistent_note <- "Paths, loadings and R2 are PLSc (disattenuated); other tables use composite scores."
  res$model_fit <- NULL  # defined here for PLS composites, not for the PLSc factor model
  res
}

print.pl_result <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_result> %s engine, n = %d, %d iterations%s\n", x$engine, x$n,
              x$iterations, if (x$converged) "" else " (NOT converged)"))
  p <- x$paths; p$coef <- round(p$coef, digits)
  print(p, row.names = FALSE)
  r <- x$r2; r[-1] <- round(r[-1], digits)
  print(r, row.names = FALSE)
  invisible(x)
}

#' Compare estimates from several engines
pl_compare <- function(spec, data, settings = pl_settings(), engines = pl_engines()) {
  fits <- lapply(engines, function(e) pl_estimate(spec, data, settings, e))
  names(fits) <- engines
  tab <- function(part, col) as.data.frame(lapply(fits, function(f) f[[part]][[col]]), check.names = FALSE)
  out <- list(
    paths = cbind(fits[[1]]$paths[c("from", "to")],
                  tab("paths", "coef")),
    outer_weights = cbind(fits[[1]]$outer_weights[c("construct", "indicator")],
                          tab("outer_weights", "value")),
    outer_loadings = cbind(fits[[1]]$outer_loadings[c("construct", "indicator")],
                           tab("outer_loadings", "value")),
    r2 = cbind(fits[[1]]$r2["construct"], tab("r2", "r2")))
  maxdiff <- sapply(out, function(d) max(apply(as.matrix(d[engines]), 1, function(r) diff(range(r)))))
  list(tables = out, max_abs_diff = maxdiff, fits = fits)
}

# HTMT for mode A constructs; a single-item construct has monotrait 1
assess_htmt <- function(nm, blocks, modes, S) {
  refl <- nm[modes[nm] == "A"]
  htmt <- matrix(NA_real_, length(refl), length(refl), dimnames = list(refl, refl))
  mono <- function(j) {
    if (length(blocks[[j]]) == 1) return(1)
    Sj <- S[blocks[[j]], blocks[[j]]]; mean(Sj[upper.tri(Sj)]) }
  for (a in refl) for (b in refl) if (a != b)
    htmt[a, b] <- mean(S[blocks[[a]], blocks[[b]]]) / sqrt(mono(a) * mono(b))
  htmt
}

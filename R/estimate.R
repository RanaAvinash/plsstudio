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
  fit <- switch(engine,
                native = engine_native(spec, X, settings),
                seminr = engine_seminr(spec, X, settings),
                cSEM = engine_csem(spec, X, settings))
  res <- pl_assess(spec, fit)
  res$engine <- fit$engine
  res$iterations <- fit$iterations
  res$converged <- fit$converged
  res$settings <- settings
  res$n <- nrow(X)
  res$spec <- spec
  res$native <- fit$native
  if (settings$consistent) res <- pl_take_consistent(res, fit, spec)
  structure(res, class = "pl_result")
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
  B <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  B[cbind(match(paths$from, nm), match(paths$to, nm))] <- paths$coef
  total <- solve(diag(length(nm)) - B) - diag(length(nm))
  dimnames(total) <- list(nm, nm)

  if (light) {
    return(list(outer_weights = weights, outer_loadings = loadings, paths = paths, r2 = r2,
                total_effects = total, htmt = assess_htmt(nm, blocks, modes, S)))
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
  htmt <- assess_htmt(nm, blocks, modes, S)
  fl <- R; diag(fl) <- sqrt(rel$ave[match(nm, rel$construct)])
  vif_outer <- long(function(j) {
    b <- blocks[[j]]
    if (length(b) == 1) return(1)
    diag(solve(S[b, b]))
  })

  list(outer_weights = weights, outer_loadings = loadings, cross_loadings = cross,
       paths = paths, r2 = r2, f2 = f2, vif_inner = vif_inner, vif_outer = vif_outer,
       total_effects = total, construct_cor = R, reliability = rel, htmt = htmt,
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

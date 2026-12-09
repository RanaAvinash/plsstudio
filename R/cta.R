#' Confirmatory tetrad analysis (CTA-PLS)
#'
#' Gudergan et al. (2008). For each construct with at least four
#' indicators, the non-redundant model-implied vanishing tetrads
#' (p(p-3)/2 of them) are tested with bootstrapping. A tetrad is
#' t = s(i,j)s(k,l) - s(i,k)s(j,l) on the indicator covariances. The
#' reflective (common factor) measurement model is rejected when any
#' tetrad's bias-corrected confidence interval, Bonferroni-adjusted for the
#' number of tetrads of the construct, excludes zero.
pl_cta <- function(spec, data, settings = pl_settings(), constructs = NULL, nboot = 5000L,
                   alpha = 0.05, seed = 123L, progress = NULL) {
  X <- prepare_data(spec, data, settings)
  nm <- spec_names(spec)
  ind_of <- function(k) spec$constructs[[match(k, nm)]]$indicators
  if (is.null(constructs)) constructs <- nm
  testable <- constructs[vapply(constructs, function(k) length(ind_of(k)) >= 4, TRUE)]
  skipped <- setdiff(constructs, testable)
  if (!length(testable)) stop("CTA needs at least one construct with four or more indicators.")
  td <- lapply(stats::setNames(testable, testable), function(k) nonredundant_tetrads(ind_of(k)))
  orig <- lapply(testable, function(k) tetrad_values(stats::cov(X[ind_of(k)]), td[[k]]))
  names(orig) <- testable
  n <- nrow(X)
  if (!is.null(seed)) set.seed(seed)
  B <- lapply(testable, function(k) matrix(NA_real_, nboot, nrow(td[[k]]))); names(B) <- testable
  for (b in seq_len(nboot)) {
    idx <- sample(n, n, replace = TRUE)
    for (k in testable) B[[k]][b, ] <- tetrad_values(stats::cov(X[idx, ind_of(k), drop = FALSE]), td[[k]])
    if (!is.null(progress) && b %% 100 == 0) progress(b / nboot)
  }
  details <- do.call(rbind, lapply(testable, function(k) {
    t0 <- orig[[k]]; m <- length(t0); a <- alpha / m
    ci <- t(vapply(seq_len(m), function(j) bc_interval(B[[k]][, j], t0[j], a / 2, 1 - a / 2), numeric(2)))
    sdv <- apply(B[[k]], 2, stats::sd)
    tv <- t0 / sdv
    data.frame(construct = k, tetrad = tetrad_labels(td[[k]]), original = t0, mean = colMeans(B[[k]]), sd = sdv,
               t = tv, p = 2 * stats::pt(-abs(tv), nboot - 1),
               lower_adj = ci[, 1], upper_adj = ci[, 2], excludes_zero = ci[, 1] > 0 | ci[, 2] < 0,
               row.names = NULL)
  }))
  summary <- do.call(rbind, lapply(testable, function(k) {
    d <- details[details$construct == k, ]
    data.frame(construct = k, mode = spec$constructs[[match(k, nm)]]$mode, indicators = length(ind_of(k)),
               tetrads = nrow(d), significant = sum(d$excludes_zero),
               conclusion = if (any(d$excludes_zero)) "Reflective rejected (consider a formative specification)"
                            else "Reflective not rejected")
  }))
  structure(list(summary = summary, details = details, skipped = skipped, nboot = nboot, alpha = alpha, seed = seed),
            class = "pl_cta")
}

# A non-redundant set of p(p-3)/2 tetrads: greedily keep tetrads whose
# gradients (w.r.t. the covariances, at a generic one-factor covariance
# matrix) are linearly independent of those already kept.
nonredundant_tetrads <- function(ind) {
  p <- length(ind)
  cmb <- utils::combn(p, 4)
  all <- do.call(rbind, lapply(seq_len(ncol(cmb)), function(c) {
    v <- cmb[, c]
    rbind(c(v[1], v[2], v[3], v[4], 1L), c(v[1], v[2], v[3], v[4], 2L), c(v[1], v[2], v[3], v[4], 3L))
  }))
  lam <- seq(0.55, 0.9, length.out = p) + (seq_len(p) %% 3) * 0.013
  S <- tcrossprod(lam); diag(S) <- 1
  pairs <- which(upper.tri(S), arr.ind = TRUE)
  pid <- function(a, b) which((pairs[, 1] == min(a, b)) & (pairs[, 2] == max(a, b)))
  grad <- function(r) {
    g <- numeric(nrow(pairs))
    i <- r[1]; j <- r[2]; k <- r[3]; l <- r[4]
    terms <- switch(r[5], list(c(i, j, k, l), c(i, k, j, l)), list(c(i, j, k, l), c(i, l, j, k)), list(c(i, k, j, l), c(i, l, j, k)))
    add <- function(q, sgn) { g[pid(q[1], q[2])] <<- g[pid(q[1], q[2])] + sgn * S[q[3], q[4]]
                              g[pid(q[3], q[4])] <<- g[pid(q[3], q[4])] + sgn * S[q[1], q[2]] }
    add(terms[[1]], 1); add(terms[[2]], -1)
    g
  }
  keep <- integer(); G <- NULL
  for (r in seq_len(nrow(all))) {
    G2 <- rbind(G, grad(all[r, ]))
    if (qr(G2, tol = 1e-8)$rank > length(keep)) { keep <- c(keep, r); G <- G2 }
    if (length(keep) == p * (p - 3) / 2) break
  }
  d <- as.data.frame(all[keep, , drop = FALSE]); names(d) <- c("i", "j", "k", "l", "type")
  d$i <- ind[d$i]; d$j <- ind[d$j]; d$k <- ind[d$k]; d$l <- ind[d$l]
  d
}

tetrad_values <- function(S, td) {
  vapply(seq_len(nrow(td)), function(r) {
    i <- td$i[r]; j <- td$j[r]; k <- td$k[r]; l <- td$l[r]
    switch(td$type[r], S[i, j] * S[k, l] - S[i, k] * S[j, l], S[i, j] * S[k, l] - S[i, l] * S[j, k],
           S[i, k] * S[j, l] - S[i, l] * S[j, k])
  }, 0)
}

tetrad_labels <- function(td) {
  s <- function(a, b) sprintf("s(%s,%s)", a, b)
  vapply(seq_len(nrow(td)), function(r) {
    i <- td$i[r]; j <- td$j[r]; k <- td$k[r]; l <- td$l[r]
    switch(td$type[r], paste0(s(i, j), s(k, l), " - ", s(i, k), s(j, l)), paste0(s(i, j), s(k, l), " - ", s(i, l), s(j, k)),
           paste0(s(i, k), s(j, l), " - ", s(i, l), s(j, k)))
  }, "")
}

# Bias-corrected percentile interval
bc_interval <- function(b, theta, lo, hi) {
  b <- b[is.finite(b)]
  z0 <- stats::qnorm(mean(b < theta) + 0.5 * mean(b == theta))
  if (!is.finite(z0)) return(stats::quantile(b, c(lo, hi), names = FALSE, type = 6))
  stats::quantile(b, stats::pnorm(2 * z0 + stats::qnorm(c(lo, hi))), names = FALSE, type = 6)
}

print.pl_cta <- function(x, ...) {
  cat(sprintf("<pl_cta> %d subsamples, alpha %g (Bonferroni-adjusted per construct)\n", x$nboot, x$alpha))
  print(x$summary, row.names = FALSE)
  invisible(x)
}

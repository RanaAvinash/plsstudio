#' Measurement invariance of composite models (MICOM)
#'
#' Henseler, Ringle and Sarstedt (2016), steps 2 and 3 (step 1, configural
#' invariance, holds by design when the same model, data treatment and
#' algorithm settings are used in every group).
#'
#' * Step 2, compositional invariance: c is the correlation between the
#'   composite scores computed on the pooled, standardised data with the
#'   weights of group 1 and with the weights of group 2. Invariance holds
#'   if c is not below the 5% quantile of its permutation distribution.
#' * Step 3, equal means and variances: the pooled-model composite scores
#'   are compared between groups (mean difference and log of the variance
#'   ratio); equality holds if the original difference lies inside the
#'   permutation interval.
#'
#' Runs the same permutations as `pl_mga()`; this wrapper skips the
#' group bootstraps.
pl_micom <- function(spec, data, settings = pl_settings(), group, levels = NULL, nperm = 1000L,
                     seed = 123L, alpha = 0.05, engine = "native", cores = 1L, progress = NULL) {
  m <- pl_mga(spec, data, settings, group, levels, nboot = 0, nperm = nperm, seed = seed, alpha = alpha,
              micom = TRUE, engine = engine, cores = cores, progress = progress)
  m$micom
}

micom_supported <- function(spec) !length(spec$interactions) && !length(spec$hocs)

micom_core <- function(spec, X, settings, engine, i1, i2, f1, f2, P, perm, labs, alpha) {
  if (!micom_supported(spec)) return(NULL)
  nm <- spec_names(spec)
  ind_of <- function(k) spec$constructs[[match(k, nm)]]$indicators
  pool <- c(i1, i2)
  Z <- scale(as.matrix(X[pool, unlist(lapply(nm, ind_of)), drop = FALSE]))
  wkey <- function(k) paste("weight", k, ind_of(k), sep = "|")
  cvals <- function(v1, v2) vapply(nm, function(k) {
    if (length(ind_of(k)) == 1) return(1)
    zk <- Z[, ind_of(k), drop = FALSE]
    stats::cor(zk %*% v1[wkey(k)], zk %*% v2[wkey(k)])[1, 1]
  }, 0)
  c0 <- cvals(flatten_estimates(f1), flatten_estimates(f2))
  odd <- P[seq(1, nrow(P), 2), , drop = FALSE]; even <- P[seq(2, nrow(P), 2), , drop = FALSE]
  ok <- stats::complete.cases(odd) & stats::complete.cases(even)
  C <- do.call(rbind, lapply(which(ok), function(r) cvals(odd[r, ], even[r, ])))
  q5 <- apply(C, 2, stats::quantile, 0.05, type = 6)
  step2 <- data.frame(comparison = paste(labs, collapse = " vs "), construct = nm, c = unname(c0),
                      q5 = unname(q5), p = unname(colMeans(C <= rep(c0, each = nrow(C)))),
                      invariant = unname(c0 >= q5),
                      row.names = NULL)
  # Step 3 on the pooled model's composite scores
  fp <- run_engine(spec, X[pool, , drop = FALSE], settings, engine)
  S <- fp$scores[, nm, drop = FALSE]
  n1 <- length(i1)
  stat <- function(a) {
    s1 <- S[a, , drop = FALSE]; s2 <- S[-a, , drop = FALSE]
    c(colMeans(s1) - colMeans(s2), log(apply(s1, 2, stats::var)) - log(apply(s2, 2, stats::var)))
  }
  o <- stat(seq_len(n1))
  R <- do.call(rbind, lapply(perm, function(pp) stat(match(pp[[1]], pool))))
  k <- length(nm)
  ptwo <- function(j) mean(R[, j] > abs(o[j])) + mean(R[, j] < -abs(o[j]))
  qs <- function(j, q) unname(stats::quantile(R[, j], q, type = 6))
  mk <- function(js) data.frame(diff = unname(o[js]), lower = vapply(js, qs, 0, alpha / 2),
                                upper = vapply(js, qs, 0, 1 - alpha / 2), p = vapply(js, ptwo, 0))
  mn <- mk(seq_len(k)); vr <- mk(k + seq_len(k))
  step3 <- data.frame(comparison = paste(labs, collapse = " vs "), construct = nm,
                      mean_diff = mn$diff, mean_lower = mn$lower, mean_upper = mn$upper, mean_p = mn$p,
                      mean_equal = mn$diff >= mn$lower & mn$diff <= mn$upper,
                      logvar_diff = vr$diff, var_lower = vr$lower, var_upper = vr$upper, var_p = vr$p,
                      var_equal = vr$diff >= vr$lower & vr$diff <= vr$upper, row.names = NULL)
  list(step2 = step2, step3 = step3)
}

#' Multigroup analysis (MGA)
#'
#' Estimates the model in each group of a grouping variable and compares
#' every pair of groups on path coefficients, total effects, outer weights,
#' outer loadings and R2 (and indirect effects when present):
#'
#' * PLS-MGA (Henseler et al. 2009): non-parametric, from the bootstrap
#'   distributions of both groups. `p_mga` is one-tailed for
#'   H1: group 1 > group 2; `p_mga_2` = 2 min(p, 1 - p).
#' * Parametric test (Keil et al. 2000; equal variances), using bootstrap
#'   standard errors, df = n1 + n2 - 2.
#' * Welch-Satterthwaite test (unequal variances), as in SmartPLS and cSEM.
#' * Permutation test (Chin and Dibbern 2010): group labels are permuted
#'   `nperm` times; p = (#|perm diff| >= |diff| + 1) / (nperm + 1).
#'
#' MICOM (Henseler et al. 2016) is run on the same permutations unless
#' `micom = FALSE`; see `pl_micom()`.
pl_mga <- function(spec, data, settings = pl_settings(), group, levels = NULL,
                   nboot = 1000L, nperm = 1000L, seed = 123L, alpha = 0.05,
                   micom = TRUE, engine = "native", cores = 1L, progress = NULL) {
  gd <- group_data(spec, data, settings, group, levels)
  X <- gd$X; g <- gd$g; levs <- gd$levels
  set0 <- settings; set0$missing_value <- NA
  prog <- function(f) if (!is.null(progress)) progress(f)
  n_steps <- length(levs) + choose(length(levs), 2)
  step <- 0
  # Group estimates and bootstraps
  fits <- list(); boots <- vector("list", length(levs))
  for (k in seq_along(levs)) {
    Xg <- X[g == levs[k], , drop = FALSE]
    if (nrow(Xg) < 10) stop("Group ", levs[k], " has fewer than 10 cases.")
    fits[[k]] <- pl_estimate(spec, Xg, set0, engine)
    boots[k] <- list(if (nboot > 0) pl_bootstrap(spec, Xg, set0, nboot = nboot, alpha = alpha, seed = seed + k,
                                              engine = engine, cores = cores,
                                              progress = function(f) prog((step + f) / n_steps)))
    step <- step + 1; prog(step / n_steps)
  }
  names(fits) <- names(boots) <- levs
  est <- boot_estimator(spec, set0, engine, length(flatten_estimates(fits[[1]])))
  comps <- list(); mic <- list()
  if (!is.null(seed)) set.seed(seed)
  for (pr in utils::combn(seq_along(levs), 2, simplify = FALSE)) {
    i1 <- which(g == levs[pr[1]]); i2 <- which(g == levs[pr[2]])
    pool <- c(i1, i2); n1 <- length(i1); n2 <- length(i2)
    perm <- if (nperm > 0) lapply(seq_len(nperm), function(r) { s <- sample(pool); list(s[seq_len(n1)], s[-seq_len(n1)]) })
    flat <- if (nperm > 0) unlist(perm, recursive = FALSE)
    P <- if (nperm > 0) map_estimates(X, est, flat, cores, function(f) prog((step + f) / n_steps))
    comps[[length(comps) + 1]] <- mga_compare(fits[[pr[1]]], fits[[pr[2]]], boots[[pr[1]]], boots[[pr[2]]],
                                              n1, n2, P, levs[pr])
    if (micom && nperm > 0) mic[[length(mic) + 1]] <- micom_core(spec, X, set0, engine, i1, i2, fits[[pr[1]]],
                                                                 fits[[pr[2]]], P, perm, levs[pr], alpha)
    step <- step + 1; prog(step / n_steps)
  }
  sizes <- data.frame(group = levs, n = as.vector(table(factor(g, levels = levs))))
  out <- list(group = group, levels = levs, sizes = sizes, fits = fits, boots = boots,
              comparisons = do.call(rbind, comps), nboot = nboot, nperm = nperm, seed = seed, alpha = alpha)
  if (length(mic)) out$micom <- list(step2 = do.call(rbind, lapply(mic, `[[`, "step2")),
                                     step3 = do.call(rbind, lapply(mic, `[[`, "step3")))
  structure(out, class = "pl_mga")
}

# Data and group labels, aligned after missing-value handling
group_data <- function(spec, data, settings, group, levels = NULL) {
  if (missing(group) || !group %in% names(data)) stop("Choose a grouping variable from the data.")
  data <- as.data.frame(data)
  gv <- data[[group]]
  if (!is.na(settings$missing_value)) gv[!is.na(gv) & gv == settings$missing_value] <- NA
  keep <- !is.na(gv)
  if (!is.null(levels)) keep <- keep & as.character(gv) %in% as.character(levels)
  d <- data[keep, , drop = FALSE]; gv <- as.character(gv[keep])
  # Missing values are treated within each group, as in a separate
  # estimation of each group (and as SEMinR does)
  parts <- lapply(unique(gv), function(l) {
    Xl <- prepare_data(spec, d[gv == l, , drop = FALSE], settings)
    list(X = Xl, g = rep(l, nrow(Xl)))
  })
  X <- do.call(rbind, lapply(parts, `[[`, "X")); g <- unlist(lapply(parts, `[[`, "g"))
  rownames(X) <- NULL
  levs <- if (is.null(levels)) sort(unique(g)) else as.character(levels)
  levs <- levs[levs %in% g]
  if (length(levs) < 2) stop("The grouping variable needs at least two groups with data.")
  list(X = X, g = g, levels = levs)
}

# Estimates for a list of row-index sets, in parallel when cores > 1
map_estimates <- function(X, est, idx, cores = 1L, progress = NULL) {
  cl <- NULL
  if (cores > 1) {
    cl <- parallel::makePSOCKcluster(cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, function(X, est) {
      suppressMessages(loadNamespace("pathlab"))
      assign(".pl_boot_X", X, envir = globalenv()); assign(".pl_boot_est", est, envir = globalenv()); NULL
    }, X, est)
  }
  chunks <- split(seq_along(idx), ceiling(seq_along(idx) / max(1, ceiling(length(idx) / 20))))
  out <- list()
  for (k in seq_along(chunks)) {
    ids <- idx[chunks[[k]]]
    out[[k]] <- if (is.null(cl)) lapply(ids, function(i) est(X[i, , drop = FALSE])) else parallel::parLapply(cl, ids, boot_worker)
    if (!is.null(progress)) progress(k / length(chunks))
  }
  do.call(rbind, unlist(out, recursive = FALSE))
}

mga_compare <- function(f1, f2, b1, b2, n1, n2, P, labs) {
  o1 <- flatten_estimates(f1); o2 <- flatten_estimates(f2)
  keys <- intersect(names(o1), names(o2))
  keys <- keys[!startsWith(keys, "htmt|")]
  d <- o1[keys] - o2[keys]
  key <- do.call(rbind, lapply(strsplit(paste0(keys, "|"), "|", fixed = TRUE), function(k) c(k, "", "")[1:3]))
  out <- data.frame(comparison = paste(labs, collapse = " vs "), type = key[, 1], from = key[, 2], to = key[, 3],
                    group1 = unname(o1[keys]), group2 = unname(o2[keys]), difference = unname(d),
                    stringsAsFactors = FALSE)
  if (!is.null(b1) && !is.null(b2)) {
    B1 <- b1$draws[, keys, drop = FALSE]; B2 <- b2$draws[, keys, drop = FALSE]
    J <- min(nrow(B1), nrow(B2)); B1 <- B1[seq_len(J), , drop = FALSE]; B2 <- B2[seq_len(J), , drop = FALSE]
    out$p_mga <- vapply(seq_along(keys), function(j) henseler_p(B1[, j], B2[, j]), 0)
    out$p_mga_2 <- pmin(1, 2 * pmin(out$p_mga, 1 - out$p_mga))
    s1 <- apply(B1, 2, stats::sd); s2 <- apply(B2, 2, stats::sd)
    se_k <- sqrt((n1 - 1)^2 / (n1 + n2 - 2) * s1^2 + (n2 - 1)^2 / (n1 + n2 - 2) * s2^2) * sqrt(1 / n1 + 1 / n2)
    out$t_parametric <- unname(d / se_k)
    out$p_parametric <- 2 * stats::pt(-abs(out$t_parametric), n1 + n2 - 2)
    v <- (n1 - 1) / n1 * s1^2 + (n2 - 1) / n2 * s2^2
    out$t_welch <- unname(d / sqrt(v))
    out$df_welch <- unname(round(v^2 / ((n1 - 1) / n1^2 * s1^4 + (n2 - 1) / n2^2 * s2^4) - 2))
    out$p_welch <- 2 * stats::pt(-abs(out$t_welch), out$df_welch)
  }
  if (!is.null(P)) {
    D <- P[seq(1, nrow(P), 2), keys, drop = FALSE] - P[seq(2, nrow(P), 2), keys, drop = FALSE]
    ok <- stats::complete.cases(D); D <- D[ok, , drop = FALSE]
    out$perm_mean <- unname(colMeans(D))
    out$perm_lower <- unname(apply(D, 2, stats::quantile, 0.025, type = 6))
    out$perm_upper <- unname(apply(D, 2, stats::quantile, 0.975, type = 6))
    out$p_permutation <- unname((colSums(abs(D) >= rep(abs(d), each = nrow(D))) + 1) / (nrow(D) + 1))
  }
  out
}

# Henseler's PLS-MGA p value (as in SEMinR): 1 - share of pairs with
# 2*mean1 - b1 - 2*mean2 + b2 > 0, over all pairs of bootstrap draws
henseler_p <- function(b1, b2) {
  a <- 2 * mean(b1) - b1 - 2 * mean(b2)
  s <- sort(b2)
  cnt <- sum(length(s) - findInterval(-a, s))  # pairs with b2 > -a
  1 - cnt / (length(a) * length(s))
}

print.pl_mga <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_mga> %s: %s\n", x$group, paste(sprintf("%s (n = %d)", x$sizes$group, x$sizes$n), collapse = ", ")))
  p <- x$comparisons[x$comparisons$type == "path", ]
  cols <- intersect(c("comparison", "from", "to", "group1", "group2", "difference", "p_mga", "p_parametric", "p_welch", "p_permutation"), names(p))
  p <- p[cols]; num <- vapply(p, is.numeric, TRUE); p[num] <- lapply(p[num], round, digits)
  print(p, row.names = FALSE)
  if (!is.null(x$micom)) { cat("\nMICOM step 2:\n"); print(x$micom$step2, digits = digits, row.names = FALSE) }
  invisible(x)
}

#' Bootstrap a PLS path model
#'
#' Resamples cases with replacement, re-estimates the model and reports the
#' original estimate, bootstrap mean and standard deviation, t value,
#' two-tailed p value and a confidence interval for paths, total effects,
#' outer weights, outer loadings, R2 and HTMT.
#'
#' SmartPLS-style options: number of subsamples, fixed seed, percentile or
#' bias-corrected and accelerated (BCa) intervals, significance level.
#' The native engine is used for the resamples by default because it is
#' the fastest; all engines give identical point estimates. For models
#' without interaction terms or higher-order constructs the native engine
#' works on each resample's correlation matrix (about 15 times faster, same
#' results); set `options(pathlab.boot_fast = FALSE)` to turn this off.

pl_bootstrap <- function(spec, data, settings = pl_settings(), nboot = 5000L,
                         ci = c("percentile", "bca"), alpha = 0.05, seed = 123L,
                         engine = "native", cores = 1L, progress = NULL) {
  ci <- match.arg(ci)
  X <- prepare_data(spec, data, settings)
  set_nomiss <- settings; set_nomiss$missing_value <- NA
  orig_res <- pl_estimate(spec, X, set_nomiss, engine)
  orig <- flatten_estimates(orig_res)
  n <- nrow(X)
  if (!is.null(seed)) set.seed(seed)
  idx <- lapply(seq_len(nboot), function(i) sample.int(n, n, replace = TRUE))
  # Models the native engine handles in correlation form (no interaction
  # terms or higher-order constructs) use the fast estimator; it gives the
  # same numbers as re-running pl_estimate() on each resample.
  est <- if (boot_fast_ok(spec, set_nomiss, engine)) boot_fast_estimator(spec, set_nomiss, orig)
  fast <- !is.null(est)
  # A fast resample takes about 2 ms, so starting workers only pays off
  # for large runs; this does not change the results.
  if (fast) { X <- as.matrix(X); cores <- min(cores, ceiling(nboot / 1000)) } else est <- boot_estimator(spec, set_nomiss, engine, length(orig))
  # Socket workers rather than forks: forking a running Shiny server can hang.
  # Resample indices are drawn up front, so results do not depend on `cores`.
  cl <- NULL
  if (cores > 1) {
    cl <- parallel::makePSOCKcluster(cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, function(X, est) {
      suppressMessages(loadNamespace("pathlab"))
      assign(".pl_boot_X", X, envir = globalenv()); assign(".pl_boot_est", est, envir = globalenv()); NULL
    }, X, est)
  }
  chunks <- split(seq_len(nboot), ceiling(seq_len(nboot) / max(1, ceiling(nboot / 20))))
  draws <- list()
  for (k in seq_along(chunks)) {
    ids <- idx[chunks[[k]]]
    draws[[k]] <- if (is.null(cl)) lapply(ids, function(i) est(X[i, , drop = FALSE]))
      else parallel::parLapply(cl, ids, boot_worker)
    if (!is.null(progress)) progress(k / length(chunks))
  }
  B <- do.call(rbind, unlist(draws, recursive = FALSE))
  colnames(B) <- names(orig)
  ok <- stats::complete.cases(B)
  B <- B[ok, , drop = FALSE]

  lo <- alpha / 2; hi <- 1 - alpha / 2
  ci_tab <- if (ci == "percentile") {
    t(apply(B, 2, stats::quantile, probs = c(lo, hi), names = FALSE, type = 6))
  } else {
    jack <- do.call(rbind, lapply(seq_len(n), function(i) est(X[-i, , drop = FALSE])))
    t(vapply(seq_along(orig), function(k) bca_interval(B[, k], orig[k], jack[, k], lo, hi), numeric(2)))
  }
  sd <- apply(B, 2, stats::sd)
  tval <- ifelse(sd > 0, orig / sd, NA_real_)
  key <- do.call(rbind, lapply(strsplit(paste0(names(orig), "|"), "|", fixed = TRUE),
                               function(k) c(k, "", "")[1:3]))
  out <- data.frame(type = key[, 1], from = key[, 2], to = key[, 3],
                    original = unname(orig), mean = colMeans(B), sd = sd,
                    t = tval, p = 2 * stats::pt(abs(tval), df = nrow(B) - 1, lower.tail = FALSE),
                    lower = ci_tab[, 1], upper = ci_tab[, 2],
                    row.names = NULL, stringsAsFactors = FALSE)
  structure(list(table = out, draws = B, nboot = nboot, valid = sum(ok), ci = ci,
                 alpha = alpha, seed = seed, estimate = orig_res, fast = fast),
            class = "pl_boot")
}

# Runs on a worker; defined at top level so no local data is serialised with it
boot_worker <- function(i) {
  g <- globalenv()
  get(".pl_boot_est", envir = g)(get(".pl_boot_X", envir = g)[i, , drop = FALSE])
}

# A small closure (spec, settings, engine only) that is cheap to send to workers
boot_estimator <- function(spec, settings, engine, len) {
  force(spec); force(settings); force(engine); force(len)
  function(d) tryCatch({
    flatten_estimates(fit_core(spec, d, settings, engine, light = TRUE)$res)
  }, error = function(e) rep(NA_real_, len))
}

bca_interval <- function(b, theta, jack, lo, hi) {
  b <- b[is.finite(b)]; jack <- jack[is.finite(jack)]
  if (length(unique(b)) < 2) return(c(theta, theta))
  z0 <- stats::qnorm(mean(b < theta) + 0.5 * mean(b == theta))
  jm <- mean(jack) - jack
  a <- sum(jm^3) / (6 * sum(jm^2)^1.5)
  if (!is.finite(a)) a <- 0
  adj <- function(p) { z <- stats::qnorm(p); stats::pnorm(z0 + (z0 + z) / (1 - a * (z0 + z))) }
  stats::quantile(b, probs = c(adj(lo), adj(hi)), names = FALSE, type = 6)
}

# One named vector of the statistics that are bootstrapped
flatten_estimates <- function(res) {
  v <- c(
    stats::setNames(res$paths$coef, paste("path", res$paths$from, res$paths$to, sep = "|")),
    stats::setNames(res$outer_weights$value, paste("weight", res$outer_weights$construct, res$outer_weights$indicator, sep = "|")),
    stats::setNames(res$outer_loadings$value, paste("loading", res$outer_loadings$construct, res$outer_loadings$indicator, sep = "|")),
    stats::setNames(res$r2$r2, paste("r2", "", res$r2$construct, sep = "|")),
    stats::setNames(res$indirect$effect, paste("indirect", res$indirect$path, "", sep = "|")),
    stats::setNames(res$total_indirect$effect, paste("total_indirect", res$total_indirect$from, res$total_indirect$to, sep = "|")))
  te <- res$total_effects
  nz <- which(abs(te) > 0, arr.ind = TRUE)
  v <- c(v, stats::setNames(te[nz], paste("total", rownames(te)[nz[, 1]], colnames(te)[nz[, 2]], sep = "|")))
  h <- res$htmt
  if (length(h)) {
    ut <- which(upper.tri(h), arr.ind = TRUE)
    v <- c(v, stats::setNames(h[ut], paste("htmt", rownames(h)[ut[, 1]], colnames(h)[ut[, 2]], sep = "|")))
  }
  v
}

print.pl_boot <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_boot> %d of %d subsamples valid, %s %g%% intervals, seed %s\n",
              x$valid, x$nboot, x$ci, 100 * (1 - x$alpha), format(x$seed)))
  p <- x$table[x$table$type == "path", ]
  num <- vapply(p, is.numeric, TRUE); p[num] <- lapply(p[num], round, digits)
  print(p, row.names = FALSE)
  invisible(x)
}

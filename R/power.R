#' Statistical power and minimum sample size
#'
#' Two complementary approaches for PLS path models:
#'
#' * F tests of each structural equation (Cohen, 1988; as in G*Power's
#'   "linear multiple regression: fixed model" tests). For an equation with
#'   u predictors and effect size f2, power at sample size N is
#'   P(F(u, N - u - 1, lambda) > F crit) with lambda = f2 * N. Reported for
#'   the model's own R2 (f2 = R2 / (1 - R2)), for each predictor's f2
#'   (R2 increase, u = 1), and the minimum N for Cohen's small (0.02),
#'   medium (0.15) and large (0.35) effects.
#' * The inverse square root method (Kock and Hadaya, 2018): the minimum N
#'   for a path coefficient beta is ((z(1 - alpha) + z(power)) / |beta|)^2
#'   (one-tailed; 2.486 for 5% and 80% power), and the power at N is
#'   Phi(|beta| sqrt(N) - z(1 - alpha)). `pmin` is the smallest path that
#'   should be detected (default: the smallest path in the model of at
#'   least 0.1, the usual relevance threshold).
#'
#' With `data`, effects come from the estimated model and N defaults to the
#' sample size; without it, only the benchmark sample sizes are given.
pl_power <- function(spec, data = NULL, settings = pl_settings(), n = NULL, alpha = 0.05, power = 0.8,
                     f2 = c(small = 0.02, medium = 0.15, large = 0.35), pmin = NULL,
                     tails = c("one", "two"), engine = "native") {
  tails <- match.arg(tails)
  if (alpha <= 0 || alpha >= 0.5) stop("alpha must be between 0 and 0.5.")
  if (power <= 0 || power >= 1) stop("power must be between 0 and 1.")
  E <- spec_edges(spec)
  fit <- if (!is.null(data)) pl_estimate(spec, data, settings, engine = engine)
  if (is.null(n) && !is.null(fit)) n <- fit$n
  endo <- unique(E$to)
  eq <- do.call(rbind, lapply(endo, function(t) {
    u <- sum(E$to == t)
    r <- data.frame(construct = t, predictors = u)
    for (k in names(f2)) r[[paste0("n_", k)]] <- power_n_required(f2[[k]], u, alpha, power)
    if (!is.null(fit)) {
      r2 <- fit$r2$r2[fit$r2$construct == t]
      fm <- r2 / (1 - r2)
      r$r2 <- r2; r$f2 <- fm
      r$n_required <- power_n_required(fm, u, alpha, power)
      if (!is.null(n)) r$power <- power_f_test(fm, u, n, alpha)
    }
    r
  }))
  paths <- NULL
  zsum <- stats::qnorm(1 - alpha / if (tails == "two") 2 else 1) + stats::qnorm(power)
  if (!is.null(fit)) {
    P <- fit$paths
    P <- P[P$to %in% endo, c("from", "to", "coef")]
    fp <- fit$f2
    P$f2 <- vapply(seq_len(nrow(P)), function(i) {
      v <- fp$f2[fp$from == P$from[i] & fp$to == P$to[i]]
      if (length(v)) v[1] else NA_real_
    }, 0)
    u_of <- table(E$to)
    P$n_required_f2 <- vapply(seq_len(nrow(P)), function(i) power_n_required(P$f2[i], 1, alpha, power,
                                                                              extra = u_of[[P$to[i]]] - 1), 0)
    P$n_required_isr <- ceiling((zsum / abs(P$coef))^2)
    if (!is.null(n)) {
      P$power_f2 <- vapply(seq_len(nrow(P)), function(i)
        if (is.na(P$f2[i])) NA_real_ else power_f_test(P$f2[i], 1, n, alpha, df2 = n - u_of[[P$to[i]]] - 1), 0)
      P$power_isr <- stats::pnorm(abs(P$coef) * sqrt(n) - stats::qnorm(1 - alpha / if (tails == "two") 2 else 1))
    }
    rownames(P) <- NULL
    paths <- P
  }
  if (is.null(pmin) && !is.null(paths)) {
    big <- abs(paths$coef)[abs(paths$coef) >= 0.1]
    pmin <- if (length(big)) min(big) else NULL
  }
  isr <- if (!is.null(pmin)) data.frame(pmin = pmin, z_sum = zsum, n_min = ceiling((zsum / abs(pmin))^2),
                                        power_at_n = if (!is.null(n)) stats::pnorm(abs(pmin) * sqrt(n) - (zsum - stats::qnorm(power))) else NA_real_)
  structure(list(equations = eq, paths = paths, isr = isr, n = n, alpha = alpha, power = power, f2 = f2,
                 tails = tails),
            class = "pl_power")
}

# Power of the F test with u numerator df at sample size n (lambda = f2 * n)
power_f_test <- function(f2, u, n, alpha, df2 = n - u - 1) {
  if (df2 < 1) return(NA_real_)
  fc <- stats::qf(1 - alpha, u, df2)
  stats::pf(fc, u, df2, ncp = f2 * n, lower.tail = FALSE)
}

# Smallest n with power >= target; for an R2-increase test of one predictor
# in an equation with u predictors pass u = 1 and `extra` = u - 1
power_n_required <- function(f2, u, alpha, power, extra = 0) {
  if (is.na(f2) || f2 <= 0) return(NA_real_)
  pw <- function(n) power_f_test(f2, u, n, alpha, df2 = n - u - extra - 1)
  lo <- u + extra + 2
  if (isTRUE(pw(lo) >= power)) return(lo)
  hi <- lo
  while (!isTRUE(pw(hi) >= power)) { lo <- hi; hi <- hi * 2; if (hi > 1e8) return(NA_real_) }
  while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (isTRUE(pw(mid) >= power)) hi <- mid else lo <- mid }
  hi
}

print.pl_power <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_power> alpha %.3g, target power %.2f%s\n", x$alpha, x$power,
              if (!is.null(x$n)) sprintf(", N = %d", x$n) else ""))
  print(x$equations, digits = digits, row.names = FALSE)
  if (!is.null(x$isr)) cat(sprintf("Inverse square root method: N >= %d for |beta| = %.3f\n", x$isr$n_min, x$isr$pmin))
  invisible(x)
}

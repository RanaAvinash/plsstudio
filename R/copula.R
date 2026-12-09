#' Endogeneity assessment with Gaussian copulas
#'
#' Park and Gupta (2012); Hult et al. (2018); Becker, Proksch and Ringle
#' (2022). For each endogenous construct, its regression on its predictors
#' (on the PLS construct scores) is re-estimated with Gaussian copula terms
#' c(x) = qnorm(H(x)), where H is the empirical CDF scaled by n/(n+1), for
#' every combination of predictors (all combinations up to four predictors;
#' otherwise each one and all together). A significant copula term
#' indicates endogeneity of that predictor. Significance comes from
#' bootstrapping, recomputing the copula terms in every subsample.
#' Copulas need non-normal predictors, so each predictor's normality is
#' tested (Shapiro-Wilk and Cramer-von Mises).
pl_copula <- function(spec, data, settings = pl_settings(), nboot = 1000L, alpha = 0.05, seed = 123L,
                      engine = "native", progress = NULL) {
  seg_check(spec, settings)
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA
  S <- run_engine(spec, X, set0, engine)$scores
  E <- spec_edges(spec)
  endo <- unique(E$to)
  normality <- do.call(rbind, lapply(unique(E$from), function(k) {
    x <- S[, k]
    data.frame(construct = k, shapiro_wilk_p = if (length(x) <= 5000) stats::shapiro.test(x)$p.value else NA_real_,
               cramer_von_mises_p = cvm_p(x), skewness = mean(((x - mean(x)) / stats::sd(x))^3))
  }))
  n <- nrow(S)
  if (!is.null(seed)) set.seed(seed)
  idx <- lapply(seq_len(nboot), function(i) sample.int(n, n, replace = TRUE))
  out <- list(); step <- 0
  for (t in endo) {
    P <- E$from[E$to == t]
    combos <- if (length(P) <= 4) unlist(lapply(seq_along(P), function(m) utils::combn(P, m, simplify = FALSE)), recursive = FALSE)
              else c(as.list(P), list(P))
    for (cs in combos) {
      fitc <- function(rows) copula_regression(S[rows, t], S[rows, P, drop = FALSE], cs)
      b0 <- fitc(seq_len(n))
      B <- do.call(rbind, lapply(idx, fitc))
      sdv <- apply(B, 2, stats::sd)
      tv <- b0 / sdv
      out[[length(out) + 1]] <- data.frame(
        construct = t, model = paste("Copula:", paste(cs, collapse = ", ")), term = names(b0),
        coef = unname(b0), sd = unname(sdv), t = unname(tv), p = unname(2 * stats::pt(-abs(tv), nboot - 1)),
        lower = unname(apply(B, 2, stats::quantile, alpha / 2, type = 6)),
        upper = unname(apply(B, 2, stats::quantile, 1 - alpha / 2, type = 6)), row.names = NULL)
    }
    step <- step + 1
    if (!is.null(progress)) progress(step / length(endo))
  }
  res <- do.call(rbind, out)
  structure(list(results = res, normality = normality, nboot = nboot, alpha = alpha, seed = seed),
            class = "pl_copula")
}

# OLS of y on X plus Gaussian copula terms for the columns `cop`
copula_regression <- function(y, X, cop) {
  n <- length(y)
  C <- vapply(cop, function(k) stats::qnorm(rank(X[, k], ties.method = "max") / (n + 1)), numeric(n))
  colnames(C) <- paste0("c(", cop, ")")
  Z <- cbind(`(Intercept)` = 1, X, C)
  b <- qr.coef(qr(Z), y)
  b[-1]
}

# Cramer-von Mises normality test (composite; Stephens' approximation)
cvm_p <- function(x) {
  n <- length(x); x <- sort(x)
  p <- stats::pnorm((x - mean(x)) / stats::sd(x))
  W <- 1 / (12 * n) + sum((p - (2 * seq_len(n) - 1) / (2 * n))^2)
  WW <- (1 + 0.5 / n) * W
  if (WW < 0.0275) 1 - exp(-13.953 + 775.5 * WW - 12542.61 * WW^2)
  else if (WW < 0.051) 1 - exp(-5.903 + 179.546 * WW - 1515.29 * WW^2)
  else if (WW < 0.092) exp(0.886 - 31.62 * WW + 10.897 * WW^2)
  else if (WW < 1.1) exp(1.111 - 34.242 * WW + 12.832 * WW^2)
  else 7.37e-10
}

print.pl_copula <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_copula> %d subsamples\n", x$nboot))
  r <- x$results[startsWith(x$results$term, "c("), ]
  print(r[c("construct", "model", "term", "coef", "p")], digits = digits, row.names = FALSE)
  invisible(x)
}

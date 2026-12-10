#' Data diagnostics: normality and outliers
#'
#' For the indicators of the model (after the missing-value treatment in
#' `settings`):
#'
#' * `univariate`: skewness, excess kurtosis and the Shapiro-Wilk test of
#'   each indicator (skewness and kurtosis as in the data view);
#' * `mardia`: Mardia's multivariate skewness and kurtosis tests (as
#'   `psych::mardia`, including the small-sample skewness correction);
#' * `outliers`: each case's squared Mahalanobis distance from the
#'   centroid with its chi-square p value (df = number of indicators);
#'   cases with p < `outlier_p` (default 0.001, Tabachnick and Fidell) are
#'   flagged.
#'
#' Non-normal data favour PLS-SEM, robust CB-SEM estimators (MLM, MLR) or
#' bootstrapping; flagged cases deserve a look before they are removed.
pl_diagnostics <- function(spec, data, settings = pl_settings(), outlier_p = 0.001) {
  X <- prepare_data(spec, data, settings)
  ind <- unique(unlist(lapply(spec$constructs, `[[`, "indicators")))
  M <- as.matrix(X[ind])
  n <- nrow(M); p <- ncol(M)
  uni <- do.call(rbind, lapply(ind, function(v) {
    x <- M[, v]; z <- (x - mean(x)) / stats::sd(x)
    sw <- if (n >= 3 && n <= 5000 && stats::sd(x) > 0) stats::shapiro.test(x) else NULL
    data.frame(indicator = v, skewness = mean(z^3), excess_kurtosis = mean(z^4) - 3,
               shapiro_wilk_w = if (is.null(sw)) NA_real_ else unname(sw$statistic),
               shapiro_wilk_p = if (is.null(sw)) NA_real_ else sw$p.value)
  }))
  Xc <- scale(M, scale = FALSE)
  Si <- tryCatch(solve(stats::cov(M)), error = function(e) NULL)
  mardia <- NULL; out <- NULL
  if (!is.null(Si)) {
    # D = Xc Si Xc' is n x n: summed in blocks of rows so large samples fit in memory
    A <- Xc %*% Si
    d2 <- rowSums(A * Xc)
    b1p <- 0
    for (blk in split(seq_len(n), ceiling(seq_len(n) / 1000))) b1p <- b1p + sum((A[blk, , drop = FALSE] %*% t(Xc))^3)
    b1p <- b1p / n^2; b2p <- sum(d2^2) / n
    df <- p * (p + 1) * (p + 2) / 6
    k <- (p + 1) * (n + 1) * (n + 3) / (n * ((n + 1) * (p + 1) - 6))
    skew <- n * b1p / 6; small <- n * k * b1p / 6
    kurt <- (b2p - p * (p + 2)) * sqrt(n / (8 * p * (p + 2)))
    mardia <- data.frame(test = c("Multivariate skewness", "Multivariate skewness (small sample)", "Multivariate kurtosis"),
                         coefficient = c(b1p, b1p, b2p), statistic = c(skew, small, kurt),
                         df = c(df, df, NA), p = c(stats::pchisq(skew, df, lower.tail = FALSE),
                                                   stats::pchisq(small, df, lower.tail = FALSE),
                                                   2 * stats::pnorm(-abs(kurt))))
    out <- data.frame(case = seq_len(n), row = rownames(X), mahalanobis_d2 = d2,
                      p = stats::pchisq(d2, p, lower.tail = FALSE), stringsAsFactors = FALSE)
    out$outlier <- out$p < outlier_p
    out <- out[order(-out$mahalanobis_d2), ]
    rownames(out) <- NULL
  }
  structure(list(univariate = uni, mardia = mardia, outliers = out, n = n, p = p, outlier_p = outlier_p,
                 n_outliers = if (is.null(out)) NA else sum(out$outlier)), class = "pl_diagnostics")
}

print.pl_diagnostics <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_diagnostics> %d cases, %d indicators, %s outliers (p < %g)\n", x$n, x$p,
              format(x$n_outliers), x$outlier_p))
  if (!is.null(x$mardia)) print(x$mardia, digits = digits, row.names = FALSE)
  invisible(x)
}

# Checks of a lavaan solution: inadmissible estimates and residuals
cbsem_diagnostics <- function(fit, spec, top = 20) {
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)
  var_rows <- pe[pe$op == "~~" & pe$lhs == pe$rhs, ]
  neg <- var_rows[var_rows$est < 0, ]
  std_ld <- pe[pe$op == "=~" & abs(pe$std.all) > 1, ]
  # theta may be singular on purpose: single indicators get a zero error variance
  pd <- function(what, tol = 0) tryCatch({
    m <- lavaan::lavInspect(fit, what)
    if (is.list(m)) m <- m[[1]]
    all(eigen(m, symmetric = TRUE, only.values = TRUE)$values > -tol)
  }, error = function(e) NA)
  checks <- data.frame(
    check = c("Converged", "Negative variances (Heywood cases)", "Standardised loadings above 1",
              "Latent covariance matrix positive definite", "Residual covariance matrix (theta) positive semi-definite",
              "Model-implied covariance matrix positive definite"),
    result = c(if (lavaan::lavInspect(fit, "converged")) "yes" else "no",
               if (nrow(neg)) "found" else "none", if (nrow(std_ld)) "found" else "none",
               c("no", "yes")[1 + pd("cov.lv")], c("no", "yes")[1 + pd("theta", 1e-10)], c("no", "yes")[1 + pd("implied")[1]]),
    detail = c(sprintf("%d iterations", lavaan::lavInspect(fit, "iterations")),
               if (nrow(neg)) paste(neg$lhs, collapse = ", ") else "",
               if (nrow(std_ld)) paste0(std_ld$lhs, " -> ", std_ld$rhs, collapse = ", ") else "", "", "", ""),
    stringsAsFactors = FALSE)
  checks$result[is.na(checks$result)] <- "not available"
  ok <- c(TRUE, !nrow(neg), !nrow(std_ld), checks$result[4:6] != "no")
  checks$status <- ifelse(ok, "ok", "problem")
  rs <- tryCatch(lavaan::lavResiduals(fit, type = "cor.bentler", se = TRUE, zstat = TRUE, summary = TRUE),
                 error = function(e) NULL)
  resid <- NULL; resid_sum <- NULL; resid_cor <- NULL
  if (!is.null(rs)) {
    R <- rs$cov; Z <- rs$cov.z
    resid_cor <- R
    lt <- which(lower.tri(R), arr.ind = TRUE)
    resid <- data.frame(indicator_1 = rownames(R)[lt[, 1]], indicator_2 = colnames(R)[lt[, 2]],
                        residual_correlation = R[lt], z = if (!is.null(Z)) Z[lt] else NA_real_)
    resid <- resid[order(-abs(if (!is.null(Z)) resid$z else resid$residual_correlation)), ]
    resid$large <- abs(resid$z) > 2.58
    resid <- utils::head(resid, top); rownames(resid) <- NULL
    s <- rs$summary
    if (!is.null(s)) resid_sum <- data.frame(measure = rownames(s), value = s[, 1], row.names = NULL)
  }
  list(checks = checks, residuals = resid, residual_summary = resid_sum, residual_cor = resid_cor)
}

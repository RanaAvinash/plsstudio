#' Model fit for PLS-SEM
#'
#' SmartPLS-style fit measures for the saturated model (all constructs
#' correlate freely) and the estimated model (construct correlations implied
#' by the structural model): SRMR, d_ULS, d_G, chi-square and NFI, plus
#' rms_theta. The model-implied indicator correlation matrix treats mode A
#' blocks as common factors (indicators of one construct correlate through
#' their loadings) and mode B blocks as composites (their correlations are
#' left as observed), as SmartPLS does for models that mix both. The same
#' definitions as cSEM's `assess()` are used, except that d_G uses natural
#' logarithms (cSEM uses base 10).
#'
#' `pl_estimate()` adds these as `model_fit`; `pl_fit_bootstrap()` adds the
#' 95% and 99% quantiles (HI95, HI99) of SRMR, d_ULS and d_G from a
#' Bollen-Stine bootstrap, as SmartPLS reports them.

# S: indicator correlations; L: p x J loadings (zero outside a block);
# R: construct correlations; B: J x J paths (from in rows, to in columns)
model_implied <- function(S, L, R, B, modes, blocks, saturated) {
  nm <- colnames(L)
  P <- if (saturated || all(B == 0)) R else {
    endo <- nm[colSums(B != 0) > 0]; exo <- setdiff(nm, endo)
    Bn <- t(B[endo, endo, drop = FALSE])            # endo <- endo
    G <- t(B[exo, endo, drop = FALSE])              # endo <- exo
    Phi <- R[exo, exo, drop = FALSE]
    I <- diag(length(endo))
    r2 <- vapply(endo, function(t) sum(B[, t] * R[, t]), 0)
    Psi <- diag(1 - r2, length(endo))
    inv <- solve(I - Bn)
    C_xe <- Phi %*% t(G) %*% t(inv)
    C_ee <- inv %*% (G %*% Phi %*% t(G) + Psi) %*% t(inv)
    diag(C_ee) <- 1
    P <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
    P[exo, exo] <- Phi; P[exo, endo] <- C_xe; P[endo, exo] <- t(C_xe); P[endo, endo] <- C_ee
    P
  }
  Sig <- L %*% P %*% t(L)
  diag(Sig) <- 1
  for (j in nm) if (modes[[j]] == "B") { b <- blocks[[j]]; Sig[b, b] <- S[b, b] }
  dimnames(Sig) <- dimnames(S)
  Sig
}

fit_discrepancy <- function(S, Sig, n) {
  lt <- lower.tri(S, diag = TRUE)
  out <- c(srmr = sqrt(mean(((S - Sig)[lt])^2)), d_uls = 0.5 * sum((S - Sig)^2),
           d_g = NA_real_, chi_square = NA_real_)
  ok <- tryCatch({
    M <- solve(Sig, S)                               # Sigma^-1 S has the eigenvalues of S^-1 Sigma inverted
    ev <- Re(eigen(M, only.values = TRUE)$values)
    if (all(ev > 0)) {
      out["d_g"] <- 0.5 * sum(log(ev)^2)
      out["chi_square"] <- (n - 1) * (sum(ev) - sum(log(ev)) - nrow(S))
    }
    TRUE
  }, error = function(e) FALSE)
  out
}

model_fit_measures <- function(S, L, R, B, modes, blocks, n, W) {
  nm <- colnames(L)
  f0 <- tryCatch(-as.numeric(determinant(S, logarithm = TRUE)$modulus), error = function(e) NA_real_)
  one <- function(sat) {
    Sig <- model_implied(S, L, R, B, modes, blocks, sat)
    d <- fit_discrepancy(S, Sig, n)
    c(d, nfi = unname(1 - (d["chi_square"] / (n - 1)) / f0))
  }
  sat <- one(TRUE); est <- one(FALSE)
  # rms_theta: outer residual correlations, without the within-block
  # residuals of composites (mode B), as in Lohmoeller (1989) and cSEM
  C <- S %*% W                                     # indicator-construct correlations
  Th <- S - C %*% t(L) - L %*% t(C) + L %*% R %*% t(L)
  for (j in nm) if (modes[[j]] == "B") { b <- blocks[[j]]; Th[b, b] <- NA }
  rms_theta <- sqrt(mean(Th[lower.tri(Th)]^2, na.rm = TRUE))
  data.frame(measure = c("SRMR", "d_ULS", "d_G", "Chi-square", "NFI"),
             saturated = unname(sat[c("srmr", "d_uls", "d_g", "chi_square", "nfi")]),
             estimated = unname(est[c("srmr", "d_uls", "d_g", "chi_square", "nfi")]),
             stringsAsFactors = FALSE) |>
    rbind(data.frame(measure = "rms_theta", saturated = rms_theta, estimated = NA_real_))
}

# Fit from a fitted model's pieces (used by pl_assess)
assess_model_fit <- function(spec, S, loadings, weights, R, paths, n) {
  nm <- spec_names(spec)
  blocks <- lapply(spec$constructs, `[[`, "indicators"); names(blocks) <- nm
  modes <- vapply(spec$constructs, `[[`, "", "mode"); names(modes) <- nm
  ind <- unlist(blocks, use.names = FALSE)
  if (anyDuplicated(ind)) return(NULL)   # repeated indicators: S is singular
  L <- matrix(0, length(ind), length(nm), dimnames = list(ind, nm))
  L[cbind(loadings$indicator, loadings$construct)] <- loadings$value
  W <- L * 0
  W[cbind(weights$indicator, weights$construct)] <- weights$value
  B <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  B[cbind(paths$from, paths$to)] <- paths$coef
  model_fit_measures(S[ind, ind], L, R[nm, nm], B, modes, blocks, n, W)
}

#' Bootstrap quantiles of the fit measures (Bollen-Stine)
#'
#' For the saturated and the estimated model, the standardised data are
#' rotated so that their correlation matrix equals the model-implied one
#' (Bollen and Stine 1992; Dijkstra and Henseler 2015), resampled `nboot`
#' times and re-estimated. HI95 and HI99 are the 95% and 99% quantiles of
#' SRMR, d_ULS and d_G under the model; a value above HI95 means the
#' discrepancy is significant at 5%. Models without interaction terms or
#' higher-order constructs, native engine.
pl_fit_bootstrap <- function(spec, data, settings = pl_settings(), nboot = 1000L, seed = 123L,
                             progress = NULL) {
  if (length(spec$interactions) || length(spec$hocs))
    stop("Fit bootstraps are available for models without interaction terms or higher-order constructs.")
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA; set0$consistent <- FALSE
  cp <- cor_pls(spec, set0)
  ind <- cp$ind; nm <- cp$nm
  if (anyDuplicated(ind)) stop("The fit bootstrap needs each indicator in one construct only.")
  Xs <- scale(as.matrix(X[ind]))
  n <- nrow(Xs)
  measures <- function(S) {
    e <- cp$est(S)
    L <- e$C * 0; L[cp$wpos] <- e$C[cp$wpos]
    dimnames(L) <- list(ind, nm); W <- e$W; dimnames(W) <- dimnames(L)
    B <- e$B; dimnames(B) <- list(nm, nm); R <- e$R; dimnames(R) <- list(nm, nm)
    dimnames(S) <- list(ind, ind)
    model_fit_measures(S, L, R, B, cp$modes, cp$blocks, n, W)
  }
  S <- stats::cor(Xs)
  orig <- measures(S)
  msqrt <- function(M, inv = FALSE) {
    e <- eigen(M, symmetric = TRUE)
    v <- pmax(e$values, 1e-12)
    e$vectors %*% diag(if (inv) 1 / sqrt(v) else sqrt(v), length(v)) %*% t(e$vectors)
  }
  if (!is.null(seed)) set.seed(seed)
  idx <- lapply(seq_len(nboot), function(i) sample.int(n, n, replace = TRUE))
  out <- list()
  for (sat in c(TRUE, FALSE)) {
    e <- cp$est(S)
    L <- e$C * 0; L[cp$wpos] <- e$C[cp$wpos]; dimnames(L) <- list(ind, nm)
    B <- e$B; dimnames(B) <- list(nm, nm); R <- e$R; dimnames(R) <- list(nm, nm)
    Sig <- model_implied(`dimnames<-`(S, list(ind, ind)), L, R, B, cp$modes, cp$blocks, sat)
    Z <- Xs %*% msqrt(S, inv = TRUE) %*% msqrt(Sig)
    col <- if (sat) "saturated" else "estimated"
    D <- t(vapply(seq_along(idx), function(k) {
      if (!is.null(progress) && k %% 50 == 0) progress(((!sat) + k / nboot) / 2)
      v <- tryCatch(measures(stats::cor(Z[idx[[k]], ]))[[col]][1:3], error = function(e) rep(NA_real_, 3))
      v
    }, numeric(3)))
    D <- D[stats::complete.cases(D), , drop = FALSE]
    out[[col]] <- data.frame(model = if (sat) "Saturated" else "Estimated",
                             measure = c("SRMR", "d_ULS", "d_G"), original = orig[[col]][1:3],
                             mean = colMeans(D),
                             hi95 = apply(D, 2, stats::quantile, 0.95, names = FALSE, type = 6),
                             hi99 = apply(D, 2, stats::quantile, 0.99, names = FALSE, type = 6),
                             p = vapply(1:3, function(j) mean(D[, j] >= orig[[col]][j]), 0),
                             row.names = NULL)
  }
  structure(list(table = rbind(out$saturated, out$estimated), nboot = nboot, valid = nrow(D), seed = seed,
                 fit = orig), class = "pl_fit_boot")
}

print.pl_fit_boot <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_fit_boot> Bollen-Stine bootstrap, %d subsamples\n", x$nboot))
  t <- x$table; num <- vapply(t, is.numeric, TRUE); t[num] <- lapply(t[num], round, digits)
  print(t, row.names = FALSE)
  invisible(x)
}

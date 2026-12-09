#' Generalized structured component analysis (GSCA)
#'
#' Hwang and Takane (2004, 2014). Constructs are weighted sums of their
#' indicators, Gamma = ZW, and a single least squares criterion covers the
#' measurement and the structural model:
#' SS(ZV - ZWA), with V = [I, W] and A = [C, B] (loadings C, path
#' coefficients B). It is minimised by alternating least squares (ALS):
#' A given W by least squares, then each construct's weights given A,
#' normalised so the construct scores have unit variance. Mode A
#' constructs have loadings in the criterion (reflective indicators);
#' mode B constructs do not (formative indicators). Starting weights are
#' all +1, as in SmartPLS; the algorithm stops when no weight changes by
#' more than `tol` (1e-7) between iterations.
#'
#' Fit indices (as in the gesca package): FIT (share of the variance of
#' all indicators and constructs explained), AFIT (adjusted for the number
#' of free parameters), FIT_M and FIT_S (measurement and structural parts),
#' GFI (unweighted least squares) and SRMR, both from the GSCA
#' model-implied covariance matrix.
#'
#' With `nboot > 0`, standard errors, t values, p values and percentile
#' confidence intervals come from bootstrapping.
pl_gsca <- function(spec, data, settings = pl_settings(), nboot = 0L, alpha = 0.05, seed = 123L,
                    max_iter = 3000L, tol = 1e-7, progress = NULL) {
  if (length(spec$interactions)) stop("GSCA for models with interaction terms is not supported yet.")
  if (length(spec$hocs)) stop("GSCA for models with higher-order constructs is not supported yet.")
  X <- prepare_data(spec, data, settings)
  nm <- spec_names(spec)
  E <- spec_edges(spec)
  ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
  if (anyDuplicated(ind)) stop("GSCA needs every indicator to belong to one construct.")
  J <- length(ind); P <- length(nm)
  W0 <- matrix(0, J, P, dimnames = list(ind, nm))
  C0 <- matrix(0, P, J, dimnames = list(nm, ind))
  for (k in spec$constructs) {
    W0[k$indicators, k$name] <- 1
    if (k$mode == "A") C0[k$name, k$indicators] <- 1
  }
  B0 <- matrix(0, P, P, dimnames = list(nm, nm))
  B0[cbind(E$from, E$to)] <- 1
  fit0 <- gsca_fit(gsca_normalize(as.matrix(X[ind])), W0, C0, B0, max_iter, tol)
  if (!fit0$converged) warning("GSCA did not converge in ", max_iter, " iterations.", call. = FALSE)
  est <- gsca_estimates(fit0, W0, C0, B0)
  out <- list(weights = est$weights, loadings = est$loadings, paths = est$paths, r2 = est$r2,
              fit = est$fit, total_effects = est$total, scores = fit0$scores,
              latent_cor = stats::cor(fit0$scores), iterations = fit0$iterations, converged = fit0$converged,
              n = nrow(X), nboot = nboot, alpha = alpha, seed = seed)
  out$reliability <- gsca_reliability(spec, X, est$loadings)
  if (nboot > 0) {
    if (!is.null(seed)) set.seed(seed)
    n <- nrow(X)
    Zraw <- as.matrix(X[ind])
    vecs <- vector("list", nboot)
    for (b in seq_len(nboot)) {
      idx <- sample.int(n, n, replace = TRUE)
      fb <- tryCatch(gsca_fit(gsca_normalize(Zraw[idx, , drop = FALSE]), W0, C0, B0, max_iter, tol),
                     error = function(e) NULL)
      if (!is.null(fb)) {
        eb <- gsca_estimates(fb, W0, C0, B0)
        vecs[b] <- list(list(w = eb$weights$estimate, l = eb$loadings$estimate, p = eb$paths$estimate,
                             t = eb$total$total, f = eb$fit$value))
      }
      if (!is.null(progress) && b %% 20 == 0) progress(b / nboot)
    }
    vecs <- vecs[!vapply(vecs, is.null, TRUE)]
    infer <- function(d, key) {
      M <- do.call(rbind, lapply(vecs, `[[`, key))
      est0 <- if (key == "t") d$total else if (key == "f") d$value else d$estimate
      sdv <- apply(M, 2, stats::sd)
      tv <- est0 / sdv
      cbind(d, boot_mean = colMeans(M), se = sdv, t = tv, p = 2 * stats::pt(-abs(tv), length(vecs) - 1),
            lower = apply(M, 2, stats::quantile, alpha / 2, type = 6),
            upper = apply(M, 2, stats::quantile, 1 - alpha / 2, type = 6))
    }
    out$weights <- infer(out$weights, "w")
    out$loadings <- infer(out$loadings, "l")
    out$paths <- infer(out$paths, "p")
    out$total_effects <- infer(out$total_effects, "t")
    fb <- infer(out$fit, "f")
    out$fit <- fb[c("index", "value", "boot_mean", "se", "lower", "upper")]
    out$nboot <- length(vecs)
  }
  structure(out, class = "pl_gsca")
}

# Columns centred, scaled to unit (population) variance, then divided by
# sqrt(N), so every column has unit length (as in gesca)
gsca_normalize <- function(Z) {
  n <- nrow(Z)
  Z <- sweep(Z, 2, colMeans(Z))
  s <- sqrt(colSums(Z^2) / n)
  if (any(s == 0)) stop("An indicator has zero variance.")
  sweep(Z, 2, s, "/") / sqrt(n)
}

# Alternating least squares
gsca_fit <- function(Z, W0, C0, B0, max_iter, tol) {
  J <- nrow(W0); P <- ncol(W0)
  A0 <- cbind(C0, B0)
  W <- W0
  unit <- function(W) { G <- Z %*% W; sweep(W, 2, sqrt(colSums(G^2)), "/") }
  W <- unit(W)
  A <- matrix(0, P, J + P)
  V <- cbind(diag(J), W)
  it <- 0; conv <- FALSE
  repeat {
    it <- it + 1
    Wold <- W
    G <- Z %*% W
    Psi <- Z %*% V
    A <- gsca_update_A(G, Psi, A0, A)
    for (j in seq_len(P)) {
      wi <- which(W0[, j] != 0)
      beta <- -A[j, , drop = FALSE]; beta[J + j] <- beta[J + j] + 1
      Wm <- W; Wm[, j] <- 0
      Vm <- V; Vm[, J + j] <- 0
      Delta <- Wm %*% A - Vm
      Zp <- Z[, wi, drop = FALSE]
      theta <- solve(crossprod(Zp), crossprod(Zp, Z %*% (Delta %*% t(beta)))) / sum(beta^2)
      theta <- theta / sqrt(sum((Zp %*% theta)^2))
      W[wi, j] <- theta
      V[wi, J + j] <- theta
    }
    G <- Z %*% W
    Psi <- Z %*% V
    A <- gsca_update_A(G, Psi, A0, A)
    f <- sum((Psi - G %*% A)^2)
    if (max(abs(W - Wold)) < tol) { conv <- TRUE; break }
    if (it >= max_iter) break
  }
  dimnames(W) <- dimnames(W0); dimnames(A) <- list(colnames(W0), c(rownames(W0), colnames(W0)))
  G <- Z %*% W; colnames(G) <- colnames(W0)
  list(Z = Z, W = W, A = A, V = V, f = f, iterations = it, converged = conv,
       scores = G * sqrt(nrow(Z)))
}

# Least squares for the free elements of each column of A, from the cross
# products of the construct scores
gsca_update_A <- function(G, Psi, A0, A) {
  GG <- crossprod(G); GP <- crossprod(G, Psi)
  for (t in seq_len(ncol(A0))) {
    a <- which(A0[, t] != 0)
    if (length(a)) A[a, t] <- solve(GG[a, a, drop = FALSE], GP[a, t])
  }
  A
}

gsca_estimates <- function(fit, W0, C0, B0) {
  Z <- fit$Z; W <- fit$W; A <- fit$A; V <- fit$V
  J <- nrow(W0); P <- ncol(W0); nm <- colnames(W0); ind <- rownames(W0)
  G <- Z %*% W; Psi <- Z %*% V
  C <- A[, seq_len(J), drop = FALSE]; B <- A[, J + seq_len(P), drop = FALSE]
  wi <- which(W0 != 0, arr.ind = TRUE)
  weights <- data.frame(construct = nm[wi[, 2]], indicator = ind[wi[, 1]], estimate = W[wi])
  li <- which(t(W0) != 0, arr.ind = TRUE)    # construct x indicator
  est_l <- vapply(seq_len(nrow(li)), function(r) {
    k <- li[r, 1]; i <- li[r, 2]
    if (C0[k, i] != 0) C[k, i] else sum(Z[, i] * G[, k])   # formative: correlation
  }, 0)
  loadings <- data.frame(construct = nm[li[, 1]], indicator = ind[li[, 2]], estimate = est_l,
                         type = ifelse(C0[li] != 0, "loading", "correlation"))
  loadings <- loadings[order(match(loadings$construct, nm), match(loadings$indicator, ind)), ]
  rownames(loadings) <- NULL
  pi <- which(B0 != 0, arr.ind = TRUE)
  paths <- data.frame(from = nm[pi[, 1]], to = nm[pi[, 2]], estimate = B[pi])
  paths <- paths[order(match(paths$to, nm), match(paths$from, nm)), ]; rownames(paths) <- NULL
  endo <- nm[colSums(B0) > 0]
  r2 <- data.frame(construct = endo, r2 = vapply(endo, function(t) 1 - sum((G[, t] - G %*% B[, t])^2) / sum(G[, t]^2), 0),
                   row.names = NULL)
  T <- solve(diag(P) - B) - diag(P); dimnames(T) <- list(nm, nm)
  nz <- which(abs(T) > 1e-12, arr.ind = TRUE)
  total <- data.frame(from = nm[nz[, 1]], to = nm[nz[, 2]], total = T[nz], indirect = T[nz] - B[nz])
  total <- total[order(match(total$to, nm), match(total$from, nm)), ]; rownames(total) <- NULL
  # fit indices
  N <- nrow(Z)
  dif <- Psi - G %*% A
  FIT <- 1 - sum(dif^2) / sum(Psi^2)
  FIT_M <- 1 - sum((Psi[, seq_len(J)] - G %*% C)^2) / sum(Z^2)
  FIT_S <- 1 - sum((G - G %*% B)^2) / sum(G^2)
  npar <- sum(W0 != 0) + sum(C0 != 0) + sum(B0 != 0)
  DF <- N * J
  AFIT <- 1 - (1 - FIT) * DF / (DF - npar)
  omega <- V - W %*% A
  ee <- Z %*% omega
  S <- crossprod(Z)
  OO <- omega %*% t(omega)
  Sig <- t(solve(t(OO), t(solve(OO, omega %*% diag(apply(ee, 2, stats::var)) %*% t(omega)))))
  Scov <- stats::cov(Z)
  GFI <- 1 - sum(diag((Scov - Sig)^2)) / sum(diag(Scov^2))
  Rimp <- stats::cov2cor(Sig); Rs <- stats::cov2cor(Scov)
  SRMR <- sqrt(sum(((Rs - Rimp)[upper.tri(Rs)])^2) / (J * (J + 1) / 2))
  fitd <- data.frame(index = c("FIT", "AFIT", "FIT_M", "FIT_S", "GFI", "SRMR"),
                     value = c(FIT, AFIT, FIT_M, FIT_S, GFI, SRMR))
  list(weights = weights, loadings = loadings, paths = paths, r2 = r2, total = total, fit = fitd)
}

gsca_reliability <- function(spec, X, loadings) {
  out <- list()
  for (k in spec$constructs) {
    if (k$mode != "A" || length(k$indicators) < 2) next
    l <- loadings$estimate[loadings$construct == k$name]
    S <- stats::cov(X[k$indicators]); p <- length(l)
    out[[length(out) + 1]] <- data.frame(construct = k$name,
      cronbach_alpha = p / (p - 1) * (1 - sum(diag(S)) / sum(S)),
      rho_c = sum(l)^2 / (sum(l)^2 + sum(1 - l^2)), AVE = mean(l^2))
  }
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}

print.pl_gsca <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_gsca> N = %d, %d iterations%s\n", x$n, x$iterations,
              if (x$nboot > 0) sprintf(", %d bootstrap subsamples", x$nboot) else ""))
  print(x$fit[c("index", "value")], digits = digits, row.names = FALSE)
  print(x$paths[intersect(names(x$paths), c("from", "to", "estimate", "se", "p"))], digits = digits, row.names = FALSE)
  invisible(x)
}

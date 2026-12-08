# Native PLS-SEM engine (Lohmoeller / Wold algorithm)
#
# Written from the published algorithm so the app has an engine it fully
# controls (for weighted PLS, unstandardised PLS and other options that the
# wrapped packages do not expose). Its estimates are checked against seminr
# and cSEM in the test suite.

engine_native <- function(spec, X, settings) {
  nm <- spec_names(spec)
  J <- length(nm)
  blocks <- lapply(spec$constructs, `[[`, "indicators"); names(blocks) <- nm
  modes <- vapply(spec$constructs, `[[`, "", "mode"); names(modes) <- nm
  E <- spec_edges(spec)
  A <- matrix(0, J, J, dimnames = list(nm, nm))
  A[cbind(match(E$from, nm), match(E$to, nm))] <- 1

  Xs <- scale(as.matrix(X))
  n <- nrow(Xs)
  std <- function(v) (v - mean(v)) / stats::sd(v)
  w <- lapply(blocks, function(b) { v <- rep(1, length(b)); names(v) <- b; v })
  scale_w <- function(wj, b) wj / stats::sd(drop(Xs[, b, drop = FALSE] %*% wj))
  w <- Map(scale_w, w, blocks)

  scores <- function(w) {
    Y <- vapply(nm, function(j) drop(Xs[, blocks[[j]], drop = FALSE] %*% w[[j]]), numeric(n))
    matrix(Y, n, J, dimnames = list(NULL, nm))
  }

  converged <- FALSE
  for (it in seq_len(settings$max_iter)) {
    Y <- scores(w)
    R <- stats::cor(Y)
    Ein <- matrix(0, J, J, dimnames = list(nm, nm))
    for (j in seq_len(J)) {
      nb <- which(A[j, ] == 1 | A[, j] == 1)
      if (settings$weighting_scheme == "centroid") {
        Ein[j, nb] <- sign(R[j, nb])
      } else if (settings$weighting_scheme == "factorial") {
        Ein[j, nb] <- R[j, nb]
      } else {
        pred <- which(A[, j] == 1)
        succ <- which(A[j, ] == 1)
        if (length(pred)) Ein[j, pred] <- solve(R[pred, pred, drop = FALSE], R[pred, j])
        if (length(succ)) Ein[j, succ] <- R[j, succ]
      }
    }
    Z <- Y %*% t(Ein)
    Z <- apply(Z, 2, std)
    w_new <- lapply(nm, function(j) {
      b <- blocks[[j]]
      Xj <- Xs[, b, drop = FALSE]
      wj <- if (modes[[j]] == "B" && length(b) > 1)
        drop(solve(stats::cor(Xj), stats::cor(Xj, Z[, j])))
      else drop(stats::cov(Xj, Z[, j]))
      names(wj) <- b
      scale_w(wj, b)
    })
    names(w_new) <- nm
    change <- sum(abs(unlist(w_new) - unlist(w)))
    w <- w_new
    if (change < settings$stop_criterion) { converged <- TRUE; break }
  }
  Y <- scores(w)
  list(engine = "native", iterations = it, converged = converged,
       weights = w, scores = Y, data_std = Xs)
}

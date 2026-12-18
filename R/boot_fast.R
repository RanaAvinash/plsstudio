# Fast bootstrap estimator for the native engine
#
# Each resample is estimated from its indicator correlation matrix alone:
# with standardised data every quantity the PLS algorithm needs (construct
# correlations, inner proxies, outer weights, loadings, paths, HTMT) is a
# function of that matrix. This gives the same numbers as running the native
# engine and pl_assess() on the resampled data, but without building
# construct scores or result tables, so it is several times faster.
# Used for models without interaction terms or higher-order constructs.

boot_fast_ok <- function(spec, settings, engine) {
  ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
  isTRUE(getOption("plsstudio.boot_fast", TRUE)) &&
    engine == "native" && !isTRUE(settings$consistent) &&
    !length(spec$interactions) && !length(spec$hocs) && !anyDuplicated(ind)
}

# PLS estimation from an indicator correlation matrix: returns a function
# of S giving the weights W (p x J), indicator-construct correlations C
# (S W), construct correlations R, paths Bm and R2, or an error.
cor_pls <- function(spec, settings) {
  nm <- spec_names(spec)
  J <- length(nm)
  blocks <- lapply(spec$constructs, `[[`, "indicators"); names(blocks) <- nm
  modes <- vapply(spec$constructs, `[[`, "", "mode"); names(modes) <- nm
  ind <- unlist(blocks, use.names = FALSE)
  p <- length(ind)
  bi <- lapply(blocks, function(b) match(b, ind))
  modeB <- modes == "B" & lengths(blocks) > 1
  E <- spec_edges(spec)
  A <- matrix(0, J, J, dimnames = list(nm, nm))
  A[cbind(match(E$from, nm), match(E$to, nm))] <- 1
  nb <- lapply(seq_len(J), function(j) which(A[j, ] == 1 | A[, j] == 1))
  pred <- lapply(seq_len(J), function(j) which(A[, j] == 1))
  succ <- lapply(seq_len(J), function(j) which(A[j, ] == 1))
  scheme <- settings$weighting_scheme
  max_iter <- settings$max_iter; stop_crit <- settings$stop_criterion
  wpos <- cbind(seq_len(p), rep(seq_len(J), lengths(blocks)))
  endo <- unique(E$to)
  endo_i <- match(endo, nm)
  pred_e <- lapply(endo, function(t) match(E$from[E$to == t], nm))
  scale_cols <- function(W, S) {
    for (j in seq_len(J)) {
      b <- bi[[j]]; w <- W[b, j]
      W[b, j] <- w / sqrt(drop(crossprod(w, S[b, b, drop = FALSE] %*% w)))
    }
    W
  }
  est <- function(S) {
    W <- matrix(0, p, J)
    W[wpos] <- 1
    W <- scale_cols(W, S)
    Sinv <- lapply(seq_len(J), function(j) if (modeB[j]) solve(S[bi[[j]], bi[[j]]]) else NULL)
    for (it in seq_len(max_iter)) {
      C <- S %*% W
      R <- crossprod(W, C)
      Ein <- matrix(0, J, J)
      for (j in seq_len(J)) {
        if (scheme == "centroid") Ein[j, nb[[j]]] <- sign(R[j, nb[[j]]])
        else if (scheme == "factorial") Ein[j, nb[[j]]] <- R[j, nb[[j]]]
        else {
          pr <- pred[[j]]; su <- succ[[j]]
          if (length(pr)) Ein[j, pr] <- solve(R[pr, pr, drop = FALSE], R[pr, j])
          if (length(su)) Ein[j, su] <- R[j, su]
        }
      }
      Tm <- C %*% t(Ein)
      Wn <- matrix(0, p, J)
      for (j in seq_len(J)) {
        b <- bi[[j]]
        Wn[b, j] <- if (modeB[j]) Sinv[[j]] %*% Tm[b, j] else Tm[b, j]
      }
      Wn <- scale_cols(Wn, S)
      change <- sum(abs(Wn[wpos] - W[wpos]))
      W <- Wn
      if (!is.finite(change)) stop("not finite")
      if (change < stop_crit) break
    }
    C <- S %*% W
    R <- crossprod(W, C)
    Bm <- matrix(0, J, J)
    r2 <- numeric(J)
    for (k in seq_along(endo_i)) {
      t <- endo_i[k]; pr <- pred_e[[k]]
      b <- solve(R[pr, pr, drop = FALSE], R[pr, t])
      Bm[pr, t] <- b
      r2[t] <- sum(b * R[pr, t])
    }
    list(W = W, C = C, R = R, B = Bm, r2 = r2)
  }
  list(est = est, nm = nm, J = J, blocks = blocks, modes = modes, ind = ind, p = p, bi = bi, wpos = wpos)
}

boot_fast_estimator <- function(spec, settings, orig) {
  cp <- cor_pls(spec, settings)
  nm <- cp$nm; J <- cp$J; ind <- cp$ind; bi <- cp$bi
  # Map every statistic in the original vector to where it comes from
  key <- do.call(rbind, lapply(strsplit(paste0(names(orig), "|"), "|", fixed = TRUE),
                               function(k) c(k, "", "")[1:3]))
  type <- key[, 1]
  ci <- function(x) match(x, nm)
  pos <- list(
    path = which(type == "path"), weight = which(type == "weight"),
    loading = which(type == "loading"), r2 = which(type == "r2"),
    indirect = which(type == "indirect"), total_indirect = which(type == "total_indirect"),
    total = which(type == "total"), htmt = which(type == "htmt"))
  path_ij <- cbind(ci(key[pos$path, 2]), ci(key[pos$path, 3]))
  wl_ij <- function(k) cbind(match(key[k, 3], ind), ci(key[k, 2]))
  weight_ij <- wl_ij(pos$weight); loading_ij <- wl_ij(pos$loading)
  if (anyNA(weight_ij) || anyNA(loading_ij) || anyNA(path_ij)) return(NULL)
  r2_j <- ci(key[pos$r2, 3])
  chains <- lapply(strsplit(key[pos$indirect, 2], " -> ", fixed = TRUE), ci)
  ti_ij <- cbind(ci(key[pos$total_indirect, 2]), ci(key[pos$total_indirect, 3]))
  ti_of <- lapply(seq_len(nrow(ti_ij)), function(k)
    which(vapply(chains, function(ch) ch[1] == ti_ij[k, 1] && ch[length(ch)] == ti_ij[k, 2], TRUE)))
  tot_ij <- cbind(ci(key[pos$total, 2]), ci(key[pos$total, 3]))
  htmt_ij <- cbind(ci(key[pos$htmt, 2]), ci(key[pos$htmt, 3]))
  refl <- unique(c(htmt_ij))
  len <- length(orig)

  function(d) {
    out <- rep(NA_real_, len)
    S <- suppressWarnings(stats::cor(d[, ind, drop = FALSE]))
    if (anyNA(S)) return(out)
    res <- tryCatch({
      e <- cp$est(S)
      W <- e$W; L <- e$C; Bm <- e$B; r2 <- e$r2
      out[pos$path] <- Bm[path_ij]
      out[pos$weight] <- W[weight_ij]
      out[pos$loading] <- L[loading_ij]
      out[pos$r2] <- r2[r2_j]
      ind_eff <- vapply(chains, function(ch) prod(Bm[cbind(ch[-length(ch)], ch[-1])]), 0)
      out[pos$indirect] <- ind_eff
      out[pos$total_indirect] <- vapply(ti_of, function(k) sum(ind_eff[k]), 0)
      if (length(pos$total)) {
        Tot <- solve(diag(J) - Bm) - diag(J)
        out[pos$total] <- Tot[tot_ij]
      }
      if (length(pos$htmt)) {
        mono <- vapply(seq_len(J), function(j) {
          b <- bi[[j]]
          if (!(j %in% refl)) return(NA_real_)
          if (length(b) == 1) return(1)
          Sj <- S[b, b]; mean(Sj[upper.tri(Sj)])
        }, 0)
        out[pos$htmt] <- vapply(seq_len(nrow(htmt_ij)), function(k) {
          a <- htmt_ij[k, 1]; b <- htmt_ij[k, 2]
          mean(S[bi[[a]], bi[[b]]]) / sqrt(mono[a] * mono[b])
        }, 0)
      }
      out
    }, error = function(e) rep(NA_real_, len))
    res
  }
}

#' FIMIX-PLS: finite mixture segmentation of the structural model
#'
#' Hahn et al. (2002); Sarstedt et al. (2011). The construct scores of the
#' full-sample model are treated as given, and each endogenous construct's
#' regression on its predictors is allowed to differ across K latent
#' segments with normally distributed residuals. An EM algorithm estimates
#' segment proportions, segment-specific coefficients (with intercepts) and
#' residual variances, from `nstart` random starts; the start with the
#' highest log-likelihood is kept. The algorithm follows seminrExtras'
#' `assess_fimix()` step for step.
#'
#' Retention criteria for each K: lnL, AIC, AIC3, AIC4, BIC, CAIC, HQ,
#' MDL5, normed entropy (EN), non-fuzzy index (NFI) and normalised entropy
#' criterion (NEC).
pl_fimix <- function(spec, data, settings = pl_settings(), K = 2:4, nstart = 10L, max_iter = 5000L,
                     stop_criterion = 1e-6, seed = 123L, engine = "native", progress = NULL) {
  seg_check(spec, settings)
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA
  fit <- run_engine(spec, X, set0, engine)
  eqs <- fimix_equations(spec, fit$scores)
  N <- nrow(X)
  one <- fimix_em(eqs, 1, max_iter, stop_criterion, matrix(1, N, 1))
  sols <- list(); rows <- list()
  for (j in seq_along(K)) {
    k <- K[j]
    if (!is.null(seed)) set.seed(seed)
    best <- NULL
    for (r in seq_len(nstart)) {
      init <- matrix(stats::rexp(N * k), N, k); init <- init / rowSums(init)
      res <- fimix_em(eqs, k, max_iter, stop_criterion, init)
      if (res$converged && (is.null(best) || res$lnL > best$lnL)) best <- res
    }
    if (!is.null(progress)) progress(j / length(K))
    if (is.null(best)) { rows[[j]] <- data.frame(K = k, converged = FALSE); next }
    Q <- k * sum(vapply(eqs, function(e) ncol(e$X) + 1, 0)) + (k - 1)
    P <- best$posteriors
    E <- -sum(P * log(pmax(P, .Machine$double.eps)))
    lnL <- best$lnL
    crit <- data.frame(K = k, converged = TRUE, lnL = lnL, AIC = -2 * lnL + 2 * Q, AIC3 = -2 * lnL + 3 * Q,
                       AIC4 = -2 * lnL + 4 * Q, BIC = -2 * lnL + Q * log(N), CAIC = -2 * lnL + Q * (log(N) + 1),
                       HQ = -2 * lnL + 2 * Q * log(log(N)), MDL5 = -2 * lnL + 5 * Q * log(N),
                       EN = 1 - E / (N * log(k)), NFI = (k * sum(P^2) - N) / (N * (k - 1)),
                       NEC = E / (lnL - one$lnL), parameters = Q)
    rows[[j]] <- crit
    sols[[as.character(k)]] <- fimix_solution(best, eqs, k, N)
  }
  fit_tab <- do.call(rbind, lapply(rows, function(r) { r[setdiff(names(rows[[which.max(vapply(rows, ncol, 0))]]), names(r))] <- NA; r }))
  structure(list(fit = fit_tab, solutions = sols, K = K, n = N, nstart = nstart, seed = seed,
                 lnL_one_segment = one$lnL), class = "pl_fimix")
}

seg_check <- function(spec, settings) {
  if (length(spec$interactions)) stop("Segmentation for models with interaction terms is not supported yet.")
  if (length(spec$hocs)) stop("Segmentation for models with higher-order constructs is not supported yet.")
  if (isTRUE(settings$consistent)) stop("Segmentation with consistent PLS is not supported yet.")
}

fimix_equations <- function(spec, scores) {
  E <- spec_edges(spec)
  lapply(stats::setNames(unique(E$to), unique(E$to)), function(t) {
    p <- E$from[E$to == t]
    list(target = t, predictors = p, y = scores[, t], X = cbind(`(Intercept)` = 1, scores[, p, drop = FALSE]))
  })
}

fimix_em <- function(eqs, K, max_iter, stop_criterion, post) {
  N <- length(eqs[[1]]$y)
  lnL_old <- -Inf; converged <- FALSE; iter <- 0L; par <- list()
  for (it in seq_len(max_iter)) {
    iter <- it
    Nk <- colSums(post); pik <- Nk / N
    if (min(Nk) < 1) return(list(converged = FALSE, lnL = -Inf, iter = iter))
    for (e in names(eqs)) {
      par[[e]] <- lapply(seq_len(K), function(k) {
        w <- post[, k]; Xe <- eqs[[e]]$X; y <- eqs[[e]]$y
        b <- tryCatch(as.vector(solve(crossprod(Xe * w, Xe), crossprod(Xe * w, y))), error = function(err) NULL)
        if (is.null(b)) return(NULL)
        r <- as.vector(y - Xe %*% b)
        list(coefficients = b, variance = max(sum(w * r^2) / sum(w), .Machine$double.eps * 100))
      })
      if (any(vapply(par[[e]], is.null, TRUE))) return(list(converged = FALSE, lnL = -Inf, iter = iter))
    }
    ld <- matrix(0, N, K)
    for (k in seq_len(K)) {
      ld[, k] <- log(pik[k])
      for (e in names(eqs)) {
        sp <- par[[e]][[k]]
        ld[, k] <- ld[, k] + stats::dnorm(eqs[[e]]$y, as.vector(eqs[[e]]$X %*% sp$coefficients), sqrt(sp$variance), log = TRUE)
      }
    }
    m <- apply(ld, 1, max)
    lden <- m + log(rowSums(exp(ld - m)))
    post <- exp(ld - lden)
    post <- pmax(post, .Machine$double.eps); post <- post / rowSums(post)
    lnL <- sum(lden)
    if (abs(lnL - lnL_old) < stop_criterion) { converged <- TRUE; lnL_old <- lnL; break }
    lnL_old <- lnL
  }
  list(converged = converged, lnL = lnL_old, iter = iter, posteriors = post, pi = pik, par = par)
}

fimix_solution <- function(best, eqs, K, N) {
  assign <- apply(best$posteriors, 1, which.max)
  paths <- do.call(rbind, lapply(names(eqs), function(e) do.call(rbind, lapply(seq_len(K), function(k) {
    b <- best$par[[e]][[k]]$coefficients
    data.frame(segment = k, from = c("(Intercept)", eqs[[e]]$predictors), to = e, coef = b)
  }))))
  r2 <- do.call(rbind, lapply(names(eqs), function(e) do.call(rbind, lapply(seq_len(K), function(k) {
    w <- best$posteriors[, k]; y <- eqs[[e]]$y
    mu <- sum(w * y) / sum(w)
    data.frame(segment = k, construct = e, r2 = 1 - best$par[[e]][[k]]$variance / (sum(w * (y - mu)^2) / sum(w)),
               residual_variance = best$par[[e]][[k]]$variance)
  }))))
  list(K = K, proportions = best$pi, sizes = tabulate(assign, K), assignment = assign,
       posteriors = best$posteriors, paths = paths, r2 = r2, lnL = best$lnL, iterations = best$iter)
}

print.pl_fimix <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_fimix> n = %d, %d starts per K\n", x$n, x$nstart))
  print(x$fit, digits = digits, row.names = FALSE)
  invisible(x)
}

#' PLS-POS: prediction-oriented segmentation
#'
#' Becker et al. (2013). Starts from a random partition, estimates the PLS
#' path model in every segment, and moves one case at a time to the
#' segment whose structural model predicts it best (distance from the
#' segment-specific structural residuals), keeping a move only if the sum
#' of the segments' R2 values for the endogenous constructs improves.
#' Repeated from `nstart` random partitions; the best solution is kept.
#' The algorithm follows seminrExtras' `assess_pos()` step for step.
pl_pos <- function(spec, data, settings = pl_settings(), K = 2L, nstart = 10L, max_iter = 100L,
                   search_depth = NULL, min_segment_size = NULL, seed = 123L, engine = "native",
                   progress = NULL) {
  seg_check(spec, settings)
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA
  N <- nrow(X)
  E <- spec_edges(spec)
  endo <- unique(E$to)
  full <- run_engine(spec, X, set0, engine)
  S <- full$scores
  if (is.null(min_segment_size)) min_segment_size <- max(10L, max(table(E$to)) + 2L)
  if (N < K * min_segment_size) stop("The sample is too small for ", K, " segments of at least ", min_segment_size, " cases.")
  if (is.null(search_depth)) search_depth <- N
  seg_fit <- function(idx) tryCatch(pl_assess(spec, run_engine(spec, X[idx, , drop = FALSE], set0, engine), light = TRUE),
                                    error = function(e) NULL)
  fit_all <- function(a) { m <- lapply(seq_len(K), function(k) { i <- which(a == k); if (length(i) < 2) NULL else seg_fit(i) }); if (any(vapply(m, is.null, TRUE))) NULL else m }
  objective <- function(m) sum(vapply(m, function(s) sum(s$r2$r2[s$r2$construct %in% endo]), 0))
  dist <- function(m) {
    D <- matrix(0, N, K)
    for (k in seq_len(K)) for (b in endo) {
      p <- E$from[E$to == b]
      co <- vapply(p, function(f) m[[k]]$paths$coef[m[[k]]$paths$from == f & m[[k]]$paths$to == b], 0)
      e2 <- (S[, b] - as.vector(S[, p, drop = FALSE] %*% co))^2
      s <- sum(e2)
      if (s >= .Machine$double.eps) D[, k] <- D[, k] + sqrt(e2 / s)
    }
    D
  }
  if (!is.null(seed)) set.seed(seed)
  best <- NULL; objs <- rep(-Inf, nstart)
  for (r in seq_len(nstart)) {
    a <- sample(c(rep(seq_len(K), each = min_segment_size),
                  if (N > K * min_segment_size) sample(seq_len(K), N - K * min_segment_size, replace = TRUE)))
    m <- fit_all(a); if (is.null(m)) next
    a <- apply(dist(m), 1, which.min)
    if (any(tabulate(a, K) < min_segment_size)) next
    m <- fit_all(a); if (is.null(m)) next
    obj <- objective(m); conv <- FALSE; iter <- 0
    for (it in seq_len(max_iter)) {
      iter <- it
      D <- dist(m)
      cur <- D[cbind(seq_len(N), a)]
      alt <- D; alt[cbind(seq_len(N), a)] <- Inf
      to <- apply(alt, 1, which.min)
      diff <- cur - alt[cbind(seq_len(N), to)]
      cand <- which(diff > 0)
      if (!length(cand)) { conv <- TRUE; break }
      cand <- cand[order(diff[cand], decreasing = TRUE)]
      improved <- FALSE
      for (ci in utils::head(cand, search_depth)) {
        from <- a[ci]
        if (sum(a == from) - 1 < min_segment_size) next
        a2 <- a; a2[ci] <- to[ci]
        m2 <- m
        okk <- TRUE
        for (k in c(from, to[ci])) { s <- seg_fit(which(a2 == k)); if (is.null(s)) { okk <- FALSE; break }; m2[[k]] <- s }
        if (!okk) next
        o2 <- objective(m2)
        if (o2 > obj) { a <- a2; m <- m2; obj <- o2; improved <- TRUE; break }
      }
      if (!improved) { conv <- TRUE; break }
    }
    objs[r] <- obj
    if (is.null(best) || obj > best$objective) best <- list(assignment = a, objective = obj, converged = conv, iterations = iter)
    if (!is.null(progress)) progress(r / nstart)
  }
  if (is.null(best)) stop("PLS-POS found no valid segmentation; lower K or the minimum segment size.")
  segs <- lapply(seq_len(K), function(k) pl_estimate(spec, X[best$assignment == k, , drop = FALSE], set0, engine))
  structure(list(K = K, assignment = best$assignment, sizes = tabulate(best$assignment, K), segments = segs,
                 objective = best$objective, converged = best$converged, iterations = best$iterations,
                 all_objectives = objs, n = N, nstart = nstart, seed = seed, min_segment_size = min_segment_size,
                 full_r2 = sum(pl_assess(spec, full, light = TRUE)$r2$r2)),
            class = "pl_pos")
}

print.pl_pos <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_pos> K = %d, sizes %s, sum of R2 %.3f (full sample per segment: %.3f)\n", x$K,
              paste(x$sizes, collapse = "/"), x$objective, x$full_r2))
  invisible(x)
}

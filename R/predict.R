#' PLSpredict: out-of-sample predictive power
#'
#' Repeated k-fold cross-validation (Shmueli et al. 2016, 2019). In each
#' fold the model is estimated on the training cases and predicts the
#' indicators of every endogenous construct in the holdout cases. The
#' predictions are compared with
#'
#' * the naive benchmark (the training-sample mean of each indicator),
#'   giving Q2predict = 1 - SSE(PLS-SEM) / SSE(naive), and
#' * a linear regression (LM) benchmark that regresses each endogenous
#'   indicator on the indicators of the predicting constructs.
#'
#' `approach = "EA"` (earliest antecedents, the default) predicts endogenous
#' constructs from the exogenous constructs only, passing predictions down
#' the model; the LM benchmark then uses all indicators of the exogenous
#' constructs. `"DA"` (direct antecedents) predicts each endogenous
#' construct from the scores of its direct predecessors, and its LM
#' benchmark uses their indicators. Predictions are averaged over the
#' repetitions before the error metrics are computed, as in SEMinR.
#'
#' @return a `pl_predict` object with tables `items` (Q2predict, RMSE, MAE,
#'   MAPE for PLS-SEM and LM per indicator), `constructs` (Q2predict, RMSE,
#'   MAE per endogenous construct) and, unless `cvpat = FALSE`, `cvpat`.
pl_predict <- function(spec, data, settings = pl_settings(), folds = 10L, reps = 10L,
                       approach = c("EA", "DA"), seed = 123L, engine = "native",
                       cvpat = TRUE, cvpat_alternative = c("two.sided", "greater"),
                       progress = NULL) {
  approach <- match.arg(approach)
  cvpat_alternative <- match.arg(cvpat_alternative)
  check_predictable(spec, settings)
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA
  n <- nrow(X)
  if (folds < 2 || folds > n) stop("The number of folds must be between 2 and the number of cases.")
  # Interaction terms become ordinary constructs of the expanded model
  full <- fit_core(spec, X, set0, engine, light = TRUE)
  s2 <- full$spec
  nm <- spec_names(s2)
  E <- spec_edges(s2)
  endo <- intersect(nm, unique(E$to))
  exo <- setdiff(nm, endo)
  ind_of <- function(k) s2$constructs[[match(k, nm)]]$indicators
  endo_items <- unlist(lapply(endo, ind_of))
  actual_star <- full$fit$scores[, endo, drop = FALSE]

  if (!is.null(seed)) set.seed(seed)
  arr <- function(k) array(NA_real_, c(n, k, reps))
  pls_rep <- arr(length(endo_items)); lm_rep <- arr(length(endo_items))
  naive_rep <- arr(length(endo_items)); lv_rep <- arr(length(endo)); lvnaive_rep <- arr(length(endo))
  for (r in seq_len(reps)) {
    ord <- sample(n, n)
    fold_of <- integer(n)
    fold_of[ord] <- cut(seq_len(n), breaks = folds, labels = FALSE)
    for (f in seq_len(folds)) {
      test <- which(fold_of == f); train <- which(fold_of != f)
      p <- predict_fold(spec, X, train, test, set0, engine, approach, endo, exo, endo_items, ind_of)
      pls_rep[test, , r] <- p$items
      lm_rep[test, , r] <- p$lm
      lv_rep[test, , r] <- p$lv
      naive_rep[test, , r] <- matrix(colMeans(X[train, endo_items, drop = FALSE]), length(test), length(endo_items), byrow = TRUE)
      lvnaive_rep[test, , r] <- matrix(colMeans(actual_star[train, , drop = FALSE]), length(test), length(endo), byrow = TRUE)
      if (!is.null(progress)) progress(((r - 1) * folds + f) / (reps * folds))
    }
  }
  avg <- function(a) apply(a, c(1, 2), mean)
  Y <- as.matrix(X[endo_items])
  e_pls <- Y - avg(pls_rep); e_lm <- Y - avg(lm_rep); e_naive <- Y - avg(naive_rep)
  rmse <- function(e) sqrt(colMeans(e^2)); mae <- function(e) colMeans(abs(e))
  mape <- function(e) colMeans(abs(e / ifelse(Y == 0, NA, Y)), na.rm = TRUE) * 100
  items <- data.frame(construct = rep(endo, vapply(endo, function(k) length(ind_of(k)), 0L)),
                      indicator = endo_items,
                      q2_predict = 1 - colSums(e_pls^2) / colSums(e_naive^2),
                      pls_rmse = rmse(e_pls), pls_mae = mae(e_pls), pls_mape = mape(e_pls),
                      lm_rmse = rmse(e_lm), lm_mae = mae(e_lm), lm_mape = mape(e_lm), row.names = NULL)
  items$rmse_diff <- items$pls_rmse - items$lm_rmse
  items$mae_diff <- items$pls_mae - items$lm_mae
  e_lv <- actual_star - avg(lv_rep); e_lvn <- actual_star - avg(lvnaive_rep)
  constructs <- data.frame(construct = endo, q2_predict = 1 - colSums(e_lv^2) / colSums(e_lvn^2),
                           rmse = rmse(e_lv), mae = mae(e_lv), row.names = NULL)
  out <- list(items = items, constructs = constructs, folds = folds, reps = reps, approach = approach,
              seed = seed, n = n, engine = engine)
  if (cvpat) {
    # Losses are computed per repetition, then averaged over repetitions
    loss <- function(a) {
      L <- lapply(seq_len(reps), function(r) {
        e <- Y - a[, , r]
        vapply(endo, function(k) rowMeans((e[, match(ind_of(k), endo_items), drop = FALSE])^2), numeric(n))
      })
      Reduce(`+`, L) / reps
    }
    out$cvpat <- rbind(cvpat_table(loss(pls_rep), loss(naive_rep), "Indicator average (IA)", cvpat_alternative),
                       cvpat_table(loss(pls_rep), loss(lm_rep), "Linear model (LM)", cvpat_alternative))
    out$cvpat_alternative <- cvpat_alternative
  }
  structure(out, class = "pl_predict")
}

# One fold: estimate on `train`, predict `test`
predict_fold <- function(spec, X, train, test, settings, engine, approach, endo, exo, endo_items, ind_of) {
  core <- fit_core(spec, X[train, , drop = FALSE], settings, engine, light = TRUE)
  s2 <- core$spec
  Xtr <- core$X
  Xte <- predict_augment(spec, core, X[train, , drop = FALSE], X[test, , drop = FALSE])
  # Paths for standardised construct scores. The reported coefficient of an
  # interaction term is on the scale of the raw product (see
  # fit_core_interactions), so it is not the one to multiply standardised
  # scores by; SEMinR does that, which shrinks the interaction effect
  # (option plsstudio.predict_seminr_scaling reproduces it for testing).
  a <- if (length(spec$interactions) && !isTRUE(getOption("plsstudio.predict_seminr_scaling")))
    pl_assess(s2, core$fit, light = TRUE) else core$res
  nm <- spec_names(s2)
  all_items <- unlist(lapply(nm, ind_of))
  mu <- colMeans(Xtr[all_items]); s <- vapply(Xtr[all_items], stats::sd, 0)
  Z <- sweep(sweep(as.matrix(Xte[all_items]), 2, mu), 2, s, "/")
  W <- matrix(0, length(all_items), length(nm), dimnames = list(all_items, nm))
  W[cbind(a$outer_weights$indicator, a$outer_weights$construct)] <- a$outer_weights$value
  scores <- Z %*% W
  B <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  B[cbind(a$paths$from, a$paths$to)] <- a$paths$coef
  ord <- pl_topo_order(s2)
  pred <- scores
  if (approach == "EA") {
    pred[, endo] <- 0
    for (k in intersect(ord, endo)) pred[, k] <- pred %*% B[, k]
  } else {
    for (k in endo) pred[, k] <- scores %*% B[, k]
  }
  L <- matrix(0, length(nm), length(all_items), dimnames = list(nm, all_items))
  L[cbind(a$outer_loadings$construct, a$outer_loadings$indicator)] <- a$outer_loadings$value
  items_std <- pred %*% L[, endo_items, drop = FALSE]
  items <- sweep(sweep(items_std, 2, s[endo_items], "*"), 2, mu[endo_items], "+")
  # LM benchmark (interaction terms enter as their product columns)
  lm <- matrix(NA_real_, length(test), length(endo_items), dimnames = list(NULL, endo_items))
  for (k in endo) {
    preds <- if (approach == "EA") exo else nm[B[, k] != 0 | nm %in% a$paths$from[a$paths$to == k]]
    xi <- unlist(lapply(preds, ind_of))
    Xd <- cbind(1, as.matrix(Xtr[xi])); Xt <- cbind(1, as.matrix(Xte[xi]))
    yk <- ind_of(k)
    beta <- qr.coef(qr(Xd), as.matrix(Xtr[yk]))
    beta[is.na(beta)] <- 0
    lm[, yk] <- Xt %*% beta
  }
  list(items = items, lm = lm, lv = pred[, endo, drop = FALSE])
}

# Test cases with the interaction columns built from the training cases
# only: stage-1 weights, means and SDs (two-stage), or the training means,
# SDs and orthogonalising regressions (product indicator, orthogonal).
predict_augment <- function(spec, core, Xtr, Xte) {
  if (!length(spec$interactions)) return(Xte)
  out <- Xte
  if (!is.null(core$stage1)) {
    w <- core$stage1$weights
    items <- unique(unlist(lapply(w, names)))
    Z <- sweep(sweep(as.matrix(Xte[items]), 2, colMeans(Xtr[items])), 2,
               vapply(Xtr[items], stats::sd, 0), "/")
    score <- function(k) drop(Z[, names(w[[k]]), drop = FALSE] %*% w[[k]])
  }
  for (it in spec$interactions) {
    meth <- if (is.null(it$method)) "two_stage" else it$method
    if (meth == "two_stage") out[[it$name]] <- score(it$iv) * score(it$moderator)
    else { pi <- interaction_indicators(it, spec, Xte, ref = Xtr); out[names(pi)] <- pi }
  }
  out
}

check_predictable <- function(spec, settings) {
  if (length(spec$hocs)) stop("There is no published PLSpredict procedure for higher-order constructs.")
  if (isTRUE(settings$consistent)) stop("PLSpredict with consistent PLS is not supported yet.")
  invisible(TRUE)
}

#' Cross-validated predictive ability test (CVPAT)
#'
#' Liengaard et al. (2021): the per-case loss of a construct is the mean
#' squared prediction error over its indicators; the overall loss averages
#' the constructs. The average loss difference is PLS-SEM minus the
#' benchmark (negative means PLS-SEM predicts better). The t value is the
#' paired t statistic for benchmark minus PLS-SEM loss, so a positive t
#' favours PLS-SEM. `alternative = "greater"` tests one-sided whether
#' PLS-SEM has the smaller loss.
cvpat_table <- function(loss_pls, loss_bench, benchmark, alternative = "two.sided") {
  test <- function(a, b) {
    d <- b - a
    n <- length(d)
    t <- mean(d) / (stats::sd(d) / sqrt(n))
    p <- if (alternative == "two.sided") 2 * stats::pt(-abs(t), n - 1) else stats::pt(t, n - 1, lower.tail = FALSE)
    c(pls_loss = mean(a), benchmark_loss = mean(b), loss_difference = mean(a) - mean(b), t = t, p = p)
  }
  rows <- lapply(colnames(loss_pls), function(k) test(loss_pls[, k], loss_bench[, k]))
  rows[[length(rows) + 1]] <- test(rowMeans(loss_pls), rowMeans(loss_bench))
  d <- as.data.frame(do.call(rbind, rows))
  cbind(data.frame(benchmark = benchmark, construct = c(colnames(loss_pls), "Overall")), d)
}

print.pl_predict <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_predict> %d folds x %d repetitions, %s approach, n = %d\n", x$folds, x$reps, x$approach, x$n))
  cat("\nIndicators:\n"); print(x$items[c("indicator", "q2_predict", "pls_rmse", "lm_rmse", "pls_mae", "lm_mae")], digits = digits, row.names = FALSE)
  cat("\nConstructs:\n"); print(x$constructs, digits = digits, row.names = FALSE)
  if (!is.null(x$cvpat)) { cat("\nCVPAT:\n"); print(x$cvpat, digits = digits, row.names = FALSE) }
  invisible(x)
}

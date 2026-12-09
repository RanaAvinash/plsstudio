#' Regression, logistic regression and path analysis (PROCESS)
#'
#' These analyses work on observed variables: each construct of the model
#' becomes one variable, the mean of its indicators (`scores = "mean"`,
#' so single-item constructs are the item itself) or its standardised PLS
#' score (`scores = "pls"`). Interaction terms of the model become products
#' of the two variables, formed after the `metric` transformation
#' ("unstandardized", "mean_centered" or "standardized"), as in Hayes'
#' PROCESS.

# Variables for the regression family: one column per construct plus one
# per interaction term
reg_variables <- function(spec, data, settings, scores = c("mean", "pls"),
                          metric = c("unstandardized", "mean_centered", "standardized"), engine = "native") {
  scores <- match.arg(scores); metric <- match.arg(metric)
  if (length(spec$hocs)) stop("Regression models with higher-order constructs are not supported; use the PLS-SEM results.")
  X <- prepare_data(spec, data, settings)
  nm <- spec_names(spec)
  V <- if (scores == "mean") {
    vapply(spec$constructs, function(k) rowMeans(as.matrix(X[k$indicators])), numeric(nrow(X)))
  } else {
    set0 <- settings; set0$missing_value <- NA
    run_engine(spec_main_effects(spec), X, set0, engine)$scores[, nm, drop = FALSE]
  }
  V <- matrix(V, nrow(X), dimnames = list(NULL, nm))
  V <- switch(metric, unstandardized = V, mean_centered = scale(V, scale = FALSE),
              standardized = scale(V))
  V <- as.data.frame(unclass(V)); attr(V, "scaled:center") <- NULL; attr(V, "scaled:scale") <- NULL
  for (it in spec$interactions) V[[it$name]] <- V[[it$iv]] * V[[it$moderator]]
  attr(V, "metric") <- metric; attr(V, "scores") <- scores
  V
}

# OLS with optional heteroskedasticity-consistent standard errors
reg_ols <- function(y, X, se_type = c("classic", "HC0", "HC3", "HC4")) {
  se_type <- match.arg(se_type)
  Xi <- cbind(`(Intercept)` = 1, X)
  n <- nrow(Xi); k <- ncol(Xi)
  q <- qr(Xi)
  b <- qr.coef(q, y)
  e <- as.numeric(y - Xi %*% b)
  XtXi <- chol2inv(qr.R(q))[order(q$pivot), order(q$pivot)]
  h <- rowSums((Xi %*% XtXi) * Xi)
  V <- switch(se_type,
    classic = XtXi * sum(e^2) / (n - k),
    HC0 = XtXi %*% crossprod(Xi * e) %*% XtXi,
    HC3 = XtXi %*% crossprod(Xi * (e / (1 - h))) %*% XtXi,
    HC4 = { d <- pmin(4, n * h / k); XtXi %*% crossprod(Xi * (e / (1 - h)^(d / 2))) %*% XtXi })
  list(coef = b, se = sqrt(diag(V)), resid = e, fitted = as.numeric(Xi %*% b), n = n, k = k, h = h)
}

#' Linear regression of each endogenous construct on its predictors
#'
#' For each endogenous variable (or only `target`): unstandardised and
#' standardised coefficients with standard errors (classic OLS or HC0,
#' HC3, HC4), t, p and confidence intervals; R2 and adjusted R2; the ANOVA
#' F test; VIF and condition indices; the Durbin-Watson statistic; and the
#' studentised Breusch-Pagan test (Koenker), as `lmtest::bptest()`.
pl_regression <- function(spec, data, settings = pl_settings(), target = NULL, scores = c("mean", "pls"),
                          metric = c("unstandardized", "mean_centered", "standardized"),
                          se_type = c("classic", "HC0", "HC3", "HC4"), alpha = 0.05, tails = c("two", "one"),
                          engine = "native") {
  se_type <- match.arg(se_type); tails <- match.arg(tails)
  V <- reg_variables(spec, data, settings, match.arg(scores), match.arg(metric), engine)
  E <- spec_edges(spec)
  endo <- unique(E$to)
  if (!is.null(target)) { if (!all(target %in% endo)) stop("Targets must be endogenous."); endo <- target }
  coefs <- anova <- summ <- coll <- diag_t <- list()
  pred_vals <- data.frame(row = seq_len(nrow(V)))
  for (t in endo) {
    P <- E$from[E$to == t]
    X <- as.matrix(V[P]); y <- V[[t]]
    f <- reg_ols(y, X, se_type)
    tv <- f$coef / f$se
    df <- f$n - f$k
    pv <- if (tails == "two") 2 * stats::pt(-abs(tv), df) else stats::pt(-abs(tv), df)
    crit <- stats::qt(1 - alpha / (if (tails == "two") 2 else 1), df)
    sdy <- stats::sd(y); sdx <- c(NA, apply(X, 2, stats::sd))
    coefs[[t]] <- data.frame(dependent = t, term = names(f$coef), coef = unname(f$coef),
                             std_coef = unname(f$coef * sdx / sdy), se = unname(f$se), t = unname(tv), p = unname(pv),
                             lower = unname(f$coef - crit * f$se), upper = unname(f$coef + crit * f$se), row.names = NULL)
    sst <- sum((y - mean(y))^2); sse <- sum(f$resid^2); ssr <- sst - sse
    dfr <- length(P); Fv <- (ssr / dfr) / (sse / df)
    anova[[t]] <- data.frame(dependent = t, source = c("Regression", "Residual", "Total"),
                             sum_of_squares = c(ssr, sse, sst), df = c(dfr, df, f$n - 1),
                             mean_square = c(ssr / dfr, sse / df, NA), F = c(Fv, NA, NA),
                             p = c(stats::pf(Fv, dfr, df, lower.tail = FALSE), NA, NA))
    r2 <- ssr / sst
    dw <- sum(diff(f$resid)^2) / sse
    u <- f$resid^2
    bp_r2 <- 1 - sum(stats::lm.fit(cbind(1, X), u)$residuals^2) / sum((u - mean(u))^2)
    bp <- f$n * bp_r2
    summ[[t]] <- data.frame(dependent = t, n = f$n, r2 = r2, r2_adj = 1 - (1 - r2) * (f$n - 1) / df,
                            F = Fv, p_F = stats::pf(Fv, dfr, df, lower.tail = FALSE),
                            durbin_watson = dw, breusch_pagan = bp,
                            p_breusch_pagan = stats::pchisq(bp, dfr, lower.tail = FALSE))
    vif <- if (length(P) > 1) vapply(seq_along(P), function(j) {
      1 / (1 - (1 - sum(stats::lm.fit(cbind(1, X[, -j, drop = FALSE]), X[, j])$residuals^2) / sum((X[, j] - mean(X[, j]))^2)))
    }, 0) else 1
    Xs <- cbind(1, X); Xs <- sweep(Xs, 2, sqrt(colSums(Xs^2)), "/")
    ev <- eigen(crossprod(Xs), symmetric = TRUE, only.values = TRUE)$values
    coll[[t]] <- data.frame(dependent = t, term = P, VIF = vif)
    diag_t[[t]] <- data.frame(dependent = t, dimension = seq_along(ev), eigenvalue = ev,
                              condition_index = sqrt(max(ev) / ev))
    pred_vals[[paste0(t, " (predicted)")]] <- f$fitted
    pred_vals[[paste0(t, " (residual)")]] <- f$resid
  }
  bind <- function(l) { d <- do.call(rbind, l); rownames(d) <- NULL; d }
  structure(list(coefficients = bind(coefs), anova = bind(anova), summary = bind(summ),
                 collinearity = bind(coll), condition = bind(diag_t), predictions = pred_vals,
                 se_type = se_type, metric = attr(V, "metric"), scores = attr(V, "scores"),
                 alpha = alpha, tails = tails),
            class = "pl_regression")
}

print.pl_regression <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_regression> %s SEs, %s data\n", x$se_type, x$metric))
  print(x$summary[c("dependent", "n", "r2", "r2_adj", "F", "p_F")], digits = digits, row.names = FALSE)
  print(x$coefficients[c("dependent", "term", "coef", "std_coef", "se", "p")], digits = digits, row.names = FALSE)
  invisible(x)
}

#' Logistic regression of a binary construct on its predictors
#'
#' `target` must be an endogenous single-item construct (or construct mean)
#' with two distinct values; the larger value is coded 1. Maximum
#' likelihood by iteratively reweighted least squares (`stats::glm`).
#' Reports the log-likelihood, deviance (-2LL), AIC, BIC, Cox-Snell,
#' Nagelkerke and McFadden R2, coefficients with SE, z, Wald, p and odds
#' ratios, predicted probabilities and classes, the confusion matrix at
#' `cutoff`, accuracy, sensitivity, specificity, precision and the AUC.
pl_logistic <- function(spec, data, settings = pl_settings(), target, scores = c("mean", "pls"),
                        cutoff = 0.5, alpha = 0.05, max_iter = 100L, tol = 1e-8, engine = "native") {
  E <- spec_edges(spec)
  if (missing(target) || !target %in% E$to) stop("Choose an endogenous target construct.")
  scores <- match.arg(scores)
  V <- reg_variables(spec, data, settings, scores, "unstandardized", engine)
  if (scores == "pls") {   # the target keeps its raw values
    X0 <- prepare_data(spec, data, settings)
    k <- spec$constructs[[match(target, spec_names(spec))]]
    V[[target]] <- rowMeans(as.matrix(X0[k$indicators]))
  }
  y0 <- V[[target]]
  lev <- sort(unique(y0))
  if (length(lev) != 2) stop("Logistic regression needs a binary target; ", target, " has ", length(lev), " distinct values.")
  y <- as.numeric(y0 == lev[2])
  P <- E$from[E$to == target]
  X <- as.matrix(V[P])
  g <- suppressWarnings(stats::glm.fit(cbind(`(Intercept)` = 1, X), y, family = stats::binomial(),
                                       control = stats::glm.control(epsilon = tol, maxit = max_iter)))
  n <- length(y)
  b <- g$coefficients
  Vc <- chol2inv(qr.R(g$qr))[order(g$qr$pivot), order(g$qr$pivot)]
  se <- sqrt(diag(Vc)); z <- b / se
  crit <- stats::qnorm(1 - alpha / 2)
  ll <- -g$deviance / 2
  ll0 <- sum(y * log(mean(y)) + (1 - y) * log(1 - mean(y)))
  k <- length(b)
  cs <- 1 - exp(2 * (ll0 - ll) / n)
  fit <- data.frame(measure = c("Log-likelihood", "Deviance (-2LL)", "Null deviance", "AIC", "BIC",
                                "Cox and Snell R2", "Nagelkerke R2", "McFadden R2", "Iterations"),
                    value = c(ll, -2 * ll, -2 * ll0, -2 * ll + 2 * k, -2 * ll + log(n) * k, cs,
                              cs / (1 - exp(2 * ll0 / n)), 1 - ll / ll0, g$iter))
  coefs <- data.frame(term = names(b), coef = unname(b), se = unname(se), z = unname(z), wald = unname(z^2),
                      p = unname(2 * stats::pnorm(-abs(z))), odds_ratio = unname(exp(b)),
                      lower = unname(b - crit * se), upper = unname(b + crit * se), row.names = NULL)
  prob <- g$fitted.values
  cls <- as.numeric(prob >= cutoff)
  tp <- sum(cls == 1 & y == 1); tn <- sum(cls == 0 & y == 0); fp <- sum(cls == 1 & y == 0); fn <- sum(cls == 0 & y == 1)
  confusion <- data.frame(observed = as.character(lev), `predicted 0` = c(tn, fn), `predicted 1` = c(fp, tp),
                          `percent correct` = c(100 * tn / (tn + fp), 100 * tp / (tp + fn)), check.names = FALSE)
  auc <- logit_auc(prob, y)
  classif <- data.frame(measure = c("Cutoff", "Accuracy", "Sensitivity (recall)", "Specificity", "Precision", "AUC"),
                        value = c(cutoff, (tp + tn) / n, tp / (tp + fn), tn / (tn + fp), tp / (tp + fp), auc))
  cuts <- seq(0.05, 0.95, by = 0.05)
  curve <- do.call(rbind, lapply(cuts, function(c) {
    cl <- as.numeric(prob >= c)
    data.frame(cutoff = c, accuracy = mean(cl == y), sensitivity = sum(cl == 1 & y == 1) / sum(y == 1),
               specificity = sum(cl == 0 & y == 0) / sum(y == 0),
               precision = if (any(cl == 1)) sum(cl == 1 & y == 1) / sum(cl == 1) else NA_real_)
  }))
  structure(list(target = target, levels = lev, fit = fit, coefficients = coefs,
                 predictions = data.frame(case = seq_len(n), observed = y0, probability = prob, predicted = lev[cls + 1]),
                 confusion = confusion, classification = classif, cutoffs = curve, converged = g$converged),
            class = "pl_logistic")
}

# Area under the ROC curve (Mann-Whitney)
logit_auc <- function(p, y) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

print.pl_logistic <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_logistic> target %s (1 = %s)\n", x$target, format(x$levels[2])))
  print(x$coefficients[c("term", "coef", "se", "z", "p", "odds_ratio")], digits = digits, row.names = FALSE)
  invisible(x)
}

#' Path analysis with conditional process effects (PROCESS)
#'
#' Every equation of the drawn model is estimated by OLS on the observed
#' variables (see above), which covers Hayes' PROCESS models such as 1
#' (moderation), 4 (parallel mediation), 6 (serial mediation), 7, 8, 14,
#' 15 or 58 (moderated mediation): draw the model and its interaction
#' terms. For every predictor and outcome, the indirect effects through
#' each chain of mediators are reported. A link that is moderated (through
#' an interaction term) is evaluated at moderator values: the 16th, 50th
#' and 84th percentiles (`probe = "percentiles"`, the PROCESS default) or
#' the mean and +/- 1 SD (`probe = "sd"`); a binary moderator at its two
#' values. When a single moderator enters an indirect effect linearly
#' (it moderates exactly one link), the index of moderated mediation is
#' reported. Inference for indirect, conditional indirect and conditional
#' direct effects and the index uses percentile bootstrap intervals.
pl_process <- function(spec, data, settings = pl_settings(), scores = c("mean", "pls"),
                       metric = c("unstandardized", "mean_centered", "standardized"),
                       probe = c("percentiles", "sd"), se_type = c("classic", "HC0", "HC3", "HC4"),
                       nboot = 5000L, alpha = 0.05, seed = 123L, engine = "native", progress = NULL) {
  probe <- match.arg(probe); se_type <- match.arg(se_type)
  V <- reg_variables(spec, data, settings, match.arg(scores), match.arg(metric), engine)
  E <- spec_edges(spec)
  inter <- spec$interactions
  iname <- vapply(inter, `[[`, "", "name")
  core <- setdiff(unique(c(E$from, E$to)), iname)
  # main-effect links between constructs and the moderators of each link
  links <- unique(E[!(E$from %in% iname), ])
  modof <- function(a, b) {
    out <- character()
    for (it in inter) if (any(E$from == it$name & E$to == b)) {
      if (it$iv == a) out <- c(out, it$moderator) else if (it$moderator == a) out <- c(out, it$iv)
    }
    out
  }
  coef_fun <- function(Vd) {
    B <- list()
    for (t in unique(E$to)) {
      P <- E$from[E$to == t]
      b <- qr.coef(qr(cbind(1, as.matrix(Vd[P]))), Vd[[t]])
      B[[t]] <- stats::setNames(b[-1], P)
    }
    B
  }
  # effect of a on b at moderator values w (named list)
  link_effect <- function(B, a, b, w) {
    e <- B[[b]][[a]]
    for (it in inter) if (it$name %in% names(B[[b]])) {
      if (it$iv == a) e <- e + B[[b]][[it$name]] * w[[it$moderator]]
      else if (it$moderator == a) e <- e + B[[b]][[it$name]] * w[[it$iv]]
    }
    e
  }
  # all directed chains between core variables
  chains <- list()
  adj <- split(links$to, links$from)
  walk <- function(path) {
    nxt <- adj[[utils::tail(path, 1)]]
    for (v in nxt) if (!v %in% path) { p2 <- c(path, v); if (length(p2) >= 2) chains[[length(chains) + 1]] <<- p2; walk(p2) }
  }
  for (s in core) walk(s)
  mods <- unique(unlist(lapply(inter, function(it) c(it$iv, it$moderator))))
  probe_vals <- function(v) {
    u <- sort(unique(v))
    if (length(u) == 2) return(u)
    if (probe == "sd") c(mean(v) - stats::sd(v), mean(v), mean(v) + stats::sd(v))
    else unname(stats::quantile(v, c(0.16, 0.5, 0.84), type = 6))
  }
  # rows to report: each chain at the probe values of the moderators on it
  rows <- list()
  for (ch in chains) {
    ms <- unique(unlist(lapply(seq_len(length(ch) - 1), function(i) modof(ch[i], ch[i + 1]))))
    ms <- setdiff(ms, ch)   # a variable on the chain cannot be held fixed
    grid <- if (length(ms)) expand.grid(lapply(stats::setNames(ms, ms), function(m) probe_vals(V[[m]])))
            else data.frame(row.names = 1)
    for (g in seq_len(max(1, nrow(grid)))) {
      w <- if (length(ms)) as.list(grid[g, , drop = FALSE]) else list()
      rows[[length(rows) + 1]] <- list(chain = ch, w = w, mods = ms)
    }
  }
  # index of moderated mediation: one moderator, entering exactly one link
  idx_rows <- list()
  for (ch in chains[vapply(chains, length, 1L) > 2]) {
    per <- lapply(seq_len(length(ch) - 1), function(i) setdiff(modof(ch[i], ch[i + 1]), ch))
    ms <- unique(unlist(per))
    if (length(ms) == 1 && sum(vapply(per, function(p) ms %in% p, TRUE)) == 1)
      idx_rows[[length(idx_rows) + 1]] <- list(chain = ch, mod = ms)
  }
  stat_fun <- function(Vd) {
    B <- coef_fun(Vd)
    eff <- vapply(rows, function(r) {
      w <- r$w
      for (m in setdiff(mods, names(w))) w[[m]] <- 0
      prod(vapply(seq_len(length(r$chain) - 1), function(i) link_effect(B, r$chain[i], r$chain[i + 1], w), 0))
    }, 0)
    idx <- vapply(idx_rows, function(r) {
      w1 <- stats::setNames(as.list(rep(0, length(mods))), mods); w0 <- w1; w1[[r$mod]] <- 1
      f <- function(w) prod(vapply(seq_len(length(r$chain) - 1), function(i) link_effect(B, r$chain[i], r$chain[i + 1], w), 0))
      f(w1) - f(w0)
    }, 0)
    list(B = B, eff = eff, idx = idx)
  }
  s0 <- stat_fun(V)
  # equations with inference
  eq <- do.call(rbind, lapply(unique(E$to), function(t) {
    P <- E$from[E$to == t]
    f <- reg_ols(V[[t]], as.matrix(V[P]), se_type)
    df <- f$n - f$k; tv <- f$coef / f$se; crit <- stats::qt(1 - alpha / 2, df)
    r2 <- 1 - sum(f$resid^2) / sum((V[[t]] - mean(V[[t]]))^2)
    data.frame(outcome = t, term = names(f$coef), coef = unname(f$coef), se = unname(f$se), t = unname(tv),
               p = unname(2 * stats::pt(-abs(tv), df)), lower = unname(f$coef - crit * f$se),
               upper = unname(f$coef + crit * f$se), r2 = r2, row.names = NULL)
  }))
  effects <- NULL; index <- NULL
  if (length(rows)) {
    BE <- matrix(NA_real_, nboot, length(rows)); BI <- matrix(NA_real_, nboot, length(idx_rows))
    if (nboot > 0) {
      if (!is.null(seed)) set.seed(seed)
      n <- nrow(V)
      for (b in seq_len(nboot)) {
        s <- tryCatch(stat_fun(V[sample.int(n, n, replace = TRUE), , drop = FALSE]), error = function(e) NULL)
        if (!is.null(s)) { BE[b, ] <- s$eff; if (length(idx_rows)) BI[b, ] <- s$idx }
        if (!is.null(progress) && b %% 100 == 0) progress(b / nboot)
      }
    }
    q <- function(M, j, p) if (nboot > 0) unname(stats::quantile(M[, j], p, na.rm = TRUE, type = 6)) else NA_real_
    s_d <- function(M, j) if (nboot > 0) stats::sd(M[, j], na.rm = TRUE) else NA_real_
    effects <- do.call(rbind, lapply(seq_along(rows), function(j) {
      r <- rows[[j]]
      data.frame(from = r$chain[1], to = utils::tail(r$chain, 1),
                 type = if (length(r$chain) == 2) "direct" else "indirect",
                 path = paste(r$chain, collapse = " -> "),
                 moderators = if (length(r$w)) paste(sprintf("%s = %.3f", names(r$w), unlist(r$w)), collapse = ", ") else "",
                 effect = s0$eff[j], boot_se = s_d(BE, j),
                 lower = q(BE, j, alpha / 2), upper = q(BE, j, 1 - alpha / 2))
    }))
    effects$significant <- ifelse(is.na(effects$lower), NA, ifelse(effects$lower > 0 | effects$upper < 0, "yes", "no"))
    if (length(idx_rows)) index <- do.call(rbind, lapply(seq_along(idx_rows), function(j) {
      r <- idx_rows[[j]]
      data.frame(path = paste(r$chain, collapse = " -> "), moderator = r$mod, index = s0$idx[j],
                 boot_se = s_d(BI, j), lower = q(BI, j, alpha / 2), upper = q(BI, j, 1 - alpha / 2))
    }))
  }
  structure(list(equations = eq, effects = effects, index = index, metric = attr(V, "metric"),
                 scores = attr(V, "scores"), probe = probe, nboot = nboot, alpha = alpha, seed = seed,
                 n = nrow(V)),
            class = "pl_process")
}

print.pl_process <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_process> %s data, %d bootstrap subsamples\n", x$metric, x$nboot))
  if (!is.null(x$effects)) print(x$effects[c("path", "moderators", "effect", "lower", "upper")], digits = digits, row.names = FALSE)
  if (!is.null(x$index)) print(x$index, digits = digits, row.names = FALSE)
  invisible(x)
}

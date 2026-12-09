#' Importance-performance map analysis (IPMA)
#'
#' Ringle and Sarstedt (2016). Every indicator is rescaled to 0-100 using
#' its scale minimum and maximum. Construct scores are rescaled with the
#' rescaled outer weights (the standardised weights divided by the SD of the
#' rescaled indicator, then normalised to sum to one), so each rescaled
#' score is a weighted average of 0-100 indicators and an exact linear
#' transformation of the standardised score.
#'
#' * Performance: mean of the rescaled construct (or indicator) scores.
#' * Importance: unstandardised total effect on the target, from the path
#'   model estimated on the rescaled scores. For an indicator it is its
#'   rescaled weight times its construct's importance.
#'
#' `scale_min` and `scale_max` are single values for all indicators, named
#' vectors (one value per indicator), or NULL to use the observed minimum
#' and maximum of each indicator (the SmartPLS default; set the theoretical
#' range, e.g. 1 and 7 for a 7-point scale, whenever it is known).
#' `predecessors = "all"` (default) maps every direct and indirect
#' predecessor of the target; `"direct"` only its direct predecessors.
pl_ipma <- function(spec, data, settings = pl_settings(), target, scale_min = NULL, scale_max = NULL,
                    predecessors = c("all", "direct"), engine = "native") {
  predecessors <- match.arg(predecessors)
  if (length(spec$interactions)) stop("IPMA for models with interaction terms is not supported yet.")
  if (length(spec$hocs)) stop("IPMA for models with higher-order constructs is not supported yet.")
  if (isTRUE(settings$consistent)) stop("IPMA with consistent PLS is not supported yet.")
  nm <- spec_names(spec)
  if (missing(target) || !target %in% nm) stop("Choose a target construct: one of ", paste(nm, collapse = ", "))
  E <- spec_edges(spec)
  if (!target %in% E$to) stop("The target construct must be endogenous.")
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA
  fit <- run_engine(spec, X, set0, engine)
  a <- pl_assess(spec, fit, light = TRUE)
  ind_of <- function(k) spec$constructs[[match(k, nm)]]$indicators
  items <- unlist(lapply(nm, ind_of))
  bound <- function(v, f) {
    if (is.null(v)) return(vapply(X[items], f, 0))
    if (length(v) == 1 && is.null(names(v))) return(stats::setNames(rep(v, length(items)), items))
    miss <- setdiff(items, names(v))
    if (length(miss)) stop("Scale minimum/maximum missing for: ", paste(miss, collapse = ", "))
    v[items]
  }
  lo <- bound(scale_min, min); hi <- bound(scale_max, max)
  if (any(hi <= lo)) stop("Scale maximum must exceed the minimum for: ", paste(items[hi <= lo], collapse = ", "))
  out_of <- items[vapply(items, function(i) any(X[[i]] < lo[i] - 1e-9 | X[[i]] > hi[i] + 1e-9), TRUE)]
  if (length(out_of)) stop("Data outside the scale range for: ", paste(out_of, collapse = ", "))
  R <- as.data.frame(lapply(items, function(i) (X[[i]] - lo[i]) / (hi[i] - lo[i]) * 100))
  names(R) <- items
  w <- a$outer_weights
  w$rescaled <- NA_real_
  neg <- character()
  S <- matrix(NA_real_, nrow(X), length(nm), dimnames = list(NULL, nm))
  for (k in nm) {
    i <- w$construct == k
    u <- w$value[i] / vapply(R[w$indicator[i]], stats::sd, 0)
    if (any(w$value[i] < 0)) neg <- c(neg, k)
    w$rescaled[i] <- u / sum(u)
    S[, k] <- as.matrix(R[w$indicator[i]]) %*% w$rescaled[i]
  }
  # Unstandardised path coefficients: OLS on the rescaled scores
  B <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  for (t in unique(E$to)) {
    f <- E$from[E$to == t]
    b <- stats::lm.fit(cbind(1, S[, f, drop = FALSE]), S[, t])$coefficients[-1]
    B[f, t] <- b
  }
  Tot <- solve(diag(length(nm)) - B) - diag(length(nm)); dimnames(Tot) <- list(nm, nm)
  Bs <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  Bs[cbind(a$paths$from, a$paths$to)] <- a$paths$coef
  Tot_std <- solve(diag(length(nm)) - Bs) - diag(length(nm)); dimnames(Tot_std) <- list(nm, nm)
  pred <- nm[Tot_std[, target] != 0 & nm != target]
  if (predecessors == "direct") pred <- intersect(pred, E$from[E$to == target])
  constructs <- data.frame(construct = pred, importance = Tot[pred, target],
                           importance_std = Tot_std[pred, target],
                           performance = colMeans(S[, pred, drop = FALSE]), row.names = NULL)
  wi <- w[w$construct %in% pred, ]
  indicators <- data.frame(construct = wi$construct, indicator = wi$indicator,
                           rescaled_weight = wi$rescaled,
                           importance = wi$rescaled * Tot[wi$construct, target],
                           performance = colMeans(R[wi$indicator]), row.names = NULL)
  if (length(intersect(neg, c(pred, target))))
    warning("Negative outer weights for: ", paste(intersect(neg, c(pred, target)), collapse = ", "),
            ". Rescaled performance may not be meaningful (Ringle and Sarstedt, 2016).", call. = FALSE)
  structure(list(target = target, target_performance = mean(S[, target]), constructs = constructs,
                 indicators = indicators, unstd_paths = B, scores = S,
                 scale = data.frame(indicator = items, min = unname(lo), max = unname(hi)),
                 predecessors = predecessors,
                 scale_source = if (is.null(scale_min) && is.null(scale_max)) "observed" else "given",
                 negative_weights = intersect(neg, c(pred, target))),
            class = "pl_ipma")
}

print.pl_ipma <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_ipma> target %s (performance %.1f)\n", x$target, x$target_performance))
  print(x$constructs, digits = digits, row.names = FALSE)
  invisible(x)
}

#' Importance-performance map
pl_plot_ipma <- function(ipma, level = c("constructs", "indicators")) {
  level <- match.arg(level)
  d <- ipma[[level]]
  lab <- if (level == "constructs") d$construct else d$indicator
  old <- graphics::par(mar = c(4.5, 4.5, 3, 1)); on.exit(graphics::par(old))
  pc <- plot_colors()
  pad <- max(diff(range(d$importance)) * 0.15, 0.02)
  xr <- range(c(0, d$importance)) + c(-pad, pad)
  yr <- c(max(0, min(d$performance) - 10), min(100, max(d$performance) + 10))
  graphics::plot(d$importance, d$performance, xlim = xr, ylim = yr, pch = 19, cex = 1.6, col = pc$main,
                 xlab = "Importance (unstandardised total effect)", ylab = "Performance (0-100)",
                 main = sprintf("IPMA for %s (%s)", ipma$target, level), las = 1, bty = "l")
  graphics::abline(v = mean(d$importance), h = mean(d$performance), col = pc$grid, lty = 2)
  graphics::text(d$importance, d$performance, lab, pos = 3, cex = 0.85, col = pc$text)
  invisible(NULL)
}

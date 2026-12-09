#' Necessary condition analysis (NCA) on construct scores
#'
#' Dul (2016); Richter et al. (2020) for combining NCA with PLS-SEM. The
#' predecessors of an endogenous target construct are tested as necessary
#' conditions for it, on construct scores:
#'
#' * `scores = "rescaled"` (default): 0-100 scores from the IPMA rescaling
#'   (`scale_min`, `scale_max` as in [pl_ipma()]).
#' * `"unstandardized"`: weighted averages of the raw indicators, with the
#'   rescaled outer weights.
#' * `"standardized"`: the PLS construct scores.
#'
#' Ceiling lines (CE-FDH, CR-FDH), effect sizes, ceiling accuracy and the
#' bottleneck table come from the NCA package (Dul and Buijs). Significance
#' uses the NCA approximate permutation test (Dul et al., 2020): the target
#' scores are permuted `nperm` times and p = (count(d* >= d) + 1) /
#' (count + 1). The permutation effect sizes are computed natively for speed
#' with the NCA package's own permutation scheme, so p-values equal
#' `NCA::nca_analysis(test.rep = nperm)` after `set.seed(seed)`.
pl_nca <- function(spec, data, settings = pl_settings(), target, conditions = NULL,
                   scores = c("rescaled", "unstandardized", "standardized"),
                   scale_min = NULL, scale_max = NULL, ceilings = c("ce_fdh", "cr_fdh"),
                   scope = c("empirical", "theoretical"), nperm = 1000L, alpha = 0.05,
                   steps = 10L, bottleneck = c("percentage.range", "actual", "percentile"),
                   seed = 123L, engine = "native", progress = NULL) {
  if (!requireNamespace("NCA", quietly = TRUE)) stop("NCA needs the NCA package.")
  scores <- match.arg(scores); scope <- match.arg(scope); bottleneck <- match.arg(bottleneck)
  ceilings <- match.arg(ceilings, c("ce_fdh", "cr_fdh"), several.ok = TRUE)
  if (length(spec$interactions)) stop("NCA for models with interaction terms is not supported yet.")
  if (length(spec$hocs)) stop("NCA for models with higher-order constructs is not supported yet.")
  nm <- spec_names(spec)
  if (missing(target) || !target %in% nm) stop("Choose a target construct: one of ", paste(nm, collapse = ", "))
  E <- spec_edges(spec)
  if (!target %in% E$to) stop("The target construct must be endogenous.")
  ip <- suppressWarnings(pl_ipma(spec, data, settings, target, scale_min, scale_max, engine = engine))
  if (is.null(conditions)) conditions <- ip$constructs$construct
  bad <- setdiff(conditions, nm)
  if (length(bad) || !length(conditions) || target %in% conditions)
    stop("Conditions must be constructs other than the target.")
  S <- switch(scores,
    rescaled = ip$scores,
    unstandardized = nca_unstd_scores(spec, data, settings, engine),
    standardized = { X <- prepare_data(spec, data, settings); set0 <- settings; set0$missing_value <- NA
                     run_engine(spec, X, set0, engine)$scores })
  S <- as.data.frame(S[, c(conditions, target), drop = FALSE])
  if (scope == "theoretical" && scores != "rescaled") stop("The theoretical scope (0-100) needs rescaled scores.")
  sc <- if (scope == "theoretical") c(0, 100, 0, 100)
  utils::capture.output(fit <- suppressWarnings(NCA::nca_analysis(
    S, conditions, target, ceilings = ceilings, scope = sc, bottleneck.x = bottleneck,
    bottleneck.y = bottleneck, steps = steps, test.rep = 0)))
  if (!is.null(seed)) set.seed(seed)
  n <- nrow(S)
  rows <- list(); perms <- list(); lines <- list()
  for (j in seq_along(conditions)) {
    k <- conditions[j]
    x <- S[[k]]; y <- S[[target]]
    th <- if (is.null(sc)) c(range(x), range(y)) else sc
    par <- fit$summaries[[k]]$params
    pv <- stats::setNames(rep(NA_real_, length(ceilings)), ceilings)
    if (nperm > 0) {
      idx <- nca_permutations(n, nperm)
      sims <- vapply(idx, function(o) nca_effects(x, y[o], th)[ceilings], numeric(length(ceilings)))
      sims <- matrix(sims, nrow = length(ceilings), dimnames = list(ceilings, NULL))
      for (cl in ceilings) {
        d0 <- as.numeric(par["Effect size", cl])
        s <- sims[cl, ]; s <- s[!is.na(s)]
        pv[cl] <- max((sum(s >= d0) + 1) / (length(s) + 1), 1 / nperm)
      }
      perms[[k]] <- sims
    }
    for (cl in ceilings) {
      d <- as.numeric(par["Effect size", cl])
      rows[[length(rows) + 1]] <- data.frame(
        condition = k, ceiling = toupper(sub("_", "-", cl)), effect_size = d,
        size = nca_size(d), ceiling_zone = as.numeric(par["Ceiling zone", cl]),
        accuracy = as.numeric(par["Ceiling accuracy", cl]),
        slope = as.numeric(par["Slope", cl]), intercept = as.numeric(par["Intercept", cl]),
        p = unname(pv[cl]),
        necessary = if (nperm > 0) ifelse(d >= 0.1 & pv[cl] < alpha, "yes", "no") else NA_character_,
        row.names = NULL)
    }
    lines[[k]] <- nca_peers(x, y)
    if (!is.null(progress)) progress(j / length(conditions))
  }
  bn <- lapply(fit$bottlenecks, function(b) { b <- as.data.frame(b, check.names = FALSE); b })
  names(bn) <- toupper(sub("_", "-", names(bn)))
  structure(list(target = target, conditions = conditions, effects = do.call(rbind, rows),
                 bottlenecks = bn, scores = S, scores_type = scores, scope = scope, theo = sc,
                 peers = lines, permutations = perms, nperm = nperm, alpha = alpha, seed = seed,
                 steps = steps, bottleneck_type = bottleneck),
            class = "pl_nca")
}

# Dul (2016) benchmarks for the necessity effect size d
nca_size <- function(d) {
  ifelse(is.na(d), NA_character_, ifelse(d < 0.1, "small", ifelse(d < 0.3, "medium", ifelse(d < 0.5, "large", "very large"))))
}

# Unstandardized construct scores: raw indicators weighted by the outer
# weights divided by the indicator SD, normalised to sum to one
nca_unstd_scores <- function(spec, data, settings, engine) {
  X <- prepare_data(spec, data, settings)
  set0 <- settings; set0$missing_value <- NA
  fit <- run_engine(spec, X, set0, engine)
  w <- pl_assess(spec, fit, light = TRUE)$outer_weights
  nm <- spec_names(spec)
  S <- matrix(NA_real_, nrow(X), length(nm), dimnames = list(NULL, nm))
  for (k in nm) {
    i <- w$construct == k
    u <- w$value[i] / vapply(X[w$indicator[i]], stats::sd, 0)
    S[, k] <- as.matrix(X[w$indicator[i]]) %*% (u / sum(u))
  }
  S
}

# The NCA package's permutation scheme (p_test): a random offset per
# condition, then set.seed(offset + i) for permutation i, kept unique
# for small numbers of permutations. The RNG continues from the state
# after the offset draw.
nca_permutations <- function(n, nperm) {
  offset <- sample.int(2^24, 1)
  state <- get(".Random.seed", envir = globalenv())
  on.exit(assign(".Random.seed", state, envir = globalenv()))
  s <- lapply(seq_len(nperm), function(i) { set.seed(offset + i); sample(1:n, n, replace = FALSE) })
  if (nperm <= 720) {
    while (length(unique(s)) < nperm) {
      set.seed(offset + length(s)); s[[length(s) + 1]] <- sample(1:n, n, replace = FALSE)
    }
    s <- unique(s)
  }
  s
}

# Ceiling peers (upper-left corner, as NCA's p_peers) with multiplicity
nca_peers <- function(x, y) {
  o <- order(x, y); xs <- x[o]; ys <- y[o]
  n <- length(xs)
  last <- c(xs[-1] != xs[-n], TRUE)
  gx <- xs[last]; gy <- ys[last]
  grp <- cumsum(c(TRUE, last[-n]))
  prev <- c(-Inf, cummax(gy)[-length(gy)])
  keep <- gy > prev
  keep[1] <- TRUE
  mult <- vapply(which(keep), function(g) sum(grp == g & ys == gy[g]), 1L)
  data.frame(x = gx[keep], y = gy[keep], n = mult)
}

# CE-FDH and CR-FDH effect sizes within the scope th = c(xmin, xmax, ymin, ymax)
nca_effects <- function(x, y, th) {
  emp <- c(range(x), range(y))
  area <- (th[2] - th[1]) * (th[4] - th[3])
  scope_ceil <- if (identical(emp, th)) 0 else {
    x1 <- emp[1] - th[1]; y2 <- th[4] - emp[4]
    x1 * (th[4] - th[3]) + (th[2] - th[1]) * y2 - x1 * y2
  }
  P <- nca_peers(x, y)
  ce <- scope_ceil
  if (nrow(P) > 1) ce <- ce + sum((P$x[-1] - emp[1]) * diff(P$y))
  cr <- if (nrow(P) > 1) {
    b <- unname(stats::lm.wfit(cbind(1, P$x), P$y, P$n)$coefficients)
    nca_line_ceiling(b[2], b[1], th)
  } else 0
  c(ce_fdh = ce / area, cr_fdh = cr / area)
}

# Area above a ceiling line within the scope (NCA's p_ceiling, no flips)
nca_line_ceiling <- function(slope, intercept, th) {
  if (is.na(slope) || slope < 0) return(NaN)
  pl <- c(th[1], slope * th[1] + intercept); pr <- c(th[2], slope * th[2] + intercept)
  area <- (th[2] - th[1]) * (th[4] - th[3])
  if (pl[2] > th[4] && pr[2] > th[4]) return(NaN)
  if (pl[2] < th[3] && pr[2] < th[3]) return(area)
  if (slope == 0) return((th[2] - th[1]) * (th[4] - intercept))
  if (pl[2] < th[3]) pl <- c((th[3] - intercept) / slope, th[3])
  if (pr[2] > th[4]) pr <- c((th[4] - intercept) / slope, th[4])
  0.5 * (pr[1] - pl[1]) * (pr[2] - pl[2]) + (th[2] - th[1]) * (th[4] - pr[2]) +
    (pl[1] - th[1]) * (th[4] - th[3]) - (pl[1] - th[1]) * (th[4] - pr[2])
}

print.pl_nca <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_nca> target %s, %d permutations\n", x$target, x$nperm))
  print(x$effects[c("condition", "ceiling", "effect_size", "size", "accuracy", "p", "necessary")],
        digits = digits, row.names = FALSE)
  invisible(x)
}

#' NCA scatter plot with ceiling lines
pl_plot_nca <- function(nca, condition = nca$conditions[1]) {
  x <- nca$scores[[condition]]; y <- nca$scores[[nca$target]]
  th <- if (is.null(nca$theo)) c(range(x), range(y)) else nca$theo
  old <- graphics::par(mar = c(4.5, 4.5, 3, 1)); on.exit(graphics::par(old))
  pc <- plot_colors()
  graphics::plot(x, y, xlim = th[1:2], ylim = th[3:4], pch = 19, cex = 0.8, col = paste0(pc$main, "80"),
                 xlab = condition, ylab = nca$target, las = 1, bty = "l",
                 main = sprintf("NCA: %s necessary for %s?", condition, nca$target))
  graphics::rect(th[1], th[3], th[2], th[4], border = pc$grid, lty = 2)
  P <- nca$peers[[condition]]
  ce <- nca$effects$ceiling == "CE-FDH" & nca$effects$condition == condition
  cr <- nca$effects$ceiling == "CR-FDH" & nca$effects$condition == condition
  leg <- character(); col <- character()
  if (any(ce)) {
    sx <- c(rbind(P$x, P$x), th[2]); sy <- c(rbind(c(th[3], P$y[-nrow(P)]), P$y), P$y[nrow(P)])
    graphics::lines(sx, sy, col = pc$accent, lwd = 2)
    leg <- c(leg, sprintf("CE-FDH (d = %.3f)", nca$effects$effect_size[ce])); col <- c(col, pc$accent)
  }
  if (any(cr) && !is.na(nca$effects$slope[cr])) {
    graphics::clip(th[1], th[2], th[3], th[4])
    graphics::abline(nca$effects$intercept[cr], nca$effects$slope[cr], col = pc$accent2, lwd = 2, lty = 2)
    u <- graphics::par("usr"); graphics::clip(u[1], u[2], u[3], u[4])
    leg <- c(leg, sprintf("CR-FDH (d = %.3f)", nca$effects$effect_size[cr])); col <- c(col, pc$accent2)
  }
  if (length(leg)) graphics::legend("topleft", leg, col = col, lwd = 2, lty = seq_along(leg), bty = "n", bg = "white", inset = 0.02)
  invisible(NULL)
}

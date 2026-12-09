#' Principal component analysis of indicators
#'
#' PCA on the correlation matrix of the chosen variables (by default all
#' indicators in the model). Components are retained by the Kaiser criterion
#' (`retain = "eigenvalue"`, eigenvalue above 1), by Horn's parallel analysis
#' (`"parallel"`: observed eigenvalue above the `quantile` of eigenvalues from
#' `nsim` random normal data sets of the same size) or as a fixed `n`.
#' Loadings, rotations, communalities and component scores come from
#' `psych::principal()` (varimax, quartimax, equamax, promax, oblimin or none),
#' so they equal psych's. KMO and Bartlett's test use `psych::KMO()` and
#' `psych::cortest.bartlett()`.
#'
#' Missing values follow `settings`: the `missing_value` code is treated as
#' missing, then cases are dropped (`"casewise"`) or values replaced by the
#' variable mean (`"mean"`).
pl_pca <- function(data, variables = NULL, settings = pl_settings(), spec = NULL,
                   retain = c("eigenvalue", "parallel", "fixed"), n = NULL,
                   rotation = c("varimax", "none", "quartimax", "equamax", "promax", "oblimin"),
                   nsim = 1000L, quantile = 0.95, seed = 123L, scores = TRUE) {
  if (!requireNamespace("psych", quietly = TRUE)) stop("PCA needs the psych package.")
  retain <- match.arg(retain); rotation <- match.arg(rotation)
  if (is.null(variables)) {
    if (is.null(spec)) stop("Give the variables or a model.")
    variables <- unique(unlist(lapply(spec$constructs, `[[`, "indicators")))
  }
  miss <- setdiff(variables, names(data))
  if (length(miss)) stop("Not in the data: ", paste(miss, collapse = ", "))
  if (length(variables) < 2) stop("PCA needs at least two variables.")
  X <- pca_data(data, variables, settings)
  if (rotation %in% c("quartimax", "oblimin") && !requireNamespace("GPArotation", quietly = TRUE))
    stop("This rotation needs the GPArotation package.")
  R <- stats::cor(X)
  if (any(!is.finite(R))) stop("A variable has no variance.")
  p <- ncol(X); N <- nrow(X)
  ev <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  pa <- pca_parallel(N, p, nsim, quantile, seed)
  k <- switch(retain,
    eigenvalue = sum(ev > 1),
    parallel = { above <- ev > pa$quantile; if (above[1]) which(!above)[1] - 1 else 0 },
    fixed = { if (is.null(n) || n < 1 || n > p) stop("n must be between 1 and the number of variables."); as.integer(n) })
  if (is.na(k)) k <- p
  k <- max(1L, as.integer(k))
  eig <- data.frame(component = seq_len(p), eigenvalue = ev, percent = 100 * ev / p,
                    cumulative = 100 * cumsum(ev) / p, parallel_mean = pa$mean,
                    parallel_quantile = pa$quantile, retained = seq_len(p) <= k)
  unrot <- psych::principal(R, nfactors = k, rotate = "none", n.obs = N)
  rot <- if (rotation == "none" || k == 1) unrot else psych::principal(R, nfactors = k, rotate = rotation, n.obs = N)
  lab <- paste0("PC", seq_len(k))
  ld <- function(f) { L <- unclass(f$loadings)[, seq_len(k), drop = FALSE]
    data.frame(variable = variables, stats::setNames(as.data.frame(unname(L)), lab), check.names = FALSE) }
  # variance accounted for by each rotated component; for oblique rotations
  # psych reports the structure-based values, which we keep
  vac <- function(f) { v <- f$Vaccounted
    if (is.null(v)) { s <- colSums(unclass(f$loadings)^2); v <- rbind(`SS loadings` = s, `Proportion Var` = s / p) }
    v <- v[c("SS loadings", "Proportion Var"), seq_len(k), drop = FALSE]
    data.frame(component = lab, ss_loadings = v[1, ], percent = 100 * v[2, ], cumulative = 100 * cumsum(v[2, ]),
               row.names = NULL) }
  phi <- if (!is.null(rot$Phi)) data.frame(component = lab, stats::setNames(as.data.frame(unname(unclass(rot$Phi))), lab),
                                           check.names = FALSE)
  kmo <- psych::KMO(R)
  bt <- suppressWarnings(psych::cortest.bartlett(R, n = N))
  sc <- if (isTRUE(scores)) {
    f <- if (rotation == "none" || k == 1) psych::principal(X, nfactors = k, rotate = "none", scores = TRUE)
         else psych::principal(X, nfactors = k, rotate = rotation, scores = TRUE)
    S <- unclass(f$scores); colnames(S) <- lab; as.data.frame(S)
  }
  structure(list(
    variables = variables, n = N, n_components = k, retain = retain, rotation = rotation,
    nsim = nsim, quantile = quantile, seed = seed,
    eigenvalues = eig,
    loadings = ld(unrot), rotated = if (rotation != "none" && k > 1) ld(rot),
    variance = vac(rot),
    communalities = data.frame(variable = variables, communality = unname(rot$communality),
                               uniqueness = unname(1 - rot$communality)),
    correlations = phi,
    kmo = data.frame(variable = c("Overall", variables), msa = c(kmo$MSA, unname(kmo$MSAi))),
    bartlett = data.frame(chi_square = bt$chisq, df = bt$df, p = bt$p.value),
    scores = sc), class = "pl_pca")
}

pca_data <- function(data, variables, settings) {
  X <- as.data.frame(data[variables])
  if (!all(vapply(X, is.numeric, TRUE))) stop("PCA needs numeric variables.")
  if (!is.na(settings$missing_value))
    X[] <- lapply(X, function(v) { v[!is.na(v) & v == settings$missing_value] <- NA; v })
  if (settings$missing == "casewise") X <- X[stats::complete.cases(X), , drop = FALSE]
  else for (j in names(X)) { m <- is.na(X[[j]]); if (any(m)) X[[j]][m] <- mean(X[[j]], na.rm = TRUE) }
  as.matrix(X)
}

# Horn's parallel analysis: eigenvalues of correlation matrices of random
# normal data with the same number of cases and variables
pca_parallel <- function(N, p, nsim, quantile, seed) {
  if (nsim < 1) return(list(mean = rep(NA_real_, p), quantile = rep(NA_real_, p)))
  old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit(if (!is.null(old)) assign(".Random.seed", old, globalenv()))
  set.seed(seed)
  E <- vapply(seq_len(nsim), function(i) eigen(stats::cor(matrix(stats::rnorm(N * p), N, p)),
                                               symmetric = TRUE, only.values = TRUE)$values, numeric(p))
  E <- matrix(E, nrow = p)
  list(mean = rowMeans(E), quantile = apply(E, 1, stats::quantile, probs = quantile, names = FALSE))
}

#' @export
print.pl_pca <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_pca> %d variables, %d cases, %d components (%s), rotation %s\n",
              length(x$variables), x$n, x$n_components, x$retain, x$rotation))
  print(utils::head(x$eigenvalues[c("component", "eigenvalue", "percent", "cumulative")], max(5, x$n_components)),
        digits = digits, row.names = FALSE)
  invisible(x)
}

#' Scree plot with parallel analysis
pl_plot_pca <- function(pca) {
  e <- pca$eigenvalues; pc <- plot_colors()
  old <- graphics::par(mar = c(4.5, 4.5, 3, 1)); on.exit(graphics::par(old))
  yl <- range(c(0, e$eigenvalue, e$parallel_quantile), na.rm = TRUE)
  graphics::plot(e$component, e$eigenvalue, type = "b", pch = 19, col = pc$main, lwd = 2, ylim = yl,
                 xlab = "Component", ylab = "Eigenvalue", las = 1, bty = "l", xaxt = "n",
                 main = sprintf("Scree plot (%d components retained)", pca$n_components))
  graphics::axis(1, at = e$component)
  leg <- "Observed"; col <- pc$main; lty <- 1
  if (!all(is.na(e$parallel_quantile))) {
    graphics::lines(e$component, e$parallel_quantile, type = "b", pch = 2, col = pc$accent, lwd = 2, lty = 2)
    leg <- c(leg, sprintf("Parallel analysis (%g%% quantile)", 100 * pca$quantile)); col <- c(col, pc$accent); lty <- c(lty, 2)
  }
  graphics::abline(h = 1, col = pc$neutral, lty = 3)
  graphics::abline(v = pca$n_components + 0.5, col = pc$grid, lty = 2)
  graphics::legend("topright", leg, col = col, lwd = 2, lty = lty, bty = "n", inset = 0.02)
  invisible(NULL)
}

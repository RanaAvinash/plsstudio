#' Covariance-based SEM (CB-SEM) and confirmatory factor analysis (CFA)
#'
#' Estimates the model as a common factor model with lavaan (Rosseel,
#' 2012). Constructs become reflective latent variables (`=~`) and
#' single-indicator constructs get a zero error variance. Formative (mode
#' B) constructs are not identified as common factors without further
#' constraints: they stop the estimation unless `formative = "reflective"`
#' (estimate them as reflective). Reflective higher-order constructs become
#' second-order factors. Models with interaction terms or formative
#' higher-order constructs are not supported.
#'
#' * `cfa = TRUE` estimates a confirmatory factor analysis: the
#'   structural paths are dropped and all constructs correlate freely.
#' * `estimator`: ML (default), MLM, MLMVS, MLMV, MLR, GLS, ULS, DWLS or WLS.
#' * `missing`: "listwise" (default), "fiml" (full information ML; ML
#'   only) or "mean" (mean replacement, as in PLS).
#' * `se = "bootstrap"` gives bootstrap standard errors and percentile
#'   intervals from `nboot` subsamples.
#'
#' Results include unstandardised and standardised estimates, R2, total
#' effects, the fit measures (chi-square, scaled and robust versions for
#' robust estimators, CFI, TLI, RMSEA with its interval, SRMR, GFI, AGFI,
#' NFI, AIC, BIC), Cronbach's alpha, composite reliability (rho_c from the
#' standardised loadings), AVE, the Fornell-Larcker criterion, the
#' largest modification indices and diagnostics: admissibility checks
#' (convergence, Heywood cases, standardised loadings above 1, positive
#' definite matrices) and the largest standardised residual correlations
#' (lavaan's `lavResiduals`, Bentler type).
pl_cbsem <- function(spec, data, settings = pl_settings(), cfa = FALSE,
                     estimator = c("ML", "MLM", "MLMVS", "MLMV", "MLR", "GLS", "ULS", "DWLS", "WLS"),
                     missing = c("listwise", "fiml", "mean"), formative = c("stop", "reflective"),
                     meanstructure = FALSE, max_iter = 1000L,
                     se = c("standard", "bootstrap"), nboot = 1000L, alpha = 0.05, seed = 123L) {
  if (!requireNamespace("lavaan", quietly = TRUE)) stop("CB-SEM needs the lavaan package.")
  estimator <- match.arg(estimator); missing <- match.arg(missing); se <- match.arg(se)
  formative <- match.arg(formative)
  if (length(spec$interactions)) stop("CB-SEM for models with interaction terms is not supported.")
  fb <- vapply(spec$constructs, function(k) k$mode == "B" && length(k$indicators) > 1, TRUE)
  if (any(fb) && formative == "stop")
    stop("CB-SEM estimates common factors; these constructs are formative (mode B): ",
         paste(vapply(spec$constructs[fb], `[[`, "", "name"), collapse = ", "),
         ". Set them to mode A, or choose to estimate formative constructs as reflective.")
  if (any(vapply(spec$hocs, function(h) h$type == "formative", TRUE)))
    stop("CB-SEM does not support formative higher-order constructs.")
  if (missing == "fiml" && estimator != "ML") stop("Full information ML (FIML) needs the ML estimator.")
  if (missing == "fiml") meanstructure <- TRUE   # FIML estimates means
  syntax <- cbsem_syntax(spec, cfa)
  set2 <- settings
  set2$missing <- if (missing == "mean") "mean" else "casewise"
  X <- if (missing == "fiml") {
    ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
    pl_validate_spec(spec, data)
    Z <- as.data.frame(data[ind])
    if (!is.na(settings$missing_value))
      Z[] <- lapply(Z, function(v) { v[!is.na(v) & v == settings$missing_value] <- NA; v })
    Z
  } else prepare_data(spec, data, set2)
  if (!is.null(seed)) set.seed(seed)
  fit <- lavaan::sem(model = syntax, data = X, estimator = estimator, meanstructure = meanstructure,
                     missing = if (missing == "fiml") "ml" else "listwise",
                     se = if (se == "bootstrap") "bootstrap" else "default", bootstrap = nboot,
                     control = list(iter.max = max_iter), warn = FALSE)
  if (!lavaan::lavInspect(fit, "converged")) stop("CB-SEM did not converge. Raise the maximum iterations or check the model.")
  level <- 1 - alpha
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE, level = level,
                                   boot.ci.type = if (se == "bootstrap") "perc" else "norm")
  pick <- function(d, cols) { d <- d[cols]; rownames(d) <- NULL; d }
  est_cols <- c("est", "se", "z", "pvalue", "ci.lower", "ci.upper", "std.all")
  nice <- function(d) { names(d) <- sub("^pvalue$", "p", sub("^std.all$", "std", sub("^est$", "estimate", names(d)))); d }
  reg <- pe[pe$op == "~", ]
  paths <- nice(pick(data.frame(from = reg$rhs, to = reg$lhs, reg[est_cols]), c("from", "to", est_cols)))
  ld <- pe[pe$op == "=~", ]
  loadings <- nice(pick(data.frame(construct = ld$lhs, indicator = ld$rhs,
                                   ld[est_cols]), c("construct", "indicator", est_cols)))
  cv <- pe[pe$op == "~~" & pe$lhs != pe$rhs & pe$lhs %in% cbsem_latent(spec) & pe$rhs %in% cbsem_latent(spec), ]
  covs <- nice(pick(data.frame(construct_1 = cv$lhs, construct_2 = cv$rhs, cv[est_cols]),
                    c("construct_1", "construct_2", est_cols)))
  r2v <- lavaan::lavInspect(fit, "r2")
  lat <- cbsem_latent(spec)
  r2 <- data.frame(construct = intersect(names(r2v), lat), r2 = unname(r2v[intersect(names(r2v), lat)]))
  fm <- lavaan::fitMeasures(fit)
  want <- c(chisq = "Chi-square", df = "Degrees of freedom", pvalue = "p (chi-square)",
            chisq.scaled = "Chi-square (scaled)", pvalue.scaled = "p (scaled)",
            chisq.scaling.factor = "Scaling factor", cfi = "CFI", tli = "TLI", cfi.robust = "CFI (robust)",
            tli.robust = "TLI (robust)", rmsea = "RMSEA", rmsea.ci.lower = "RMSEA, CI low",
            rmsea.ci.upper = "RMSEA, CI up", rmsea.pvalue = "RMSEA p (close fit)", rmsea.robust = "RMSEA (robust)",
            srmr = "SRMR", gfi = "GFI", agfi = "AGFI", nfi = "NFI", aic = "AIC", bic = "BIC",
            baseline.chisq = "Null model chi-square", baseline.df = "Null model df", npar = "Parameters",
            ntotal = "Observations")
  have <- intersect(names(want), names(fm))
  fitm <- data.frame(measure = unname(want[have]), value = unname(as.numeric(fm[have])))
  fitm <- fitm[!is.na(fitm$value), ]
  rel <- cbsem_reliability(spec, X, loadings, fit)
  lvcor <- lavaan::lavInspect(fit, "cor.lv")
  fl <- lvcor; diag(fl) <- NA
  rc <- intersect(rel$construct, rownames(fl))
  fl <- fl[rc, rc, drop = FALSE]
  diag(fl) <- sqrt(rel$AVE[match(rc, rel$construct)])
  fl[upper.tri(fl)] <- NA
  tot <- NULL
  if (!cfa && nrow(paths)) {
    B <- matrix(0, length(lat), length(lat), dimnames = list(lat, lat))
    B[cbind(paths$from, paths$to)] <- paths$std
    T <- solve(diag(length(lat)) - B) - diag(length(lat)); dimnames(T) <- list(lat, lat)
    nz <- which(abs(T) > 1e-12, arr.ind = TRUE)
    tot <- data.frame(from = lat[nz[, 1]], to = lat[nz[, 2]], total = T[nz],
                      direct = B[nz], indirect = T[nz] - B[nz])
    tot <- tot[order(match(tot$to, lat), match(tot$from, lat)), ]; rownames(tot) <- NULL
  }
  mi <- tryCatch({
    m <- lavaan::modindices(fit, sort. = TRUE, maximum.number = 20)
    data.frame(lhs = m$lhs, op = m$op, rhs = m$rhs, mi = m$mi, epc = m$epc, sepc_all = m$sepc.all)
  }, error = function(e) NULL)
  structure(list(paths = paths, loadings = loadings, covariances = covs, r2 = r2, fit = fitm,
                 reliability = rel, fornell_larcker = fl, latent_cor = lvcor, total_effects = tot,
                 modindices = mi, diagnostics = cbsem_diagnostics(fit, spec), syntax = syntax, estimator = estimator, missing = missing, cfa = cfa,
                 se = se, nboot = if (se == "bootstrap") nboot, n = lavaan::lavInspect(fit, "nobs"),
                 lavaan = fit),
            class = "pl_cbsem")
}

cbsem_latent <- function(spec) c(spec_names(spec), vapply(spec$hocs, `[[`, "", "name"))

# lavaan model syntax for a pl_spec
cbsem_syntax <- function(spec, cfa = FALSE) {
  lines <- character()
  for (k in spec$constructs) {
    ind <- k$indicators
    if (length(ind) == 1) {
      lines <- c(lines, sprintf("%s =~ 1*%s", k$name, ind), sprintf("%s ~~ 0*%s", ind, ind))
    } else {
      lines <- c(lines, sprintf("%s =~ %s", k$name, paste(ind, collapse = " + ")))
    }
  }
  for (h in spec$hocs)
    lines <- c(lines, sprintf("%s =~ %s", h$name, paste(h$dimensions, collapse = " + ")))
  if (!cfa) {
    E <- spec_edges(spec)
    for (t in unique(E$to)) lines <- c(lines, sprintf("%s ~ %s", t, paste(E$from[E$to == t], collapse = " + ")))
  } else {
    lat <- setdiff(cbsem_latent(spec), unlist(lapply(spec$hocs, `[[`, "dimensions")))
    if (length(lat) > 1) {
      pr <- utils::combn(lat, 2)
      lines <- c(lines, sprintf("%s ~~ %s", pr[1, ], pr[2, ]))
    }
  }
  paste(lines, collapse = "\n")
}

# Cronbach's alpha, composite reliability (rho_c) and AVE of the
# reflective constructs with two or more indicators
cbsem_reliability <- function(spec, X, loadings, fit) {
  out <- list()
  for (k in spec$constructs) {
    if (length(k$indicators) < 2) next
    l <- loadings$std[loadings$construct == k$name]
    th <- 1 - l^2
    S <- stats::cov(X[k$indicators], use = "pairwise.complete.obs")
    p <- length(k$indicators)
    a <- p / (p - 1) * (1 - sum(diag(S)) / sum(S))
    out[[length(out) + 1]] <- data.frame(construct = k$name, cronbach_alpha = a,
                                         rho_c = sum(l)^2 / (sum(l)^2 + sum(th)), AVE = mean(l^2))
  }
  for (h in spec$hocs) {
    if (h$type == "formative") next
    l <- loadings$std[loadings$construct == h$name]
    out[[length(out) + 1]] <- data.frame(construct = h$name, cronbach_alpha = NA_real_,
                                         rho_c = sum(l)^2 / (sum(l)^2 + sum(1 - l^2)), AVE = mean(l^2))
  }
  if (!length(out)) return(data.frame(construct = character(), cronbach_alpha = numeric(), rho_c = numeric(), AVE = numeric()))
  do.call(rbind, out)
}

print.pl_cbsem <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_cbsem> %s, %s estimator, N = %d\n", if (x$cfa) "CFA" else "structural model", x$estimator, x$n))
  f <- x$fit; show <- f$measure %in% c("Chi-square", "Degrees of freedom", "CFI", "TLI", "RMSEA", "SRMR")
  print(f[show, ], digits = digits, row.names = FALSE)
  if (nrow(x$paths)) print(x$paths[c("from", "to", "estimate", "std", "p")], digits = digits, row.names = FALSE)
  invisible(x)
}

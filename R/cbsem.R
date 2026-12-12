#' Covariance-based SEM (CB-SEM) and confirmatory factor analysis (CFA)
#'
#' Estimates the model as a common factor model with lavaan (Rosseel,
#' 2012). Constructs become reflective latent variables (`=~`) and
#' single-indicator constructs get a zero error variance. Formative (mode
#' B) constructs are not identified as common factors without further
#' constraints: they stop the estimation unless `formative = "reflective"`
#' (estimate them as reflective). Reflective higher-order constructs become
#' second-order factors. Models with formative higher-order constructs are
#' not supported.
#'
#' Interaction terms (two-way latent moderation) use product indicators
#' (Marsh, Wen and Hau 2004): `interaction = "dblcent"` (default) builds
#' double-mean-centred products (Lin et al. 2010) and `"rca"` residual-
#' centred ones (Little, Bovaird and Widaman 2006), from all pairs of the
#' two constructs' indicators (`pairs = "all"`) or matched pairs in
#' indicator order (`"matched"`). Products that share an indicator get
#' correlated residuals; with residual centring the interaction is
#' uncorrelated with its exogenous components. Simple slopes are reported
#' at the moderator's mean and +/- 1 latent SD.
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
                     se = c("standard", "bootstrap"), nboot = 1000L, alpha = 0.05, seed = 123L,
                     interaction = c("dblcent", "rca"), pairs = c("all", "matched"),
                     group = NULL, group_levels = NULL) {
  if (!requireNamespace("lavaan", quietly = TRUE)) stop("CB-SEM needs the lavaan package.")
  estimator <- match.arg(estimator); missing <- match.arg(missing); se <- match.arg(se)
  formative <- match.arg(formative); interaction <- match.arg(interaction); pairs <- match.arg(pairs)
  if (cfa) spec <- spec_main_effects(spec)
  fb <- vapply(spec$constructs, function(k) k$mode == "B" && length(k$indicators) > 1, TRUE)
  if (any(fb) && formative == "stop")
    stop("CB-SEM estimates common factors; these constructs are formative (mode B): ",
         paste(vapply(spec$constructs[fb], `[[`, "", "name"), collapse = ", "),
         ". Set them to mode A, or choose to estimate formative constructs as reflective.")
  if (any(vapply(spec$hocs, function(h) h$type == "formative", TRUE)))
    stop("CB-SEM does not support formative higher-order constructs.")
  if (missing == "fiml" && estimator != "ML") stop("Full information ML (FIML) needs the ML estimator.")
  if (missing == "fiml") meanstructure <- TRUE   # FIML estimates means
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
  pi <- cbsem_products(spec, X, interaction, pairs)
  if (length(pi$items)) X <- cbind(X, pi$data)
  syntax <- cbsem_syntax(spec, cfa, pi)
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
  variances <- cbsem_variances(pe, lat, est_cols, nice, pick)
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
  effects <- NULL
  if (!cfa) {
    Es <- spec_edges(spec); sf <- cbsem_safe(spec)
    sname <- function(v) ifelse(v %in% names(sf), sf[v], v)
    Es$from <- sname(Es$from); Es$to <- sname(Es$to); Es$label <- sprintf("pl_b%d", seq_len(nrow(Es)))
    meta <- cbsem_effect_defs(Es)$meta
    if (!is.null(meta)) {
      dp <- pe[pe$op == ":=", ]
      j <- match(meta$name, dp$lhs)
      effects <- nice(pick(data.frame(meta[c("effect", "path", "from", "to")], dp[j, est_cols]),
                           c("effect", "path", "from", "to", est_cols)))
      effects <- effects[order(match(effects$effect, c("Specific indirect", "Total indirect", "Total"))), ]
      rownames(effects) <- NULL
      for (k in names(sf)) effects$path <- gsub(sf[[k]], k, effects$path, fixed = TRUE)
    }
  }
  mga <- NULL; mga_error <- NULL
  if (!is.null(group) && nzchar(group)) {
    mga <- tryCatch(cbsem_multigroup(spec, data, settings, set2, group, group_levels, cfa, estimator, missing,
                                     meanstructure, max_iter, se, nboot, alpha, seed, interaction, pairs),
                    error = function(e) conditionMessage(e))
    if (is.character(mga)) { mga_error <- mga; mga <- NULL }
  }
  slopes <- cbsem_simple_slopes(spec, paths, fit, pi)
  out <- structure(list(paths = paths, loadings = loadings, covariances = covs, variances = variances, r2 = r2, fit = fitm,
                 reliability = rel, fornell_larcker = fl, latent_cor = lvcor, total_effects = tot, effects = effects, mga = mga, mga_error = mga_error,
                 modindices = mi, diagnostics = cbsem_diagnostics(fit, spec), syntax = syntax, estimator = estimator, missing = missing, cfa = cfa,
                 se = se, nboot = if (se == "bootstrap") nboot, n = lavaan::lavInspect(fit, "nobs"),
                 simple_slopes = slopes, interaction = if (length(pi$items)) list(method = interaction, pairs = pairs),
                 lavaan = fit),
            class = "pl_cbsem")
  cbsem_rename(out, pi$safe)
}

# lavaan-safe latent names for interaction terms ("A*B" -> "A_x_B")
cbsem_safe <- function(spec) {
  nm <- vapply(spec$interactions, `[[`, "", "name")
  stats::setNames(make.names(gsub("*", "_x_", nm, fixed = TRUE)), nm)
}

# Product indicators of each interaction term
cbsem_products <- function(spec, X, method, pairs) {
  if (!length(spec$interactions)) return(list(items = list(), data = NULL, safe = character()))
  safe <- cbsem_safe(spec)
  ind_of <- function(n) spec$constructs[[match(n, spec_names(spec))]]$indicators
  cols <- list(); items <- list(); share <- list()
  for (it in spec$interactions) {
    a <- ind_of(it$iv); b <- ind_of(it$moderator)
    pr <- if (pairs == "all") expand.grid(a = a, b = b, stringsAsFactors = FALSE) else {
      k <- min(length(a), length(b)); data.frame(a = a[seq_len(k)], b = b[seq_len(k)], stringsAsFactors = FALSE) }
    nmp <- make.names(paste0(pr$a, "_x_", pr$b))
    ctr <- function(v) v - mean(v, na.rm = TRUE)
    P <- vapply(seq_len(nrow(pr)), function(i) ctr(X[[pr$a[i]]]) * ctr(X[[pr$b[i]]]), numeric(nrow(X)))
    P <- matrix(P, nrow(X)); colnames(P) <- nmp
    if (method == "dblcent") P <- apply(P, 2, ctr) else {
      Z <- cbind(1, as.matrix(X[unique(c(a, b))]))
      ok <- stats::complete.cases(Z, P)
      for (j in seq_len(ncol(P))) { r <- rep(NA_real_, nrow(P)); r[ok] <- stats::lm.fit(Z[ok, , drop = FALSE], P[ok, j])$residuals; P[, j] <- r }
    }
    P <- matrix(P, nrow(X), dimnames = list(NULL, nmp))
    clash <- intersect(nmp, names(X))
    if (length(clash)) stop("Data columns clash with product indicator names: ", paste(clash, collapse = ", "))
    cols[[it$name]] <- as.data.frame(P, check.names = FALSE)
    items[[safe[[it$name]]]] <- nmp
    # pairs of products that share an indicator
    sh <- which(outer(seq_len(nrow(pr)), seq_len(nrow(pr)), function(i, j) i < j & (pr$a[i] == pr$a[j] | pr$b[i] == pr$b[j])), arr.ind = TRUE)
    share[[safe[[it$name]]]] <- if (nrow(sh)) cbind(nmp[sh[, 1]], nmp[sh[, 2]]) else NULL
  }
  list(items = items, data = do.call(cbind, unname(cols)), safe = safe, share = share, method = method)
}

# Simple slopes of each interaction at the moderator's mean and +/- 1 SD
cbsem_simple_slopes <- function(spec, paths, fit, pi) {
  if (!length(spec$interactions)) return(NULL)
  sd_lv <- sqrt(diag(lavaan::lavInspect(fit, "cov.lv")))
  out <- list()
  for (it in spec$interactions) {
    sn <- pi$safe[[it$name]]
    for (t in paths$to[paths$from == sn]) {
      b <- paths$estimate[paths$from == it$iv & paths$to == t]
      g <- paths$estimate[paths$from == sn & paths$to == t]
      if (!length(b)) b <- 0
      s <- sd_lv[[it$moderator]]
      out[[length(out) + 1]] <- data.frame(interaction = it$name, iv = it$iv, moderator = it$moderator, outcome = t,
                                           moderator_level_sd = c(-1, 0, 1), slope = b + g * c(-1, 0, 1) * s)
    }
  }
  if (length(out)) do.call(rbind, out) else NULL
}

# Put the user's interaction names back into every table
cbsem_rename <- function(x, safe) {
  if (!length(safe)) return(x)
  map <- stats::setNames(names(safe), unname(safe))
  ren <- function(v) { i <- match(v, names(map)); ifelse(is.na(i), v, map[i]) }
  for (k in names(x)) {
    v <- x[[k]]
    if (is.list(v) && !is.data.frame(v) && k == "diagnostics") x[[k]] <- cbsem_rename(v, safe)
    else if (is.data.frame(v)) { for (cc in names(v)) if (is.character(v[[cc]])) v[[cc]] <- ren(v[[cc]]); x[[k]] <- v }
    else if (is.matrix(v) && !is.null(dimnames(v))) { dimnames(v) <- lapply(dimnames(v), function(d) if (is.null(d)) d else ren(d)); x[[k]] <- v }
  }
  x
}

# Error and disturbance variances. Indicators get a measurement error term E
# (theta; std = 1 - indicator R2). Endogenous latent variables get a structural
# disturbance e (zeta; std = 1 - R2); exogenous ones have a variance and no
# error term. Fixed parameters (single-item errors fixed to 0) have no SE.
cbsem_variances <- function(pe, lat, est_cols, nice, pick) {
  v <- pe[pe$op == "~~" & pe$lhs == pe$rhs, ]
  if (!nrow(v)) return(NULL)
  endo <- unique(pe$lhs[pe$op == "~" & pe$lhs %in% lat])
  islat <- v$lhs %in% lat
  type <- ifelse(!islat, "Indicator error (E)", ifelse(v$lhs %in% endo, "Disturbance (e)", "Latent variance (exogenous)"))
  term <- character(nrow(v))
  term[!islat] <- paste0("E", seq_len(sum(!islat)))
  dist <- islat & v$lhs %in% endo
  term[dist] <- paste0("e", seq_len(sum(dist)))
  d <- nice(pick(data.frame(type = type, variable = v$lhs, term = term, v[est_cols]),
                 c("type", "variable", "term", est_cols)))
  d$fixed <- !is.finite(d$se) | d$se == 0
  ord <- order(match(d$type, c("Indicator error (E)", "Disturbance (e)", "Latent variance (exogenous)")))
  d <- d[ord, ]; rownames(d) <- NULL
  d
}

# Multigroup CB-SEM: measurement invariance (configural, metric, scalar,
# strict; each compared with the step before by a chi-square difference test,
# scaled for robust estimators, and by changes in CFI and RMSEA) and group
# differences of the structural paths, estimated with the loadings held equal
# (metric invariance) and tested pairwise with Wald tests. Missing values and
# product indicators are handled within each group.
cbsem_multigroup <- function(spec, data, settings, set2, group, levels, cfa, estimator, missing,
                             meanstructure, max_iter, se, nboot, alpha, seed, interaction, pairs) {
  if (!group %in% names(data)) stop("Choose a grouping variable from the data.")
  data <- as.data.frame(data)
  gv <- data[[group]]
  if (!is.na(settings$missing_value)) gv[!is.na(gv) & gv == settings$missing_value] <- NA
  keep <- !is.na(gv)
  if (length(levels)) keep <- keep & as.character(gv) %in% as.character(levels)
  d <- data[keep, , drop = FALSE]; gv <- as.character(gv[keep])
  levs <- if (length(levels)) as.character(levels) else sort(unique(gv))
  levs <- levs[levs %in% gv]
  if (length(levs) < 2) stop("The grouping variable needs at least two groups with data.")
  ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
  parts <- lapply(levs, function(l) {
    dl <- d[gv == l, , drop = FALSE]
    Xl <- if (missing == "fiml") {
      Z <- as.data.frame(dl[ind])
      if (!is.na(settings$missing_value)) Z[] <- lapply(Z, function(v) { v[!is.na(v) & v == settings$missing_value] <- NA; v })
      Z
    } else prepare_data(spec, dl, set2)
    pl <- cbsem_products(spec, Xl, interaction, pairs)
    if (length(pl$items)) Xl <- cbind(Xl, pl$data)
    Xl$.pl_group <- l
    list(X = Xl, pi = pl)
  })
  X <- do.call(rbind, lapply(parts, `[[`, "X")); rownames(X) <- NULL
  pi <- parts[[1]]$pi
  ng <- vapply(levs, function(l) sum(X$.pl_group == l), 1L)
  small <- ng < length(ind) + 1
  if (any(small)) stop("Each group needs more cases than indicators; too few in: ", paste(levs[small], collapse = ", "))
  fitg <- function(syntax, equal, boot = FALSE) {
    if (boot && !is.null(seed)) set.seed(seed)
    f <- lavaan::sem(model = syntax, data = X, group = ".pl_group", group.label = levs, group.equal = equal,
                     estimator = estimator, meanstructure = TRUE,
                     missing = if (missing == "fiml") "ml" else "listwise",
                     se = if (boot) "bootstrap" else "standard", bootstrap = nboot,
                     control = list(iter.max = max_iter), warn = FALSE)
    if (!lavaan::lavInspect(f, "converged")) stop("The multigroup model did not converge (", paste(equal, collapse = ", "), ").")
    f
  }
  plain <- cbsem_syntax(spec, cfa, pi, groups = length(levs))
  steps <- list(Configural = character(), Metric = "loadings", Scalar = c("loadings", "intercepts"),
                Strict = c("loadings", "intercepts", "residuals"))
  fits <- list()
  for (k in names(steps)) fits[[k]] <- tryCatch(fitg(plain, steps[[k]]), error = function(e) conditionMessage(e))
  if (is.character(fits$Configural)) stop(fits$Configural)
  robust <- estimator %in% c("MLM", "MLMVS", "MLMV", "MLR")
  fmv <- function(f, m) { v <- lavaan::fitMeasures(f); nm <- if (robust && paste0(m, ".scaled") %in% names(v)) paste0(m, ".scaled") else m; unname(v[nm]) }
  rows <- list(); prev <- NULL
  for (k in names(steps)) {
    f <- fits[[k]]
    if (is.character(f)) { rows[[k]] <- data.frame(model = k, chisq = NA, df = NA, cfi = NA, rmsea = NA, srmr = NA, d_chisq = NA,
                                                   d_df = NA, p = NA, d_cfi = NA, d_rmsea = NA, note = f); next }
    r <- data.frame(model = k, chisq = fmv(f, "chisq"), df = fmv(f, "df"), cfi = fmv(f, "cfi"), rmsea = fmv(f, "rmsea"),
                    srmr = unname(lavaan::fitMeasures(f)["srmr"]), d_chisq = NA, d_df = NA, p = NA, d_cfi = NA, d_rmsea = NA, note = "")
    if (!is.null(prev)) {
      lrt <- suppressWarnings(lavaan::lavTestLRT(fits[[prev]], f))
      r$d_chisq <- lrt[2, "Chisq diff"]; r$d_df <- lrt[2, "Df diff"]; r$p <- lrt[2, "Pr(>Chisq)"]
      r$d_cfi <- r$cfi - rows[[prev]]$cfi; r$d_rmsea <- r$rmsea - rows[[prev]]$rmsea
      r$note <- if (isTRUE(r$p >= alpha)) "Invariant (chi-square difference not significant)"
                else if (isTRUE(r$d_cfi >= -0.01 && r$d_rmsea <= 0.015)) "Invariant by CFI/RMSEA change (chi-square difference significant)"
                else "Not invariant"
    }
    rows[[k]] <- r; prev <- k
  }
  inv <- do.call(rbind, rows); rownames(inv) <- NULL
  # group paths on the metric-invariance model
  paths <- NULL; diffs <- NULL
  if (!cfa && length(spec_edges(spec)$from)) {
    fm <- fitg(plain, "loadings", boot = se == "bootstrap")
    pe <- lavaan::parameterEstimates(fm, standardized = TRUE, level = 1 - alpha,
                                     boot.ci.type = if (se == "bootstrap") "perc" else "norm")
    reg <- pe[pe$op == "~", ]
    paths <- data.frame(from = reg$rhs, to = reg$lhs, group = levs[reg$group], estimate = reg$est, se = reg$se,
                        p = reg$pvalue, ci.lower = reg$ci.lower, ci.upper = reg$ci.upper, std = reg$std.all,
                        label = reg$label, stringsAsFactors = FALSE)
    base <- unique(sub("_g[0-9]+$", "", paths$label))
    pr <- utils::combn(seq_along(levs), 2)
    out <- list()
    for (b in base) for (j in seq_len(ncol(pr))) {
      i1 <- pr[1, j]; i2 <- pr[2, j]
      a1 <- paths[paths$label == sprintf("%s_g%d", b, i1), ]; a2 <- paths[paths$label == sprintf("%s_g%d", b, i2), ]
      w <- lavaan::lavTestWald(fm, sprintf("%s_g%d == %s_g%d", b, i1, b, i2))
      out[[length(out) + 1]] <- data.frame(from = a1$from, to = a1$to, group_1 = levs[i1], group_2 = levs[i2],
                                           estimate_1 = a1$estimate, estimate_2 = a2$estimate,
                                           difference = a1$estimate - a2$estimate, wald = unname(w$stat), df = unname(w$df),
                                           p = unname(w$p.value), stringsAsFactors = FALSE)
    }
    diffs <- do.call(rbind, out); rownames(diffs) <- NULL
    paths$label <- NULL
  }
  list(group = group, levels = levs, n = stats::setNames(as.integer(ng), levs), invariance = inv,
       paths = paths, differences = diffs, se = se, nboot = if (se == "bootstrap") nboot)
}

cbsem_latent <- function(spec) c(spec_names(spec), vapply(spec$hocs, `[[`, "", "name"), unname(cbsem_safe(spec)))

# lavaan model syntax for a pl_spec
cbsem_syntax <- function(spec, cfa = FALSE, pi = NULL, groups = 0L) {
  lines <- character()
  safe <- cbsem_safe(spec)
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
  if (!is.null(pi)) for (sn in names(pi$items)) {
    lines <- c(lines, sprintf("%s =~ %s", sn, paste(pi$items[[sn]], collapse = " + ")))
    sh <- pi$share[[sn]]
    if (!is.null(sh)) lines <- c(lines, sprintf("%s ~~ %s", sh[, 1], sh[, 2]))
  }
  if (!cfa) {
    E <- spec_edges(spec)
    sname <- function(v) ifelse(v %in% names(safe), safe[v], v)
    E$from <- sname(E$from); E$to <- sname(E$to)
    E$label <- sprintf("pl_b%d", seq_len(nrow(E)))
    # one label per group in multigroup models, so paths are free across groups
    lab <- if (groups > 0) vapply(E$label, function(l) sprintf("c(%s)", paste0(l, "_g", seq_len(groups), collapse = ", ")), "") else E$label
    for (t in unique(E$to)) lines <- c(lines, sprintf("%s ~ %s", t, paste0(lab[E$to == t], "*", E$from[E$to == t], collapse = " + ")))
    if (groups == 0) lines <- c(lines, cbsem_effect_defs(E)$syntax)
    # residual centring makes the interaction orthogonal to its exogenous components
    if (!is.null(pi) && identical(pi$method, "rca")) for (it in spec$interactions)
      for (comp in c(it$iv, it$moderator)) if (!comp %in% E$to) lines <- c(lines, sprintf("%s ~~ 0*%s", safe[[it$name]], comp))
  } else {
    lat <- setdiff(cbsem_latent(spec), unlist(lapply(spec$hocs, `[[`, "dimensions")))
    if (length(lat) > 1) {
      pr <- utils::combn(lat, 2)
      lines <- c(lines, sprintf("%s ~~ %s", pr[1, ], pr[2, ]))
    }
  }
  paste(lines, collapse = "\n")
}

# Indirect and total effects as lavaan defined parameters (:=), so that
# lavaan's standard errors (delta method) or bootstrap (percentile CIs)
# cover them. E: structural edges with from, to and label (safe names).
# Specific indirect effects are all directed paths of two or more steps.
cbsem_effect_defs <- function(E, max_paths = 500) {
  empty <- list(syntax = character(), meta = NULL)
  if (!nrow(E)) return(empty)
  paths <- list()
  walk <- function(node, trail, labs) {
    out <- E[E$from == node, ]
    for (r in seq_len(nrow(out))) {
      nx <- out$to[r]; if (nx %in% trail) next
      t2 <- c(trail, nx); l2 <- c(labs, out$label[r])
      if (length(l2) >= 2 && length(paths) < max_paths) paths[[length(paths) + 1]] <<- list(nodes = t2, labels = l2)
      walk(nx, t2, l2)
    }
  }
  for (n in unique(E$from)) walk(n, n, character())
  meta <- list(); syn <- character()
  for (i in seq_along(paths)) {
    p <- paths[[i]]; nm <- sprintf("pl_ind%d", i)
    syn <- c(syn, sprintf("%s := %s", nm, paste(p$labels, collapse = "*")))
    meta[[length(meta) + 1]] <- data.frame(effect = "Specific indirect", path = paste(p$nodes, collapse = " -> "),
                                           from = p$nodes[1], to = p$nodes[length(p$nodes)], name = nm, stringsAsFactors = FALSE)
  }
  ind <- if (length(meta)) do.call(rbind, meta) else NULL
  pairs <- unique(rbind(E[c("from", "to")], if (!is.null(ind)) ind[c("from", "to")]))
  for (r in seq_len(nrow(pairs))) {
    f <- pairs$from[r]; t <- pairs$to[r]
    dl <- E$label[E$from == f & E$to == t]
    il <- if (!is.null(ind)) ind$name[ind$from == f & ind$to == t] else character()
    if (length(il)) {
      nm <- sprintf("pl_tind%d", r)
      syn <- c(syn, sprintf("%s := %s", nm, paste(il, collapse = " + ")))
      meta[[length(meta) + 1]] <- data.frame(effect = "Total indirect", path = paste(f, "->", t), from = f, to = t, name = nm)
    }
    nm <- sprintf("pl_tot%d", r)
    syn <- c(syn, sprintf("%s := %s", nm, paste(c(dl, il), collapse = " + ")))
    meta[[length(meta) + 1]] <- data.frame(effect = "Total", path = paste(f, "->", t), from = f, to = t, name = nm)
  }
  list(syntax = syn, meta = do.call(rbind, meta))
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

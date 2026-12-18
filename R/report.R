#' Report tables
#'
#' Turns a result (and optional bootstrap) into the named list of tables
#' that the results view, the Excel export and the HTML export all show.

pl_report_tables <- function(res, boot = NULL, predict = NULL, ipma = NULL, mga = NULL, fimix = NULL, pos = NULL,
                             cta = NULL, copula = NULL, nca = NULL, power = NULL, cbsem = NULL, gsca = NULL,
                             regression = NULL, logistic = NULL, process = NULL, pca = NULL, digits = 3) {
  r <- function(d) { num <- vapply(d, is.numeric, TRUE); d[num] <- lapply(d[num], round, digits); d }
  mat <- function(m, first = "") { d <- as.data.frame(m, check.names = FALSE); d <- cbind(stats::setNames(data.frame(rownames(m)), first), d); rownames(d) <- NULL; r(d) }
  wide <- function(d, val) {
    cons <- unique(d$construct)
    out <- data.frame(indicator = d$indicator, check.names = FALSE)
    for (k in cons) out[[k]] <- ifelse(d$construct == k, d[[val]], NA)
    r(out)
  }
  cb_only <- isTRUE(res$cbsem_only)
  if (cb_only) {
    # CB-SEM run on its own: only the CB-SEM tables (and diagnostics, PCA)
    tables <- list("Overview" = data.frame(item = "Analysis",
      value = if (isTRUE(cbsem$cfa)) "CFA (covariance-based)" else "CB-SEM (covariance-based)"))
  } else {
  te <- res$total_effects
  nz <- which(abs(te) > 0, arr.ind = TRUE)
  tables <- list(
    "Overview" = data.frame(
      item = c("Engine", "Observations", "Iterations", "Converged", "Weighting scheme",
               "Max iterations", "Stop criterion", "Missing values"),
      value = c(res$engine, res$n, res$iterations, if (res$converged) "yes" else "no",
                res$settings$weighting_scheme, res$settings$max_iter,
                format(res$settings$stop_criterion), res$settings$missing)),
    "Path coefficients" = r(stats::setNames(res$paths, c("from", "to", "coefficient"))),
    "Total effects" = r(data.frame(from = rownames(te)[nz[, 1]], to = colnames(te)[nz[, 2]], total_effect = te[nz])),
    "R-square" = r(stats::setNames(res$r2, c("construct", "R2", "R2 adjusted"))),
    "f-square" = r(res$f2),
    "Outer loadings" = wide(res$outer_loadings, "value"),
    "Outer weights" = wide(res$outer_weights, "value"),
    "Reliability and validity" = r(stats::setNames(res$reliability,
      c("construct", "mode", "Cronbach's alpha", "rho_A", "rho_C", "AVE"))),
    "HTMT" = mat(res$htmt, "construct"),
    "Fornell-Larcker" = mat(res$fornell_larcker, "construct"),
    "Cross loadings" = mat(res$cross_loadings, "indicator"),
    "Inner VIF" = r(res$vif_inner),
    "Outer VIF" = r(stats::setNames(res$vif_outer, c("construct", "indicator", "VIF"))),
    "Construct correlations" = mat(res$construct_cor, "construct"))
  tables[["Total effects"]] <- tables[["Total effects"]][order(tables[["Total effects"]]$to), ]
  }
  if (!is.null(res$model_fit)) tables[["Model fit"]] <- r(stats::setNames(res$model_fit, c("measure", "saturated model", "estimated model")))
  fb <- boot$fit_boot
  if (!is.null(fb)) tables[["Model fit: bootstrap (HI95, HI99)"]] <- r(stats::setNames(fb$table,
    c("model", "measure", "original", "bootstrap mean", "HI95", "HI99", "p")))
  dg <- res$diagnostics
  if (!is.null(dg)) {
    tables[["Diagnostics: univariate normality"]] <- r(stats::setNames(dg$univariate,
      c("indicator", "skewness", "excess kurtosis", "Shapiro-Wilk W", "Shapiro-Wilk p")))
    if (!is.null(dg$mardia)) tables[["Diagnostics: multivariate normality (Mardia)"]] <- r(dg$mardia)
    if (!is.null(dg$outliers)) {
      o <- dg$outliers[dg$outliers$outlier | seq_len(nrow(dg$outliers)) <= 10, c("case", "row", "mahalanobis_d2", "p", "outlier")]
      tables[[sprintf("Diagnostics: outliers (Mahalanobis, p < %g)", dg$outlier_p)]] <- r(stats::setNames(o,
        c("case", "row", "Mahalanobis D2", "p", "outlier")))
    }
  }
  if (!cb_only && nrow(res$indirect)) {
    tables[["Specific indirect effects"]] <- r(stats::setNames(res$indirect[c("path", "effect")], c("path", "indirect effect")))
    tables[["Total indirect effects"]] <- r(stats::setNames(res$total_indirect, c("from", "to", "total indirect effect")))
  }
  if (!is.null(res$simple_slopes)) {
    tables[["Simple slopes"]] <- r(res$simple_slopes)
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = "Interaction terms",
      value = paste(vapply(res$spec$interactions, function(it)
        sprintf("%s (%s; coefficient on the %s)", it$name, interaction_method_label(it),
                if (is.null(it$method) || it$method == "two_stage") "product of standardised scores"
                else "scale of the product indicators"), ""), collapse = "; ")))
  }
  if (!is.null(res$hoc_stage1)) {
    s1 <- res$hoc_stage1
    locs <- unlist(lapply(Filter(function(h) h$method != "repeated_indicators", res$spec$hocs), `[[`, "dimensions"))
    keep <- function(d) d[d$construct %in% locs, , drop = FALSE]
    tables[["Lower-order: outer loadings"]] <- wide(keep(s1$outer_loadings), "value")
    tables[["Lower-order: outer weights"]] <- wide(keep(s1$outer_weights), "value")
    tables[["Lower-order: reliability and validity"]] <- r(stats::setNames(keep(s1$reliability),
      c("construct", "mode", "Cronbach's alpha", "rho_A", "rho_C", "AVE")))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = "Higher-order constructs",
      value = paste(vapply(res$spec$hocs, function(h) sprintf("%s (%s, %s) of %s", h$name, h$type,
        gsub("_", " ", h$method), paste(h$dimensions, collapse = ", ")), ""), collapse = "; ")))
  } else if (length(res$spec$hocs)) {
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = "Higher-order constructs",
      value = paste(vapply(res$spec$hocs, function(h) sprintf("%s (%s, repeated indicators) of %s", h$name, h$type,
        paste(h$dimensions, collapse = ", ")), ""), collapse = "; ")))
  }
  order_first <- c("Overview", "Path coefficients", "Total effects", "Specific indirect effects",
                   "Total indirect effects", "Simple slopes")
  tables <- tables[c(intersect(order_first, names(tables)), setdiff(names(tables), order_first))]
  if (!is.null(boot)) {
    b <- boot$table
    lab <- sprintf("%g%% CI %s", 100 * (1 - boot$alpha), boot$ci)
    fmt <- function(type) {
      d <- b[b$type == type, setdiff(names(b), "type")]
      names(d)[names(d) %in% c("lower", "upper")] <- paste(lab, c("lower", "upper"))
      r(d)
    }
    tables[["Bootstrap: path coefficients"]] <- fmt("path")
    tables[["Bootstrap: total effects"]] <- fmt("total")
    if (any(b$type == "indirect")) {
      ind <- fmt("indirect"); ind$to <- NULL; names(ind)[1] <- "path"
      tables[["Bootstrap: specific indirect effects"]] <- ind
      tables[["Bootstrap: total indirect effects"]] <- fmt("total_indirect")
    }
    tables[["Bootstrap: outer weights"]] <- fmt("weight")
    tables[["Bootstrap: outer loadings"]] <- fmt("loading")
    tables[["Bootstrap: R-square"]] <- fmt("r2")[-1]
    if (any(b$type == "htmt")) tables[["Bootstrap: HTMT"]] <- fmt("htmt")
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("Bootstrap subsamples", "Valid subsamples", "Confidence interval", "Seed"),
      value = c(boot$nboot, boot$valid, lab, format(boot$seed))))
  }
  if (!is.null(predict)) {
    it <- predict$items
    tables[["PLSpredict: indicators"]] <- r(data.frame(
      construct = it$construct, indicator = it$indicator, `Q2predict` = it$q2_predict,
      `PLS-SEM RMSE` = it$pls_rmse, `PLS-SEM MAE` = it$pls_mae, `PLS-SEM MAPE` = it$pls_mape,
      `LM RMSE` = it$lm_rmse, `LM MAE` = it$lm_mae, `LM MAPE` = it$lm_mape,
      `RMSE PLS-SEM - LM` = it$rmse_diff, `MAE PLS-SEM - LM` = it$mae_diff, check.names = FALSE))
    tables[["PLSpredict: constructs"]] <- r(stats::setNames(predict$constructs, c("construct", "Q2predict", "RMSE", "MAE")))
    if (!is.null(predict$cvpat)) {
      cv <- predict$cvpat
      tables[["CVPAT"]] <- r(data.frame(benchmark = cv$benchmark, construct = cv$construct,
        `PLS-SEM loss` = cv$pls_loss, `Benchmark loss` = cv$benchmark_loss,
        `Average loss difference` = cv$loss_difference, t = cv$t, p = cv$p, check.names = FALSE))
    }
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("PLSpredict folds", "PLSpredict repetitions", "PLSpredict approach", "CVPAT test"),
      value = c(predict$folds, predict$reps,
                if (predict$approach == "EA") "earliest antecedents" else "direct antecedents",
                if (is.null(predict$cvpat)) "not run" else if (predict$cvpat_alternative == "greater")
                  "one-sided (PLS-SEM loss smaller)" else "two-sided")))
  }
  if (!is.null(mga)) {
    tables <- c(tables, mga_tables(mga, r))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("MGA grouping variable", "MGA groups", "MGA bootstrap subsamples per group", "MGA permutations"),
      value = c(mga$group, paste(sprintf("%s (n = %d)", mga$sizes$group, mga$sizes$n), collapse = ", "),
                mga$nboot, mga$nperm)))
  }
  if (!is.null(fimix)) {
    tables[["FIMIX: fit indices"]] <- r(fimix$fit)
    sz <- do.call(rbind, lapply(fimix$solutions, function(s) data.frame(K = s$K, segment = seq_len(s$K),
      proportion = s$proportions, `cases (largest posterior)` = s$sizes, check.names = FALSE)))
    if (!is.null(sz)) {
      tables[["FIMIX: segment sizes"]] <- r(sz)
      tables[["FIMIX: path coefficients"]] <- r(do.call(rbind, lapply(fimix$solutions, function(s) cbind(K = s$K, s$paths))))
      tables[["FIMIX: R-square"]] <- r(do.call(rbind, lapply(fimix$solutions, function(s) cbind(K = s$K, s$r2))))
    }
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(item = c("FIMIX segments tried", "FIMIX starts per K"),
      value = c(paste(fimix$K, collapse = ", "), fimix$nstart)))
  }
  if (!is.null(pos)) {
    tables[["POS: segments"]] <- r(data.frame(segment = seq_len(pos$K), cases = pos$sizes, share = pos$sizes / pos$n,
      `sum of R2` = vapply(pos$segments, function(s) sum(s$r2$r2), 0), check.names = FALSE))
    tables[["POS: path coefficients"]] <- r(do.call(rbind, lapply(seq_len(pos$K), function(k)
      cbind(segment = k, pos$segments[[k]]$paths[c("from", "to", "coef")]))))
    tables[["POS: R-square"]] <- r(do.call(rbind, lapply(seq_len(pos$K), function(k)
      cbind(segment = k, pos$segments[[k]]$r2))))
    tables[["POS: segment membership"]] <- data.frame(case = seq_along(pos$assignment), segment = pos$assignment)
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("POS segments", "POS objective (sum of R2 over segments)", "POS starts"),
      value = c(pos$K, sprintf("%.3f", pos$objective), pos$nstart)))
  }
  if (!is.null(cta)) {
    tables[["CTA: summary"]] <- cta$summary
    d <- cta$details
    tables[["CTA: tetrads"]] <- r(data.frame(construct = d$construct, tetrad = d$tetrad, original = d$original,
      `bootstrap mean` = d$mean, sd = d$sd, t = d$t, p = d$p,
      `CI low (Bonferroni)` = d$lower_adj, `CI up (Bonferroni)` = d$upper_adj,
      `excludes zero` = ifelse(d$excludes_zero, "yes", "no"), check.names = FALSE))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(item = c("CTA subsamples", "CTA skipped (fewer than 4 indicators)"),
      value = c(cta$nboot, if (length(cta$skipped)) paste(cta$skipped, collapse = ", ") else "none")))
  }
  if (!is.null(copula)) {
    tables[["Gaussian copulas: normality"]] <- r(stats::setNames(copula$normality,
      c("construct", "Shapiro-Wilk p", "Cramer-von Mises p", "skewness")))
    tables[["Gaussian copulas: models"]] <- r(copula$results)
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(item = "Gaussian copula subsamples", value = copula$nboot))
  }
  if (!is.null(nca)) {
    e <- nca$effects
    tables[["NCA: effect sizes"]] <- r(data.frame(condition = e$condition, ceiling = e$ceiling,
      `effect size d` = e$effect_size, size = e$size, `ceiling zone` = e$ceiling_zone,
      `ceiling accuracy (%)` = e$accuracy, slope = e$slope, intercept = e$intercept, p = e$p,
      necessary = e$necessary, check.names = FALSE))
    for (cl in names(nca$bottlenecks)) {
      b <- nca$bottlenecks[[cl]]
      tables[[paste0("NCA: bottlenecks (", cl, ")")]] <- data.frame(lapply(b, function(v) if (is.numeric(v)) round(v, digits) else v),
                                                                     check.names = FALSE)
    }
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("NCA outcome", "NCA scores", "NCA scope", "NCA permutations"),
      value = c(nca$target, nca$scores_type, nca$scope, nca$nperm)))
  }
  if (!is.null(cbsem)) {
    lab <- if (cbsem$cfa) "CFA" else "CB-SEM"
    ci <- function(d) { names(d)[names(d) == "ci.lower"] <- "CI low"; names(d)[names(d) == "ci.upper"] <- "CI up"
                        names(d)[names(d) == "std"] <- "standardized"; d }
    tables[[paste0(lab, ": model fit")]] <- data.frame(measure = cbsem$fit$measure,
      value = ifelse(cbsem$fit$measure %in% c("Degrees of freedom", "Null model df", "Parameters", "Observations"),
                     sprintf("%.0f", cbsem$fit$value),
                     sprintf("%.3f", cbsem$fit$value)))
    if (nrow(cbsem$paths)) tables[[paste0(lab, ": path coefficients")]] <- r(ci(cbsem$paths))
    tables[[paste0(lab, ": loadings")]] <- r(ci(cbsem$loadings))
    if (nrow(cbsem$r2)) tables[[paste0(lab, ": R-square")]] <- r(cbsem$r2)
    if (!is.null(cbsem$total_effects)) tables[[paste0(lab, ": total effects (standardized)")]] <- r(cbsem$total_effects)
    if (!is.null(cbsem$effects) && nrow(cbsem$effects)) {
      ef <- cbsem$effects; ef$from <- NULL; ef$to <- NULL
      how <- if (identical(cbsem$se, "bootstrap")) sprintf("bootstrap, %d subsamples", cbsem$nboot) else "delta method"
      for (ty in c("Specific indirect", "Total indirect", "Total")) {
        d <- ef[ef$effect == ty, setdiff(names(ef), "effect")]
        if (nrow(d)) tables[[sprintf("%s: %s effects (%s)", lab, tolower(ty), how)]] <- r(ci(d))
      }
    }
    tables[[paste0(lab, ": reliability and validity")]] <- r(stats::setNames(cbsem$reliability,
      c("construct", "Cronbach's alpha", "composite reliability (rho_c)", "AVE")))
    tables[[paste0(lab, ": Fornell-Larcker")]] <- mat(cbsem$fornell_larcker, "construct")
    tables[[paste0(lab, ": latent variable correlations")]] <- mat(cbsem$latent_cor, "construct")
    if (nrow(cbsem$covariances)) tables[[paste0(lab, ": latent covariances")]] <- r(ci(cbsem$covariances))
    if (!is.null(cbsem$variances) && nrow(cbsem$variances))
      tables[[paste0(lab, ": error variances (E, e)")]] <- r(ci(cbsem$variances))
    if (!is.null(cbsem$modindices)) tables[[paste0(lab, ": modification indices")]] <- r(cbsem$modindices)
    if (!is.null(cbsem$simple_slopes)) tables[[paste0(lab, ": simple slopes")]] <- r(stats::setNames(cbsem$simple_slopes,
      c("interaction", "independent", "moderator", "outcome", "moderator level (SD)", "slope (unstandardized)")))
    mg <- cbsem$mga
    if (!is.null(mg)) {
      ml <- paste(lab, "MGA")
      tables[[paste0(ml, ": groups")]] <- data.frame(group = names(mg$n), observations = unname(mg$n))
      tables[[paste0(ml, ": measurement invariance")]] <- r(stats::setNames(mg$invariance,
        c("model", "chi-square", "df", "CFI", "RMSEA", "SRMR", "chi-square difference", "df difference", "p", "CFI change", "RMSEA change", "conclusion")))
      if (!is.null(mg$paths)) tables[[paste0(ml, ": path coefficients by group")]] <- r(ci(mg$paths))
      if (!is.null(mg$differences)) tables[[paste0(ml, ": path differences (Wald test)")]] <- r(stats::setNames(mg$differences,
        c("from", "to", "group 1", "group 2", "estimate 1", "estimate 2", "difference", "Wald chi-square", "df", "p")))
    }
    cd <- cbsem$diagnostics
    if (!is.null(cd)) {
      tables[[paste0(lab, ": admissibility checks")]] <- cd$checks
      if (!is.null(cd$residuals)) tables[[paste0(lab, ": largest residual correlations")]] <- r(stats::setNames(cd$residuals,
        c("indicator 1", "indicator 2", "residual correlation", "standardized residual (z)", "|z| > 2.58")))
      if (!is.null(cd$residual_summary)) tables[[paste0(lab, ": residual summary")]] <- r(cd$residual_summary)
    }
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c(paste(lab, "estimator"), paste(lab, "missing values"), paste(lab, "observations"), paste(lab, "standard errors"),
               if (!is.null(cbsem$interaction)) paste(lab, "interaction terms"),
               if (!is.null(cbsem$mga)) paste(lab, "multigroup analysis"),
               if (!is.null(cbsem$mga_error)) paste(lab, "multigroup analysis not run")),
      value = c(cbsem$estimator, cbsem$missing, cbsem$n,
                if (cbsem$se == "bootstrap") sprintf("bootstrap (%d)", cbsem$nboot) else "standard",
                if (!is.null(cbsem$interaction)) sprintf("%s product indicators, %s pairs",
                  c(dblcent = "double-mean-centred", rca = "residual-centred")[[cbsem$interaction$method]], cbsem$interaction$pairs),
                if (!is.null(cbsem$mga)) sprintf("by %s (%s); paths compared with loadings held equal", cbsem$mga$group,
                                                  paste(cbsem$mga$levels, collapse = ", ")),
                if (!is.null(cbsem$mga_error)) cbsem$mga_error)))
  }
  if (!is.null(gsca)) {
    bn <- function(d) { names(d)[names(d) == "boot_mean"] <- "bootstrap mean"; names(d)[names(d) == "lower"] <- "CI low"
                        names(d)[names(d) == "upper"] <- "CI up"; d }
    tables[["GSCA: model fit"]] <- r(bn(gsca$fit))
    tables[["GSCA: path coefficients"]] <- r(bn(gsca$paths))
    tables[["GSCA: weights"]] <- r(bn(gsca$weights))
    tables[["GSCA: loadings"]] <- r(bn(gsca$loadings))
    tables[["GSCA: R-square"]] <- r(gsca$r2)
    tables[["GSCA: total effects"]] <- r(bn(gsca$total_effects))
    if (!is.null(gsca$reliability)) tables[["GSCA: reliability and validity"]] <- r(stats::setNames(gsca$reliability,
      c("construct", "Cronbach's alpha", "composite reliability (rho_c)", "AVE")))
    tables[["GSCA: construct correlations"]] <- mat(gsca$latent_cor, "construct")
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("GSCA iterations", "GSCA bootstrap subsamples"), value = c(gsca$iterations, gsca$nboot)))
  }
  ci2 <- function(d) { names(d)[names(d) == "lower"] <- "CI low"; names(d)[names(d) == "upper"] <- "CI up"
                       names(d)[names(d) == "boot_se"] <- "bootstrap SE"; d }
  if (!is.null(regression)) {
    tables[["Regression: summary"]] <- r(regression$summary)
    tables[["Regression: coefficients"]] <- r(ci2(regression$coefficients))
    tables[["Regression: ANOVA"]] <- r(regression$anova)
    tables[["Regression: collinearity (VIF)"]] <- r(regression$collinearity)
    tables[["Regression: condition indices"]] <- r(regression$condition)
    tables[["Regression: predictions and residuals"]] <- r(regression$predictions)
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(item = c("Regression variables", "Regression data metric", "Regression standard errors"),
      value = c(regression$scores, regression$metric, regression$se_type)))
  }
  if (!is.null(logistic)) {
    tables[["Logistic: model fit"]] <- r(logistic$fit)
    tables[["Logistic: coefficients"]] <- r(ci2(logistic$coefficients))
    tables[["Logistic: confusion matrix"]] <- r(logistic$confusion)
    tables[["Logistic: classification"]] <- r(logistic$classification)
    tables[["Logistic: cutoffs"]] <- r(logistic$cutoffs)
    tables[["Logistic: predictions"]] <- r(logistic$predictions)
  }
  if (!is.null(process)) {
    tables[["PROCESS: equations"]] <- r(ci2(process$equations))
    if (!is.null(process$effects)) tables[["PROCESS: direct and indirect effects"]] <- r(ci2(process$effects))
    if (!is.null(process$index)) tables[["PROCESS: index of moderated mediation"]] <- r(ci2(process$index))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(item = c("PROCESS data metric", "PROCESS bootstrap subsamples"),
      value = c(process$metric, process$nboot)))
  }
  if (!is.null(pca)) {
    tables[["PCA: eigenvalues"]] <- r(stats::setNames(pca$eigenvalues, c("component", "eigenvalue", "% of variance",
      "cumulative %", "parallel analysis (mean)", sprintf("parallel analysis (%g%%)", 100 * pca$quantile), "retained")))
    tables[["PCA: loadings"]] <- r(pca$loadings)
    if (!is.null(pca$rotated)) tables[[sprintf("PCA: rotated loadings (%s)", pca$rotation)]] <- r(pca$rotated)
    tables[["PCA: explained variance"]] <- r(stats::setNames(pca$variance, c("component", "sum of squared loadings", "% of variance", "cumulative %")))
    tables[["PCA: communalities"]] <- r(pca$communalities)
    if (!is.null(pca$correlations)) tables[["PCA: component correlations"]] <- r(pca$correlations)
    tables[["PCA: KMO and Bartlett"]] <- r(rbind(
      data.frame(test = paste("KMO measure of sampling adequacy:", pca$kmo$variable), statistic = pca$kmo$msa, df = NA, p = NA),
      data.frame(test = "Bartlett's test of sphericity", statistic = pca$bartlett$chi_square, df = pca$bartlett$df, p = pca$bartlett$p)))
    if (!is.null(pca$scores)) tables[["PCA: component scores"]] <- r(cbind(case = seq_len(nrow(pca$scores)), pca$scores))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("PCA components retained", "PCA retention rule", "PCA rotation"),
      value = c(pca$n_components, pca$retain, pca$rotation)))
  }
  if (!is.null(power)) {
    nice <- function(d, map) { names(d) <- ifelse(names(d) %in% names(map), map[names(d)], names(d)); d }
    fl <- stats::setNames(sprintf("N for %s f2 (%.2f)", names(power$f2), power$f2), paste0("n_", names(power$f2)))
    tables[["Power: equations"]] <- r(nice(power$equations, c(fl, r2 = "R2", f2 = "f2 (model)",
      n_required = "N required (model f2)", power = "power at N")))
    if (!is.null(power$paths)) tables[["Power: paths"]] <- r(nice(power$paths, c(n_required_f2 = "N required (f2 test)",
      n_required_isr = "N required (inverse square root)", power_f2 = "power (f2 test)", power_isr = "power (inverse square root)")))
    if (!is.null(power$isr)) tables[["Power: inverse square root"]] <- r(nice(power$isr, c(pmin = "smallest path |beta|",
      z_sum = "z(1-alpha) + z(power)", n_min = "minimum N", power_at_n = "power at N")))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("Power: significance level", "Power: target power"), value = c(power$alpha, power$power)))
  }
  if (!is.null(ipma)) {
    tables[["IPMA: constructs"]] <- r(data.frame(construct = ipma$constructs$construct,
      `Importance (unstandardised total effect)` = ipma$constructs$importance,
      `Standardised total effect` = ipma$constructs$importance_std,
      `Performance (0-100)` = ipma$constructs$performance, check.names = FALSE))
    tables[["IPMA: indicators"]] <- r(data.frame(construct = ipma$indicators$construct, indicator = ipma$indicators$indicator,
      `Rescaled outer weight` = ipma$indicators$rescaled_weight, Importance = ipma$indicators$importance,
      `Performance (0-100)` = ipma$indicators$performance, check.names = FALSE))
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("IPMA target", "IPMA target performance", "IPMA predecessors", "IPMA indicator ranges"),
      value = c(ipma$target, sprintf("%.1f", ipma$target_performance),
                if (ipma$predecessors == "all") "direct and indirect" else "direct only",
                if (ipma$scale_source == "observed") "observed minimum and maximum" else
                  paste(unique(sprintf("%g to %g", ipma$scale$min, ipma$scale$max)), collapse = ", "))))
    if (length(ipma$negative_weights)) tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = "IPMA warning", value = paste("Negative outer weights for", paste(ipma$negative_weights, collapse = ", "))))
  }
  tables
}

mga_tables <- function(mga, r) {
  out <- list()
  out[["MGA: groups"]] <- data.frame(group = mga$sizes$group, n = mga$sizes$n,
    R2 = vapply(mga$fits, function(f) paste(sprintf("%s %.3f", f$r2$construct, f$r2$r2), collapse = ", "), ""))
  cmp <- mga$comparisons
  lab <- c(path = "path coefficients", total = "total effects", indirect = "specific indirect effects",
           total_indirect = "total indirect effects", loading = "outer loadings", weight = "outer weights", r2 = "R-square")
  for (ty in intersect(names(lab), unique(cmp$type))) {
    d <- cmp[cmp$type == ty, setdiff(names(cmp), "type")]
    if (ty %in% c("loading", "weight")) names(d)[names(d) == "from"] <- "construct"
    if (ty %in% c("loading", "weight")) names(d)[names(d) == "to"] <- "indicator"
    if (ty == "r2") d$from <- NULL
    if (ty == "indirect") { d$to <- NULL; names(d)[names(d) == "from"] <- "path" }
    nm <- c(group1 = "Group 1", group2 = "Group 2", difference = "Difference (1 - 2)",
            p_mga = "PLS-MGA p (1-tailed, 1 > 2)", p_mga_2 = "PLS-MGA p (2-tailed)",
            t_parametric = "Parametric t", p_parametric = "Parametric p",
            t_welch = "Welch t", df_welch = "Welch df", p_welch = "Welch p",
            perm_mean = "Permutation mean difference", perm_lower = "Permutation 2.5%",
            perm_upper = "Permutation 97.5%", p_permutation = "Permutation p")
    i <- names(d) %in% names(nm); names(d)[i] <- nm[names(d)[i]]
    out[[paste("MGA:", lab[[ty]])]] <- r(d)
  }
  if (!is.null(mga$micom)) {
    s2 <- mga$micom$step2
    out[["MICOM: step 2"]] <- r(data.frame(comparison = s2$comparison, construct = s2$construct,
      `Original correlation c` = s2$c, `5% quantile` = s2$q5, `Permutation p` = s2$p,
      `Compositional invariance` = ifelse(s2$invariant, "yes", "no"), check.names = FALSE))
    s3 <- mga$micom$step3
    out[["MICOM: step 3"]] <- r(data.frame(comparison = s3$comparison, construct = s3$construct,
      `Mean difference` = s3$mean_diff, `Mean 2.5%` = s3$mean_lower, `Mean 97.5%` = s3$mean_upper,
      `Mean p` = s3$mean_p, `Equal mean` = ifelse(s3$mean_equal, "yes", "no"),
      `Log variance ratio` = s3$logvar_diff, `Variance 2.5%` = s3$var_lower, `Variance 97.5%` = s3$var_upper,
      `Variance p` = s3$var_p, `Equal variance` = ifelse(s3$var_equal, "yes", "no"), check.names = FALSE))
  }
  out
}

# Excel sheet names: at most 31 characters, none of : \\ / ? * [ ]
sheet_name <- function(x) {
  for (ch in c(":", "\\", "/", "?", "*", "[", "]")) x <- gsub(ch, " -", x, fixed = TRUE)
  substr(gsub("\\s+", " ", x), 1, 31)
}

pl_export_excel <- function(tables, file) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Package openxlsx is not installed.")
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", border = "bottom")
  for (nm in names(tables)) {
    sheet <- sheet_name(nm)
    openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, tables[[nm]], headerStyle = hs, keepNA = FALSE)
    openxlsx::setColWidths(wb, sheet, seq_along(tables[[nm]]), "auto")
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

pl_export_html <- function(tables, file, title = "PLS-SEM report") {
  esc <- function(x) { x <- as.character(x); x[is.na(x)] <- ""
    x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
  tab <- function(d) paste0("<table><thead><tr>", paste0("<th>", esc(names(d)), "</th>", collapse = ""),
    "</tr></thead><tbody>", paste0(apply(d, 1, function(row)
      paste0("<tr>", paste0("<td>", esc(row), "</td>", collapse = ""), "</tr>")), collapse = ""), "</tbody></table>")
  body <- paste0(vapply(names(tables), function(nm)
    paste0("<section><h2>", esc(nm), "</h2>", tab(tables[[nm]]), "</section>"), ""), collapse = "\n")
  css <- "body{font-family:system-ui,sans-serif;margin:2rem auto;max-width:1100px;color:#1f2937}
h1{font-size:1.6rem}h2{font-size:1.1rem;margin-top:2rem;color:#0f766e}
table{border-collapse:collapse;font-size:.85rem;margin-top:.5rem}
th,td{padding:.3rem .7rem;border-bottom:1px solid #e5e7eb;text-align:right}
th:first-child,td:first-child,th:nth-child(2),td:nth-child(2){text-align:left}
th{background:#f0fdfa}"
  writeLines(c("<!DOCTYPE html><html><head><meta charset='utf-8'>",
               paste0("<title>", esc(title), "</title><style>", css, "</style></head><body>"),
               paste0("<h1>", esc(title), "</h1><p>Created ", format(Sys.time(), "%Y-%m-%d %H:%M"), " with plsstudio.</p>"),
               body, "</body></html>"), file)
  invisible(file)
}

#' Simple slope plot: outcome against the independent construct at
#' moderator levels -1 SD, mean and +1 SD (all in standard deviations)
pl_plot_slopes <- function(slopes) {
  groups <- split(slopes, paste(slopes$interaction, slopes$outcome))
  old <- graphics::par(mfrow = c(1, length(groups)), mar = c(4.5, 4.5, 3, 1))
  on.exit(graphics::par(old))
  pc <- plot_colors(); cols <- c(pc$accent, pc$neutral, pc$main)
  for (g in groups) {
    x <- c(-2, 2)
    ylim <- range(sapply(seq_len(nrow(g)), function(i) g$intercept[i] + x * g$slope[i]))
    graphics::plot(NA, xlim = x, ylim = ylim, xlab = g$iv[1], ylab = g$outcome[1],
                   main = paste("Moderator:", g$moderator[1]), las = 1, bty = "l")
    graphics::abline(h = 0, v = 0, col = pc$grid)
    for (i in seq_len(nrow(g))) graphics::lines(x, g$intercept[i] + x * g$slope[i], col = cols[i], lwd = 2.5)
    graphics::legend("topleft", bty = "n", lwd = 2.5, col = cols,
                     legend = sprintf("%s at %+g SD (slope %.3f)", g$moderator, g$moderator_level_sd, g$slope))
  }
  invisible(NULL)
}

# Calculation settings and results report

mod_run_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_columns(
    col_widths = c(4, 4, 4),
    shiny::div(pls_only(ns, bslib::card(bslib::card_header("PLS-SEM algorithm"),
      shiny::selectInput(ns("scheme"), "Weighting scheme", c("Path" = "path", "Factorial" = "factorial", "Centroid" = "centroid")),
      shiny::numericInput(ns("max_iter"), "Maximum iterations", 3000, min = 10, step = 100),
      shiny::selectInput(ns("stop"), "Stop criterion", c("1e-7" = 7, "1e-6" = 6, "1e-5" = 5, "1e-8" = 8), selected = 7),
      shiny::selectInput(ns("missing"), "Missing values", c("Mean replacement" = "mean", "Casewise deletion" = "casewise")),
      shiny::selectInput(ns("engine"), "Engine", c("Native" = "native", "seminr" = "seminr", "cSEM" = "cSEM")),
      shiny::checkboxInput(ns("consistent"), "Consistent PLS (PLSc) for mode A constructs", FALSE))),
    pls_only(ns, bslib::card(bslib::card_header("Importance-performance map (IPMA)"),
      shiny::checkboxInput(ns("ipma"), "Run IPMA", FALSE),
      shiny::selectInput(ns("ipma_target"), "Target construct", choices = NULL),
      shiny::selectInput(ns("ipma_pred"), "Predecessors", c("All direct and indirect" = "all", "Direct only" = "direct")),
      shiny::radioButtons(ns("ipma_range"), "Indicator ranges", c("Observed minimum and maximum" = "observed", "Fixed scale" = "fixed")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'fixed'", ns("ipma_range")),
        shiny::div(class = "d-flex gap-2",
          shiny::numericInput(ns("ipma_min"), "Scale minimum", 1),
          shiny::numericInput(ns("ipma_max"), "Scale maximum", 7))),
      shiny::helpText("Set the theoretical range (for example 1 to 7) whenever all indicators share one."))),
    pls_only(ns, bslib::card(bslib::card_header("Multigroup analysis (MGA and MICOM)"),
      shiny::checkboxInput(ns("mga"), "Run multigroup analysis", FALSE),
      shiny::selectInput(ns("mga_group"), "Grouping variable", choices = NULL),
      shiny::selectizeInput(ns("mga_levels"), "Groups to compare", choices = NULL, multiple = TRUE),
      shiny::numericInput(ns("mga_nperm"), "Permutations", 1000, min = 100, step = 500),
      shiny::helpText("Every pair of groups is compared. Group bootstraps use the subsamples, seed and workers set under Bootstrapping."))),
    pls_only(ns, bslib::card(bslib::card_header("Latent class segmentation"),
      shiny::checkboxInput(ns("fimix"), "Run FIMIX-PLS", FALSE),
      shiny::sliderInput(ns("fimix_k"), "Numbers of segments to compare", min = 2, max = 8, value = c(2, 4), step = 1),
      shiny::checkboxInput(ns("pos"), "Run PLS-POS", FALSE),
      shiny::numericInput(ns("pos_k"), "PLS-POS segments", 2, min = 2, max = 8),
      shiny::numericInput(ns("seg_starts"), "Random starts", 10, min = 1, max = 100),
      shiny::helpText("Uses the random seed from Bootstrapping. PLS-POS re-estimates the model for every move and can take a few minutes."))),
    pls_only(ns, bslib::card(bslib::card_header("Tetrads and endogeneity"),
      shiny::checkboxInput(ns("cta"), "Confirmatory tetrad analysis (CTA-PLS)", FALSE),
      shiny::checkboxInput(ns("copula"), "Endogeneity test with Gaussian copulas", FALSE),
      shiny::helpText("Both use the subsamples, significance level and seed from Bootstrapping. CTA tests constructs with four or more indicators."))),
    bslib::card(bslib::card_header("CB-SEM and CFA"),
      shiny::conditionalPanel(sprintf("input['%s'] == 'pls'", ns("method")),
        shiny::checkboxInput(ns("cbsem"), "Also run covariance-based SEM alongside PLS-SEM", FALSE)),
      shiny::radioButtons(ns("cb_model"), "Model", c("Structural model (CB-SEM)" = "sem", "Confirmatory factor analysis (CFA)" = "cfa")),
      shiny::selectInput(ns("cb_estimator"), "Estimator", c("ML", "MLM", "MLMVS", "MLMV", "MLR", "GLS", "ULS", "DWLS", "WLS")),
      shiny::selectInput(ns("cb_missing"), "Missing values", c("Casewise deletion" = "listwise",
        "Full information ML (FIML)" = "fiml", "Mean replacement" = "mean")),
      shiny::numericInput(ns("cb_iter"), "Maximum iterations", 1000, min = 10, step = 100),
      shiny::checkboxInput(ns("cb_mean"), "Estimate mean structure", FALSE),
      shiny::checkboxInput(ns("cb_formative"), "Estimate formative (mode B) constructs as reflective", FALSE),
      shiny::checkboxInput(ns("cb_boot"), "Bootstrap standard errors and indirect effects", FALSE),
      shiny::helpText("Paths, loadings, variances and the specific indirect, total indirect and total effects get bootstrap SEs and percentile CIs. Without it, effects use the delta method."),
      shiny::conditionalPanel(sprintf("input['%s']", ns("cb_boot")),
        shiny::div(class = "d-flex gap-2",
          shiny::numericInput(ns("cb_nboot"), "Subsamples", 1000, min = 100, step = 500),
          shiny::numericInput(ns("cb_seed"), "Random seed", 123))),
      shiny::checkboxInput(ns("cb_mga"), "Multigroup analysis and measurement invariance", FALSE),
      shiny::conditionalPanel(sprintf("input['%s']", ns("cb_mga")),
        shiny::selectInput(ns("cb_group"), "Grouping variable", choices = NULL),
        shiny::selectizeInput(ns("cb_levels"), "Groups to compare", choices = NULL, multiple = TRUE),
        shiny::helpText("Tests configural, metric, scalar and strict invariance, then compares every path between each pair of groups with the loadings held equal.")),
      shiny::selectInput(ns("cb_inter"), "Interaction terms (latent moderation)", c("Double-mean-centred product indicators" = "dblcent",
        "Residual-centred product indicators" = "rca")),
      shiny::selectInput(ns("cb_pairs"), "Product indicators from", c("All pairs of indicators" = "all", "Matched pairs" = "matched")),
      shiny::helpText("Common factor model estimated with lavaan. Choose CB-SEM under Run to estimate it on its own, without PLS-SEM. Formative constructs need PLS-SEM (or estimating them as reflective).")),
    pls_only(ns, bslib::card(bslib::card_header("GSCA"),
      shiny::checkboxInput(ns("gsca"), "Run generalized structured component analysis (GSCA)", FALSE),
      shiny::checkboxInput(ns("gsca_boot"), "Bootstrap inference (subsamples, significance level and seed from Bootstrapping)", TRUE),
      shiny::numericInput(ns("gsca_iter"), "Maximum iterations", 3000, min = 10, step = 100),
      shiny::helpText("Mode A constructs get loadings in the criterion (reflective), mode B constructs do not (formative). Starting weights +1, stop criterion 1e-7."))),
    pls_only(ns, bslib::card(bslib::card_header("Regression and PROCESS"),
      shiny::checkboxInput(ns("regression"), "Linear regression of each endogenous construct", FALSE),
      shiny::checkboxInput(ns("process"), "Path analysis with indirect and conditional effects (PROCESS)", FALSE),
      shiny::checkboxInput(ns("logistic"), "Logistic regression", FALSE),
      shiny::selectInput(ns("logit_target"), "Binary outcome (logistic)", choices = NULL),
      shiny::selectInput(ns("reg_scores"), "Variables", c("Mean of the indicators" = "mean", "PLS construct scores" = "pls")),
      shiny::selectInput(ns("reg_metric"), "Data metric", c("Unstandardized" = "unstandardized",
        "Mean-centered" = "mean_centered", "Standardized" = "standardized")),
      shiny::selectInput(ns("reg_se"), "Standard errors", c("Classic OLS" = "classic", "HC0" = "HC0", "HC3" = "HC3", "HC4" = "HC4")),
      shiny::selectInput(ns("reg_probe"), "Moderator values (PROCESS)", c("16th, 50th and 84th percentiles" = "percentiles",
        "Mean and +/- 1 SD" = "sd")),
      shiny::helpText("Interaction terms become products of the variables. PROCESS uses the subsamples, significance level and seed from Bootstrapping."))),
    bslib::card(bslib::card_header("Principal component analysis (PCA)"),
      shiny::checkboxInput(ns("pca"), "Run PCA", FALSE),
      shiny::selectInput(ns("pca_vars"), "Variables", c("Indicators in the model" = "model", "All numeric columns in the data" = "all")),
      shiny::selectInput(ns("pca_retain"), "Number of components", c("Eigenvalue above 1 (Kaiser)" = "eigenvalue",
        "Parallel analysis" = "parallel", "Fixed number" = "fixed")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'fixed'", ns("pca_retain")),
        shiny::numericInput(ns("pca_n"), "Components", 2, min = 1, step = 1)),
      shiny::selectInput(ns("pca_rotation"), "Rotation", c("Varimax" = "varimax", "None" = "none", "Quartimax" = "quartimax",
        "Equamax" = "equamax", "Promax (oblique)" = "promax", "Oblimin (oblique)" = "oblimin")),
      shiny::div(class = "d-flex gap-2",
        shiny::numericInput(ns("pca_nsim"), "Parallel analysis data sets", 1000, min = 0, step = 100),
        shiny::selectInput(ns("pca_q"), "Quantile", c("95%" = 0.95, "99%" = 0.99, "50% (mean-like)" = 0.5))),
      shiny::helpText("PCA of the correlation matrix. Missing values follow the setting above; the seed comes from Bootstrapping."))),
    shiny::div(pls_only(ns, bslib::card(bslib::card_header("Bootstrapping"),
      shiny::checkboxInput(ns("boot"), "Run bootstrapping", TRUE),
      shiny::numericInput(ns("nboot"), "Subsamples", 1000, min = 100, step = 500),
      shiny::selectInput(ns("ci"), "Confidence interval", c("Percentile" = "percentile", "Bias-corrected and accelerated (BCa)" = "bca")),
      shiny::selectInput(ns("alpha"), "Significance level", c("0.05" = 0.05, "0.01" = 0.01, "0.10" = 0.10)),
      shiny::numericInput(ns("seed"), "Random seed (fixed)", 123),
      shiny::numericInput(ns("cores"), "Parallel workers", max(1, parallel::detectCores() - 1), min = 1),
      shiny::checkboxInput(ns("fit_boot"), "Bootstrap the model fit (HI95, HI99)", TRUE),
      shiny::helpText("Bollen-Stine bootstrap of SRMR, d_ULS and d_G with the same subsamples and seed; models without interaction terms or higher-order constructs."))),
    bslib::card(bslib::card_header("Diagnostics"),
      shiny::checkboxInput(ns("diagnostics"), "Normality and outlier diagnostics", TRUE),
      shiny::helpText("Skewness, kurtosis and Shapiro-Wilk per indicator, Mardia's multivariate tests and Mahalanobis outliers. Model fit (SRMR, d_ULS, d_G, chi-square, NFI, rms_theta) is always reported; CB-SEM adds admissibility checks and residuals.")),
    pls_only(ns, bslib::card(bslib::card_header("PLSpredict and CVPAT"),
      shiny::checkboxInput(ns("predict"), "Run PLSpredict and CVPAT", FALSE),
      shiny::numericInput(ns("p_folds"), "Number of folds", 10, min = 2, step = 1),
      shiny::numericInput(ns("p_reps"), "Number of repetitions", 10, min = 1, step = 1),
      shiny::selectInput(ns("p_approach"), "Prediction approach", c("Earliest antecedents (EA)" = "EA", "Direct antecedents (DA)" = "DA")),
      shiny::selectInput(ns("p_alt"), "CVPAT test", c("Two-sided" = "two.sided", "One-sided (PLS-SEM better)" = "greater")),
      shiny::helpText("Uses the random seed from Bootstrapping. Not available for models with higher-order constructs or PLSc."))),
    pls_only(ns, bslib::card(bslib::card_header("Necessary condition analysis (NCA)"),
      shiny::checkboxInput(ns("nca"), "Run NCA", FALSE),
      shiny::selectInput(ns("nca_target"), "Outcome (target construct)", choices = NULL),
      shiny::selectInput(ns("nca_scores"), "Construct scores", c("Rescaled 0-100 (IPMA)" = "rescaled",
        "Unstandardized" = "unstandardized", "Standardized" = "standardized")),
      shiny::checkboxGroupInput(ns("nca_ceilings"), "Ceiling lines", c("CE-FDH" = "ce_fdh", "CR-FDH" = "cr_fdh"),
                                selected = c("ce_fdh", "cr_fdh"), inline = TRUE),
      shiny::selectInput(ns("nca_scope"), "Scope", c("Empirical" = "empirical", "Theoretical (0-100)" = "theoretical")),
      shiny::div(class = "d-flex gap-2",
        shiny::numericInput(ns("nca_nperm"), "Permutations", 1000, min = 0, step = 1000),
        shiny::numericInput(ns("nca_steps"), "Bottleneck steps", 10, min = 2, max = 100)),
      shiny::selectInput(ns("nca_bottleneck"), "Bottleneck values", c("Percentage of range" = "percentage.range",
        "Actual values" = "actual", "Percentiles" = "percentile")),
      shiny::helpText("Conditions are the target's predecessors. Rescaled scores use the indicator ranges set under IPMA; the seed and significance level come from Bootstrapping."))),
    pls_only(ns, bslib::card(bslib::card_header("Power and sample size"),
      shiny::checkboxInput(ns("power"), "Run power analysis", FALSE),
      shiny::sliderInput(ns("power_target"), "Target power", min = 0.5, max = 0.99, value = 0.8, step = 0.01),
      shiny::numericInput(ns("power_pmin"), "Smallest relevant path (inverse square root method; blank = smallest path >= 0.1)", NA, min = 0.01, max = 1, step = 0.01),
      shiny::helpText("F tests of each structural equation and the inverse square root method (Kock and Hadaya, 2018), at the significance level from Bootstrapping.")))),
    shiny::div(bslib::card(bslib::card_header("Run"),
      shiny::radioButtons(ns("method"), "Analysis", inline = TRUE,
        c("PLS-SEM" = "pls", "CB-SEM / CFA (covariance-based)" = "cbsem")),
      shiny::uiOutput(ns("ready")),
      shiny::actionButton(ns("run"), "Calculate", class = "btn-primary btn-lg w-100", title = "Calculate (Ctrl Enter)"),
      shiny::checkboxInput(ns("background"), "Run in the background (keep working while it runs)", TRUE),
      shiny::helpText("Defaults follow common PLS-SEM practice: path weighting, 3000 iterations, stop criterion 1e-7.")),
    bslib::card(bslib::card_header("Calculations"),
      shiny::uiOutput(ns("jobs"))))
  )
}

# A card shown only when the analysis is PLS-SEM
pls_only <- function(ns, card) shiny::conditionalPanel(sprintf("input['%s'] != 'cbsem'", ns("method")), card)

job_status_badge <- function(h) {
  cls <- switch(h$status, running = "bg-primary", done = "bg-success", failed = "bg-danger", "bg-secondary")
  lab <- switch(h$status, running = "Running", done = "Finished", failed = "Failed", cancelled = "Cancelled")
  shiny::span(class = paste("badge", cls), lab)
}

job_row_ui <- function(h, ns, shown) {
  btn <- function(act, label, cls) shiny::tags$button(
    type = "button", class = paste("btn btn-sm", cls),
    onclick = sprintf("Shiny.setInputValue('%s', {id: '%s', act: '%s'}, {priority: 'event'})", ns("job_action"), h$id, act),
    label)
  shiny::div(class = "border rounded p-2 mb-2",
    shiny::div(class = "d-flex justify-content-between align-items-center",
      shiny::strong(h$label), job_status_badge(h)),
    shiny::div(class = "small text-muted", h$summary),
    shiny::div(class = "small text-muted", sprintf("Started %s, %s", format(h$started, "%H:%M:%S"), job_elapsed(h))),
    if (h$status == "running") shiny::div(class = "progress my-1", style = "height: 6px;",
      shiny::div(class = "progress-bar", role = "progressbar", style = sprintf("width: %.0f%%;", 100 * h$progress))),
    if (h$status == "running") shiny::div(class = "small", h$message),
    if (h$status == "failed") shiny::div(class = "small text-danger", h$error),
    shiny::div(class = "mt-1",
      if (h$status == "running") btn("cancel", "Cancel", "btn-outline-danger"),
      if (h$status == "done") btn("view", if (identical(shown, h$id)) "Showing in Results" else "View results",
                                  if (identical(shown, h$id)) "btn-success" else "btn-outline-primary"),
      if (h$status != "running") btn("remove", "Remove", "btn-outline-secondary ms-1")))
}

mod_run_server <- function(id, state, go_results) {
  shiny::moduleServer(id, function(input, output, session) {
    output$ready <- shiny::renderUI({
      if (is.null(state$data)) shiny::p(class = "text-warning", "Load data first.")
      else if (is.null(state$spec)) shiny::p(class = "text-warning", "Build a model first.")
      else shiny::p(class = "text-success", sprintf("Ready: %s on %s.", state$spec$name, state$data_name))
    })
    shiny::observe({
      s <- state$spec
      endo <- if (is.null(s)) character() else unique(vapply(s$paths, `[[`, "", "to"))
      sel <- shiny::isolate(input$ipma_target)
      shiny::updateSelectInput(session, "ipma_target", choices = endo,
                               selected = if (isTRUE(sel %in% endo)) sel else utils::tail(endo, 1))
      sel <- shiny::isolate(input$logit_target)
      shiny::updateSelectInput(session, "logit_target", choices = endo, selected = if (isTRUE(sel %in% endo)) sel else utils::tail(endo, 1))
      sel <- shiny::isolate(input$nca_target)
      shiny::updateSelectInput(session, "nca_target", choices = endo,
                               selected = if (isTRUE(sel %in% endo)) sel else utils::tail(endo, 1))
    })
    # Grouping variables: columns with 2 to 20 distinct values
    shiny::observe({
      d <- state$data
      cand <- if (is.null(d)) character() else names(d)[vapply(d, function(v) {
        u <- unique(v[!is.na(v)]); length(u) >= 2 && length(u) <= 20 }, TRUE)]
      used <- if (is.null(state$spec)) character() else unlist(lapply(state$spec$constructs, `[[`, "indicators"))
      cand <- c(setdiff(cand, used), intersect(cand, used))
      for (id in c("mga_group", "cb_group")) {
        sel <- shiny::isolate(input[[id]])
        shiny::updateSelectInput(session, id, choices = cand, selected = if (isTRUE(sel %in% cand)) sel else cand[1])
      }
    })
    group_levels <- function(gid, lid) shiny::observe({
      shiny::req(state$data, input[[gid]] %in% names(state$data))
      v <- state$data[[input[[gid]]]]
      if (!is.na(state$missing_value)) v[!is.na(v) & v == state$missing_value] <- NA
      u <- sort(unique(as.character(v[!is.na(v)])))
      shiny::updateSelectizeInput(session, lid, choices = u, selected = u)
    })
    group_levels("mga_group", "mga_levels")
    group_levels("cb_group", "cb_levels")
    jobs <- list()            # job handles, newest first (plain list; `tick` signals changes)
    tick <- shiny::reactiveVal(0)
    bump <- function() tick(tick() + 1)
    session$onSessionEnded(function() for (h in jobs) pl_job_cancel(h))

    show_job <- function(h) {
      state$result <- h$value$result
      state$boot <- h$value$boot
      state$predict <- h$value$predict
      state$predict_error <- h$value$predict_error
      state$ipma <- h$value$ipma
      state$ipma_error <- h$value$ipma_error
      state$mga <- h$value$mga
      state$mga_error <- h$value$mga_error
      state$fimix <- h$value$fimix
      state$fimix_error <- h$value$fimix_error
      state$pos <- h$value$pos
      state$pos_error <- h$value$pos_error
      for (k in c("cta", "cta_error", "copula", "copula_error", "nca", "nca_error", "power", "power_error",
                  "cbsem", "cbsem_error", "gsca", "gsca_error", "regression", "regression_error",
                  "logistic", "logistic_error", "process", "process_error", "pca", "pca_error"))
        state[[k]] <- h$value[[k]]
      state$shown_job <- h$id
      state$shown_label <- sprintf("%s (%s, started %s)", h$label, h$summary, format(h$started, "%H:%M:%S"))
    }

    build_job <- function() {
      s <- state$spec
      if (isTRUE(input$consistent))
        s$constructs <- lapply(s$constructs, function(k) { if (k$mode == "A" && length(k$indicators) > 1) k$type <- "factor"; k })
      eng <- if (isTRUE(input$consistent) && input$engine == "native") "seminr" else input$engine
      set <- pl_settings(weighting_scheme = input$scheme, max_iter = input$max_iter,
                         stop_criterion = 10^-as.numeric(input$stop), missing = input$missing,
                         missing_value = state$missing_value, consistent = isTRUE(input$consistent))
      boot <- if (isTRUE(input$boot)) list(nboot = input$nboot, ci = input$ci, alpha = as.numeric(input$alpha),
                                           seed = input$seed, cores = input$cores, fit = isTRUE(input$fit_boot))
      pred <- if (isTRUE(input$predict)) list(folds = input$p_folds, reps = input$p_reps, approach = input$p_approach,
                                              seed = input$seed, alternative = input$p_alt)
      ipma <- if (isTRUE(input$ipma)) {
        fixed <- identical(input$ipma_range, "fixed")
        list(target = input$ipma_target, predecessors = input$ipma_pred,
             scale_min = if (fixed) input$ipma_min, scale_max = if (fixed) input$ipma_max)
      }
      mga <- if (isTRUE(input$mga)) list(group = input$mga_group, levels = input$mga_levels, nboot = input$nboot,
                                         nperm = input$mga_nperm, seed = input$seed, alpha = as.numeric(input$alpha),
                                         cores = input$cores)
      fimix <- if (isTRUE(input$fimix)) list(K = seq(input$fimix_k[1], input$fimix_k[2]), nstart = input$seg_starts, seed = input$seed)
      pos <- if (isTRUE(input$pos)) list(K = input$pos_k, nstart = input$seg_starts, seed = input$seed)
      bargs <- list(nboot = input$nboot, alpha = as.numeric(input$alpha), seed = input$seed)
      job <- list(spec = s, boot_spec = state$spec, data = state$data, settings = set, engine = eng, boot = boot,
           predict = pred, ipma = ipma, mga = mga, fimix = fimix, pos = pos, diagnostics = isTRUE(input$diagnostics),
           cta = if (isTRUE(input$cta)) bargs, copula = if (isTRUE(input$copula)) bargs,
           nca = if (isTRUE(input$nca)) {
             fixed <- identical(input$ipma_range, "fixed")
             list(target = input$nca_target, scores = input$nca_scores, ceilings = input$nca_ceilings,
                  scope = input$nca_scope, nperm = input$nca_nperm, steps = input$nca_steps,
                  bottleneck = input$nca_bottleneck, alpha = as.numeric(input$alpha), seed = input$seed,
                  scale_min = if (fixed) input$ipma_min, scale_max = if (fixed) input$ipma_max)
           },
           regression = if (isTRUE(input$regression)) list(scores = input$reg_scores, metric = input$reg_metric,
             se_type = input$reg_se, alpha = as.numeric(input$alpha)),
           logistic = if (isTRUE(input$logistic)) list(target = input$logit_target, scores = input$reg_scores,
             alpha = as.numeric(input$alpha)),
           process = if (isTRUE(input$process)) list(scores = input$reg_scores, metric = input$reg_metric,
             se_type = input$reg_se, probe = input$reg_probe, nboot = input$nboot, alpha = as.numeric(input$alpha),
             seed = input$seed),
           pca = if (isTRUE(input$pca)) list(
             variables = if (identical(input$pca_vars, "all")) {
               d <- state$data; v <- names(d)[vapply(d, is.numeric, TRUE)]
               v[vapply(d[v], function(x) stats::sd(x, na.rm = TRUE) > 0, TRUE)]
             },
             retain = input$pca_retain, n = input$pca_n, rotation = input$pca_rotation, nsim = input$pca_nsim,
             quantile = as.numeric(input$pca_q), seed = input$seed),
           gsca = if (isTRUE(input$gsca)) list(nboot = if (isTRUE(input$gsca_boot)) input$nboot else 0,
             alpha = as.numeric(input$alpha), seed = input$seed, max_iter = input$gsca_iter),
           cbsem = if (isTRUE(input$cbsem) || identical(input$method, "cbsem")) list(cfa = identical(input$cb_model, "cfa"), estimator = input$cb_estimator,
             missing = input$cb_missing, formative = if (isTRUE(input$cb_formative)) "reflective" else "stop",
             meanstructure = isTRUE(input$cb_mean), max_iter = input$cb_iter,
             se = if (isTRUE(input$cb_boot)) "bootstrap" else "standard", nboot = input$cb_nboot,
             alpha = as.numeric(input$alpha), seed = input$cb_seed,
             interaction = if (is.null(input$cb_inter)) "dblcent" else input$cb_inter,
             pairs = if (is.null(input$cb_pairs)) "all" else input$cb_pairs,
             group = if (isTRUE(input$cb_mga)) input$cb_group, group_levels = if (isTRUE(input$cb_mga)) input$cb_levels),
           power = if (isTRUE(input$power)) list(alpha = as.numeric(input$alpha), power = input$power_target,
                                                  pmin = if (isTRUE(is.finite(input$power_pmin))) input$power_pmin))
      # CB-SEM on its own: no PLS-SEM estimation or PLS-based analyses
      if (identical(input$method, "cbsem"))
        job <- c(job[c("spec", "boot_spec", "data", "settings", "engine", "diagnostics", "pca", "cbsem")], list(method = "cbsem"))
      job
    }

    shiny::observeEvent(input$run, {
      shiny::req(state$data, state$spec)
      job <- build_job()
      label <- sprintf("%s on %s", state$spec$name, state$data_name)
      if (isTRUE(input$background)) {
        h <- tryCatch(pl_job_start(job, label), error = function(e) e)
        if (inherits(h, "error")) {
          shiny::showNotification(conditionMessage(h), type = "error", duration = NULL); return()
        }
        jobs <<- c(list(h), jobs); bump()
        shiny::showNotification("Calculation started in the background. You can keep working.", duration = 4)
        return()
      }
      h <- structure(list(id = basename(tempfile("job")), label = label, started = Sys.time(), finished = NULL,
                          status = "running", progress = 0, message = "", value = NULL, error = NULL,
                          summary = job_summary(job)), class = "pl_job")
      shiny::withProgress(message = "Estimating the model", value = 0, {
        out <- tryCatch(pl_run_job(job, progress = function(f, msg) shiny::setProgress(f, message = msg)),
                        error = function(e) e)
      })
      h$finished <- Sys.time()
      if (inherits(out, "error")) {
        h$status <- "failed"; h$error <- conditionMessage(out)
        shiny::showNotification(h$error, type = "error", duration = NULL)
      } else {
        h$status <- "done"; h$progress <- 1; h$value <- out
      }
      jobs <<- c(list(h), jobs); bump()
      if (h$status == "done") { show_job(h); go_results() }
    })

    # Poll running jobs twice a second
    shiny::observe({
      tick()
      running <- vapply(jobs, function(h) h$status == "running" && !is.null(h$process), TRUE)
      if (!any(running)) return()
      shiny::invalidateLater(500)
      changed <- FALSE
      for (i in which(running)) {
        h <- pl_job_poll(jobs[[i]])
        if (!identical(h$progress, jobs[[i]]$progress) || h$status != "running") changed <- TRUE
        jobs[[i]] <<- h
        if (h$status == "done") {
          show_job(h)
          shiny::showNotification(shiny::div(sprintf("Finished: %s. ", h$label),
            shiny::actionLink(session$ns("goto_results"), "View results")), duration = 10, type = "message")
        } else if (h$status == "failed") {
          shiny::showNotification(paste("Calculation failed:", h$error), type = "error", duration = NULL)
        }
      }
      if (changed) shiny::isolate(bump())
    })

    shiny::observeEvent(input$goto_results, go_results())

    shiny::observeEvent(input$job_action, {
      a <- input$job_action
      i <- which(vapply(jobs, `[[`, "", "id") == a$id)
      if (!length(i)) return()
      if (a$act == "cancel") jobs[[i]] <<- pl_job_cancel(jobs[[i]])
      else if (a$act == "view" && jobs[[i]]$status == "done") { show_job(jobs[[i]]); go_results() }
      else if (a$act == "remove") jobs[[i]] <<- NULL
      bump()
    })

    output$jobs <- shiny::renderUI({
      tick()
      if (!length(jobs)) return(shiny::p(class = "text-muted small", "No calculations yet."))
      shiny::tagList(lapply(jobs, job_row_ui, ns = session$ns, shown = state$shown_job))
    })

    # finished runs, for comparing reports side by side
    shiny::observe({
      tick()
      done <- Filter(function(h) h$status == "done" && !is.null(h$value$result), jobs)
      state$runs <- lapply(done, function(h) list(id = h$id, value = h$value,
        label = sprintf("%s, %s (%s)", h$label, format(h$started, "%H:%M:%S"), h$summary)))
    })
    # Exposed for tests
    session$userData$jobs <- function() jobs
  })
}

mod_results_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(width = 260,
      shiny::selectInput(ns("table"), "Report section", choices = NULL, selectize = FALSE, size = 20),
      shiny::downloadButton(ns("xlsx"), "Excel report", class = "w-100 mb-2"),
      shiny::downloadButton(ns("html"), "HTML report", class = "w-100"),
      shiny::hr(),
      shiny::selectInput(ns("compare"), "Compare side by side with", choices = c("No comparison" = ""), selectize = FALSE),
      shiny::checkboxInput(ns("cmp_diff"), "Only rows that differ", FALSE),
      shiny::conditionalPanel(sprintf("input['%s'] != ''", ns("compare")),
        shiny::downloadButton(ns("cmp_xlsx"), "Comparison (Excel)", class = "w-100"))),
    fillable = FALSE,
    shiny::uiOutput(ns("note")),
    bslib::card(full_screen = TRUE, min_height = 460, bslib::card_header(shiny::textOutput(ns("title"), inline = TRUE)),
                DT::DTOutput(ns("tab"))),
    shiny::uiOutput(ns("slopes_card")),
    shiny::uiOutput(ns("ipma_card")),
    shiny::uiOutput(ns("nca_card")),
    shiny::uiOutput(ns("pca_card")),
    bslib::card(full_screen = TRUE, bslib::card_header(class = "d-flex justify-content-between align-items-center",
        shiny::span("Model with estimates"),
        shiny::div(class = "btn-group btn-group-sm",
          shiny::downloadButton(ns("svg"), "SVG", class = "btn-outline-secondary btn-sm"),
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary",
                             onclick = sprintf("plEditor.png('%s', 'model_estimates')", ns("diagram")), shiny::icon("download"), "PNG"))),
                visNetwork::visNetworkOutput(ns("diagram"), height = "640px"))
  )
}

mod_results_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    tables <- shiny::reactive({ shiny::req(state$result); pl_report_tables(state$result, state$boot, state$predict, state$ipma, state$mga,
                                                                                state$fimix, state$pos, state$cta, state$copula,
                                                                                state$nca, state$power, state$cbsem,
                                                                                state$gsca, state$regression, state$logistic,
                                                                                state$process, state$pca) })
    shiny::observe({
      runs <- Filter(function(r) !identical(r$id, state$shown_job), state$runs)
      ch <- c("No comparison" = "", stats::setNames(vapply(runs, `[[`, "", "id"), vapply(runs, `[[`, "", "label")))
      shiny::updateSelectInput(session, "compare", choices = ch,
                               selected = if (isTRUE(shiny::isolate(input$compare) %in% ch)) shiny::isolate(input$compare) else "")
    })
    other <- shiny::reactive({
      shiny::req(isTRUE(nzchar(input$compare)))
      r <- Filter(function(r) identical(r$id, input$compare), state$runs)
      shiny::req(length(r)); r[[1]]
    })
    comparison <- shiny::reactive({
      shiny::req(state$result)
      cmp <- pl_compare_tables(tables(), job_report_tables(other()$value), labels = c("A", "B"))
      if (isTRUE(input$cmp_diff)) cmp <- lapply(cmp, function(d) {
        dc <- grep("\\[B - A\\]$", names(d), value = TRUE)
        keep <- if (length(dc)) apply(as.matrix(d[dc]), 1, function(z) any(is.na(z) | abs(z) > 1e-9)) else rep(TRUE, nrow(d))
        d[keep, , drop = FALSE] })
      cmp
    })
    comparing <- shiny::reactive(isTRUE(nzchar(input$compare)) && !is.null(state$result))
    shiny::observe({
      tb <- names(tables())
      shiny::updateSelectInput(session, "table", choices = tb,
                               selected = if (isTRUE(input$table %in% tb)) input$table else
                                 if ("Path coefficients" %in% tb) "Path coefficients" else
                                 utils::head(c(grep("path coefficients|loadings", tb, value = TRUE), tb), 1))
    })
    output$note <- shiny::renderUI({
      if (is.null(state$result)) return(bslib::card(bslib::card_body("Run a calculation to see results.")))
      r <- state$result
      msgs <- c(if (!is.null(state$shown_label)) paste0("Showing: ", state$shown_label, "."),
                if (isTRUE(r$cbsem_only)) "CB-SEM was estimated on its own (no PLS-SEM); the diagram shows its standardised estimates.",
                if (!r$converged) "The algorithm did not converge. Raise the maximum iterations or check the model.",
                r$consistent_note,
                if (!is.null(state$predict_error)) paste("PLSpredict was not run:", state$predict_error),
                if (!is.null(state$ipma_error)) paste("IPMA was not run:", state$ipma_error),
                if (!is.null(state$mga_error)) paste("Multigroup analysis was not run:", state$mga_error),
                if (!is.null(state$fimix_error)) paste("FIMIX-PLS was not run:", state$fimix_error),
                if (!is.null(state$pos_error)) paste("PLS-POS was not run:", state$pos_error),
                if (!is.null(state$cta_error)) paste("CTA was not run:", state$cta_error),
                if (!is.null(state$copula_error)) paste("The Gaussian copula test was not run:", state$copula_error),
                if (!is.null(state$nca_error)) paste("NCA was not run:", state$nca_error),
                if (!is.null(state$power_error)) paste("The power analysis was not run:", state$power_error),
                if (!is.null(state$cbsem_error)) paste("CB-SEM was not run:", state$cbsem_error),
                if (!is.null(state$gsca_error)) paste("GSCA was not run:", state$gsca_error),
                if (!is.null(state$regression_error)) paste("Regression was not run:", state$regression_error),
                if (!is.null(state$logistic_error)) paste("Logistic regression was not run:", state$logistic_error),
                if (!is.null(state$process_error)) paste("PROCESS was not run:", state$process_error),
                if (!is.null(state$pca_error)) paste("PCA was not run:", state$pca_error),
                if (comparing()) paste0("Side by side: A is the run shown, B is ", other()$label, ". The [B - A] columns give the differences."))
      if (length(msgs)) shiny::div(class = "alert alert-info py-2", paste(msgs, collapse = " "))
    })
    output$title <- shiny::renderText(if (comparing()) paste(input$table, "(side by side)") else input$table)
    output$tab <- DT::renderDT({
      shiny::req(input$table %in% names(tables()))
      d <- tables()[[input$table]]
      if (comparing()) {
        cmp <- comparison()
        d <- if (input$table %in% names(cmp)) cmp[[input$table]]
             else data.frame(note = "This section is not in the other run, or has no numbers to compare.")
      }
      dt <- DT::datatable(d, rownames = FALSE, style = "auto", class = "table table-sm table-hover",
                          options = list(pageLength = 50, dom = "ftip", scrollX = TRUE))
      num <- names(d)[vapply(d, function(v) is.numeric(v) && any(abs(v - round(v)) > 1e-12, na.rm = TRUE), TRUE)]
      if (length(num)) dt <- DT::formatRound(dt, num, 3)
      if ("p" %in% names(d)) dt <- DT::formatStyle(dt, "p", fontWeight = DT::styleInterval(if (is.null(state$boot)) 0.05 else as.numeric(state$boot$alpha), c("bold", "normal")))
      dt
    })
    output$diagram <- visNetwork::renderVisNetwork({ shiny::req(state$result); state$theme; with_theme(state, pl_diagram(state$result$spec, state$result)) })
    output$slopes_card <- shiny::renderUI({
      shiny::req(state$result, !is.null(state$result$simple_slopes), input$table == "Simple slopes")
      bslib::card(bslib::card_header("Simple slope analysis"), shiny::plotOutput(session$ns("slopes"), height = "380px"))
    })
    output$ipma_card <- shiny::renderUI({
      shiny::req(state$ipma, isTRUE(startsWith(input$table, "IPMA")))
      bslib::card(bslib::card_header("Importance-performance map"), shiny::plotOutput(session$ns("ipma_plot"), height = "460px"))
    })
    output$ipma_plot <- shiny::renderPlot({
      shiny::req(state$ipma)
      state$theme; with_theme(state, pl_plot_ipma(state$ipma, if (identical(input$table, "IPMA: indicators")) "indicators" else "constructs"))
    })
    output$nca_card <- shiny::renderUI({
      shiny::req(state$nca, isTRUE(startsWith(input$table, "NCA")))
      bslib::card(bslib::card_header("NCA ceiling plot"),
        shiny::selectInput(session$ns("nca_cond"), "Condition", state$nca$conditions),
        shiny::plotOutput(session$ns("nca_plot"), height = "460px"))
    })
    output$nca_plot <- shiny::renderPlot({
      shiny::req(state$nca, input$nca_cond %in% state$nca$conditions)
      state$theme; with_theme(state, pl_plot_nca(state$nca, input$nca_cond))
    })
    output$pca_card <- shiny::renderUI({
      shiny::req(state$pca, isTRUE(startsWith(input$table, "PCA")))
      bslib::card(bslib::card_header("Scree plot"), shiny::plotOutput(session$ns("pca_plot"), height = "420px"))
    })
    output$pca_plot <- shiny::renderPlot({ shiny::req(state$pca); state$theme; with_theme(state, pl_plot_pca(state$pca)) })
    output$slopes <- shiny::renderPlot({ shiny::req(state$result$simple_slopes); state$theme; with_theme(state, pl_plot_slopes(state$result$simple_slopes)) })
    output$svg <- shiny::downloadHandler(
      filename = function() paste0(state$result$spec$name, "_estimates.svg"),
      content = function(file) with_theme(state, pl_diagram_svg(state$result$spec, state$result, file = file)))
    output$cmp_xlsx <- shiny::downloadHandler(
      filename = function() paste0(state$result$spec$name, "_comparison.xlsx"),
      content = function(file) pl_export_excel(c(list(Runs = data.frame(run = c("A", "B"),
        description = c(if (is.null(state$shown_label)) "shown run" else state$shown_label, other()$label))), comparison()), file))
    output$xlsx <- shiny::downloadHandler(
      filename = function() paste0(state$result$spec$name, "_report.xlsx"),
      content = function(file) pl_export_excel(tables(), file))
    output$html <- shiny::downloadHandler(
      filename = function() paste0(state$result$spec$name, "_report.html"),
      content = function(file) pl_export_html(tables(), file, title = paste(if (isTRUE(state$result$cbsem_only)) "CB-SEM report:" else "PLS-SEM report:",
                                                                         state$result$spec$name)))
  })
}

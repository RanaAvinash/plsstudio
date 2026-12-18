#' Run a calculation: estimation plus optional bootstrapping
#'
#' The single entry point used by the app, both in the foreground and in a
#' background process. `progress` receives a fraction between 0 and 1.
#'
#' @param job a list with `spec`, `data`, `settings`, `engine`, and
#'   optionally `boot` (a list of `pl_bootstrap()` arguments: nboot, ci,
#'   alpha, seed, cores) and `boot_spec` (the spec to bootstrap, if it
#'   differs from `spec`, e.g. for PLSc; `boot$fit = TRUE` adds the
#'   Bollen-Stine fit bootstrap), `diagnostics = TRUE` (normality and
#'   outliers, see `pl_diagnostics()`), and `predict` (a list of
#'   `pl_predict()` arguments: folds, reps, approach, seed, alternative)
#'   and `ipma` (target, scale_min, scale_max, predecessors) and `mga`
#'   (group, levels, nboot, nperm, seed, alpha, cores), `fimix` (K, nstart,
#'   seed), `pos` (K, nstart, seed), `cta` and `copula` (nboot, alpha, seed),
#'   `nca` (arguments of `pl_nca()`), `power` (arguments of `pl_power()`)
#'   `cbsem` (arguments of `pl_cbsem()`), `gsca` (arguments of `pl_gsca()`),
#'   `regression`, `logistic` and `process` (arguments of `pl_regression()`,
#'   `pl_logistic()` and `pl_process()`), `pca` (arguments of `pl_pca()`).
pl_run_job <- function(job, progress = NULL) {
  prog <- function(f, msg = NULL) if (!is.null(progress)) progress(f, msg)
  # Share of the progress bar for each heavy stage that will run
  heavy <- c(boot = !is.null(job$boot), predict = !is.null(job$predict), mga = !is.null(job$mga),
             fimix = !is.null(job$fimix), pos = !is.null(job$pos), cta = !is.null(job$cta),
             copula = !is.null(job$copula), nca = !is.null(job$nca),
             cbsem = !is.null(job$cbsem), pca = !is.null(job$pca), gsca = !is.null(job$gsca), process = !is.null(job$process))
  share <- if (any(heavy)) 0.95 / sum(heavy) else 0
  at <- 0.05
  stage <- function(msg) { prog(at, msg); s0 <- at; at <<- at + share; function(f) prog(s0 + share * f) }
  attempt <- function(expr) tryCatch(withCallingHandlers(expr, warning = function(w) invokeRestart("muffleWarning")),
                                     error = function(e) conditionMessage(e))
  if (identical(job$method, "cbsem")) return(run_cbsem_job(job, prog, attempt))
  prog(0, "Estimating the model")
  res <- pl_estimate(job$spec, job$data, job$settings, job$engine)
  if (isTRUE(job$diagnostics)) {
    d <- attempt(pl_diagnostics(job$spec, job$data, job$settings))
    if (is.character(d)) res$diagnostics_error <- d else res$diagnostics <- d
  }
  boot <- NULL
  if (!is.null(job$boot)) {
    b <- job$boot
    p <- stage(sprintf("Bootstrapping %d subsamples", b$nboot))
    boot <- pl_bootstrap(if (is.null(job$boot_spec)) job$spec else job$boot_spec, job$data, job$settings,
                         nboot = b$nboot, ci = b$ci, alpha = b$alpha, seed = b$seed,
                         cores = b$cores, engine = "native", progress = p)
    # Bollen-Stine bootstrap of the fit measures (HI95, HI99), where it applies
    fs <- if (is.null(job$boot_spec)) job$spec else job$boot_spec
    if (isTRUE(b$fit) && !length(fs$interactions) && !length(fs$hocs) && !isTRUE(job$settings$consistent)) {
      prog(at, "Bootstrapping the model fit")
      fb <- attempt(pl_fit_bootstrap(fs, job$data, job$settings, nboot = b$nboot, seed = b$seed))
      if (is.character(fb)) boot$fit_boot_error <- fb else boot$fit_boot <- fb
    }
  }
  pred <- NULL
  if (!is.null(job$predict)) {
    a <- job$predict
    p <- stage(sprintf("PLSpredict: %d folds x %d repetitions", a$folds, a$reps))
    pred <- attempt(pl_predict(job$spec, job$data, job$settings, folds = a$folds, reps = a$reps,
                               approach = a$approach, seed = a$seed, cvpat = TRUE,
                               cvpat_alternative = a$alternative, engine = "native", progress = p))
  }
  mga <- NULL
  if (!is.null(job$mga)) {
    a <- job$mga
    p <- stage(sprintf("Multigroup analysis by %s", a$group))
    mga <- attempt(pl_mga(job$spec, job$data, job$settings, group = a$group, levels = a$levels,
                          nboot = a$nboot, nperm = a$nperm, seed = a$seed, alpha = a$alpha,
                          cores = a$cores, engine = "native", progress = p))
  }
  fimix <- NULL
  if (!is.null(job$fimix)) {
    a <- job$fimix
    p <- stage("FIMIX-PLS")
    fimix <- attempt(pl_fimix(job$spec, job$data, job$settings, K = a$K, nstart = a$nstart, seed = a$seed, progress = p))
  }
  pos <- NULL
  if (!is.null(job$pos)) {
    a <- job$pos
    p <- stage("PLS-POS")
    pos <- attempt(pl_pos(job$spec, job$data, job$settings, K = a$K, nstart = a$nstart, seed = a$seed, progress = p))
  }
  cta <- NULL
  if (!is.null(job$cta)) {
    a <- job$cta
    p <- stage("Confirmatory tetrad analysis")
    cta <- attempt(pl_cta(job$spec, job$data, job$settings, nboot = a$nboot, alpha = a$alpha, seed = a$seed, progress = p))
  }
  copula <- NULL
  if (!is.null(job$copula)) {
    a <- job$copula
    p <- stage("Gaussian copulas")
    copula <- attempt(pl_copula(job$spec, job$data, job$settings, nboot = a$nboot, alpha = a$alpha, seed = a$seed, progress = p))
  }
  nca <- NULL
  if (!is.null(job$nca)) {
    p <- stage("Necessary condition analysis")
    nca <- attempt(do.call(pl_nca, c(list(job$spec, job$data, job$settings, progress = p), job$nca)))
  }
  cbsem <- NULL
  if (!is.null(job$cbsem)) {
    p <- stage(if (isTRUE(job$cbsem$cfa)) "Confirmatory factor analysis" else "CB-SEM")
    cs <- if (!is.null(job$boot_spec)) job$boot_spec else job$spec
    cbsem <- attempt(do.call(pl_cbsem, c(list(cs, job$data, job$settings), job$cbsem)))
    if (!is.character(cbsem)) cbsem$lavaan <- NULL
    p(1)
  }
  gsca <- NULL
  if (!is.null(job$gsca)) {
    p <- stage("GSCA")
    gsca <- attempt(do.call(pl_gsca, c(list(job$spec, job$data, job$settings, progress = p), job$gsca)))
    if (!is.character(gsca)) gsca$scores <- NULL
  }
  cs <- if (!is.null(job$boot_spec)) job$boot_spec else job$spec
  regression <- if (!is.null(job$regression))
    attempt(do.call(pl_regression, c(list(cs, job$data, job$settings, engine = job$engine), job$regression)))
  logistic <- if (!is.null(job$logistic))
    attempt(do.call(pl_logistic, c(list(cs, job$data, job$settings, engine = job$engine), job$logistic)))
  process <- NULL
  if (!is.null(job$process)) {
    p <- stage("Path analysis (PROCESS)")
    process <- attempt(do.call(pl_process, c(list(cs, job$data, job$settings, engine = job$engine, progress = p), job$process)))
  }
  pca <- NULL
  if (!is.null(job$pca)) {
    p <- stage("Principal component analysis")
    pca <- attempt(do.call(pl_pca, c(list(job$data, settings = job$settings, spec = job$spec), job$pca)))
    p(1)
  }
  power <- NULL
  if (!is.null(job$power))
    power <- attempt(do.call(pl_power, c(list(job$spec, job$data, job$settings, engine = job$engine), job$power)))
  ipma <- NULL
  if (!is.null(job$ipma)) {
    a <- job$ipma
    ipma <- attempt(pl_ipma(job$spec, job$data, job$settings, target = a$target, scale_min = a$scale_min,
                            scale_max = a$scale_max, predecessors = a$predecessors))
  }
  err <- function(x) if (is.character(x)) x
  val <- function(x) if (!is.character(x)) x
  prog(1, "Done")
  list(result = res, boot = boot, predict = val(pred), predict_error = err(pred),
       ipma = val(ipma), ipma_error = err(ipma), mga = val(mga), mga_error = err(mga),
       fimix = val(fimix), fimix_error = err(fimix), pos = val(pos), pos_error = err(pos),
       cta = val(cta), cta_error = err(cta), copula = val(copula), copula_error = err(copula),
       nca = val(nca), nca_error = err(nca), power = val(power), power_error = err(power),
       cbsem = val(cbsem), cbsem_error = err(cbsem), gsca = val(gsca), gsca_error = err(gsca),
       regression = val(regression), regression_error = err(regression), logistic = val(logistic),
       logistic_error = err(logistic), process = val(process), process_error = err(process),
       pca = val(pca), pca_error = err(pca))
}

# CB-SEM (or CFA) on its own, without PLS-SEM. The CB-SEM estimates stand
# in for the PLS result, so the results view, diagram and reports work.
run_cbsem_job <- function(job, prog, attempt) {
  cs <- if (!is.null(job$boot_spec)) job$boot_spec else job$spec
  a <- if (is.null(job$cbsem)) list() else job$cbsem
  prog(0.05, if (isTRUE(a$cfa)) "Confirmatory factor analysis" else "CB-SEM")
  cb <- do.call(pl_cbsem, c(list(cs, job$data, job$settings), a))
  cb$lavaan <- NULL
  res <- cbsem_as_result(cb, cs, job$settings)
  if (isTRUE(job$diagnostics)) {
    d <- attempt(pl_diagnostics(cs, job$data, job$settings))
    if (is.character(d)) res$diagnostics_error <- d else res$diagnostics <- d
  }
  pca <- if (!is.null(job$pca)) attempt(do.call(pl_pca, c(list(job$data, settings = job$settings, spec = cs), job$pca)))
  prog(1, "Done")
  list(result = res, cbsem = cb, pca = if (!is.character(pca)) pca, pca_error = if (is.character(pca)) pca)
}

# A minimal result object from CB-SEM standardised estimates (for the
# diagram and the report); `cbsem_only` marks it
cbsem_as_result <- function(cb, spec, settings) {
  ld <- cb$loadings
  ol <- data.frame(construct = ld$construct, indicator = ld$indicator, value = ld$std, stringsAsFactors = FALSE)
  paths <- if (nrow(cb$paths)) data.frame(from = cb$paths$from, to = cb$paths$to, coef = cb$paths$std, stringsAsFactors = FALSE)
           else data.frame(from = character(), to = character(), coef = numeric())
  structure(list(engine = "lavaan", cbsem_only = TRUE, converged = TRUE, iterations = NA, n = cb$n,
                 settings = settings, spec = if (cb$cfa) spec_main_effects(spec) else spec,
                 paths = paths, outer_loadings = ol, outer_weights = ol,
                 r2 = data.frame(construct = cb$r2$construct, r2 = cb$r2$r2, r2_adj = rep(NA_real_, nrow(cb$r2))),
                 error_terms = cb$variances),
            class = "pl_result")
}

#' Start a calculation in a background R process
#'
#' Returns a job handle. Poll it with `pl_job_poll()`, cancel it with
#' `pl_job_cancel()`. The app stays responsive while the job runs, and
#' several jobs can run at once.
pl_job_start <- function(job, label = NULL) {
  pfile <- tempfile("plsstudio_progress_", fileext = ".txt")
  writeLines(c("0", "Starting"), pfile)
  proc <- callr::r_bg(function(job, pfile, loader, setup) {
    loader(setup)
    plsstudio::pl_run_job(job, progress = function(f, msg) {
      old <- tryCatch(readLines(pfile, warn = FALSE), error = function(e) c("0", ""))
      writeLines(c(format(f), if (is.null(msg)) old[2] else msg), paste0(pfile, ".tmp"))
      file.rename(paste0(pfile, ".tmp"), pfile)
    })
  }, args = list(job = job, pfile = pfile, loader = child_loader_fn(), setup = child_setup()),
  supervise = TRUE, package = FALSE)
  structure(list(id = basename(tempfile("job")), label = if (is.null(label)) job$spec$name else label,
                 started = Sys.time(), finished = NULL, process = proc, progress_file = pfile,
                 status = "running", progress = 0, message = "Starting", value = NULL, error = NULL,
                 summary = job_summary(job)),
            class = "pl_job")
}

#' Update a job handle: progress, status, and the result once it is done
pl_job_poll <- function(h) {
  if (h$status != "running") return(h)
  if (h$process$is_alive()) {
    p <- tryCatch(readLines(h$progress_file, warn = FALSE), error = function(e) NULL)
    if (length(p) >= 1 && !is.na(suppressWarnings(as.numeric(p[1])))) h$progress <- as.numeric(p[1])
    if (length(p) >= 2) h$message <- p[2]
    return(h)
  }
  h$finished <- Sys.time()
  out <- tryCatch(h$process$get_result(), error = function(e) e)
  if (inherits(out, "error")) {
    h$status <- "failed"
    h$error <- job_error_message(out)
  } else {
    h$status <- "done"; h$progress <- 1; h$message <- "Done"; h$value <- out
  }
  unlink(h$progress_file)
  h
}

#' Cancel a running job (stops its bootstrap workers too)
pl_job_cancel <- function(h) {
  if (h$status != "running") return(h)
  try(h$process$kill_tree(), silent = TRUE)
  h$status <- "cancelled"; h$finished <- Sys.time(); h$message <- "Cancelled"
  unlink(h$progress_file)
  h
}

#' Block until a job finishes (for scripts and tests)
pl_job_wait <- function(h, timeout = Inf, interval = 0.2) {
  t0 <- Sys.time()
  while (h$status == "running") {
    h$process$wait(timeout = interval * 1000)
    h <- pl_job_poll(h)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) break
  }
  h
}

print.pl_job <- function(x, ...) {
  cat(sprintf("<pl_job %s> %s: %s (%.0f%%) %s\n", x$id, x$label, x$status, 100 * x$progress, x$summary))
  if (!is.null(x$error)) cat("  Error:", x$error, "\n")
  invisible(x)
}

job_summary <- function(job) {
  s <- job$settings
  if (identical(job$method, "cbsem"))
    return(paste0(if (isTRUE(job$cbsem$cfa)) "CFA" else "CB-SEM", " only (", job$cbsem$estimator, ")",
                  if (!is.null(job$cbsem$group)) paste0(", MGA by ", job$cbsem$group) else ""))
  paste0(job$engine, ", ", s$weighting_scheme, " scheme",
         if (isTRUE(s$consistent)) ", PLSc" else "",
         if (!is.null(job$boot)) sprintf(", bootstrap %d (%s)", job$boot$nboot, job$boot$ci) else "",
         if (!is.null(job$predict)) sprintf(", PLSpredict %dx%d", job$predict$folds, job$predict$reps) else "",
         if (!is.null(job$ipma)) paste0(", IPMA on ", job$ipma$target) else "",
         if (!is.null(job$mga)) paste0(", MGA by ", job$mga$group) else "",
         if (!is.null(job$fimix)) paste0(", FIMIX K = ", paste(range(job$fimix$K), collapse = "-")) else "",
         if (!is.null(job$pos)) paste0(", POS K = ", job$pos$K) else "",
         if (!is.null(job$cta)) ", CTA" else "",
         if (!is.null(job$copula)) ", Gaussian copulas" else "",
         if (!is.null(job$nca)) paste0(", NCA on ", job$nca$target) else "",
         if (!is.null(job$power)) ", power" else "",
         if (!is.null(job$gsca)) ", GSCA" else "",
         if (!is.null(job$regression)) ", regression" else "",
         if (!is.null(job$logistic)) paste0(", logistic regression of ", job$logistic$target) else "",
         if (!is.null(job$process)) ", PROCESS" else "",
         if (!is.null(job$pca)) paste0(", PCA (", job$pca$rotation, ")") else "",
         if (!is.null(job$cbsem)) paste0(", ", if (isTRUE(job$cbsem$cfa)) "CFA" else "CB-SEM", " (", job$cbsem$estimator, ")") else "")
}

job_error_message <- function(e) {
  p <- e$parent
  while (!is.null(p) && !is.null(p$parent)) p <- p$parent
  conditionMessage(if (is.null(p)) e else p)
}

job_elapsed <- function(h) {
  end <- if (is.null(h$finished)) Sys.time() else h$finished
  secs <- as.numeric(difftime(end, h$started, units = "secs"))
  if (secs < 60) sprintf("%.0f s", secs) else sprintf("%d min %02d s", secs %/% 60, round(secs %% 60))
}

# Background processes and parallel workers are fresh R sessions, so they
# must find plsstudio themselves: in the same libraries as this session, or,
# when this session runs plsstudio from its source folder (devtools::load_all),
# by loading that folder too.
child_setup <- function() list(lib = .libPaths(), src = plsstudio_source())

plsstudio_source <- function() {
  p <- tryCatch(getNamespaceInfo("plsstudio", "path"), error = function(e) NULL)
  if (!is.null(p) && file.exists(file.path(p, "DESCRIPTION")) && dir.exists(file.path(p, "R")) &&
      !dir.exists(file.path(p, "Meta"))) normalizePath(p) else NULL
}

child_loader <- function(setup) {
  .libPaths(unique(c(setup$lib, .libPaths())))
  if (!is.null(setup$src) && requireNamespace("pkgload", quietly = TRUE)) {
    suppressMessages(pkgload::load_all(setup$src, quiet = TRUE, export_all = FALSE,
                                       helpers = FALSE, attach_testthat = FALSE))
  } else if (!suppressMessages(requireNamespace("plsstudio", quietly = TRUE))) {
    stop("The background R process cannot find the plsstudio package (libraries searched: ",
         paste(.libPaths(), collapse = "; "), "). Install it with ",
         "remotes::install_local(\"plsstudio\", dependencies = TRUE), restart R and start the app ",
         "with plsstudio::run_app().", call. = FALSE)
  }
  invisible(TRUE)
}

# The loader without the package namespace attached, so it can be sent to a
# process that does not have plsstudio yet
child_loader_fn <- function() { f <- child_loader; environment(f) <- globalenv(); f }

# PSOCK workers with plsstudio loaded
start_workers <- function(cores) {
  cl <- parallel::makePSOCKcluster(cores)
  ok <- tryCatch({ parallel::clusterCall(cl, child_loader_fn(), child_setup()); TRUE },
                 error = function(e) { parallel::stopCluster(cl); stop(conditionMessage(e), call. = FALSE) })
  cl
}

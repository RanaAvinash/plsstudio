#' Compare two reports side by side
#'
#' `a` and `b` are report table lists from [pl_report_tables()] (or results,
#' which are turned into reports). For every section in both, rows are
#' matched on their text columns (construct, indicator, from, to, ...) and
#' each number shown for both runs with the difference `B - A`. Rows found
#' in only one run are kept with blanks for the other. Sections without
#' text columns are matched by row. Use it to compare models, estimators,
#' settings or data sets.
pl_compare_tables <- function(a, b, labels = c("A", "B"), sections = NULL) {
  if (inherits(a, "pl_result")) a <- pl_report_tables(a)
  if (inherits(b, "pl_result")) b <- pl_report_tables(b)
  common <- intersect(names(a), names(b))
  if (!is.null(sections)) common <- intersect(common, sections)
  out <- lapply(stats::setNames(common, common), function(s) compare_table(a[[s]], b[[s]], labels))
  Filter(Negate(is.null), out)
}

compare_table <- function(x, y, labels = c("A", "B")) {
  if (!is.data.frame(x) || !is.data.frame(y)) return(NULL)
  isnum <- function(d) vapply(d, is.numeric, TRUE)
  keys <- intersect(names(x)[!isnum(x)], names(y)[!isnum(y)])
  vals <- intersect(names(x)[isnum(x)], names(y)[isnum(y)])
  if (!length(vals)) return(NULL)
  if (length(keys)) {
    kx <- do.call(paste, c(lapply(x[keys], as.character), sep = "\r"))
    ky <- do.call(paste, c(lapply(y[keys], as.character), sep = "\r"))
    # repeated keys (rare) are told apart by their order
    kx <- paste(kx, stats::ave(seq_along(kx), kx, FUN = seq_along)); ky <- paste(ky, stats::ave(seq_along(ky), ky, FUN = seq_along))
    all <- c(kx, setdiff(ky, kx))
    ix <- match(all, kx); iy <- match(all, ky)
    base <- data.frame(lapply(keys, function(k) ifelse(is.na(ix), as.character(y[[k]][iy]), as.character(x[[k]][ix]))),
                       stringsAsFactors = FALSE)
    names(base) <- keys
  } else {
    n <- max(nrow(x), nrow(y)); ix <- ifelse(seq_len(n) <= nrow(x), seq_len(n), NA); iy <- ifelse(seq_len(n) <= nrow(y), seq_len(n), NA)
    base <- data.frame(row = seq_len(n))
  }
  for (v in vals) {
    va <- x[[v]][ix]; vb <- y[[v]][iy]
    base[[sprintf("%s [%s]", v, labels[1])]] <- va
    base[[sprintf("%s [%s]", v, labels[2])]] <- vb
    base[[sprintf("%s [%s - %s]", v, labels[2], labels[1])]] <- vb - va
  }
  base
}

# Report tables of a finished calculation (the list pl_run_job() returns)
job_report_tables <- function(v) {
  pl_report_tables(v$result, v$boot, v$predict, v$ipma, v$mga, v$fimix, v$pos, v$cta, v$copula, v$nca, v$power,
                   v$cbsem, v$gsca, v$regression, v$logistic, v$process, v$pca)
}

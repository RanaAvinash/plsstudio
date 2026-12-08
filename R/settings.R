#' Algorithm settings
#'
#' Defaults follow the SmartPLS 4 PLS-SEM algorithm defaults: path weighting
#' scheme, at most 3000 iterations, stop criterion 1e-7, initial outer
#' weights of 1, mean replacement for missing values, standardised data.

pl_settings <- function(weighting_scheme = c("path", "factorial", "centroid"),
                        max_iter = 3000L, stop_criterion = 1e-7,
                        missing = c("mean", "casewise"),
                        missing_value = NA,
                        consistent = FALSE) {
  list(weighting_scheme = match.arg(weighting_scheme),
       max_iter = as.integer(max_iter), stop_criterion = stop_criterion,
       missing = match.arg(missing), missing_value = missing_value,
       consistent = isTRUE(consistent))
}

prepare_data <- function(spec, data, settings) {
  ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
  pl_validate_spec(spec, data)
  X <- as.data.frame(data[ind])
  # Data files often code missing values with a marker such as -99
  if (!is.na(settings$missing_value))
    X[] <- lapply(X, function(v) { v[!is.na(v) & v == settings$missing_value] <- NA; v })
  if (settings$missing == "casewise") {
    X <- X[stats::complete.cases(X), , drop = FALSE]
  } else {
    for (j in names(X)) {
      m <- is.na(X[[j]])
      if (any(m)) X[[j]][m] <- mean(X[[j]], na.rm = TRUE)
    }
  }
  X
}

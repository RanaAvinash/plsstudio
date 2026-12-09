#' Read a data file
#'
#' Reads CSV or text (comma, semicolon or tab separated, detected from the
#' first line), Excel (xlsx, xls), SPSS (sav) and Stata (dta) files.

pl_read_data <- function(path, name = basename(path)) {
  ext <- tolower(tools::file_ext(name))
  d <- switch(ext,
    csv = , txt = , tsv = {
      first <- readLines(path, n = 1, warn = FALSE)
      seps <- c(",", ";", "\t")
      counts <- vapply(seps, function(s) lengths(regmatches(first, gregexpr(s, first, fixed = TRUE))), 1L)
      sep <- seps[which.max(counts)]
      dec <- if (sep == ";") "," else "."
      utils::read.table(path, header = TRUE, sep = sep, dec = dec, check.names = FALSE,
                        stringsAsFactors = FALSE, na.strings = c("", "NA"), quote = "\"'")
    },
    xlsx = , xls = {
      if (!requireNamespace("readxl", quietly = TRUE)) stop("Package readxl is not installed.")
      as.data.frame(readxl::read_excel(path))
    },
    sav = , dta = {
      if (!requireNamespace("haven", quietly = TRUE)) stop("Package haven is not installed.")
      x <- if (ext == "sav") haven::read_sav(path) else haven::read_dta(path)
      as.data.frame(haven::zap_labels(x))
    },
    stop("Unsupported file type: .", ext))
  names(d) <- make.unique(trimws(names(d)))
  d
}

#' Indicator statistics, as shown in the data view
pl_describe <- function(data, missing_value = NA) {
  num <- names(data)[vapply(data, is.numeric, TRUE)]
  do.call(rbind, lapply(num, function(v) {
    x <- data[[v]]
    if (!is.na(missing_value)) x[!is.na(x) & x == missing_value] <- NA
    y <- x[!is.na(x)]
    m <- mean(y); s <- stats::sd(y); z <- (y - m) / s
    data.frame(indicator = v, missing = sum(is.na(x)), mean = m, median = stats::median(y),
               min = min(y), max = max(y), sd = s,
               excess_kurtosis = mean(z^4) - 3, skewness = mean(z^3))
  }))
}

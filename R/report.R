#' Report tables
#'
#' Turns a result (and optional bootstrap) into the named list of tables
#' that the results view, the Excel export and the HTML export all show.

pl_report_tables <- function(res, boot = NULL, digits = 3) {
  r <- function(d) { num <- vapply(d, is.numeric, TRUE); d[num] <- lapply(d[num], round, digits); d }
  mat <- function(m, first = "") { d <- as.data.frame(m, check.names = FALSE); d <- cbind(stats::setNames(data.frame(rownames(m)), first), d); rownames(d) <- NULL; r(d) }
  wide <- function(d, val) {
    cons <- unique(d$construct)
    out <- data.frame(indicator = d$indicator, check.names = FALSE)
    for (k in cons) out[[k]] <- ifelse(d$construct == k, d[[val]], NA)
    r(out)
  }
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
    tables[["Bootstrap: outer weights"]] <- fmt("weight")
    tables[["Bootstrap: outer loadings"]] <- fmt("loading")
    tables[["Bootstrap: R-square"]] <- fmt("r2")[-1]
    if (any(b$type == "htmt")) tables[["Bootstrap: HTMT"]] <- fmt("htmt")
    tables[["Overview"]] <- rbind(tables[["Overview"]], data.frame(
      item = c("Bootstrap subsamples", "Valid subsamples", "Confidence interval", "Seed"),
      value = c(boot$nboot, boot$valid, lab, format(boot$seed))))
  }
  tables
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
               paste0("<h1>", esc(title), "</h1><p>Created ", format(Sys.time(), "%Y-%m-%d %H:%M"), " with pathlab.</p>"),
               body, "</body></html>"), file)
  invisible(file)
}

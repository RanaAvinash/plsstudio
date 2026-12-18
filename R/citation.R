#' How to cite latentia
#'
#' Returns the citation from the package's CITATION file as plain text and as
#' BibTeX, for the app's Cite dialog. Same content as `citation("latentia")`.
#'
#' @return A list with `text` (one string) and `bibtex` (one string).
#' @export
pl_citation <- function() {
  cit <- tryCatch(utils::citation("latentia"), error = function(e) NULL)
  if (is.null(cit)) {
    file <- system.file("CITATION", package = "latentia")
    if (!nzchar(file)) file <- file.path("inst", "CITATION")
    cit <- utils::readCitationFile(file, meta = list(Version = as.character(utils::packageVersion("latentia"))))
  }
  list(text = paste(format(cit, style = "text"), collapse = "\n\n"),
       bibtex = paste(trimws(as.character(utils::toBibtex(cit)), which = "right"), collapse = "\n"))
}

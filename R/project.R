#' Projects: data, models and settings in one file
#'
#' A project holds one data set, its missing-value code and any number of
#' models (each a [pl_spec()], with its drawing). `active` names the model
#' that opens first. A project file (`.plproj`) is a zip archive of plain
#' files, so it can be read without plsstudio: `project.json` (name, data
#' name, missing value, settings, active model) and `data.csv`, plus one
#' `models/<name>.json` per model in the same format as a saved model.
pl_project <- function(name = "project", data = NULL, data_name = name, missing_value = NA,
                       models = list(), active = NULL, settings = NULL) {
  if (inherits(models, "pl_spec")) models <- list(models)
  if (length(models)) {
    nm <- vapply(models, function(m) m$name, "")
    if (anyDuplicated(nm)) stop("Model names in a project must be unique.")
    names(models) <- nm
  }
  if (is.null(active) && length(models)) active <- names(models)[1]
  if (!is.null(active) && !active %in% names(models)) stop("The active model is not in the project.")
  structure(list(name = name, data = data, data_name = data_name, missing_value = missing_value,
                 models = models, active = active, settings = settings), class = "pl_project")
}

#' @rdname pl_project
pl_save_project <- function(project, file) {
  stopifnot(inherits(project, "pl_project"))
  if (!requireNamespace("zip", quietly = TRUE)) stop("Saving projects needs the zip package.")
  dir <- tempfile("plproj"); dir.create(file.path(dir, "models"), recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE))
  meta <- list(format = "plsstudio-project", version = 1L, name = project$name, data_name = project$data_name,
               missing_value = if (is.na(project$missing_value)) NULL else project$missing_value,
               active = project$active, models = names(project$models), settings = project$settings)
  writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE, null = "null"), file.path(dir, "project.json"))
  files <- "project.json"
  if (!is.null(project$data)) {
    utils::write.csv(project$data, file.path(dir, "data.csv"), row.names = FALSE, na = "")
    files <- c(files, "data.csv")
  }
  for (i in seq_along(project$models)) {
    f <- file.path("models", sprintf("%03d.json", i))
    writeLines(pl_spec_to_json(project$models[[i]]), file.path(dir, f))
    files <- c(files, f)
  }
  out <- normalizePath(file, mustWork = FALSE)
  if (file.exists(out)) unlink(out)
  zip::zip(out, files, root = dir)
  invisible(file)
}

#' @rdname pl_project
pl_read_project <- function(file) {
  dir <- tempfile("plproj"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
  ok <- tryCatch({ utils::unzip(file, exdir = dir); TRUE }, warning = function(w) FALSE, error = function(e) FALSE)
  if (!ok || !file.exists(file.path(dir, "project.json"))) stop("This is not a PLS Studio project file.")
  meta <- jsonlite::fromJSON(file.path(dir, "project.json"), simplifyVector = TRUE)
  if (!meta$format %in% c("plsstudio-project", "latentia-project", "pathlab-project")) stop("This is not a PLS Studio project file.")
  data <- if (file.exists(file.path(dir, "data.csv")))
    utils::read.csv(file.path(dir, "data.csv"), check.names = FALSE, stringsAsFactors = FALSE)
  mf <- sort(list.files(file.path(dir, "models"), pattern = "\\.json$", full.names = TRUE))
  models <- lapply(mf, function(f) pl_spec_from_json(paste(readLines(f, warn = FALSE), collapse = "\n")))
  pl_project(name = meta$name, data = data, data_name = if (is.null(meta$data_name)) meta$name else meta$data_name,
             missing_value = if (is.null(meta$missing_value)) NA else as.numeric(meta$missing_value),
             models = models, active = meta$active, settings = meta$settings)
}

#' @export
print.pl_project <- function(x, ...) {
  cat(sprintf("<pl_project> %s: %s (%s cases), %d model(s)%s\n", x$name, x$data_name,
              if (is.null(x$data)) "no data" else nrow(x$data), length(x$models),
              if (length(x$models)) paste0(": ", paste(names(x$models), collapse = ", ")) else ""))
  invisible(x)
}

#' Sample projects
#'
#' `pl_sample_projects()` lists them; `pl_sample_project(name)` returns one.
#'
#' * `corporate_reputation`: the corporate reputation data and models of
#'   Hair et al. (2021), from seminr (`corp_rep_data`, missing code -99).
#' * `ecsi_mobile`: the European customer satisfaction index model on the
#'   mobile phone data (Tenenhaus et al., 2005), from seminr (`mobi`).
pl_sample_projects <- function() {
  data.frame(name = c("corporate_reputation", "ecsi_mobile"),
             title = c("Corporate reputation (Hair et al.)", "ECSI mobile phone (Tenenhaus et al.)"),
             description = c("344 customers of German mobile phone providers; simple, extended, moderation and higher-order models.",
                             "250 mobile phone customers; the European customer satisfaction index model."),
             stringsAsFactors = FALSE)
}

#' @rdname pl_sample_projects
pl_sample_project <- function(name = c("corporate_reputation", "ecsi_mobile")) {
  name <- match.arg(name)
  if (!requireNamespace("seminr", quietly = TRUE)) stop("The sample data come from the seminr package.")
  e <- new.env()
  if (name == "corporate_reputation") {
    utils::data("corp_rep_data", package = "seminr", envir = e)
    m <- pl_reference_models()
    return(pl_project("Corporate reputation", e$corp_rep_data, "corp_rep_data (Hair et al.)", -99,
                      m[c("simple", "extended", "moderation", "higher_order")], active = "extended"))
  }
  utils::data("mobi", package = "seminr", envir = e)
  A <- function(n, i) pl_construct(n, i)
  ecsi <- pl_spec(list(
    A("Image", paste0("IMAG", 1:5)), A("Expectation", paste0("CUEX", 1:3)), A("Quality", paste0("PERQ", 1:7)),
    A("Value", paste0("PERV", 1:2)), A("Satisfaction", paste0("CUSA", 1:3)), A("Complaints", "CUSCO"),
    A("Loyalty", paste0("CUSL", 1:3))),
    list(pl_path("Image", c("Expectation", "Satisfaction", "Loyalty")),
         pl_path("Expectation", c("Quality", "Value", "Satisfaction")),
         pl_path("Quality", c("Value", "Satisfaction")), pl_path("Value", "Satisfaction"),
         pl_path("Satisfaction", c("Complaints", "Loyalty")), pl_path("Complaints", "Loyalty")),
    name = "ecsi",
    layout = list(Image = list(x = 0, y = 0), Expectation = list(x = 450, y = -330), Quality = list(x = 450, y = 330),
                  Value = list(x = 950, y = 330), Satisfaction = list(x = 1350, y = 0), Complaints = list(x = 1850, y = -280),
                  Loyalty = list(x = 1850, y = 280)))
  pl_project("ECSI mobile phone", e$mobi, "mobi (Tenenhaus et al.)", NA, list(ecsi))
}

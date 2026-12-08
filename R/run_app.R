#' Launch the app
run_app <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) stop("Package shiny is not installed.")
  shiny::runApp(system.file("app", package = "pathlab"), ...)
}

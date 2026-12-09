#' The app's UI and server
app_theme <- function() bslib::bs_theme(
  version = 5, primary = "#0f766e", secondary = "#475569", success = "#15803d",
  base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"))

app_ui <- function() {
  bslib::page_navbar(
    id = "main", title = "pathlab", theme = app_theme(), fillable = TRUE,
    bg = "#0f766e", inverse = TRUE,
    bslib::nav_panel("Data", value = "data", mod_data_ui("data")),
    bslib::nav_panel("Model", value = "model", mod_model_ui("model")),
    bslib::nav_panel("Calculate", value = "run", mod_run_ui("run")),
    bslib::nav_panel("Results", value = "results", mod_results_ui("results")),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::span(class = "navbar-text small", paste("v", utils::packageVersion("pathlab"))))
  )
}

app_server <- function(input, output, session) {
  state <- shiny::reactiveValues(data = NULL, data_name = NULL, missing_value = NA, example = FALSE,
                                 constructs = list(), paths = list(), interactions = list(), hocs = list(), layout = list(), style = list(), notes = list(), models = list(), load_model = NULL, runs = list(), spec = NULL,
                                 result = NULL, boot = NULL, shown_job = NULL, shown_label = NULL, predict = NULL, predict_error = NULL, ipma = NULL, ipma_error = NULL, mga = NULL, mga_error = NULL, fimix = NULL, fimix_error = NULL, pos = NULL, pos_error = NULL, cta = NULL, cta_error = NULL, copula = NULL, copula_error = NULL, nca = NULL, nca_error = NULL, power = NULL, power_error = NULL, cbsem = NULL, cbsem_error = NULL, gsca = NULL, gsca_error = NULL, regression = NULL, regression_error = NULL, logistic = NULL, logistic_error = NULL, process = NULL, process_error = NULL, pca = NULL, pca_error = NULL)
  mod_data_server("data", state)
  mod_model_server("model", state)
  mod_run_server("run", state, go_results = function() bslib::nav_select("main", "results", session = session))
  mod_results_server("results", state)
}

#' Launch the app
run_app <- function(...) {
  shiny::shinyApp(app_ui(), app_server, ...)
}

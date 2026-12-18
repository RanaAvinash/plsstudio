#' The app's UI and server
app_ui <- function() {
  bslib::page_navbar(
    id = "main", title = "PLS Studio", theme = app_theme(), fillable = TRUE, inverse = TRUE,
    header = shiny::tagList(shiny::includeScript(system.file("app", "keys.js", package = "plsstudio")),
                            shiny::tags$style(shiny::HTML(app_css))),
    bslib::nav_panel("Data", value = "data", mod_data_ui("data")),
    bslib::nav_panel("Model", value = "model", mod_model_ui("model")),
    bslib::nav_panel("Calculate", value = "run", mod_run_ui("run")),
    bslib::nav_panel("Results", value = "results", mod_results_ui("results")),
    bslib::nav_panel("PROCESS", value = "process", mod_process_ui("process")),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::tags$label(class = "visually-hidden", `for` = "theme", "Theme"),
      shiny::tags$select(id = "theme", class = "form-select form-select-sm pl-theme", `aria-label` = "Theme",
        title = "Theme", lapply(names(pl_themes()), function(n) shiny::tags$option(value = pl_themes()[[n]], n)))),
    bslib::nav_item(shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-light", title = "Keyboard shortcuts (?)",
      `aria-label` = "Keyboard shortcuts", onclick = "plKeys.help()", "?")),
    bslib::nav_item(shiny::actionButton("cite_open", "Cite", class = "btn btn-sm btn-outline-light",
      title = "How to cite PLS Studio")),
    bslib::nav_item(shiny::span(class = "navbar-text small", paste("v", utils::packageVersion("plsstudio"))))
  )
}

app_server <- function(input, output, session) {
  state <- shiny::reactiveValues(data = NULL, data_name = NULL, missing_value = NA, example = FALSE,
                                 constructs = list(), paths = list(), interactions = list(), hocs = list(), layout = list(), style = list(), notes = list(), models = list(), load_model = NULL, runs = list(), theme = "light", spec = NULL,
                                 result = NULL, boot = NULL, shown_job = NULL, shown_label = NULL, predict = NULL, predict_error = NULL, ipma = NULL, ipma_error = NULL, mga = NULL, mga_error = NULL, fimix = NULL, fimix_error = NULL, pos = NULL, pos_error = NULL, cta = NULL, cta_error = NULL, copula = NULL, copula_error = NULL, nca = NULL, nca_error = NULL, power = NULL, power_error = NULL, cbsem = NULL, cbsem_error = NULL, gsca = NULL, gsca_error = NULL, regression = NULL, regression_error = NULL, logistic = NULL, logistic_error = NULL, process = NULL, process_error = NULL, pca = NULL, pca_error = NULL)
  shiny::observeEvent(input$cite_open, {
    cit <- pl_citation()
    shiny::showModal(shiny::modalDialog(
      title = "How to cite PLS Studio", easyClose = TRUE, size = "l",
      shiny::p("If you use PLS Studio in your research, please cite it:"),
      shiny::tags$blockquote(cit$text),
      shiny::p("BibTeX:"),
      shiny::tags$pre(cit$bibtex),
      shiny::p(class = "small text-muted", "The same citation is given by citation(\"plsstudio\") in R.")
    ))
  })
  shiny::observeEvent(input$theme, {
    shiny::req(input$theme %in% pl_themes())
    if (!identical(input$theme, state$theme)) session$setCurrentTheme(app_theme(input$theme))
    state$theme <- input$theme
  }, ignoreInit = FALSE)
  shiny::observeEvent(input$show_keys, shiny::showModal(keys_modal()))
  mod_data_server("data", state)
  mod_model_server("model", state)
  mod_run_server("run", state, go_results = function() bslib::nav_select("main", "results", session = session))
  mod_results_server("results", state)
  mod_process_server("process", state)
}

app_css <- "
  .navbar.navbar-inverse, .navbar[data-bs-theme=dark], .navbar { background-color: #0f766e !important; }
  body.pl-theme-dark .navbar { background-color: #134e4a !important; }
  body.pl-theme-colorblind .navbar { background-color: #0072B2 !important; }
  .navbar .navbar-brand, .navbar .nav-link, .navbar .navbar-text { color: rgba(255,255,255,.85) !important; }
  .navbar .nav-link.active, .navbar .navbar-brand { color: #fff !important; }
  .navbar .btn-outline-light { color: #fff !important; border-color: rgba(255,255,255,.7) !important; }
  .pl-theme { width: auto; display: inline-block; margin-right: .5rem; }
  body.pl-dark .vis-network, body.pl-dark .pl-plot img { background: #f8fafc; border-radius: 6px; }
  :focus-visible { outline: 3px solid #f59e0b !important; outline-offset: 2px; }
  kbd { background: var(--bs-secondary-bg, #e2e8f0); color: var(--bs-body-color); border: 1px solid #94a3b8; }
"

keys_modal <- function() {
  k <- function(keys, what) shiny::tags$tr(shiny::tags$td(style = "white-space: nowrap", lapply(keys, function(x) list(shiny::tags$kbd(x), " "))), shiny::tags$td(what))
  shiny::modalDialog(title = "Keyboard shortcuts", easyClose = TRUE, footer = shiny::modalButton("Close"),
    shiny::tags$table(class = "table table-sm",
      shiny::tags$tbody(
        k(c("Alt", "1"), "Data"), k(c("Alt", "2"), "Model"), k(c("Alt", "3"), "Calculate"), k(c("Alt", "4"), "Results"),
        k(c("Ctrl", "Enter"), "Calculate (from any tab)"),
        k(c("Ctrl", "Z"), "Undo a model change"), k(c("Ctrl", "Y"), "Redo (also Ctrl Shift Z)"),
        k("P", "Draw paths on or off (model canvas)"), k("N", "Add a note (model canvas)"), k("F", "Fit the diagram"),
        k(c("Arrow keys"), "Move the selected constructs (Shift: further)"),
        k(c("Delete"), "Delete the selection"), k("Esc", "Stop drawing paths"), k("?", "This list"))),
    shiny::p(class = "small text-muted", "On a Mac use Cmd for Ctrl and Option for Alt. Canvas keys work when the model tab is open and no text box has focus."))
}

# Run plotting code with the session's theme colours
with_theme <- function(state, expr) {
  op <- options(plsstudio.theme = shiny::isolate(if (is.null(state$theme)) "light" else state$theme))
  on.exit(options(op))
  force(expr)
}

#' Launch the app
run_app <- function(...) {
  shiny::shinyApp(app_ui(), app_server, ...)
}

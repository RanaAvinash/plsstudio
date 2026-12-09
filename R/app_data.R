# Data view module

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::h6("Project"),
      shiny::textInput(ns("p_name"), NULL, value = "project", placeholder = "Project name"),
      shiny::div(class = "d-flex gap-2 mb-2",
        shiny::downloadButton(ns("p_save"), "Save project", class = "btn-outline-primary btn-sm flex-fill")),
      shiny::fileInput(ns("p_open"), NULL, accept = c(".plproj", ".zip"), buttonLabel = "Open project", placeholder = ".plproj file"),
      shiny::div(class = "d-flex gap-2 align-items-end",
        shiny::div(class = "flex-fill", shiny::selectInput(ns("p_sample"), "Sample projects",
          c("", stats::setNames(pl_sample_projects()$name, pl_sample_projects()$title)), selectize = FALSE)),
        shiny::actionButton(ns("p_sample_open"), "Open", class = "btn-outline-primary mb-3")),
      shiny::helpText("A project keeps the data, its missing-value code and every model you saved to it."),
      shiny::hr(),
      shiny::h6("Data file"),
      shiny::fileInput(ns("file"), NULL, accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls", ".sav", ".dta"),
                       placeholder = "CSV, Excel, SPSS or Stata"),
      shiny::textInput(ns("missing"), "Missing value code", value = "",
                       placeholder = "for example -99"),
      shiny::helpText("Empty cells are always missing. Add a code if the file marks missing values with a number."),
      shiny::hr(),
      shiny::actionButton(ns("example"), "Load example: corporate reputation", class = "btn-outline-primary w-100")
    ),
    shiny::uiOutput(ns("summary")),
    bslib::navset_card_underline(
      bslib::nav_panel("Indicators", DT::DTOutput(ns("stats"))),
      bslib::nav_panel("Raw data", DT::DTOutput(ns("raw")))
    )
  )
}

mod_data_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$file, {
      d <- tryCatch(pl_read_data(input$file$datapath, input$file$name), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error"); NULL })
      if (!is.null(d)) { state$data <- d; state$data_name <- input$file$name; state$example <- FALSE }
    })
    shiny::observeEvent(input$example, {
      e <- new.env(); utils::data("corp_rep_data", package = "seminr", envir = e)
      state$data <- e$corp_rep_data; state$data_name <- "corp_rep_data (Hair et al.)"
      state$example <- TRUE
      shiny::updateTextInput(session, "missing", value = "-99")
    })
    open_project <- function(pr) {
      state$data <- pr$data; state$data_name <- pr$data_name; state$example <- FALSE
      state$models <- pr$models
      shiny::updateTextInput(session, "missing", value = if (is.na(pr$missing_value)) "" else format(pr$missing_value))
      shiny::updateTextInput(session, "p_name", value = pr$name)
      if (!is.null(pr$active)) state$load_model <- list(spec = pr$models[[pr$active]], t = Sys.time())
      shiny::showNotification(sprintf("Opened %s: %d model(s).", pr$name, length(pr$models)))
    }
    shiny::observeEvent(input$p_open, {
      pr <- tryCatch(pl_read_project(input$p_open$datapath), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error"); NULL })
      if (!is.null(pr)) open_project(pr)
    })
    shiny::observeEvent(input$p_sample_open, {
      shiny::req(nzchar(input$p_sample))
      open_project(pl_sample_project(input$p_sample))
    })
    output$p_save <- shiny::downloadHandler(
      filename = function() paste0(gsub("[^A-Za-z0-9_. -]", "_", if (isTRUE(nzchar(input$p_name))) input$p_name else "project"), ".plproj"),
      content = function(file) {
        models <- state$models; s <- state$spec
        if (inherits(s, "pl_spec")) models[[s$name]] <- s
        pl_save_project(pl_project(if (isTRUE(nzchar(input$p_name))) input$p_name else "project", state$data,
                                   if (is.null(state$data_name)) "data" else state$data_name, state$missing_value,
                                   unname(models), active = if (inherits(s, "pl_spec")) s$name), file)
      })
    shiny::observe({
      v <- suppressWarnings(as.numeric(trimws(if (is.null(input$missing)) "" else input$missing)))
      state$missing_value <- if (length(v) == 1 && !is.na(v)) v else NA
    })
    output$summary <- shiny::renderUI({
      d <- state$data
      if (is.null(d)) return(bslib::card(bslib::card_body(
        shiny::p("Load a data file or the example to begin. Each column is an indicator; each row is a case."))))
      st <- pl_describe(d, state$missing_value)
      bslib::layout_columns(
        fill = FALSE,
        bslib::value_box("File", state$data_name, theme = "primary"),
        bslib::value_box("Cases", nrow(d)),
        bslib::value_box("Numeric indicators", nrow(st)),
        bslib::value_box("Missing values", sum(st$missing)))
    })
    output$stats <- DT::renderDT({
      shiny::req(state$data)
      st <- pl_describe(state$data, state$missing_value)
      DT::formatRound(DT::datatable(st, rownames = FALSE, options = list(pageLength = 25, dom = "ftip")),
                      3:9, 3)
    })
    output$raw <- DT::renderDT({
      shiny::req(state$data)
      DT::datatable(state$data, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "ftip"))
    })
  })
}

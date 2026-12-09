# Data view module

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "Data file", width = 300,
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

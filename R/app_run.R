# Calculation settings and results report

mod_run_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_columns(
    col_widths = c(4, 4, 4),
    bslib::card(bslib::card_header("PLS-SEM algorithm"),
      shiny::selectInput(ns("scheme"), "Weighting scheme", c("Path" = "path", "Factorial" = "factorial", "Centroid" = "centroid")),
      shiny::numericInput(ns("max_iter"), "Maximum iterations", 3000, min = 10, step = 100),
      shiny::selectInput(ns("stop"), "Stop criterion", c("1e-7" = 7, "1e-6" = 6, "1e-5" = 5, "1e-8" = 8), selected = 7),
      shiny::selectInput(ns("missing"), "Missing values", c("Mean replacement" = "mean", "Casewise deletion" = "casewise")),
      shiny::selectInput(ns("engine"), "Engine", c("Native" = "native", "seminr" = "seminr", "cSEM" = "cSEM")),
      shiny::checkboxInput(ns("consistent"), "Consistent PLS (PLSc) for mode A constructs", FALSE)),
    bslib::card(bslib::card_header("Bootstrapping"),
      shiny::checkboxInput(ns("boot"), "Run bootstrapping", TRUE),
      shiny::numericInput(ns("nboot"), "Subsamples", 1000, min = 100, step = 500),
      shiny::selectInput(ns("ci"), "Confidence interval", c("Percentile" = "percentile", "Bias-corrected and accelerated (BCa)" = "bca")),
      shiny::selectInput(ns("alpha"), "Significance level", c("0.05" = 0.05, "0.01" = 0.01, "0.10" = 0.10)),
      shiny::numericInput(ns("seed"), "Random seed (fixed)", 123),
      shiny::numericInput(ns("cores"), "Parallel workers", max(1, parallel::detectCores() - 1), min = 1)),
    bslib::card(bslib::card_header("Run"),
      shiny::uiOutput(ns("ready")),
      shiny::actionButton(ns("run"), "Calculate", class = "btn-primary btn-lg w-100"),
      shiny::helpText("Defaults follow common PLS-SEM practice: path weighting, 3000 iterations, stop criterion 1e-7."))
  )
}

mod_run_server <- function(id, state, go_results) {
  shiny::moduleServer(id, function(input, output, session) {
    output$ready <- shiny::renderUI({
      if (is.null(state$data)) shiny::p(class = "text-warning", "Load data first.")
      else if (is.null(state$spec)) shiny::p(class = "text-warning", "Build a model first.")
      else shiny::p(class = "text-success", sprintf("Ready: %s on %s.", state$spec$name, state$data_name))
    })
    shiny::observeEvent(input$run, {
      shiny::req(state$data, state$spec)
      if (input$consistent) {
        s <- state$spec
        s$constructs <- lapply(s$constructs, function(k) { if (k$mode == "A" && length(k$indicators) > 1) k$type <- "factor"; k })
      } else s <- state$spec
      eng <- if (input$consistent && input$engine == "native") "seminr" else input$engine
      set <- pl_settings(weighting_scheme = input$scheme, max_iter = input$max_iter,
                         stop_criterion = 10^-as.numeric(input$stop), missing = input$missing,
                         missing_value = state$missing_value, consistent = input$consistent)
      shiny::withProgress(message = "Estimating the model", value = 0, {
        res <- tryCatch(pl_estimate(s, state$data, set, eng), error = function(e) e)
        if (inherits(res, "error")) {
          shiny::showNotification(conditionMessage(res), type = "error", duration = NULL); return()
        }
        boot <- NULL
        if (isTRUE(input$boot)) {
          shiny::setProgress(0.05, message = sprintf("Bootstrapping %d subsamples", input$nboot))
          boot <- tryCatch(pl_bootstrap(state$spec, state$data, set, nboot = input$nboot, ci = input$ci,
                                        alpha = as.numeric(input$alpha), seed = input$seed,
                                        cores = input$cores, engine = "native",
                                        progress = function(f) shiny::setProgress(0.05 + 0.9 * f)),
                           error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
        }
        state$result <- res
        state$boot <- boot
      })
      go_results()
    })
  })
}

mod_results_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(width = 260,
      shiny::selectInput(ns("table"), "Report section", choices = NULL, selectize = FALSE, size = 20),
      shiny::downloadButton(ns("xlsx"), "Excel report", class = "w-100 mb-2"),
      shiny::downloadButton(ns("html"), "HTML report", class = "w-100")),
    fillable = FALSE,
    shiny::uiOutput(ns("note")),
    bslib::card(full_screen = TRUE, min_height = 460, bslib::card_header(shiny::textOutput(ns("title"), inline = TRUE)),
                DT::DTOutput(ns("tab"))),
    shiny::uiOutput(ns("slopes_card")),
    bslib::card(full_screen = TRUE, bslib::card_header("Model with estimates"),
                visNetwork::visNetworkOutput(ns("diagram"), height = "640px"))
  )
}

mod_results_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    tables <- shiny::reactive({ shiny::req(state$result); pl_report_tables(state$result, state$boot) })
    shiny::observe({
      tb <- names(tables())
      shiny::updateSelectInput(session, "table", choices = tb,
                               selected = if (isTRUE(input$table %in% tb)) input$table else "Path coefficients")
    })
    output$note <- shiny::renderUI({
      if (is.null(state$result)) return(bslib::card(bslib::card_body("Run a calculation to see results.")))
      r <- state$result
      msgs <- c(if (!r$converged) "The algorithm did not converge. Raise the maximum iterations or check the model.",
                r$consistent_note)
      if (length(msgs)) shiny::div(class = "alert alert-info py-2", paste(msgs, collapse = " "))
    })
    output$title <- shiny::renderText(input$table)
    output$tab <- DT::renderDT({
      shiny::req(input$table %in% names(tables()))
      d <- tables()[[input$table]]
      dt <- DT::datatable(d, rownames = FALSE, style = "auto", class = "table table-sm table-hover",
                          options = list(pageLength = 50, dom = "ftip", scrollX = TRUE))
      num <- names(d)[vapply(d, is.numeric, TRUE)]
      if (length(num)) dt <- DT::formatRound(dt, num, 3)
      if ("p" %in% names(d)) dt <- DT::formatStyle(dt, "p", fontWeight = DT::styleInterval(as.numeric(state$boot$alpha), c("bold", "normal")))
      dt
    })
    output$diagram <- visNetwork::renderVisNetwork({ shiny::req(state$result); pl_diagram(state$result$spec, state$result) })
    output$slopes_card <- shiny::renderUI({
      shiny::req(state$result, !is.null(state$result$simple_slopes), input$table == "Simple slopes")
      bslib::card(bslib::card_header("Simple slope analysis"), shiny::plotOutput(session$ns("slopes"), height = "380px"))
    })
    output$slopes <- shiny::renderPlot({ shiny::req(state$result$simple_slopes); pl_plot_slopes(state$result$simple_slopes) })
    output$xlsx <- shiny::downloadHandler(
      filename = function() paste0(state$result$spec$name, "_report.xlsx"),
      content = function(file) pl_export_excel(tables(), file))
    output$html <- shiny::downloadHandler(
      filename = function() paste0(state$result$spec$name, "_report.html"),
      content = function(file) pl_export_html(tables(), file, title = paste("PLS-SEM report:", state$result$spec$name)))
  })
}

# The PROCESS tab: Hayes' conditional process models by number, on observed
# variables (data columns or the indicator means of the model's constructs)

process_model_choices <- function() {
  mt <- pl_process_models()
  stats::setNames(as.character(mt$model), sprintf("Model %d: %s", mt$model, mt$description))
}

# data columns plus construct means of the current model
process_variables <- function(data, spec, missing_value = NA) {
  if (is.null(data)) return(NULL)
  d <- as.data.frame(data)
  num <- vapply(d, is.numeric, TRUE)
  d <- d[num]
  if (!is.na(missing_value)) d[] <- lapply(d, function(v) { v[!is.na(v) & v == missing_value] <- NA; v })
  if (inherits(spec, "pl_spec")) for (k in spec$constructs) {
    ind <- intersect(k$indicators, names(d))
    if (length(ind) == length(k$indicators) && length(ind) > 1) {
      nm <- paste0(k$name, " (mean)")
      if (!nm %in% names(d)) d[[nm]] <- rowMeans(as.matrix(d[ind]))
    }
  }
  d
}

mod_process_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(width = 360, open = "always",
      shiny::selectInput(ns("model"), "PROCESS model", process_model_choices(), selected = "4"),
      shiny::uiOutput(ns("model_help")),
      shiny::selectizeInput(ns("x"), "X (focal predictor)", choices = NULL),
      shiny::selectizeInput(ns("y"), "Y (outcome)", choices = NULL),
      shiny::conditionalPanel("input.model != '1' && input.model != '2' && input.model != '3'", ns = ns,
        shiny::selectizeInput(ns("m"), "M (mediators, in causal order for model 6)", choices = NULL, multiple = TRUE)),
      shiny::uiOutput(ns("wz")),
      shiny::selectizeInput(ns("cov"), "Covariates", choices = NULL, multiple = TRUE),
      shiny::helpText("Variables are data columns; each multi-item construct of the current model is also offered as the mean of its indicators."),
      bslib::accordion(open = FALSE,
        bslib::accordion_panel("Options",
          shiny::selectInput(ns("cov_in"), "Covariates enter", c("All equations" = "all", "Mediator equations only" = "m", "Y equation only" = "y")),
          shiny::selectInput(ns("center"), "Mean-centre variables that form products", c("No" = "none", "All" = "all", "Only continuous ones" = "continuous")),
          shiny::selectInput(ns("probe"), "Moderator values", c("16th, 50th and 84th percentiles" = "percentiles",
            "Mean and +/- 1 SD" = "sd", "Values I enter" = "values")),
          shiny::conditionalPanel("input.probe == 'values'", ns = ns,
            shiny::textInput(ns("w_values"), "Values of W (comma separated)", ""),
            shiny::textInput(ns("z_values"), "Values of Z (comma separated)", "")),
          shiny::selectInput(ns("se"), "Standard errors", c("Classic OLS" = "classic", "HC0" = "HC0", "HC1" = "HC1",
            "HC2" = "HC2", "HC3" = "HC3", "HC4" = "HC4")),
          shiny::numericInput(ns("nboot"), "Bootstrap samples", 5000, min = 0, step = 1000),
          shiny::selectInput(ns("boot_ci"), "Bootstrap intervals", c("Percentile" = "percentile", "Bias-corrected" = "bc")),
          shiny::selectInput(ns("conf"), "Confidence level", c("95%" = "0.05", "90%" = "0.10", "99%" = "0.01")),
          shiny::numericInput(ns("seed"), "Random seed", 123),
          shiny::checkboxInput(ns("jn"), "Johnson-Neyman technique", TRUE),
          shiny::checkboxInput(ns("contrast"), "Pairwise contrasts of indirect effects", TRUE),
          shiny::checkboxInput(ns("total"), "Total effect of X (unmoderated mediation)", TRUE))),
      shiny::actionButton(ns("run"), "Run PROCESS", class = "btn-primary w-100", icon = shiny::icon("play"))),
    shiny::uiOutput(ns("status")),
    bslib::layout_columns(col_widths = c(3, 9),
      bslib::card(bslib::card_header("Output"),
        shiny::selectInput(ns("table"), NULL, choices = NULL, selectize = FALSE, size = 18),
        shiny::downloadButton(ns("xlsx"), "Excel", class = "btn-outline-primary btn-sm"),
        shiny::downloadButton(ns("html"), "HTML", class = "btn-outline-primary btn-sm")),
      bslib::card(bslib::card_header(shiny::textOutput(ns("table_title"), inline = TRUE)), DT::DTOutput(ns("tab")))),
    shiny::uiOutput(ns("plot_card")))
}

mod_process_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    res <- shiny::reactiveVal(NULL); err <- shiny::reactiveVal(NULL)
    vars <- shiny::reactive(process_variables(state$data, state$spec, state$missing_value))
    def <- shiny::reactive({ mt <- pl_process_models(); mt[mt$model == as.integer(input$model), ] })
    needs <- shiny::reactive({ d <- def(); shiny::req(nrow(d)); unique(unlist(lapply(c(d$xm, d$my, d$xy), function(s) proc_mod(s)$vars))) })
    output$model_help <- shiny::renderUI({
      d <- def(); shiny::req(nrow(d))
      med <- switch(d$mediators, none = "no mediator", parallel = "one or more mediators (in parallel)", serial = "2 to 6 mediators in series")
      lk <- c(if (nzchar(d$xm)) sprintf("X -> M by %s", d$xm), if (nzchar(d$my)) sprintf("M -> Y by %s", d$my),
              if (nzchar(d$xy)) sprintf("X -> Y by %s", d$xy))
      shiny::helpText(sprintf("Needs %s%s.", med, if (length(lk)) paste0("; moderation of ", paste(lk, collapse = ", ")) else ""),
                      "W*Z is a three-way interaction.")
    })
    output$wz <- shiny::renderUI({
      v <- names(vars()); n <- needs()
      shiny::tagList(
        if ("W" %in% n) shiny::selectizeInput(ns("w"), "W (moderator)", choices = v, selected = shiny::isolate(input$w)),
        if ("Z" %in% n) shiny::selectizeInput(ns("z"), "Z (second moderator)", choices = v, selected = shiny::isolate(input$z)))
    })
    shiny::observe({
      v <- names(vars())
      keep <- function(id, multiple = FALSE) { s <- shiny::isolate(input[[id]]); s <- s[s %in% v]
        shiny::updateSelectizeInput(session, id, choices = v, selected = if (length(s)) s else if (!multiple) character() else character()) }
      keep("x"); keep("y"); keep("m", TRUE); keep("cov", TRUE)
    })
    opt <- function(v) { v <- v[!is.na(v) & nzchar(v)]; if (length(v)) v }
    nums <- function(s) { s <- trimws(strsplit(if (is.null(s)) "" else s, ",")[[1]]); v <- suppressWarnings(as.numeric(s[nzchar(s)]))
      if (any(is.na(v))) stop("Moderator values must be numbers separated by commas."); v }
    shiny::observeEvent(input$run, {
      err(NULL)
      out <- tryCatch({
        shiny::req(vars())
        n <- needs(); d <- def()
        if (!nzchar(input$x) || !nzchar(input$y)) stop("Choose X and Y.")
        shiny::withProgress(message = sprintf("PROCESS model %s", input$model), value = 0, {
          pl_process_model(vars(), as.integer(input$model), x = input$x, y = input$y,
            m = if (d$mediators != "none") opt(input$m), w = if ("W" %in% n) opt(input$w), z = if ("Z" %in% n) opt(input$z),
            cov = opt(input$cov), cov_in = input$cov_in, center = input$center, probe = input$probe,
            w_values = if (input$probe == "values" && "W" %in% n) nums(input$w_values),
            z_values = if (input$probe == "values" && "Z" %in% n) nums(input$z_values),
            se_type = input$se, nboot = max(0L, as.integer(input$nboot)), boot_ci = input$boot_ci,
            alpha = as.numeric(input$conf), seed = input$seed, jn = isTRUE(input$jn), contrast = isTRUE(input$contrast),
            total = isTRUE(input$total), progress = function(f) shiny::setProgress(f))
        })
      }, error = function(e) e)
      if (inherits(out, "error")) { err(conditionMessage(out)); res(NULL) } else res(out)
    })
    tables <- shiny::reactive({ shiny::req(res()); pl_process_tables(res()) })
    shiny::observe({
      tb <- tables(); sel <- shiny::isolate(input$table)
      first <- intersect(c("Indirect effects of X on Y", "Conditional effects of the focal predictor", "Model summaries"), names(tb))[1]
      shiny::updateSelectInput(session, "table", choices = names(tb), selected = if (isTRUE(sel %in% names(tb))) sel else first)
    })
    output$status <- shiny::renderUI({
      if (!is.null(err())) return(shiny::div(class = "alert alert-danger", err()))
      r <- res()
      if (is.null(state$data)) return(shiny::div(class = "alert alert-info", "Load data on the Data tab first."))
      if (is.null(r)) return(shiny::div(class = "alert alert-info", "Choose a model and the variables, then Run PROCESS."))
      shiny::div(class = "alert alert-success", sprintf("Model %d: %s. n = %d%s; %d bootstrap samples.", r$model, r$description, r$n,
        if (r$n_dropped) sprintf(" (%d cases with missing values dropped)", r$n_dropped) else "", r$nboot))
    })
    output$table_title <- shiny::renderText({ shiny::req(input$table); input$table })
    output$tab <- DT::renderDT({
      tb <- tables(); shiny::req(input$table %in% names(tb))
      DT::datatable(tb[[input$table]], rownames = FALSE, style = "auto", class = "table table-sm table-hover",
                    options = list(pageLength = 25, dom = "tip", scrollX = TRUE))
    })
    output$plot_card <- shiny::renderUI({
      r <- res(); shiny::req(r, !is.null(r$plot_data))
      bslib::card(bslib::card_header("Interaction plots (other variables at their means)"), shiny::plotOutput(ns("plot"), height = "380px"))
    })
    output$plot <- shiny::renderPlot({
      r <- res(); shiny::req(r, !is.null(r$plot_data))
      with_theme(state, process_plot(r$plot_data))
    })
    output$xlsx <- shiny::downloadHandler(function() sprintf("process-model-%s.xlsx", res()$model),
                                          function(file) pl_export_excel(tables(), file))
    output$html <- shiny::downloadHandler(function() sprintf("process-model-%s.html", res()$model),
                                          function(file) pl_export_html(tables(), file, title = sprintf("PROCESS model %d", res()$model)))
  })
}

# one panel per moderated link: predicted outcome against the focal
# predictor, one line per moderator combination
process_plot <- function(pd) {
  keys <- unique(pd[c("outcome", "focal")])
  op <- graphics::par(mfrow = c(1, nrow(keys)), mar = c(4.5, 4.5, 2.5, 1)); on.exit(graphics::par(op))
  cols <- c("#0f766e", "#b45309", "#1d4ed8", "#be123c", "#6d28d9", "#15803d", "#334155", "#0369a1", "#ca8a04")
  for (i in seq_len(nrow(keys))) {
    d <- pd[pd$outcome == keys$outcome[i] & pd$focal == keys$focal[i], ]
    gs <- unique(d$moderators)
    graphics::plot(range(d$focal_value), range(d$predicted), type = "n", xlab = keys$focal[i], ylab = keys$outcome[i],
                   main = sprintf("%s on %s", keys$focal[i], keys$outcome[i]))
    for (j in seq_along(gs)) { s <- d[d$moderators == gs[j], ]; s <- s[order(s$focal_value), ]
      graphics::lines(s$focal_value, s$predicted, col = cols[(j - 1) %% length(cols) + 1], lwd = 2, lty = (j - 1) %% 3 + 1) }
    graphics::legend("topleft", legend = gs, col = cols[(seq_along(gs) - 1) %% length(cols) + 1], lwd = 2,
                     lty = (seq_along(gs) - 1) %% 3 + 1, bty = "n", cex = 0.8)
  }
}

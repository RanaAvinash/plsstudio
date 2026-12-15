# The PROCESS tab: Hayes' conditional process models by number, on observed
# variables (data columns or the indicator means of the model's constructs)

process_model_choices <- function() {
  mt <- pl_process_models()
  stats::setNames(as.character(mt$model), sprintf("Model %d: %s%s", mt$model, mt$description, ifelse(mt$in_process5, "", " (retired in PROCESS 3/4)")))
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
  bslib::layout_sidebar(fillable = FALSE,
    sidebar = bslib::sidebar(width = 360, open = "always",
      shiny::selectInput(ns("model"), "PROCESS model", process_model_choices(), selected = "4"),
      shiny::uiOutput(ns("model_help")),
      shiny::selectizeInput(ns("x"), "X (focal predictor)", choices = NULL),
      shiny::conditionalPanel("input.model != '74'", ns = ns,
        shiny::selectInput(ns("mcx"), "X is multicategorical", mc_choices())),
      shiny::selectizeInput(ns("y"), "Y (outcome)", choices = NULL),
      shiny::conditionalPanel("input.model != '1' && input.model != '2' && input.model != '3'", ns = ns,
        shiny::selectizeInput(ns("m"), "M (mediators, in model order for models 6 and 80-92)", choices = NULL, multiple = TRUE)),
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
            shiny::textInput(ns("z_values"), "Values of Z (comma separated)", ""),
            shiny::textInput(ns("v_values"), "Values of V (comma separated)", ""),
            shiny::textInput(ns("q_values"), "Values of Q (comma separated)", "")),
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
    bslib::accordion(id = ns("prev_acc"), open = "Model preview",
      bslib::accordion_panel("Model preview", icon = shiny::icon("diagram-project"),
        bslib::layout_columns(col_widths = c(7, 5),
          shiny::plotOutput(ns("preview"), height = "300px"),
          shiny::uiOutput(ns("preview_eq"))))),
    shiny::uiOutput(ns("status")),
    bslib::layout_columns(col_widths = c(3, 9), fill = FALSE,
      bslib::card(min_height = 480, bslib::card_header("Output"),
        shiny::selectInput(ns("table"), NULL, choices = NULL, selectize = FALSE, size = 18),
        shiny::downloadButton(ns("xlsx"), "Excel", class = "btn-outline-primary btn-sm"),
        shiny::downloadButton(ns("html"), "HTML", class = "btn-outline-primary btn-sm")),
      bslib::card(min_height = 480, bslib::card_header(shiny::textOutput(ns("table_title"), inline = TRUE)), DT::DTOutput(ns("tab")))),
    shiny::uiOutput(ns("plot_card")))
}

mod_process_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    res <- shiny::reactiveVal(NULL); err <- shiny::reactiveVal(NULL)
    vars <- shiny::reactive(process_variables(state$data, state$spec, state$missing_value))
    def <- shiny::reactive({ mt <- pl_process_models(); mt[mt$model == as.integer(input$model), ] })
    needs <- shiny::reactive({ d <- def(); shiny::req(nrow(d)); if (nzchar(d$moderators)) strsplit(d$moderators, ", ", fixed = TRUE)[[1]] else character() })
    output$model_help <- shiny::renderUI({
      d <- def(); shiny::req(nrow(d))
      med <- switch(d$mediators, none = "no mediator", parallel = "one or more mediators (in parallel)", serial = "2 to 6 mediators in series",
                    custom = sprintf("%s mediators, in the order the model numbers them (see the preview)", sub("-", " to ", d$n_mediators)))
      mods <- needs()
      shiny::helpText(sprintf("%s. Needs %s%s.", d$description, med,
                              if (length(mods)) paste0(" and moderator", if (length(mods) > 1) "s " else " ", paste(mods, collapse = ", ")) else ""),
                      if (!d$in_process5) "Hayes retired this model from current PROCESS versions; it is estimated from his original template.")
    })
    prev_labels <- shiny::reactive({
      n <- needs(); g <- function(id) { v <- input[[id]]; if (length(v) && nzchar(v[1])) v[1] else NULL }
      c(list(X = g("x"), Y = g("y")), stats::setNames(lapply(tolower(n), g), n))
    })
    prev_m <- shiny::reactive({ m <- input$m; m <- m[nzchar(m)]; if (length(m)) m else NULL })
    output$preview <- shiny::renderPlot({
      d <- def(); shiny::req(nrow(d))
      with_theme(state, pl_process_preview(d$model, if (d$mediators == "none") NULL else prev_m(), prev_labels()))
    }, res = 96)
    output$preview_eq <- shiny::renderUI({
      d <- def(); shiny::req(nrow(d))
      eq <- pl_process_equations(d$model, if (d$mediators == "none") NULL else prev_m(), prev_labels())
      shiny::tagList(
        shiny::tags$p(shiny::tags$strong(sprintf("Model %d", d$model)), ": ", d$description),
        shiny::tags$p(class = "small text-muted", "Equations estimated (covariates are added to the equations chosen under Options):"),
        shiny::tags$ul(class = "small", lapply(eq, function(e) shiny::tags$li(shiny::tags$code(e)))),
        if (!d$in_process5) shiny::tags$p(class = "small text-warning", "Retired from current PROCESS versions; estimated from Hayes' original template."))
    })
    output$wz <- shiny::renderUI({
      v <- names(vars()); n <- needs()
      lab <- c(W = "W (moderator)", Z = "Z (second moderator)", V = "V (third moderator)", Q = "Q (fourth moderator)")
      shiny::tagList(
        lapply(intersect(c("W", "Z", "V", "Q"), n), function(L) {
          id <- tolower(L)
          shiny::tagList(shiny::selectizeInput(ns(id), lab[[L]], choices = v, selected = shiny::isolate(input[[id]])),
            if (L == "W") shiny::selectInput(ns("mcw"), "W is multicategorical", mc_choices(), selected = shiny::isolate(input$mcw)))
        }))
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
            v = if ("V" %in% n) opt(input$v), q = if ("Q" %in% n) opt(input$q),
            mcx = if (d$model != 74 && !is.null(input$mcx)) input$mcx else "none",
            mcw = if ("W" %in% n && !is.null(input$mcw)) input$mcw else "none",
            cov = opt(input$cov), cov_in = input$cov_in, center = input$center, probe = input$probe,
            w_values = if (input$probe == "values" && "W" %in% n) nums(input$w_values),
            z_values = if (input$probe == "values" && "Z" %in% n) nums(input$z_values),
            v_values = if (input$probe == "values" && "V" %in% n) nums(input$v_values),
            q_values = if (input$probe == "values" && "Q" %in% n) nums(input$q_values),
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
    plot_types <- shiny::reactive({ shiny::req(res()); pl_process_plot_types(res()) })
    output$plot_card <- shiny::renderUI({
      pt <- plot_types()
      bslib::card(full_screen = TRUE,
        bslib::card_header(class = "d-flex gap-2 align-items-center", "Plots",
          shiny::div(class = "flex-grow-1", shiny::selectInput(ns("plot_id"), NULL, stats::setNames(pt$id, pt$label),
                                                             selected = shiny::isolate(input$plot_id), width = "100%")),
          shiny::downloadButton(ns("plot_png"), "PNG", class = "btn-outline-primary btn-sm"),
          shiny::downloadButton(ns("plot_svg"), "SVG", class = "btn-outline-primary btn-sm")),
        shiny::plotOutput(ns("plot"), height = "460px"))
    })
    cur_plot <- shiny::reactive({ pt <- plot_types(); if (isTRUE(input$plot_id %in% pt$id)) input$plot_id else pt$id[1] })
    output$plot <- shiny::renderPlot({
      r <- res(); shiny::req(r)
      with_theme(state, pl_process_plot(r, cur_plot()))
    }, res = 96)
    output$plot_png <- shiny::downloadHandler(function() sprintf("process-model-%s-%s.png", res()$model, gsub(":", "-", cur_plot())),
      function(file) { grDevices::png(file, 1600, 1100, res = 180); on.exit(grDevices::dev.off()); pl_process_plot(res(), cur_plot()) })
    output$plot_svg <- shiny::downloadHandler(function() sprintf("process-model-%s-%s.svg", res()$model, gsub(":", "-", cur_plot())),
      function(file) { grDevices::svg(file, 9, 6.2); on.exit(grDevices::dev.off()); pl_process_plot(res(), cur_plot()) })
    output$xlsx <- shiny::downloadHandler(function() sprintf("process-model-%s.xlsx", res()$model),
                                          function(file) pl_export_excel(tables(), file))
    output$html <- shiny::downloadHandler(function() sprintf("process-model-%s.html", res()$model),
                                          function(file) pl_export_html(tables(), file, title = sprintf("PROCESS model %d", res()$model)))
  })
}

mc_choices <- function() c("No" = "none", "Yes, indicator coding" = "indicator", "Yes, sequential coding" = "sequential",
                           "Yes, Helmert coding" = "helmert", "Yes, effect coding" = "effect")

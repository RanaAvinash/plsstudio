# Model builder module: constructs, paths, live diagram, save and load

mod_model_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      bslib::accordion(
        multiple = TRUE, open = c("Constructs", "Paths"),
        bslib::accordion_panel("Constructs",
          shiny::textInput(ns("c_name"), "Name", placeholder = "for example COMP"),
          shiny::selectizeInput(ns("c_ind"), "Indicators", choices = NULL, multiple = TRUE),
          shiny::radioButtons(ns("c_mode"), "Measurement", inline = TRUE,
                              c("Mode A (reflective)" = "A", "Mode B (formative)" = "B")),
          shiny::actionButton(ns("c_add"), "Add construct", class = "btn-primary w-100"),
          shiny::uiOutput(ns("c_list"))),
        bslib::accordion_panel("Paths",
          shiny::selectInput(ns("p_from"), "From", choices = NULL, multiple = TRUE),
          shiny::selectInput(ns("p_to"), "To", choices = NULL, multiple = TRUE),
          shiny::actionButton(ns("p_add"), "Add paths", class = "btn-primary w-100"),
          shiny::uiOutput(ns("p_list"))),
        bslib::accordion_panel("Model file",
          shiny::textInput(ns("m_name"), "Model name", value = "model"),
          shiny::downloadButton(ns("m_save"), "Save model (.json)", class = "w-100 mb-2"),
          shiny::fileInput(ns("m_load"), NULL, accept = ".json", buttonLabel = "Open model"),
          shiny::selectInput(ns("m_example"), "Example models", c("", "simple", "extended"), selectize = FALSE),
          shiny::actionButton(ns("m_clear"), "Clear model", class = "btn-outline-danger w-100"))
      )
    ),
    bslib::card(full_screen = TRUE,
      bslib::card_header("Path model"),
      shiny::uiOutput(ns("status")),
      visNetwork::visNetworkOutput(ns("diagram"), height = "560px"))
  )
}

mod_model_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    used <- shiny::reactive(unlist(lapply(state$constructs, `[[`, "indicators")))
    shiny::observe({
      d <- state$data
      cols <- if (is.null(d)) character() else names(d)[vapply(d, is.numeric, TRUE)]
      shiny::updateSelectizeInput(session, "c_ind", choices = setdiff(cols, used()), server = TRUE)
      nm <- vapply(state$constructs, `[[`, "", "name")
      shiny::updateSelectInput(session, "p_from", choices = nm)
      shiny::updateSelectInput(session, "p_to", choices = nm)
    })
    shiny::observeEvent(input$c_add, {
      nm <- trimws(if (is.null(input$c_name)) "" else input$c_name)
      existing <- vapply(state$constructs, `[[`, "", "name")
      msg <- if (!nzchar(nm)) "Give the construct a name."
        else if (nm %in% existing) "That name is already used."
        else if (!length(input$c_ind)) "Pick at least one indicator."
      if (!is.null(msg)) return(shiny::showNotification(msg, type = "warning"))
      state$constructs <- c(state$constructs, list(pl_construct(nm, input$c_ind, mode = input$c_mode)))
      shiny::updateTextInput(session, "c_name", value = "")
    })
    shiny::observeEvent(input$p_add, {
      if (!length(input$p_from) || !length(input$p_to)) return()
      new <- pl_path(input$p_from, input$p_to)
      new <- Filter(function(p) p$from != p$to, new)
      key <- function(l) vapply(l, function(p) paste(p$from, p$to), "")
      state$paths <- c(state$paths, new[!key(new) %in% key(state$paths)])
    })
    # Remove buttons
    output$c_list <- shiny::renderUI({
      if (!length(state$constructs)) return(shiny::helpText("No constructs yet."))
      shiny::tags$ul(class = "list-unstyled mt-3", lapply(seq_along(state$constructs), function(i) {
        k <- state$constructs[[i]]
        shiny::tags$li(class = "d-flex justify-content-between align-items-start mb-1",
          shiny::span(shiny::strong(k$name), sprintf(" (mode %s, %d items)", k$mode, length(k$indicators))),
          shiny::actionLink(ns(paste0("c_del_", i)), "remove",
                            onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("c_del"), i)))
      }))
    })
    output$p_list <- shiny::renderUI({
      if (!length(state$paths)) return(shiny::helpText("No paths yet."))
      shiny::tags$ul(class = "list-unstyled mt-3", lapply(seq_along(state$paths), function(i) {
        p <- state$paths[[i]]
        shiny::tags$li(class = "d-flex justify-content-between mb-1",
          shiny::span(p$from, "→", p$to),
          shiny::actionLink(ns(paste0("p_del_", i)), "remove",
                            onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("p_del"), i)))
      }))
    })
    shiny::observeEvent(input$c_del, {
      gone <- state$constructs[[input$c_del]]$name
      state$constructs <- state$constructs[-input$c_del]
      state$paths <- Filter(function(p) !(gone %in% c(p$from, p$to)), state$paths)
    })
    shiny::observeEvent(input$p_del, { state$paths <- state$paths[-input$p_del] })
    shiny::observeEvent(input$m_clear, { state$constructs <- list(); state$paths <- list() })
    shiny::observeEvent(input$m_example, {
      shiny::req(nzchar(input$m_example))
      s <- pl_reference_models()[[input$m_example]]
      state$constructs <- s$constructs; state$paths <- s$paths
      shiny::updateTextInput(session, "m_name", value = s$name)
    })
    shiny::observeEvent(input$m_load, {
      s <- tryCatch(pl_spec_from_json(paste(readLines(input$m_load$datapath, warn = FALSE), collapse = "\n")),
                    error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
      if (!is.null(s)) {
        state$constructs <- s$constructs; state$paths <- s$paths
        shiny::updateTextInput(session, "m_name", value = s$name)
      }
    })
    spec <- shiny::reactive({
      if (!length(state$constructs) || !length(state$paths)) return(NULL)
      tryCatch(pl_spec(state$constructs, state$paths,
                       name = if (isTRUE(nzchar(input$m_name))) input$m_name else "model"),
               error = function(e) structure(list(error = conditionMessage(e)), class = "pl_spec_error"))
    })
    shiny::observe({ s <- spec(); state$spec <- if (inherits(s, "pl_spec")) s else NULL })
    output$m_save <- shiny::downloadHandler(
      filename = function() paste0(input$m_name, ".json"),
      content = function(file) writeLines(pl_spec_to_json(spec()), file))
    output$status <- shiny::renderUI({
      s <- spec()
      if (is.null(s)) shiny::p(class = "text-muted", "Add constructs and paths. The diagram updates as you go.")
      else if (inherits(s, "pl_spec_error")) shiny::div(class = "alert alert-warning py-2", s$error)
      else {
        chk <- tryCatch({ if (!is.null(state$data)) pl_validate_spec(s, state$data); NULL },
                        error = function(e) conditionMessage(e))
        if (!is.null(chk)) shiny::div(class = "alert alert-warning py-2", chk)
        else shiny::p(class = "text-success", sprintf("Model is ready: %d constructs, %d paths.",
                                                      length(s$constructs), length(s$paths)))
      }
    })
    output$diagram <- visNetwork::renderVisNetwork({
      s <- spec(); shiny::req(inherits(s, "pl_spec"))
      res <- state$result
      same <- !is.null(res) && identical(pl_spec_to_json(res$spec), pl_spec_to_json(s))
      pl_diagram(s, if (same) res else NULL)
    })
  })
}

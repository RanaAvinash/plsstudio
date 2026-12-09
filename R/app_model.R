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
        bslib::accordion_panel("Higher-order constructs",
          shiny::helpText("Combine lower-order constructs into one construct. Draw paths to and from the higher-order construct."),
          shiny::textInput(ns("h_name"), "Name", placeholder = "for example REP"),
          shiny::selectInput(ns("h_dims"), "Lower-order constructs", choices = NULL, multiple = TRUE),
          shiny::radioButtons(ns("h_type"), "Type", inline = TRUE,
                              c("Reflective (mode A)" = "reflective", "Formative (mode B)" = "formative")),
          shiny::selectInput(ns("h_method"), "Approach", c("Disjoint two-stage" = "disjoint_two_stage",
                                                           "Embedded two-stage" = "embedded_two_stage",
                                                           "Repeated indicators" = "repeated_indicators")),
          shiny::actionButton(ns("h_add"), "Add higher-order construct", class = "btn-primary w-100"),
          shiny::uiOutput(ns("h_list"))),
        bslib::accordion_panel("Moderation",
          shiny::helpText("Adds an interaction term and its paths to the outcome."),
          shiny::selectInput(ns("i_iv"), "Independent construct", choices = NULL),
          shiny::selectInput(ns("i_mod"), "Moderator", choices = NULL),
          shiny::selectInput(ns("i_out"), "Outcome", choices = NULL),
          shiny::selectInput(ns("i_method"), "Interaction term", c("Two-stage (default)" = "two_stage",
            "Product indicator" = "product_indicator", "Orthogonalizing" = "orthogonal")),
          shiny::conditionalPanel(sprintf("input['%s'] == 'product_indicator'", ns("i_method")),
            shiny::selectInput(ns("i_product"), "Product term generation", c("Standardized" = "standardized",
              "Mean-centered" = "mean_centered", "Unstandardized" = "unstandardized"))),
          shiny::actionButton(ns("i_add"), "Add interaction term", class = "btn-primary w-100"),
          shiny::uiOutput(ns("i_list"))),
        bslib::accordion_panel("Model file",
          shiny::textInput(ns("m_name"), "Model name", value = "model"),
          shiny::downloadButton(ns("m_save"), "Save model (.json)", class = "w-100 mb-2"),
          shiny::fileInput(ns("m_load"), NULL, accept = ".json", buttonLabel = "Open model"),
          shiny::selectInput(ns("m_example"), "Example models", c("", "simple", "extended", "moderation", "higher_order"), selectize = FALSE),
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
      inm <- vapply(state$interactions, `[[`, "", "name")
      hnm <- vapply(state$hocs, `[[`, "", "name")
      locs <- unlist(lapply(state$hocs, `[[`, "dimensions"))
      sm <- c(setdiff(nm, locs), hnm)  # constructs that take structural paths
      shiny::updateSelectInput(session, "p_from", choices = c(sm, inm))
      shiny::updateSelectInput(session, "p_to", choices = sm)
      linked <- unique(unlist(lapply(state$paths, function(p) c(p$from, p$to))))
      shiny::updateSelectInput(session, "h_dims", choices = setdiff(nm, c(locs, linked)),
                               selected = shiny::isolate(input$h_dims))
      for (id in c("i_iv", "i_mod", "i_out")) shiny::updateSelectInput(session, id, choices = sm,
        selected = shiny::isolate(input[[id]]))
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
          shiny::span(p$from, "\u2192", p$to),
          shiny::actionLink(ns(paste0("p_del_", i)), "remove",
                            onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("p_del"), i)))
      }))
    })
    shiny::observeEvent(input$c_del, {
      gone <- state$constructs[[input$c_del]]$name
      state$constructs <- state$constructs[-input$c_del]
      gone_h <- Filter(function(h) gone %in% h$dimensions, state$hocs)
      gone <- c(gone, vapply(gone_h, `[[`, "", "name"))
      state$hocs <- Filter(function(h) !h$name %in% gone, state$hocs)
      gone_i <- Filter(function(it) any(gone %in% c(it$iv, it$moderator)), state$interactions)
      gone <- c(gone, vapply(gone_i, `[[`, "", "name"))
      state$interactions <- Filter(function(it) !it$name %in% gone, state$interactions)
      state$paths <- Filter(function(p) !(p$from %in% gone || p$to %in% gone), state$paths)
    })
    shiny::observeEvent(input$p_del, { state$paths <- state$paths[-input$p_del] })
    shiny::observeEvent(input$h_add, {
      nm <- trimws(if (is.null(input$h_name)) "" else input$h_name)
      taken <- c(vapply(state$constructs, `[[`, "", "name"), vapply(state$hocs, `[[`, "", "name"))
      msg <- if (!nzchar(nm)) "Give the higher-order construct a name."
        else if (nm %in% taken) "That name is already used."
        else if (length(input$h_dims) < 2) "Pick at least two lower-order constructs."
      if (!is.null(msg)) return(shiny::showNotification(msg, type = "warning"))
      state$hocs <- c(state$hocs, list(pl_hoc(nm, input$h_dims, input$h_type, input$h_method)))
      shiny::updateTextInput(session, "h_name", value = "")
    })
    output$h_list <- shiny::renderUI({
      if (!length(state$hocs)) return(shiny::helpText("No higher-order constructs."))
      shiny::tags$ul(class = "list-unstyled mt-3", lapply(seq_along(state$hocs), function(i) {
        h <- state$hocs[[i]]
        shiny::tags$li(class = "d-flex justify-content-between align-items-start mb-1",
          shiny::span(shiny::strong(h$name), sprintf(" (%s) of %s", h$type, paste(h$dimensions, collapse = ", "))),
          shiny::actionLink(ns(paste0("h_del_", i)), "remove",
                            onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("h_del"), i)))
      }))
    })
    shiny::observeEvent(input$h_del, {
      gone <- state$hocs[[input$h_del]]$name
      state$hocs <- state$hocs[-input$h_del]
      gone_i <- Filter(function(it) gone %in% c(it$iv, it$moderator), state$interactions)
      gone <- c(gone, vapply(gone_i, `[[`, "", "name"))
      state$interactions <- Filter(function(it) !it$name %in% gone, state$interactions)
      state$paths <- Filter(function(p) !(p$from %in% gone || p$to %in% gone), state$paths)
    })
    shiny::observeEvent(input$i_add, {
      iv <- input$i_iv; mo <- input$i_mod; out <- input$i_out
      if (!isTRUE(nzchar(iv)) || !isTRUE(nzchar(mo)) || !isTRUE(nzchar(out))) return()
      if (length(unique(c(iv, mo, out))) < 3)
        return(shiny::showNotification("Pick three different constructs.", type = "warning"))
      it <- pl_interaction(iv, mo, method = if (is.null(input$i_method)) "two_stage" else input$i_method,
                           product = if (is.null(input$i_product)) "standardized" else input$i_product)
      if (it$name %in% vapply(state$interactions, `[[`, "", "name"))
        return(shiny::showNotification("That interaction term already exists.", type = "warning"))
      state$interactions <- c(state$interactions, list(it))
      key <- function(l) vapply(l, function(p) paste(p$from, p$to), "")
      new <- list(list(from = iv, to = out), list(from = mo, to = out), list(from = it$name, to = out))
      state$paths <- c(state$paths, new[!key(new) %in% key(state$paths)])
    })
    output$i_list <- shiny::renderUI({
      if (!length(state$interactions)) return(shiny::helpText("No interaction terms."))
      shiny::tags$ul(class = "list-unstyled mt-3", lapply(seq_along(state$interactions), function(i) {
        it <- state$interactions[[i]]
        shiny::tags$li(class = "d-flex justify-content-between mb-1",
          shiny::span(shiny::strong(it$name), paste0(" (", interaction_method_label(it), ")")),
          shiny::actionLink(ns(paste0("i_del_", i)), "remove",
                            onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("i_del"), i)))
      }))
    })
    shiny::observeEvent(input$i_del, {
      gone <- state$interactions[[input$i_del]]$name
      state$interactions <- state$interactions[-input$i_del]
      state$paths <- Filter(function(p) p$from != gone, state$paths)
    })
    shiny::observeEvent(input$m_clear, { state$constructs <- list(); state$paths <- list(); state$interactions <- list(); state$hocs <- list() })
    shiny::observeEvent(input$m_example, {
      shiny::req(nzchar(input$m_example))
      s <- pl_reference_models()[[input$m_example]]
      state$constructs <- s$constructs; state$paths <- s$paths; state$interactions <- s$interactions; state$hocs <- s$hocs
      shiny::updateTextInput(session, "m_name", value = s$name)
    })
    shiny::observeEvent(input$m_load, {
      s <- tryCatch(pl_spec_from_json(paste(readLines(input$m_load$datapath, warn = FALSE), collapse = "\n")),
                    error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
      if (!is.null(s)) {
        state$constructs <- s$constructs; state$paths <- s$paths; state$interactions <- s$interactions; state$hocs <- s$hocs
        shiny::updateTextInput(session, "m_name", value = s$name)
      }
    })
    spec <- shiny::reactive({
      if (!length(state$constructs) || !length(state$paths)) return(NULL)
      tryCatch(pl_spec(state$constructs, state$paths,
                       name = if (isTRUE(nzchar(input$m_name))) input$m_name else "model",
                       interactions = state$interactions, hocs = state$hocs),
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
        else shiny::p(class = "text-success", sprintf("Model is ready: %d constructs, %d paths%s.",
          length(s$constructs), length(s$paths),
          paste0(if (length(s$hocs)) sprintf(", %d higher-order construct(s)", length(s$hocs)) else "",
                 if (length(s$interactions)) sprintf(", %d interaction term(s)", length(s$interactions)) else "")))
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

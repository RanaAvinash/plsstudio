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
          shiny::actionButton(ns("m_clear"), "Clear model", class = "btn-outline-danger w-100"),
          shiny::hr(),
          shiny::strong("Models in this project"),
          shiny::selectInput(ns("m_project"), NULL, choices = NULL, selectize = FALSE),
          shiny::div(class = "d-flex gap-2",
            shiny::actionButton(ns("m_switch"), "Open", class = "btn-outline-primary btn-sm flex-fill"),
            shiny::actionButton(ns("m_store"), "Save to project", class = "btn-outline-primary btn-sm flex-fill"),
            shiny::actionButton(ns("m_drop"), "Remove", class = "btn-outline-danger btn-sm")),
          shiny::helpText("Save the current model to the project under its model name, then switch between models. Save the project on the Data tab."))
      )
    ),
    bslib::card(full_screen = TRUE,
      bslib::card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        shiny::span("Path model"),
        shiny::div(class = "btn-group btn-group-sm", role = "group",
          shiny::tags$button(id = paste0(ns("diagram"), "_connect"), type = "button", class = "btn btn-outline-primary",
                             onclick = sprintf("plEditor.toggleConnect('%s')", ns("diagram")), title = "Draw paths (P)", "Draw paths"),
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary",
                             onclick = sprintf("plEditor.remove('%s', '%s')", ns("diagram"), ns("del")), title = "Delete selected (Delete)", "Delete selected"),
          shiny::actionButton(ns("undo"), "Undo", class = "btn-outline-secondary", title = "Undo (Ctrl Z)"),
          shiny::actionButton(ns("redo"), "Redo", class = "btn-outline-secondary", title = "Redo (Ctrl Y)"),
          shiny::actionButton(ns("autolayout"), "Auto layout", class = "btn-outline-secondary"),
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary",
                             onclick = sprintf("plEditor.addNote('%s', '%s')", ns("diagram"), ns("add_note")), title = "Add a note (N)", "Add note"),
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary",
                             onclick = sprintf("plEditor.fit('%s')", ns("diagram")), title = "Fit the diagram (F)", "Fit")),
        shiny::div(class = "btn-group btn-group-sm", role = "group",
          shiny::downloadButton(ns("svg"), "SVG", class = "btn-outline-secondary btn-sm"),
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary",
                             onclick = sprintf("plEditor.png('%s', document.getElementById('%s').value || 'model')", ns("diagram"), ns("m_name")),
                             shiny::icon("download"), "PNG"))),
      shiny::uiOutput(ns("status")),
      shiny::div(id = paste0(ns("diagram"), "_hint"), class = "small text-muted mb-1",
                 "Drag indicators onto the canvas to create a construct, or onto a construct to add them. Double-click a construct to edit it, or an indicator to colour it."),
      bslib::layout_columns(col_widths = c(2, 10), class = "pl-editor",
        shiny::div(class = "pl-chips", shiny::strong(class = "small", "Indicators"),
                   shiny::div(class = "small text-muted mb-1", "Click to select (Shift, Ctrl for several), then drag."),
                   shiny::uiOutput(ns("chips"))),
        shiny::div(id = paste0(ns("diagram"), "_wrap"),
                   ondragover = "plEditor.over(event)",
                   ondrop = sprintf("plEditor.drop(event, '%s', '%s')", ns("diagram"), ns("dropped")),
                   visNetwork::visNetworkOutput(ns("diagram"), height = "600px")))),
    shiny::tags$style(shiny::HTML("
      .pl-chips { max-height: 640px; overflow-y: auto; }
      .pl-chip { display: block; padding: 2px 8px; margin: 2px 0; border: 1px solid #cbd5e1; border-radius: 4px;
                 background: #f8fafc; font-size: 0.85rem; cursor: grab; user-select: none; }
      .pl-chip.selected { background: #ccfbf1; border-color: #0f766e; }
    ")),
    shiny::includeScript(system.file("app", "editor.js", package = "plsstudio")),
    shiny::tags$script(shiny::HTML(sprintf(
      "document.addEventListener('keydown', function (e) { plEditor.key(e, '%s', '%s'); });", ns("diagram"), ns("del"))))
  )
}

# A name for a new construct from its indicators: their common prefix
# (for example comp_1, comp_2 -> COMP), made unique
editor_construct_name <- function(indicators, taken) {
  pre <- indicators[1]
  for (i in indicators[-1]) while (nzchar(pre) && !startsWith(i, pre)) pre <- substr(pre, 1, nchar(pre) - 1)
  pre <- toupper(sub("[_.\\s-]*[0-9]*$", "", pre))
  if (!nzchar(pre)) pre <- if (length(indicators) == 1) toupper(indicators) else "Construct"
  nm <- pre; k <- 1
  while (nm %in% taken) { k <- k + 1; nm <- paste0(pre, k) }
  nm
}

mod_model_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    used <- shiny::reactive(unlist(lapply(state$constructs, `[[`, "indicators")))
    # ---- undo / redo: snapshots of the model taken before each change
    hist <- new.env(); hist$undo <- list(); hist$redo <- list()
    snap <- function() shiny::isolate(list(constructs = state$constructs, paths = state$paths, interactions = state$interactions,
                                           hocs = state$hocs, layout = state$layout, style = state$style, notes = state$notes))
    restore <- function(x) { state$constructs <- x$constructs; state$paths <- x$paths; state$interactions <- x$interactions
                             state$hocs <- x$hocs; state$layout <- x$layout; state$style <- x$style; state$notes <- x$notes }
    commit <- function() { hist$undo <- c(utils::tail(hist$undo, 99), list(snap())); hist$redo <- list() }
    shiny::observeEvent(input$undo, {
      if (!length(hist$undo)) return()
      hist$redo <- c(hist$redo, list(snap())); x <- hist$undo[[length(hist$undo)]]
      hist$undo <- hist$undo[-length(hist$undo)]; restore(x)
    })
    shiny::observeEvent(input$redo, {
      if (!length(hist$redo)) return()
      hist$undo <- c(hist$undo, list(snap())); x <- hist$redo[[length(hist$redo)]]
      hist$redo <- hist$redo[-length(hist$redo)]; restore(x)
    })
    redraw <- shiny::reactiveVal(0)
    shiny::observeEvent(input$autolayout, { commit(); state$layout <- list(); redraw(redraw() + 1) })
    # ---- removing parts of the model
    remove_constructs <- function(gone) {
      state$constructs <- Filter(function(k) !k$name %in% gone, state$constructs)
      gone_h <- Filter(function(h) any(gone %in% c(h$name, h$dimensions)), state$hocs)
      gone <- c(gone, vapply(gone_h, `[[`, "", "name"))
      state$hocs <- Filter(function(h) !h$name %in% gone, state$hocs)
      gone_i <- Filter(function(it) any(gone %in% c(it$name, it$iv, it$moderator)), state$interactions)
      gone <- c(gone, vapply(gone_i, `[[`, "", "name"))
      state$interactions <- Filter(function(it) !it$name %in% gone, state$interactions)
      state$paths <- Filter(function(p) !(p$from %in% gone || p$to %in% gone), state$paths)
      state$layout <- state$layout[setdiff(names(state$layout), gone)]
      state$style <- state$style[setdiff(names(state$style), gone)]
    }
    remove_indicators <- function(items) {
      ks <- state$constructs
      for (i in seq_along(ks)) {
        keep <- setdiff(ks[[i]]$indicators, items)
        if (length(keep) == length(ks[[i]]$indicators)) next
        if (!length(keep)) {
          shiny::showNotification(sprintf("%s needs at least one indicator; delete the construct instead.", ks[[i]]$name),
                                  type = "warning")
          next
        }
        ks[[i]]$indicators <- keep
      }
      state$constructs <- ks
    }
    shiny::observeEvent(input$del, {
      nodes <- as.character(unlist(input$del$nodes)); edges <- as.character(unlist(input$del$edges))
      if (!length(nodes) && !length(edges)) return()
      commit()
      items <- c(sub("^i:", "", nodes[startsWith(nodes, "i:")]), sub("^m:", "", edges[startsWith(edges, "m:")]))
      if (length(items)) remove_indicators(items)
      nts <- sub("^n:", "", nodes[startsWith(nodes, "n:")])
      if (length(nts)) state$notes <- Filter(function(n) !n$id %in% nts, state$notes)
      cons <- nodes[!startsWith(nodes, "i:") & !startsWith(nodes, "n:")]
      if (length(cons)) remove_constructs(cons)
      pe <- sub("^e:", "", edges[startsWith(edges, "e:")])
      if (length(pe)) state$paths <- Filter(function(p) !paste0(p$from, "|", p$to) %in% pe, state$paths)
    })
    # ---- drawing paths on the canvas
    shiny::observeEvent(input$link, {
      from <- input$link$from; to <- input$link$to
      if (startsWith(from, "n:") || startsWith(to, "n:") || from == to) return()
      inm <- vapply(state$interactions, `[[`, "", "name")
      locs <- unlist(lapply(state$hocs, `[[`, "dimensions"))
      if (to %in% inm) return(shiny::showNotification("Interaction terms only take outgoing paths.", type = "warning"))
      if (any(c(from, to) %in% locs))
        return(shiny::showNotification("Draw paths to and from the higher-order construct, not its lower-order constructs.", type = "warning"))
      if (any(vapply(state$paths, function(p) p$from == from && p$to == to, TRUE))) return()
      draft <- structure(list(constructs = state$constructs, hocs = state$hocs, interactions = state$interactions,
                              paths = c(state$paths, list(list(from = from, to = to)))), class = "pl_spec")
      if (is.null(pl_topo_order(draft)))
        return(shiny::showNotification("That path would create a cycle; PLS-SEM needs a recursive model.", type = "warning"))
      commit()
      state$paths <- c(state$paths, list(list(from = from, to = to)))
    })
    # ---- moving constructs
    shiny::observeEvent(input$moved, {
      pos <- input$moved$positions
      if (!length(pos)) return()
      commit()
      lay <- state$layout; nts <- state$notes
      for (k in names(pos)) {
        if (startsWith(k, "n:")) {
          j <- which(vapply(nts, function(n) paste0("n:", n$id), "") == k)
          if (length(j)) { nts[[j]]$x <- as.numeric(pos[[k]]$x); nts[[j]]$y <- as.numeric(pos[[k]]$y) }
        } else lay[[k]] <- list(x = as.numeric(pos[[k]]$x), y = as.numeric(pos[[k]]$y))
      }
      state$layout <- lay; state$notes <- nts
    })
    # ---- dropping indicators
    output$chips <- shiny::renderUI({
      d <- state$data
      cols <- if (is.null(d)) character() else names(d)[vapply(d, is.numeric, TRUE)]
      free <- setdiff(cols, used())
      if (!length(cols)) return(shiny::helpText("Load data first."))
      if (!length(free)) return(shiny::helpText("All indicators are in the model."))
      shiny::tagList(lapply(free, function(v) shiny::div(class = "pl-chip", draggable = "true", `data-ind` = v,
        onclick = "plEditor.chipClick(event, this)", ondragstart = "plEditor.chipDrag(event, this)", v)))
    })
    shiny::observeEvent(input$dropped, {
      items <- unlist(input$dropped$indicators)
      taken_items <- intersect(items, used())
      items <- setdiff(items, taken_items)
      if (length(taken_items)) shiny::showNotification(paste("Already in the model:", paste(taken_items, collapse = ", ")), type = "warning")
      if (!length(items)) return()
      node <- input$dropped$node
      nm <- vapply(state$constructs, `[[`, "", "name")
      commit()
      if (!is.null(node) && node %in% nm) {
        i <- match(node, nm)
        ks <- state$constructs; ks[[i]]$indicators <- c(ks[[i]]$indicators, items); state$constructs <- ks
      } else {
        if (!is.null(node)) shiny::showNotification("Indicators can only be added to ordinary constructs; a new construct was created.")
        taken <- c(nm, vapply(state$hocs, `[[`, "", "name"), vapply(state$interactions, `[[`, "", "name"))
        name <- editor_construct_name(items, taken)
        state$constructs <- c(state$constructs, list(pl_construct(name, items)))
        lay <- state$layout; lay[[name]] <- list(x = as.numeric(input$dropped$x), y = as.numeric(input$dropped$y))
        state$layout <- lay
      }
    })
    # ---- editing a construct (double-click)
    shiny::observeEvent(input$dbl, {
      node <- input$dbl$node
      if (!is.null(node) && startsWith(node, "n:")) {
        n <- Filter(function(n) paste0("n:", n$id) == node, state$notes)
        if (!length(n)) return()
        hist$note <- n[[1]]$id
        return(shiny::showModal(shiny::modalDialog(title = "Edit note", easyClose = TRUE,
          shiny::textAreaInput(ns("n_text"), NULL, n[[1]]$text, rows = 4, width = "100%"),
          footer = shiny::tagList(
            shiny::actionButton(ns("n_delete"), "Delete note", class = "btn-outline-danger me-auto"),
            shiny::modalButton("Cancel"),
            shiny::actionButton(ns("n_save"), "Save", class = "btn-primary")))))
      }
      if (!is.null(node) && startsWith(node, "i:")) {
        hist$indicator <- node
        cur <- state$style[[node]]$color
        return(shiny::showModal(shiny::modalDialog(title = paste("Indicator", sub("^i:", "", node)), easyClose = TRUE,
          shiny::selectInput(ns("i_color"), "Colour", c("Default (grey)" = "", stats::setNames(names(diagram_palette()),
            tools::toTitleCase(names(diagram_palette())))), selected = if (is.null(cur)) "" else cur),
          footer = shiny::tagList(shiny::modalButton("Cancel"),
                                  shiny::actionButton(ns("i_save"), "Save", class = "btn-primary")))))
      }
      nm <- vapply(state$constructs, `[[`, "", "name")
      if (is.null(node) || !node %in% nm) {
        if (!is.null(node))
          shiny::showNotification("Edit higher-order constructs and interaction terms in the sidebar.")
        return()
      }
      k <- state$constructs[[match(node, nm)]]
      d <- state$data
      cols <- if (is.null(d)) character() else names(d)[vapply(d, is.numeric, TRUE)]
      choices <- c(k$indicators, setdiff(cols, used()))
      shiny::showModal(shiny::modalDialog(title = paste("Edit construct", k$name), easyClose = TRUE,
        shiny::textInput(ns("e_name"), "Name", k$name),
        shiny::radioButtons(ns("e_mode"), "Measurement", inline = TRUE, selected = k$mode,
                            c("Mode A (reflective)" = "A", "Mode B (formative)" = "B")),
        shiny::selectizeInput(ns("e_ind"), "Indicators", choices = choices, selected = k$indicators, multiple = TRUE),
        shiny::selectInput(ns("e_color"), "Colour", c("Default" = "", stats::setNames(names(diagram_palette()),
          tools::toTitleCase(names(diagram_palette())))), selected = if (is.null(state$style[[k$name]])) "" else state$style[[k$name]]$color),
        shiny::selectInput(ns("e_icolor"), "Indicator colour", c("Keep as they are" = "keep", "Default (grey)" = "",
          "Same as the construct" = "construct", stats::setNames(names(diagram_palette()),
          tools::toTitleCase(names(diagram_palette())))), selected = "keep"),
        footer = shiny::tagList(
          shiny::actionButton(ns("e_delete"), "Delete construct", class = "btn-outline-danger me-auto"),
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("e_save"), "Save", class = "btn-primary"))))
      hist$editing <- k$name
    })
    shiny::observeEvent(input$i_save, {
      commit()
      sty <- state$style
      sty[[hist$indicator]] <- if (isTRUE(nzchar(input$i_color))) list(color = input$i_color) else NULL
      state$style <- sty
      shiny::removeModal()
    })
    shiny::observeEvent(input$n_save, {
      commit()
      state$notes <- lapply(state$notes, function(n) { if (identical(n$id, hist$note)) n$text <- input$n_text; n })
      shiny::removeModal()
    })
    shiny::observeEvent(input$n_delete, {
      commit(); state$notes <- Filter(function(n) !identical(n$id, hist$note), state$notes); shiny::removeModal()
    })
    shiny::observeEvent(input$add_note, {
      commit()
      id <- as.character(max(c(0, suppressWarnings(as.integer(vapply(state$notes, `[[`, "", "id")))), na.rm = TRUE) + 1)
      state$notes <- c(state$notes, list(list(id = id, text = "Note", x = round(as.numeric(input$add_note$x)),
                                              y = round(as.numeric(input$add_note$y)))))
    })
    shiny::observeEvent(input$e_delete, { commit(); remove_constructs(hist$editing); shiny::removeModal() })
    shiny::observeEvent(input$e_save, {
      old <- hist$editing; new <- trimws(input$e_name)
      taken <- setdiff(c(vapply(state$constructs, `[[`, "", "name"), vapply(state$hocs, `[[`, "", "name"),
                         vapply(state$interactions, `[[`, "", "name")), old)
      msg <- if (!nzchar(new)) "Give the construct a name." else if (new %in% taken) "That name is already used."
        else if (grepl("[*|]", new)) "Names cannot contain * or |." else if (!length(input$e_ind)) "Pick at least one indicator."
      if (!is.null(msg)) return(shiny::showNotification(msg, type = "warning"))
      commit()
      ks <- state$constructs; i <- match(old, vapply(ks, `[[`, "", "name"))
      ks[[i]]$name <- new; ks[[i]]$mode <- input$e_mode; ks[[i]]$indicators <- input$e_ind
      state$constructs <- ks
      sty <- state$style; sty[[old]] <- NULL
      if (isTRUE(nzchar(input$e_color))) sty[[new]] <- list(color = input$e_color)
      ic <- if (is.null(input$e_icolor)) "keep" else input$e_icolor
      if (ic == "construct") ic <- if (isTRUE(nzchar(input$e_color))) input$e_color else
        theme_diagram_groups(if (is.null(state$theme)) "light" else state$theme)[[if (input$e_mode == "B") "Mode B" else "Mode A"]]
      if (ic != "keep") for (i in input$e_ind) sty[[paste0("i:", i)]] <- if (nzchar(ic)) list(color = ic) else NULL
      state$style <- sty
      if (new != old) {
        ren <- function(x) ifelse(x == old, new, x)
        its <- state$interactions; old_i <- vapply(its, `[[`, "", "name")
        its <- lapply(its, function(it) {
          default <- identical(it$name, paste0(it$iv, "*", it$moderator))
          it$iv <- ren(it$iv); it$moderator <- ren(it$moderator)
          if (default) it$name <- paste0(it$iv, "*", it$moderator)
          it })
        new_i <- vapply(its, `[[`, "", "name")
        rn <- function(x) { x <- ren(x); j <- match(x, old_i); ifelse(is.na(j), x, new_i[j]) }
        state$interactions <- its
        state$hocs <- lapply(state$hocs, function(h) { h$dimensions <- ren(h$dimensions); h })
        state$paths <- lapply(state$paths, function(p) list(from = rn(p$from), to = rn(p$to)))
        lay <- state$layout
        if (!is.null(lay[[old]])) { lay[[new]] <- lay[[old]]; lay[[old]] <- NULL }
        for (j in which(old_i != new_i)) if (!is.null(lay[[old_i[j]]])) { lay[[new_i[j]]] <- lay[[old_i[j]]]; lay[[old_i[j]]] <- NULL }
        state$layout <- lay
      }
      shiny::removeModal()
    })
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
      commit()
      state$constructs <- c(state$constructs, list(pl_construct(nm, input$c_ind, mode = input$c_mode)))
      shiny::updateTextInput(session, "c_name", value = "")
    })
    shiny::observeEvent(input$p_add, {
      if (!length(input$p_from) || !length(input$p_to)) return()
      new <- pl_path(input$p_from, input$p_to)
      new <- Filter(function(p) p$from != p$to, new)
      key <- function(l) vapply(l, function(p) paste(p$from, p$to), "")
      commit()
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
    shiny::observeEvent(input$c_del, { commit(); remove_constructs(state$constructs[[input$c_del]]$name) })
    shiny::observeEvent(input$p_del, { commit(); state$paths <- state$paths[-input$p_del] })
    shiny::observeEvent(input$h_add, {
      nm <- trimws(if (is.null(input$h_name)) "" else input$h_name)
      taken <- c(vapply(state$constructs, `[[`, "", "name"), vapply(state$hocs, `[[`, "", "name"))
      msg <- if (!nzchar(nm)) "Give the higher-order construct a name."
        else if (nm %in% taken) "That name is already used."
        else if (length(input$h_dims) < 2) "Pick at least two lower-order constructs."
      if (!is.null(msg)) return(shiny::showNotification(msg, type = "warning"))
      commit()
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
      commit()
      gone <- state$hocs[[input$h_del]]$name
      state$hocs <- state$hocs[-input$h_del]
      gone_i <- Filter(function(it) gone %in% c(it$iv, it$moderator), state$interactions)
      gone <- c(gone, vapply(gone_i, `[[`, "", "name"))
      state$interactions <- Filter(function(it) !it$name %in% gone, state$interactions)
      state$paths <- Filter(function(p) !(p$from %in% gone || p$to %in% gone), state$paths)
      state$layout <- state$layout[setdiff(names(state$layout), gone)]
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
      commit()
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
      commit()
      gone <- state$interactions[[input$i_del]]$name
      state$interactions <- state$interactions[-input$i_del]
      state$paths <- Filter(function(p) p$from != gone, state$paths)
    })
    shiny::observeEvent(input$m_clear, {
      commit()
      state$constructs <- list(); state$paths <- list(); state$interactions <- list(); state$hocs <- list(); state$layout <- list()
      state$style <- list(); state$notes <- list()
      redraw(redraw() + 1)
    })
    shiny::observeEvent(input$m_example, {
      shiny::req(nzchar(input$m_example))
      s <- pl_reference_models()[[input$m_example]]
      commit()
      state$constructs <- s$constructs; state$paths <- s$paths; state$interactions <- s$interactions; state$hocs <- s$hocs
      state$layout <- if (is.null(s$layout)) list() else s$layout
      state$style <- list(); state$notes <- list()
      redraw(redraw() + 1)
      shiny::updateTextInput(session, "m_name", value = s$name)
    })
    load_spec <- function(s) {
      commit()
      state$constructs <- s$constructs; state$paths <- s$paths; state$interactions <- s$interactions; state$hocs <- s$hocs
      state$layout <- if (is.null(s$layout)) list() else s$layout
      state$style <- if (is.null(s$style)) list() else s$style
      state$notes <- if (is.null(s$notes)) list() else s$notes
      redraw(redraw() + 1)
      shiny::updateTextInput(session, "m_name", value = s$name)
    }
    shiny::observeEvent(input$m_load, {
      s <- tryCatch(pl_spec_from_json(paste(readLines(input$m_load$datapath, warn = FALSE), collapse = "\n")),
                    error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
      if (!is.null(s)) load_spec(s)
    })
    shiny::observeEvent(state$load_model, { shiny::req(state$load_model$spec); load_spec(state$load_model$spec) })
    shiny::observe({
      nm <- names(state$models)
      shiny::updateSelectInput(session, "m_project", choices = if (is.null(nm)) character() else nm,
                               selected = shiny::isolate(if (isTRUE(input$m_name %in% nm)) input$m_name else input$m_project))
    })
    shiny::observeEvent(input$m_store, {
      s <- spec()
      if (!inherits(s, "pl_spec")) return(shiny::showNotification("The model is not complete yet.", type = "warning"))
      ms <- state$models; ms[[s$name]] <- s; state$models <- ms
      shiny::updateSelectInput(session, "m_project", selected = s$name)
      shiny::showNotification(sprintf("Saved %s to the project.", s$name))
    })
    shiny::observeEvent(input$m_switch, {
      shiny::req(isTRUE(input$m_project %in% names(state$models)))
      cur <- spec()   # keep the model being left, so switching never loses work
      if (inherits(cur, "pl_spec") && cur$name %in% names(state$models)) { ms <- state$models; ms[[cur$name]] <- cur; state$models <- ms }
      load_spec(state$models[[input$m_project]])
    })
    shiny::observeEvent(input$m_drop, {
      shiny::req(isTRUE(input$m_project %in% names(state$models)))
      ms <- state$models; ms[[input$m_project]] <- NULL; state$models <- ms
    })
    spec <- shiny::reactive({
      if (!length(state$constructs) || !length(state$paths)) return(NULL)
      tryCatch(pl_spec(state$constructs, state$paths,
                       name = if (isTRUE(nzchar(input$m_name))) input$m_name else "model",
                       interactions = state$interactions, hocs = state$hocs, layout = state$layout,
                       style = state$style, notes = state$notes),
               error = function(e) structure(list(error = conditionMessage(e)), class = "pl_spec_error"))
    })
    shiny::observe({ s <- spec(); state$spec <- if (inherits(s, "pl_spec")) s else NULL })
    output$svg <- shiny::downloadHandler(
      filename = function() paste0(if (isTRUE(nzchar(input$m_name))) input$m_name else "model", ".svg"),
      content = function(file) {
        draft <- structure(list(name = "draft", constructs = state$constructs, paths = state$paths, interactions = state$interactions,
                                hocs = state$hocs, layout = state$layout, style = state$style, notes = state$notes), class = "pl_spec")
        s <- spec(); res <- state$result
        same <- inherits(s, "pl_spec") && !is.null(res) && identical(spec_structure_json(res$spec), spec_structure_json(s))
        with_theme(state, pl_diagram_svg(draft, if (same) res else NULL, file = file))
      })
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
    # ---- the canvas: drawn once, then updated in place so the view keeps its zoom
    graph <- shiny::reactive({
      draft <- structure(list(name = "draft", constructs = state$constructs, paths = state$paths,
                              interactions = state$interactions, hocs = state$hocs, layout = state$layout,
                              style = state$style, notes = state$notes), class = "pl_spec")
      s <- spec(); res <- state$result
      same <- inherits(s, "pl_spec") && !is.null(res) && identical(spec_structure_json(res$spec), spec_structure_json(s))
      state$theme
      if (same) res$error_terms <- NULL  # error terms are drawn on the results diagram, not in the editor
      tryCatch(with_theme(state, diagram_graph(draft, if (same) res else NULL)), error = function(e) NULL)
    })
    shown <- new.env(); shown$nodes <- character(); shown$edges <- character()
    output$diagram <- visNetwork::renderVisNetwork({
      redraw()
      g <- shiny::isolate(graph())
      if (is.null(g)) g <- list(nodes = data.frame(id = character(), label = character()),
                                edges = data.frame(id = character(), from = character(), to = character()))
      shown$nodes <- g$nodes$id; shown$edges <- g$edges$id
      id <- ns("diagram")
      diagram_widget(g$nodes, g$edges) |>
        visNetwork::visInteraction(dragNodes = TRUE, zoomView = TRUE, multiselect = TRUE, keyboard = FALSE) |>
        visNetwork::visEvents(
          click = sprintf("function (p) { plEditor.click('%s', '%s', p); }", id, ns("link")),
          doubleClick = sprintf("function (p) { if (p.nodes.length) Shiny.setInputValue('%s', {node: p.nodes[0], t: Date.now()}, {priority: 'event'}); }", ns("dbl")),
          dragStart = sprintf("function (p) { plEditor.dragStart('%s', p); }", id),
          dragging = sprintf("function (p) { plEditor.dragging('%s'); }", id),
          dragEnd = sprintf("function (p) { plEditor.dragEnd('%s', '%s', p); }", id, ns("moved")))
    })
    shiny::observe({
      g <- graph(); shiny::req(g)
      px <- visNetwork::visNetworkProxy(ns("diagram"))
      gone_e <- setdiff(shown$edges, g$edges$id); gone_n <- setdiff(shown$nodes, g$nodes$id)
      if (length(gone_e)) visNetwork::visRemoveEdges(px, gone_e)
      if (length(gone_n)) visNetwork::visRemoveNodes(px, gone_n)
      if (nrow(g$nodes)) visNetwork::visUpdateNodes(px, g$nodes)
      if (nrow(g$edges)) visNetwork::visUpdateEdges(px, g$edges)
      shown$nodes <- g$nodes$id; shown$edges <- g$edges$id
    })
  })
}

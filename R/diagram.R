#' Path diagram
#'
#' Draws the model with visNetwork: constructs as ellipses (mode A teal,
#' mode B amber), indicators as boxes. With a result, edges show path
#' coefficients and outer loadings or weights, and endogenous constructs
#' show their R2.

pl_diagram <- function(spec, res = NULL, show_indicators = TRUE, digits = 3) {
  if (!requireNamespace("visNetwork", quietly = TRUE)) stop("Package visNetwork is not installed.")
  g <- diagram_graph(spec, res, show_indicators, digits)
  diagram_widget(g$nodes, g$edges)
}

# Nodes and edges of the diagram. Works on a draft model too (constructs
# without paths), for the editor. Construct positions come from
# spec$layout where set, otherwise from a layered layout by causal depth.
diagram_graph <- function(spec, res = NULL, show_indicators = TRUE, digits = 3) {
  notes <- diagram_notes(spec$notes)
  if (!length(spec$constructs) && !length(spec$hocs) && !length(spec$interactions))
    return(list(nodes = diagram_colors(rbind(data.frame(id = character(), label = character(), shape = character(), group = character(),
                                                        x = numeric(), y = numeric(), owner = character()), notes), NULL),
                edges = data.frame(id = character(), from = character(), to = character(), arrows = character())))
  layout <- spec$layout
  style <- spec$style
  inter <- vapply(spec$interactions, `[[`, "", "name")
  hocs <- spec$hocs
  hnames <- vapply(hocs, `[[`, "", "name")
  spec <- spec_hoc_repeated(spec_expand_interactions(spec))  # draw HOCs with their LOCs
  nm <- spec_names(spec)
  f <- function(x) formatC(x, digits = digits, format = "f")
  r2 <- if (!is.null(res)) stats::setNames(res$r2$r2, res$r2$construct) else numeric()
  modes <- vapply(spec$constructs, `[[`, "", "mode")
  E <- spec_edges(spec)
  # causal depth gives the left-to-right level; LOCs always sit left of their HOC
  L <- E
  flip <- L$from %in% hnames & L$to %in% unlist(lapply(hocs, `[[`, "dimensions"))
  L[flip, c("from", "to")] <- L[flip, c("to", "from")]
  depth <- stats::setNames(rep(0, length(nm)), nm)
  for (pass in seq_along(nm)) for (k in nm) { p <- L$from[L$to == k]; if (length(p)) depth[k] <- max(depth[p]) + 1 }
  lv <- data.frame(id = nm,
                   label = ifelse(nm %in% names(r2), paste0(nm, "\nR² ", f(r2[nm])), nm),
                   shape = ifelse(nm %in% inter, "diamond", "ellipse"),
                   group = ifelse(nm %in% inter, "Interaction", ifelse(nm %in% hnames, "Higher-order",
                                                                    ifelse(modes == "B", "Mode B", "Mode A"))),
                   stringsAsFactors = FALSE)
  # Fixed layout: one column per causal depth; each construct gets vertical
  # room for its indicators, which sit to its left (exogenous) or right.
  col_w <- 460; row_h <- 30
  nind <- vapply(spec$constructs, function(k) if (k$name %in% c(inter, hnames) || !show_indicators) 0L else length(k$indicators), 1L)
  names(nind) <- nm
  room <- pmax(nind * row_h, 70) + 40
  y <- stats::setNames(numeric(length(nm)), nm)
  for (d in unique(depth)) {
    ks <- nm[depth == d]
    edges_y <- cumsum(c(0, room[ks]))
    y[ks] <- (edges_y[-1] + edges_y[-length(edges_y)]) / 2 - edges_y[length(edges_y)] / 2
  }
  lv$x <- depth[nm] * col_w
  lv$y <- y[nm]
  for (k in intersect(names(layout), nm)) { lv$x[lv$id == k] <- layout[[k]]$x; lv$y[lv$id == k] <- layout[[k]]$y }
  lv$owner <- lv$id
  has_in <- depth[nm] > 0
  # edge labels: path coefficients; for a two-stage HOC, the stage-2 loading
  # or weight of each LOC
  elab <- function(from, to) {
    if (is.null(res)) return("")
    v <- res$paths$coef[res$paths$from == from & res$paths$to == to]
    if (!length(v)) {
      h <- if (from %in% hnames) from else to; d <- if (from %in% hnames) to else from
      tab <- if (any(vapply(spec$constructs, function(k) k$name == h && k$mode == "B", TRUE))) res$outer_weights else res$outer_loadings
      v <- tab$value[tab$construct == h & tab$indicator == d]
    }
    if (length(v)) f(v[1]) else ""
  }
  edges <- data.frame(id = if (nrow(E)) paste0("e:", E$from, "|", E$to) else character(), from = E$from, to = E$to,
                      arrows = rep("to", nrow(E)), width = rep(2, nrow(E)),
                      dashes = E$from %in% inter,
                      label = if (nrow(E)) mapply(elab, E$from, E$to, USE.NAMES = FALSE) else character(),
                      stringsAsFactors = FALSE)
  # an edge that skips a column is curved so it does not run through a construct
  # (only in the automatic layout: positions the user set are joined straight)
  skip <- abs(depth[E$to] - depth[E$from]) > 1 & !(E$from %in% names(layout) & E$to %in% names(layout))
  edges$smooth.enabled <- skip
  edges$smooth.type <- rep("curvedCW", nrow(E))
  edges$smooth.roundness <- rep(0.25, nrow(E))
  nodes <- lv
  if (show_indicators && length(spec$constructs)) {
    ind <- do.call(rbind, lapply(Filter(function(k) !k$name %in% c(inter, hnames) && length(k$indicators), spec$constructs), function(k) {
      cx <- lv$x[lv$id == k$name]; cy <- lv$y[lv$id == k$name]
      data.frame(
      id = paste0("i:", k$indicators), label = k$indicators, shape = "box", group = "Indicator",
      x = cx + ifelse(unname(has_in[nm == k$name]), 175, -190),
      y = cy + (seq_along(k$indicators) - (length(k$indicators) + 1) / 2) * row_h,
      owner = k$name, construct = k$name, mode = k$mode,
      indicator = k$indicators, stringsAsFactors = FALSE)}))
    lab <- if (is.null(res)) rep("", nrow(ind)) else {
      tab <- ifelse(ind$mode == "B", "weights", "loadings")
      mapply(function(cn, i, t) {
        d <- if (t == "weights") res$outer_weights else res$outer_loadings
        v <- d$value[d$construct == cn & d$indicator == i]
        # LOC indicators of a two-stage HOC come from stage 1
        if (!length(v) && !is.null(res$hoc_stage1)) {
          d <- if (t == "weights") res$hoc_stage1$outer_weights else res$hoc_stage1$outer_loadings
          v <- d$value[d$construct == cn & d$indicator == i]
        }
        if (length(v)) f(v[1]) else "" }, ind$construct, ind$indicator, tab)
    }
    ie <- data.frame(id = paste0("m:", ind$indicator), from = ifelse(ind$mode == "B", ind$id, ind$construct),
                     to = ifelse(ind$mode == "B", ind$construct, ind$id),
                     arrows = "to", width = 1, dashes = FALSE, label = unname(lab),
                     smooth.enabled = FALSE, smooth.type = "curvedCW", smooth.roundness = 0.25, stringsAsFactors = FALSE)
    if (!is.null(ind)) {
      nodes <- rbind(nodes, ind[names(lv)])
      edges <- rbind(edges, ie)
    }
  }
  # CB-SEM error terms: E for each indicator, e (disturbance) for each
  # endogenous construct, labelled with the standardised error variance
  et <- res$error_terms
  if (!is.null(et) && nrow(et)) {
    en <- list(); ee <- list()
    for (r in seq_len(nrow(et))) {
      tm <- et$term[r]; if (!nzchar(tm) || isTRUE(et$fixed[r])) next  # fixed (single-item) errors are only in the table
      tgt <- if (startsWith(tm, "E")) paste0("i:", et$variable[r]) else et$variable[r]
      j <- match(tgt, nodes$id); if (is.na(j)) next
      if (startsWith(tm, "E")) {
        own <- nodes$owner[j]; side <- sign(nodes$x[j] - lv$x[lv$id == own][1]); if (!length(side) || side == 0) side <- 1
        x <- nodes$x[j] + side * 200; y <- nodes$y[j]
      } else { x <- nodes$x[j]; y <- nodes$y[j] - 175 }
      en[[length(en) + 1]] <- data.frame(id = paste0("err:", tgt), label = tm, shape = "ellipse",
                                         group = "Error", x = x, y = y, owner = nodes$owner[j], stringsAsFactors = FALSE)
      ee[[length(ee) + 1]] <- data.frame(id = paste0("x:", tgt), from = paste0("err:", tgt), to = tgt, arrows = "to", width = 1,
                                         dashes = FALSE, label = f(et$std[r]), smooth.enabled = FALSE, smooth.type = "curvedCW",
                                         smooth.roundness = 0.25, stringsAsFactors = FALSE)
    }
    if (length(en)) { nodes <- rbind(nodes, do.call(rbind, en)); edges <- rbind(edges, do.call(rbind, ee)) }
  }
  nodes <- rbind(nodes, notes)
  big <- !nodes$shape %in% c("box", "text") & nodes$group != "Error"
  nodes$font.size <- ifelse(big, 30, ifelse(nodes$group == "Note", 18, ifelse(nodes$group == "Error", 16, 20)))
  nodes$margin <- ifelse(big, 14, ifelse(nodes$group == "Note", 10, 6))
  nodes <- diagram_colors(nodes, style)
  # the labels are built as UTF-8 (the R-squared sign); mark them so in any locale
  Encoding(nodes$label) <- "UTF-8"
  list(nodes = nodes, edges = edges)
}

#' Colours for constructs and indicators in the diagram
#'
#' Named fill and border pairs. The default for each kind of construct is
#' used unless the model's `style` picks another (keyed by construct name,
#' or by `"i:<indicator>"` for an indicator). The set is chosen to stay
#' distinguishable with the common forms of colour blindness.
diagram_palette <- function() {
  list(teal = c("#ccfbf1", "#0f766e"), amber = c("#fef3c7", "#b45309"), blue = c("#dbeafe", "#1d4ed8"),
       violet = c("#ede9fe", "#6d28d9"), rose = c("#ffe4e6", "#be123c"), green = c("#dcfce7", "#15803d"),
       sky = c("#e0f2fe", "#0369a1"), slate = c("#e2e8f0", "#334155"), white = c("#ffffff", "#64748b"),
       oi_blue = c("#cce3f0", "#0072B2"), oi_orange = c("#fbecc8", "#E69F00"), oi_vermillion = c("#f7dccb", "#D55E00"),
       oi_purple = c("#f2e0ea", "#CC79A7"), oi_green = c("#cdeee3", "#009E73"), oi_sky = c("#dff0fa", "#56B4E9"))
}

# explicit colours on every node, so the editor can change them in place
diagram_colors <- function(nodes, style) {
  pal <- diagram_palette()
  groups <- theme_diagram_groups(current_theme())
  key <- vapply(seq_len(nrow(nodes)), function(i) {
    st <- style[[nodes$id[i]]]$color
    if (!is.null(st) && st %in% names(pal)) st else {
      g <- groups[[nodes$group[i]]]; if (is.null(g)) "" else g }
  }, "")
  bg <- vapply(key, function(k) if (nzchar(k)) pal[[k]][1] else "", "", USE.NAMES = FALSE)
  bd <- vapply(key, function(k) if (nzchar(k)) pal[[k]][2] else "", "", USE.NAMES = FALSE)
  ind <- nodes$group == "Indicator"; note <- nodes$group == "Note"
  # indicators are grey unless the model's style gives them a colour
  plain <- ind & !vapply(nodes$id, function(id) isTRUE(style[[id]]$color %in% names(pal)), TRUE)
  bg[plain] <- "#f8fafc"; bd[plain] <- "#94a3b8"
  bg[note] <- "#fefce8"; bd[note] <- "#ca8a04"
  err <- nodes$group == "Error"; bg[err] <- "#ffffff"; bd[err] <- "#64748b"
  nodes$color.background <- bg; nodes$color.border <- bd
  nodes$color.highlight.background <- bg; nodes$color.highlight.border <- rep("#0f172a", nrow(nodes))
  nodes
}

diagram_notes <- function(notes) {
  if (!length(notes)) return(NULL)
  data.frame(id = vapply(notes, function(n) paste0("n:", n$id), ""), label = vapply(notes, function(n) n$text, ""),
             shape = "box", group = "Note", x = vapply(notes, function(n) as.numeric(n$x), 0),
             y = vapply(notes, function(n) as.numeric(n$y), 0), owner = vapply(notes, function(n) paste0("n:", n$id), ""),
             stringsAsFactors = FALSE)
}

diagram_widget <- function(nodes, edges) {
  visNetwork::visNetwork(nodes, edges, width = "100%") |>
    visNetwork::visGroups(groupname = "Mode A", color = list(background = "#ccfbf1", border = "#0f766e")) |>
    visNetwork::visGroups(groupname = "Mode B", color = list(background = "#fef3c7", border = "#b45309")) |>
    visNetwork::visGroups(groupname = "Higher-order", color = list(background = "#dbeafe", border = "#1d4ed8")) |>
    visNetwork::visGroups(groupname = "Interaction", color = list(background = "#ede9fe", border = "#6d28d9")) |>
    visNetwork::visGroups(groupname = "Indicator", color = list(background = "#f8fafc", border = "#94a3b8")) |>
    visNetwork::visEdges(font = list(size = 20, background = "white", align = "middle"),
                         color = list(color = "#475569")) |>
    visNetwork::visPhysics(enabled = FALSE) |>
    visNetwork::visInteraction(dragNodes = TRUE, zoomView = TRUE) |>
    visNetwork::visOptions(highlightNearest = FALSE)
}

#' Export the path diagram as SVG
#'
#' Draws the same nodes, edges, positions, colours and labels as
#' [pl_diagram()] into a standalone SVG document. With `file`, writes it
#' there and returns the path invisibly; otherwise returns the SVG text.
pl_diagram_svg <- function(spec, res = NULL, file = NULL, show_indicators = TRUE, digits = 3) {
  g <- diagram_graph(spec, res, show_indicators, digits)
  N <- g$nodes; E <- g$edges
  esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
  fs <- if (is.null(N$font.size)) rep(20, nrow(N)) else N$font.size
  mg <- if (is.null(N$margin)) rep(6, nrow(N)) else N$margin
  lines <- strsplit(enc2utf8(N$label), "\n", fixed = TRUE)
  tw <- vapply(seq_len(nrow(N)), function(i) max(nchar(lines[[i]], type = "chars"), 1) * fs[i] * 0.56, 0)
  th <- vapply(seq_len(nrow(N)), function(i) length(lines[[i]]) * fs[i] * 1.2, 0)
  w <- tw + 2 * mg; h <- th + 2 * mg
  ell <- N$shape == "ellipse"; dia <- N$shape == "diamond"
  hw <- ifelse(ell, w / 2 * 1.15, ifelse(dia, 25, w / 2)); hh <- ifelse(ell, h / 2 * 1.15, ifelse(dia, 25, h / 2))
  # distance from the centre to the shape's edge in direction (dx, dy)
  reach <- function(i, dx, dy) {
    d <- sqrt(dx^2 + dy^2); if (d == 0) return(0); ux <- dx / d; uy <- dy / d
    if (ell[i]) 1 / sqrt((ux / hw[i])^2 + (uy / hh[i])^2)
    else if (dia[i]) hw[i] / (abs(ux) + abs(uy))
    else min(if (ux != 0) hw[i] / abs(ux) else Inf, if (uy != 0) hh[i] / abs(uy) else Inf)
  }
  f1 <- function(x) sprintf("%.1f", x)
  out <- character()
  if (nrow(E)) for (k in seq_len(nrow(E))) {
    a <- match(E$from[k], N$id); b <- match(E$to[k], N$id); if (is.na(a) || is.na(b)) next
    x1 <- N$x[a]; y1 <- N$y[a]; x2 <- N$x[b]; y2 <- N$y[b]
    curved <- isTRUE(E$smooth.enabled[k])
    dash <- if (isTRUE(E$dashes[k])) ' stroke-dasharray="8 6"' else ""
    wd <- if (is.null(E$width)) 2 else E$width[k]
    if (curved) {
      mx <- (x1 + x2) / 2; my <- (y1 + y2) / 2; L <- sqrt((x2 - x1)^2 + (y2 - y1)^2)
      cx <- mx - (y2 - y1) / L * L * 0.25; cy <- my + (x2 - x1) / L * L * 0.25
      ra <- reach(a, cx - x1, cy - y1); rb <- reach(b, cx - x2, cy - y2)
      d1 <- sqrt((cx - x1)^2 + (cy - y1)^2); d2 <- sqrt((cx - x2)^2 + (cy - y2)^2)
      sx <- x1 + (cx - x1) / d1 * ra; sy <- y1 + (cy - y1) / d1 * ra
      ex <- x2 + (cx - x2) / d2 * rb; ey <- y2 + (cy - y2) / d2 * rb
      out <- c(out, sprintf('<path d="M%s %s Q%s %s %s %s" fill="none" stroke="#475569" stroke-width="%s"%s marker-end="url(#arrow)"/>',
                            f1(sx), f1(sy), f1(cx), f1(cy), f1(ex), f1(ey), wd, dash))
      lx <- 0.25 * sx + 0.5 * cx + 0.25 * ex; ly <- 0.25 * sy + 0.5 * cy + 0.25 * ey
    } else {
      ra <- reach(a, x2 - x1, y2 - y1); rb <- reach(b, x1 - x2, y1 - y2); L <- sqrt((x2 - x1)^2 + (y2 - y1)^2)
      if (L == 0) next
      sx <- x1 + (x2 - x1) / L * ra; sy <- y1 + (y2 - y1) / L * ra
      ex <- x2 - (x2 - x1) / L * rb; ey <- y2 - (y2 - y1) / L * rb
      out <- c(out, sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#475569" stroke-width="%s"%s marker-end="url(#arrow)"/>',
                            f1(sx), f1(sy), f1(ex), f1(ey), wd, dash))
      lx <- (sx + ex) / 2; ly <- (sy + ey) / 2
    }
    lab <- if (is.null(E$label)) "" else E$label[k]
    if (!is.na(lab) && nzchar(lab)) {
      ef <- if (wd < 2) 13 else 16
      lw <- nchar(lab) * ef * 0.56 + 6
      out <- c(out, sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="white"/><text x="%s" y="%s" font-size="%s" text-anchor="middle" fill="#0f172a">%s</text>',
                            f1(lx - lw / 2), f1(ly - ef * 0.65), f1(lw), f1(ef * 1.3), f1(lx), f1(ly + ef * 0.35), ef, esc(lab)))
    }
  }
  for (i in seq_len(nrow(N))) {
    x <- N$x[i]; y <- N$y[i]; bg <- N$color.background[i]; bd <- N$color.border[i]
    shape <- if (ell[i]) sprintf('<ellipse cx="%s" cy="%s" rx="%s" ry="%s" fill="%s" stroke="%s" stroke-width="2"/>', f1(x), f1(y), f1(hw[i]), f1(hh[i]), bg, bd)
      else if (dia[i]) sprintf('<polygon points="%s,%s %s,%s %s,%s %s,%s" fill="%s" stroke="%s" stroke-width="2"/>',
                               f1(x), f1(y - 25), f1(x + 25), f1(y), f1(x), f1(y + 25), f1(x - 25), f1(y), bg, bd)
      else sprintf('<rect x="%s" y="%s" width="%s" height="%s" rx="4" fill="%s" stroke="%s" stroke-width="1"/>',
                   f1(x - hw[i]), f1(y - hh[i]), f1(2 * hw[i]), f1(2 * hh[i]), bg, bd)
    ty <- if (dia[i]) y + 25 + fs[i] * 1.1 else y - th[i] / 2 + fs[i] * 0.95
    txt <- paste(vapply(seq_along(lines[[i]]), function(j) sprintf('<tspan x="%s" y="%s">%s</tspan>', f1(x), f1(ty + (j - 1) * fs[i] * 1.2),
                                                                     esc(lines[[i]][j])), ""), collapse = "")
    out <- c(out, shape, sprintf('<text font-size="%s" text-anchor="middle" fill="#0f172a">%s</text>', fs[i], txt))
  }
  pad <- 40
  x0 <- min(N$x - hw, 0) - pad; x1 <- max(N$x + hw, 0) + pad
  y0 <- min(N$y - hh, 0) - pad; y1 <- max(N$y + hh + ifelse(dia, 2 * fs, 0), 0) + pad
  svg <- paste0(sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="%s %s %s %s" width="%s" height="%s" font-family="Helvetica, Arial, sans-serif">\n',
                        f1(x0), f1(y0), f1(x1 - x0), f1(y1 - y0), round(x1 - x0), round(y1 - y0)),
                '<defs><marker id="arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="8" markerHeight="8" orient="auto-start-reverse">',
                '<path d="M0,0 L10,5 L0,10 z" fill="#475569"/></marker></defs>\n',
                sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="white"/>\n', f1(x0), f1(y0), f1(x1 - x0), f1(y1 - y0)),
                paste(out, collapse = "\n"), "\n</svg>\n")
  if (is.null(file)) return(svg)
  writeLines(enc2utf8(svg), file, useBytes = TRUE)
  invisible(file)
}

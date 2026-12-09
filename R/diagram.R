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
  if (!length(spec$constructs) && !length(spec$hocs) && !length(spec$interactions))
    return(list(nodes = data.frame(id = character(), label = character(), shape = character(), group = character(),
                                   x = numeric(), y = numeric(), owner = character()),
                edges = data.frame(id = character(), from = character(), to = character(), arrows = character())))
  layout <- spec$layout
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
  skip <- abs(depth[E$to] - depth[E$from]) > 1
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
  big <- nodes$shape != "box"
  nodes$font.size <- ifelse(big, 30, 20)
  nodes$margin <- ifelse(big, 14, 6)
  # the labels are built as UTF-8 (the R-squared sign); mark them so in any locale
  Encoding(nodes$label) <- "UTF-8"
  list(nodes = nodes, edges = edges)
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

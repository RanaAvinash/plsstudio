#' Path diagram
#'
#' Draws the model with visNetwork: constructs as ellipses (mode A teal,
#' mode B amber), indicators as boxes. With a result, edges show path
#' coefficients and outer loadings or weights, and endogenous constructs
#' show their R2.

pl_diagram <- function(spec, res = NULL, show_indicators = TRUE, digits = 3) {
  if (!requireNamespace("visNetwork", quietly = TRUE)) stop("Package visNetwork is not installed.")
  nm <- spec_names(spec)
  f <- function(x) formatC(x, digits = digits, format = "f")
  r2 <- if (!is.null(res)) stats::setNames(res$r2$r2, res$r2$construct) else numeric()
  modes <- vapply(spec$constructs, `[[`, "", "mode")
  ord <- pl_topo_order(spec)
  E <- spec_edges(spec)
  # causal depth gives the left-to-right level
  depth <- stats::setNames(rep(0, length(nm)), nm)
  for (k in ord) { p <- E$from[E$to == k]; if (length(p)) depth[k] <- max(depth[p]) + 1 }
  lv <- data.frame(id = nm,
                   label = ifelse(nm %in% names(r2), paste0(nm, "\nR² ", f(r2[nm])), nm),
                   shape = "ellipse", group = ifelse(modes == "B", "Mode B", "Mode A"),
                   level = 2 * depth[nm] + 1, stringsAsFactors = FALSE)
  edges <- data.frame(from = E$from, to = E$to, arrows = "to", width = 2,
                      label = if (is.null(res)) "" else f(res$paths$coef), stringsAsFactors = FALSE)
  nodes <- lv
  if (show_indicators) {
    ind <- do.call(rbind, lapply(spec$constructs, function(k) data.frame(
      id = paste0("i:", k$indicators), label = k$indicators, shape = "box", group = "Indicator",
      level = 2 * depth[[k$name]] + ifelse(depth[[k$name]] == 0, 0, 2) , construct = k$name, mode = k$mode,
      indicator = k$indicators, stringsAsFactors = FALSE)))
    lab <- if (is.null(res)) rep("", nrow(ind)) else {
      tab <- ifelse(ind$mode == "B", "weights", "loadings")
      mapply(function(cn, i, t) {
        d <- if (t == "weights") res$outer_weights else res$outer_loadings
        f(d$value[d$construct == cn & d$indicator == i]) }, ind$construct, ind$indicator, tab)
    }
    ie <- data.frame(from = ifelse(ind$mode == "B", ind$id, ind$construct),
                     to = ifelse(ind$mode == "B", ind$construct, ind$id),
                     arrows = "to", width = 1, label = unname(lab), stringsAsFactors = FALSE)
    nodes <- rbind(nodes, ind[names(lv)])
    edges <- rbind(edges, ie)
  }
  nodes$font.size <- ifelse(nodes$shape == "ellipse", 30, 20)
  nodes$margin <- ifelse(nodes$shape == "ellipse", 14, 6)
  visNetwork::visNetwork(nodes, edges, width = "100%") |>
    visNetwork::visGroups(groupname = "Mode A", color = list(background = "#ccfbf1", border = "#0f766e")) |>
    visNetwork::visGroups(groupname = "Mode B", color = list(background = "#fef3c7", border = "#b45309")) |>
    visNetwork::visGroups(groupname = "Indicator", color = list(background = "#f8fafc", border = "#94a3b8")) |>
    visNetwork::visEdges(font = list(size = 20, background = "white", align = "middle"), smooth = FALSE,
                         color = list(color = "#475569")) |>
    visNetwork::visHierarchicalLayout(direction = "LR", levelSeparation = 260, nodeSpacing = 46) |>
    visNetwork::visPhysics(enabled = FALSE) |>
    visNetwork::visInteraction(dragNodes = TRUE, zoomView = TRUE) |>
    visNetwork::visOptions(highlightNearest = FALSE)
}

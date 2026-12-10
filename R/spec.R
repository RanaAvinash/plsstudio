#' Model specification
#'
#' A model is a plain list that serialises to JSON, so the Shiny editor,
#' project files and every engine share one format.
#'
#' Constructs carry a measurement mode, matching the PLS-SEM terminology:
#' "A" (reflective / correlation weights) or "B" (formative / regression
#' weights). `type` records whether a construct is a composite or a common
#' factor; consistent PLS (PLSc) corrects common factors.

pl_construct <- function(name, indicators, mode = c("A", "B"),
                         type = c("composite", "factor")) {
  mode <- match.arg(mode)
  type <- match.arg(type)
  stopifnot(is.character(name), length(name) == 1, nzchar(name),
            is.character(indicators), length(indicators) >= 1)
  list(name = name, indicators = unname(indicators), mode = mode, type = type)
}

pl_path <- function(from, to) {
  stopifnot(is.character(from), is.character(to))
  grid <- expand.grid(from = from, to = to, stringsAsFactors = FALSE)
  lapply(seq_len(nrow(grid)), function(i) list(from = grid$from[i], to = grid$to[i]))
}

#' Interaction term for moderation
#'
#' `iv` and `moderator` are construct names. Methods:
#'
#' * "two_stage" (default, as in SmartPLS 4): the term is the product of
#'   the standardised construct scores from the main-effects model, entered
#'   as a single-indicator construct. Its coefficient is reported for that
#'   product, not re-standardised.
#' * "product_indicator": the term is a mode A construct measured by every
#'   pairwise product of the two constructs' indicators. `product` sets how
#'   the indicators are scaled before multiplying: "standardized" (default),
#'   "mean_centered" or "unstandardized".
#' * "orthogonal": like product indicators (standardised), but each product
#'   is replaced by its residual from a regression on all the indicators of
#'   both constructs, so the term is uncorrelated with them.
pl_interaction <- function(iv, moderator, name = paste0(iv, "*", moderator),
                           method = c("two_stage", "product_indicator", "orthogonal"),
                           product = c("standardized", "mean_centered", "unstandardized")) {
  method <- match.arg(method)
  product <- match.arg(product)
  stopifnot(is.character(iv), length(iv) == 1, is.character(moderator), length(moderator) == 1)
  list(name = name, iv = iv, moderator = moderator, method = method, product = product)
}

interaction_method_label <- function(it) {
  switch(if (is.null(it$method)) "two_stage" else it$method,
         two_stage = "two-stage",
         product_indicator = paste0("product indicator, ", gsub("_", "-", if (is.null(it$product)) "standardized" else it$product)),
         orthogonal = "orthogonalizing")
}

#' Higher-order construct
#'
#' `dimensions` are the lower-order constructs (LOCs) it is made of. A
#' reflective HOC (mode A) reflects its LOCs; a formative HOC (mode B) is
#' formed by them. Estimation approaches:
#' * "disjoint_two_stage": stage 1 links the LOCs directly to the HOC's
#'   antecedents and outcomes; stage 2 measures the HOC by the LOC scores.
#' * "embedded_two_stage": stage 1 is the repeated indicators model;
#'   stage 2 measures the HOC by the LOC scores.
#' * "repeated_indicators": the HOC is measured by all LOC indicators.
#' The LOCs take no structural paths of their own; paths go to and from
#' the HOC.
pl_hoc <- function(name, dimensions, type = c("reflective", "formative"),
                   method = c("disjoint_two_stage", "embedded_two_stage", "repeated_indicators")) {
  type <- match.arg(type); method <- match.arg(method)
  stopifnot(is.character(name), length(name) == 1, nzchar(name), is.character(dimensions), length(dimensions) >= 2)
  list(name = name, dimensions = unname(dimensions), type = type, method = method)
}

#' `layout` optionally fixes where constructs are drawn: a named list,
#' one `list(x =, y =)` per construct name (set by the model editor).
#' `style` sets colours: a named list, one `list(color =)` per construct
#' (named by the construct) or indicator (named `"i:<indicator>"`), with a
#' colour name from `diagram_palette()`. `notes` are text
#' notes on the canvas: a list of `list(id =, text =, x =, y =)`. Layout,
#' style and notes only change the drawing, never the estimates.
pl_spec <- function(constructs, paths, name = "model", interactions = list(), hocs = list(), layout = NULL,
                    style = NULL, notes = NULL) {
  if (!is.null(constructs$name)) constructs <- list(constructs)
  # pl_path() returns a list of paths; allow a list of such lists
  flat <- list()
  for (p in paths) {
    if (!is.null(p$from)) flat[[length(flat) + 1]] <- p
    else flat <- c(flat, p)
  }
  if (!is.null(interactions$name)) interactions <- list(interactions)
  if (!is.null(hocs$name)) hocs <- list(hocs)
  spec <- structure(list(name = name, version = 3L,
                         constructs = unname(constructs), paths = flat,
                         interactions = unname(interactions), hocs = unname(hocs)),
                    class = "pl_spec")
  if (length(layout)) spec$layout <- layout
  if (length(style)) spec$style <- style
  if (length(notes)) spec$notes <- unname(notes)
  pl_validate_spec(spec)
  spec
}

pl_validate_spec <- function(spec, data = NULL) {
  cn <- vapply(spec$constructs, `[[`, "", "name")
  locs <- unlist(lapply(spec$hocs, `[[`, "dimensions"))
  for (h in spec$hocs) {
    bad <- setdiff(h$dimensions, cn)
    if (length(bad)) stop("Higher-order construct ", h$name, " refers to unknown construct: ", paste(bad, collapse = ", "))
  }
  if (anyDuplicated(locs)) stop("A lower-order construct can belong to only one higher-order construct: ",
                                paste(unique(locs[duplicated(locs)]), collapse = ", "))
  for (p in spec$paths) if (any(c(p$from, p$to) %in% locs))
    stop("Lower-order construct ", intersect(c(p$from, p$to), locs)[1],
         " is part of a higher-order construct; draw its paths from or to the higher-order construct instead.")
  for (it in spec$interactions) {
    bad <- setdiff(c(it$iv, it$moderator), setdiff(c(cn, vapply(spec$hocs, `[[`, "", "name")), locs))
    if (length(bad)) stop("Interaction ", it$name, " refers to unknown construct: ", paste(bad, collapse = ", "))
    if (it$iv == it$moderator) stop("Interaction ", it$name, " needs two different constructs.")
  }
  nm <- spec_all_names(spec)
  if (anyDuplicated(nm)) stop("Duplicate construct names: ", paste(unique(nm[duplicated(nm)]), collapse = ", "))
  ind <- unlist(lapply(spec$constructs, `[[`, "indicators"))
  if (anyDuplicated(ind)) stop("Indicators used by more than one construct: ",
                               paste(unique(ind[duplicated(ind)]), collapse = ", "),
                               " (use higher-order constructs instead)")
  if (length(spec$paths) == 0) stop("The model has no paths.")
  for (p in spec$paths) {
    bad <- setdiff(c(p$from, p$to), nm)
    if (length(bad)) stop("Path refers to unknown construct: ", paste(bad, collapse = ", "))
    if (identical(p$from, p$to)) stop("Self-loop on ", p$from)
  }
  # PLS-SEM needs a recursive (acyclic) structural model
  ord <- pl_topo_order(spec)
  if (is.null(ord)) stop("The structural model has a cycle; PLS-SEM needs a recursive model.")
  linked <- c(unique(unlist(lapply(spec$paths, function(p) c(p$from, p$to)))), locs)
  if (length(setdiff(nm, linked))) stop("Constructs without any path: ", paste(setdiff(nm, linked), collapse = ", "))
  for (it in spec$interactions) {
    tgt <- vapply(Filter(function(p) p$from == it$name, spec$paths), `[[`, "", "to")
    if (!length(tgt)) stop("Interaction ", it$name, " has no outgoing path.")
    for (t in tgt) {
      has <- function(f) any(vapply(spec$paths, function(p) p$from == f && p$to == t, TRUE))
      if (!has(it$iv) || !has(it$moderator))
        stop("Interaction ", it$name, " -> ", t, " also needs the paths ", it$iv, " -> ", t, " and ", it$moderator, " -> ", t, ".")
    }
  }
  if (!is.null(data)) {
    miss <- setdiff(ind, names(data))
    if (length(miss)) stop("Indicators not found in the data: ", paste(miss, collapse = ", "))
    num <- vapply(data[ind], is.numeric, TRUE)
    if (!all(num)) stop("Indicators must be numeric: ", paste(ind[!num], collapse = ", "))
  }
  invisible(TRUE)
}

# Construct names in causal order, or NULL if the model has a cycle
pl_topo_order <- function(spec) {
  nm <- spec_all_names(spec)
  from <- vapply(spec$paths, `[[`, "", "from")
  to <- vapply(spec$paths, `[[`, "", "to")
  out <- character()
  left <- nm
  while (length(left)) {
    ready <- left[!left %in% to[from %in% left]]
    if (!length(ready)) return(NULL)
    out <- c(out, ready)
    left <- setdiff(left, ready)
  }
  out
}

# The model structure without the drawing (layout, colours, notes), to compare models
spec_structure_json <- function(spec) {
  s <- unclass(spec); s$layout <- NULL; s$style <- NULL; s$notes <- NULL
  jsonlite::toJSON(s, auto_unbox = TRUE)
}

pl_spec_to_json <- function(spec, pretty = TRUE) {
  jsonlite::toJSON(unclass(spec), auto_unbox = TRUE, pretty = pretty)
}

pl_spec_from_json <- function(json) {
  x <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  x$constructs <- lapply(x$constructs, function(k) {
    k$indicators <- unlist(k$indicators); k })
  if (is.null(x$interactions)) x$interactions <- list()
  if (is.null(x$hocs)) x$hocs <- list()
  x$hocs <- lapply(x$hocs, function(h) { h$dimensions <- unlist(h$dimensions); h })
  if (!is.null(x$layout)) x$layout <- lapply(x$layout, function(p) list(x = as.numeric(p$x), y = as.numeric(p$y)))
  if (!is.null(x$style)) x$style <- lapply(x$style, function(st) list(color = as.character(st$color)))
  if (!is.null(x$notes)) x$notes <- lapply(x$notes, function(n) list(id = as.character(n$id), text = as.character(n$text),
                                                                      x = as.numeric(n$x), y = as.numeric(n$y)))
  spec <- structure(x, class = "pl_spec")
  pl_validate_spec(spec)
  spec
}

print.pl_spec <- function(x, ...) {
  cat("<pl_spec>", x$name, "\n")
  for (k in x$constructs)
    cat(sprintf("  %-10s mode %s %-9s <- %s\n", k$name, k$mode, k$type,
                paste(k$indicators, collapse = ", ")))
  for (h in x$hocs) cat(sprintf("  %-10s higher-order (%s, %s) <- %s\n", h$name, h$type, h$method, paste(h$dimensions, collapse = ", ")))
  for (it in x$interactions) cat(sprintf("  %-10s interaction %s x %s (%s)\n", it$name, it$iv, it$moderator, interaction_method_label(it)))
  for (p in x$paths) cat(sprintf("  %s -> %s\n", p$from, p$to))
  invisible(x)
}

# Helpers used by engines --------------------------------------------------
spec_names <- function(spec) vapply(spec$constructs, `[[`, "", "name")
spec_edges <- function(spec) {
  data.frame(from = vapply(spec$paths, `[[`, "", "from"),
             to = vapply(spec$paths, `[[`, "", "to"), stringsAsFactors = FALSE)
}
spec_all_names <- function(spec) c(spec_names(spec), vapply(spec$hocs, `[[`, "", "name"),
                                   vapply(spec$interactions, `[[`, "", "name"))

# The model without interaction terms (stage 1 of the two-stage approach)
spec_main_effects <- function(spec) {
  inames <- vapply(spec$interactions, `[[`, "", "name")
  s <- spec
  s$paths <- Filter(function(p) !(p$from %in% inames || p$to %in% inames), spec$paths)
  s$interactions <- list()
  s
}

# The model with each interaction as a construct: a single indicator for
# the two-stage approach, the product indicators (named in `items`) otherwise
spec_expand_interactions <- function(spec, items = list()) {
  s <- spec
  s$constructs <- c(spec$constructs, lapply(spec$interactions, function(it) {
    ind <- if (is.null(items[[it$name]])) it$name else items[[it$name]]
    c(pl_construct(it$name, ind), list(interaction = TRUE))
  }))
  s$interactions <- list()
  s
}

# Product indicators for an interaction, as data columns named "x*y".
# Centring, scaling and the orthogonalising regressions come from `ref`
# (the training cases when predicting new cases; by default X itself).
interaction_indicators <- function(it, spec, X, ref = X) {
  ind_of <- function(n) spec$constructs[[match(n, spec_names(spec))]]$indicators
  a <- ind_of(it$iv); b <- ind_of(it$moderator)
  prod <- if (it$method == "orthogonal" || is.null(it$product)) "standardized" else it$product
  sc <- function(v, r) switch(prod, standardized = (v - mean(r)) / stats::sd(r),
                              mean_centered = v - mean(r), unstandardized = v)
  products <- function(D) {
    out <- list()
    for (i in a) for (j in b) out[[paste0(i, "*", j)]] <- sc(D[[i]], ref[[i]]) * sc(D[[j]], ref[[j]])
    as.data.frame(out, check.names = FALSE)
  }
  out <- products(X)
  if (it$method == "orthogonal") {
    Zr <- cbind(1, as.matrix(ref[c(a, b)]))
    Zx <- cbind(1, as.matrix(X[c(a, b)]))
    pr <- products(ref)
    out[] <- lapply(names(out), function(k) {
      beta <- stats::lm.fit(Zr, pr[[k]])$coefficients
      beta[is.na(beta)] <- 0
      as.numeric(out[[k]] - Zx %*% beta)
    })
  }
  out
}

# Repeated indicators version of the model: each HOC becomes a construct
# measured by all its LOC indicators, linked to its LOCs by paths
# (HOC -> LOC when reflective, LOC -> HOC when formative)
spec_hoc_repeated <- function(spec, hocs = spec$hocs) {
  s <- spec
  blocks <- stats::setNames(lapply(spec$constructs, `[[`, "indicators"), spec_names(spec))
  for (h in hocs) {
    s$constructs <- c(s$constructs, list(c(
      pl_construct(h$name, unname(unlist(blocks[h$dimensions])), mode = if (h$type == "formative") "B" else "A"),
      list(hoc = TRUE))))
    s$paths <- c(s$paths, lapply(h$dimensions, function(d)
      if (h$type == "formative") list(from = d, to = h$name) else list(from = h$name, to = d)))
  }
  s$hocs <- Filter(function(h) !h$name %in% vapply(hocs, `[[`, "", "name"), spec$hocs)
  s
}

# Disjoint stage 1: each HOC's paths are drawn to and from its LOCs instead
spec_hoc_disjoint_stage1 <- function(spec, hocs = spec$hocs) {
  s <- spec
  for (h in hocs) {
    new <- list()
    for (p in s$paths) {
      if (p$to == h$name) new <- c(new, lapply(h$dimensions, function(d) list(from = p$from, to = d)))
      else if (p$from == h$name) new <- c(new, lapply(h$dimensions, function(d) list(from = d, to = p$to)))
      else new <- c(new, list(p))
    }
    s$paths <- new
  }
  s$hocs <- Filter(function(h) !h$name %in% vapply(hocs, `[[`, "", "name"), spec$hocs)
  s
}

# Stage 2: each HOC is measured by its LOC scores (data columns named after
# the LOCs); the LOCs leave the model
spec_hoc_stage2 <- function(spec, hocs = spec$hocs) {
  s <- spec
  locs <- unlist(lapply(hocs, `[[`, "dimensions"))
  s$constructs <- c(Filter(function(k) !k$name %in% locs, spec$constructs),
                    lapply(hocs, function(h) c(pl_construct(h$name, h$dimensions,
                                                            mode = if (h$type == "formative") "B" else "A"),
                                               list(hoc = TRUE))))
  s$hocs <- Filter(function(h) !h$name %in% vapply(hocs, `[[`, "", "name"), spec$hocs)
  s
}

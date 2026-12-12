#' Plots of a PROCESS model
#'
#' `pl_process_plot_types()` lists the plots a fitted `pl_process_model`
#' offers: the conceptual diagram with its coefficients ("model"), one
#' interaction plot per moderated effect ("interaction:i", predicted outcome
#' against the focal predictor at the moderator values, other variables at
#' their means; categories of a multicategorical X on the axis), one
#' Johnson-Neyman plot per effect with a continuous moderator ("jn:i",
#' conditional effect and confidence band across the moderator, regions of
#' significance shaded), one plot per moderated indirect effect
#' ("cie:i", conditional indirect effect across a continuous moderator with
#' a pointwise percentile bootstrap band) and the bootstrap distributions of
#' the indirect effects ("boot:indirect") and indices of moderated mediation
#' ("boot:index"). `pl_process_plot()` draws one with base graphics.
pl_process_plot_types <- function(x) {
  stopifnot(inherits(x, "pl_process_model"))
  it <- x$internal
  out <- list(data.frame(id = "model", label = "Conceptual diagram with coefficients", stringsAsFactors = FALSE))
  for (i in seq_along(it$links)) { l <- it$links[[i]]
    out[[length(out) + 1]] <- data.frame(id = paste0("interaction:", i), label = sprintf("Interaction plot: %s on %s", l$focal_name, l$outcome_name)) }
  for (i in seq_along(it$jn)) { j <- it$jn[[i]]
    out[[length(out) + 1]] <- data.frame(id = paste0("jn:", i), label = sprintf("Johnson-Neyman plot: effect of %s on %s by %s", j$focal, j$outcome, j$moderator)) }
  if (x$nboot > 0) for (i in seq_along(it$chains)) {
    ch <- it$chains[[i]]; cv <- proc_cont_vars(x, ch$vars)
    if (length(cv)) out[[length(out) + 1]] <- data.frame(id = paste0("cie:", i),
      label = sprintf("Conditional indirect effect: %s%s by %s", ch$name, if (length(it$xs) > 1) paste0(" (", ch$source, ")") else "",
                      it$realnames[[cv[1]]]))
  }
  if (!is.null(x$boot$indirect)) out[[length(out) + 1]] <- data.frame(id = "boot:indirect", label = "Bootstrap distributions of the indirect effects")
  if (!is.null(x$boot$index)) out[[length(out) + 1]] <- data.frame(id = "boot:index", label = "Bootstrap distributions of the indices of moderated mediation")
  d <- do.call(rbind, out); rownames(d) <- NULL; d
}

# continuous moderating variables among vars
proc_cont_vars <- function(x, vars) {
  it <- x$internal
  vars[!vars %in% it$mc_vars & vapply(vars, function(v) !isTRUE(it$dich[[v]]), TRUE)]
}

proc_palette <- c("#0f766e", "#b45309", "#1d4ed8", "#be123c", "#6d28d9", "#15803d", "#334155", "#0369a1", "#ca8a04")

#' @rdname pl_process_plot_types
#' @param id a plot id from `pl_process_plot_types()`.
pl_process_plot <- function(x, id = "model", ...) {
  stopifnot(inherits(x, "pl_process_model"))
  kind <- sub(":.*", "", id); i <- suppressWarnings(as.integer(sub("^[^:]*:", "", id)))
  switch(kind,
    model = proc_plot_model(x),
    interaction = proc_plot_interaction(x, i),
    jn = proc_plot_jn(x, i),
    cie = proc_plot_cie(x, i),
    boot = proc_plot_boot(x, sub("^boot:", "", id)),
    stop("Unknown plot: ", id))
  invisible(x)
}

proc_plot_interaction <- function(x, i) {
  l <- x$internal$links[[i]]
  pd <- x$plot_data[x$plot_data$outcome == l$outcome_name & x$plot_data$focal == l$focal_name, ]
  gs <- unique(pd$moderators)
  cat_x <- l$focal %in% x$internal$mc_vars
  op <- graphics::par(mar = c(4.5, 4.5, 3, 1)); on.exit(graphics::par(op))
  xr <- range(pd$focal_num); if (cat_x) xr <- xr + c(-0.3, 0.3)
  graphics::plot(xr, range(pd$predicted), type = "n", xlab = l$focal_name, ylab = sprintf("Predicted %s", l$outcome_name),
                 main = sprintf("Effect of %s on %s at values of the moderator%s", l$focal_name, l$outcome_name, if (length(l$vars) > 1) "s" else ""),
                 xaxt = if (cat_x) "n" else "s", cex.main = 1)
  if (cat_x) { u <- unique(pd[c("focal_num", "focal_value")]); graphics::axis(1, at = u$focal_num, labels = u$focal_value) }
  for (j in seq_along(gs)) {
    s <- pd[pd$moderators == gs[j], ]; s <- s[order(s$focal_num), ]
    col <- proc_palette[(j - 1) %% length(proc_palette) + 1]
    graphics::lines(s$focal_num, s$predicted, col = col, lwd = 2, lty = (j - 1) %% 3 + 1, type = if (cat_x) "b" else "l", pch = 19)
  }
  graphics::legend("topleft", legend = gs, col = proc_palette[(seq_along(gs) - 1) %% length(proc_palette) + 1], lwd = 2,
                   lty = (seq_along(gs) - 1) %% 3 + 1, bty = "n", cex = 0.8)
  graphics::mtext("Other variables at their means", side = 3, line = 0.2, cex = 0.75, col = "grey40")
}

proc_plot_jn <- function(x, i) {
  j <- x$internal$jn[[i]]
  vals <- seq(j$range[1], j$range[2], length.out = 200)
  est <- j$b1 + j$b3 * vals; se <- sqrt(j$v11 + 2 * vals * j$v13 + vals^2 * j$v33)
  tc <- stats::qt(1 - x$alpha / 2, j$df); lo <- est - tc * se; hi <- est + tc * se
  op <- graphics::par(mar = c(4.5, 4.5, 3, 1)); on.exit(graphics::par(op))
  yr <- range(c(lo, hi, 0))
  graphics::plot(range(vals), yr, type = "n", xlab = j$moderator, ylab = sprintf("Conditional effect of %s on %s", j$focal, j$outcome),
                 main = sprintf("Johnson-Neyman plot: effect of %s on %s", j$focal, j$outcome), cex.main = 1)
  sig <- lo > 0 | hi < 0
  r <- rle(sig); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  for (k in which(r$values)) graphics::rect(vals[starts[k]], yr[1] - 1, vals[ends[k]], yr[2] + 1, col = "#0f766e1f", border = NA)
  graphics::polygon(c(vals, rev(vals)), c(lo, rev(hi)), col = "#1d4ed833", border = NA)
  graphics::lines(vals, est, lwd = 2, col = "#1d4ed8")
  graphics::abline(h = 0, col = "grey40")
  if (length(j$roots)) { graphics::abline(v = j$roots, lty = 2, col = "#be123c")
    graphics::text(j$roots, yr[1] + 0.06 * diff(yr), sprintf("%.3f", j$roots), pos = rep(c(2, 4), length.out = length(j$roots)),
                   cex = 0.8, col = "#be123c") }
  graphics::rug(j$x, col = "grey50")
  graphics::legend("topleft", c("Conditional effect", sprintf("%g%% confidence band", 100 * (1 - x$alpha)), "Significant region"),
                   lwd = c(2, 8, 8), col = c("#1d4ed8", "#1d4ed833", "#0f766e1f"), bty = "n", cex = 0.8)
}

proc_plot_cie <- function(x, i) {
  it <- x$internal; ch <- it$chains[[i]]
  cv <- proc_cont_vars(x, ch$vars)[1]; others <- setdiff(ch$vars, cv)
  B0 <- matrix(it$b0, 1, dimnames = list(NULL, names(it$b0)))
  B <- x$boot$B; B <- B[stats::complete.cases(B), , drop = FALSE]
  rng <- it$ranges[[cv]]; vals <- seq(rng[1], rng[2], length.out = 60)
  combos <- if (length(others)) {
    lv <- lapply(others, function(v) it$levels[[v]])
    ix <- expand.grid(rev(lapply(lv, seq_along)), KEEP.OUT.ATTRS = FALSE)[, rev(seq_along(others)), drop = FALSE]
    lapply(seq_len(nrow(ix)), function(r) {
      e <- lapply(seq_along(others), function(k) lv[[k]][[ix[r, k]]])
      list(vals = unlist(lapply(e, `[[`, "vals")), lab = paste(vapply(seq_along(others), function(k) {
        l <- e[[k]]$label; sprintf("%s = %s", it$realnames[[others[k]]], if (is.numeric(l)) sprintf("%.3f", l) else l) }, ""), collapse = ", "))
    })
  } else list(list(vals = numeric(), lab = ""))
  res <- lapply(combos, function(cmb) {
    m <- t(vapply(vals, function(v) {
      vv <- c(cmb$vals, stats::setNames(v, cv))
      d <- proc_peval(ch$poly, vv, B)
      c(proc_peval(ch$poly, vv, B0), stats::quantile(d, c(x$alpha / 2, 1 - x$alpha / 2), names = FALSE, type = 6))
    }, numeric(3)))
    m
  })
  yr <- range(c(unlist(res), 0))
  op <- graphics::par(mar = c(4.5, 4.5, 3, 1)); on.exit(graphics::par(op))
  graphics::plot(range(vals), yr, type = "n", xlab = it$realnames[[cv]], ylab = "Conditional indirect effect",
                 main = sprintf("%s%s", ch$name, if (length(it$xs) > 1) paste0(" (", ch$source, ")") else ""), cex.main = 1)
  graphics::abline(h = 0, col = "grey40")
  for (k in seq_along(res)) {
    col <- proc_palette[(k - 1) %% length(proc_palette) + 1]
    graphics::polygon(c(vals, rev(vals)), c(res[[k]][, 2], rev(res[[k]][, 3])), col = grDevices::adjustcolor(col, 0.18), border = NA)
    graphics::lines(vals, res[[k]][, 1], col = col, lwd = 2, lty = (k - 1) %% 3 + 1)
  }
  graphics::rug(seq(rng[1], rng[2], length.out = 2), col = NA)
  leg <- vapply(combos, `[[`, "", "lab")
  graphics::legend("topleft", c(if (any(nzchar(leg))) leg, sprintf("%g%% percentile bootstrap band", 100 * (1 - x$alpha))),
                   col = c(if (any(nzchar(leg))) proc_palette[(seq_along(leg) - 1) %% length(proc_palette) + 1], "grey70"),
                   lwd = c(if (any(nzchar(leg))) rep(2, length(leg)), 8), lty = c(if (any(nzchar(leg))) (seq_along(leg) - 1) %% 3 + 1, 1), bty = "n", cex = 0.8)
}

proc_plot_boot <- function(x, what) {
  D <- x$boot[[what]]; if (is.null(D)) stop("No bootstrap draws for ", what, ".")
  tab <- if (what == "indirect") x$indirect else x$index
  labs <- vapply(seq_len(nrow(tab)), function(r) {
    p <- c(tab$path[r], if (!is.null(tab$code)) tab$code[r], if (!is.null(tab$moderators)) tab$moderators[r],
           if (!is.null(tab$type)) sub(" of moderated mediation", "", tab$type[r]), if (!is.null(tab$moderator)) tab$moderator[r])
    paste(p[nzchar(p)], collapse = "\n") }, "")
  k <- min(ncol(D), 12)
  nc <- ceiling(sqrt(k)); nr <- ceiling(k / nc)
  op <- graphics::par(mfrow = c(nr, nc), mar = c(3.5, 3, 3.6, 0.8), mgp = c(2, 0.6, 0)); on.exit(graphics::par(op))
  for (j in seq_len(k)) {
    d <- D[is.finite(D[, j]), j]
    graphics::hist(d, breaks = 40, col = "#1d4ed855", border = "white", main = labs[j], xlab = "", cex.main = 0.7, freq = FALSE)
    graphics::abline(v = c(tab$boot_LLCI[j], tab$boot_ULCI[j]), col = "#be123c", lty = 2)
    graphics::abline(v = tab$effect[j], col = "#0f766e", lwd = 2)
    graphics::abline(v = 0, col = "grey30")
  }
}

proc_plot_model <- function(x) {
  it <- x$internal; Ms <- it$mediators; rn <- it$realnames
  eq <- x$equations
  stars <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
  coef_of <- function(o, toks) {
    on <- rn[[o]]; want <- sort(unname(vapply(toks, function(t) rn[[t]], "")))
    r <- eq[eq$outcome == on & vapply(strsplit(eq$term, " x ", fixed = TRUE), function(s) identical(sort(s), want), TRUE), ]
    if (!nrow(r)) "" else sprintf("%.2f%s", r$coef[1], stars(r$p[1]))
  }
  mcx <- length(it$xs) > 1
  modv <- intersect(c("W", "Z", "V", "Q"), names(x$roles))
  pos <- list(X = c(0.1, 0.42), Y = c(0.9, 0.42))
  k <- length(Ms)
  if (k) for (i in seq_len(k)) pos[[Ms[i]]] <- if (it$serial) c(0.28 + 0.44 * (i - 1) / max(1, k - 1), 0.78 - 0.08 * ((i - 1) %% 2))
    else c(0.5, if (k == 1) 0.8 else 0.62 + 0.3 * (i - 1) / (k - 1))
  # edges among X, mediators and Y
  edges <- list()
  for (mi in Ms) edges[[length(edges) + 1]] <- c("X", mi)
  if (it$serial) for (i in seq_len(k)) for (j in seq_len(k)) if (j > i) edges[[length(edges) + 1]] <- c(Ms[i], Ms[j])
  for (mi in Ms) edges[[length(edges) + 1]] <- c(mi, "Y")
  edges[[length(edges) + 1]] <- c("X", "Y")
  ekey <- vapply(edges, paste, "", collapse = ">")
  mid <- function(e) (pos[[e[1]]] + pos[[e[2]]]) / 2
  # moderators: below, near the links they moderate
  targets <- lapply(stats::setNames(modv, modv), function(v) Filter(function(l) v %in% l$vars, it$links))
  for (j in seq_along(modv)) {
    v <- modv[j]; tg <- targets[[v]]
    xm <- if (length(tg)) mean(vapply(tg, function(l) mid(c(l$focal, l$o))[1], 0)) else 0.5
    pos[[v]] <- c(min(0.85, max(0.15, xm + 0.09 * (j - (length(modv) + 1) / 2))), 0.08)
  }
  op <- graphics::par(mar = c(0.5, 0.5, 2.5, 0.5)); on.exit(graphics::par(op))
  graphics::plot.new(); graphics::plot.window(c(0, 1), c(0, 1))
  graphics::title(sprintf("PROCESS model %d%s", x$model, if (!isTRUE(x$in_process5)) " (retired template)" else ""), cex.main = 1)
  hw <- 0.075; hh <- 0.05
  clip <- function(a, b) { d <- b - a; t <- min(if (d[1] != 0) hw / abs(d[1]) else Inf, if (d[2] != 0) hh / abs(d[2]) else Inf); a + d * min(t, 1) }
  for (e in edges) {
    a <- pos[[e[1]]]; b <- pos[[e[2]]]; p0 <- clip(a, b); p1 <- clip(b, a)
    graphics::arrows(p0[1], p0[2], p1[1], p1[2], length = 0.09, lwd = 1.6, col = "grey25")
    lab <- if (mcx && e[1] == "X") "" else coef_of(e[2], e[1])
    m <- mid(e); graphics::text(m[1], m[2] + 0.03, lab, cex = 0.8, col = "#1d4ed8")
  }
  # moderation arrows: from moderator (or X / M in model 74) to the midpoint of the link
  for (l in it$links) {
    e <- c(l$focal, l$o); if (!paste(e, collapse = ">") %in% ekey) next
    m <- mid(e)
    for (v in l$vars) {
      src <- if (v %in% names(pos)) pos[[v]] else next
      p0 <- clip(src, m)
      graphics::arrows(p0[1], p0[2], m[1], m[2], length = 0.08, lwd = 1.2, col = "#b45309", lty = if (v %in% c("X", Ms)) 2 else 1)
      lab <- if (v %in% it$mc_vars || (mcx && l$focal == "X")) "" else coef_of(l$o, c(l$focal, v))
      if (nzchar(lab)) graphics::text((p0[1] + m[1]) / 2 + 0.035, (p0[2] + m[2]) / 2, lab, cex = 0.72, col = "#b45309")
    }
  }
  for (nm in names(pos)) {
    p <- pos[[nm]]
    graphics::rect(p[1] - hw, p[2] - hh, p[1] + hw, p[2] + hh, col = if (nm %in% modv) "#fef3c7" else "#e0f2f1", border = "grey30")
    lab <- if (nm %in% names(x$roles)) x$roles[[nm]] else nm
    if (nchar(lab) > 16) lab <- paste0(substr(lab, 1, 15), "...")
    graphics::text(p[1], p[2] + 0.012, lab, cex = 0.8, font = 2)
    graphics::text(p[1], p[2] - 0.025, if (nm == "X" && mcx) sprintf("X (%d codes)", length(it$xs)) else nm, cex = 0.65, col = "grey35")
  }
  graphics::mtext(sprintf("Path labels: unstandardised coefficients (* p < .05, ** p < .01, *** p < .001)%s", if (length(grep("^C", names(x$roles)))) "; covariates not shown" else ""),
                  side = 1, line = -0.6, cex = 0.65, col = "grey40")
}

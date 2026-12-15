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
  for (i in seq_along(it$diagnostics)) out[[length(out) + 1]] <- data.frame(id = paste0("diag:", i),
    label = sprintf("Residual diagnostics: %s equation", it$diagnostics[[i]]$outcome))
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

# margins that fit a legend to the right of the plot, and a title that fits the figure
proc_open <- function(labels, cex = 0.8, top = 3) {
  wl <- if (length(labels)) (max(graphics::strwidth(labels, "inches", cex = cex)) + 0.7) / graphics::par("csi") else 0
  maxl <- 0.42 * graphics::par("din")[1] / graphics::par("csi")
  graphics::par(mar = c(4.5, 4.5, top, 1 + min(wl, maxl)))
}
proc_legend <- function(labels, cex = 0.8, ...) {
  w <- graphics::par("mai")[4] - 0.15
  lw <- max(graphics::strwidth(labels, "inches", cex = cex)) + 0.55
  graphics::legend("topleft", legend = labels, inset = c(1.01, 0), xpd = NA, bty = "n", cex = cex * min(1, w / lw), ...)
}
proc_title <- function(main, line = NA) {
  w <- graphics::strwidth(main, "inches", font = 2)
  mai <- graphics::par("mai")
  graphics::title(main, cex.main = min(1, 0.95 * (graphics::par("pin")[1] + 2 * min(mai[2], mai[4])) / w), line = line)
}

proc_palette <- c("#0f766e", "#b45309", "#1d4ed8", "#be123c", "#6d28d9", "#15803d", "#334155", "#0369a1", "#ca8a04")

#' @rdname pl_process_plot_types
#' @param id a plot id from `pl_process_plot_types()`.
pl_process_plot <- function(x, id = "model", ...) {
  stopifnot(inherits(x, "pl_process_model"))
  kind <- sub(":.*", "", id); i <- suppressWarnings(as.integer(sub("^[^:]*:", "", id)))
  switch(kind,
    model = proc_plot_model(x),
    diag = proc_plot_diag(x, i),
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
  op <- proc_open(gs); on.exit(graphics::par(op))
  xr <- range(pd$focal_num); if (cat_x) xr <- xr + c(-0.3, 0.3)
  graphics::plot(xr, range(pd$predicted), type = "n", xlab = l$focal_name, ylab = sprintf("Predicted %s", l$outcome_name),
                 xaxt = if (cat_x) "n" else "s")
  proc_title(sprintf("Effect of %s on %s at values of the moderator%s", l$focal_name, l$outcome_name, if (length(l$vars) > 1) "s" else ""), line = 1.6)
  if (cat_x) { u <- unique(pd[c("focal_num", "focal_value")]); graphics::axis(1, at = u$focal_num, labels = u$focal_value) }
  for (j in seq_along(gs)) {
    s <- pd[pd$moderators == gs[j], ]; s <- s[order(s$focal_num), ]
    col <- proc_palette[(j - 1) %% length(proc_palette) + 1]
    graphics::lines(s$focal_num, s$predicted, col = col, lwd = 2, lty = (j - 1) %% 3 + 1, type = if (cat_x) "b" else "l", pch = 19)
  }
  proc_legend(gs, col = proc_palette[(seq_along(gs) - 1) %% length(proc_palette) + 1], lwd = 2, lty = (seq_along(gs) - 1) %% 3 + 1)
  graphics::mtext("Other variables at their means", side = 3, line = 0.2, cex = 0.75, col = "grey40")
}

proc_plot_jn <- function(x, i) {
  j <- x$internal$jn[[i]]
  vals <- seq(j$range[1], j$range[2], length.out = 200)
  est <- j$b1 + j$b3 * vals; se <- sqrt(j$v11 + 2 * vals * j$v13 + vals^2 * j$v33)
  tc <- stats::qt(1 - x$alpha / 2, j$df); lo <- est - tc * se; hi <- est + tc * se
  leg <- c("Conditional effect", sprintf("%g%% confidence band", 100 * (1 - x$alpha)), "Significant region")
  op <- proc_open(leg); on.exit(graphics::par(op))
  yr <- range(c(lo, hi, 0))
  graphics::plot(range(vals), yr, type = "n", xlab = j$moderator, ylab = sprintf("Conditional effect of %s on %s", j$focal, j$outcome),
                 ylim = yr, yaxs = "r")
  proc_title(sprintf("Johnson-Neyman plot: effect of %s on %s", j$focal, j$outcome))
  sig <- lo > 0 | hi < 0
  r <- rle(sig); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  usr <- graphics::par("usr")
  for (k in which(r$values)) graphics::rect(vals[starts[k]], usr[3], vals[ends[k]], usr[4], col = "#0f766e1f", border = NA)
  graphics::polygon(c(vals, rev(vals)), c(lo, rev(hi)), col = "#1d4ed833", border = NA)
  graphics::lines(vals, est, lwd = 2, col = "#1d4ed8")
  graphics::abline(h = 0, col = "grey40")
  if (length(j$roots)) { graphics::abline(v = j$roots, lty = 2, col = "#be123c")
    graphics::text(j$roots, yr[1] + 0.06 * diff(yr), sprintf("%.3f", j$roots), pos = ifelse(j$roots < mean(j$range), 4, 2),
                   cex = 0.8, col = "#be123c") }
  graphics::rug(j$x, col = "grey50")
  proc_legend(leg, lwd = c(2, 8, 8), col = c("#1d4ed8", "#1d4ed833", "#0f766e1f"))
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
  leg <- vapply(combos, `[[`, "", "lab")
  labs <- c(if (any(nzchar(leg))) leg, sprintf("%g%% percentile bootstrap band", 100 * (1 - x$alpha)))
  op <- proc_open(labs); on.exit(graphics::par(op))
  graphics::plot(range(vals), yr, type = "n", xlab = it$realnames[[cv]], ylab = "Conditional indirect effect",
                 ylim = yr)
  proc_title(sprintf("%s%s", ch$name, if (length(it$xs) > 1) paste0(" (", ch$source, ")") else ""))
  graphics::abline(h = 0, col = "grey40")
  for (k in seq_along(res)) {
    col <- proc_palette[(k - 1) %% length(proc_palette) + 1]
    graphics::polygon(c(vals, rev(vals)), c(res[[k]][, 2], rev(res[[k]][, 3])), col = grDevices::adjustcolor(col, 0.18), border = NA)
    graphics::lines(vals, res[[k]][, 1], col = col, lwd = 2, lty = (k - 1) %% 3 + 1)
  }
  graphics::rug(seq(rng[1], rng[2], length.out = 2), col = NA)
  proc_legend(labs, col = c(if (any(nzchar(leg))) proc_palette[(seq_along(leg) - 1) %% length(proc_palette) + 1], "grey70"),
                   lwd = c(if (any(nzchar(leg))) rep(2, length(leg)), 8), lty = c(if (any(nzchar(leg))) (seq_along(leg) - 1) %% 3 + 1, 1))
}

proc_plot_boot <- function(x, what) {
  D <- x$boot[[what]]; if (is.null(D)) stop("No bootstrap draws for ", what, ".")
  tab <- if (what == "indirect") x$indirect else x$index
  col_of <- function(nm, r) if (nm %in% names(tab)) as.character(tab[[nm]][r]) else ""
  parts <- lapply(seq_len(nrow(tab)), function(r) {
    p <- c(col_of("path", r), col_of("code", r), col_of("moderators", r),
           sub(" of moderated mediation", "", col_of("type", r)), col_of("moderator", r))
    p[nzchar(p)] })
  din <- graphics::par("din")
  ncmax <- max(1, floor(din[1] / 2.2)); nrmax <- max(1, floor(din[2] / 1.5))
  k <- min(ncol(D), 12, ncmax * nrmax)
  nc <- max(1, min(ceiling(sqrt(k)), ncmax)); nr <- ceiling(k / nc)
  if (nr > nrmax) { nr <- nrmax; k <- nr * nc }
  op <- graphics::par(mfrow = c(nr, nc), oma = c(0, 0, if (ncol(D) > k) 1.6 else 0, 0), mgp = c(2, 0.6, 0))
  on.exit(graphics::par(op))
  cexm <- 0.75
  maxw <- 0.94 * graphics::par("din")[1] / nc - 0.6
  wrap <- function(txt) {
    words <- strsplit(txt, " ", fixed = TRUE)[[1]]; out <- character(); cur <- ""
    for (w in words) {
      cand <- if (nzchar(cur)) paste(cur, w) else w
      if (nzchar(cur) && graphics::strwidth(cand, "inches", cex = cexm / graphics::par("cex"), font = 2) > maxw) { out <- c(out, cur); cur <- w } else cur <- cand
    }
    c(out, cur)
  }
  labs <- lapply(parts[seq_len(k)], function(p) { l <- unlist(lapply(p, wrap)); if (length(l) > 4) c(l[1:3], paste0(l[4], " ...")) else l })
  nl <- max(lengths(labs))
  graphics::par(mar = c(3.2, 3, 0.5 + nl * cexm * 1.2 / graphics::par("cex"), 0.8))
  for (j in seq_len(k)) {
    d <- D[is.finite(D[, j]), j]
    graphics::hist(d, breaks = 40, col = "#1d4ed855", border = "white", main = "", xlab = "", freq = FALSE)
    graphics::mtext(rev(labs[[j]]), side = 3, line = 0.3 + (seq_along(labs[[j]]) - 1) * cexm * 1.2 / graphics::par("cex"), cex = cexm, font = 2)
    graphics::abline(v = c(tab$boot_LLCI[j], tab$boot_ULCI[j]), col = "#be123c", lty = 2)
    graphics::abline(v = tab$effect[j], col = "#0f766e", lwd = 2)
    graphics::abline(v = 0, col = "grey30")
  }
  if (ncol(D) > k) graphics::mtext(sprintf("First %d of %d estimates", k, ncol(D)), outer = TRUE, line = 0.3, cex = 0.8)
}

proc_plot_model <- function(x) {
  it <- x$internal; Ms <- it$mediators; rn <- it$realnames
  eq <- x$equations
  stars <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
  coef_of <- function(o, toks) {
    on <- rn[[o]]; want <- sort(unname(vapply(toks, function(t) rn[[t]], "")))
    if (is.null(eq)) return("")
    r <- eq[eq$outcome == on & vapply(strsplit(eq$term, " x ", fixed = TRUE), function(s) identical(sort(s), want), TRUE), ]
    if (!nrow(r)) "" else sprintf("%.2f%s", r$coef[1], stars(r$p[1]))
  }
  mcx <- length(it$xs) > 1
  modv <- intersect(c("W", "Z", "V", "Q"), names(x$roles))
  nodes <- c("X", Ms, "Y", modv)
  short <- function(nm) { lab <- if (nm %in% names(x$roles)) x$roles[[nm]] else nm; if (nchar(lab) > 16) paste0(substr(lab, 1, 15), "...") else lab }
  op <- graphics::par(mar = c(1.2, 0.5, 2.5, 0.5)); on.exit(graphics::par(op))
  graphics::plot.new(); graphics::plot.window(c(0, 1), c(0, 1))
  graphics::title(sprintf("PROCESS model %d%s", x$model, if (!isTRUE(x$in_process5)) " (retired template)" else ""), cex.main = 1)
  # box size from the longest label, kept inside the plot
  hw <- min(0.12, max(0.05, max(graphics::strwidth(vapply(nodes, short, ""), cex = 0.8, font = 2)) / 2 + 0.015))
  hh <- max(0.045, 1.3 * graphics::strheight("Xg", cex = 0.8) + 0.01)
  pos <- list(X = c(hw + 0.005, 0.42), Y = c(1 - hw - 0.005, 0.42))
  k <- length(Ms)
  lo <- pos$X[1] + 2 * hw; hi <- pos$Y[1] - 2 * hw
  if (!is.null(it$edges)) {
    # with no moderator below, X and Y sit low so that X's arrows pass under the first column
    if (!length(modv)) pos$X[2] <- pos$Y[2] <- hh + 0.08
    # mediators in columns by their causal depth, stacked within a column
    depth <- stats::setNames(rep(1, k), Ms)
    for (r in seq_len(k)) for (e in it$edges) if (e[1] %in% Ms && e[2] %in% Ms) depth[[e[2]]] <- max(depth[[e[2]]], depth[[e[1]]] + 1)
    nd <- max(depth)
    for (d in seq_len(nd)) {
      col <- Ms[depth == d]; xc <- if (nd == 1) 0.5 else lo + (hi - lo) * (d - 1) / (nd - 1)
      # stagger a stacked column so that arrows into upper boxes pass beside the lower ones
      sh <- if (length(col) > 1) 0.8 * hw * (seq_along(col) - (length(col) + 1) / 2) * (if (d == 1) -1 else 1) else rep(0, length(col))
      for (i in seq_along(col)) pos[[col[i]]] <- c(xc + sh[i], if (length(col) == 1) (if (d %% 2) 0.88 - hh else 0.66) else
        0.6 + (0.94 - hh - 0.6) * (i - 1) / (length(col) - 1))
    }
  } else if (k) for (i in seq_len(k)) pos[[Ms[i]]] <- if (it$serial) c(lo + (hi - lo) * (i - 1) / max(1, k - 1), if (i %% 2) 0.88 - hh else 0.64)
    else c(0.5, if (k == 1) 0.84 - hh else 0.6 + (0.94 - hh - 0.6) * (i - 1) / (k - 1))
  # edges among X, mediators and Y
  edges <- list()
  if (!is.null(it$edges)) edges <- it$edges else {
    for (mi in Ms) edges[[length(edges) + 1]] <- c("X", mi)
    if (it$serial) for (i in seq_len(k)) for (j in seq_len(k)) if (j > i) edges[[length(edges) + 1]] <- c(Ms[i], Ms[j])
    for (mi in Ms) edges[[length(edges) + 1]] <- c(mi, "Y")
    edges[[length(edges) + 1]] <- c("X", "Y")
  }
  ekey <- vapply(edges, paste, "", collapse = ">")
  mid <- function(e) (pos[[e[1]]] + pos[[e[2]]]) / 2
  # moderators: below, near the links they moderate
  targets <- lapply(stats::setNames(modv, modv), function(v) Filter(function(l) v %in% l$vars, it$links))
  for (j in seq_along(modv)) {
    v <- modv[j]; tg <- targets[[v]]
    xm <- if (length(tg)) mean(vapply(tg, function(l) mid(c(l$focal, l$o))[1], 0)) else 0.5
    pos[[v]] <- c(min(1 - hw - 0.005, max(hw + 0.005, xm + 2.2 * hw * (j - (length(modv) + 1) / 2))), hh + 0.01)
  }
  lbl <- function(x0, y0, txt, col, cex) {
    if (!nzchar(txt)) return(invisible())
    w <- graphics::strwidth(txt, cex = cex) / 2 + 0.004; h <- graphics::strheight(txt, cex = cex) / 2 + 0.006
    graphics::rect(x0 - w, y0 - h, x0 + w, y0 + h, col = "white", border = NA)
    graphics::text(x0, y0, txt, cex = cex, col = col)
  }
  clip <- function(a, b) { d <- b - a; t <- min(if (d[1] != 0) hw / abs(d[1]) else Inf, if (d[2] != 0) hh / abs(d[2]) else Inf); a + d * min(t, 1) }
  for (e in edges) {
    a <- pos[[e[1]]]; b <- pos[[e[2]]]; p0 <- clip(a, b); p1 <- clip(b, a)
    graphics::arrows(p0[1], p0[2], p1[1], p1[2], length = 0.09, lwd = 1.6, col = "grey25")
    lab <- if (mcx && e[1] == "X") "" else coef_of(e[2], e[1])
    m <- a + (b - a) * 0.4; lbl(m[1], m[2], lab, "#1d4ed8", 0.8)
  }
  # moderation arrows: from moderator (or X / M in model 74) to the midpoint of the link
  for (l in it$links) {
    e <- c(l$focal, l$o); if (!paste(e, collapse = ">") %in% ekey) next
    m <- mid(e)
    # three-way terms: the second moderator points at the first moderator's arrow
    tt <- if (l$o == "Y") it$template$y else it$template$m
    fl <- if (l$focal %in% Ms) "M" else l$focal
    tri <- Filter(function(p) length(p) == 3 && fl %in% p, strsplit(tt, "*", fixed = TRUE))
    second <- if (length(tri)) setdiff(tri[[1]], fl)[2] else NA
    first <- if (length(tri)) setdiff(tri[[1]], fl)[1] else NA
    for (v in l$vars) {
      src <- if (v %in% names(pos)) pos[[v]] else next
      tgt <- if (!is.na(second) && v == second && first %in% names(pos)) (clip(pos[[first]], m) + m) / 2 else m
      p0 <- clip(src, tgt)
      graphics::arrows(p0[1], p0[2], tgt[1], tgt[2], length = 0.08, lwd = 1.2, col = "#b45309", lty = if (v %in% c("X", Ms)) 2 else 1)
      m2 <- m; m <- tgt
      lab <- if (v %in% it$mc_vars || (mcx && l$focal == "X")) "" else coef_of(l$o, c(l$focal, v))
      lbl(p0[1] + (m[1] - p0[1]) * 0.45, p0[2] + (m[2] - p0[2]) * 0.45, lab, "#b45309", 0.72)
      m <- m2
    }
  }
  for (nm in names(pos)) {
    p <- pos[[nm]]
    graphics::rect(p[1] - hw, p[2] - hh, p[1] + hw, p[2] + hh, col = if (nm %in% modv) "#fef3c7" else "#e0f2f1", border = "grey30")
    graphics::text(p[1], p[2] + hh * 0.25, short(nm), cex = 0.8, font = 2)
    sub <- if (nm == "X" && mcx) sprintf("X (%d codes)", length(it$xs)) else nm
    if (sub != short(nm) && hh > 1.1 * graphics::strheight("Xg", cex = 0.8) + 0.02) graphics::text(p[1], p[2] - hh * 0.5, sub, cex = 0.65, col = "grey35")
    else { graphics::rect(p[1] - hw, p[2] - hh, p[1] + hw, p[2] + hh, col = if (nm %in% modv) "#fef3c7" else "#e0f2f1", border = "grey30")
           graphics::text(p[1], p[2], short(nm), cex = 0.85, font = 2) }
  }
  foot <- if (is.null(eq)) "Conceptual diagram: a moderator's arrow points at the path it changes; an arrow onto another arrow is a three-way interaction" else
    sprintf("Path labels: unstandardised coefficients (* p < .05, ** p < .01, *** p < .001)%s", if (length(grep("^C", names(x$roles)))) "; covariates not shown" else "")
  graphics::mtext(foot, side = 1, line = 0.1, col = "grey40",
                  cex = min(0.65, 0.98 * graphics::par("fin")[1] / graphics::strwidth(foot, "inches", cex = 1)))
}

proc_plot_diag <- function(x, i) {
  d <- x$internal$diagnostics[[i]]
  op <- graphics::par(mfrow = c(2, 2), mar = c(4, 4, 2.4, 1), mgp = c(2.2, 0.7, 0), oma = c(0, 0, 1.6, 0)); on.exit(graphics::par(op))
  pc <- "#1d4ed899"
  graphics::plot(d$fitted, d$resid, pch = 19, cex = 0.5, col = pc, xlab = "Fitted values", ylab = "Residuals", main = "Residuals vs fitted", cex.main = 0.9)
  graphics::abline(h = 0, col = "grey40"); graphics::lines(stats::lowess(d$fitted, d$resid), col = "#be123c", lwd = 2)
  stats::qqnorm(d$rstud, pch = 19, cex = 0.5, col = pc, main = "Normal Q-Q (studentized residuals)", cex.main = 0.9)
  stats::qqline(d$rstud, col = "#be123c", lwd = 2)
  sl <- sqrt(abs(d$rstud))
  graphics::plot(d$fitted, sl, pch = 19, cex = 0.5, col = pc, xlab = "Fitted values", ylab = "sqrt(|studentized residual|)", main = "Scale-location", cex.main = 0.9)
  graphics::lines(stats::lowess(d$fitted, sl), col = "#be123c", lwd = 2)
  cut <- 4 / length(d$cook)
  graphics::plot(d$case, d$cook, type = "h", col = ifelse(d$cook > cut, "#be123c", "grey50"), xlab = "Case (row in the data)", ylab = "Cook's distance",
                 main = "Cook's distance", cex.main = 0.9)
  graphics::abline(h = cut, lty = 2, col = "#be123c")
  top <- order(d$cook, decreasing = TRUE)[seq_len(min(3, length(d$cook)))]
  graphics::text(d$case[top], d$cook[top], d$case[top], pos = 3, cex = 0.7, xpd = NA)
  graphics::mtext(sprintf("Residual diagnostics: %s equation", d$outcome), outer = TRUE, font = 2, line = 0.2)
}

# links of a PROCESS template with k mediators: list(o, focal, vars)
# paths (from, to) among X, the mediators and Y of a model with one equation per mediator
proc_graph_edges <- function(spec, Ms) {
  out <- list()
  for (o in c(Ms, "Y")) for (f in intersect(c("X", Ms), spec[[o]])) out[[length(out) + 1]] <- c(f, o)
  out
}

proc_template_links <- function(tp, Ms) {
  if (!is.null(tp$eq)) {
    spec <- tp$eq(length(Ms)); links <- list()
    for (o in c(Ms, "Y")) {
      pp <- strsplit(spec[[o]][grepl("*", spec[[o]], fixed = TRUE)], "*", fixed = TRUE)
      for (f in intersect(c("X", Ms), spec[[o]])) {
        v <- unique(unlist(lapply(Filter(function(p) f %in% p, pp), setdiff, f)))
        if (length(v)) links[[length(links) + 1]] <- list(o = o, focal = f, vars = v)
      }
    }
    return(links)
  }
  prods <- function(tt) strsplit(tt[grepl("*", tt, fixed = TRUE)], "*", fixed = TRUE)
  others <- function(pp, f) unique(unlist(lapply(Filter(function(p) f %in% p, pp), setdiff, f)))
  links <- list()
  vm <- others(prods(tp$m), "X")
  if (length(vm)) for (mi in Ms) links[[length(links) + 1]] <- list(o = mi, focal = "X", vars = vm)
  py <- prods(tp$y)
  vx <- others(py, "X"); vx <- unlist(lapply(vx, function(t) if (t == "M") Ms else t))
  if (length(vx)) links[[length(links) + 1]] <- list(o = "Y", focal = "X", vars = vx)
  vy <- others(py, "M")
  if (length(vy)) for (mi in Ms) links[[length(links) + 1]] <- list(o = "Y", focal = mi, vars = vy)
  links
}

#' Preview a PROCESS model before estimating it
#'
#' `pl_process_preview()` draws the conceptual diagram of PROCESS model
#' `model` (moderators pointing at the paths they moderate) with your
#' variable names when you give them, and `pl_process_equations()` returns
#' the regression equations the model estimates (one per mediator and one
#' for Y), so you can check a model is the one you mean before running it.
#' @param m mediator names, or a number of mediators.
#' @param labels named list of variable names (X, Y, W, Z, V, Q).
pl_process_preview <- function(model, m = NULL, labels = list()) {
  pv <- proc_preview_obj(model, m, labels)
  proc_plot_model(pv)
  invisible(pv)
}

#' @rdname pl_process_preview
pl_process_equations <- function(model, m = NULL, labels = list()) {
  pv <- proc_preview_obj(model, m, labels)
  tp <- pv$internal$template; Ms <- pv$internal$mediators; rn <- pv$roles
  nm <- function(t) paste(vapply(strsplit(t, "*", fixed = TRUE)[[1]], function(a) if (a %in% names(rn)) rn[[a]] else a, ""), collapse = " x ")
  expand <- function(tt, mi) unlist(lapply(tt, function(t) {
    if (grepl("(^|\\*)M(\\*|$)", t)) vapply(if (is.na(mi)) Ms else mi, function(x) gsub("(^|\\*)M(\\*|$)", paste0("\\1", x, "\\2"), t), "") else t }))
  out <- character()
  if (!is.null(tp$eq)) {
    spec <- tp$eq(length(Ms))
    return(vapply(c(Ms, "Y"), function(o) sprintf("%s = constant + %s", rn[[o]], paste(vapply(spec[[o]], nm, ""), collapse = " + ")), "", USE.NAMES = FALSE))
  }
  for (i in seq_along(Ms)) {
    tt <- c(tp$m, if (pv$internal$serial && i > 1) Ms[seq_len(i - 1)])
    out <- c(out, sprintf("%s = constant + %s", rn[[Ms[i]]], paste(vapply(expand(tt, NA), nm, ""), collapse = " + ")))
  }
  c(out, sprintf("%s = constant + %s", rn[["Y"]], paste(vapply(expand(tp$y, NA), nm, ""), collapse = " + ")))
}

proc_preview_obj <- function(model, m = NULL, labels = list()) {
  model <- as.integer(model)
  tp <- proc_templates[[as.character(model)]]
  if (is.null(tp)) stop("PROCESS model ", model, " is not available. Available: 1 to 76 and 80 to 92.")
  mt <- pl_process_models(); def <- mt[mt$model == model, ]
  k <- if (def$mediators == "none") 0L else if (is.numeric(m) && length(m) == 1) as.integer(m) else if (length(m)) length(m) else if (model == 6) 2L else 1L
  if (!is.null(tp$eq) && !k %in% tp$k) {
    k <- if (k < min(tp$k)) min(tp$k) else max(tp$k)
    if (is.character(m)) m <- c(m, paste0("M", seq_len(k))[-seq_along(m)])[seq_len(k)]
  }
  Ms <- if (k) paste0("M", seq_len(k)) else character()
  mods <- proc_mod_letters(tp)
  lab <- function(L, def) { v <- labels[[L]]; if (length(v) && nzchar(v[1])) v[1] else def }
  roles <- c(X = lab("X", "X"), Y = lab("Y", "Y"),
             stats::setNames(if (is.character(m) && length(m)) m else Ms, Ms),
             stats::setNames(vapply(mods, function(L) lab(L, L), ""), mods))
  list(model = model, in_process5 = def$in_process5, roles = roles, equations = NULL,
       internal = list(mediators = Ms, serial = def$mediators == "serial", links = proc_template_links(tp, Ms),
                       edges = if (!is.null(tp$eq)) proc_graph_edges(tp$eq(k), Ms),
                       xs = "X", mc_vars = character(), realnames = roles, template = tp))
}

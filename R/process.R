#' PROCESS models by number (Hayes)
#'
#' The models of Hayes' PROCESS macro that `pl_process_model()` estimates:
#' models 1 to 76 and 80 to 92. `in_process5` is FALSE for the models Hayes
#' retired (23-27 and 30-57 in PROCESS 3, which need a third and fourth
#' moderator V and Q, and 74 in PROCESS 4); they are estimated from his
#' original templates. `mediators` is "none", "parallel" (1 to 10), "serial"
#' (model 6, 2 to 6) or "custom" (models 80-92, where each mediator has its
#' own equation); `n_mediators` gives how many mediators the model takes and
#' `moderators` lists the moderators it needs.
pl_process_models <- function() {
  ids <- as.integer(names(proc_templates))
  do.call(rbind, lapply(ids, function(k) {
    tp <- proc_templates[[as.character(k)]]
    med <- if (!length(tp$m)) "none" else if (!is.null(tp$eq)) "custom" else if (k == 6) "serial" else "parallel"
    nk <- switch(med, none = "0", parallel = "1-10", serial = "2-6", custom = if (length(tp$k) > 1) sprintf("%d-%d", min(tp$k), max(tp$k)) else as.character(tp$k))
    data.frame(model = k, mediators = med, n_mediators = nk,
               moderators = paste(proc_mod_letters(tp), collapse = ", "), description = proc_describe(k, tp),
               in_process5 = !k %in% c(23:27, 30:57, 74), stringsAsFactors = FALSE)
  }))
}

proc_mod_letters <- function(tp) intersect(c("W", "Z", "V", "Q"), unique(unlist(strsplit(c(tp$m, tp$y), "*", fixed = TRUE))))

# which variables moderate the effect of `focal` among `terms`
proc_mods_on <- function(terms, focal) {
  pr <- strsplit(terms[grepl("*", terms, fixed = TRUE)], "*", fixed = TRUE)
  pr <- Filter(function(p) focal %in% p, pr)
  if (!length(pr)) return("")
  others <- lapply(pr, setdiff, focal)
  hi <- others[lengths(others) >= 2]
  lo <- unique(unlist(others[lengths(others) == 1]))
  lo <- setdiff(lo, unlist(hi))
  paste(c(vapply(hi, paste, "", collapse = " x "), lo), collapse = " and ")
}

proc_describe <- function(k, tp) {
  if (!is.null(tp$describe)) return(tp$describe)
  if (k == 74) return("Mediation with X moderating M -> Y (X x M interaction)")
  med <- length(tp$m) > 0
  xy <- proc_mods_on(tp$y, "X")
  if (!med) return(if (grepl(" x ", xy)) sprintf("Moderated moderation: X x %s on X -> Y", xy) else sprintf("Moderation: %s moderates X -> Y", xy))
  xm <- proc_mods_on(tp$m, "X"); my <- proc_mods_on(tp$y, "M")
  pieces <- c(if (nzchar(xm)) sprintf("%s on X -> M", xm), if (nzchar(my)) sprintf("%s on M -> Y", my), if (nzchar(xy)) sprintf("%s on X -> Y", xy))
  base <- if (k == 6) "Serial mediation" else if (k == 4) "Simple or parallel mediation" else "Mediation"
  if (!length(pieces)) return(base)
  if (!nzchar(xm) && !nzchar(my)) return(sprintf("%s with %s", base, pieces))
  sprintf("Moderated mediation: %s", paste(pieces, collapse = "; "))
}

# OLS with classic or HC0-HC4 covariance matrix
proc_ols <- function(y, X, se_type) {
  Xi <- cbind(constant = 1, X)
  n <- nrow(Xi); k <- ncol(Xi)
  q <- qr(Xi)
  if (q$rank < k) stop("The predictors of ", attr(y, "name"), " are linearly dependent.")
  b <- qr.coef(q, y); names(b) <- colnames(Xi)
  e <- as.numeric(y - Xi %*% b)
  XtXi <- chol2inv(qr.R(q))[order(q$pivot), order(q$pivot)]
  h <- rowSums((Xi %*% XtXi) * Xi)
  sand <- function(u) XtXi %*% crossprod(Xi * u) %*% XtXi
  V <- switch(se_type,
    classic = XtXi * sum(e^2) / (n - k),
    HC0 = sand(e),
    HC1 = sand(e) * n / (n - k),
    HC2 = sand(e / sqrt(1 - h)),
    HC3 = sand(e / (1 - h)),
    HC4 = { d <- pmin(4, n * h / k); sand(e / (1 - h)^(d / 2)) })
  dimnames(V) <- list(names(b), names(b))
  r2 <- 1 - sum(e^2) / sum((y - mean(y))^2)
  list(b = b, V = V, e = e, h = h, n = n, k = k, df = n - k, r2 = r2, mse = sum(e^2) / (n - k), X = Xi)
}

# codes of a multicategorical variable (PROCESS mcx/mcw = 1 to 4)
proc_codes <- function(lv, coding, letter) {
  k <- length(lv)
  C <- matrix(0, k, k - 1)
  for (j in seq_len(k - 1)) for (c in seq_len(k)) C[c, j] <- switch(coding,
    indicator = as.numeric(c == j + 1),
    sequential = as.numeric(c > j),
    helmert = if (c < j) 0 else if (c == j) -(k - j) / (k - j + 1) else 1 / (k - j + 1),
    effect = if (c == 1) -1 else as.numeric(c == j + 1))
  dimnames(C) <- list(as.character(lv), paste0(letter, seq_len(k - 1)))
  C
}

# polynomials in the symbols: a list of terms list(c = coefficient names, m = symbols)
proc_pmul <- function(p1, p2) {
  out <- vector("list", length(p1) * length(p2)); i <- 0
  for (a in p1) for (b in p2) { i <- i + 1; out[[i]] <- list(c = c(a$c, b$c), m = sort(c(a$m, b$m))) }
  out
}
proc_peval <- function(poly, vals, Bm) {
  out <- numeric(nrow(Bm))
  for (e in poly) {
    v <- if (length(e$m)) prod(vals[e$m]) else 1
    if (is.na(v)) stop("internal: no value for ", paste(e$m, collapse = ", "))
    if (v == 0) next
    cp <- Bm[, e$c[1]]
    for (cc in e$c[-1]) cp <- cp * Bm[, cc]
    out <- out + cp * v
  }
  out
}
proc_pderiv <- function(poly, s) {
  out <- list()
  for (e in poly) { i <- match(s, e$m); if (!is.na(i)) out[[length(out) + 1]] <- list(c = e$c, m = e$m[-i]) }
  out
}

#' Conditional process analysis by PROCESS model number (Hayes)
#'
#' Estimates a numbered PROCESS model (1 to 76) on observed variables by
#' OLS, as Hayes' PROCESS macro does: one regression per mediator and one
#' for Y, with the products the model's template implies and the
#' covariates. Reports, for each equation, the coefficients with classic or
#' HC0-HC4 standard errors, the model summary (R, R2, MSE, F) and tests of
#' the highest-order interactions (R2 change and F, jointly when a
#' predictor has more than one, "BOTH"); conditional effects of each
#' moderated predictor at the moderator values (16th, 50th and 84th
#' percentiles, mean and +/- 1 SD, or values given; both values of a
#' dichotomous moderator; every category of a multicategorical W), tests of
#' conditional two-way interactions at values of the third variable, and
#' Johnson-Neyman regions for one continuous moderator; the (conditional)
#' direct effect; the (conditional) indirect effects through each mediator
#' and serial chain, the total indirect effect, pairwise contrasts and
#' standardised indirect effects for unmoderated models, pairwise contrasts
#' between conditional indirect effects, and the index of moderated
#' mediation (partial indices for additive moderators, the index of
#' moderated moderated mediation and conditional indices when two
#' moderators interact), all with percentile or bias-corrected bootstrap
#' intervals; the total effect of X; and the values to plot each
#' interaction.
#'
#' A multicategorical X (`mcx`) or W (`mcw`) is coded into k - 1 variables
#' X1, X2, ... (or W1, W2, ...) with indicator, sequential, Helmert or
#' effect coding (PROCESS codes 1 to 4). Effects of X are then relative
#' effects, one per code, with omnibus tests and estimated conditional
#' means; a multicategorical W is probed at each of its categories.
#'
#' @param data a data frame with the variables (names in `x`, `y`, `m`,
#'   `w`, `z`, `v`, `q`, `cov`).
#' @param center "none", "all" (mean-centre the variables that form
#'   products, PROCESS `center = 1`) or "continuous" (only the continuous
#'   ones, `center = 2`).
#' @param cov_in covariates in every equation ("all"), only the mediator
#'   equations ("m") or only the Y equation ("y").
#' @param mcx,mcw "none", "indicator", "sequential", "helmert" or "effect".
#' @return a `pl_process_model`; `boot` holds the bootstrap coefficient
#'   draws that `pl_process_plot()` uses.
pl_process_model <- function(data, model, x, y, m = NULL, w = NULL, z = NULL, v = NULL, q = NULL, cov = NULL,
                             cov_in = c("all", "m", "y"), center = c("none", "all", "continuous"),
                             probe = c("percentiles", "sd", "values"), w_values = NULL, z_values = NULL,
                             v_values = NULL, q_values = NULL,
                             mcx = c("none", "indicator", "sequential", "helmert", "effect"),
                             mcw = c("none", "indicator", "sequential", "helmert", "effect"),
                             se_type = c("classic", "HC0", "HC1", "HC2", "HC3", "HC4"),
                             nboot = 5000L, boot_ci = c("percentile", "bc"), alpha = 0.05, seed = 123L,
                             jn = TRUE, contrast = TRUE, total = TRUE, missing_value = NA, progress = NULL) {
  cov_in <- match.arg(cov_in); center <- match.arg(center); probe <- match.arg(probe)
  se_type <- match.arg(se_type); boot_ci <- match.arg(boot_ci); mcx <- match.arg(mcx); mcw <- match.arg(mcw)
  model <- as.integer(model)
  tp <- proc_templates[[as.character(model)]]
  if (is.null(tp)) stop("PROCESS model ", model, " is not available. Available: 1 to 76 and 80 to 92.")
  mt <- pl_process_models(); def <- mt[mt$model == model, ]
  need <- proc_mod_letters(tp)
  if (def$mediators == "none" && length(m)) stop("Model ", model, " has no mediators.")
  if (def$mediators != "none" && !length(m)) stop("Model ", model, " needs at least one mediator.")
  if (def$mediators == "serial" && !length(m) %in% 2:6) stop("Model 6 needs 2 to 6 mediators.")
  if (def$mediators == "parallel" && length(m) > 10) stop("At most 10 mediators.")
  if (def$mediators == "custom" && !length(m) %in% tp$k)
    stop("Model ", model, " needs ", def$n_mediators, " mediators (it has ", length(m), "), in the order the model numbers them.")
  given <- list(W = w, Z = z, V = v, Q = q)
  nm_long <- c(W = "a moderator W", Z = "a second moderator Z", V = "a third moderator V", Q = "a fourth moderator Q")
  for (L in need) if (!length(given[[L]])) stop("Model ", model, " needs ", nm_long[[L]], ".")
  for (L in setdiff(names(given), need)) given[[L]] <- NULL
  if (mcw != "none" && !"W" %in% need) stop("Model ", model, " has no moderator W to treat as multicategorical.")
  if (mcx != "none" && model == 74) stop("Model 74 uses X as a moderator, so X cannot be multicategorical.")
  pvals <- list(W = w_values, Z = z_values, V = v_values, Q = q_values)
  roles <- c(X = x, Y = y, stats::setNames(m, if (length(m)) paste0("M", seq_along(m))), unlist(given),
             stats::setNames(cov, if (length(cov)) paste0("C", seq_along(cov))))
  if (anyDuplicated(roles)) stop("Each variable can have only one role: ", paste(unique(roles[duplicated(roles)]), collapse = ", "))
  miss <- setdiff(roles, names(data))
  if (length(miss)) stop("Not in the data: ", paste(miss, collapse = ", "))
  D <- as.data.frame(data)[unname(roles)]
  names(D) <- names(roles)
  mc_vars <- c(if (mcx != "none") "X", if (mcw != "none") "W")
  for (j in names(D)) {
    if (!is.na(missing_value)) D[[j]][!is.na(D[[j]]) & D[[j]] == missing_value] <- NA
    if (!is.numeric(D[[j]]) && !j %in% mc_vars) stop(roles[[j]], " is not numeric.")
  }
  n_all <- nrow(D)
  case_id <- which(stats::complete.cases(D))
  D <- D[case_id, , drop = FALSE]; rownames(D) <- NULL
  if (nrow(D) < 10) stop("Too few complete cases (", nrow(D), ").")
  Ms <- if (length(m)) paste0("M", seq_along(m)) else character()
  Cs <- if (length(cov)) paste0("C", seq_along(cov)) else character()
  dich <- function(v) length(unique(v)) == 2
  # multicategorical X and W
  codes <- list()
  for (L in mc_vars) {
    lv <- sort(unique(D[[L]]))
    if (length(lv) < 2 || length(lv) > 10) stop(roles[[L]], " must have 2 to 10 categories to be multicategorical (it has ", length(lv), ").")
    C <- proc_codes(lv, if (L == "X") mcx else mcw, L)
    codes[[L]] <- C
    idx <- match(as.character(D[[L]]), rownames(C))
    for (j in colnames(C)) D[[j]] <- C[idx, j]
  }
  xs <- if ("X" %in% mc_vars) colnames(codes$X) else "X"
  ws <- if ("W" %in% mc_vars) colnames(codes$W) else if ("W" %in% need) "W" else character()
  symvar <- function(s) ifelse(s %in% xs, "X", ifelse(s %in% ws, "W", s))
  realname <- function(v) vapply(v, function(s) {
    tk <- strsplit(s, ":", fixed = TRUE)[[1]]
    paste(vapply(tk, function(t) if (t %in% names(roles)) roles[[t]] else t, ""), collapse = " x ")
  }, "", USE.NAMES = FALSE)
  # ---- equations from the template
  rank_tok <- function(t) match(sub("^M[0-9]+$", "M", t), c("X", "M", "W", "Z", "V", "Q"))
  tmpl_label <- function(tk) {
    tk <- tk[order(rank_tok(tk), tk)]
    if (length(Ms) == 1) tk[tk == "M1"] <- "M"
    paste(tk, collapse = "*")
  }
  exp_term <- function(t, Mi) {
    tk <- strsplit(t, "*", fixed = TRUE)[[1]]
    tk <- ifelse(tk == "M", Mi, tk)
    L <- lapply(tk, function(a) switch(a, X = xs, W = ws, a))
    G <- expand.grid(L, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
    data.frame(term = apply(as.matrix(G), 1, paste, collapse = ":"), tmpl = tmpl_label(tk), order = length(tk), stringsAsFactors = FALSE)
  }
  build <- function(tt, Mi_all, extra_main = character()) {
    rows <- list()
    for (t in tt) {
      if (grepl("(^|\\*)M(\\*|$)", t)) for (Mi in Mi_all) rows[[length(rows) + 1]] <- exp_term(t, Mi)
      else rows[[length(rows) + 1]] <- exp_term(t, NA)
    }
    d <- do.call(rbind, rows)
    if (length(extra_main)) d <- rbind(d, data.frame(term = extra_main, tmpl = extra_main, order = 1, stringsAsFactors = FALSE))
    d <- d[order(d$order > 1), , drop = FALSE]
    d[!duplicated(d$term), , drop = FALSE]
  }
  addcov <- function(d, yes) if (yes && length(Cs)) rbind(d, data.frame(term = Cs, tmpl = Cs, order = 1, stringsAsFactors = FALSE)) else d
  eqs <- list()
  if (!is.null(tp$eq)) { spec <- tp$eq(length(Ms)); for (i in seq_along(Ms)) eqs[[Ms[i]]] <- addcov(build(spec[[Ms[i]]], NA), cov_in != "y") }
  else for (i in seq_along(Ms)) {
    prev <- if (def$mediators == "serial" && i > 1) Ms[seq_len(i - 1)] else character()
    eqs[[Ms[i]]] <- addcov(build(tp$m, NA, prev), cov_in != "y")
  }
  eqs[["Y"]] <- addcov(if (!is.null(tp$eq)) build(spec$Y, NA) else build(tp$y, Ms), cov_in != "m" || !length(Ms))
  syms_of <- function(t) strsplit(t, ":", fixed = TRUE)[[1]]
  # ---- centring of the variables that form products (not the codes of a multicategorical variable)
  prodsyms <- unique(unlist(lapply(eqs, function(e) unlist(lapply(e$term[e$order > 1], syms_of)))))
  prodsyms <- setdiff(prodsyms, unlist(lapply(codes, colnames)))
  centered <- character()
  if (center != "none") for (s in prodsyms)
    if (center == "all" || !dich(D[[s]])) { D[[s]] <- D[[s]] - mean(D[[s]]); centered <- c(centered, s) }
  term_value <- function(Dd, t) { p <- syms_of(t); v <- Dd[[p[1]]]; for (k in p[-1]) v <- v * Dd[[k]]; v }
  design <- function(Dd, terms) {
    M <- vapply(terms, function(t) term_value(Dd, t), numeric(nrow(Dd)))
    matrix(M, nrow(Dd), dimnames = list(NULL, terms))
  }
  outs <- names(eqs)
  fits <- lapply(stats::setNames(outs, outs), function(o) {
    yv <- D[[o]]; attr(yv, "name") <- realname(o); proc_ols(yv, design(D, eqs[[o]]$term), se_type) })
  cn <- function(o, t) paste0(o, "|", t)
  b0 <- unlist(lapply(outs, function(o) stats::setNames(fits[[o]]$b, cn(o, names(fits[[o]]$b)))))
  B0 <- matrix(b0, 1, dimnames = list(NULL, names(b0)))
  crit <- function(df) stats::qt(1 - alpha / 2, df)
  num_sym <- setdiff(names(D), mc_vars)
  means <- colMeans(D[num_sym])
  checks <- proc_assumptions(fits, realname, case_id, alpha)
  # ---- probe levels of each moderating variable: list(vals = symbol values, label)
  lev_cache <- list()
  levels_of <- function(v) {
    if (!is.null(lev_cache[[v]])) return(lev_cache[[v]])
    out <- if (v %in% mc_vars) {
      C <- codes[[v]]; lapply(seq_len(nrow(C)), function(i) list(vals = C[i, ], label = rownames(C)[i]))
    } else {
      xv <- D[[v]]
      pv <- if (dich(xv)) sort(unique(xv))
        else if (probe == "values" && v %in% names(pvals)) {
          if (!length(pvals[[v]])) stop("Give the values to probe ", realname(v), ".")
          as.numeric(pvals[[v]])
        } else if (probe == "sd") c(mean(xv) - stats::sd(xv), mean(xv), mean(xv) + stats::sd(xv))
        else unname(stats::quantile(xv, c(0.16, 0.5, 0.84), type = 6))
      lapply(pv, function(p) list(vals = stats::setNames(p, v), label = p))
    }
    lev_cache[[v]] <<- out
    out
  }
  var_order <- function(vs) vs[order(match(sub("^M[0-9]+$", "M", vs), c("W", "Z", "V", "Q", "X", "M")), vs)]
  grid_rows <- function(vars) {
    if (!length(vars)) return(list(list(vals = numeric(), lab = list())))
    vars <- var_order(vars)
    idx <- expand.grid(rev(lapply(vars, function(v) seq_along(levels_of(v)))), KEEP.OUT.ATTRS = FALSE)
    idx <- idx[, rev(seq_along(vars)), drop = FALSE]
    lapply(seq_len(nrow(idx)), function(r) {
      lv <- lapply(seq_along(vars), function(j) levels_of(vars[j])[[idx[r, j]]])
      list(vals = unlist(lapply(lv, `[[`, "vals")), lab = stats::setNames(lapply(lv, `[[`, "label"), vars))
    })
  }
  fmt_lab <- function(lab) if (!length(lab)) "" else paste(vapply(names(lab), function(v) {
    l <- lab[[v]]; sprintf("%s = %s", realname(v), if (is.numeric(l)) sprintf("%.3f", l) else as.character(l)) }, ""), collapse = ", ")
  # ---- links: effect of focal symbol a in equation o, as a polynomial
  link_poly <- function(o, a) {
    e <- eqs[[o]]; out <- list()
    for (t in e$term) { s <- syms_of(t); if (a %in% s) out[[length(out) + 1]] <- list(c = cn(o, t), m = sort(setdiff(s, a))) }
    out
  }
  poly_vars <- function(p) unique(symvar(unlist(lapply(p, `[[`, "m"))))
  focal_vars <- function(o) {
    mains <- eqs[[o]]$term[eqs[[o]]$order == 1]
    c(if (any(xs %in% mains)) "X", intersect(Ms, setdiff(mains, o)))
  }
  sym_of_var <- function(v) if (v == "X") xs else v
  uncn <- function(o, k) sub(paste0("^", o, "\\|"), "", k)
  # ---- model summaries and coefficient tables
  eq_tab <- do.call(rbind, lapply(outs, function(o) {
    f <- fits[[o]]; se <- sqrt(diag(f$V)); tv <- f$b / se
    data.frame(outcome = realname(o), term = realname(names(f$b)), coef = unname(f$b), se = unname(se), t = unname(tv),
               p = unname(2 * stats::pt(-abs(tv), f$df)), LLCI = unname(f$b - crit(f$df) * se),
               ULCI = unname(f$b + crit(f$df) * se), row.names = NULL, stringsAsFactors = FALSE)
  }))
  wald_F <- function(b, V) as.numeric(t(b) %*% solve(V, b)) / length(b)
  wald_terms <- function(f, terms) wald_F(f$b[terms], f$V[terms, terms, drop = FALSE])
  r2_without <- function(o, drop) {
    keep <- setdiff(eqs[[o]]$term, drop)
    if (length(keep)) proc_ols(D[[o]], design(D, keep), "classic")$r2 else 0
  }
  summ <- do.call(rbind, lapply(outs, function(o) {
    f <- fits[[o]]; tt <- names(f$b)[-1]; Fv <- wald_terms(f, tt)
    data.frame(outcome = realname(o), R = sqrt(f$r2), R2 = f$r2, MSE = f$mse, F = Fv, df1 = length(tt), df2 = f$df,
               p = stats::pf(Fv, length(tt), f$df, lower.tail = FALSE), n = f$n, stringsAsFactors = FALSE)
  }))
  # tests of the highest-order interactions, grouped by template term; jointly per focal predictor (BOTH)
  itests <- list()
  test_row <- function(o, label, terms) {
    f <- fits[[o]]; Fv <- wald_terms(f, terms)
    data.frame(outcome = realname(o), term = label, R2_change = f$r2 - r2_without(o, terms), F = Fv, df1 = length(terms),
               df2 = f$df, p = stats::pf(Fv, length(terms), f$df, lower.tail = FALSE), stringsAsFactors = FALSE)
  }
  for (o in outs) {
    e <- eqs[[o]]; pe <- e[e$order > 1, , drop = FALSE]
    if (!nrow(pe)) next
    tl <- unique(pe$tmpl)
    toks <- lapply(stats::setNames(tl, tl), function(s) strsplit(s, "*", fixed = TRUE)[[1]])
    hi <- tl[vapply(tl, function(s) !any(vapply(setdiff(tl, s), function(u) all(toks[[s]] %in% toks[[u]]) && length(toks[[u]]) > length(toks[[s]]), TRUE)), TRUE)]
    focal <- vapply(hi, function(s) toks[[s]][1], "")
    for (fv in unique(focal)) {
      hs <- hi[focal == fv]
      for (s in hs) itests[[length(itests) + 1]] <- test_row(o, s, pe$term[pe$tmpl == s])
      if (length(hs) > 1) itests[[length(itests) + 1]] <- test_row(o, if (model <= 3) "BOTH" else sprintf("BOTH(%s)", fv), pe$term[pe$tmpl %in% hs])
    }
  }
  bind <- function(x) if (length(x)) { d <- do.call(rbind, x); rownames(d) <- NULL; d }
  itests <- bind(itests)
  # ---- conditional effects of each moderated predictor, equality tests, conditional means, J-N, plot data
  cond <- list(); cint <- list(); eqtest <- list(); cmeans <- list(); jn_tab <- list(); jn_pts <- list(); plots <- list()
  jn_info <- list(); links_mod <- list()
  predict_at <- function(o, vals) {
    f <- fits[[o]]; base <- means; base[names(vals)] <- vals
    f$b[[1]] + sum(vapply(names(f$b)[-1], function(t) f$b[[t]] * prod(base[syms_of(t)]), 0))
  }
  for (o in outs) for (fv in focal_vars(o)) {
    fsyms <- sym_of_var(fv); f <- fits[[o]]
    polys <- lapply(stats::setNames(fsyms, fsyms), function(a) link_poly(o, a))
    mvars <- unique(unlist(lapply(polys, poly_vars)))
    if (!length(mvars)) next
    G <- grid_rows(mvars)
    links_mod[[length(links_mod) + 1]] <- list(o = o, focal = fv, outcome_name = realname(o), focal_name = realname(fv), vars = var_order(mvars))
    grad_at <- function(p, vals) {
      g <- stats::setNames(numeric(length(f$b)), names(f$b))
      for (e in p) { k <- uncn(o, e$c); g[[k]] <- g[[k]] + (if (length(e$m)) prod(vals[e$m]) else 1) }
      g
    }
    # conditional two-way interaction at values of the third variable (three-way terms with this focal)
    tri <- unique(eqs[[o]]$tmpl[eqs[[o]]$order == 3])
    for (s in tri) {
      tk <- strsplit(s, "*", fixed = TRUE)[[1]]
      if (tk[1] != (if (length(Ms) == 1 && fv == "M1") "M" else fv) || length(fsyms) > 1) next
      A <- tk[2]; Bv <- tk[3]; asy <- if (A == "W") ws else A
      for (gb in grid_rows(Bv)) {
        gl <- lapply(asy, function(aj) {
          g <- stats::setNames(numeric(length(f$b)), names(f$b))
          for (e in polys[[fsyms]]) if (aj %in% e$m) { rest <- setdiff(e$m, aj); g[[uncn(o, e$c)]] <- if (length(rest)) prod(gb$vals[rest]) else 1 }
          g })
        Gm <- do.call(rbind, gl); th <- as.numeric(Gm %*% f$b); Vt <- Gm %*% f$V %*% t(Gm)
        Fv <- wald_F(th, Vt)
        cint[[length(cint) + 1]] <- data.frame(outcome = realname(o), interaction = paste(tk[1:2], collapse = "*"), at = fmt_lab(gb$lab),
          effect = if (length(th) == 1) th else NA_real_, F = Fv, df1 = length(th), df2 = f$df,
          p = stats::pf(Fv, length(th), f$df, lower.tail = FALSE), stringsAsFactors = FALSE)
      }
    }
    for (g in G) {
      gr <- lapply(fsyms, function(a) grad_at(polys[[a]], g$vals))
      for (j in seq_along(fsyms)) {
        est <- sum(f$b * gr[[j]]); se <- sqrt(as.numeric(t(gr[[j]]) %*% f$V %*% gr[[j]]))
        cond[[length(cond) + 1]] <- data.frame(effect_of = realname(fv), code = if (length(fsyms) > 1) fsyms[j] else "",
          on = realname(o), moderators = fmt_lab(g$lab), effect = est, se = se, t = est / se,
          p = 2 * stats::pt(-abs(est / se), f$df), LLCI = est - crit(f$df) * se, ULCI = est + crit(f$df) * se, stringsAsFactors = FALSE)
      }
      if (length(fsyms) > 1) {
        Gm <- do.call(rbind, gr); th <- as.numeric(Gm %*% f$b); Fv <- wald_F(th, Gm %*% f$V %*% t(Gm))
        eqtest[[length(eqtest) + 1]] <- data.frame(outcome = realname(o), moderators = fmt_lab(g$lab), F = Fv, df1 = length(th),
          df2 = f$df, p = stats::pf(Fv, length(th), f$df, lower.tail = FALSE), stringsAsFactors = FALSE)
        C <- codes$X
        for (i in seq_len(nrow(C))) cmeans[[length(cmeans) + 1]] <- data.frame(outcome = realname(o), moderators = fmt_lab(g$lab),
          category = rownames(C)[i], mean = predict_at(o, c(g$vals, C[i, ])), stringsAsFactors = FALSE)
      }
    }
    # Johnson-Neyman: one continuous moderator entering linearly, one focal symbol
    p1 <- polys[[1]]
    if (jn && length(fsyms) == 1 && length(mvars) == 1 && !mvars %in% mc_vars && !dich(D[[mvars]]) &&
        all(lengths(lapply(p1, `[[`, "m")) <= 1)) {
      mv <- mvars; tc <- crit(f$df)
      c1 <- uncn(o, p1[[which(lengths(lapply(p1, `[[`, "m")) == 0)]]$c)
      c3 <- uncn(o, p1[[which(lengths(lapply(p1, `[[`, "m")) == 1)]]$c)
      b1 <- f$b[[c1]]; b3 <- f$b[[c3]]; v11 <- f$V[c1, c1]; v33 <- f$V[c3, c3]; v13 <- f$V[c1, c3]
      Aq <- b3^2 - tc^2 * v33; Bq <- 2 * (b1 * b3 - tc^2 * v13); Cq <- b1^2 - tc^2 * v11
      disc <- Bq^2 - 4 * Aq * Cq
      rng <- range(D[[mv]])
      roots <- if (disc >= 0 && Aq != 0) sort((-Bq + c(-1, 1) * sqrt(disc)) / (2 * Aq)) else numeric()
      roots <- roots[roots >= rng[1] & roots <= rng[2]]
      for (r in roots) jn_pts[[length(jn_pts) + 1]] <- data.frame(effect_of = realname(fv), on = realname(o), moderator = realname(mv),
        value = r, pct_below = 100 * mean(D[[mv]] < r), pct_above = 100 * mean(D[[mv]] > r), stringsAsFactors = FALSE)
      vals <- sort(unique(c(seq(rng[1], rng[2], length.out = 21), roots)))
      est <- b1 + b3 * vals; se <- sqrt(v11 + 2 * vals * v13 + vals^2 * v33)
      jn_tab[[length(jn_tab) + 1]] <- data.frame(effect_of = realname(fv), on = realname(o), moderator = realname(mv), value = vals,
        effect = est, se = se, t = est / se, p = 2 * stats::pt(-abs(est / se), f$df), LLCI = est - tc * se, ULCI = est + tc * se,
        stringsAsFactors = FALSE)
      jn_info[[length(jn_info) + 1]] <- list(focal = realname(fv), outcome = realname(o), moderator = realname(mv),
        b1 = b1, b3 = b3, v11 = v11, v33 = v33, v13 = v13, df = f$df, range = rng, roots = roots, x = D[[mv]])
    }
    # plot data: predicted outcome at focal x moderator values, other variables at their means
    if (length(fsyms) > 1) {
      C <- codes$X; fl <- lapply(seq_len(nrow(C)), function(i) list(vals = C[i, ], label = rownames(C)[i], num = i))
    } else {
      xf <- D[[fv]]
      fvv <- if (dich(xf)) sort(unique(xf)) else if (probe == "sd") mean(xf) + c(-1, 0, 1) * stats::sd(xf)
             else unname(stats::quantile(xf, c(0.16, 0.5, 0.84), type = 6))
      fl <- lapply(fvv, function(p) list(vals = stats::setNames(p, fv), label = p, num = p))
    }
    for (g in G) for (fl1 in fl) plots[[length(plots) + 1]] <- data.frame(outcome = realname(o), focal = realname(fv),
      focal_value = if (is.numeric(fl1$label)) sprintf("%.3f", fl1$label) else fl1$label, focal_num = fl1$num,
      moderators = fmt_lab(g$lab), predicted = predict_at(o, c(g$vals, fl1$vals)), stringsAsFactors = FALSE)
  }
  # ---- direct effect of X on Y
  fy <- fits[["Y"]]
  dpolys <- lapply(stats::setNames(xs, xs), function(a) link_poly("Y", a))
  dvars <- unique(unlist(lapply(dpolys, poly_vars)))
  sdX <- if ("X" %in% mc_vars) NA_real_ else stats::sd(D$X); sdY <- stats::sd(D$Y)
  direct <- bind(unlist(lapply(grid_rows(dvars), function(g) lapply(xs, function(a) {
    gr <- stats::setNames(numeric(length(fy$b)), names(fy$b))
    for (e in dpolys[[a]]) { k <- uncn("Y", e$c); gr[[k]] <- gr[[k]] + (if (length(e$m)) prod(g$vals[e$m]) else 1) }
    est <- sum(fy$b * gr); se <- sqrt(as.numeric(t(gr) %*% fy$V %*% gr))
    data.frame(code = if (length(xs) > 1) a else "", moderators = fmt_lab(g$lab), effect = est, se = se, t = est / se,
               p = 2 * stats::pt(-abs(est / se), fy$df), LLCI = est - crit(fy$df) * se, ULCI = est + crit(fy$df) * se, stringsAsFactors = FALSE)
  })), recursive = FALSE))
  if (!length(dvars) && length(Ms)) {
    direct$c_ps <- direct$effect / sdY
    if (length(xs) == 1) direct$c_cs <- direct$effect * sdX / sdY
  }
  omnibus <- list()
  if (length(xs) > 1 && !length(dvars)) {
    Fv <- wald_terms(fy, xs)
    omnibus[[length(omnibus) + 1]] <- data.frame(effect = if (length(Ms)) "Direct effect of X on Y" else "Effect of X on Y",
      R2_change = fy$r2 - r2_without("Y", xs), F = Fv, df1 = length(xs), df2 = fy$df,
      p = stats::pf(Fv, length(xs), fy$df, lower.tail = FALSE), stringsAsFactors = FALSE)
  }
  # ---- indirect effects: sources (codes of X) x mediator chains
  paths <- list()
  if (length(Ms)) {
    if (def$mediators == "custom") {
      # every route from X to Y through the mediators, following each equation's predictors
      walk <- function(pth) {
        last <- pth[length(pth)]
        for (mj in Ms) if (last %in% eqs[[mj]]$term[eqs[[mj]]$order == 1]) walk(c(pth, mj))
        if (last %in% eqs[["Y"]]$term) paths[[length(paths) + 1]] <<- pth
      }
      for (mi in Ms) if (any(xs %in% eqs[[mi]]$term)) walk(mi)
      paths <- paths[order(lengths(paths))]
    } else if (def$mediators == "serial") {
      for (k in seq_along(Ms)) for (s in utils::combn(Ms, k, simplify = FALSE)) paths[[length(paths) + 1]] <- s
    } else for (mi in Ms) paths[[length(paths) + 1]] <- mi
  }
  chains <- list()
  for (a in xs) for (pth in paths) {
    P <- link_poly(pth[1], a)
    if (length(pth) > 1) for (i in 2:length(pth)) P <- proc_pmul(P, link_poly(pth[i], pth[i - 1]))
    P <- proc_pmul(P, link_poly("Y", pth[length(pth)]))
    chains[[length(chains) + 1]] <- list(source = a, path = pth, poly = P, vars = var_order(poly_vars(P)),
      name = paste(realname(c("X", pth, "Y")), collapse = " -> "))
  }
  moderated <- any(vapply(chains, function(ch) length(ch$vars) > 0, TRUE))
  # bootstrap coefficient draws
  nb <- if (length(chains)) as.integer(nboot) else 0L
  Bb <- matrix(NA_real_, nb, length(b0), dimnames = list(NULL, names(b0))); BSD <- matrix(NA_real_, nb, 2)
  if (nb > 0) {
    if (!is.null(seed)) set.seed(seed)
    n <- nrow(D)
    for (b in seq_len(nb)) {
      Db <- D[sample.int(n, n, replace = TRUE), , drop = FALSE]
      bb <- tryCatch(unlist(lapply(outs, function(o) {
        Xi <- cbind(constant = 1, design(Db, eqs[[o]]$term)); qr.coef(qr(Xi), Db[[o]]) })), error = function(e) NULL)
      if (!is.null(bb) && all(is.finite(bb))) { Bb[b, ] <- bb; BSD[b, ] <- c(if (length(xs) == 1) stats::sd(Db$X) else NA, stats::sd(Db$Y)) }
      if (!is.null(progress) && b %% 250 == 0) progress(b / nb)
    }
  }
  bci <- function(bv, est) {
    bv <- bv[is.finite(bv)]
    if (!length(bv)) return(c(NA_real_, NA_real_, NA_real_))
    ps <- c(alpha / 2, 1 - alpha / 2)
    if (boot_ci == "bc") { z0 <- stats::qnorm(mean(bv < est)); ps <- stats::pnorm(2 * z0 + stats::qnorm(ps)) }
    c(stats::sd(bv), unname(stats::quantile(bv, ps, type = 6)))
  }
  brow <- function(est, draws) {
    ci <- if (nb > 0) bci(draws, est) else rep(NA_real_, 3)
    data.frame(effect = est, boot_se = ci[1], boot_LLCI = ci[2], boot_ULCI = ci[3])
  }
  ev <- function(P, vals) list(est = proc_peval(P, vals, B0), draws = if (nb > 0) proc_peval(P, vals, Bb) else numeric())
  code_col <- function(ch) if (length(xs) > 1) ch$source else ""
  ind_rows <- list(); ind_draws <- list(); pcon <- list(); idx <- list(); cidx <- list(); idx_draws <- list()
  for (ci in seq_along(chains)) {
    ch <- chains[[ci]]; G <- grid_rows(ch$vars); E <- list()
    for (g in G) {
      r <- ev(ch$poly, g$vals); E[[length(E) + 1]] <- r
      ind_rows[[length(ind_rows) + 1]] <- cbind(data.frame(path = ch$name, code = code_col(ch), moderators = fmt_lab(g$lab), stringsAsFactors = FALSE),
                                                brow(r$est, r$draws))
      ind_draws[[length(ind_draws) + 1]] <- r$draws
    }
    if (contrast && length(G) > 1 && length(G) <= 12) for (i in seq_along(G)) for (j in seq_along(G)) if (j > i)
      pcon[[length(pcon) + 1]] <- cbind(data.frame(path = ch$name, code = code_col(ch), effect1 = fmt_lab(G[[j]]$lab), effect2 = fmt_lab(G[[i]]$lab),
                                                   stringsAsFactors = FALSE), brow(E[[j]]$est - E[[i]]$est, E[[j]]$draws - E[[i]]$draws))
    # indices of moderated mediation
    P <- ch$poly; msyms <- unique(unlist(lapply(P, `[[`, "m")))
    if (!length(msyms)) next
    deg <- vapply(msyms, function(s) max(vapply(P, function(e) sum(e$m == s), 0)), 0)
    if (any(deg > 1) || any(symvar(msyms) %in% c("X", Ms))) next
    vars <- unique(symvar(msyms))
    crossed <- unique(unlist(lapply(P, function(e) { vv <- unique(symvar(e$m)); if (length(vv) > 1) vv })))
    free <- setdiff(vars, crossed)
    for (vv in free) for (s in msyms[symvar(msyms) == vv]) {
      r <- ev(proc_pderiv(P, s), numeric())
      idx[[length(idx) + 1]] <- cbind(data.frame(path = ch$name, code = code_col(ch),
        type = if (length(vars) > 1) "Partial index of moderated mediation" else "Index of moderated mediation",
        moderator = if (s %in% ws && length(ws) > 1) s else realname(vv), stringsAsFactors = FALSE), brow(r$est, r$draws))
      idx_draws[[length(idx_draws) + 1]] <- r$draws
    }
    if (length(crossed) == 2) {
      cv <- var_order(crossed); s1 <- msyms[symvar(msyms) == cv[1]]; s2 <- msyms[symvar(msyms) == cv[2]]
      if (length(s1) == 1 && length(s2) == 1) {
        r <- ev(proc_pderiv(proc_pderiv(P, s1), s2), numeric())
        idx[[length(idx) + 1]] <- cbind(data.frame(path = ch$name, code = code_col(ch), type = "Index of moderated moderated mediation",
          moderator = paste(realname(cv), collapse = " x "), stringsAsFactors = FALSE), brow(r$est, r$draws))
        idx_draws[[length(idx_draws) + 1]] <- r$draws
        d1 <- proc_pderiv(P, s1)
        for (g in grid_rows(cv[2])) {
          r <- ev(d1, g$vals)
          cidx[[length(cidx) + 1]] <- cbind(data.frame(path = ch$name, code = code_col(ch), moderator = realname(cv[1]), at = fmt_lab(g$lab),
                                                       stringsAsFactors = FALSE), brow(r$est, r$draws))
        }
      }
    }
  }
  indirect <- bind(ind_rows)
  total_ind <- NULL; contrasts <- NULL; std_ind <- NULL
  if (length(chains) && !moderated) {
    tot <- list(); con <- list(); std <- list()
    partial <- length(xs) > 1 || dich(D$X)
    sc0 <- if (partial) 1 / sdY else sdX / sdY
    scb <- if (nb > 0) { if (partial) 1 / BSD[, 2] else BSD[, 1] / BSD[, 2] } else numeric()
    for (a in xs) {
      sel <- which(vapply(chains, function(ch) ch$source == a, TRUE))
      e0 <- indirect$effect[sel]
      dr <- if (nb > 0) do.call(cbind, ind_draws[sel]) else matrix(numeric(), 0, length(sel))
      labs <- vapply(sel, function(i) chains[[i]]$name, "")
      if (length(sel) > 1) tot[[length(tot) + 1]] <- cbind(data.frame(path = "Total indirect", code = if (length(xs) > 1) a else "",
                                                                       stringsAsFactors = FALSE), brow(sum(e0), rowSums(dr)))
      if (contrast && length(sel) > 1) {
        pr <- utils::combn(seq_along(sel), 2)
        for (j in seq_len(ncol(pr))) con[[length(con) + 1]] <- cbind(data.frame(contrast = sprintf("(%s) minus (%s)", labs[pr[1, j]], labs[pr[2, j]]),
          code = if (length(xs) > 1) a else "", stringsAsFactors = FALSE), brow(e0[pr[1, j]] - e0[pr[2, j]], dr[, pr[1, j]] - dr[, pr[2, j]]))
      }
      # standardised: completely (continuous X) or partially (dichotomous or multicategorical X)
      e_all <- c(e0, if (length(sel) > 1) sum(e0)); d_all <- if (length(sel) > 1) cbind(dr, rowSums(dr)) else dr
      l_all <- c(labs, if (length(sel) > 1) "Total indirect")
      for (j in seq_along(e_all)) std[[length(std) + 1]] <- cbind(data.frame(path = l_all[j], code = if (length(xs) > 1) a else "",
        standardization = if (partial) "partially (by SD of Y)" else "completely", stringsAsFactors = FALSE),
        brow(e_all[j] * sc0, if (nb > 0) d_all[, j] * scb else numeric()))
      if (contrast && length(sel) > 1) for (j in seq_len(ncol(pr))) std[[length(std) + 1]] <- cbind(data.frame(
        path = sprintf("(%s) minus (%s)", labs[pr[1, j]], labs[pr[2, j]]), code = if (length(xs) > 1) a else "",
        standardization = if (partial) "partially (by SD of Y)" else "completely", stringsAsFactors = FALSE),
        brow((e0[pr[1, j]] - e0[pr[2, j]]) * sc0, if (nb > 0) (dr[, pr[1, j]] - dr[, pr[2, j]]) * scb else numeric()))
    }
    total_ind <- bind(tot); contrasts <- bind(con); std_ind <- bind(std)
  }
  # ---- total effect of X (unmoderated mediation)
  total_eff <- NULL
  if (total && length(Ms) && !moderated && !length(dvars)) {
    tt <- c(xs, if (cov_in != "m") Cs)
    f <- proc_ols(D$Y, design(D, tt), se_type)
    total_eff <- bind(lapply(xs, function(a) {
      se <- sqrt(f$V[a, a]); est <- f$b[[a]]
      d <- data.frame(code = if (length(xs) > 1) a else "", effect = est, se = se, t = est / se, p = 2 * stats::pt(-abs(est / se), f$df),
                      LLCI = est - crit(f$df) * se, ULCI = est + crit(f$df) * se, c_ps = est / sdY, stringsAsFactors = FALSE)
      if (length(xs) == 1) d$c_cs <- est * sdX / sdY
      d
    }))
    if (length(xs) > 1) {
      Fv <- wald_F(f$b[xs], f$V[xs, xs]); r2r <- if (length(tt) > length(xs)) proc_ols(D$Y, design(D, setdiff(tt, xs)), "classic")$r2 else 0
      omnibus <- c(list(data.frame(effect = "Total effect of X on Y", R2_change = f$r2 - r2r, F = Fv, df1 = length(xs), df2 = f$df,
                                   p = stats::pf(Fv, length(xs), f$df, lower.tail = FALSE), stringsAsFactors = FALSE)), omnibus)
    }
  }
  dropcode <- function(d) { if (!is.null(d) && "code" %in% names(d) && all(d$code == "")) d$code <- NULL; d }
  dropmod <- function(d) { if (!is.null(d) && "moderators" %in% names(d) && all(d$moderators == "")) d$moderators <- NULL; d }
  pl <- intersect(c("W", "Z", "V", "Q"), need)
  probes_out <- lapply(stats::setNames(pl, pl), function(v) {
    l <- vapply(levels_of(v), function(e) as.character(e$label), ""); if (v %in% mc_vars) l else vapply(levels_of(v), function(e) e$label, 0) })
  coding <- lapply(codes, function(C) { d <- data.frame(category = rownames(C), C, check.names = FALSE, stringsAsFactors = FALSE); rownames(d) <- NULL; d })
  cvars <- unique(unlist(lapply(chains, `[[`, "vars")))
  structure(list(model = model, description = def$description, in_process5 = def$in_process5, roles = roles, n = nrow(D),
                 n_dropped = n_all - nrow(D), mcx = mcx, mcw = mcw, coding = coding,
                 centered = realname(centered), probes = probes_out, equations = eq_tab, summary = summ,
                 interaction_tests = itests, conditional_interactions = bind(cint), conditional = dropcode(bind(cond)),
                 equality_tests = bind(eqtest), conditional_means = bind(cmeans),
                 jn_points = bind(jn_pts), jn_table = bind(jn_tab), direct = dropmod(dropcode(direct)), omnibus = bind(omnibus),
                 indirect = dropmod(dropcode(indirect)), total_indirect = dropcode(total_ind), contrasts = dropcode(contrasts),
                 conditional_contrasts = dropcode(bind(pcon)), standardized_indirect = dropcode(std_ind),
                 index = dropcode(bind(idx)), conditional_index = dropcode(bind(cidx)), total = dropcode(total_eff),
                 assumptions = checks$tests, vif = checks$vif, influential = checks$influential,
                 plot_data = bind(plots), se_type = se_type, nboot = nb, boot_ci = boot_ci, alpha = alpha, seed = seed,
                 center = center, probe = probe, cov_in = cov_in,
                 boot = list(B = Bb, sd = BSD, indirect = if (nb > 0 && length(ind_draws)) do.call(cbind, ind_draws),
                             index = if (nb > 0 && length(idx_draws)) do.call(cbind, idx_draws)),
                 internal = list(b0 = b0, chains = lapply(chains, function(ch) ch[c("source", "path", "poly", "vars", "name")]),
                                 levels = lapply(stats::setNames(cvars, cvars), levels_of),
                                 ranges = lapply(D[num_sym], range), dich = vapply(D[num_sym], dich, TRUE),
                                 realnames = stats::setNames(realname(c(names(roles), xs, ws)), c(names(roles), xs, ws)),
                                 jn = jn_info, links = links_mod, mediators = Ms, xs = xs, ws = ws, serial = def$mediators == "serial",
                                 edges = if (!is.null(tp$eq)) proc_graph_edges(tp$eq(length(Ms)), Ms),
                                 template = tp, mc_vars = mc_vars, diagnostics = checks$diag)),
            class = "pl_process_model")
}

print.pl_process_model <- function(x, digits = 3, ...) {
  cat(sprintf("<pl_process_model> Model %d: %s (n = %d, %d bootstrap samples)\n", x$model, x$description, x$n, x$nboot))
  if (!is.null(x$indirect)) print(x$indirect, digits = digits, row.names = FALSE)
  if (!is.null(x$index)) print(x$index, digits = digits, row.names = FALSE)
  invisible(x)
}

#' Report tables of a PROCESS model, in PROCESS order
pl_process_tables <- function(x, digits = 3) {
  r <- function(d) { if (is.null(d)) return(NULL); num <- vapply(d, is.numeric, TRUE); d[num] <- lapply(d[num], round, digits); d }
  roles <- x$roles
  rl <- c(X = "X (focal predictor)", Y = "Y (outcome)", W = "W (moderator)", Z = "Z (moderator)", V = "V (moderator)", Q = "Q (moderator)")
  rn <- vapply(names(roles), function(k) if (k %in% names(rl)) rl[[k]] else if (startsWith(k, "M")) paste0(k, " (mediator)") else paste0("Covariate ", sub("C", "", k)), "")
  ci <- if (x$boot_ci == "bc") "bias-corrected" else "percentile"
  mcl <- c(indicator = "indicator", sequential = "sequential", helmert = "Helmert", effect = "effect")
  retired <- !isTRUE(x$in_process5)
  tabs <- list()
  tabs[["Model"]] <- rbind(data.frame(item = rn, value = unname(roles)),
    data.frame(item = c("PROCESS model", "Description", if (retired) "Note",
                        if (x$mcx != "none") "Multicategorical X", if (x$mcw != "none") "Multicategorical W",
                        "Sample size", "Cases dropped (missing values)", "Mean-centred variables",
                        "Standard errors", "Bootstrap samples", "Bootstrap intervals", "Confidence level"),
               value = c(x$model, x$description, if (retired) "Retired from current PROCESS versions; estimated from Hayes' original template",
                         if (x$mcx != "none") paste(mcl[[x$mcx]], "coding"), if (x$mcw != "none") paste(mcl[[x$mcw]], "coding"),
                         x$n, x$n_dropped, if (length(x$centered)) paste(x$centered, collapse = ", ") else "none",
                         x$se_type, x$nboot, ci, sprintf("%g%%", 100 * (1 - x$alpha)))))
  for (L in names(x$coding)) tabs[[sprintf("Coding of categorical %s", L)]] <- r(x$coding[[L]])
  tabs[["Model summaries"]] <- r(x$summary)
  for (o in unique(x$equations$outcome)) tabs[[paste0("Outcome: ", o)]] <- r(x$equations[x$equations$outcome == o, -1])
  tabs[["Tests of highest-order interactions"]] <- r(x$interaction_tests)
  tabs[["Assumption checks"]] <- r(x$assumptions)
  tabs[["Collinearity (VIF)"]] <- r(x$vif)
  tabs[["Most influential cases"]] <- r(x$influential)
  tabs[["Conditional two-way interactions at values of the third variable"]] <- r(x$conditional_interactions)
  tabs[["Conditional effects of the focal predictor"]] <- r(x$conditional)
  tabs[["Tests of equality of conditional means"]] <- r(x$equality_tests)
  tabs[["Estimated conditional means"]] <- r(x$conditional_means)
  tabs[["Johnson-Neyman significance region"]] <- r(x$jn_points)
  tabs[["Johnson-Neyman table"]] <- r(x$jn_table)
  rel <- function(d) !is.null(d) && "code" %in% names(d)
  tabs[[if (rel(x$total)) "Relative total effects of X on Y" else "Total effect of X on Y"]] <- r(x$total)
  dl <- paste0(if (rel(x$direct)) "Relative " else "", if (!is.null(x$direct) && "moderators" %in% names(x$direct)) "conditional " else "",
               "direct effect", if (rel(x$direct)) "s" else "", " of X on Y")
  tabs[[paste0(toupper(substr(dl, 1, 1)), substr(dl, 2, nchar(dl)))]] <- r(x$direct)
  tabs[["Omnibus tests of X"]] <- r(x$omnibus)
  tabs[["Indirect effects of X on Y"]] <- r(x$indirect)
  tabs[["Total indirect effect"]] <- r(x$total_indirect)
  tabs[["Pairwise contrasts of indirect effects"]] <- r(x$contrasts)
  tabs[["Pairwise contrasts between conditional indirect effects"]] <- r(x$conditional_contrasts)
  tabs[["Standardized indirect effects"]] <- r(x$standardized_indirect)
  tabs[["Index of moderated mediation"]] <- r(x$index)
  tabs[["Conditional index of moderated mediation"]] <- r(x$conditional_index)
  tabs[["Data for visualizing interactions"]] <- r(x$plot_data[setdiff(names(x$plot_data), "focal_num")])
  Filter(function(d) !is.null(d) && nrow(d) > 0, tabs)
}

# Regression assumption checks for each equation of a PROCESS model
proc_assumptions <- function(fits, realname, case_id, alpha = 0.05) {
  tests <- list(); vif <- list(); infl <- list(); diag <- list()
  verdict <- function(p, ok, bad) if (is.na(p)) "" else if (p < alpha) bad else ok
  for (o in names(fits)) {
    f <- fits[[o]]; X <- f$X; e <- f$e; n <- f$n; k <- f$k; h <- f$h
    on <- realname(o); fitted <- as.numeric(X %*% f$b)
    # normality of residuals
    sw <- if (n >= 3 && n <= 5000) stats::shapiro.test(e) else NULL
    z <- (e - mean(e)) / sqrt(mean((e - mean(e))^2))
    sk <- mean(z^3); ku <- mean(z^4) - 3
    jb <- n / 6 * (sk^2 + ku^2 / 4); pjb <- stats::pchisq(jb, 2, lower.tail = FALSE)
    # homoscedasticity: Breusch-Pagan (Koenker, studentized) on the predictors
    u <- e^2
    bp_r2 <- if (k > 1) { q <- qr(X); 1 - sum(qr.resid(q, u)^2) / sum((u - mean(u))^2) } else 0
    bp <- n * bp_r2; pbp <- stats::pchisq(bp, k - 1, lower.tail = FALSE)
    # linearity / specification: Ramsey RESET with squared and cubed fitted values
    Xr <- cbind(X, fitted^2, fitted^3); qr2 <- qr(Xr)
    reset <- if (qr2$rank == ncol(Xr)) {
      rss1 <- sum(e^2); rss2 <- sum(qr.resid(qr2, X %*% f$b + e)^2)
      Fv <- ((rss1 - rss2) / 2) / (rss2 / (n - k - 2)); c(Fv, stats::pf(Fv, 2, n - k - 2, lower.tail = FALSE))
    } else c(NA, NA)
    # independence: Durbin-Watson (in data order)
    dw <- sum(diff(e)^2) / sum(e^2)
    # influence: Cook's distance and studentized deleted residuals
    s2i <- ((n - k) * f$mse - e^2 / (1 - h)) / (n - k - 1)
    rstud <- e / sqrt(s2i * (1 - h))
    cook <- e^2 / (k * f$mse) * h / (1 - h)^2
    cut <- 4 / n
    row <- function(a, t, st, df, p, res) data.frame(outcome = on, assumption = a, test = t, statistic = st, df = df, p = p, result = res, stringsAsFactors = FALSE)
    tests[[length(tests) + 1]] <- rbind(
      row("Normal residuals", "Shapiro-Wilk W", if (is.null(sw)) NA else unname(sw$statistic), "", if (is.null(sw)) NA else sw$p.value,
          if (is.null(sw)) "Not computed (n > 5000)" else verdict(sw$p.value, "No evidence against normality", "Residuals depart from normality; bootstrap intervals for indirect effects do not assume it")),
      row("Normal residuals", "Jarque-Bera (skewness, excess kurtosis)", jb, "2", pjb,
          sprintf("Skewness %.2f, excess kurtosis %.2f", sk, ku)),
      row("Constant variance", "Breusch-Pagan (Koenker)", bp, as.character(k - 1), pbp,
          verdict(pbp, "No evidence of heteroscedasticity", "Heteroscedasticity: use HC3 or HC4 standard errors (Options)")),
      row("Linearity / specification", "Ramsey RESET (fitted^2, fitted^3)", reset[1], sprintf("2, %d", n - k - 2), reset[2],
          verdict(reset[2], "No evidence of misspecification", "Possible non-linearity or omitted terms")),
      row("Independent errors", "Durbin-Watson", dw, "", NA,
          if (dw < 1.5 || dw > 2.5) "Outside 1.5-2.5: residuals may be autocorrelated (matters only if the case order means something)" else "Within 1.5-2.5"),
      row("Influential cases", "Cook's distance > 4/n", sum(cook > cut), "", NA,
          sprintf("%d cases (%.1f%%); largest D = %.3f", sum(cook > cut), 100 * mean(cook > cut), max(cook))),
      row("Outliers", "|studentized deleted residual| > 3", sum(abs(rstud) > 3), "", NA,
          sprintf("%d cases", sum(abs(rstud) > 3))))
    # collinearity
    P <- X[, -1, drop = FALSE]
    if (ncol(P) > 1) vif[[length(vif) + 1]] <- data.frame(outcome = on, term = realname(colnames(P)), VIF = vapply(seq_len(ncol(P)), function(j) {
      y <- P[, j]; q <- qr(cbind(1, P[, -j, drop = FALSE])); r2 <- 1 - sum(qr.resid(q, y)^2) / sum((y - mean(y))^2); 1 / (1 - r2) }, 0),
      stringsAsFactors = FALSE)
    top <- order(cook, decreasing = TRUE)[seq_len(min(5, n))]
    infl[[length(infl) + 1]] <- data.frame(outcome = on, case = case_id[top], cooks_d = cook[top], studentized_residual = rstud[top],
                                           leverage = h[top], stringsAsFactors = FALSE)
    diag[[length(diag) + 1]] <- list(outcome = on, fitted = fitted, resid = e, rstud = rstud, cook = cook, h = h, case = case_id, k = k)
  }
  b <- function(l) if (length(l)) { d <- do.call(rbind, l); rownames(d) <- NULL; d }
  v <- b(vif); if (!is.null(v)) { v$tolerance <- 1 / v$VIF; v$note <- ifelse(grepl(" x ", v$term), "product term", ifelse(v$VIF > 10, "high", ifelse(v$VIF > 5, "moderate", ""))) }
  list(tests = b(tests), vif = v, influential = b(infl), diag = diag)
}

#' PROCESS models by number (Hayes)
#'
#' The models of Hayes' PROCESS macro that `pl_process_model()` estimates,
#' with the links each moderator acts on. `xm`, `my` and `xy` give the
#' moderators of X -> M, M -> Y and X -> Y: "W", "W+Z" (two moderators,
#' each in a two-way interaction) or "W*Z" (a three-way interaction with
#' all lower-order terms). `mediators` is "none", "parallel" (any number)
#' or "serial" (2 to 6).
pl_process_models <- function() {
  m <- function(model, mediators, xm = "", my = "", xy = "", label)
    data.frame(model = model, mediators = mediators, xm = xm, my = my, xy = xy, description = label, stringsAsFactors = FALSE)
  rbind(
    m(1, "none", xy = "W", label = "Moderation: W moderates X -> Y"),
    m(2, "none", xy = "W+Z", label = "Additive moderation: W and Z moderate X -> Y"),
    m(3, "none", xy = "W*Z", label = "Moderated moderation: three-way X x W x Z"),
    m(4, "parallel", label = "Simple or parallel mediation"),
    m(5, "parallel", xy = "W", label = "Mediation with W moderating the direct effect"),
    m(6, "serial", label = "Serial mediation"),
    m(7, "parallel", xm = "W", label = "Moderated mediation: W moderates X -> M (first stage)"),
    m(8, "parallel", xm = "W", xy = "W", label = "W moderates X -> M and the direct effect"),
    m(9, "parallel", xm = "W+Z", label = "W and Z moderate X -> M"),
    m(10, "parallel", xm = "W+Z", xy = "W+Z", label = "W and Z moderate X -> M and the direct effect"),
    m(11, "parallel", xm = "W*Z", label = "Moderated moderated mediation: X x W x Z on X -> M"),
    m(12, "parallel", xm = "W*Z", xy = "W*Z", label = "X x W x Z on X -> M and the direct effect"),
    m(14, "parallel", my = "W", label = "Moderated mediation: W moderates M -> Y (second stage)"),
    m(15, "parallel", my = "W", xy = "W", label = "W moderates M -> Y and the direct effect"),
    m(16, "parallel", my = "W+Z", label = "W and Z moderate M -> Y"),
    m(17, "parallel", my = "W+Z", xy = "W+Z", label = "W and Z moderate M -> Y and the direct effect"),
    m(18, "parallel", my = "W*Z", label = "M x W x Z on M -> Y"),
    m(19, "parallel", my = "W*Z", xy = "W*Z", label = "M x W x Z on M -> Y and X x W x Z on the direct effect"),
    m(21, "parallel", xm = "W", my = "Z", label = "W moderates X -> M, Z moderates M -> Y"),
    m(58, "parallel", xm = "W", my = "W", label = "W moderates X -> M and M -> Y"),
    m(59, "parallel", xm = "W", my = "W", xy = "W", label = "W moderates X -> M, M -> Y and the direct effect"))
}

# moderator code -> list(vars, three)
proc_mod <- function(code) {
  if (!nzchar(code)) return(list(vars = character(), three = FALSE))
  if (code == "W*Z") return(list(vars = c("W", "Z"), three = TRUE))
  list(vars = strsplit(code, "+", fixed = TRUE)[[1]], three = FALSE)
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
  list(b = b, V = V, e = e, n = n, k = k, df = n - k, r2 = r2, mse = sum(e^2) / (n - k), X = Xi)
}

#' Conditional process analysis by PROCESS model number (Hayes)
#'
#' Estimates a numbered PROCESS model on observed variables by OLS, as
#' Hayes' PROCESS macro does: one regression per mediator and one for Y,
#' with the products the model implies and the covariates. Reports, for
#' each equation, the coefficients with classic or HC0-HC4 standard errors,
#' the model summary (R, R2, MSE, F) and tests of the highest-order
#' interactions (R2 change); the conditional effects of each moderated
#' link at the moderator values (16th, 50th and 84th percentiles, mean and
#' +/- 1 SD, or values given; the two values of a dichotomous moderator)
#' with the Johnson-Neyman regions of significance for links with one
#' moderator; the (conditional) direct effect; the (conditional) indirect
#' effects through each mediator (and each serial chain), the total
#' indirect effect, pairwise contrasts and standardised indirect effects for
#' unmoderated models, and the index of moderated mediation (partial
#' indices for two additive moderators, the index of moderated moderated
#' mediation for three-way models), all with percentile or bias-corrected
#' bootstrap confidence intervals; the total effect of X (models 4 and 6);
#' and the values to plot each interaction.
#'
#' @param data a data frame with the variables (names in `x`, `y`, `m`,
#'   `w`, `z`, `cov`).
#' @param center "none", "all" (mean-centre the variables that form
#'   products, PROCESS `center = 1`) or "continuous" (only the continuous
#'   ones, `center = 2`).
#' @param cov_in covariates in every equation ("all"), only the mediator
#'   equations ("m") or only the Y equation ("y").
pl_process_model <- function(data, model, x, y, m = NULL, w = NULL, z = NULL, cov = NULL,
                             cov_in = c("all", "m", "y"), center = c("none", "all", "continuous"),
                             probe = c("percentiles", "sd", "values"), w_values = NULL, z_values = NULL,
                             se_type = c("classic", "HC0", "HC1", "HC2", "HC3", "HC4"),
                             nboot = 5000L, boot_ci = c("percentile", "bc"), alpha = 0.05, seed = 123L,
                             jn = TRUE, contrast = TRUE, total = TRUE, missing_value = NA, progress = NULL) {
  cov_in <- match.arg(cov_in); center <- match.arg(center); probe <- match.arg(probe)
  se_type <- match.arg(se_type); boot_ci <- match.arg(boot_ci)
  mt <- pl_process_models()
  if (!model %in% mt$model) stop("PROCESS model ", model, " is not available. Available: ", paste(mt$model, collapse = ", "), ".")
  def <- mt[mt$model == model, ]
  mods <- list(xm = proc_mod(def$xm), my = proc_mod(def$my), xy = proc_mod(def$xy))
  need <- unique(unlist(lapply(mods, `[[`, "vars")))
  if (def$mediators == "none" && length(m)) stop("Model ", model, " has no mediators.")
  if (def$mediators != "none" && !length(m)) stop("Model ", model, " needs at least one mediator.")
  if (def$mediators == "serial" && !length(m) %in% 2:6) stop("Model 6 needs 2 to 6 mediators.")
  if (def$mediators == "parallel" && length(m) > 10) stop("At most 10 mediators.")
  if ("W" %in% need && !length(w)) stop("Model ", model, " needs a moderator W.")
  if ("Z" %in% need && !length(z)) stop("Model ", model, " needs a moderator Z.")
  if (!"W" %in% need) w <- NULL
  if (!"Z" %in% need) z <- NULL
  roles <- c(X = x, Y = y, stats::setNames(m, if (length(m)) paste0("M", seq_along(m))), W = w, Z = z,
             stats::setNames(cov, if (length(cov)) paste0("C", seq_along(cov))))
  if (anyDuplicated(roles)) stop("Each variable can have only one role: ", paste(unique(roles[duplicated(roles)]), collapse = ", "))
  miss <- setdiff(roles, names(data))
  if (length(miss)) stop("Not in the data: ", paste(miss, collapse = ", "))
  D <- as.data.frame(data)[unname(roles)]
  for (j in seq_along(D)) {
    if (!is.numeric(D[[j]])) stop(names(D)[j], " is not numeric.")
    if (!is.na(missing_value)) D[[j]][!is.na(D[[j]]) & D[[j]] == missing_value] <- NA
  }
  names(D) <- names(roles)
  n_all <- nrow(D)
  D <- D[stats::complete.cases(D), , drop = FALSE]; rownames(D) <- NULL
  if (nrow(D) < 10) stop("Too few complete cases (", nrow(D), ").")
  Ms <- if (length(m)) paste0("M", seq_along(m)) else character()
  Cs <- if (length(cov)) paste0("C", seq_along(cov)) else character()
  dich <- function(v) length(unique(v)) == 2
  # variables that form products
  prodvars <- unique(c(need, if (length(mods$xm$vars) || length(mods$xy$vars)) "X", if (length(mods$my$vars)) Ms))
  centered <- character()
  if (center != "none") for (v in prodvars)
    if (center == "all" || !dich(D[[v]])) { D[[v]] <- D[[v]] - mean(D[[v]]); centered <- c(centered, v) }
  realname <- function(v) vapply(v, function(s) {
    tk <- strsplit(s, ":", fixed = TRUE)[[1]]
    paste(ifelse(tk %in% names(roles), roles[tk], tk), collapse = " x ")
  }, "", USE.NAMES = FALSE)
  # terms of a link a -> b moderated by mod
  link_terms <- function(a, mod) {
    if (!length(mod$vars)) return(a)
    if (mod$three) return(c(a, paste0(a, ":W"), paste0(a, ":Z"), paste0(a, ":W:Z")))
    c(a, paste0(a, ":", mod$vars))
  }
  mod_terms <- function(mod) if (mod$three) c("W", "Z", "W:Z") else mod$vars
  # equations: outcome -> ordered terms
  eqs <- list()
  for (i in seq_along(Ms)) {
    pre <- if (def$mediators == "serial" && i > 1) Ms[seq_len(i - 1)] else character()
    tt <- c(link_terms("X", mods$xm), pre, mod_terms(mods$xm))
    eqs[[Ms[i]]] <- unique(c(tt[!grepl(":", tt)], tt[grepl(":", tt)], if (cov_in != "y") Cs))
  }
  ty <- c(link_terms("X", mods$xy), unlist(lapply(Ms, function(mi) link_terms(mi, mods$my))),
          mod_terms(mods$xy), mod_terms(mods$my))
  eqs[["Y"]] <- unique(c(ty[!grepl(":", ty)], ty[grepl(":", ty)], if (cov_in != "m" || !length(Ms)) Cs))
  term_value <- function(Dd, t) { p <- strsplit(t, ":", fixed = TRUE)[[1]]; v <- Dd[[p[1]]]; for (q in p[-1]) v <- v * Dd[[q]]; v }
  design <- function(Dd, terms) { M <- vapply(terms, function(t) term_value(Dd, t), numeric(nrow(Dd))); matrix(M, nrow(Dd), dimnames = list(NULL, terms)) }
  fit_all <- function(Dd) lapply(stats::setNames(names(eqs), names(eqs)), function(o) {
    yv <- Dd[[o]]; attr(yv, "name") <- realname(o); proc_ols(yv, design(Dd, eqs[[o]]), se_type) })
  fits <- fit_all(D)
  # links and their effect: theta = b_a + sum b_{a:v} v (+ b_{a:W:Z} W Z)
  links <- list()
  for (mi in Ms) {
    links[[paste0("X>", mi)]] <- list(from = "X", to = mi, mod = mods$xm)
    if (def$mediators == "serial") for (mj in Ms[seq_len(match(mi, Ms) - 1)])
      links[[paste0(mj, ">", mi)]] <- list(from = mj, to = mi, mod = proc_mod(""))
    links[[paste0(mi, ">Y")]] <- list(from = mi, to = "Y", mod = mods$my)
  }
  links[["X>Y"]] <- list(from = "X", to = "Y", mod = mods$xy)
  grad <- function(l, wv) {
    tt <- link_terms(l$from, l$mod)
    g <- stats::setNames(rep(1, length(tt)), tt)
    for (t in tt[-1]) { p <- strsplit(t, ":", fixed = TRUE)[[1]][-1]; g[[t]] <- prod(unlist(wv[p])) }
    g
  }
  theta <- function(B, l, wv) { g <- grad(l, wv); sum(B[[l$to]][names(g)] * g) }
  # moderator probe values
  pv <- function(v, given) {
    x <- D[[v]]
    if (dich(x)) return(sort(unique(x)))
    if (probe == "values") { if (!length(given)) stop("Give the values to probe ", realname(v), "."); return(as.numeric(given)) }
    if (probe == "sd") c(mean(x) - stats::sd(x), mean(x), mean(x) + stats::sd(x))
    else unname(stats::quantile(x, c(0.16, 0.5, 0.84), type = 6))
  }
  probes <- list(W = if (length(w)) pv("W", w_values), Z = if (length(z)) pv("Z", z_values))
  grid_for <- function(vars) {
    if (!length(vars)) return(data.frame(row.names = 1))
    expand.grid(probes[vars], KEEP.OUT.ATTRS = FALSE)
  }
  crit <- function(df) stats::qt(1 - alpha / 2, df)
  # ---- equations, model summaries, interaction tests
  eq_tab <- do.call(rbind, lapply(names(fits), function(o) {
    f <- fits[[o]]; se <- sqrt(diag(f$V)); tv <- f$b / se
    data.frame(outcome = realname(o), term = realname(names(f$b)), coef = unname(f$b), se = unname(se), t = unname(tv),
               p = unname(2 * stats::pt(-abs(tv), f$df)), LLCI = unname(f$b - crit(f$df) * se),
               ULCI = unname(f$b + crit(f$df) * se), row.names = NULL, stringsAsFactors = FALSE)
  }))
  wald_F <- function(f, terms) {
    b <- f$b[terms]; V <- f$V[terms, terms, drop = FALSE]
    as.numeric(t(b) %*% solve(V, b)) / length(terms)
  }
  summ <- do.call(rbind, lapply(names(fits), function(o) {
    f <- fits[[o]]; tt <- names(f$b)[-1]; Fv <- wald_F(f, tt)
    data.frame(outcome = realname(o), R = sqrt(f$r2), R2 = f$r2, MSE = f$mse, F = Fv, df1 = length(tt), df2 = f$df,
               p = stats::pf(Fv, length(tt), f$df, lower.tail = FALSE), n = f$n, stringsAsFactors = FALSE)
  }))
  itests <- list()
  for (o in names(fits)) {
    f <- fits[[o]]; tt <- names(f$b)
    hi <- tt[grepl(":", tt)]
    if (any(grepl(":W:Z", hi))) hi <- hi[grepl(":W:Z", hi)]
    sets <- c(as.list(hi), if (length(hi) > 1) list(hi))
    for (s in sets) {
      keep <- setdiff(tt[-1], s)
      r2r <- if (length(keep)) proc_ols(D[[o]], design(D, keep), "classic")$r2 else 0
      Fv <- wald_F(f, s)
      itests[[length(itests) + 1]] <- data.frame(outcome = realname(o), term = if (length(s) > 1) "All interactions" else realname(s),
        R2_change = f$r2 - r2r, F = Fv, df1 = length(s), df2 = f$df, p = stats::pf(Fv, length(s), f$df, lower.tail = FALSE),
        stringsAsFactors = FALSE)
    }
  }
  itests <- if (length(itests)) do.call(rbind, itests)
  # ---- conditional effects of focal predictors, Johnson-Neyman, plot data
  B0 <- lapply(fits, `[[`, "b")
  cond <- list(); jn_tab <- list(); jn_pts <- list(); plots <- list()
  for (ln in names(links)) {
    l <- links[[ln]]; if (!length(l$mod$vars)) next
    f <- fits[[l$to]]; G <- grid_for(l$mod$vars)
    for (g in seq_len(nrow(G))) {
      wv <- as.list(G[g, , drop = FALSE]); gr <- grad(l, wv)
      est <- sum(f$b[names(gr)] * gr); se <- sqrt(as.numeric(t(gr) %*% f$V[names(gr), names(gr)] %*% gr))
      cond[[length(cond) + 1]] <- data.frame(effect_of = realname(l$from), on = realname(l$to),
        moderators = paste(sprintf("%s = %.3f", realname(names(wv)), unlist(wv)), collapse = ", "),
        effect = est, se = se, t = est / se, p = 2 * stats::pt(-abs(est / se), f$df),
        LLCI = est - crit(f$df) * se, ULCI = est + crit(f$df) * se, stringsAsFactors = FALSE)
    }
    # Johnson-Neyman: one continuous moderator
    if (jn && length(l$mod$vars) == 1 && !l$mod$three && !dich(D[[l$mod$vars]])) {
      mv <- l$mod$vars; a <- l$from; ia <- paste0(a, ":", mv)
      b1 <- f$b[[a]]; b3 <- f$b[[ia]]; v11 <- f$V[a, a]; v33 <- f$V[ia, ia]; v13 <- f$V[a, ia]; tc <- crit(f$df)
      A <- b3^2 - tc^2 * v33; Bq <- 2 * (b1 * b3 - tc^2 * v13); Cq <- b1^2 - tc^2 * v11
      disc <- Bq^2 - 4 * A * Cq
      rng <- range(D[[mv]])
      roots <- if (disc >= 0 && A != 0) sort((-Bq + c(-1, 1) * sqrt(disc)) / (2 * A)) else numeric()
      roots <- roots[roots >= rng[1] & roots <= rng[2]]
      for (r in roots) jn_pts[[length(jn_pts) + 1]] <- data.frame(effect_of = realname(a), on = realname(l$to), moderator = realname(mv),
        value = r, pct_below = 100 * mean(D[[mv]] < r), pct_above = 100 * mean(D[[mv]] > r), stringsAsFactors = FALSE)
      vals <- sort(unique(c(seq(rng[1], rng[2], length.out = 21), roots)))
      est <- b1 + b3 * vals; se <- sqrt(v11 + 2 * vals * v13 + vals^2 * v33)
      jn_tab[[length(jn_tab) + 1]] <- data.frame(effect_of = realname(a), on = realname(l$to), moderator = realname(mv), value = vals,
        effect = est, se = se, t = est / se, p = 2 * stats::pt(-abs(est / se), f$df), LLCI = est - tc * se, ULCI = est + tc * se,
        stringsAsFactors = FALSE)
    }
    # plot data: predicted outcome at focal x moderator values, other terms at their means
    xf <- D[[l$from]]
    fv <- if (dich(xf)) sort(unique(xf)) else if (probe == "sd") mean(xf) + c(-1, 0, 1) * stats::sd(xf)
          else unname(stats::quantile(xf, c(0.16, 0.5, 0.84), type = 6))
    P <- merge(stats::setNames(data.frame(fv), l$from), G, by = NULL)
    base <- as.list(colMeans(D))
    pred <- vapply(seq_len(nrow(P)), function(i) {
      vv <- base; for (k in names(P)) vv[[k]] <- P[[k]][i]
      tt <- names(f$b)[-1]
      f$b[[1]] + sum(vapply(tt, function(t) f$b[[t]] * prod(unlist(vv[strsplit(t, ":", fixed = TRUE)[[1]]])), 0))
    }, 0)
    mcols <- setdiff(names(P), l$from)
    plots[[length(plots) + 1]] <- data.frame(outcome = realname(l$to), focal = realname(l$from), focal_value = P[[l$from]],
      moderators = vapply(seq_len(nrow(P)), function(i) paste(sprintf("%s = %.3f", realname(mcols), unlist(P[i, mcols])), collapse = ", "), ""),
      predicted = pred, stringsAsFactors = FALSE)
  }
  bind <- function(x) if (length(x)) { d <- do.call(rbind, x); rownames(d) <- NULL; d }
  # ---- direct effect (normal theory, as PROCESS)
  ly <- links[["X>Y"]]; fy <- fits[["Y"]]; Gd <- grid_for(ly$mod$vars)
  direct <- bind(lapply(seq_len(nrow(Gd)), function(g) {
    wv <- if (length(ly$mod$vars)) as.list(Gd[g, , drop = FALSE]) else list()
    gr <- grad(ly, wv); est <- sum(fy$b[names(gr)] * gr); se <- sqrt(as.numeric(t(gr) %*% fy$V[names(gr), names(gr)] %*% gr))
    data.frame(moderators = if (length(wv)) paste(sprintf("%s = %.3f", realname(names(wv)), unlist(wv)), collapse = ", ") else "",
               effect = est, se = se, t = est / se, p = 2 * stats::pt(-abs(est / se), fy$df),
               LLCI = est - crit(fy$df) * se, ULCI = est + crit(fy$df) * se, stringsAsFactors = FALSE)
  }))
  # ---- indirect effects with bootstrap
  chains <- list()
  if (length(Ms)) {
    if (def$mediators == "serial") {
      for (k in seq_along(Ms)) for (s in utils::combn(Ms, k, simplify = FALSE)) chains[[length(chains) + 1]] <- c("X", s, "Y")
    } else for (mi in Ms) chains[[length(chains) + 1]] <- c("X", mi, "Y")
  }
  chain_links <- function(ch) lapply(seq_len(length(ch) - 1), function(i) links[[paste0(ch[i], ">", ch[i + 1])]])
  chain_mods <- function(ch) unique(unlist(lapply(chain_links(ch), function(l) l$mod$vars)))
  ind_rows <- list()
  for (ch in chains) {
    G <- grid_for(chain_mods(ch))
    for (g in seq_len(nrow(G))) ind_rows[[length(ind_rows) + 1]] <- list(chain = ch, w = if (length(chain_mods(ch))) as.list(G[g, , drop = FALSE]) else list())
  }
  moderated <- any(vapply(chains, function(ch) length(chain_mods(ch)) > 0, TRUE))
  # indices of moderated mediation (structural: the moderator enters one link of the chain)
  idx_def <- list()
  for (ch in chains) {
    ls <- chain_links(ch); per <- lapply(ls, function(l) l$mod)
    on <- which(vapply(per, function(md) length(md$vars) > 0, TRUE))
    if (length(on) != 1) next
    md <- per[[on]]
    if (md$three) idx_def[[length(idx_def) + 1]] <- list(chain = ch, type = "Index of moderated moderated mediation", vars = c("W", "Z"))
    else for (v in md$vars) idx_def[[length(idx_def) + 1]] <- list(chain = ch,
      type = if (length(md$vars) > 1) "Partial index of moderated mediation" else "Index of moderated mediation", vars = v)
  }
  # conditional indices for three-way models: index for W at each value of Z
  cidx_def <- list()
  for (d in idx_def) if (length(d$vars) == 2) for (zv in probes$Z) cidx_def[[length(cidx_def) + 1]] <- list(chain = d$chain, z = zv)
  sdX <- stats::sd(D$X); sdY <- stats::sd(D$Y)
  stat_fun <- function(B) {
    ind <- vapply(ind_rows, function(r) {
      wv <- r$w; for (v in c("W", "Z")) if (is.null(wv[[v]])) wv[[v]] <- 0
      prod(vapply(chain_links(r$chain), function(l) theta(B, l, wv), 0))
    }, 0)
    fch <- function(ch, wv) prod(vapply(chain_links(ch), function(l) theta(B, l, wv), 0))
    idx <- vapply(idx_def, function(d) {
      if (length(d$vars) == 2) fch(d$chain, list(W = 1, Z = 1)) - fch(d$chain, list(W = 1, Z = 0)) -
        fch(d$chain, list(W = 0, Z = 1)) + fch(d$chain, list(W = 0, Z = 0))
      else { w1 <- list(W = 0, Z = 0); w0 <- w1; w1[[d$vars]] <- 1; fch(d$chain, w1) - fch(d$chain, w0) }
    }, 0)
    cidx <- vapply(cidx_def, function(d) fch(d$chain, list(W = 1, Z = d$z)) - fch(d$chain, list(W = 0, Z = d$z)), 0)
    list(ind = ind, idx = idx, cidx = cidx)
  }
  s0 <- stat_fun(B0)
  nb <- if (length(chains)) nboot else 0L
  BI <- matrix(NA_real_, nb, length(ind_rows)); BX <- matrix(NA_real_, nb, length(idx_def)); BC <- matrix(NA_real_, nb, length(cidx_def))
  BSD <- matrix(NA_real_, nb, 2)
  if (nb > 0) {
    if (!is.null(seed)) set.seed(seed)
    n <- nrow(D)
    for (b in seq_len(nb)) {
      Db <- D[sample.int(n, n, replace = TRUE), , drop = FALSE]
      s <- tryCatch({
        Bb <- lapply(stats::setNames(names(eqs), names(eqs)), function(o) {
          Xi <- cbind(constant = 1, design(Db, eqs[[o]])); stats::setNames(qr.coef(qr(Xi), Db[[o]]), colnames(Xi)) })
        stat_fun(Bb)
      }, error = function(e) NULL)
      if (!is.null(s) && all(is.finite(s$ind))) { BI[b, ] <- s$ind; BX[b, ] <- s$idx; BC[b, ] <- s$cidx; BSD[b, ] <- c(stats::sd(Db$X), stats::sd(Db$Y)) }
      if (!is.null(progress) && b %% 250 == 0) progress(b / nb)
    }
  }
  bci <- function(bv, est) {
    bv <- bv[is.finite(bv)]
    if (!length(bv)) return(c(NA_real_, NA_real_, NA_real_))
    ps <- c(alpha / 2, 1 - alpha / 2)
    if (boot_ci == "bc") {
      z0 <- stats::qnorm(mean(bv < est)); ps <- stats::pnorm(2 * z0 + stats::qnorm(ps))
    }
    c(stats::sd(bv), unname(stats::quantile(bv, ps, type = 6)))
  }
  btab <- function(Bm, est, lab) bind(lapply(seq_along(est), function(j) {
    ci <- if (nb > 0) bci(Bm[, j], est[j]) else rep(NA_real_, 3)
    cbind(lab[[j]], data.frame(effect = est[j], boot_se = ci[1], boot_LLCI = ci[2], boot_ULCI = ci[3]))
  }))
  chain_name <- function(ch) paste(realname(ch), collapse = " -> ")
  indirect <- if (length(ind_rows)) btab(BI, s0$ind, lapply(ind_rows, function(r) data.frame(path = chain_name(r$chain),
    moderators = if (length(r$w)) paste(sprintf("%s = %.3f", realname(names(r$w)), unlist(r$w)), collapse = ", ") else "",
    stringsAsFactors = FALSE)))
  index <- if (length(idx_def)) btab(BX, s0$idx, lapply(idx_def, function(d) data.frame(path = chain_name(d$chain), type = d$type,
    moderator = paste(realname(d$vars), collapse = " x "), stringsAsFactors = FALSE)))
  cindex <- if (length(cidx_def)) btab(BC, s0$cidx, lapply(cidx_def, function(d) data.frame(path = chain_name(d$chain),
    moderator = realname("W"), at = sprintf("%s = %.3f", realname("Z"), d$z), stringsAsFactors = FALSE)))
  total_ind <- NULL; contrasts <- NULL; std_ind <- NULL
  if (length(chains) && !moderated) {
    tot0 <- sum(s0$ind); tb <- rowSums(BI)
    total_ind <- btab(matrix(tb), tot0, list(data.frame(path = "Total indirect", stringsAsFactors = FALSE)))
    if (contrast && length(chains) > 1) {
      pr <- utils::combn(seq_along(chains), 2)
      contrasts <- btab(BI[, pr[1, ], drop = FALSE] - BI[, pr[2, ], drop = FALSE],
        s0$ind[pr[1, ]] - s0$ind[pr[2, ]],
        lapply(seq_len(ncol(pr)), function(j) data.frame(contrast = sprintf("(%s) minus (%s)", chain_name(chains[[pr[1, j]]]),
                                                                            chain_name(chains[[pr[2, j]]])), stringsAsFactors = FALSE)))
    }
    if (dich(D$X)) {
      ps0 <- c(s0$ind, tot0) / sdY
      pB <- cbind(BI, tb) / BSD[, 2]
      std_ind <- btab(pB, ps0, lapply(c(vapply(chains, chain_name, ""), "Total indirect"),
                                      function(p) data.frame(path = p, standardization = "partially (by SD of Y)", stringsAsFactors = FALSE)))
    } else {
      cs0 <- c(s0$ind, tot0) * sdX / sdY
      cB <- cbind(BI, tb) * BSD[, 1] / BSD[, 2]
      std_ind <- btab(cB, cs0, lapply(c(vapply(chains, chain_name, ""), "Total indirect"),
                                      function(p) data.frame(path = p, standardization = "completely", stringsAsFactors = FALSE)))
    }
  }
  # ---- total effect of X (unmoderated mediation models)
  total_eff <- NULL
  if (total && length(Ms) && !moderated && !length(mods$xy$vars)) {
    tt <- c("X", if (cov_in != "m") Cs)
    f <- proc_ols(D$Y, design(D, tt), se_type); se <- sqrt(f$V["X", "X"]); est <- f$b[["X"]]
    total_eff <- data.frame(effect = est, se = se, t = est / se, p = 2 * stats::pt(-abs(est / se), f$df),
                            LLCI = est - crit(f$df) * se, ULCI = est + crit(f$df) * se,
                            c_ps = est / sdY, c_cs = est * sdX / sdY)
  }
  structure(list(model = model, description = def$description, roles = roles, n = nrow(D), n_dropped = n_all - nrow(D),
                 centered = realname(centered), probes = lapply(probes, function(p) p), equations = eq_tab, summary = summ,
                 interaction_tests = itests, conditional = bind(cond), jn_points = bind(jn_pts), jn_table = bind(jn_tab),
                 direct = direct, indirect = indirect, total_indirect = total_ind, contrasts = contrasts,
                 standardized_indirect = std_ind, index = index, conditional_index = cindex, total = total_eff,
                 plot_data = bind(plots), se_type = se_type, nboot = nb, boot_ci = boot_ci, alpha = alpha, seed = seed,
                 center = center, probe = probe, cov_in = cov_in),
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
  rl <- c(X = "X (focal predictor)", Y = "Y (outcome)", W = "W (moderator)", Z = "Z (moderator)")
  rn <- vapply(names(roles), function(k) if (k %in% names(rl)) rl[[k]] else if (startsWith(k, "M")) paste0(k, " (mediator)") else paste0("Covariate ", sub("C", "", k)), "")
  ci <- if (x$boot_ci == "bc") "bias-corrected" else "percentile"
  tabs <- list()
  tabs[["Model"]] <- rbind(data.frame(item = rn, value = unname(roles)),
    data.frame(item = c("PROCESS model", "Description", "Sample size", "Cases dropped (missing values)", "Mean-centred variables",
                        "Standard errors", "Bootstrap samples", "Bootstrap intervals", "Confidence level"),
               value = c(x$model, x$description, x$n, x$n_dropped, if (length(x$centered)) paste(x$centered, collapse = ", ") else "none",
                         x$se_type, x$nboot, ci, sprintf("%g%%", 100 * (1 - x$alpha)))))
  tabs[["Model summaries"]] <- r(x$summary)
  for (o in unique(x$equations$outcome)) tabs[[paste0("Outcome: ", o)]] <- r(x$equations[x$equations$outcome == o, -1])
  tabs[["Tests of highest-order interactions"]] <- r(x$interaction_tests)
  tabs[["Conditional effects of the focal predictor"]] <- r(x$conditional)
  tabs[["Johnson-Neyman significance region"]] <- r(x$jn_points)
  tabs[["Johnson-Neyman table"]] <- r(x$jn_table)
  tabs[["Total effect of X on Y"]] <- r(x$total)
  tabs[[if (!is.null(x$direct) && any(nzchar(x$direct$moderators))) "Conditional direct effect of X on Y" else "Direct effect of X on Y"]] <- r(x$direct)
  tabs[["Indirect effects of X on Y"]] <- r(x$indirect)
  tabs[["Total indirect effect"]] <- r(x$total_indirect)
  tabs[["Pairwise contrasts of indirect effects"]] <- r(x$contrasts)
  tabs[["Standardized indirect effects"]] <- r(x$standardized_indirect)
  tabs[["Index of moderated mediation"]] <- r(x$index)
  tabs[["Conditional index of moderated mediation"]] <- r(x$conditional_index)
  tabs[["Data for visualizing interactions"]] <- r(x$plot_data)
  Filter(function(d) !is.null(d) && nrow(d) > 0, tabs)
}

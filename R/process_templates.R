# Equation templates of Hayes' PROCESS models 1-76: the terms of each
# mediator equation (`m`, with X and the moderators) and of the Y equation
# (`y`; "M" stands for each mediator in turn). Letters follow PROCESS 4/5:
# moderators W and Z (V and Q are the third and fourth moderators of the
# models retired in PROCESS 3). Transcribed from Hayes' model definitions as
# encoded in pyprocessmacro (MIT licence).
proc_templates <- list(
  "1" = list(m = character(), y = c("X", "W", "X*W")),
  "2" = list(m = character(), y = c("X", "W", "Z", "X*W", "X*Z")),
  "3" = list(m = character(), y = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z")),
  "4" = list(m = c("X"), y = c("X", "M")),
  "5" = list(m = c("X"), y = c("X", "M", "W", "X*W")),
  "6" = list(m = c("X"), y = c("X", "M")),
  "7" = list(m = c("X", "W", "X*W"), y = c("X", "M")),
  "8" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "X*W")),
  "9" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M")),
  "10" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "X*W", "X*Z")),
  "11" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M")),
  "12" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z")),
  "13" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "X*W")),
  "14" = list(m = c("X"), y = c("X", "M", "W", "M*W")),
  "15" = list(m = c("X"), y = c("X", "M", "W", "X*W", "M*W")),
  "16" = list(m = c("X"), y = c("X", "M", "W", "Z", "M*W", "M*Z")),
  "17" = list(m = c("X"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W", "M*Z")),
  "18" = list(m = c("X"), y = c("X", "M", "W", "Z", "M*W", "M*Z", "W*Z", "M*W*Z")),
  "19" = list(m = c("X"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W", "M*Z", "W*Z", "X*W*Z", "M*W*Z")),
  "20" = list(m = c("X"), y = c("X", "M", "W", "Z", "X*W", "M*W", "M*Z", "W*Z", "M*W*Z")),
  "21" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "M*Z")),
  "22" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "X*W", "M*Z")),
  "23" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "V", "M*V")),
  "24" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "M*V")),
  "25" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "V", "M*V")),
  "26" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "M*V", "W*Z", "X*W*Z")),
  "27" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "V", "X*W", "M*V")),
  "28" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "X*Z", "M*Z")),
  "29" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*Z")),
  "30" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "V", "X*V", "M*V")),
  "31" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "X*V", "M*V")),
  "32" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "V", "X*V", "M*V")),
  "33" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "X*V", "M*V", "W*Z", "X*W*Z")),
  "34" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "V", "X*W", "X*V", "M*V")),
  "35" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "V", "M*Z", "M*V")),
  "36" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "V", "X*Z", "X*V", "M*Z", "M*V")),
  "37" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "V", "M*Z", "M*V", "Z*V", "M*Z*V")),
  "38" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "V", "X*Z", "X*V", "M*Z", "M*V", "Z*V", "X*Z*V", "M*Z*V")),
  "39" = list(m = c("X", "W", "X*W"), y = c("X", "M", "Z", "V", "X*Z", "M*Z", "M*V", "Z*V", "M*Z*V")),
  "40" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "V", "X*W", "M*Z", "M*V")),
  "41" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "X*V", "M*Z", "M*V")),
  "42" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "V", "X*W", "M*Z", "M*V", "Z*V", "M*Z*V")),
  "43" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "X*V", "M*Z", "M*V", "Z*V", "X*Z*V", "M*Z*V")),
  "44" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "V", "X*W", "X*Z", "M*Z", "M*V", "Z*V", "M*Z*V")),
  "45" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "V", "Q", "M*V", "M*Q")),
  "46" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "V", "Q", "M*V", "M*Q")),
  "47" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "V", "Q", "M*V", "M*Q", "V*Q", "M*V*Q")),
  "48" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "V", "Q", "M*V", "M*Q", "V*Q", "M*V*Q")),
  "49" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "V", "Q", "X*W", "X*Z", "M*V", "M*Q")),
  "50" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "V", "Q", "X*V", "X*Q", "M*V", "M*Q")),
  "51" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "V", "Q", "X*W", "X*Z", "M*V", "M*Q", "W*Z", "X*W*Z")),
  "52" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "V", "Q", "X*V", "X*Q", "M*V", "M*Q")),
  "53" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "V", "Q", "X*W", "X*Z", "M*V", "M*Q", "V*Q", "M*V*Q")),
  "54" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "V", "Q", "X*V", "X*Q", "M*V", "M*Q", "V*Q", "X*V*Q", "M*V*Q")),
  "55" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "V", "Q", "X*W", "X*Z", "M*V", "M*Q", "W*Z", "V*Q", "X*W*Z", "M*V*Q")),
  "56" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "V", "Q", "X*V", "X*Q", "M*V", "M*Q", "V*Q", "X*V*Q", "M*V*Q")),
  "57" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "V", "Q", "X*W", "X*Z", "X*V", "X*Q", "M*V", "M*Q", "W*Z", "V*Q", "X*V*Q", "M*V*Q", "X*W*Z")),
  "58" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "M*W")),
  "59" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "X*W", "M*W")),
  "60" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "M*W")),
  "61" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "X*W", "M*W")),
  "62" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "X*Z", "M*W")),
  "63" = list(m = c("X", "W", "Z", "X*W", "X*Z"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W")),
  "64" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "M*W", "M*Z")),
  "65" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "X*W", "M*W", "M*Z")),
  "66" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "X*Z", "M*W", "M*Z")),
  "67" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W", "M*Z")),
  "68" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "M*W")),
  "69" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W", "W*Z", "X*W*Z")),
  "70" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "M*W", "M*Z", "W*Z", "M*W*Z")),
  "71" = list(m = c("X", "W", "X*W"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W", "M*Z", "W*Z", "X*W*Z", "M*W*Z")),
  "72" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "M*W", "M*Z", "W*Z", "M*W*Z")),
  "73" = list(m = c("X", "W", "Z", "X*W", "X*Z", "W*Z", "X*W*Z"), y = c("X", "M", "W", "Z", "X*W", "X*Z", "M*W", "M*Z", "W*Z", "X*W*Z", "M*W*Z")),
  "74" = list(m = c("X"), y = c("X", "M", "M*X")),
  "75" = list(m = c("X", "W", "Z", "X*Z", "X*W"), y = c("X", "M", "W", "Z", "M*W", "M*Z")),
  "76" = list(m = c("X", "W", "Z", "X*Z", "X*W"), y = c("X", "M", "W", "Z", "X*Z", "X*W", "M*W", "M*Z")))

# Models 80-92 have mediators in parallel and in series (80-82) or two
# serial mediators with W on chosen paths (83-92), so each equation has its
# own terms. `eq(k)` gives them for k mediators (M1, M2, ...), and `k` is the
# number of mediators allowed. Written from Hayes' templates (Appendix A of
# Hayes, 2022) as set out equation by equation in the Mplus code of Stride,
# Gardner, Catley and Thomas (figureitout.org.uk, models 80-92).
proc_serial2 <- function(m1, m2, y) function(k) list(M1 = m1, M2 = m2, Y = y)
proc_templates_mixed <- list(
  "80" = list(k = 3:6, eq = function(k) {
    first <- paste0("M", seq_len(k - 1))
    c(stats::setNames(rep(list("X"), k - 1), first), stats::setNames(list(c("X", first)), paste0("M", k)),
      list(Y = c("X", paste0("M", seq_len(k)))))
  }, describe = "Parallel mediators M1 ... Mk-1, all feeding a final mediator Mk"),
  "81" = list(k = 3:6, eq = function(k) {
    rest <- paste0("M", 2:k)
    c(list(M1 = "X"), stats::setNames(rep(list(c("X", "M1")), k - 1), rest), list(Y = c("X", paste0("M", seq_len(k)))))
  }, describe = "A first mediator M1 feeding parallel mediators M2 ... Mk"),
  "82" = list(k = 4L, eq = function(k) list(M1 = "X", M2 = "X", M3 = c("X", "M1"), M4 = c("X", "M2"), Y = c("X", "M1", "M2", "M3", "M4")),
    describe = "Two serial chains in parallel: M1 -> M3 and M2 -> M4"),
  "83" = list(k = 2L, eq = proc_serial2(c("X", "W", "X*W"), c("X", "M1"), c("X", "M1", "M2")),
    describe = "Moderated serial mediation: W on X -> M1"),
  "84" = list(k = 2L, eq = proc_serial2(c("X", "W", "X*W"), c("X", "M1", "W", "X*W"), c("X", "M1", "M2")),
    describe = "Moderated serial mediation: W on X -> M1 and X -> M2"),
  "85" = list(k = 2L, eq = proc_serial2(c("X", "W", "X*W"), c("X", "M1", "W", "X*W"), c("X", "M1", "M2", "W", "X*W")),
    describe = "Moderated serial mediation: W on X -> M1, X -> M2 and X -> Y"),
  "86" = list(k = 2L, eq = proc_serial2(c("X", "W", "X*W"), c("X", "M1"), c("X", "M1", "M2", "W", "X*W")),
    describe = "Moderated serial mediation: W on X -> M1 and X -> Y"),
  "87" = list(k = 2L, eq = proc_serial2("X", c("X", "M1"), c("X", "M1", "M2", "W", "M2*W")),
    describe = "Moderated serial mediation: W on M2 -> Y"),
  "88" = list(k = 2L, eq = proc_serial2("X", c("X", "M1"), c("X", "M1", "M2", "W", "M1*W", "M2*W")),
    describe = "Moderated serial mediation: W on M1 -> Y and M2 -> Y"),
  "89" = list(k = 2L, eq = proc_serial2("X", c("X", "M1"), c("X", "M1", "M2", "W", "M1*W", "M2*W", "X*W")),
    describe = "Moderated serial mediation: W on M1 -> Y, M2 -> Y and X -> Y"),
  "90" = list(k = 2L, eq = proc_serial2("X", c("X", "M1"), c("X", "M1", "M2", "W", "M2*W", "X*W")),
    describe = "Moderated serial mediation: W on M2 -> Y and X -> Y"),
  "91" = list(k = 2L, eq = proc_serial2("X", c("X", "M1", "W", "M1*W"), c("X", "M1", "M2")),
    describe = "Moderated serial mediation: W on M1 -> M2"),
  "92" = list(k = 2L, eq = proc_serial2(c("X", "W", "X*W"), c("X", "M1", "W", "X*W", "M1*W"), c("X", "M1", "M2", "W", "M1*W", "M2*W", "X*W")),
    describe = "Moderated serial mediation: W on every path"))
proc_templates <- c(proc_templates, lapply(proc_templates_mixed, function(t) {
  e <- t$eq(min(t$k))
  t$m <- unique(unlist(e[names(e) != "Y"])); t$y <- e$Y
  t
}))

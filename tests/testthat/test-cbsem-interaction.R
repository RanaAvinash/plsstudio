sim_moderation <- function(n = 3000, seed = 42) {
  set.seed(seed)
  x <- stats::rnorm(n); z <- 0.3 * x + stats::rnorm(n, 0, sqrt(1 - .09))
  y <- .4 * x + .2 * z + .3 * x * z + stats::rnorm(n, 0, .7)
  ind <- function(f, k, nm) { m <- sapply(1:k, function(i) f + stats::rnorm(n, 0, .6)); colnames(m) <- paste0(nm, 1:k); m }
  as.data.frame(cbind(ind(x, 3, "x"), ind(z, 4, "z"), ind(y, 3, "y")))
}
sim_spec <- pl_spec(list(pl_construct("X", paste0("x", 1:3)), pl_construct("Z", paste0("z", 1:4)), pl_construct("Y", paste0("y", 1:3))),
                    list(pl_path(c("X", "Z", "X*Z"), "Y")), interactions = pl_interaction("X", "Z"))

test_that("latent interactions recover the true effects with every product-indicator method", {
  skip_if_not_installed("lavaan")
  d <- sim_moderation()
  for (m in c("dblcent", "rca")) for (pp in c("all", "matched")) {
    cb <- pl_cbsem(sim_spec, d, interaction = m, pairs = pp)
    b <- stats::setNames(cb$paths$estimate, cb$paths$from)
    expect_equal(unname(b[c("X", "Z", "X*Z")]), c(.4, .2, .3), tolerance = 0.15, info = paste(m, pp))
    expect_equal(cb$interaction$method, m)
  }
  sl <- cb$simple_slopes
  expect_equal(sl$slope[sl$moderator_level_sd == 0], b[["X"]])
  expect_equal(diff(sl$slope), rep(b[["X*Z"]] * sqrt(lavaan::lavInspect(cb$lavaan, "cov.lv")["Z", "Z"]), 2))
})

test_that("product indicators are centred as specified and share-indicator residuals correlate", {
  d <- sim_moderation(500)
  X <- plsstudio:::prepare_data(sim_spec, d, pl_settings())
  dc <- plsstudio:::cbsem_products(sim_spec, X, "dblcent", "all")
  expect_equal(ncol(dc$data), 12)
  expect_equal(unname(colMeans(dc$data)), rep(0, 12), tolerance = 1e-12)
  expect_equal(dc$data[["x1_x_z2"]], (function(v) v - mean(v))((X$x1 - mean(X$x1)) * (X$z2 - mean(X$z2))))
  rc <- plsstudio:::cbsem_products(sim_spec, X, "rca", "all")
  expect_true(max(abs(stats::cor(rc$data, X[c(paste0("x", 1:3), paste0("z", 1:4))]))) < 1e-10)
  syn <- plsstudio:::cbsem_syntax(sim_spec, FALSE, dc)
  # products sharing an indicator: 4 * choose(3, 2) + 3 * choose(4, 2)
  expect_equal(length(gregexpr("_x_z[0-9] ~~ ", syn)[[1]]), 30)
  expect_match(syn, "Y ~ pl_b[0-9]+\\*X \\+ pl_b[0-9]+\\*Z \\+ pl_b[0-9]+\\*X_x_Z")
  mt <- plsstudio:::cbsem_products(sim_spec, X, "dblcent", "matched")
  expect_equal(names(mt$data), c("x1_x_z1", "x2_x_z2", "x3_x_z3"))
  expect_null(mt$share[["X_x_Z"]])
  expect_match(plsstudio:::cbsem_syntax(sim_spec, FALSE, rc), "X_x_Z ~~ 0*X", fixed = TRUE)
})

test_that("CB-SEM moderation runs on the corporate reputation data, in jobs and reports", {
  skip_if_not_installed("lavaan")
  s <- pl_spec(list(pl_construct("COMP", paste0("comp_", 1:3)), pl_construct("SC", paste0("switch_", 1:4)),
                    pl_construct("CUSL", paste0("cusl_", 1:3))),
               list(pl_path(c("COMP", "SC", "COMP*SC"), "CUSL")), interactions = pl_interaction("COMP", "SC"))
  cb <- pl_cbsem(s, corp, set99)
  expect_true("COMP*SC" %in% cb$paths$from)
  expect_true("COMP*SC" %in% cb$loadings$construct)
  expect_false(any(grepl("_x_", cb$paths$from)))
  expect_true("COMP*SC" %in% rownames(cb$latent_cor))
  expect_null(pl_cbsem(s, corp, set99, cfa = TRUE)$simple_slopes)
  out <- pl_run_job(list(spec = s, data = corp, settings = set99, engine = "native",
                         cbsem = list(cfa = FALSE, interaction = "rca", pairs = "matched")))
  expect_null(out$cbsem_error)
  tb <- pl_report_tables(out$result, cbsem = out$cbsem)
  expect_true("CB-SEM: simple slopes" %in% names(tb))
  ov <- tb$Overview
  expect_match(ov$value[ov$item == "CB-SEM interaction terms"], "residual-centred product indicators, matched pairs")
})

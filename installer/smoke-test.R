# Checks an installed copy of PLS Studio: published reference values, a background
# job (a separate R process, as the app uses) and the app object.
stopifnot(length(.libPaths()) >= 1)
library(plsstudio)
cat("R", as.character(getRversion()), "\nLibrary paths:", .libPaths(), sep = "\n")
v <- pl_validate_reference()
cat(sum(v$match), "of", nrow(v), "published values reproduced\n")
stopifnot(all(v$match))
e <- new.env(); utils::data("corp_rep_data", package = "seminr", envir = e)
job <- list(spec = pl_reference_models()$simple, data = e$corp_rep_data,
            settings = pl_settings(missing_value = -99), engine = "native",
            boot = list(nboot = 200, ci = "percentile", alpha = 0.05, seed = 1, cores = 2))
h <- pl_job_wait(pl_job_start(job), timeout = 600)
if (h$status != "done") stop("Background job ", h$status, ": ", h$error)
cat("Background bootstrap finished\n")
cb <- pl_cbsem(pl_reference_models()$simple, e$corp_rep_data, pl_settings(missing_value = -99))
cat("CB-SEM ran\n")
app <- run_app()
stopifnot(inherits(app, "shiny.appobj"))
cat("Smoke test passed\n")

corp <- local({ e <- new.env(); utils::data("corp_rep_data", package = "seminr", envir = e); e$corp_rep_data })
models <- pl_reference_models()
set99 <- pl_settings(missing_value = -99)

corp <- local({ e <- new.env(); utils::data("corp_rep_data", package = "seminr", envir = e); e$corp_rep_data })
models <- pl_reference_models()
set99 <- pl_settings(missing_value = -99)
moderation_model <- local({
  m <- models$extended
  pl_spec(c(m$constructs, list(pl_construct("SC", paste0("switch_", 1:4)))),
          c(m$paths, pl_path(c("SC", "CUSA*SC"), "CUSL")),
          name = "moderation", interactions = pl_interaction("CUSA", "SC"))
})
hoc_model <- function(method, type = "reflective") {
  m <- models$extended
  pl_spec(m$constructs,
          list(pl_path(c("QUAL", "PERF", "CSOR", "ATTR"), "REP"), pl_path("REP", c("CUSA", "CUSL")), pl_path("CUSA", "CUSL")),
          name = method, hocs = pl_hoc("REP", c("COMP", "LIKE"), type, method))
}

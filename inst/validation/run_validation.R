# Writes validation_report.md: every published number next to each engine's estimate.
library(plsstudio)
r <- pl_validate_reference()
eng <- pl_engines()
fmt <- function(x) sprintf("%.3f", x)
lines <- c("# Validation report", "",
  sprintf("Generated %s with plsstudio %s. Data: corporate reputation (seminr `corp_rep_data`, n = 344, -99 = missing, mean replacement). Settings: path weighting, max 3000 iterations, stop criterion 1e-7.",
          format(Sys.Date()), utils::packageVersion("plsstudio")), "",
  sprintf("**%d of %d published values reproduced to 3 decimals by all engines.**", sum(r$match), nrow(r)), "",
  paste0("| Model | Statistic | From | To | Published | ", paste(eng, collapse = " | "), " | Match | Source |"),
  paste0("|", strrep(" --- |", 7 + length(eng))))
for (i in seq_len(nrow(r))) lines <- c(lines, paste0("| ", paste(c(r$model[i], r$statistic[i], r$from[i], r$to[i],
  fmt(r$published[i]), fmt(unlist(r[i, eng])), if (r$match[i]) "yes" else "NO", r$source[i]), collapse = " | "), " |"))
writeLines(lines, "validation_report.md")
cat(sum(r$match), "of", nrow(r), "matched\n")

# Installs PLS Studio and every package it uses into the bundled R's own library.
# Run with the bundled R: R\bin\Rscript.exe installer\install-packages.R <path-to-plsstudio-source>
args <- commandArgs(trailingOnly = TRUE)
src <- normalizePath(args[1])
lib <- normalizePath(file.path(R.home(), "library"))
.libPaths(lib)
options(repos = c(CRAN = "https://cloud.r-project.org"), install.packages.compile.from.source = "never")
pkgs <- c(
  # Imports
  "bslib", "callr", "DT", "jsonlite", "shiny", "visNetwork",
  # Analyses and file formats (Suggests)
  "seminr", "seminrExtras", "cSEM", "lavaan", "NCA", "psych", "GPArotation",
  "xml2", "zip", "openxlsx", "readxl", "haven"
)
install.packages(pkgs, lib = lib, type = "binary", dependencies = c("Depends", "Imports", "LinkingTo"))
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Could not install: ", paste(missing, collapse = ", "))
install.packages(src, lib = lib, repos = NULL, type = "source")
library(plsstudio)
cat("Installed plsstudio", as.character(packageVersion("plsstudio")), "into", lib, "\n")

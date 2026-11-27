# Lance le dashboard : installe les packages manquants puis demarre l'application.
# Usage : Rscript run_app.R   (ou ouvrir ce fichier dans RStudio > Source)
pkgs <- c("shiny", "bslib", "tidyverse", "lubridate", "reactable", "scales")
manq <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(manq)) install.packages(manq, repos = "https://cloud.r-project.org")
args <- commandArgs(FALSE); f <- sub("--file=", "", args[grepl("--file=", args)])
if (length(f)) setwd(dirname(normalizePath(f)))
shiny::runApp("app.R", launch.browser = TRUE)

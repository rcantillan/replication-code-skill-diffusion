packages <- c("data.table", "fixest", "Matrix", "ggplot2", "igraph", "lsa",
              "progress", "readxl", "digest")
for (package in packages)
  suppressPackageStartupMessages(library(package, character.only = TRUE))
if ("--parse" %in% commandArgs(TRUE)) {
  files <- list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
  invisible(lapply(files, parse))
}
cat(R.version.string, "\n")

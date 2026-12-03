# Run from the repository root.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: Rscript run.R [path/to/export.csv]")
if (length(args) == 1L) {
  source("R/prepare_data.R")
  prepare_data(args[1])
}
dir.create("results", showWarnings = FALSE)
source("R/analyze.R")
source("R/plot_figures.R")
message("Wrote analysis tables and three PNG figures to results/.")

# Reproduces the whole project from the raw files: runs the analysis, then knits the essay.
# Usage (from the project root):  Rscript run_all.R
# Set the environment variable SIMS to change the number of randomization-inference draws (default 10,000).
pkgs <- c("haven", "dplyr", "tidyr", "ggplot2", "estimatr", "randomizr", "ri2", "knitr", "kableExtra", "patchwork", "rmarkdown")
miss <- pkgs[!vapply(pkgs, function(p) nzchar(system.file(package = p)), logical(1))]
if (length(miss)) stop("Install these packages first: ", paste(miss, collapse = ", "))
if (!file.exists("code/analysis.R")) stop("Run from the project root: Rscript run_all.R")
status <- system2(file.path(R.home("bin"), "Rscript"), "code/analysis.R")   # writes results/results.rds
if (!identical(status, 0L)) stop("code/analysis.R failed; the essay was not rebuilt")
rmarkdown::render("replication.Rmd", quiet = TRUE)                         # writes replication.pdf
file.rename("replication.pdf", "Hu_Replication_Assignment_GU4724.pdf")                # the essay as submitted

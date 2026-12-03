# run_all.R
# Runs every analysis script in order, each in its own fresh R process, so one script
# cannot lean on something another one left behind. The report is rendered afterwards
# with quarto (see README.md).
#
# Run from the Project3 folder:  Rscript R/run_all.R

# Settings ---------------------------------------------------------------------

scripts <- c(
  "R/01_load.R",
  "R/02_features.R",
  "R/03_pca.R",
  "R/04_kmeans.R",
  "R/05_logistic.R",
  "R/06_segments.R",
  "R/07_budget.R",
  "R/08_curiosity.R"
)

# Run the scripts --------------------------------------------------------------

# Stop at the first script that fails, because the later ones read its output.
for (script in scripts) {
  cat("\n=====", script, "=====\n")
  started <- Sys.time()
  status <- system2("Rscript", script)
  if (status != 0) stop(script, " failed, so I stopped.")
  seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  cat(script, "finished in", round(seconds), "seconds\n")
}

cat("\nAll", length(scripts), "scripts ran. Now render report.qmd.\n")

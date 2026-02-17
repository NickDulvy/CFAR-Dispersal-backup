# Collaborator_run_all.R
# Pipeline for collaborators: EDA + models + report (uses existing ProcessedData)
#
# Run from project root: source("Code/Collaborator_run_all.R")
# Or from Code/: source("Collaborator_run_all.R")
# Or from ProcessedData/: source("../Code/Collaborator_run_all.R")
#
# Prerequisites: ProcessedData/merged/merged_dispersal.csv (shared by PI from full pipeline)
#
# Order: 04 EDA → 05 Models → cleanup figures → render report

library(here)

# ---- Find project root ----
find_proj_root <- function() {
  if (file.exists(here("ProcessedData", "merged", "merged_dispersal.csv"))) return(here())
  if (file.exists("ProcessedData/merged/merged_dispersal.csv")) return(".")
  if (file.exists("../ProcessedData/merged/merged_dispersal.csv")) return("..")
  if (file.exists("merged/merged_dispersal.csv") && basename(getwd()) == "ProcessedData") return("..")
  if (file.exists("merged_dispersal.csv") && basename(getwd()) == "merged") return("../..")
  return(NULL)
}

proj_root <- find_proj_root()
if (is.null(proj_root)) {
  stop("ProcessedData/merged/merged_dispersal.csv not found. Run from project root (or Code/ or ProcessedData/). ",
       "Ensure ProcessedData/merged/merged_dispersal.csv exists (obtain from PI).")
}
setwd(proj_root)

run <- function(script) {
  message("\n>>> Running ", script, " ...")
  tryCatch({
    source(here("Code", script), local = new.env())
    message("    OK")
  }, error = function(e) {
    message("    FAILED: ", e$message)
    stop(e)
  })
}

message("=== CFAR-Dispersal collaborator pipeline (from ProcessedData) ===")

# EDA and modelling (reads ProcessedData/merged_dispersal.csv → analytic_dataset.csv)
run("04_eda.R")
run("05_mixed_effects_model.R")

# Clean up figures (keep latest per base, remove older timestamped duplicates)
run("cleanup_figures.R")

# Render report
if (requireNamespace("rmarkdown", quietly = TRUE)) {
  message("\n>>> Rendering report ...")
  rmarkdown::render(here("reports", "Report.Rmd"), output_dir = here("reports"), quiet = TRUE)
  message("    Report saved to reports/Report.html")
} else {
  message("\n(Install rmarkdown to auto-render report: install.packages('rmarkdown')")
}

message("\n=== Collaborator pipeline complete ===")
message("Outputs: ProcessedData/ (updated) + Figures/ + reports/Report.html")

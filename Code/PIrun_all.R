# PIrun_all.R
# Full pipeline (PI): Import → Merge → EDA → Models → Report
#
# Run from project root: source("Code/PIrun_all.R")
# Or: Rscript Code/PIrun_all.R
#
# Requirements: Network (02 downloads from GitHub); shark-CFAR-journey repo for 02b
#
# Order:
#   1-2b  Import data (habitat optional; SharkRay-MPA + CFAR required)
#   3     Merge
#   4     EDA (dispersal distributions, correlates, method checks)
#   5     Mixed effects models

library(here)

# Ensure we're in project root (here() uses .Rproj or git root)
proj_root <- here()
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

message("=== CFAR-Dispersal pipeline (PI): patterns and correlates of dispersal ===")

# Imports (02, 02b required; 01 optional)
run("02_import_sharkray_mpa.R")
run("02b_import_cfar.R")
# 01 habitat: prompts archived vs re-import (interactive); HABITAT_USE_ARCHIVED=1 for archive
tryCatch(run("01_import_habitat.R"), error = function(e) {
  message("    01_import_habitat.R skipped (optional): ", e$message)
})

# Merge
run("03_merge_data.R")

# EDA and modelling
run("04_eda.R")
run("05_mixed_effects_model.R")

# Clean up figures (keep latest per base, remove older timestamped duplicates)
run("cleanup_figures.R")

# Render report (ensure Report.html is updated)
if (requireNamespace("rmarkdown", quietly = TRUE)) {
  message("\n>>> Rendering report ...")
  rmarkdown::render(here("reports", "Report.Rmd"), output_dir = here("reports"), quiet = TRUE)
  message("    Report saved to reports/Report.html")
} else {
  message("\n(Install rmarkdown to auto-render report: install.packages('rmarkdown')")
}

message("\n=== Pipeline complete ===")
message("Outputs: ProcessedData/ + Figures/ + reports/Report.html")

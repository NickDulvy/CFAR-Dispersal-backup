# 02_import_sharkray_mpa.R
# Import DISPERSAL DATA + ecology from Ross Dwyer's SharkRay-MPA repo
# https://github.com/RossDwyer/SharkRay-MPA

library(tidyverse)
library(httr)

BASE_URL <- "https://raw.githubusercontent.com/RossDwyer/SharkRay-MPA/master/Data"

# Key files for dispersal analysis
FILES <- c(
  "IUCNFishbaseWebDispersal.csv",
  "IUCNFishbaseWeb.csv",
  "DispersalKernel_Properties.csv",
  "Chondrichthyan_IUCNstatus.csv"
)

# Run from project root: setwd("path/to/CFAR-Dispersal")
out_dir <- file.path("RawData", "SharkRay-MPA")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

for (f in FILES) {
  url <- file.path(BASE_URL, f)
  dest <- file.path(out_dir, f)
  message("Downloading ", f, " ...")
  tryCatch({
    GET(url, write_disk(dest, overwrite = TRUE))
    message("  -> ", dest)
  }, error = function(e) {
    message("  ERROR: ", e$message)
  })
}

message("\nDone. Files saved to ", out_dir)

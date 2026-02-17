# 02_import_sharkray_mpa.R
# Import DISPERSAL DATA from Ross Dwyer's SharkRay-MPA repo
# https://github.com/RossDwyer/SharkRay-MPA
#
# Output: RawData/SharkRay-MPA/DispersalKernel_Properties.csv
#   Fitted dispersal (mean, sd), Num_tags, shape. Keeps only rows from line 27 onwards.
#   Downstream 03 merge uses CFAR + habitat (optional).
#
# SHARKRAY_COLUMNS: set to NULL to keep all columns; or a character vector to select.
#   Must include ScientificName (join key for 03 merge).

library(tidyverse)
library(httr)

BASE_URL <- "https://raw.githubusercontent.com/RossDwyer/SharkRay-MPA/master/Data"

# Single file to import
FILE <- "DispersalKernel_Properties.csv"

# Columns to keep. Set to NULL to keep all. Must include ScientificName and Num_tags for 03 merge.
# GitHub columns: tag_type, Num_tags, ScientificName, fit, mean, sd, shape, scale, q.0., q.25., ...
SHARKRAY_COLUMNS <- c("ScientificName", "tag_type", "Num_tags", "fit", "mean", "sd", "shape", "scale")

# Run from project root: setwd("path/to/CFAR-Dispersal")
out_dir <- file.path("RawData", "SharkRay-MPA")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

url <- file.path(BASE_URL, FILE)
dest <- file.path(out_dir, FILE)
message("Downloading ", FILE, " ...")
tryCatch(
  {
    GET(url, write_disk(dest, overwrite = TRUE))
    message("  -> ", dest)
  },
  error = function(e) {
    message("  ERROR: ", e$message)
    stop(e)
  }
)

# Keep only rows from line 27 onwards (skip first 26 rows)
df <- read_csv(dest, show_col_types = FALSE)
df <- df %>% slice(27:n())
message("Kept rows 27 onwards: ", nrow(df), " rows")

# Optionally limit columns
if (!is.null(SHARKRAY_COLUMNS) && length(SHARKRAY_COLUMNS) > 0) {
  avail <- intersect(SHARKRAY_COLUMNS, names(df))
  missing <- setdiff(SHARKRAY_COLUMNS, names(df))
  if (length(missing) > 0) message("Columns not in file (skipped): ", paste(missing, collapse = ", "))
  if (length(avail) > 0) {
    df <- df %>% select(all_of(avail))
    message("Kept ", ncol(df), " columns: ", paste(names(df), collapse = ", "))
  }
}
write_csv(df, dest)

message("\nDone. Output: ", dest)

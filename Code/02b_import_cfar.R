# 02b_import_cfar.R
# Import CFAR — CONSERVATION CORRELATE OF DISPERSAL (from shark-CFAR-journey)
# Source: /Users/nickdulvy/Documents/GitHub/shark-CFAR-journey/Data/Data_Raw/CFARdata_240822.csv

library(tidyverse)
library(here)

CFAR_SOURCE <- "/Users/nickdulvy/Documents/GitHub/shark-CFAR-journey/Data/Data_Raw/CFARdata_240822.csv"
out_dir <- here("RawData", "CFAR")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
out_file <- here("RawData", "CFAR", "CFARdata_240822.csv")

if (!file.exists(CFAR_SOURCE)) {
  stop("CFAR source file not found: ", CFAR_SOURCE,
       "\nEnsure shark-CFAR-journey repo is at the expected path.")
}

cfar <- read_csv(CFAR_SOURCE, show_col_types = FALSE)
write_csv(cfar, out_file)
message("Imported ", nrow(cfar), " species with CFAR values to ", out_file)

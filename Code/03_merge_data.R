# 03_merge_data.R
# Merge data for DISPERSAL ANALYSIS
#
# Combines: dispersal estimates (SharkRay-MPA), CFAR index, IUCN area, habitat (optional).
# Output: merged_dispersal.csv — complete cases with CFAR only; one row per species.
#
# Run from project root. Prerequisites: 02_import_sharkray_mpa.R, 02b_import_cfar.R

library(tidyverse)

raw_dir <- "RawData/SharkRay-MPA"
out_dir <- "ProcessedData/merged"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Load CFAR data (02b_import_cfar.R → RawData/CFAR/CFARdata_240822.csv)
cfar_path <- file.path("RawData", "CFAR", "CFARdata_240822.csv")
if (file.exists(cfar_path)) {
  cfar <- read_csv(cfar_path, show_col_types = FALSE) %>%
    select(GenusSpaceSpecies, CFAR) %>%
    filter(!is.na(CFAR))
  message("Loaded CFAR data: ", nrow(cfar), " species with CFAR values")
} else {
  message("CFAR data not found. Run 02b_import_cfar.R first.")
  cfar <- NULL
}

# Load SharkRay-MPA data
dispersal_web <- read_csv(file.path(raw_dir, "IUCNFishbaseWebDispersal.csv"),
                          show_col_types = FALSE)
dispersal_kernel <- read_csv(file.path(raw_dir, "DispersalKernel_Properties.csv"),
                             show_col_types = FALSE)
iucn_status <- read_csv(file.path(raw_dir, "Chondrichthyan_IUCNstatus.csv"),
                        show_col_types = FALSE)

# Join dispersal (web + kernel) on ScientificName
# Kernel has fitted mean/sd from tag data; web has broader coverage
merged <- dispersal_web %>%
  left_join(
    dispersal_kernel %>%
      select(ScientificName, tag_type, fit, mean, sd, Num_tags) %>%
      rename(dispersal_mean = mean, dispersal_sd = sd),
    by = "ScientificName"
  )

# Chondrichthyan adds range 'area'; join on binomial = ScientificName
merged <- merged %>%
  left_join(
    iucn_status %>%
      select(binomial, area) %>%
      rename(ScientificName = binomial) %>%
      distinct(ScientificName, .keep_all = TRUE),
    by = "ScientificName"
  )

# Merge CFAR data (GenusSpaceSpecies = ScientificName)
if (!is.null(cfar)) {
  merged <- merged %>%
    left_join(
      cfar %>% rename(ScientificName = GenusSpaceSpecies),
      by = "ScientificName"
    )
  message("CFAR joined: ", sum(!is.na(merged$CFAR)), " species matched")
} else {
  stop("CFAR data required. Run 02b_import_cfar.R first.")
}

# Retain only complete cases: species with CFAR data
merged <- merged %>% filter(!is.na(CFAR))
message("Retained ", nrow(merged), " species with CFAR (complete cases for analysis)")

# Merge habitat from Google Sheet (01_import_habitat.R → RawData/habitat_sheet.csv)
habitat_path <- file.path("RawData", "habitat_sheet.csv")
if (file.exists(habitat_path)) {
  habitat <- read_csv(habitat_path, show_col_types = FALSE)
  join_col <- intersect(names(habitat), c("ScientificName", "species", "binomial", "GenusSpaceSpecies"))[1]
  if (!is.na(join_col)) {
    merged <- merged %>%
      left_join(
        habitat,
        by = set_names(join_col, "ScientificName")
      )
  }
}

# One row per species (habitat join can create duplicates)
merged <- merged %>% distinct(ScientificName, .keep_all = TRUE)
message("Final: ", nrow(merged), " unique species (complete cases with CFAR)")

# Save
write_csv(merged, file.path(out_dir, "merged_dispersal.csv"))
message("Saved to ", file.path(out_dir, "merged_dispersal.csv"))

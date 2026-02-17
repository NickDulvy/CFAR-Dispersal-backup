# 03_merge_data.R
# Merge data for DISPERSAL ANALYSIS
#
# Combines: dispersal kernel (DispersalKernel_Properties), CFAR index, habitat (optional).
# Output: merged_dispersal.csv — complete cases with CFAR only; one row per species.
#
# Run from project root. Prerequisites: 02_import_sharkray_mpa.R, 02b_import_cfar.R

library(tidyverse)
library(here)

raw_dir <- here("RawData", "SharkRay-MPA")
out_dir <- here("ProcessedData", "merged")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Load CFAR data (02b_import_cfar.R → RawData/CFAR/CFARdata_240822.csv)
cfar_path <- here("RawData", "CFAR", "CFARdata_240822.csv")
if (file.exists(cfar_path)) {
  cfar <- read_csv(cfar_path, show_col_types = FALSE) %>%
    select(GenusSpaceSpecies, CFAR) %>%
    filter(!is.na(CFAR)) %>%
    rename(ScientificName = GenusSpaceSpecies)
  message("Loaded CFAR data: ", nrow(cfar), " species with CFAR values")
} else {
  message("CFAR data not found. Run 02b_import_cfar.R first.")
  stop("CFAR required.")
}

# Load dispersal kernel (02_import_sharkray_mpa.R → DispersalKernel_Properties.csv)
dispersal_kernel <- read_csv(file.path(raw_dir, "DispersalKernel_Properties.csv"),
  show_col_types = FALSE
) %>%
  select(ScientificName, any_of(c("tag_type", "fit", "Num_tags")), mean, sd, shape, scale) %>%
  rename(dispersal_mean = mean, dispersal_sd = sd) %>%
  distinct(ScientificName, .keep_all = TRUE)

# Apply synonym map (dispersal_name -> name_to_use) if present
# Format: habitat_name, cfar_name, dispersal_name, name_to_use (canonical = habitat GenusSpaceSpecies)
synonym_path <- here("RawData", "dispersal_to_cfar_synonyms.csv")
if (file.exists(synonym_path)) {
  synonyms <- read_csv(synonym_path, show_col_types = FALSE) %>%
    filter(!is.na(name_to_use), nzchar(trimws(name_to_use)))
  # Only apply when name_to_use differs from dispersal_name (actual synonym)
  synonyms <- synonyms %>%
    filter(trimws(dispersal_name) != trimws(name_to_use))
  if (nrow(synonyms) > 0) {
    disp_names <- dispersal_kernel$ScientificName
    for (i in seq_len(nrow(synonyms))) {
      from <- trimws(synonyms$dispersal_name[i])
      to <- trimws(synonyms$name_to_use[i])
      disp_names[trimws(disp_names) == from] <- to
    }
    dispersal_kernel$ScientificName <- disp_names
    message("Applied ", nrow(synonyms), " synonym mappings from ", synonym_path)
  }
}

# Merge: CFAR base + kernel; then add dispersal-only species (e.g. rays without CFAR)
merged <- cfar %>%
  left_join(dispersal_kernel, by = "ScientificName")

disp_not_in_cfar <- dispersal_kernel %>%
  filter(!ScientificName %in% cfar$ScientificName)
if (nrow(disp_not_in_cfar) > 0) {
  message("Adding ", nrow(disp_not_in_cfar), " dispersal species without CFAR (e.g. rays)")
  disp_only_rows <- disp_not_in_cfar %>%
    mutate(CFAR = NA_real_) %>%
    select(any_of(names(merged)))
  merged <- bind_rows(merged, disp_only_rows)
}

# Report: dispersal species without CFAR (rays) are now included
n_with_disp <- sum(!is.na(merged$dispersal_mean))
message("Merge result: ", n_with_disp, " species with dispersal (of ", nrow(dispersal_kernel), " dispersal species)")

# Add placeholder columns for downstream (04, 05) when absent from dispersal_web/iucn_status
for (col in c(
  "Length", "LongevityWild", "Resilience", "order_name", "family_nam", "code", "area",
  "PrimaryHabitat", "Habitat",
  "MarkRecapt_tags", "MarkRecapt_mean", "passive_tags", "passive_mean", "satellite_tags", "satellite_mean"
)) {
  if (!col %in% names(merged)) merged[[col]] <- NA
}
n_cfar <- sum(!is.na(merged$CFAR))
message("Retained ", nrow(merged), " species total (", n_cfar, " with CFAR, ", nrow(merged) - n_cfar, " dispersal-only e.g. rays)")

# Merge habitat from Google Sheet (01_import_habitat.R → RawData/habitat_sheet.csv)
# Explicitly pull Habitat and PrimaryHabitat; include taxonomy and other merge columns
habitat_path <- here("RawData", "habitat_sheet.csv")
habitat_cols_keep <- c(
  "ScientificName", "GenusSpaceSpecies", "species", "binomial", "Subclass",
  "PrimaryHabitat", "Habitat", "Order", "Family", "GSTPRLCategory",
  "DepthMin_m_text", "DepthMax_m_text", "area_sqkm", "area_km2", "Endemic_lessthan149246",
  "MaxLinearDimension_cm", "BodySizeClass", "EcomorphotypeLevel1", "ValidSpeciesForAnalysis"
)
if (file.exists(habitat_path)) {
  habitat <- read_csv(habitat_path, show_col_types = FALSE)
  join_col <- intersect(names(habitat), c("ScientificName", "species", "binomial", "GenusSpaceSpecies"))[1]
  if (!is.na(join_col)) {
    # Select columns to pull (ensure Habitat and PrimaryHabitat are included)
    habitat <- habitat %>% select(any_of(c(join_col, setdiff(habitat_cols_keep, join_col))))
    merged <- merged %>%
      left_join(
        habitat,
        by = set_names(join_col, "ScientificName")
      )
    # Use habitat taxonomy/IUCN when placeholders are NA
    if ("Order" %in% names(merged) && all(is.na(merged$order_name))) {
      merged <- merged %>% mutate(order_name = coalesce(order_name, Order))
    }
    if ("Family" %in% names(merged) && all(is.na(merged$family_nam))) {
      merged <- merged %>% mutate(family_nam = coalesce(family_nam, Family))
    }
    if ("GSTPRLCategory" %in% names(merged) && all(is.na(merged$code))) {
      merged <- merged %>% mutate(code = coalesce(code, GSTPRLCategory))
    }
    # Coalesce PrimaryHabitat/Habitat from join (avoid .x/.y duplicates)
    if ("PrimaryHabitat.y" %in% names(merged)) {
      merged <- merged %>%
        mutate(PrimaryHabitat = coalesce(PrimaryHabitat.y, PrimaryHabitat.x)) %>%
        select(-any_of(c("PrimaryHabitat.x", "PrimaryHabitat.y")))
    }
    if ("Habitat.y" %in% names(merged)) {
      merged <- merged %>%
        mutate(Habitat = coalesce(Habitat.y, Habitat.x)) %>%
        select(-any_of(c("Habitat.x", "Habitat.y")))
    }
  }
}

# One row per species (habitat join can create duplicates)
merged <- merged %>% distinct(ScientificName, .keep_all = TRUE)
message("Final: ", nrow(merged), " unique species")

# Verify Habitat and PrimaryHabitat from habitat_sheet are in merged_dispersal
stopifnot("Habitat must be in merged_dispersal" = "Habitat" %in% names(merged))
n_habitat <- sum(!is.na(merged$Habitat))
message("Habitat from habitat_sheet: ", n_habitat, " species with non-NA Habitat")

# Save
write_csv(merged, file.path(out_dir, "merged_dispersal.csv"))
message("Saved to ", file.path(out_dir, "merged_dispersal.csv"))

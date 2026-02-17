# generate_synonym_map.R
# Generates RawData/dispersal_to_cfar_synonyms.csv from habitat (canonical), CFAR, dispersal.
# Habitat GenusSpaceSpecies = canonical taxonomy. Edit name_to_use as needed.
# Run from project root. Prerequisites: 01_import_habitat, 02_import_sharkray_mpa, 02b_import_cfar

library(tidyverse)
library(here)

habitat <- read_csv(here("RawData", "habitat_sheet.csv"), show_col_types = FALSE)
habitat_names <- habitat %>%
  filter(!is.na(GenusSpaceSpecies), nzchar(trimws(GenusSpaceSpecies))) %>%
  distinct(GenusSpaceSpecies = trimws(GenusSpaceSpecies))

cfar <- read_csv(here("RawData", "CFAR", "CFARdata_240822.csv"), show_col_types = FALSE) %>%
  filter(!is.na(CFAR)) %>%
  distinct(GenusSpaceSpecies = trimws(GenusSpaceSpecies))

dispersal <- read_csv(here("RawData", "SharkRay-MPA", "DispersalKernel_Properties.csv"), show_col_types = FALSE)
# Match 02_import_sharkray_mpa: keep rows from 27 onwards
if (nrow(dispersal) > 26) dispersal <- dispersal %>% slice(27:n())
disp_names <- dispersal %>%
  distinct(ScientificName = trimws(ScientificName)) %>%
  filter(!is.na(ScientificName), nzchar(ScientificName))

# Build cross-reference: one row per dispersal species
# habitat_name = match in habitat (GenusSpaceSpecies)
# cfar_name = match in CFAR (GenusSpaceSpecies)
# dispersal_name = name in dispersal (ScientificName)
# name_to_use = canonical name for merge (habitat when available, else blank for user to edit)
syn <- disp_names %>%
  rename(dispersal_name = ScientificName) %>%
  mutate(
    habitat_name = if_else(
      dispersal_name %in% habitat_names$GenusSpaceSpecies,
      dispersal_name,
      NA_character_
    ),
    cfar_name = if_else(
      dispersal_name %in% cfar$GenusSpaceSpecies,
      dispersal_name,
      NA_character_
    )
  )

# For dispersal names not in habitat, try to find habitat synonym (same genus, different epithet)
for (i in which(is.na(syn$habitat_name))) {
  d <- syn$dispersal_name[i]
  genus <- strsplit(d, " ")[[1]][1]
  # Habitat species with same genus
  hab_genus <- habitat_names %>%
    filter(grepl(paste0("^", genus, " "), GenusSpaceSpecies)) %>%
    pull(GenusSpaceSpecies)
  if (length(hab_genus) == 1) syn$habitat_name[i] <- hab_genus
  else if (length(hab_genus) > 1) syn$habitat_name[i] <- paste(hab_genus, collapse = " | ")
}

# For dispersal names not in CFAR, try same
for (i in which(is.na(syn$cfar_name))) {
  d <- syn$dispersal_name[i]
  genus <- strsplit(d, " ")[[1]][1]
  cfar_genus <- cfar %>%
    filter(grepl(paste0("^", genus, " "), GenusSpaceSpecies)) %>%
    pull(GenusSpaceSpecies)
  if (length(cfar_genus) == 1) syn$cfar_name[i] <- cfar_genus
  else if (length(cfar_genus) > 1) syn$cfar_name[i] <- paste(cfar_genus, collapse = " | ")
}

# name_to_use: habitat (canonical) when available, else dispersal_name as placeholder
syn <- syn %>%
  mutate(
    name_to_use = case_when(
      !is.na(habitat_name) & !grepl("\\|", habitat_name) ~ habitat_name,
      !is.na(cfar_name) & !grepl("\\|", cfar_name) ~ cfar_name,
      TRUE ~ dispersal_name
    )
  ) %>%
  select(habitat_name, cfar_name, dispersal_name, name_to_use) %>%
  arrange(dispersal_name)

write_csv(syn, here("RawData", "dispersal_to_cfar_synonyms.csv"))
message("Generated RawData/dispersal_to_cfar_synonyms.csv with ", nrow(syn), " rows")
message("Columns: habitat_name (canonical), cfar_name, dispersal_name, name_to_use")
message("Edit name_to_use to set canonical name for merge; 03_merge_data.R will use it.")

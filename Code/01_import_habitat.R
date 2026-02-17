# 01_import_habitat.R
# Import habitat data — CORRELATE OF DISPERSAL (habitat type, depth, etc.)
# Google Sheets via API
# Source: https://docs.google.com/spreadsheets/d/1ZUfb3A5_bl5giIhEPEddnQA8VNRzEZCysS5AHPh5LNk/edit?gid=878556655
#
# Options: Use archived data (existing habitat_sheet_*.csv) or re-import from Google.
# Non-interactive: set HABITAT_USE_ARCHIVED=1 to use most recent archive; 0 to re-import.
#
# HABITAT_SHOW_STRUCTURE=1 — print structure (glimpse, names, head) before saving.
# HABITAT_COLUMNS — comma-separated column names to keep; if unset, keeps all columns.
#   Must include a join column (ScientificName, species, binomial, or GenusSpaceSpecies).
#   Downstream merge (03) joins on ScientificName/species/binomial. Use GenusSpaceSpecies
#   or add ScientificName = GenusSpaceSpecies if the sheet uses that.
#
# Auth: googlesheets4. See reports/GOOGLE_SHEETS_SETUP.md for GCP_SA_KEY.

library(tidyverse)
library(googlesheets4)
library(here)

out_dir <- here("RawData")
dir.create(out_dir, showWarnings = FALSE)

# Columns to keep for downstream (03 merge). Set to NULL to keep all columns.
# Must include a join column. 03 merges on ScientificName, species, or binomial.
# If sheet uses GenusSpaceSpecies, it is copied to ScientificName when selected.
HABITAT_COLUMNS <- c(
  "ValidSpeciesForAnalysis", "Subclass", "Order", "Family", "Genus", "GenusSpaceSpecies",
  "GSTPRLCategory", "GSTPRLCriteria", "PrimaryHabitat", "Habitat", "DepthMin_m_text", "DepthMax_m_text", "area_sqkm",
  "Endemic_lessthan149246", "MaxLinearDimension_cm", "BodySizeClass", "EcomorphotypeLevel1"
)

# ---- Check for archived habitat files ----
archived <- list.files(out_dir, pattern = "^habitat_sheet.*\\.csv$", full.names = TRUE)
archived <- archived[order(file.info(archived)$mtime, decreasing = TRUE)] # newest first

# ---- Ask user: archived or re-import? ----
use_archived <- Sys.getenv("HABITAT_USE_ARCHIVED", "")
if (nzchar(use_archived)) {
  use_archived <- as.integer(use_archived) == 1L
  message("HABITAT_USE_ARCHIVED=", use_archived, " → ", if (use_archived) "use archived" else "re-import")
} else if (length(archived) > 0 && interactive()) {
  msg <- sprintf("Found %d archived habitat file(s). Use archived (1) or re-import from Google (2)? ", length(archived))
  choice <- trimws(readline(prompt = msg))
  use_archived <- choice %in% c("1", "y", "Y", "yes", "archived")
} else if (length(archived) > 0) {
  message("Non-interactive: using most recent archived file (set HABITAT_USE_ARCHIVED=0 to re-import)")
  use_archived <- TRUE
} else {
  use_archived <- FALSE
}

# ---- Helper: show structure and limit columns ----
limit_habitat_cols <- function(df) {
  if (Sys.getenv("HABITAT_SHOW_STRUCTURE", "") %in% c("1", "true", "TRUE")) {
    message("\n--- Habitat data structure ---")
    message("str():")
    str(df)
    message("\nhead():")
    print(head(df))
    message("---\n")
  }
  if (!is.null(HABITAT_COLUMNS) && length(HABITAT_COLUMNS) > 0) {
    avail <- intersect(HABITAT_COLUMNS, names(df))
    missing <- setdiff(HABITAT_COLUMNS, names(df))
    if (length(missing) > 0) {
      message("Columns not in source (skipped): ", paste(missing, collapse = ", "))
      message("  → Re-import from Google (option 2) to get full sheet with all HABITAT_COLUMNS.")
    }
    if (length(avail) == 0) {
      message("No requested columns found; keeping all columns.")
      return(df)
    }
    df <- df %>% select(all_of(avail))
    if ("GenusSpaceSpecies" %in% names(df) && !"ScientificName" %in% names(df)) {
      df <- df %>% mutate(ScientificName = GenusSpaceSpecies)
    }
    message("Keeping ", ncol(df), " of ", length(HABITAT_COLUMNS), " requested: ", paste(names(df), collapse = ", "))
    # Explicit check: which HABITAT_COLUMNS were imported vs missing
    imported <- intersect(HABITAT_COLUMNS, names(df))
    not_imported <- setdiff(HABITAT_COLUMNS, names(df))
    message("HABITAT_COLUMNS check: ", length(imported), "/", length(HABITAT_COLUMNS), " imported")
    if (length(not_imported) > 0) {
      message("  NOT imported (missing from source): ", paste(not_imported, collapse = ", "))
    }
  }
  df
}

# ---- Use archived ----
if (use_archived && length(archived) > 0) {
  source_file <- archived[1]
  dest_file <- file.path(out_dir, "habitat_sheet.csv")
  if (normalizePath(source_file) != normalizePath(dest_file)) {
    file.copy(source_file, dest_file, overwrite = TRUE)
    message("Copied ", basename(source_file), " → habitat_sheet.csv")
  } else {
    message("Using existing habitat_sheet.csv")
  }
  habitat_df <- read_csv(dest_file, show_col_types = FALSE)
  if ("MaxLinearDimension_cm" %in% names(habitat_df)) {
    habitat_df <- habitat_df %>% mutate(MaxLinearDimension_cm = as.numeric(as.character(MaxLinearDimension_cm)))
  }
  # Coerce formula-derived columns when reading from CSV (archived)
  if ("area_sqkm" %in% names(habitat_df)) {
    habitat_df <- habitat_df %>% mutate(area_sqkm = suppressWarnings(as.numeric(as.character(area_sqkm))))
  }
  habitat_df <- habitat_df %>% mutate(across(any_of(c("DepthMin_m_text", "DepthMax_m_text")), as.character))
  message(nrow(habitat_df), " rows, ", ncol(habitat_df), " cols (before limiting)")
  habitat_df <- limit_habitat_cols(habitat_df)
  write_csv(habitat_df, dest_file)
  message("Saved ", nrow(habitat_df), " rows, ", ncol(habitat_df), " cols → habitat_sheet.csv")
  invisible(habitat_df)
} else {
  # ---- Re-import from Google ----
  if (length(archived) == 0 && !interactive()) {
    message("No archived habitat data. Re-importing from Google...")
  }

  SPREADSHEET_ID <- "1ZUfb3A5_bl5giIhEPEddnQA8VNRzEZCysS5AHPh5LNk"
  SHEET <- Sys.getenv("SHEET_NAME", "1")
  if (grepl("^[0-9]+$", SHEET)) SHEET <- as.integer(SHEET)

  sa_path <- Sys.getenv("GCP_SA_KEY")
  if (nzchar(sa_path) && file.exists(sa_path)) {
    gs4_auth(path = sa_path, scopes = "https://www.googleapis.com/auth/spreadsheets.readonly")
  } else {
    gs4_auth(scopes = "https://www.googleapis.com/auth/spreadsheets.readonly")
  }

  message("Reading habitat sheet via Google Sheets API...")
  habitat_df <- read_sheet(SPREADSHEET_ID, sheet = SHEET)
  message(nrow(habitat_df), " rows, ", ncol(habitat_df), " cols (raw)")
  if ("MaxLinearDimension_cm" %in% names(habitat_df)) {
    habitat_df <- habitat_df %>% mutate(MaxLinearDimension_cm = as.numeric(as.character(MaxLinearDimension_cm)))
  }
  # VLOOKUP/formula columns come as list (one value per cell); flatten to proper type
  flatten_list_col <- function(x, to = c("numeric", "character")) {
    to <- match.arg(to)
    purrr::map(x, function(.x) {
      if (length(.x) > 0 && !is.na(.x[[1]])) {
        if (to == "numeric") as.numeric(.x[[1]]) else as.character(.x[[1]])
      } else {
        if (to == "numeric") NA_real_ else NA_character_
      }
    }) %>% unlist()
  }
  formula_cols_numeric <- c("area_sqkm")
  formula_cols_char <- c("DepthMin_m_text", "DepthMax_m_text")
  for (col in formula_cols_numeric) {
    if (col %in% names(habitat_df) && is.list(habitat_df[[col]])) {
      habitat_df[[col]] <- flatten_list_col(habitat_df[[col]], "numeric")
      message("Flattened ", col, " (formula column) to numeric")
    }
  }
  for (col in formula_cols_char) {
    if (col %in% names(habitat_df) && is.list(habitat_df[[col]])) {
      habitat_df[[col]] <- flatten_list_col(habitat_df[[col]], "character")
      message("Flattened ", col, " (formula column) to character")
    }
  }

  # Show structure and limit columns
  habitat_df <- limit_habitat_cols(habitat_df)

  # Save with date/time stamp (full or limited depending on HABITAT_COLUMNS)
  ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  stamped_file <- file.path(out_dir, paste0("habitat_sheet_", ts, ".csv"))
  write_csv(habitat_df, stamped_file)
  message("Saved archive: ", stamped_file)

  # Also save as habitat_sheet.csv for merge script
  dest_file <- file.path(out_dir, "habitat_sheet.csv")
  write_csv(habitat_df, dest_file)
  message("Saved ", nrow(habitat_df), " rows, ", ncol(habitat_df), " columns → ", dest_file)
  invisible(habitat_df)
}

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

out_dir <- "RawData"
dir.create(out_dir, showWarnings = FALSE)

# Columns to keep for downstream (03 merge). Set to NULL to keep all columns.
# Must include a join column. 03 merges on ScientificName, species, or binomial.
# If sheet uses GenusSpaceSpecies, it is copied to ScientificName when selected.
HABITAT_COLUMNS <- c("GenusSpaceSpecies", "PrimaryHabitat", "Habitat", "DepthMin_m_num", "DepthMax_m_num",
  "Endemic_lessthan149246", "MaxLinearDimension_cm", "BodySizeClass", "EcomorphotypeLevel1")

# ---- Check for archived habitat files ----
archived <- list.files(out_dir, pattern = "^habitat_sheet.*\\.csv$", full.names = TRUE)
archived <- archived[order(file.info(archived)$mtime, decreasing = TRUE)]  # newest first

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
    message("Columns: ", paste(names(df), collapse = ", "))
    print(dplyr::glimpse(df))
    message("\nFirst 5 rows:")
    print(head(df, 5))
    message("---\n")
  }
  if (!is.null(HABITAT_COLUMNS) && length(HABITAT_COLUMNS) > 0) {
    avail <- intersect(HABITAT_COLUMNS, names(df))
    missing <- setdiff(HABITAT_COLUMNS, names(df))
    if (length(missing) > 0) message("Columns not in sheet (skipped): ", paste(missing, collapse = ", "))
    if (length(avail) == 0) {
      message("No requested columns found; keeping all columns.")
      return(df)
    }
    df <- df %>% select(all_of(avail))
    if ("GenusSpaceSpecies" %in% names(df) && !"ScientificName" %in% names(df)) {
      df <- df %>% mutate(ScientificName = GenusSpaceSpecies)
    }
    message("Limiting to ", ncol(df), " columns: ", paste(names(df), collapse = ", "))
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

# Habitat Data Source

**Issue #1: Import habitat sheet (canonical source unclear)**

Habitat data is sourced from a **Google Sheet** (not the IUCN API):

https://docs.google.com/spreadsheets/d/1ZUfb3A5_bl5giIhEPEddnQA8VNRzEZCysS5AHPh5LNk/edit?gid=878556655#gid=878556655

- **Script:** `Code/01_import_habitat.R` uses googlesheets4 to read the sheet and save to `RawData/habitat_sheet.csv`
- **Merge:** `03_merge_data.R` left-joins habitat when `habitat_sheet.csv` exists; PrimaryHabitat, Habitat and related fields are missing for all species if the file is absent
- **Access:** Per [GOOGLE_SHEETS_SETUP.md](GOOGLE_SHEETS_SETUP.md)—service account JSON key required; share the sheet with that account's email
- **Archived vs re-import:** Interactive runs prompt to use archived (`habitat_sheet_YYYYMMDD_HHMMSS.csv`) or re-import. Non-interactive: `HABITAT_USE_ARCHIVED=1` uses most recent archive; `0` forces re-import

**Open:** Confirm whether this Google Sheet is the canonical habitat source vs IUCN/FishBase; document any mapping to PrimaryHabitat/Habitat categories.

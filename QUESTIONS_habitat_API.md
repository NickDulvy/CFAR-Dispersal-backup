# Habitat Data Source

**Issue #1: Import habitat sheet**

Habitat data is sourced from a **Google Sheet** (not the IUCN API):

https://docs.google.com/spreadsheets/d/1ZUfb3A5_bl5giIhEPEddnQA8VNRzEZCysS5AHPh5LNk/edit?gid=878556655#gid=878556655

The script `Code/01_import_habitat.R` uses the **Google Sheets API** (googlesheets4) to read the sheet and save to `RawData/habitat_sheet.csv`. The merge script (`03_merge_data.R`) joins habitat to dispersal data when this file exists.

**Access:** Configure API credentials per [GOOGLE_SHEETS_SETUP.md](GOOGLE_SHEETS_SETUP.md). Provide a service account JSON key and share the sheet with that account’s email.

**Archived vs re-import:** On run, the script asks: use archived (`habitat_sheet_YYYYMMDD_HHMMSS.csv`) or re-import from Google? New imports are saved with a date/time stamp. Non-interactive: `HABITAT_USE_ARCHIVED=1` uses most recent archive; `0` forces re-import.

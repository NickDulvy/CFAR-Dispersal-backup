# Google Sheets API Setup

The habitat import script uses the **googlesheets4** package to read your private Google Sheet. Choose one auth method.

---

## Option A: Service Account (recommended for scripts)

No browser prompts. Best for automated runs.

### 1. Create a Google Cloud project & enable APIs

1. Go to [Google Cloud Console](https://console.cloud.google.com/)
2. Create a project or select one
3. Enable **Google Sheets API**: APIs & Services → Library → search "Google Sheets API" → Enable

### 2. Create a service account

1. APIs & Services → Credentials → Create Credentials → Service Account
2. Name it (e.g. `cfar-dispersal-sheets`)
3. Skip optional steps → Done
4. Click the new service account → Keys tab → Add Key → Create new key → JSON → Download
5. Save the JSON file somewhere safe (e.g. `~/.config/gcp/cfar-dispersal-sa.json`)

### 3. Share the Google Sheet with the service account

1. Open your [habitat sheet](https://docs.google.com/spreadsheets/d/1ZUfb3A5_bl5giIhEPEddnQA8VNRzEZCysS5AHPh5LNk/edit?gid=878556655)
2. Share → Add people → paste the **service account email** (e.g. `cfar-dispersal-sheets@your-project.iam.gserviceaccount.com`)
3. Give it **Viewer** access → Send

### 4. Configure the key path

Create or edit `.Renviron` in the project root (or in your home directory):

```
GCP_SA_KEY=/path/to/your-service-account.json
```

**Do not commit** the JSON file or `.Renviron` to git. They are in `.gitignore`.

---

## Option B: OAuth (browser sign-in)

One-time sign-in, then credentials are cached.

1. Install: `install.packages("googlesheets4")`
2. Run `Code/01_import_habitat.R` — a browser will open for Google sign-in
3. Approve access — credentials are cached for future runs

---

## Archived vs re-import

When run, the script looks for existing `habitat_sheet_*.csv` files in RawData. If found:

- **Interactive:** Prompts: "Use archived (1) or re-import from Google (2)?"
- **Non-interactive:** Uses most recent archive. Set `HABITAT_USE_ARCHIVED=0` to force re-import.

New imports are saved as `habitat_sheet_YYYYMMDD_HHMMSS.csv` and copied to `habitat_sheet.csv` for the merge script.

## Verify

```r
# From R in project root
source("Code/01_import_habitat.R")
# Creates RawData/habitat_sheet.csv (and habitat_sheet_*.csv when re-importing)
```

---

## Troubleshooting

| Error | Fix |
|-------|-----|
| `GCP_SA_KEY` not found | Add path to `.Renviron`, restart R |
| 403 / Permission denied | Share the sheet with the service account email |
| Wrong sheet | Set `SHEET_NAME="YourTabName"` in `.Renviron` if habitat is not the first tab |

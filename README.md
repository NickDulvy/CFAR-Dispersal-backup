# CFAR-Dispersal

## Analytical Focus

**Primary aim:** Understand patterns and correlates of dispersal in chondrichthyans (sharks and rays).

- **Outcome:** Dispersal (mean dispersal distance, km) and its variation across species
- **Correlates examined:**
  - **Ecology:** Habitat (DemersPelag), body size (Length), longevity
  - **Taxonomy:** Order, family (random effects)
  - **Methodology:** Tag type (mark-recapture, passive, satellite) — critical to control for
  - **Conservation:** IUCN status, CFAR index, Vulnerability
- **Key questions:** How does dispersal vary by habitat, size, and risk? Is method confounding present?

## Structure

| Folder | Purpose |
|--------|---------|
| `Code/` | R scripts for import, merge, EDA, and modelling |
| `RawData/` | Source data (habitat, SharkRay-MPA) |
| `ProcessedData/` | Merged analysis-ready datasets (includes CFAR from shark-CFAR-journey) |
| `Figures/` | Plots and visualisations |

**Issues:** See [ISSUES.md](ISSUES.md). Copy-paste format for GitHub: [ISSUES_GITHUB.md](ISSUES_GITHUB.md).

## Pipeline

1. **Import habitat sheet** – Habitat data from [Google Sheet](https://docs.google.com/spreadsheets/d/1ZUfb3A5_bl5giIhEPEddnQA8VNRzEZCysS5AHPh5LNk/edit?gid=878556655)
2. **Import SharkRay-MPA data** – From [RossDwyer/SharkRay-MPA](https://github.com/RossDwyer/SharkRay-MPA)
2b. **Import CFAR data** – From shark-CFAR-journey repo (`CFARdata_240822.csv`)
3. **Merge data** – Combine; retain complete cases with CFAR only (~457 species)
4. **Exploratory EDA** – Explore distributions and relationships
5. **Mixed effects model** – Dispersal modelling

## Setup

```r
# R packages used
install.packages(c("tidyverse", "lme4", "httr", "googlesheets4"))
```

**Habitat import (Google Sheets):** See [GOOGLE_SHEETS_SETUP.md](GOOGLE_SHEETS_SETUP.md) to configure API access. You’ll need a service account JSON key and to share the sheet with that account.

## Run pipeline

```r
setwd("path/to/CFAR-Dispersal")
source("Code/01_import_habitat.R")   # requires Google API setup first
source("Code/02_import_sharkray_mpa.R")
source("Code/02b_import_cfar.R")     # requires shark-CFAR-journey repo locally
source("Code/03_merge_data.R")
source("Code/04_eda.R")
source("Code/05_mixed_effects_model.R")
```

**One-command run:**

```r
source("Code/run_all.R")
# Or: Rscript Code/run_all.R
```

Runs 02 → 02b → 01 (optional) → 03 → 04 → 05.

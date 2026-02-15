# CFAR-Dispersal

Patterns and correlates of dispersal in chondrichthyans (sharks and rays), with emphasis on conservation status (CFAR, IUCN) and methodological considerations.

---

## Analytical aims

**Primary question:** What drives variation in dispersal distance across shark and ray species, and how does this relate to conservation prioritisation?

- **Outcome:** Mean dispersal distance (km), log-transformed for modelling
- **Correlates:**
  - **Ecology** — Habitat (DemersPelag, PrimaryHabitat, Habitat), body size (Length, MaxLinearDimension_cm, BodySizeClass), depth range (DepthMin/Max), endemism, ecomorphotype
  - **Methodology** — Tag type (mark-recapture, passive, satellite), included to control confounding
  - **Conservation** — CFAR index, IUCN status

**Key questions:**
1. How does dispersal vary by habitat and body size?
2. Does tag methodology bias dispersal estimates (method confounding)?
3. Do higher-risk species (CFAR, IUCN) show systematically different dispersal?
4. Is dispersal predictable enough to inform conservation planning for Data Deficient species?

---

## Analysis sequence

The pipeline follows a standard data → explore → model workflow:

```
Import (01, 02, 02b)  →  Merge (03)  →  EDA (04)  →  Models (05)  →  Report
```

### 1. Import (data acquisition)

| Script | Data | Purpose |
|--------|------|---------|
| `02_import_sharkray_mpa.R` | SharkRay-MPA (dispersal, IUCN status, range area) | Dispersal estimates and IUCN metadata |
| `02b_import_cfar.R` | shark-CFAR-journey (`CFARdata_240822.csv`) | CFAR conservation index |
| `01_import_habitat.R` | Google Sheet or archived CSV | Optional; PrimaryHabitat, Habitat, DepthMin/Max, Endemic, MaxLinearDimension, BodySizeClass, Ecomorphotype |

Dispersal comes from fitted kernels (DispersalKernel_Properties) and web estimates (IUCNFishbaseWebDispersal). CFAR and habitat extend the merge; habitat is optional.

### 2. Merge (03)

- Joins dispersal, CFAR, IUCN area, and habitat (if present)
- **Retains complete cases with CFAR only** — species with non-missing CFAR (~457 species)
- One row per species (`distinct(ScientificName)`)

This defines the analysis universe: species with CFAR values and dispersal/IUCN data.

### 3. EDA (04)

Exploratory analysis to:

- **Audit data** — Missingness, coverage, range checks
- **Describe distributions** — Dispersal by habitat (DemersPelag, PrimaryHabitat, Habitat, BodySizeClass, EcomorphotypeLevel1), IUCN, tag method
- **Composition tables** — Habitat, depth (DepthMin/Max), endemism (from 01 import)
- **Screen correlates** — Bivariate plots (dispersal vs length, area, CFAR, MaxLinearDimension, depth)
- **Assess method confounding** — Does ecology differ by tag type?
- **Check multicollinearity** — Predictor correlation matrix
- **Cluster analysis** — K-means and hierarchical clustering on dispersal, length, area, CFAR, MaxLinearDimension, depth; elbow plot, dendrogram, ecological profiles per cluster

Outputs: tables in `ProcessedData/analytical/`, figures in `Figures/`, and `analytic_dataset.csv` for modelling.

### 4. Mixed-effects models (05)

Quantifies associations with **log(dispersal + 1)** while:

- Controlling for **tag method** (primary_method)
- Accounting for **taxonomic non-independence** via random effect `(1 | family_nam)`

**Model sequence:**

- **m1 (full):** log_Length + DemersPelag + primary_method + (1|family)
- **m2 (minimal):** log_Length + primary_method + (1|family)
- **m3:** m1 + scale(CFAR)
- **m4:** m1 + habitat (BodySizeClass or MaxLinearDimension)

VIF checks and diagnostic plots (residuals, Q-Q, actual vs predicted, coefficients) are produced for each model.

### 5. Report

`reports/Report.Rmd` embeds all figures in order with explanatory text. Render to HTML (from project root):

```r
rmarkdown::render("reports/Report.Rmd")
```

---

## Project structure

| Folder | Purpose |
|--------|---------|
| `Code/` | Import, merge, EDA, and modelling scripts |
| `RawData/` | Source data (habitat, SharkRay-MPA) |
| `ProcessedData/merged/` | Outputs from scripts 01–03 (merged_dispersal.csv) |
| `ProcessedData/analytical/` | Outputs from EDA (04) and models (05) |
| `Figures/` | Plots (timestamped) |
| `reports/` | Markdown docs, Report.Rmd; rendered Report.html |

**Docs:** [reports/ISSUES.md](reports/ISSUES.md) — limitations; [reports/ISSUES_GITHUB.md](reports/ISSUES_GITHUB.md) — GitHub issues.

---

## Setup

```r
install.packages(c("tidyverse", "lme4", "httr", "googlesheets4", "performance", "rmarkdown"))
```

**Habitat (Google Sheets):** See [reports/GOOGLE_SHEETS_SETUP.md](reports/GOOGLE_SHEETS_SETUP.md). Requires service account JSON and sheet shared with that account.

**CFAR:** `02b_import_cfar.R` expects shark-CFAR-journey repo locally; update path as needed.

---

## Run pipeline

**PI (full pipeline):** Import → Merge → EDA → Models → Report
```r
setwd("path/to/CFAR-Dispersal")
source("Code/PIrun_all.R")
```

**Collaborators:** Use existing `ProcessedData/merged/merged_dispersal.csv` (from PI). Skips import/merge.
```r
setwd("path/to/CFAR-Dispersal")
source("Code/Collaborator_run_all.R")
# Also works from Code/ or ProcessedData/ subdirectories
```

**Stepwise (PI):**
```r
source("Code/02_import_sharkray_mpa.R")
source("Code/02b_import_cfar.R")
source("Code/01_import_habitat.R")   # optional
source("Code/03_merge_data.R")
source("Code/04_eda.R")
source("Code/05_mixed_effects_model.R")
```

Order: 02 → 02b → 01 (optional) → 03 → 04 → 05. Both pipelines render `reports/Report.Rmd` automatically.

**Development:** When adding or changing analysis steps, update both `PIrun_all.R` and `Collaborator_run_all.R` so they stay in sync.

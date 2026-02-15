# Issues and Limitations

*Last updated after pipeline modifications: CFAR complete-case merge, IUCN colours, habitat optional import.*

---

## 1. Data sources and coverage

**1.1 Habitat import (Google Sheets)**  
Habitat data comes from a Google Sheet, not the IUCN API. The script `01_import_habitat.R` uses googlesheets4 to read the sheet and write `RawData/habitat_sheet.csv`. Access requires a service account JSON key and the sheet shared with that account (see GOOGLE_SHEETS_SETUP.md). On run, the script prompts: use an archived file (`habitat_sheet_YYYYMMDD_HHMMSS.csv`) or re-import from Google. For non-interactive runs: `HABITAT_USE_ARCHIVED=1` uses the most recent archive; `0` forces a new import.

**1.2 Merge: CFAR complete cases only**  
The merge (`03_merge_data.R`) keeps only species with non-missing CFAR, leading to ~457 species. One row per species via `distinct(ScientificName)`. Habitat is optional; if `habitat_sheet.csv` is absent, the merge still runs (demersal/pelagic etc. will be missing for all).

**1.3 Dispersal coverage**  
Of the merged species, only ~50 have non-missing `dispersal_mean` (from DispersalKernel_Properties or IUCNFishbaseWebDispersal). The remainder lack fitted dispersal estimates. Mixed-effects models use this subset and require complete cases for Length, DemersPelag, and primary_method.

**1.4 CFAR source**  
CFAR is imported from `shark-CFAR-journey/Data/Data_Raw/CFARdata_240822.csv` via `02b_import_cfar.R`. Coverage and values depend on that external repo; temporal alignment with dispersal/IUCN data is not guaranteed.

---

## 2. Methodological issues

**2.1 Tag method confounding**  
Species studied with satellite vs. mark-recapture vs. passive tags may differ in ecology (habitat, size, vulnerability). The `primary_method` variable is therefore a potential confounder and is included in all mixed-effects models. Interpretation should treat method differences as both methodological and possibly ecological.

**2.2 primary_method inference**  
When multiple tag types are present, `primary_method` is inferred by hierarchy (tag_type > satellite > mark_recap > passive). Species with more than one method may be misclassified. The EDA reports consistency between `tag_type` and inferred method; flag any mismatches before modelling.

**2.3 IUCN and temporal mismatch**  
IUCN status (`code`) is from Chondrichthyan_IUCNstatus.csv (SharkRay-MPA). Dispersal estimates may come from different time periods. Red List assessments change over time; mismatches between status and dispersal context are possible.

---

## 3. Missingness and model scope

**3.1 High missingness**  
Among merged species (N≈457): `dispersal_mean` ~89% missing; `LongevityWild` ~89% missing; `Length` ~11% missing. DemersPelag, area, code, CFAR, and Vulnerability have low missingness in the merged dataset. Multivariable models drop incomplete rows; effective sample size is substantially smaller than 457.

**3.2 Model sample size**  
Mixed-effects models (05) use species with non-missing `log_dispersal_mean`, `log_Length`, DemersPelag, and `primary_method`. With ~50 species with dispersal, model stability and singular random-effect fits should be checked; the scripts fall back to `lm()` when family random effects are singular.

---

## 4. Analytical choices

**4.1 IUCN in models**  
IUCN status (threatened vs. non-threatened) is not included in the main model set due to potential collinearity with Vulnerability. It can be added if desired; interpret alongside collinearity diagnostics.

**4.2 Figure colour palette**  
IUCN threat categories in plots use the official Red List hex colours (see `iucn_colours` in 04_eda.R). The threatened vs. non-threatened plot uses LC (green) and CR (red) for consistency.

---

## 5. Open questions

- **Habitat source:** Clarify whether the Google Sheet is the canonical habitat source vs. IUCN/FishBase; document any transformations or mapping to DemersPelag.
- **Dispersal definition:** DispersalKernel vs. IUCNFishbaseWebDispersal may use different definitions; confirm what `dispersal_mean` represents in each source.
- **CFAR updates:** Plan for updating CFAR when new versions of shark-CFAR-journey are released.

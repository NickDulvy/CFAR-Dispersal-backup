# GitHub Issues — Copy-paste format

Five issues; one per section. Paste each block into a new GitHub issue.

---

## Issue 1

**Title:** `Data sources and coverage`

**Body:**
```markdown
**Run order:** `02` → `02b` → `01` (optional) → `03` → `04` → `05` (or `PIrun_all.R`). Collaborators: use `Collaborator_run_all.R` with `ProcessedData/merged/merged_dispersal.csv`.

**Sources:**
- Dispersal: SharkRay-MPA (IUCNFishbaseWebDispersal, DispersalKernel_Properties)
- CFAR: shark-CFAR-journey `CFARdata_240822.csv` via `02b_import_cfar.R`; coverage depends on external repo
- IUCN/area: Chondrichthyan_IUCNstatus.csv (SharkRay-MPA)
- Habitat: Google Sheet via googlesheets4 (see GOOGLE_SHEETS_SETUP.md). Optional; if absent, DemersPelag missing for all. Non-interactive: `HABITAT_USE_ARCHIVED=1` or `0`

**Merge (03):** Complete cases with CFAR only; `distinct(ScientificName)`. ~457 species; ~50 with non-missing `dispersal_mean`. Models use this subset.
```

---

## Issue 2

**Title:** `Methodological caveats: tag confounding and IUCN mismatch`

**Body:**
```markdown
**Tag method confounding:** Species with satellite vs mark-recapture vs passive tags may differ in ecology (habitat, size, vulnerability). `primary_method` is included as a confounder in all mixed-effects models.

**primary_method inference:** When multiple tag types are present, inferred by hierarchy: tag_type > satellite > mark_recap > passive. May misclassify mixed-method species. EDA reports consistency with `tag_type`; flag mismatches before modelling.

**IUCN temporal mismatch:** Status from Chondrichthyan_IUCNstatus.csv. Dispersal estimates may come from different periods. Red List assessments change over time.
```

---

## Issue 3

**Title:** `Missingness and model sample size`

**Body:**
```markdown
**Missingness (N≈457):** dispersal_mean ~89%; LongevityWild ~89%; Length ~11%. CFAR, code, area, DemersPelag low missingness (complete-case merge for CFAR).

**Model scope:** Mixed-effects models (`05_mixed_effects_model.R`) require complete cases for log_dispersal_mean, log_Length, DemersPelag, primary_method. Effective N ~50.

**Singular fits:** Scripts fall back to `lm()` when family random effects are singular.
```

---

## Issue 4

**Title:** `Analytical choices: IUCN excluded, figure colours`

**Body:**
```markdown
**IUCN in models:** Threatened vs non-threatened not included due to collinearity with Vulnerability. Can add with collinearity diagnostics.

**Figure palette:** IUCN threat categories use official Red List hex colours (`iucn_colours` in 04_eda.R). Threatened vs non-threatened plot uses LC (green) and CR (red).
```

---

## Issue 5

**Title:** `Open questions for future work`

**Body:**
```markdown
- **Habitat source:** Clarify whether Google Sheet is canonical vs IUCN/FishBase; document mapping to DemersPelag.
- **Dispersal definition:** DispersalKernel vs IUCNFishbaseWebDispersal may differ; confirm what `dispersal_mean` represents in each.
- **CFAR updates:** Plan for updating when shark-CFAR-journey releases new versions.
```

# dispersal_to_cfar_synonyms.csv

Cross-reference of species names across three sources. **Habitat sheet is canonical** (GenusSpaceSpecies).

| Column | Description |
|--------|-------------|
| `habitat_name` | Name in habitat sheet (GenusSpaceSpecies) — canonical taxonomy |
| `cfar_name` | Name in CFAR data |
| `dispersal_name` | Name in dispersal kernel (DispersalKernel_Properties) |
| `name_to_use` | Canonical name for merge — edit to resolve mismatches |

**Regenerate:** Run `Rscript Code/generate_synonym_map.R` after updating habitat, CFAR, or dispersal data.

**Edit:** Set `name_to_use` to the canonical (habitat) name when names differ. Rows where `name_to_use` differs from `dispersal_name` are applied during merge (03_merge_data.R).

# diet

Data and code to produce the SAR diet matrix.

Turns the SAR Ecopath diet workbook (FWC-FWRI, *Master File for South Atlantic
EcoPath Diet Matrix Data 139 groups.xlsx*) into a small relational database of
predators, prey and diet records, assigns them to the full SAR model groups and
the SAR MICE 2.02 groups, and fits MICE diet compositions with the Dirichlet
method of the WFS-FEM diet workflow (`WFS-FEM/diet/4_FitDietDirichlet2_WFS.R`).

## Run

From the repo root, with R 4.4.3 (needs `readxl`, `taxize`, `compositions`,
`reshape2`, `openxlsx`):

| step | script | does |
|---|---|---|
| 1 | `1_FlattenWorkbook.R` | workbook (one sheet per study) -> `SAR_diet_flat.csv`, one row per predator x prey item |
| 2 | `2_BuildTables.R` | flat file -> keyed tables in `SAR_diet_db/` (offline) |
| 3 | `3_PreyTaxonomy.R` | optional, online: taxize prey with no taxonomy (cached, resumable); then re-run step 2 |
| 4 | `4_FitDietDirichlet.R` | Dirichlet fit by MICE predator group -> `SAR DietMaster <date>.xlsx`, plots, Dirichlet dataset |

`paths.R` holds every path. Source data and outputs live on the SAR EwE UF
OneDrive (`ClimateModel/diet`, `ClimateModel/species list`); set
`SAR_CLIMATE_DIR` if yours is elsewhere. Step 2 also reads the WFS prey
taxonomy from a `WFS-FEM` clone beside `SAR-EwE` (or `WFS_DIET_DIR`).
`NBOOT=200` gives a quick test fit.

## Tables (`ClimateModel/diet/SAR_diet_db/`)

| table | primary key | foreign keys | one row per |
|---|---|---|---|
| `sar_mice_groups.csv` | `modnumber` | | MICE 2.02 group; plus 51 import, 91-95 unidentified (UI) prey, 98 not prey, 99 not included |
| `sar_full_groups.csv` | `fullnum` | `modnumber` | full SAR model group (*Full to Mice.xlsx*) |
| `sar_predator.csv` | `predpk` | `pd.fullnum`, `pd.modnumber` | predator diet entry (sheet x predator x study) |
| `sar_prey.csv` | `preyid` (`preyitem` unique) | `py.fullnum`, `py.modnumber` | unique prey item, with taxonomy and its usual group |
| `sar_predprey.csv` | `dietid` | `predpk`, `preyid` | diet record; columns of WFS *FishDietDataset_with groups* |
| `sar_data_dictionary.csv` | | | column descriptions |

`pd.`/`py.` columns are the predator/prey group assignments; `modnumber` is
MICE (used by the fit), `fullnum` is the full model.

## Lookups kept here (`data/`)

- `sar_predator_overrides.csv` - predator scientific name, full group, and an
  optional forced MICE group (`pd_modnumber`, e.g. to set a stanza) per sheet x predator
- `sar_prey_group_fixes.csv` - FWRI prey group names (typos, "UNGROUPED ...")
  -> full group or UI/import/not prey

## Known issues

- Predator stanzas: only the SEAMAP sheets give sizes; otherwise the sheet name
  (juvenile/adult/age 0) decides, else the oldest stanza. Prey of stanza
  species go to the youngest stanza.
- Most MICE predator groups have only 1-3 studies; the Dirichlet MLE is
  unstable there (use WtAvg), and single-study groups are copied, not fitted
  (see the `n_entries` sheet).
- Weights (location, diet type, sample size) in `4_FitDietDirichlet.R` are
  placeholders.
- UI prey still need redistributing (as WFS `5_AssignUIprey.R`).
- About 700 prey names have no taxonomy (common or descriptive names).

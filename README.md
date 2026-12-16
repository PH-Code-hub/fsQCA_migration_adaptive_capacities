# fsQCA_migration_adaptive_capacities

# Internal migration and climate risk

Replication code for the study of internal migration, adaptive capacity and destination climate risk in Australia (2010–2023), using fuzzy set qualitative comparative analysis (fsQCA).

## Requirements and data

Use the R and package versions from the original analysis environment. Required packages: `dplyr`, `readxl`, `writexl`, `QCA`, `readr`, `tidyr`, `haven` and `tidyselect` (including their dependencies). The scripts record `sessionInfo()` in the output directory. Install missing packages if necessary; installing current versions does not guarantee exact replication.

Place the original, unchanged inputs in `data/`:

```text
data/
  fsqca_input.xlsx                 # Processed_data sheet
  risk_summary.xlsx                # Original first sheet and risk_summary sheet
  ABS_REGIONAL_LGA_2021.csv         # Original ABS file for sensitivity analysis S25
  HILDA/Stata Combined Data Files/
    Combined_a230u.dta ... Combined_w230u.dta
```

The processed input and risk summary must first be generated using the original upstream data preparation workflow. That workflow and the underlying restricted data are not included in this package. HILDA Release 23 requires authorized access. Obtain the original climate risk data through the applicable access arrangements. The post-analysis also uses the ABS June 2026 CPI workbook (`6401017.xlsx`); it downloads the original URL by default.

## Run the analysis

Open a terminal in the repository root. If the raw risk column in the original risk workbook is not named `risk_raw`, set `MIGRATION_RISK_RAW_COLUMN` privately to its exact existing column name before running. Do not alter values or select a different risk series.

```sh
Rscript fsQCA_final_code.R
Rscript post_result_analysis_final.R
```

The first script implements manuscript Steps 1–7, including the baseline and 33 sensitivity specifications. The second uses its saved calibrated data and solution specification for supplementary analysis (Step 6). Both write results to `outputs/`.

Optional environment variables: `MIGRATION_PROJECT_ROOT`, `MIGRATION_INPUT_DIR`, `MIGRATION_OUTPUT_DIR`, `MIGRATION_HILDA_DIR`, and `MIGRATION_CPI_FILE` (path to the exact archived CPI workbook). Use absolute paths for overrides. Do not commit machine-specific settings.

## Condition names

| Manuscript condition | Acronym | Stable code identifier |
|---|---|---|
| Latent capacity | LC | `CAPITALS` |
| Climate threat | TH | `THREAT` |
| Risk appraisal | RA | `THREAT_APPRAISAL` |
| Coping appraisal | CA | `COPING_CAPACITY` |
| Origin socioeconomic opportunity | OSO | `ORIGIN_OPPORTUNITY` |
| Destination socioeconomic opportunity | DSO | `DESTINATION_OPPORTUNITY` |
| Geographical proximity | PROX | `PROXIMITY` |

Existing identifiers, output filenames, sheet names and sensitivity labels are retained to preserve compatibility with the original results. The baseline uses `n.cut = 70`, `incl.cut = 0.85` and `pri.cut = 0.65`. S1 and S2 recalibrate the destination outcome only; the origin climate threat retains its baseline anchors.



Keep all input data, calibrated and case-level records, workbooks, intermediate files and logs private. Do not publish restricted data or derived outputs without the required permissions and disclosure checks. Only publish code and documentation you are authorized to release.

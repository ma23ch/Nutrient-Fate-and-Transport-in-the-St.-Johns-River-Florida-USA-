# St. Johns River nutrient trends

**ECOLIND-62759 · Analysis files for the first revision (R1) and verification for the second revision (R2)**

For the manuscript results, open [release ECOLIND-62759-R2-v2](https://github.com/ma23ch/Nutrient-Fate-and-Transport-in-the-St.-Johns-River-Florida-USA-/releases/tag/ECOLIND-62759-R2-v2) and download the attached **ECOLIND-62759-R2-v2.zip**. The automatic source-code downloads contain the repository snapshot. The separately attached ZIP holds the saved analyses.

The [earlier repository snapshot](https://github.com/ma23ch/Nutrient-Fate-and-Transport-in-the-St.-Johns-River-Florida-USA-/tree/ee5d350f0982abb9b4f32e1878e40e6de09b330b) preserves preliminary and supporting files. In particular, `RerunWRTDS1` includes incomplete interval exports and `RerunWRTDS2/Models` contains three Rockledge TN comparisons. Use the release asset for all 108 retained comparisons.

## Check the archived results

Extract the ZIP into a short, writable directory. Open a terminal in the extracted directory containing `SHA256SUMS.txt` and `Verification`. Use a working copy because the Python check regenerates two verification tables.

1. Check the 1,777 files against the manifest with `sha256sum -c SHA256SUMS.txt` on systems with GNU Coreutils.
2. Run the following command with Python 3.12, NumPy and pandas installed. Leave assertions enabled. The check reads archived results without fitting new models.

```sh
python -B Verification/verify_records.py
```

3. To inspect the saved distributions and censoring differences directly with base R, run the following commands from the same directory.

```sh
Rscript Verification/check_intervals.R
Rscript Verification/audit_censoring.R
```

The checks cover 108 retained comparisons and 3,767 site–nutrient–date records. The saved WRTDS fits and the working files differ in censoring status for 40 Jacksonville TP records and one Sanford TKN record. The WRTDStidal flags agree with the working files. See `Verification/Qualifier_Disagreements_by_Date.csv`.

## Locate the inputs and results

Paths below are relative to the extracted release asset. Its own README gives the full table and figure index, package versions and rerun instructions.

| Manuscript result | Archived files |
| --- | --- |
| Table 1 and Figures 5–7, S1–S12 | `WRTDS/Rerun_20261024_004348/Models/` has 12 folders. Each contains the model-ready inputs in `exact_model_inputs.rds` and the saved fit in `EGRET_fitted_eList.rds`. The two censoring counts are tabulated separately in `Verification/Censoring_Counts_All12.csv`. |
| Tables 2–4 | `WRTDS/Rerun_20261026_174927/Supported_Comparisons_20261027_154849/` contains the retained estimates and the Rockledge exclusion audit. |
| Bootstrap intervals | `Verification/Change_intervals.csv` maps each comparison to its saved distribution under `WRTDS/Rerun_20261026_174927/Models/`. Metadata accompany the distributions. The 108 comparisons include 105 with 100 valid replicates and three Rockledge TN comparisons with 1,000 each. |
| Figures 8–9, S13–S22 and Table S6 | `WRTDStidal/20261104_065915_34880/` includes the 12 saved fits, 16 input snapshots, settings and model audits. |
| Table S5 | `Verification/Table_S5_Reported.csv` and `Verification/Table_S5_Baseline_Comparison.csv` document the reported sensitivity results and the baseline check. |
| R2 follow-up analyses | `Verification/` contains the comparison checks. `Descriptive_R2/` contains the revised descriptive analyses. |

## Scripts and limits of verification

The bootstrap run identifies `WRTDS/Scripts/StJohns_WRTDS_All12_ReviewerRevision_v16_Targeted_Jitter.R`. The recovered WRTDS point-fit script and the WRTDStidal workflow lack execution-time script checksums, so their exact historical versions cannot be confirmed. The saved inputs and model objects provide the reference for checking the reported results. The original Jacksonville TP source CSV matching the WRTDS checksum was unavailable. The model-ready sample is preserved.

The original paired reverse-flow script and alternate fits for Table S5 were unavailable. Of 24 baseline entries, 19 agreed with calculations from the archived annual values at two decimal places. The largest absolute difference was 0.37 percentage points. The checks do not reproduce the alternate scenario.

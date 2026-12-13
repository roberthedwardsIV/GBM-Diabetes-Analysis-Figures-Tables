# Supplementary Figure 3 audit

Run from the repository root with Python 3.10+ and `openpyxl` installed.

```sh
python3 Code/Revision_1/audit_mri.py
```

## Eligibility and linkage

- `Diabetics.xlsx` column AI flags **34 patients** as eligible. Only **32** of them also meet the original script's filters for documented dosing and post-diagnosis insulin use. The original Supplementary Figure 3 plotting code filtered the separate scan workbook on positive interval insulin instead of using that 32-patient subset.
- `Updated Tumor Velocities.xlsx` contains **35 scan blocks and 174 scan rows**, including baseline scans. The blocks have no patient identifier. All 35 can be provisionally linked to diabetes workbook rows by the resection and first scan dates, with matching block lengths, tumor and FLAIR measurements, and cumulative interval doses.
- The extra block starts at **scan workbook row 7** and matches **diabetes workbook row 95**, whose eligibility flag is 0. This accounts for the difference in counts. The original exclusion criteria still need to be verified for that patient and applied consistently across the linked cohort.

## Formula and analysis problems

| Worksheet column | Field | Missing cached values among formulas |
|---|---|---:|
| F | Days since last scan | 138 / 138 |
| H | Average insulin dose since last scan | 138 / 139 |
| I | Tumor velocity since last scan | 132 / 132 |
| J | FLAIR velocity since last scan | 138 / 138 |

For example, `F3 = D3-D2` subtracts tumor measurements instead of scan dates. `H3 = H3/G3` refers to itself. `I3 = (E3-E2)/(D3-D2)` uses a change in FLAIR divided by a change in tumor size. Of the 70 scan rows with positive interval dose, only one has a numeric cached average dose and none has a numeric cached tumor or FLAIR velocity.

The historical code treats scans from the same patient as independent and uses a positive-dose-only sample. A rerun would need to verify eligibility and the scan-to-patient mapping, rebuild intervals and dose rates from the dated records, exclude intervals after a second resection as specified in the manuscript, and account for repeated scans, selection into imaging follow-up, and treatment changes. Decide whether zero-dose intervals are eligible before fitting a model.

The revision script defers Supplementary Figure 3. The previously exported figure is retained with the historical manuscript.

# Historical registry cohort and Figure 1

The registry comprises 867 patients with a historical glioblastoma diagnosis. The analysis excludes 10 known IDH-mutant cases. Confirmed IDH-wildtype and unknown IDH status are reported separately.

| Patients | Imported | Known IDH-mutant excluded | Retained | Confirmed IDH-wildtype | Unknown IDH | Unknown MGMT among retained |
|---|---:|---:|---:|---:|---:|---:|
| With diabetes | 142 | 0 | 142 | 79 | 63 | 72 |
| Without diabetes | 725 | 10 | 715 | 429 | 286 | 308 |
| Total | 867 | 10 | 857 | 508 | 349 | 380 |

Run in a fresh output directory with the packages loaded by the revision script. Set `GBM_REPO_ROOT` to the folder containing `Data/Diabetics.xlsx` and `Data/Non-diabetics.xlsx`. The public checkout contains the historical workbooks. The December 17, 2026 results below require the study team's corrected local copies. Keep chart dates, narratives and patient-level review files outside GitHub.

```sh
export GBM_REPO_ROOT=/path/to/study
Rscript --vanilla /path/to/repository/Code/Revision_1/GBM_Final_Revisions.R
```

`molecular_missingness.csv` reports counts by diagnosis era and documented post-diagnosis insulin use for the 142 patients with diabetes. Before 2010 all 38 had unknown IDH and MGMT. In 2010–2019, 24 of 74 had unknown IDH and 33 had unknown MGMT. From 2020 onward, 1 of 30 had unknown status for each marker. This age-of-record pattern matters when interpreting a confirmed-IDH subset.

## Figure 1

The repository includes the original Figure 1. Panels C and D use the original Pearson correlations and linear regression on recorded follow-up times. These methods treat censored follow-up as completed survival time.

## December 17 clinical review

The corrected diabetes cohort has 139 deaths and three verified censored observations. The historical figures use survival in 30-day months rounded to one decimal. The timing models use exact days. The script checks the corrected dates against both status and survival months.

- **Exposure definitions.** Figures 3 and 4 use any recorded insulin history (121 users, 21 nonusers). Figure 5 separates prior and later use and omits one unknown history. Supplementary Figure 2 and the weighting analysis group by post-diagnosis use (119 users, 23 nonusers before exclusions). All use information from follow-up. They cannot establish an effect of treatment at diagnosis.
- **Ki-67.** Zero indicates an unavailable result. Table 1 retains unknowns. Figure 2G includes 87 patients with measured Ki-67, including 14 in the lowest category.
- **Complications.** The corrected workbook contains `Complication_Count`. The script checks it against trimmed, nonempty comma-separated codes, including 48 blank lists confirmed as zero. At least one complication was documented in 87/119 users and 7/23 nonusers. The Wilcoxon comparison of counts gives p = 0.0025. The assessment window remains unverified.
- **HbA1c and steroids.** Supplementary Figure 2B uses 23 results within 90 days before diagnosis and four on diagnosis day. It excludes 25 later results. Panel C uses 138 observed averages over follow-up. Neither panel establishes comparable baseline severity. The script writes `severity_summary.csv` by group. It skips Supplementary Figure 2 for the earlier workbook because its severity fields were misaligned.
- **Dose.** Of 119 users, 55 lack dosing information. Of the other 64, 32 have reconciled treatment days and totals, 31 lack treatment days and one total remains disputed. Figure 6 stays deferred. Never substitute survival time for treatment days.

## Insulin timing in confirmed IDH-wildtype cases

Run the [insulin timing analysis](insulin_timing.md) with the matching review CSV and `--idh-sensitivity`. These exploratory estimates use the corrected endpoints and adjust for age, baseline KPS and diagnosis year. Two patients lack KPS. Prior use is unknown for one additional patient. The primary comparison awaits verification of active insulin use at diagnosis.

| Exposure comparison | Historical registry N | Registry HR (95% CI) | Confirmed wildtype N | Wildtype HR (95% CI) |
|---|---:|---|---:|---|
| Any prior insulin use | 139 | 1.55 (1.06–2.26) | 78 | 1.20 (0.75–1.92) |
| First initiation (time-dependent) | 83 | 2.41 (1.41–4.13) | 42 | 3.10 (1.17–8.20) |
| Initiation by day 14 (landmark) | 82 | 2.91 (1.68–5.04) | 42 | 2.78 (1.16–6.67) |

The prior-use estimate attenuates in the confirmed subset. The initiation estimates are imprecise and come from smaller, selected cohorts. The study still has incomplete measurement of diabetes severity and changes in clinical condition over follow-up.

See the [MRI workbook audit](mri_audit.md) for the decision to defer Supplementary Figure 3.

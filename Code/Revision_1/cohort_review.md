# Historical registry cohort and Figure 1

The registry comprises 867 patients with a historical glioblastoma diagnosis. The analysis excludes 10 known IDH-mutant cases. Confirmed IDH-wildtype and unknown IDH status are reported separately.

| Patients | Imported | Known IDH-mutant excluded | Retained | Confirmed IDH-wildtype | Unknown IDH | Unknown MGMT among retained |
|---|---:|---:|---:|---:|---:|---:|
| With diabetes | 142 | 0 | 142 | 79 | 63 | 72 |
| Without diabetes | 725 | 10 | 715 | 429 | 286 | 308 |
| Total | 867 | 10 | 857 | 508 | 349 | 380 |

Run from the repository root with the packages loaded by the revision script. To direct outputs to a separate directory, run there with `GBM_REPO_ROOT` set to the absolute repository path. The script writes `cohort_flow.csv`, `molecular_missingness.csv`, `figure1_age_associations.csv`, and the revised `Figure 1.png` alongside its other outputs.

```sh
Rscript --vanilla Code/Revision_1/GBM_Final_Revisions.R
```

`molecular_missingness.csv` reports counts by diagnosis era and documented post-diagnosis insulin use for the 142 patients with diabetes. Before 2010 all 38 had unknown IDH and MGMT. In 2010–2019, 24 of 74 had unknown IDH and 33 had unknown MGMT. From 2020 onward, 1 of 30 had unknown status for each marker. This age-of-record pattern matters when interpreting a confirmed-IDH subset.

## Figure 1

Panels A and B describe age distributions. Panels C and D fit unadjusted Cox models for age per 10 years. Models use recorded survival months and event status. Panel C includes 715 patients and 118 censored observations. Panel D excludes three patients with conflicting censoring and death records, leaving 139 patients with deaths. Those three patients still contribute to panels A and B.

The constant-effect proportional hazards tests gave p < 0.001 in both groups. Panels C and D show separate estimates for the first 12 months and later follow-up. The later analysis includes patients still followed beyond 12 months. Each estimate summarizes the association over its interval.

| Patients | Follow-up | Patients at start of interval | Deaths | HR per 10 years (95% CI) |
|---|---|---:|---:|---|
| Without diabetes | First year | 715 | 343 | 1.78 (1.61–1.96) |
| Without diabetes | Later | 314 | 254 | 1.22 (1.10–1.36) |
| With diabetes | First year | 139 | 91 | 1.55 (1.24–1.94) |
| With diabetes | Later | 48 | 48 | 0.90 (0.69–1.17) |

## Insulin timing in confirmed IDH-wildtype cases

Run the [insulin timing analysis](insulin_timing.md) with the local review CSV and the `--idh-sensitivity` option. It fits each analysis in both cohorts under the censoring scenarios used in PR #2. These estimates use the same age, baseline KPS and diagnosis-year adjustment. Verification of active insulin use at diagnosis is still pending.

The table below uses the scenario that excludes unresolved survival records. The CSV from the command includes all scenarios and model sample sizes.

| Exposure comparison | Historical registry N | Registry HR (95% CI) | Confirmed wildtype N | Wildtype HR (95% CI) |
|---|---:|---|---:|---|
| Prior insulin use (proxy) | 136 | 1.41 (0.97–2.06) | 77 | 1.09 (0.68–1.75) |
| First initiation (time-dependent) | 81 | 2.43 (1.42–4.15) | 42 | 3.10 (1.17–8.20) |
| Initiation by day 14 (landmark) | 81 | 2.92 (1.69–5.07) | 42 | 2.78 (1.16–6.67) |

The prior-use estimate attenuates in the confirmed subset. The initiation estimates are imprecise and come from smaller, selected cohorts. The study still has incomplete measurement of diabetes severity and changes in clinical condition over follow-up.

See the [MRI workbook audit](mri_audit.md) for the decision to defer Supplementary Figure 3.

# Insulin timing and survival in the diabetes cohort

Run from the repository root with R, readxl and survival. The script reads the reconciled Data/Diabetics.xlsx from PR #1. Keep the study review file outside the repository. Direct stdout to a local file for the aggregate hazard ratios and 95% confidence intervals. Review messages go to stderr.

```sh
Rscript --vanilla Code/Revision_1/insulin_timing.R /path/to/review.csv > /path/to/results.csv
```

Add `--idh-sensitivity` after the review path to report each model in the historical registry and the confirmed IDH-wildtype subset. The registry retains unknown IDH and excludes known mutants. For the sensitivity subset, only `IDH_Type = 1` is eligible. Both cohorts use the same survival scenarios and model definitions.

## Clinical inputs

Use the following numeric CSV header. Leave unknown fields empty. Each row must identify one unique original Excel row in the PR #1 workbook. Never sort the source workbook independently of the row key.

```csv
original_excel_row,start_day,endpoint_day,event,active_at_diagnosis,prior_use
```

- Include all 30 reviewed records. For the December 7 review, start_day is the first dated post-diagnosis dose in the revised dosing summary minus the diagnosis date, in calendar days. Use the revised chart dates for endpoint_day as well. Five revised summary starts differ from the start column (original rows 72, 86, 95, 121 and 142). Verify these against the charts. Other records use the earlier workbook start unless a reviewed offset is supplied.
- Supply endpoint_day and event together. Use days from diagnosis to death for event 1 or to last known alive for event 0. Exact offsets are required for deaths with redacted dates. Check original rows 3, 32 and 106 before resolving their conflicting status and dates. The script uses exact days throughout.
- Add a row for each remaining patient when clinical verification is available. active_at_diagnosis is 1 for insulin active at diagnosis and 0 for verified absence. The optional prior_use column updates pre-diagnosis history separately. Check prior use on row 95 and conflicts on rows 74, 96, 107 and 131.

## Model definitions

All comparisons are exploratory Cox models within the diabetes cohort, adjusted for age, baseline KPS and calendar year of diagnosis as linear terms. The models omit missing covariates. These adjustments do not resolve confounding by glycemic severity, steroids or changes in clinical condition.

1. The primary model compares active insulin use at diagnosis with verified absence. It runs once all eligible patients in that scenario have adjudicated status. The prior-use comparison is a separate proxy sensitivity analysis.
2. Among patients with no prior use, the time-dependent model compares person-time after first initiation with person-time before or without initiation. Initiation persists as an exposure history even if therapy stops. Day-zero starts enter exposed. For same-day initiation and death after baseline, the event is assigned to the pre-initiation interval. Missing, negative or post-endpoint initiation times are excluded for reported users.
3. The exploratory 14-day landmark model uses the same eligible cohort still followed beyond day 14. It compares initiation through day 14 inclusive with no initiation by that day. Follow-up begins at day 14. This window was selected for exploration and needs clinical agreement.

Until conflicting endpoints are adjudicated, one scenario omits them and two sensitivity scenarios retain them as censored, using the last-follow-up date or the death-field date as the censoring time. Excluding all unresolved censored observations can select on outcome. These scenarios cannot establish which date is correct. Do not substitute their estimates for the primary result.

The historical Figure 5 script remains available for comparison. This analysis does not use the Figure 6 dose denominator.

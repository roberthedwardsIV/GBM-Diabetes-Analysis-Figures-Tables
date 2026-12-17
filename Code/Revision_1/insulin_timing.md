# Insulin timing and survival in the diabetes cohort

Run from the repository root with R, readxl and survival. Point `GBM_REPO_ROOT` to the study folder containing the matching workbook and review CSV. The script writes aggregate hazard ratios and 95% confidence intervals to stdout and review messages to stderr. Keep the study files outside the public repository.

```sh
export GBM_REPO_ROOT=/path/to/study
Rscript --vanilla Code/Revision_1/insulin_timing.R "$GBM_REPO_ROOT/Data/review.csv" --idh-sensitivity > /path/to/results.csv
```

The optional `--idh-sensitivity` flag fits each model in the historical registry and the confirmed IDH-wildtype subset. The registry retains unknown IDH and excludes known mutants. For the sensitivity subset, only `IDH_Type = 1` is eligible. Both cohorts use the same survival scenarios and model definitions.

## Clinical inputs

Use the following numeric CSV header. Leave unknown fields empty. Each row must identify one unique original Excel row in the PR #1 workbook. Never sort the source workbook independently of the row key.

```csv
original_excel_row,start_day,endpoint_day,event,active_at_diagnosis,prior_use
```

- Supply `start_day` for each record marked `reviewed` or `pending total`. It is the first documented post-diagnosis dose date minus the diagnosis date, in calendar days. A pending total can still have a verified start. The December 17 review covers 33 starts. Other records use workbook dates unless a reviewed offset is supplied.
- Supply `endpoint_day` and `event` together. Use days from diagnosis to death for event 1 or to last known alive for event 0. Exact offsets are required for deaths with redacted dates. The corrected workbook resolves the three conflicting dates as censored.
- Add a row for each remaining patient when clinical verification is available. Set `active_at_diagnosis` to 1 for verified use at diagnosis and 0 for verified absence. Leave it blank if unknown. The optional `prior_use` field refers to any earlier use. Prior use alone cannot establish whether treatment was active on diagnosis day.

## Model definitions

All comparisons are exploratory Cox models within the diabetes cohort, adjusted for age, baseline KPS and calendar year of diagnosis as linear terms. The models omit missing covariates. These adjustments do not resolve confounding by glycemic severity, steroids or changes in clinical condition.

1. The primary model compares active insulin use at diagnosis with verified absence. It runs once all eligible patients in that scenario have adjudicated status. The prior-use comparison is a separate proxy sensitivity analysis.
2. Among patients with no prior use, the time-dependent model compares person-time after first initiation with person-time before or without initiation. Initiation persists as an exposure history even if therapy stops. Day-zero starts enter exposed. For same-day initiation and death after baseline, the event is assigned to the pre-initiation interval. Missing, negative or post-endpoint initiation times are excluded for reported users.
3. The exploratory 14-day landmark model uses the same eligible cohort still followed beyond day 14. It compares initiation through day 14 inclusive with no initiation by that day. Follow-up begins at day 14. This window was selected for exploration and needs clinical agreement.

The December 17 data produce a single adjudicated endpoint scenario. To reproduce the earlier sensitivity analyses, unset `GBM_REPO_ROOT` and use the historical review CSV with the public workbook. Only unresolved endpoints trigger the alternative scenarios that omit these records or censor them at either recorded date.

The historical Figure 5 script remains available for comparison. This analysis does not use the Figure 6 dose denominator.

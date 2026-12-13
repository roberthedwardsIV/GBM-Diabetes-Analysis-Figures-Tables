# Paper Title: Insulin Use Negatively Impacts Glioblastoma Patient Survival (BJC Reports)
# Code Author: Robert Edwards
# Last Edited: 4/27/2026


# Historical registry: 867 patients before excluding 10 known IDH-mutant cases.
# The analytic registry includes patients with unknown IDH status.


# package imports ---------------------------------------------------------------------
# built-in
library(dplyr)
library(readxl)
library(stringr)
library(gtsummary)
library(gt)
library(ggtext)
library(parameters)
library(ggplot2)
library(scales)
library(mice)
library(patchwork)
library(tidyverse)
library(forcats)
library(flextable)
library(officer)
library(gdtools)


# external
library(survival)
library(survminer)
library(broom.helpers)
library(tidyr)
library(purrr)
library(broom)


# data import + formatting ------------------------------------------------------------
gbm_root <- Sys.getenv("GBM_REPO_ROOT", ".")
df <- read_excel(file.path(gbm_root, "Data", "Diabetics.xlsx"))
df$diabetes <- 1
if (!all(c("Insulin_Dose_Review_Status", "Documented_Post_Dx_Insulin_Days") %in% names(df))) {
  df$Insulin_Dose_Review_Status <- "pending denominator"
  df$Documented_Post_Dx_Insulin_Days <- NA_real_
}

# Use medication status to distinguish verified nonuse from unavailable doses.
unknown_dex_dose <- which(df$Dexamethasone == 1 &
  df$Cumulative_Dex_Dose == 0 & df$Average_Dex_Dose == 0)
df <- df %>%
  mutate(
    Cumulative_Ins_Dose = case_when(
      Post_Diagnosis_Insulin == 0 ~ 0,
      Post_Diagnosis_Insulin == 1 & Ins_Dosing_Info_Avail == 1 &
        Insulin_Dose_Review_Status %in% c("reviewed", "pending denominator") ~ Cumulative_Ins_Dose,
      TRUE ~ NA_real_
    ),
    Average_Daily_Ins_Dose = case_when(
      Post_Diagnosis_Insulin == 0 ~ 0,
      Insulin_Dose_Review_Status == "reviewed" & Documented_Post_Dx_Insulin_Days > 0 ~
        Cumulative_Ins_Dose / na_if(Documented_Post_Dx_Insulin_Days, 0),
      TRUE ~ NA_real_
    ),
    across(c(Cumulative_Dex_Dose, Average_Dex_Dose), ~ replace(.x, unknown_dex_dose, NA_real_)),
    Baseline_KPS = as.numeric(na_if(as.character(Baseline_KPS), "N/A"))
  )

tmp_df <- read_excel(file.path(gbm_root, "Data", "Non-diabetics.xlsx"))
tmp_df <- tmp_df %>% rename(diabetes = Diabetes, 
                            Baseline_KPS = `Baseline KPS`, 
                            IDH_Type = `IDH-Type`, 
                            MGMT_Status = `MGMT Status`)

all_patients <- bind_rows(
  df,
  tmp_df %>% mutate(Ki67 = as.numeric(Ki67))
)

all_patients <- all_patients %>%
  mutate(
    Baseline_KPS = replace(Baseline_KPS, which(Baseline_KPS == 0 & Survival_months > 0), NA_real_),
    `Sex` = factor(`Sex`, levels=c(1,2), labels=c("Male","Female")),
    `Resection Status` = factor(`Resection_Status`, levels=c(0,1,2), labels=c("None", "STR","GTR")),
    `Treatment Status` = factor(`Treatment_Status`, levels=c(0,1,2,3,4), labels=c("None","RT Only", "Chemotherapy Only", "TMZ/RT Only", "TMZ/RT & 1+ Line")),
    `MGMT Status` = factor(coalesce(`MGMT_Status`, 0), levels=c(0,1,2), labels=c("Unknown","Methylated", "Unmethylated")),
    `IDH Type` = factor(coalesce(`IDH_Type`, 0), levels=c(0,1,2), labels=c("Unknown", "Wild-Type", "Mutant"))
  )

all_patients <- all_patients %>%
  mutate(
    `Age (yrs.)` = case_when(
      `Age_At_Diagnosis` >= 0  & `Age_At_Diagnosis` < 40  ~ 0,            
      `Age_At_Diagnosis` >= 40 & `Age_At_Diagnosis` <= 60  ~ 1,          
      `Age_At_Diagnosis` > 60 & `Age_At_Diagnosis` <= 80  ~ 2,
      `Age_At_Diagnosis` > 80 ~ 3
    ),
    `Age (yrs.)` = factor(`Age (yrs.)`, levels = 0:3, labels = c("<40", "40-60", "61-80", ">80"))
  )

all_patients <- all_patients %>%
  mutate(
    `Baseline KPS` = case_when(
      is.na(`Baseline_KPS`) ~ 0,                              
      `Baseline_KPS` >= 0  & `Baseline_KPS` <= 60  ~ 1,            
      `Baseline_KPS` >= 70 & `Baseline_KPS` <= 80  ~ 2,          
      `Baseline_KPS` >= 90 & `Baseline_KPS` <= 100  ~ 3,          
      TRUE ~ 0                                      
    ),
    `Baseline KPS` = factor(`Baseline KPS`, levels = 0:3, labels = c("Unknown", "0-60", "70-80", "90-100"))
  )

all_patients <- all_patients %>%
  mutate(
    `KI67` = case_when(
      is.na(`Ki67`) ~ 0,                              
      `Ki67` >= 0  & `Ki67` <= 20  ~ 1,            
      `Ki67` >= 21 & `Ki67` <= 40  ~ 2,          
      `Ki67` >= 41 & `Ki67` <= 60  ~ 3,          
      `Ki67` >= 61 & `Ki67` <= 80  ~ 4,              
      `Ki67` >= 81 & `Ki67` <= 100 ~ 5,              
      TRUE ~ 0                                      
    ),
    `KI67` = factor(`KI67`, levels = 0:5, labels = c("Unknown", "0-20%", "21-40%", "41-60%", "61-80%", "81-100%"))
  )

all_patients <- all_patients %>%
  mutate(diabetes = if_else(diabetes == 1, "Diabetic", "Non-Diabetic"))

# Retain unknown IDH in the historical registry and report it separately.
stopifnot(!anyNA(all_patients$`IDH Type`), !anyNA(all_patients$`MGMT Status`))
cohort_flow <- all_patients %>%
  group_by(diabetes) %>%
  summarise(
    imported = n(), excluded_idh_mutant = sum(`IDH Type` == "Mutant"),
    retained = imported - excluded_idh_mutant,
    confirmed_idh_wildtype = sum(`IDH Type` == "Wild-Type"),
    unknown_idh = sum(`IDH Type` == "Unknown"),
    unknown_mgmt_retained = sum(`IDH Type` != "Mutant" & `MGMT Status` == "Unknown"),
    .groups = "drop"
  )
write.csv(cohort_flow, "cohort_flow.csv", row.names = FALSE)
all_patients <- all_patients %>% filter(`IDH Type` != "Mutant")


# patient population slicing -----------------------------------------------------------
non_diabetic <- all_patients %>% filter(diabetes=="Non-Diabetic")
diabetic <- all_patients %>% filter(diabetes=="Diabetic")

# Only the diabetes workbook supplies diagnosis dates and insulin status.
diagnosis_year <- as.integer(format(diabetic$GBM_Diagnosis_Date, "%Y"))
molecular_missingness <- diabetic %>%
  mutate(
    diagnosis_era = coalesce(as.character(cut(diagnosis_year,
      breaks = c(-Inf, 2009, 2019, Inf), labels = c("Before 2010", "2010-2019", "2020 onward"))),
      "Unknown"),
    post_diagnosis_insulin = case_when(
      Post_Diagnosis_Insulin == 1 ~ "Yes", Post_Diagnosis_Insulin == 0 ~ "No", TRUE ~ "Unknown"
    )
  ) %>%
  group_by(diagnosis_era, post_diagnosis_insulin) %>%
  summarise(patients = n(), unknown_idh = sum(`IDH Type` == "Unknown"),
            unknown_mgmt = sum(`MGMT Status` == "Unknown"), .groups = "drop")
write.csv(molecular_missingness, "molecular_missingness.csv", row.names = FALSE)

ins_diabetic <- diabetic %>% filter(Post_Diagnosis_Insulin==1)
no_ins_diabetic <- diabetic %>% filter(Post_Diagnosis_Insulin==0)

insulin <- ins_diabetic %>% filter(NIDM==0)
NIDM <- no_ins_diabetic %>% filter(NIDM==1)
neither <- no_ins_diabetic %>% filter(NIDM==0)
both <- ins_diabetic %>% filter(NIDM==1)



ins_dosing_available <- ins_diabetic %>% filter(Ins_Dosing_Info_Avail==1)
tum_meas_available <- ins_dosing_available %>% filter(Eligible_for_scan_analysis==1)

# Table 1: Demographics Summary --------------------------------------------------------------------------------
table1 <-
  tbl_summary(
    all_patients %>% dplyr::mutate(diabetes = factor(diabetes, levels = c("Non-Diabetic", "Diabetic"), labels = c("Non-Diabetics", "Diabetics"))),
    include = c(`Age (yrs.)`, `Age_At_Diagnosis`, `Sex`, `Baseline KPS`, `Baseline_KPS`, `Resection Status`, 
                `MGMT Status`, `KI67`, `Ki67`, `Treatment Status`),
    by = diabetes,
    missing = "no",
    type = all_continuous() ~ "continuous", 
    statistic = all_continuous() ~ "{median} ({min}, {max})",
    digits = list(
      `Age_At_Diagnosis` ~ function(x) ifelse(x < 1, "<1", as.character(round(x, 0)))
    ),
    label = list(
      `Age (yrs.)` ~ "Age (years)",
      KI67 ~ "Ki-67 Index",
      `Baseline KPS` ~ "Baseline KPS",
      `MGMT Status` ~ "*MGMT* Status"
    )
  ) |> 
  add_p(
    test = list(all_categorical() ~ "chisq.test", all_continuous() ~ "wilcox.test")
  ) %>%
  modify_footnote(everything() ~ NA) %>%
  modify_header(
    label = "**Variable**",
    all_stat_cols() ~ "**{level}**<br>n = {n}<sup>1</sup>",
    p.value = "**p value**"
  ) |>
  bold_labels() |>
  modify_table_body(
    ~ .x %>%
      dplyr::mutate(
        label = ifelse(grepl("80", label) & !grepl("61", label), "&gt;80", label),
        label = ifelse(var_type == "continuous", "Median", label),
        row_type = ifelse(var_type == "continuous", "level", row_type),
        p_fmt = ifelse(is.na(p.value), NA_character_, 
                       ifelse(p.value < 0.0001, "<0.0001", format(round(p.value, 4), nsmall = 4))),
        p.value = dplyr::case_when(
          !is.na(p.value) & var_type %in% c("categorical", "dichotomous") ~ paste0(p_fmt, "<sup>2</sup>"),
          !is.na(p.value) & var_type == "continuous" ~ paste0(p_fmt, "<sup>3</sup>"),
          TRUE ~ p_fmt
        )
      ) %>%
      dplyr::select(-p_fmt)
  ) |>
  modify_fmt_fun(p.value ~ function(x) x) |> 
  modify_column_indent(
    columns = label,
    rows = var_type == "continuous",
    indent = 4 
  )

table1 %>%
  as_gt() %>%
  fmt_markdown(columns = c(label, p.value)) %>%
  tab_header(
    title = md("**Table 1:** Demographic data and univariate analysis on non-diabetic and diabetic patients.")
  ) %>%
  tab_style(
    style = cell_text(v_align = "middle"),
    locations = cells_column_labels(columns = p.value)
  ) %>%
  tab_source_note(
    source_note = md("<sup>1</sup> n (%); Median (Min, Max)<br><sup>2</sup> Pearson's Chi-squared test<br><sup>3</sup> Wilcoxon rank sum test<br><br>KPS = Karnofsky Performance Scale; STR = Subtotal Resection; GTR = Gross Total Resection<br>MGMT = O<sup>6</sup>-methylguanine-DNA methyltransferase; RT = Radiation Therapy; TMZ = Temozolomide")
  ) %>%
  tab_options(
    table.font.size = px(11),        
    data_row.padding = px(2),         
    row_group.padding = px(3),       
    summary_row.padding = px(2)
  ) %>%
  gtsave(
    filename = "Table 1.png",
    vheight = 1500,                  
    vwidth = 1000,                    
    expand = 10
  )
# Table 2: Multivariate survival analysis of prognostic factors (continuous age)  -----------------------------
format_p <- function(x) { ifelse(x < 0.0001, "<0.0001", sprintf("%.4f", x)) }

shared_labels_s1 <- list(
  Age_At_Diagnosis     ~ "Age at Diagnosis (Continuous)", 
  Baseline_KPS         ~ "Baseline KPS (Continuous)",
  `Resection Status`   ~ "Resection Status",
  `MGMT Status`        ~ "MGMT Status",
  `Treatment Status`   ~ "Treatment Status"
)

all_patients$`MGMT Status` <- relevel(factor(all_patients$`MGMT Status`), ref = "Unmethylated")

all_patients$`Treatment Status` <- factor(
  all_patients$`Treatment Status`, 
  levels = c("None", "RT Only", "Chemotherapy Only", "TMZ/RT Only", "TMZ/RT & 1+ Line")
)

supp_t1_cox_nondiab <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = all_patients,
  subset = (diabetes == "Non-Diabetic")
)

supp_t1_tbl_nondiab <- tbl_regression(
  supp_t1_cox_nondiab, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

supp_t1_cox_diab <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = all_patients,
  subset = (diabetes == "Diabetic")
)

supp_t1_tbl_diab <- tbl_regression(
  supp_t1_cox_diab, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

tbl_merge(
  tbls = list(supp_t1_tbl_nondiab, supp_t1_tbl_diab),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics**")
) %>%
  modify_header(
    label = "**Prognostic Factor**",
    p.value_1 = "**p value**", 
    p.value_2 = "**p value**"
    ) %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  as_gt() %>%
  tab_header(
    title = md("**Table 2:** Multivariate survival analysis of prognostic factors on non-diabetic and diabetic patients.")
  ) %>%
  tab_options(
    table.font.size = px(12),        
    data_row.padding = px(3),        
    row_group.padding = px(4),
    heading.align = "left"
  ) %>%
  tab_source_note(
    source_note = md("Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O<sup>6</sup>-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection; RT = Radiation Therapy; TMZ = Temozolomide.")
  ) %>%
  gtsave(filename = "Table 2.png", vwidth = 800, expand = 10)












# Figure 1: Age distribution and age associations with survival ----------------
fig1_patients <- all_patients %>%
  dplyr::mutate(diabetes = factor(diabetes, levels = c("Non-Diabetic", "Diabetic"), labels = c("Non-Diabetics", "Diabetics")))

fig1_colors <- c("#23628C", "#B24B27")
fig1_groups <- c("Without diabetes", "With diabetes")
fig1_theme <- theme_minimal(base_size = 9, base_family = "Arial") +
  theme(
    text = element_text(color = "#192B39"),
    plot.title = element_text(size = 10, face = "bold", margin = margin(b = 9)),
    plot.title.position = "plot",
    axis.text = element_text(size = 8, colour = "#263B49"),
    axis.title = element_text(size = 8.5),
    panel.grid = element_blank(),
    panel.grid.major.y = element_line(colour = "#DCE3E7", linewidth = 0.25),
    axis.line.x = element_line(colour = "#61717A", linewidth = 0.3),
    axis.ticks.length = unit(2, "pt"),
    legend.position = "none",
    plot.margin = margin(6, 9, 6, 9)
  )

figure_oneA <- ggplot(fig1_patients, aes(diabetes, Age_At_Diagnosis, colour = diabetes)) +
  geom_violin(aes(fill = diabetes), trim = FALSE, width = 0.76, alpha = 0.12, linewidth = 0.45) +
  geom_jitter(position = position_jitter(width = 0.15, height = 0, seed = 2026),
              alpha = 0.35, size = 0.7, shape = 16) +
  scale_colour_manual(values = fig1_colors) +
  scale_fill_manual(values = fig1_colors) +
  scale_x_discrete(labels = sprintf("%s\n(n = %d)", fig1_groups, table(fig1_patients$diabetes))) +
  scale_y_continuous(breaks = seq(0, 100, 20), expand = c(0, 0)) +
  coord_cartesian(ylim = c(-2, 102)) +
  labs(title = "A    Age at diagnosis", x = NULL, y = "Age (years)") +
  fig1_theme

summary_within <- fig1_patients %>%
  count(diabetes, `Age (yrs.)`) %>%
  group_by(diabetes) %>%
  mutate(percent_within = n / sum(n) * 100) %>%
  ungroup()

# Paired bars keep both cohorts on a common baseline within each age band.
fig1_dodge <- position_dodge(width = 0.78)
figure_oneB <- ggplot(summary_within, aes(`Age (yrs.)`, percent_within, fill = diabetes)) +
  geom_col(position = fig1_dodge, width = 0.68) +
  geom_text(aes(label = sprintf("%.1f", percent_within)), position = fig1_dodge,
            vjust = -0.5, size = 2.75, family = "Arial") +
  scale_fill_manual(values = fig1_colors, labels = fig1_groups) +
  scale_x_discrete(labels = c("<40", "40–60", "61–80", ">80")) +
  scale_y_continuous(breaks = seq(0, 60, 20), expand = expansion(mult = c(0, 0.25))) +
  labs(title = "B    Age distribution by group", x = "Age at diagnosis (years)",
       y = "Patients within group (%)", fill = NULL) +
  fig1_theme +
  theme(legend.position = "inside", legend.position.inside = c(0.5, 0.965),
        legend.direction = "horizontal", legend.text = element_text(size = 7.5),
        legend.key.size = unit(9, "pt"), legend.margin = margin(0, 0, 0, 0))

# Diabetes censoring conflicts are pending chart review. The registry survival
# months are retained for the other records, including the corrected deaths.
fit_age_survival <- function(data, group) {
  pending <- data$Status %in% 0 & !is.na(data$Death_Date)
  eligible <- !pending & complete.cases(data[c("Age_At_Diagnosis", "Status", "Survival_months")]) &
    data$Status %in% 0:1 & data$Survival_months > 0
  fit_data <- mutate(data[eligible, ], age_per_10_years = Age_At_Diagnosis / 10)
  constant <- coxph(Surv(Survival_months, Status) ~ age_per_10_years, data = fit_data, x = TRUE)
  ph_p <- cox.zph(constant)$table["age_per_10_years", "p"]

  # Summarize the age association separately in the first year and later follow-up.
  intervals <- survSplit(Surv(Survival_months, Status) ~ age_per_10_years,
                         data = fit_data, cut = 12, episode = "period")
  periods <- c("First 12 months", "After 12 months")
  estimates <- lapply(seq_along(periods), function(i) {
    period_data <- intervals[intervals$period == i, ]
    fit <- coxph(Surv(tstart, Survival_months, Status) ~ age_per_10_years, data = period_data)
    ci <- exp(confint(fit)[1, ])
    data.frame(group = group, follow_up = periods[i], patients = fit$n, deaths = fit$nevent,
               total_censored = constant$n - constant$nevent,
               conflicting_endpoints = sum(pending),
               other_exclusions = nrow(data) - sum(pending) - constant$n,
               HR = exp(unname(coef(fit)[1])), lower = unname(ci[1]), upper = unname(ci[2]),
               constant_effect_ph_p = ph_p)
  })
  results <- do.call(rbind, estimates)
  stopifnot(results$patients[1] == constant$n, sum(results$deaths) == constant$nevent)
  results
}

fig1_age <- rbind(fit_age_survival(non_diabetic, "Without diabetes"),
                 fit_age_survival(diabetic, "With diabetes"))
write.csv(fig1_age, "figure1_age_associations.csv", row.names = FALSE)
# Panels C and D share one log axis. The table and the estimates use the same rows.
fig1_forest <- fig1_age %>%
  mutate(y = c(5, 4, 2, 1), group = factor(group, levels = fig1_groups),
         estimate = sprintf("%.2f (%.2f–%.2f)", HR, lower, upper))
fig1_sections <- data.frame(y = c(6, 3), label = paste(c("C   ", "D   "), fig1_groups))
fig1_rows <- ggplot(fig1_forest, aes(y = y)) +
  geom_hline(yintercept = c(6.5, 3.5, 0.5), colour = "#BECBD2", linewidth = 0.3) +
  scale_y_continuous(limits = c(0.5, 7.5), expand = c(0, 0)) +
  theme_void(base_family = "Arial", base_size = 9)

fig1_counts <- fig1_rows +
  geom_text(data = fig1_sections, aes(x = 0, label = label), hjust = 0,
            fontface = "bold", size = 3.45, family = "Arial", colour = "#192B39") +
  annotate("text", x = c(0, 0.65, 0.9), y = 7, hjust = c(0, 0.5, 0.5),
           label = c("Follow-up", "At risk", "Deaths"), fontface = "bold",
           size = 2.9, family = "Arial") +
  geom_text(aes(x = 0.08, label = follow_up), hjust = 0, size = 2.9, family = "Arial") +
  geom_text(aes(x = 0.65, label = patients), size = 2.9, family = "Arial") +
  geom_text(aes(x = 0.9, label = deaths), size = 2.9, family = "Arial") +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0))

fig1_hr <- fig1_rows +
  annotate("text", x = sqrt(0.6 * 2.2), y = 7, label = "Hazard ratio for death",
           fontface = "bold", size = 2.9, family = "Arial") +
  annotate("segment", x = 1, xend = 1, y = 0.5, yend = 6.5,
           colour = "#626F78", linetype = "dashed", linewidth = 0.35) +
  geom_errorbar(aes(xmin = lower, xmax = upper, colour = group), orientation = "y",
                width = 0.2, linewidth = 0.5) +
  geom_point(aes(x = HR, colour = group), size = 2.6, shape = 15) +
  scale_colour_manual(values = fig1_colors, guide = "none") +
  scale_x_log10(limits = range(0.6, 2.2, fig1_forest$lower, fig1_forest$upper),
                breaks = c(0.6, 0.8, 1, 1.5, 2)) +
  labs(x = "Per 10-year increase in age") +
  theme(axis.text.x = element_text(size = 8, margin = margin(t = 3)),
        axis.title.x = element_text(size = 8.5, margin = margin(t = 4)),
        axis.ticks.x = element_line(linewidth = 0.25), axis.ticks.length.x = unit(2, "pt"))

fig1_estimates <- fig1_rows +
  annotate("text", x = 0.5, y = 7, label = "HR (95% CI)",
           fontface = "bold", size = 2.9, family = "Arial") +
  geom_text(aes(x = 0.5, label = estimate), size = 2.9, family = "Arial") +
  scale_x_continuous(limits = c(0, 1))

fig1_bottom <- (fig1_counts + fig1_hr + fig1_estimates) +
  plot_layout(widths = c(0.41, 0.35, 0.24)) +
  plot_annotation(theme = theme(plot.margin = margin(5, 9, 5, 9)))
figure_legend <- sprintf(
  paste0("Hazard ratios (HRs) and 95%% confidence intervals (CIs) are from unadjusted Cox models.\n",
         "Counts at risk refer to the start of each interval. Panel D excludes %d patients with conflicting survival records."),
  fig1_age$conflicting_endpoints[fig1_age$group == "With diabetes"][1]
)
combined <- ((figure_oneA + figure_oneB) / wrap_elements(full = fig1_bottom)) +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(caption = figure_legend, theme = theme(
    plot.caption = element_text(family = "Arial", size = 8, hjust = 0, colour = "#334853",
                                lineheight = 1.15, margin = margin(6, 0, 6, 0)),
    plot.margin = margin(4, 5, 4, 5)
  ))

if (interactive()) print(combined)
ggsave("Figure 1.png", combined, width = 180, height = 154, units = "mm", dpi = 600, bg = "white")
ggsave("Figure 1.pdf", combined, width = 180, height = 154, units = "mm", device = cairo_pdf,
       bg = "white")

# Figure 2: Univariate survival analysis of prognostic factors -----------------------------------------------------------
fig2_km_helper <- function(fit, data_used, title_label, labs, tag_label, p_coord = c(48, 0.5), palette_name = "npg") {
  n_table <- summary(fit)$table
  if (is.matrix(n_table)) { ns <- n_table[, "records"] } else { ns <- n_table["records"] }
  clean_labels <- paste0(labs, " (n=", ns, ")")
  pval_df <- surv_pvalue(fit, data = data_used)
  p_val <- pval_df$pval
  if (p_val < 0.0001) {
    p_val_str <- "p < 0.0001"
  } else {
    p_val_str <- paste0("p = ", format(round(p_val, 4), nsmall = 4, scientific = FALSE))
  }
  
  p <- ggsurvplot(
    fit,
    data = data_used,
    conf.int = TRUE,
    pval = p_val_str,
    pval.coord = p_coord,
    palette = palette_name,
    legend.title = title_label,
    legend.labs = clean_labels,    
    legend = c(0.99, 0.95), 
    xlim = c(0, 80),
    xlab = "Time (months)",
    break.time.by = 6,
    ggtheme = theme_bw() + theme(
      plot.title = element_text(face = "bold", hjust = 0.5), 
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.text = element_text(size = 9),
      legend.title = element_text(face = "bold"),
      legend.justification = c("right", "top"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )
  )
  p$plot <- p$plot + 
    labs(tag = tag_label) +
    theme(plot.tag = element_text(face = "bold", size = 16))
  
  return(p)
}


fit_A <- survfit(Surv(Survival_months, Status) ~ diabetes, data = all_patients)
pA <- fig2_km_helper(fit_A, all_patients, "Population", c("Diabetic", "Non-Diabetic"), tag_label = "A", p_coord = c(48, 0.5))
mos_stats <- surv_median(fit_A)
mos_text <- paste0(
  "**Diabetic median OS**: *", sprintf("%.1f", mos_stats$median[1]), " months (95%CI:", sprintf("%.1f", mos_stats$lower[1]), "-", sprintf("%.1f", mos_stats$upper[1]), ")*<br>",
  "**Non-Diabetic median OS**: *", sprintf("%.1f", mos_stats$median[2]), " months (95%CI:", sprintf("%.1f", mos_stats$lower[2]), "-", sprintf("%.1f", mos_stats$upper[2]), ")*"
)

pA$plot <- pA$plot + 
  annotate("richtext", x = 18, y = 0.8, label = mos_text, size = 6, hjust = 0, fill = NA, label.color = NA)

names(diabetic)[names(diabetic) == "Age (yrs.)"] <- "Age_Class"
fit_B <- survfit(Surv(Survival_months, Status) ~ Age_Class, data = diabetic)
pB <- fig2_km_helper(fit_B, diabetic, "Age (yrs.)", c("<40", "40-60", "61-80", ">80"), tag_label = "B")

fit_C <- survfit(Surv(Survival_months, Status) ~ Sex, data = diabetic)
pC <- fig2_km_helper(fit_C, diabetic, "Sex", c("Male", "Female"), tag_label = "C")

diabetic_kps <- diabetic %>% 
  mutate(safe_kps = `Baseline KPS`) %>% 
  filter(safe_kps != "Unknown" & !is.na(safe_kps)) %>%
  mutate(safe_kps = factor(safe_kps))
fit_D <- survfit(Surv(Survival_months, Status) ~ safe_kps, data = diabetic_kps)
pD <- fig2_km_helper(fit_D, diabetic_kps, "Baseline KPS", c("0-60", "70-80", "90-100"), tag_label = "D")

diabetic_resection <- diabetic %>% 
  mutate(safe_resection = `Resection Status`) %>% 
  filter(!is.na(safe_resection))
fit_E <- survfit(Surv(Survival_months, Status) ~ safe_resection, data = diabetic_resection)
pE <- fig2_km_helper(fit_E, diabetic_resection, "Resection Status", c("None", "STR", "GTR"), tag_label = "E")

diabetic_mgmt <- diabetic %>% 
  mutate(safe_mgmt = `MGMT Status`) %>% 
  filter(safe_mgmt != "Unknown" & !is.na(safe_mgmt))
fit_F <- survfit(Surv(Survival_months, Status) ~ safe_mgmt, data = diabetic_mgmt)
pF <- fig2_km_helper(fit_F, diabetic_mgmt, expression(bolditalic("MGMT") ~ bold("Status")), c("Methylated", "Unmethylated"), tag_label = "F")

diabetic_67 <- diabetic %>% filter(KI67 != "Unknown" & !is.na(KI67))
fit_G <- survfit(Surv(Survival_months, Status) ~ KI67, data = diabetic_67)
pG <- fig2_km_helper(fit_G, diabetic_67, "Ki-67 Index", c("0-20%", "21-40%", "41-60%", "61-80%", "81-100%"), tag_label = "G", p_coord = c(54, 0.5))

layout_fig2 <- "
AAA
BCD
EFG
"
figure2_legend <- paste0(
  "**Figure 2**: Kaplan-Mier survival and prognostic factors in non-diabetic and diabetic patients with glioblastoma.",
  " Non-diabetics had a longer median OS than diabetics **(A)**.",
  " Among the diabetics, age **(B)**, baseline KPS **(D)** and resection status **(E)** were ",
  "significant prognostic factors, but not sex **(C)**, *MGMT* promoter methylation status **(F)**, or Ki-67 index **(G)**."
)

combined_fig2 <- (pA$plot + pB$plot + pC$plot + pD$plot + pE$plot + pF$plot + pG$plot) +
  plot_layout(design = layout_fig2) +
  plot_annotation(
    title = 'Figure 2',
    caption = figure2_legend
  ) &
  theme(
    plot.title = element_text(size = 20, face = "bold", color = "black"),
    plot.caption = element_textbox_simple(
      size = 20,
      lineheight = 1.2,
      padding = margin(t = 5, r = 5, b = 5, l = 5),
      margin = margin(t = 15, r = 0, b = 0, l = 0)
    )
  )

print(combined_fig2)

ggsave(
  filename = "Figure 2.png",
  plot = combined_fig2,
  device = "png",
  width = 14,
  height = 16,
  units = "in",
  dpi = 300
)




# Figure 3: General insulin use survival analysis ---------------------------------
all_patients <- all_patients %>%
  mutate(
    Diabetes_Insulin_Status = case_when(
      diabetes == "Non-Diabetic" ~ "Non-Diabetic",
      diabetes == "Diabetic" & (Post_Diagnosis_Insulin == 1 | Pre_Diagnosis_Insulin == 1) ~ "Diabetic (Insulin-User)",
      diabetes == "Diabetic" ~ "Diabetic (Non-Insulin)"
    ),
    Diabetes_Insulin_Status = factor(
      Diabetes_Insulin_Status, 
      levels = c("Non-Diabetic", "Diabetic (Non-Insulin)", "Diabetic (Insulin-User)")
    )
  )

fig3_km_helper <- function(fit, data_used, title_label, labs, tag_label, p_coord = c(48, 0.5), palette_colors) {
  n_table <- summary(fit)$table
  if (is.matrix(n_table)) { ns <- n_table[, "records"] } else { ns <- n_table["records"] }
  clean_labels <- paste0(labs, " (n=", ns, ")")
  pval_df <- surv_pvalue(fit, data = data_used)
  p_val <- pval_df$pval
  if (p_val < 0.0001) {
    p_val_str <- "p < 0.0001"
  } else {
    p_val_str <- paste0("p = ", format(round(p_val, 4), nsmall = 4, scientific = FALSE))
  }
  
  p <- ggsurvplot(
    fit,
    data = data_used,
    conf.int = TRUE,
    pval = p_val_str,
    pval.coord = p_coord,
    palette = palette_colors,
    legend.title = title_label,
    legend.labs = clean_labels,    
    legend = c(0.99, 0.95), 
    xlim = c(0, 80),
    xlab = "Time (months)",
    break.time.by = 6,
    ggtheme = theme_bw() + theme(
      plot.title = element_text(face = "bold", hjust = 0.5), 
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.text = element_text(size = 9),
      legend.title = element_text(face = "bold"),
      legend.justification = c("right", "top"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )
  )
  p$plot <- p$plot + 
    labs(tag = tag_label) +
    theme(plot.tag = element_text(face = "bold", size = 16))
  
  return(p)
}

fit_3a <- survfit(Surv(Survival_months, Status) ~ Diabetes_Insulin_Status, data = all_patients)
fit_3a_sum <- summary(fit_3a)$table
labels_3a <- paste0(
  c("Non-Diabetic", "Diabetic (Non-Insulin)", "Diabetic (Insulin-User)"), 
  ", mOS=", ifelse(is.na(fit_3a_sum[, "median"]), "NR", sprintf("%.1f", fit_3a_sum[, "median"])), 
  ", 95% CI: ", ifelse(is.na(fit_3a_sum[, "0.95LCL"]), "NR", sprintf("%.1f", fit_3a_sum[, "0.95LCL"])), 
  "-", ifelse(is.na(fit_3a_sum[, "0.95UCL"]), "NR", sprintf("%.1f", fit_3a_sum[, "0.95UCL"]))
)
p3a <- fig3_km_helper(fit_3a, all_patients, "Diabetes/Insulin Status", labels_3a, tag_label = "A", 
                      palette_colors = c("#E64B35FF", "#4DBBD5FF", "#00A087FF"))

cox_m1 <- coxph(Surv(Survival_months, Status) ~ Diabetes_Insulin_Status + Age_At_Diagnosis + Baseline_KPS + `Resection Status`, data = all_patients, model = TRUE)
cox_m2 <- coxph(Surv(Survival_months, Status) ~ Diabetes_Insulin_Status + Age_At_Diagnosis + Baseline_KPS + `Resection Status` + `Treatment Status` + `MGMT Status`, data = all_patients, model = TRUE)

t1 <- tidy(cox_m1, exponentiate = TRUE, conf.int = TRUE) %>% filter(str_detect(term, "Diabetes_Insulin_Status"))
t2 <- tidy(cox_m2, exponentiate = TRUE, conf.int = TRUE) %>% filter(str_detect(term, "Diabetes_Insulin_Status"))

n_3_m1 <- as.integer(table(cox_m1$model$Diabetes_Insulin_Status))
n_3_m2 <- as.integer(table(cox_m2$model$Diabetes_Insulin_Status))

plot_df <- data.frame(
  y_order = c(9, 8, 7, 6, 5, 4, 3, 2, 1), 
  row_type = c("header", "ref", "var", "var", "spacer", "header", "ref", "var", "var"),
  model_id = c(1, 1, 1, 1, NA, 2, 2, 2, 2),
  Variable = c(
    "**Covariates: Age, KPS, Resection**", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Non-Diabetic (Reference)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Diabetic (Non-Insulin)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Diabetic (Insulin-User)",
    "", 
    "**Covariates: Age, KPS, Resection, *MGMT*, Treatment**", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Non-Diabetic (Reference)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Diabetic (Non-Insulin)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Diabetic (Insulin-User)"
  ),
  N = c(NA, n_3_m1, NA, NA, n_3_m2),
  estimate = c(NA, 1, t1$estimate[1], t1$estimate[2], NA, NA, 1, t2$estimate[1], t2$estimate[2]),
  conf.low = c(NA, NA, t1$conf.low[1], t1$conf.low[2], NA, NA, NA, t2$conf.low[1], t2$conf.low[2]),
  conf.high = c(NA, NA, t1$conf.high[1], t1$conf.high[2], NA, NA, NA, t2$conf.high[1], t2$conf.high[2]),
  p.value = c(NA, NA, t1$p.value[1], t1$p.value[2], NA, NA, NA, t2$p.value[1], t2$p.value[2])
)

# Keep the confidence intervals inside the forest plot column and clear of the sample sizes.
hr_position <- function(hr) 6.5 + 0.8 * log(hr)

plot_df <- plot_df %>%
  mutate(
    hr_text = case_when(
      row_type == "ref" ~ "1.00 (Reference)",
      row_type == "var" ~ sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high),
      TRUE ~ ""
    ),
    p_text = case_when(
      row_type == "var" & p.value < 0.0001 ~ "<0.0001",
      row_type == "var" ~ sprintf("%.4f", p.value),
      TRUE ~ ""
    ),
    N_text = ifelse(is.na(N), "", as.character(N)),
    font_face = ifelse(row_type == "header", "bold", "plain"),
    plot_est = hr_position(estimate),
    plot_low = hr_position(conf.low),
    plot_high = hr_position(conf.high)
  )

shade_df <- plot_df %>%
  filter(row_type %in% c("ref", "var")) %>%
  group_by(model_id) %>%
  mutate(is_shaded = row_number() %% 2 == 0) %>%
  filter(is_shaded)

ticks_val <- c(0.2, 0.5, 1, 2, 5)
ticks_pos <- hr_position(ticks_val)

p3b_plot <- ggplot(plot_df, aes(y = y_order)) +
  geom_rect(data = shade_df, aes(ymin = y_order - 0.5, ymax = y_order + 0.5, xmin = -0.5, xmax = 13.5),
            fill = "#E0E0E0", inherit.aes = FALSE) +
  annotate("segment", x = 6.5, xend = 6.5, y = 0.5, yend = 9.5, linetype = "dashed", color = "grey40") +
  geom_errorbarh(data = plot_df %>% filter(row_type == "var"),
                 aes(xmin = plot_low, xmax = plot_high, x = plot_est), height = 0, color = "black", linewidth = 0.7) +
  geom_point(data = plot_df %>% filter(row_type %in% c("var", "ref")),
             aes(x = plot_est), shape = 15, size = 2.5, color = "black") +
  geom_richtext(aes(x = 0, label = Variable, fontface = font_face), hjust = 0, size = 4, fill = NA, label.color = NA, label.padding = unit(0, "pt")) +
  
  geom_text(aes(x = 4.5, label = N_text, fontface = font_face), hjust = 0.5, size = 4) +
  geom_text(aes(x = 9.0, label = hr_text, fontface = font_face), hjust = 0, size = 4) +
  geom_text(aes(x = 12.0, label = p_text, fontface = font_face), hjust = 0, size = 4) +
  
  annotate("text", x = 0, y = 10.2, label = "Prognostic Factor", fontface = "bold", hjust = 0, size = 4) +
  annotate("text", x = 4.5, y = 10.2, label = "n", fontface = "bold", fontstyle = "italic", hjust = 0.5, size = 4) +
  annotate("text", x = 6.5, y = 10.2, label = "Hazard Ratio", fontface = "bold", hjust = 0.5, size = 4) + 
  annotate("text", x = 9.0, y = 10.2, label = "HR (95% CI)", fontface = "bold", hjust = 0, size = 4) +    
  annotate("text", x = 12.0, y = 10.2, label = "P value", fontface = "bold", hjust = 0, size = 4) +
  
  annotate("segment", x = min(ticks_pos) - 0.2, xend = max(ticks_pos) + 0.2, y = 0, yend = 0, color = "black") +
  annotate("segment", x = ticks_pos, xend = ticks_pos, y = 0, yend = -0.2, color = "black") +
  annotate("text", x = ticks_pos, y = -0.6, label = ticks_val, size = 3.5) +
  
  annotate("text", x = 6.3, y = -1.5, label = "\u2190 Beneficial", hjust = 1, size = 4) +
  annotate("text", x = 6.7, y = -1.5, label = "Detrimental \u2192", hjust = 0, size = 4) +
  
  # --- TIGHTENED LIMITS ---
  scale_x_continuous(limits = c(-0.5, 13.5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-2.0, 10.5), expand = c(0, 0)) +
  theme_void() + 
  labs(
    tag = "B",
    caption = "KPS: Karnofsky Performance Scale; MGMT: O<sup>6</sup>-methylguanine-DNA methyltransferase"
  ) +
  theme(
    plot.tag = element_text(face = "bold", size = 18),
    plot.caption = ggtext::element_markdown(size = 12, hjust = 0, color = "black", margin = margin(t = 0)),
    plot.caption.position = "plot", 
    plot.margin = margin(5.5, 10, 10, 10) 
  )

f3c_df <- all_patients %>% filter(Diabetes_Insulin_Status %in% c("Non-Diabetic", "Diabetic (Insulin-User)"))
fit_3c <- survfit(Surv(Survival_months, Status) ~ Diabetes_Insulin_Status, data = f3c_df)
p3c <- fig3_km_helper(fit_3c, f3c_df, "Cohort", c("Non-Diabetic", "Diabetic (Insulin-User)"), tag_label = "C", 
                      palette_colors = c("#E64B35FF", "#00A087FF")) 

f3d_df <- all_patients %>% filter(Diabetes_Insulin_Status %in% c("Diabetic (Non-Insulin)", "Diabetic (Insulin-User)"))
fit_3d <- survfit(Surv(Survival_months, Status) ~ Diabetes_Insulin_Status, data = f3d_df)
p3d <- fig3_km_helper(fit_3d, f3d_df, "Cohort", c("Diabetic (Non-Insulin)", "Diabetic (Insulin-User)"), tag_label = "D", 
                      palette_colors = c("#4DBBD5FF", "#00A087FF")) 

f3e_df <- all_patients %>% filter(Diabetes_Insulin_Status %in% c("Non-Diabetic", "Diabetic (Non-Insulin)"))
fit_3e <- survfit(Surv(Survival_months, Status) ~ Diabetes_Insulin_Status, data = f3e_df)
p3e <- fig3_km_helper(fit_3e, f3e_df, "Cohort", c("Non-Diabetic", "Diabetic (Non-Insulin)"), tag_label = "E", 
                      palette_colors = c("#E64B35FF", "#4DBBD5FF"))

figure3_legend <- paste0(
  "**Figure 3**: Insulin usage in diabetic patients with glioblastoma. ",
  "Kaplan-Meier survival among non-diabetics, non-insulin-using diabetics, and insulin-using diabetics **(A)**. ",
  "Cox proportional hazard ratio of all diabetics, non-insulin-using diabetics and insulin-using diabetics, ",
  "adjusted using significant covariates for diabetics (upper panel: age, KPS and resection status) and ",
  "those significant for non-diabetics (lower panel: age, KPS, resection status, *MGMT* status and treatment) **(B)**. ",
  "Insulin-using diabetics had a shortened survival compared to non-diabetics **(C)** and ",
  "non-insulin-using diabetics **(D)**. There was no survival difference between non-diabetics and ",
  "non-insulin-using diabetics **(E)**.")


layout_fig3 <- "
AAABBB
CCDDEE
"

combined_fig3 <- (p3a$plot + p3b_plot + p3c$plot + p3d$plot + p3e$plot) +
  plot_layout(design = layout_fig3) +
  plot_annotation(
    title = 'Figure 3',
    caption = figure3_legend,
    theme = theme(
      plot.title = element_text(size = 22, face = "bold", color = "black"),
      plot.caption = element_textbox_simple(
        size = 22,
        lineheight = 1.2,
        padding = margin(t = 10, r = 10, b = 10, l = 10),
        margin = margin(t = 20, r = 0, b = 0, l = 0),
        fill = "white" 
      )
    )
  )

ggsave(
  filename = "Figure 3.png",
  plot = combined_fig3,
  device = "png",
  width = 16,
  height = 14,
  units = "in",
  dpi = 300
)


# Figure 4: Insulin + NIDM use survival analysis ---------------------------------
all_patients <- all_patients %>%
  mutate(
    Ins_NIDM_Status = case_when(
      diabetes == "Non-Diabetic" ~ "Non-Diabetic",
      diabetes == "Diabetic" & (Post_Diagnosis_Insulin == 1 | Pre_Diagnosis_Insulin == 1) & NIDM == 1 ~ "Both",
      diabetes == "Diabetic" & (Post_Diagnosis_Insulin == 1 | Pre_Diagnosis_Insulin == 1) & NIDM == 0 ~ "Insulin Only",
      diabetes == "Diabetic" & (Post_Diagnosis_Insulin == 0 & Pre_Diagnosis_Insulin == 0) & NIDM == 1 ~ "NIDM Only",
      diabetes == "Diabetic" & (Post_Diagnosis_Insulin == 0 & Pre_Diagnosis_Insulin == 0) & NIDM == 0 ~ "Neither"
    ),
    Ins_NIDM_Status = factor(
      Ins_NIDM_Status, 
      levels = c("Non-Diabetic", "Neither", "NIDM Only", "Insulin Only", "Both")
    )
  )

fig4_km_helper <- function(fit, data_used, title_label, labs, tag_label, p_coord = c(48, 0.5), palette_colors) {
  n_table <- summary(fit)$table
  if (is.matrix(n_table)) { ns <- n_table[, "records"] } else { ns <- n_table["records"] }
  clean_labels <- paste0(labs, " (n=", ns, ")")
  pval_df <- surv_pvalue(fit, data = data_used)
  p_val <- pval_df$pval
  if (p_val < 0.0001) {
    p_val_str <- "p < 0.0001"
  } else {
    p_val_str <- paste0("p = ", format(round(p_val, 4), nsmall = 4, scientific = FALSE))
  }
  
  p <- ggsurvplot(
    fit,
    data = data_used,
    conf.int = TRUE,
    pval = p_val_str,
    pval.coord = p_coord,
    palette = palette_colors,
    legend.title = title_label,
    legend.labs = clean_labels,    
    legend = c(0.99, 0.95), 
    xlim = c(0, 80),
    xlab = "Time (months)",
    break.time.by = 6,
    ggtheme = theme_bw() + theme(
      plot.title = element_text(face = "bold", hjust = 0.5), 
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.text = element_text(size = 9),
      legend.title = element_text(face = "bold"),
      legend.justification = c("right", "top"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )
  )
  p$plot <- p$plot + 
    labs(tag = tag_label) +
    theme(plot.tag = element_text(face = "bold", size = 16))
  
  return(p)
}

fit_4a <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = all_patients)
fit_4a_sum <- summary(fit_4a)$table
labels_4a <- paste0(
  c("Non-Diabetic", "Neither", "NIDM Only", "Insulin Only", "Both"), 
  ", mOS=", ifelse(is.na(fit_4a_sum[, "median"]), "NR", round(fit_4a_sum[, "median"], 1)), 
  ", 95% CI: ", ifelse(is.na(fit_4a_sum[, "0.95LCL"]), "NR", round(fit_4a_sum[, "0.95LCL"], 1)), 
  "-", ifelse(is.na(fit_4a_sum[, "0.95UCL"]), "NR", round(fit_4a_sum[, "0.95UCL"], 1))
)
p4a <- fig4_km_helper(fit_4a, all_patients, "Insulin / NIDM Cohort", labels_4a, tag_label = "A", 
                      p_coord = c(48, 0.45), palette_colors = c("#E64B35FF", "#4DBBD5FF", "#00A087FF", "#3C5488FF", "#F39B7FFF"))

p4a$plot <- p4a$plot + 
  annotate(
    "text", 
    x = 61,             
    y = 0.56,             
    label = "NR = Not reached", 
    hjust = 1,           
    vjust = 1, 
    size = 9 / .pt,      
    color = "black"
  )

cox_4_m1 <- coxph(Surv(Survival_months, Status) ~ Ins_NIDM_Status + Age_At_Diagnosis + Baseline_KPS + `Resection Status`, data = all_patients, model = TRUE)
cox_4_m2 <- coxph(Surv(Survival_months, Status) ~ Ins_NIDM_Status + Age_At_Diagnosis + Baseline_KPS + `Resection Status` + `Treatment Status` + `MGMT Status`, data = all_patients, model = TRUE)

t4_1 <- tidy(cox_4_m1, exponentiate = TRUE, conf.int = TRUE) %>% filter(str_detect(term, "Ins_NIDM_Status"))
t4_2 <- tidy(cox_4_m2, exponentiate = TRUE, conf.int = TRUE) %>% filter(str_detect(term, "Ins_NIDM_Status"))

n_4_m1 <- as.integer(table(cox_4_m1$model$Ins_NIDM_Status))
n_4_m2 <- as.integer(table(cox_4_m2$model$Ins_NIDM_Status))

plot_df_4 <- data.frame(
  y_order = c(13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1), 
  row_type = c("header", "ref", "var", "var", "var", "var", "spacer", "header", "ref", "var", "var", "var", "var"),
  model_id = c(1, 1, 1, 1, 1, 1, NA, 2, 2, 2, 2, 2, 2),
  Variable = c(
    "**Covariates: Age, KPS, Resection**", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Non-Diabetic (Reference)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Neither", 
    "&nbsp;&nbsp;&nbsp;&nbsp;NIDM Only",
    "&nbsp;&nbsp;&nbsp;&nbsp;Insulin Only",
    "&nbsp;&nbsp;&nbsp;&nbsp;Both",
    "", 
    "**Covariates: Age, KPS, Resection, *MGMT*, Treatment**", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Non-Diabetic (Reference)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Neither", 
    "&nbsp;&nbsp;&nbsp;&nbsp;NIDM Only",
    "&nbsp;&nbsp;&nbsp;&nbsp;Insulin Only",
    "&nbsp;&nbsp;&nbsp;&nbsp;Both"
  ),
  N = c(NA, n_4_m1, NA, NA, n_4_m2),
  estimate = c(NA, 1, t4_1$estimate[1], t4_1$estimate[2], t4_1$estimate[3], t4_1$estimate[4], NA, NA, 1, t4_2$estimate[1], t4_2$estimate[2], t4_2$estimate[3], t4_2$estimate[4]),
  conf.low = c(NA, NA, t4_1$conf.low[1], t4_1$conf.low[2], t4_1$conf.low[3], t4_1$conf.low[4], NA, NA, NA, t4_2$conf.low[1], t4_2$conf.low[2], t4_2$conf.low[3], t4_2$conf.low[4]),
  conf.high = c(NA, NA, t4_1$conf.high[1], t4_1$conf.high[2], t4_1$conf.high[3], t4_1$conf.high[4], NA, NA, NA, t4_2$conf.high[1], t4_2$conf.high[2], t4_2$conf.high[3], t4_2$conf.high[4]),
  p.value = c(NA, NA, t4_1$p.value[1], t4_1$p.value[2], t4_1$p.value[3], t4_1$p.value[4], NA, NA, NA, t4_2$p.value[1], t4_2$p.value[2], t4_2$p.value[3], t4_2$p.value[4])
)

plot_df_4 <- plot_df_4 %>%
  mutate(
    hr_text = case_when(
      row_type == "ref" ~ "1.00 (Reference)",
      row_type == "var" ~ sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high),
      TRUE ~ ""
    ),
    p_text = case_when(
      row_type == "var" & p.value < 0.0001 ~ "<0.0001",
      row_type == "var" ~ sprintf("%.4f", p.value),
      TRUE ~ ""
    ),
    N_text = ifelse(is.na(N), "", as.character(N)),
    font_face = ifelse(row_type == "header", "bold", "plain"),
    plot_est = hr_position(estimate),
    plot_low = hr_position(conf.low),
    plot_high = hr_position(conf.high)
  )

shade_df_4 <- plot_df_4 %>%
  filter(row_type %in% c("ref", "var")) %>%
  group_by(model_id) %>%
  mutate(is_shaded = row_number() %% 2 == 0) %>%
  filter(is_shaded)

p4b_plot <- ggplot(plot_df_4, aes(y = y_order)) +
  geom_rect(data = shade_df_4, aes(ymin = y_order - 0.5, ymax = y_order + 0.5, xmin = -0.5, xmax = 13.5),
            fill = "#E0E0E0", inherit.aes = FALSE) +
  annotate("segment", x = 6.5, xend = 6.5, y = 0.5, yend = 13.5, linetype = "dashed", color = "grey40") +
  geom_errorbarh(data = plot_df_4 %>% filter(row_type == "var"),
                 aes(xmin = plot_low, xmax = plot_high, x = plot_est), height = 0, color = "black", linewidth = 0.7) +
  geom_point(data = plot_df_4 %>% filter(row_type %in% c("var", "ref")),
             aes(x = plot_est), shape = 15, size = 2.5, color = "black") +
  geom_richtext(aes(x = 0, label = Variable, fontface = font_face), hjust = 0, size = 3.5, fill = NA, label.color = NA, label.padding = unit(0, "pt")) +
  
  geom_text(aes(x = 4.5, label = N_text, fontface = font_face), hjust = 0.5, size = 3.5) +
  geom_text(aes(x = 9.0, label = hr_text, fontface = font_face), hjust = 0, size = 3.5) +
  geom_text(aes(x = 12.0, label = p_text, fontface = font_face), hjust = 0, size = 3.5) +
  
  annotate("text", x = 0, y = 14.2, label = "Prognostic Factor", fontface = "bold", hjust = 0, size = 3.5) +
  annotate("text", x = 4.5, y = 14.2, label = "n", fontface = "bold", fontstyle = "italic", hjust = 0.5, size = 3.5) +
  annotate("text", x = 6.5, y = 14.2, label = "Hazard Ratio", fontface = "bold", hjust = 0.5, size = 3.5) +
  annotate("text", x = 9.0, y = 14.2, label = "HR (95% CI)", fontface = "bold", hjust = 0, size = 3.5) +
  annotate("text", x = 12.0, y = 14.2, label = "P value", fontface = "bold", hjust = 0, size = 3.5) +
  
  annotate("segment", x = min(ticks_pos) - 0.2, xend = max(ticks_pos) + 0.2, y = 0, yend = 0, color = "black") +
  annotate("segment", x = ticks_pos, xend = ticks_pos, y = 0, yend = -0.2, color = "black") +
  annotate("text", x = ticks_pos, y = -0.6, label = ticks_val, size = 3) +
  
  annotate("text", x = 6.3, y = -1.5, label = "\u2190 Beneficial", hjust = 1, size = 3.5) +
  annotate("text", x = 6.7, y = -1.5, label = "Detrimental \u2192", hjust = 0, size = 3.5) +
  
  scale_x_continuous(limits = c(-0.5, 13.5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-2.0, 14.5), expand = c(0, 0)) +
  theme_void() + 
  labs(
    tag = "B",
    caption = "KPS: Karnofsky Performance Scale; MGMT: O<sup>6</sup>-methylguanine-DNA methyltransferase"
  ) +
  theme(
    plot.tag = element_text(face = "bold", size = 16),
    plot.caption = ggtext::element_markdown(size = 10, hjust = 0, color = "black", margin = margin(t = 0)),
    plot.caption.position = "plot", 
    plot.margin = margin(5.5, 10, 10, 10) 
  )

f4c_df <- all_patients %>% filter(Ins_NIDM_Status %in% c("NIDM Only", "Insulin Only"))
fit_4c <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = f4c_df)
p4c <- fig4_km_helper(fit_4c, f4c_df, "Cohort", c("NIDM Only", "Insulin Only"), tag_label = "C", 
                      palette_colors = c("#00A087FF", "#3C5488FF")) 

f4d_df <- all_patients %>% filter(Ins_NIDM_Status %in% c("Neither", "Insulin Only"))
fit_4d <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = f4d_df)
p4d <- fig4_km_helper(fit_4d, f4d_df, "Cohort", c("Neither", "Insulin Only"), tag_label = "D", 
                      palette_colors = c("#4DBBD5FF", "#3C5488FF")) 

f4e_df <- all_patients %>% filter(Ins_NIDM_Status %in% c("Neither", "Both"))
fit_4e <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = f4e_df)
p4e <- fig4_km_helper(fit_4e, f4e_df, "Cohort", c("Neither", "Both"), tag_label = "E", 
                      palette_colors = c("#4DBBD5FF", "#F39B7FFF"))

figure4_legend <- paste0(
  "**Figure 4**: The influence of insulin versus non-insulin diabetes medication (NIDM) on ",
  "patient survival. Kaplan-Meier survival showed a difference among patients using ",
  "insulin, NIDM, both and neither **(A)**. Cox proportional hazard ratio among patients using ",
  "insulin, NIDM, both or neither, adjusted using significant covariates for diabetics (upper ",
  "panel: age, KPS and resection status) and those significant for non-diabetics (lower ",
  "panel: age, KPS, resection status, *MGMT* status and treatment) **(B)**. Shortened survival ",
  "was observed in patients using insulin compared to those using NIDM **(C)** or neither **(D)**. ",
  "There is a trend favoring patients using neither over those using both insulin and NIDM **(E)**.")


layout_fig4 <- "
AAABBB
CCDDEE
"

combined_fig4 <- (p4a$plot + p4b_plot + p4c$plot + p4d$plot + p4e$plot) +
  plot_layout(design = layout_fig4) +
  plot_annotation(
    title = 'Figure 4',
    caption = figure4_legend,
    theme = theme(
      plot.title = element_text(size = 22, face = "bold", color = "black"),
      plot.caption = element_textbox_simple(
        size = 22,
        lineheight = 1.2,
        padding = margin(t = 10, r = 10, b = 10, l = 10),
        margin = margin(t = 20, r = 0, b = 0, l = 0),
        fill = "white"
      )
    )
  )

ggsave(
  filename = "Figure 4.png",
  plot = combined_fig4,
  device = "png",
  width = 16,
  height = 14,
  units = "in",
  dpi = 300
)
# Figure 5: Pre/post diagnosis insulin use survival analysis --------------------------------------------------------
all_patients <- all_patients %>%
  mutate(
    Insulin_Use = case_when(
      `Pre_Diagnosis_Insulin` == 0 & `Post_Diagnosis_Insulin` == 0 ~ 0,
      `Pre_Diagnosis_Insulin` == 1 & `Post_Diagnosis_Insulin` == 1 ~ 1,
      `Pre_Diagnosis_Insulin` == 0 & `Post_Diagnosis_Insulin` == 1 ~ 2,
      `Pre_Diagnosis_Insulin` == 1 & `Post_Diagnosis_Insulin` == 0 ~ 3
    ),
    Insulin_Use = factor(Insulin_Use, levels = 0:3, labels = c("-/-", "+/+", "-/+", "+/-")),
    Insulin_Use = as.character(Insulin_Use),
    Insulin_Use = case_when(
      diabetes == "Non-Diabetic" ~ "Non-Diabetic",
      TRUE ~ Insulin_Use
    ),
    Insulin_Use = factor(
      Insulin_Use, 
      levels = c("Non-Diabetic", "-/-", "+/+", "-/+", "+/-")
    )
  )

fig5_km_helper <- function(fit, data_used, title_label, labs, tag_label, p_coord = c(48, 0.5), palette_colors) {
  n_table <- summary(fit)$table
  if (is.matrix(n_table)) { ns <- n_table[, "records"] } else { ns <- n_table["records"] }
  clean_labels <- paste0(labs, " (n=", ns, ")")
  pval_df <- surv_pvalue(fit, data = data_used)
  p_val <- pval_df$pval
  if (p_val < 0.0001) {
    p_val_str <- "p < 0.0001"
  } else {
    p_val_str <- paste0("p = ", format(round(p_val, 4), nsmall = 4, scientific = FALSE))
  }
  
  p <- ggsurvplot(
    fit,
    data = data_used,
    conf.int = TRUE,
    pval = p_val_str,
    pval.coord = p_coord,
    palette = palette_colors,
    legend.title = title_label,
    legend.labs = clean_labels,    
    legend = c(0.99, 0.95), 
    xlim = c(0, 80),
    xlab = "Time (months)",
    break.time.by = 6,
    ggtheme = theme_bw() + theme(
      plot.title = element_text(face = "bold", hjust = 0.5), 
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.text = element_text(size = 9),
      legend.title = element_text(face = "bold"),
      legend.justification = c("right", "top"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )
  )
  p$plot <- p$plot + 
    labs(tag = tag_label) +
    theme(plot.tag = element_text(face = "bold", size = 16))
  
  return(p)
}

fit_5a <- survfit(Surv(Survival_months, Status) ~ Insulin_Use, data = all_patients)
fit_5a_sum <- summary(fit_5a)$table
labels_5a <- paste0(
  c("Non-Diabetic", "-/-", "+/+", "-/+", "+/-"), 
  ", mOS=", ifelse(is.na(fit_5a_sum[, "median"]), "NR", round(fit_5a_sum[, "median"], 1)), 
  ", 95% CI: ", ifelse(is.na(fit_5a_sum[, "0.95LCL"]), "NR", round(fit_5a_sum[, "0.95LCL"], 1)), 
  "-", ifelse(is.na(fit_5a_sum[, "0.95UCL"]), "NR", round(fit_5a_sum[, "0.95UCL"], 1))
)
p5a <- fig5_km_helper(fit_5a, all_patients, "Pre-/Post-Diagnosis Insulin", labels_5a, tag_label = "A", 
                      p_coord = c(48, 0.4), palette_colors = c("#E64B35FF", "#4DBBD5FF", "#00A087FF", "#3C5488FF", "#F39B7FFF"))

p5a$plot <- p5a$plot + 
  annotate(
    "text", 
    x = 61,             
    y = 0.54,             
    label = "NR = Not reached", 
    hjust = 1,           
    vjust = 1, 
    size = 9 / .pt,      
    color = "black"
  )

cox_5_m1 <- coxph(Surv(Survival_months, Status) ~ Insulin_Use + Age_At_Diagnosis + Baseline_KPS + `Resection Status`, data = all_patients, model = TRUE)
cox_5_m2 <- coxph(Surv(Survival_months, Status) ~ Insulin_Use + Age_At_Diagnosis + Baseline_KPS + `Resection Status` + `Treatment Status` + `MGMT Status`, data = all_patients, model = TRUE)

t5_1 <- tidy(cox_5_m1, exponentiate = TRUE, conf.int = TRUE) %>% filter(str_detect(term, "Insulin_Use"))
t5_2 <- tidy(cox_5_m2, exponentiate = TRUE, conf.int = TRUE) %>% filter(str_detect(term, "Insulin_Use"))

n_5_m1 <- as.integer(table(cox_5_m1$model$Insulin_Use))
n_5_m2 <- as.integer(table(cox_5_m2$model$Insulin_Use))

plot_df_5 <- data.frame(
  y_order = c(13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1), 
  row_type = c("header", "ref", "var", "var", "var", "var", "spacer", "header", "ref", "var", "var", "var", "var"),
  model_id = c(1, 1, 1, 1, 1, 1, NA, 2, 2, 2, 2, 2, 2),
  Variable = c(
    "**Covariates: Age, KPS, Resection**", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Non-Diabetic (Reference)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;-/-", 
    "&nbsp;&nbsp;&nbsp;&nbsp;+/+",
    "&nbsp;&nbsp;&nbsp;&nbsp;-/+",
    "&nbsp;&nbsp;&nbsp;&nbsp;+/-",
    "", 
    "**Covariates: Age, KPS, Resection, *MGMT*, Treatment**", 
    "&nbsp;&nbsp;&nbsp;&nbsp;Non-Diabetic (Reference)", 
    "&nbsp;&nbsp;&nbsp;&nbsp;-/-", 
    "&nbsp;&nbsp;&nbsp;&nbsp;+/+",
    "&nbsp;&nbsp;&nbsp;&nbsp;-/+",
    "&nbsp;&nbsp;&nbsp;&nbsp;+/-"
  ),
  N = c(NA, n_5_m1, NA, NA, n_5_m2),
  estimate = c(NA, 1, t5_1$estimate[1], t5_1$estimate[2], t5_1$estimate[3], t5_1$estimate[4], NA, NA, 1, t5_2$estimate[1], t5_2$estimate[2], t5_2$estimate[3], t5_2$estimate[4]),
  conf.low = c(NA, NA, t5_1$conf.low[1], t5_1$conf.low[2], t5_1$conf.low[3], t5_1$conf.low[4], NA, NA, NA, t5_2$conf.low[1], t5_2$conf.low[2], t5_2$conf.low[3], t5_2$conf.low[4]),
  conf.high = c(NA, NA, t5_1$conf.high[1], t5_1$conf.high[2], t5_1$conf.high[3], t5_1$conf.high[4], NA, NA, NA, t5_2$conf.high[1], t5_2$conf.high[2], t5_2$conf.high[3], t5_2$conf.high[4]),
  p.value = c(NA, NA, t5_1$p.value[1], t5_1$p.value[2], t5_1$p.value[3], t5_1$p.value[4], NA, NA, NA, t5_2$p.value[1], t5_2$p.value[2], t5_2$p.value[3], t5_2$p.value[4])
)

plot_df_5 <- plot_df_5 %>%
  mutate(
    hr_text = case_when(
      row_type == "ref" ~ "1.00 (Reference)",
      row_type == "var" ~ sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high),
      TRUE ~ ""
    ),
    p_text = case_when(
      row_type == "var" & p.value < 0.0001 ~ "<0.0001",
      row_type == "var" ~ sprintf("%.4f", p.value),
      TRUE ~ ""
    ),
    N_text = ifelse(is.na(N), "", as.character(N)),
    font_face = ifelse(row_type == "header", "bold", "plain"),
    plot_est = hr_position(estimate),
    plot_low = hr_position(conf.low),
    plot_high = hr_position(conf.high)
  )

shade_df_5 <- plot_df_5 %>%
  filter(row_type %in% c("ref", "var")) %>%
  group_by(model_id) %>%
  mutate(is_shaded = row_number() %% 2 == 0) %>%
  filter(is_shaded)

p5b_plot <- ggplot(plot_df_5, aes(y = y_order)) +
  geom_rect(data = shade_df_5, aes(ymin = y_order - 0.5, ymax = y_order + 0.5, xmin = -0.5, xmax = 13.5),
            fill = "#E0E0E0", inherit.aes = FALSE) +
  annotate("segment", x = 6.5, xend = 6.5, y = 0.5, yend = 13.5, linetype = "dashed", color = "grey40") +
  geom_errorbarh(data = plot_df_5 %>% filter(row_type == "var"),
                 aes(xmin = plot_low, xmax = plot_high, x = plot_est), height = 0, color = "black", linewidth = 0.7) +
  geom_point(data = plot_df_5 %>% filter(row_type %in% c("var", "ref")),
             aes(x = plot_est), shape = 15, size = 2.5, color = "black") +
  geom_richtext(aes(x = 0, label = Variable, fontface = font_face), hjust = 0, size = 3.5, fill = NA, label.color = NA, label.padding = unit(0, "pt")) +
  
  geom_text(aes(x = 4.5, label = N_text, fontface = font_face), hjust = 0.5, size = 3.5) +
  geom_text(aes(x = 9.0, label = hr_text, fontface = font_face), hjust = 0, size = 3.5) +
  geom_text(aes(x = 12.0, label = p_text, fontface = font_face), hjust = 0, size = 3.5) +
  
  annotate("text", x = 0, y = 14.2, label = "Prognostic Factor", fontface = "bold", hjust = 0, size = 3.5) +
  annotate("text", x = 4.5, y = 14.2, label = "n", fontface = "bold", fontstyle = "italic", hjust = 0.5, size = 3.5) +
  annotate("text", x = 6.5, y = 14.2, label = "Hazard Ratio", fontface = "bold", hjust = 0.5, size = 3.5) +
  annotate("text", x = 9.0, y = 14.2, label = "HR (95% CI)", fontface = "bold", hjust = 0, size = 3.5) +
  annotate("text", x = 12.0, y = 14.2, label = "P value", fontface = "bold", hjust = 0, size = 3.5) +
  
  annotate("segment", x = min(ticks_pos) - 0.2, xend = max(ticks_pos) + 0.2, y = 0, yend = 0, color = "black") +
  annotate("segment", x = ticks_pos, xend = ticks_pos, y = 0, yend = -0.2, color = "black") +
  annotate("text", x = ticks_pos, y = -0.6, label = ticks_val, size = 3) +
  
  annotate("text", x = 6.3, y = -1.5, label = "\u2190 Beneficial", hjust = 1, size = 3.5) +
  annotate("text", x = 6.7, y = -1.5, label = "Detrimental \u2192", hjust = 0, size = 3.5) +
  
  scale_x_continuous(limits = c(-0.5, 13.5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-2.0, 14.5), expand = c(0, 0)) +
  theme_void() + 
  labs(
    tag = "B",
    caption = "KPS: Karnofsky Performance Scale; MGMT: O<sup>6</sup>-methylguanine-DNA methyltransferase"
  ) +
  theme(
    plot.tag = element_text(face = "bold", size = 16),
    plot.caption = ggtext::element_markdown(size = 10, hjust = 0, color = "black", margin = margin(t = 10)), # Added the centered formatting fix here too
    plot.caption.position = "plot", 
    plot.margin = margin(5.5, 10, 10, 10) 
  )

f5c_df <- all_patients %>% filter(Insulin_Use == "+/+" | Insulin_Use == "-/-")
fit_5c <- survfit(Surv(Survival_months, Status) ~ Insulin_Use, data = f5c_df)
p5c <- fig5_km_helper(fit_5c, f5c_df, "Cohort", c("-/-", "+/+"), tag_label = "C", 
                      palette_colors = c("#4DBBD5FF", "#00A087FF"))

f5d_df <- all_patients %>% filter(Insulin_Use == "-/-" | Insulin_Use == "-/+")
fit_5d <- survfit(Surv(Survival_months, Status) ~ Insulin_Use, data = f5d_df)
p5d <- fig5_km_helper(fit_5d, f5d_df, "Cohort", c("-/-", "-/+"), tag_label = "D", 
                      palette_colors = c("#4DBBD5FF", "#3C5488FF"))

f5e_df <- all_patients %>% filter(Insulin_Use == "+/+" | Insulin_Use == "-/+")
fit_5e <- survfit(Surv(Survival_months, Status) ~ Insulin_Use, data = f5e_df)
p5e <- fig5_km_helper(fit_5e, f5e_df, "Cohort", c("+/+", "-/+"), tag_label = "E", 
                      palette_colors = c("#00A087FF", "#3C5488FF"))


figure5_legend <- paste0(
  "**Figure 5**: Pre- and post-diagnosis use of insulin among diabetics. Kaplan-Meier ",
  "survival among diabetic patients who did not use insulin (-/-) or used before and after ",
  "(+/+), only after (-/+) or only before diagnosis (+/-) **(A)**. Cox proportional hazard ratio of ",
  "-/-, +/+, -/+ or +/- groups, adjusted using significant covariates for diabetics (upper ",
  "panel: age, KPS and resection status) and those significant for non-diabetics (lower ",
  "panel: age, KPS, resection status, *MGMT* status and treatment) **(B)**. Diabetics who did ",
  "not use insulin (-/-) had significantly prolonged survival compared to those who used ",
  "before and after (+/+) **(C)** and those who used only after (-/+) diagnosis **(D)**. But there ",
  "was no survival difference between those who used insulin after (-/+) and before and ",
  "after (+/+) diagnosis **(E)**."
)

layout_fig5 <- "
AAABBB
CCDDEE
"

combined_fig5 <- (p5a$plot + p5b_plot + p5c$plot + p5d$plot + p5e$plot) +
  plot_layout(design = layout_fig5) +
  plot_annotation(
    title = 'Figure 5',
    caption = figure5_legend,
    theme = theme(
      plot.title = element_text(size = 20, face = "bold", color = "black"),
      plot.caption = element_textbox_simple(
        size = 20,
        lineheight = 1.2,
        padding = margin(t = 10, r = 10, b = 10, l = 10),
        margin = margin(t = 20, r = 0, b = 0, l = 0),
        fill = "white"
      )
    )
  )

ggsave(
  filename = "Figure 5.png",
  plot = combined_fig5,
  device = "png",
  width = 16,
  height = 14,
  units = "in",
  dpi = 300
)

# Figure 6: insulin-dose testing (including permutation test) ------------------------------------------------------------
dose_users <- diabetic %>% filter(Post_Diagnosis_Insulin == 1, Ins_Dosing_Info_Avail == 1)
dose_pending <- with(dose_users,
  !(Insulin_Dose_Review_Status %in% c("reviewed", "excluded")) |
  (Insulin_Dose_Review_Status %in% "reviewed" &
     (!is.finite(Average_Daily_Ins_Dose) | !is.finite(Cumulative_Ins_Dose))))
if (any(dose_pending)) {
  message("Figure 6 deferred: ", sum(dose_pending), " of ", nrow(dose_users),
          " documented insulin users await dose or treatment-day reconciliation.")
} else {
  f6_data <- diabetic %>%
    filter(!is.na(Survival_months), !is.na(Status),
           Post_Diagnosis_Insulin == 0 | Insulin_Dose_Review_Status == "reviewed")

  f6_daily <- f6_data %>%
    filter(!is.na(Average_Daily_Ins_Dose)) %>%
    mutate(Dose_Group = factor(Average_Daily_Ins_Dose > 10, levels = c(FALSE, TRUE),
      labels = c("No or lower dose (<=10 units/day)", "Higher dose (>10 units/day)")))

  f6_cum <- f6_data %>%
    filter(!is.na(Cumulative_Ins_Dose)) %>%
    mutate(Dose_Group = factor(Cumulative_Ins_Dose > 50, levels = c(FALSE, TRUE),
      labels = c("No or lower dose (<=50 units)", "Higher dose (>50 units)")))

  test_dose_cutoff_search <- function(data, dose) {
    cutoffs <- unique(quantile(dose, probs = seq(0.2, 0.8, by = 0.05)))
    cutoffs <- cutoffs[cutoffs < max(dose)]
    if (length(cutoffs) == 0) {
      stop("The insulin dose cutoff search requires at least two distinct dose values.")
    }

    # Keep follow-up time and event status paired when permuting outcomes.
    outcomes <- data[, c("Survival_months", "Status")]
    max_logrank <- function(outcomes) {
      stats <- vapply(cutoffs, function(cutoff) {
        outcomes$group <- dose > cutoff
        survdiff(Surv(Survival_months, Status) ~ group, data = outcomes)$chisq
      }, numeric(1))
      max(c(0, stats), na.rm = TRUE)
    }

    observed <- max_logrank(outcomes)
    n_permutations <- 1000L
    set.seed(2026)
    permuted <- replicate(n_permutations, max_logrank(outcomes[sample.int(nrow(outcomes)), ]))
    exceedances <- sum(permuted >= observed)
    # Use a finite-simulation p-value, including when no permutation reaches the observed statistic.
    p_value <- (exceedances + 1) / (n_permutations + 1)

    list(n = nrow(data), max_stat = observed, exceedances = exceedances,
         n_permutations = n_permutations, p_value = p_value)
  }

  daily_cutoff_test <- test_dose_cutoff_search(f6_daily, f6_daily$Average_Daily_Ins_Dose)
  cum_cutoff_test <- test_dose_cutoff_search(f6_cum, f6_cum$Cumulative_Ins_Dose)

  format_cutoff_search <- function(result) {
    sprintf("Cutoff-search permutation p = %.4f\n%d of %d at least as extreme",
            result$p_value, result$exceedances, result$n_permutations)
  }

  hist_theme <- theme_bw() + theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

  p6a <- ggplot(f6_daily, aes(x = Average_Daily_Ins_Dose)) +
    geom_histogram(binwidth = 5, fill = "#87CEEB", color = "black") +
    labs(tag = "A", x = "Average Daily Insulin (units/day)", y = "Count") +
    hist_theme +
    theme(plot.tag = element_text(face = "bold", size = 16))

  p6c <- ggplot(f6_cum, aes(x = Cumulative_Ins_Dose)) +
    geom_histogram(bins = 40, fill = "#87CEEB", color = "black") +
    scale_x_continuous(
      trans = "log1p",
      labels = scales::comma,
      breaks = c(0, 50, 500, 2500, 10000, 25000)
    ) +
    labs(tag = "C", x = "Cumulative Insulin (units, log-scaled)", y = "Count") +
    hist_theme +
    theme(plot.tag = element_text(face = "bold", size = 16))

  fit_6b <- survfit(Surv(Survival_months, Status) ~ Dose_Group, data = f6_daily)
  p6b <- ggsurvplot(
    fit_6b,
    data = f6_daily,
    conf.int = TRUE,
    pval = format_cutoff_search(daily_cutoff_test),
    pval.coord = c(23, 0.60),
    pval.size =3.5,
    palette = c("#87CEEB", "#FF0000"),
    legend.title = "",
    legend.labs = sprintf("%s (n = %d)", levels(f6_daily$Dose_Group), fit_6b$n),
    legend = c(0.6, 0.85),
    xlim = c(0, 50),
    xlab = "Time (months)",
    ggtheme = hist_theme
  )
  p6b$plot <- p6b$plot + labs(tag = "B") + theme(plot.tag = element_text(face = "bold", size = 16))

  fit_6d <- survfit(Surv(Survival_months, Status) ~ Dose_Group, data = f6_cum)
  p6d <- ggsurvplot(
    fit_6d,
    data = f6_cum,
    conf.int = TRUE,
    pval = format_cutoff_search(cum_cutoff_test),
    pval.coord = c(23, 0.60),
    pval.size = 3.5,
    palette = c("#87CEEB", "#FF0000"),
    legend.title = "",
    legend.labs = sprintf("%s (n = %d)", levels(f6_cum$Dose_Group), fit_6d$n),
    legend = c(0.6, 0.85),
    xlim = c(0, 50),
    xlab = "Time (months)",
    ggtheme = hist_theme
  )
  p6d$plot <- p6d$plot + labs(tag = "D") + theme(plot.tag = element_text(face = "bold", size = 16))


  figure6_legend <- paste0(
    "**Figure 6**: Exploratory comparisons of no or lower insulin dose versus higher dose. ",
    "Distributions **(A, C)** and survival curves **(B, D)** include verified nonuse and documented doses. ",
    "The curves use historical cutoffs of 10 units/day **(B)** and 50 units **(D)**. ",
    "The permutation p-values test the maximum statistic across the cutoff search. ",
    "Average daily dose equals cumulative post-diagnosis units divided by distinct documented treatment days among users."
  )

  layout_fig6 <- "
  AB
  CD
  "

  combined_fig6 <- (p6a + p6b$plot + p6c + p6d$plot) +
    plot_layout(design = layout_fig6) +
    plot_annotation(
      title = 'Figure 6',
      caption = figure6_legend,
      theme = theme(
        plot.title = element_text(size = 16, face = "bold", color = "black"),
        plot.caption = element_textbox_simple(
          size = 16,
          lineheight = 1.2,
          padding = margin(t = 10, r = 10, b = 10, l = 10),
          margin = margin(t = 20, r = 0, b = 0, l = 0),
          fill = "white"
        )
      )
    )

  ggsave(
    filename = "Figure 6.png",
    plot = combined_fig6,
    device = "png",
    width = 12,
    height = 10,
    units = "in",
    dpi = 300
  )
}





# Supplementary Figure 1: Neither vs both, neither vs NIDM(s), and insulin vs both KM survival analysis --------------
# Graph A: Neither vs. Both
supp1_a_df <- all_patients %>% filter(Ins_NIDM_Status %in% c("NIDM Only", "Both"))
fit_s1a <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = supp1_a_df)
p_s1a <- fig4_km_helper(
  fit_s1a, 
  supp1_a_df, 
  "Cohort", 
  c("NIDM Only", "Both"), 
  tag_label = "A", 
  palette_colors = c("#00A087FF", "#F39B7FFF")
)

# Graph B: Neither vs. NIDM Only
supp1_b_df <- all_patients %>% filter(Ins_NIDM_Status %in% c("Neither", "NIDM Only"))
fit_s1b <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = supp1_b_df)
p_s1b <- fig4_km_helper(
  fit_s1b, 
  supp1_b_df, 
  "Cohort", 
  c("Neither", "NIDM Only"), 
  tag_label = "B", 
  palette_colors = c("#4DBBD5FF", "#00A087FF")
)

# Graph C: Insulin Only vs. Both
supp1_c_df <- all_patients %>% filter(Ins_NIDM_Status %in% c("Insulin Only", "Both"))
fit_s1c <- survfit(Surv(Survival_months, Status) ~ Ins_NIDM_Status, data = supp1_c_df)
p_s1c <- fig4_km_helper(
  fit_s1c, 
  supp1_c_df, 
  "Cohort", 
  c("Insulin Only", "Both"), 
  tag_label = "C", 
  palette_colors = c("#3C5488FF", "#F39B7FFF")
)

supp_figure1_legend <- paste0(
  "**Supplementary Figure 1**: Additional analysis on the influence of insulin versus non-insulin",
  " diabetes medications (NIDM) on patient survival. Compared to patients using ",
  "both insulin and NIDM, there is a trend favoring those using NIDM only **(A)**. No ",
  "difference was seen in survival between patients using NIDM and neither **(B)**, or ",
  "between those using insulin only and both insulin and NIDM **(D)**." 
)

layout_sfig1 <- "
ABC
"

combined_sfig1 <- (p_s1a$plot + p_s1b$plot + p_s1c$plot) +
  plot_layout(design = layout_sfig1) +
  plot_annotation(
    title = 'Supplementary Figure 1',
    caption = supp_figure1_legend,
    theme = theme(
      plot.title = element_text(size = 26, face = "bold", color = "black"),
      plot.caption = element_textbox_simple(
        size = 26,
        lineheight = 1.2,
        padding = margin(t = 10, r = 10, b = 10, l = 10),
        margin = margin(t = 20, r = 0, b = 0, l = 0),
        fill = "white"
      )
    )
  )

ggsave(
  filename = "Supplementary Figure 1.png",
  plot = combined_sfig1,
  device = "png",
  width = 18,
  height = 6.5,
  units = "in",
  dpi = 300
)

# Supplementary Figure 2: HbA1c, Steroid Dosing + Complication Count histograms --------------------------------------------
#make sure wilcoxon is spelled out
#chi-squared test spelled out
#make sure HD (>4mg) and LD (<= 4 mg)
supp_fig2_df <- diabetic %>%
  filter(!is.na(Post_Diagnosis_Insulin)) %>%
  mutate(
    Insulin_Group = factor(Post_Diagnosis_Insulin, levels = c(0, 1), labels = c("No Insulin", "Insulin")),
    Complication_Count = na_if(vapply(strsplit(Diabetes_Complications, ",", fixed = TRUE),
      function(codes) sum(nzchar(trimws(codes), keepNA = TRUE)), integer(1)), 0L)
  )

complication_availability <- with(supp_fig2_df, table(
  Insulin_Group, Complication_Data = factor(is.na(Complication_Count),
    levels = c(FALSE, TRUE), labels = c("Observed", "Missing"))
))
print(complication_availability)

supp_fig2_comp <- supp_fig2_df %>% filter(!is.na(Complication_Count))
wilcox_comp <- wilcox.test(Complication_Count ~ Insulin_Group, data = supp_fig2_comp)
chisq_comp <- chisq.test(with(supp_fig2_comp, table(Complication_Count, Insulin_Group)))

supp_fig2_dex <- supp_fig2_df %>%
  filter(!is.na(Average_Dex_Dose)) %>%
  mutate(Dex_HD_LD = if_else(Average_Dex_Dose <= 4, "Low Dose (<= 4mg)", "High Dose (> 4mg)"))
wilcox_dex <- wilcox.test(Average_Dex_Dose ~ Insulin_Group, data = supp_fig2_dex)
chisq_dex_hdld <- chisq.test(with(supp_fig2_dex, table(Dex_HD_LD, Insulin_Group)))

supp_fig2_df_hba1c <- supp_fig2_df %>% filter(!is.na(Baseline_HA1c) & Baseline_HA1c > 0)
wilcox_HbA1c <- wilcox.test(Baseline_HA1c ~ Insulin_Group, data = supp_fig2_df_hba1c)

supp2_theme <- theme_bw() + theme(
  plot.title = element_text(face = "bold", hjust = 0.5, size = 11),
  legend.position = "bottom",
  legend.title = element_blank(),
  panel.grid.minor = element_blank()
)

# Graph A: Complications
df_A <- supp_fig2_comp %>%
  count(Insulin_Group, Complication_Count) %>%
  tidyr::complete(Insulin_Group, Complication_Count, fill = list(n = 0)) %>%
  group_by(Insulin_Group) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup()

supp2_A <- ggplot(df_A, aes(x = factor(Complication_Count), y = pct, fill = Insulin_Group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.8, color = "black") +
  scale_fill_manual(values = c("No Insulin" = "#1f77b4", "Insulin" = "#d62728")) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(name = "Number of Complications") +
  labs(tag = "A", title = "Diabetic Complication Count", y = "Percentage of Group") +
  annotate("text", x = Inf, y = Inf, hjust = 1, vjust = 1, size = 3.5,
           label = sprintf("\nWilcoxon p = %.4f  \nChi-squared p = %.4f  ", wilcox_comp$p.value, chisq_comp$p.value)) +
  supp2_theme


# Graph B: HbA1c (Previously C)
df_B <- supp_fig2_df_hba1c %>%
  filter(!is.na(Baseline_HA1c)) %>%
  mutate(Bin_Start = floor(Baseline_HA1c),
         Bin_Mid = Bin_Start + 0.5) %>%
  count(Insulin_Group, Bin_Mid) %>%
  tidyr::complete(Insulin_Group, Bin_Mid, fill = list(n = 0)) %>%
  group_by(Insulin_Group) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup()

supp2_B <- ggplot(df_B, aes(x = Bin_Mid, y = pct, fill = Insulin_Group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.8, color = "black") +
  scale_fill_manual(values = c("No Insulin" = "#1f77b4", "Insulin" = "#d62728")) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(name = "HbA1c (%)", breaks = seq(4, 16, by = 2)) +
  labs(tag = "B", title = "Baseline HbA1c", y = "Percentage of Group") +
  annotate("text", x = Inf, y = Inf, hjust = 1, vjust = 1, size = 3.5,
           label = sprintf("\nWilcoxon p = %.4f  ", wilcox_HbA1c$p.value)) +
  supp2_theme


# Graph C: Steroid Dose (Previously B)
df_C <- supp_fig2_dex %>%
  mutate(Bin_Start = floor(Average_Dex_Dose / 2.5) * 2.5,
         Bin_Mid = Bin_Start + 1.25) %>%
  count(Insulin_Group, Bin_Mid) %>%
  tidyr::complete(Insulin_Group, Bin_Mid, fill = list(n = 0)) %>%
  group_by(Insulin_Group) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup()

supp2_C <- ggplot(df_C, aes(x = Bin_Mid, y = pct, fill = Insulin_Group)) +
  geom_col(position = position_dodge(width = 2.0), width = 2.0, color = "black") +
  scale_fill_manual(values = c("No Insulin" = "#1f77b4", "Insulin" = "#d62728")) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(name = "Average Dexamethasone Dose (mg/day)", breaks = seq(0, 30, by = 5)) +
  labs(tag = "C", title = "Average Dexamethasone Dose (Cutoff = 4mg/day)", y = "Percentage of Group") +
  annotate("text", x = Inf, y = Inf, hjust = 1, vjust = 1, size = 3.5,
           label = sprintf("\nWilcoxon p = %.4f  \nHigh vs Low Dose Chi-squared p = %.4f  ", wilcox_dex$p.value, chisq_dex_hdld$p.value)) +
  supp2_theme

supp_figure2_legend <- paste0(
  "**Supplementary Figure 2**: Recorded complications **(A)**, HbA1c **(B)**, and average ",
  "dexamethasone dose **(C)** by insulin use within the diabetes cohort. ",
  sprintf("Complication counts were missing for %d nonusers and %d insulin users. ",
          complication_availability["No Insulin", "Missing"],
          complication_availability["Insulin", "Missing"]),
  "Each panel uses patients with a recorded value for that measure."
)

layout_sfig2 <- "
ABC
"

combined_sfig2 <- (supp2_A + supp2_B + supp2_C) +
  plot_layout(design = layout_sfig2) +
  plot_annotation(
    title = 'Supplementary Figure 2',
    caption = supp_figure2_legend,
    theme = theme(
      plot.title = element_text(size = 20, face = "bold", color = "black"),
      plot.caption = element_textbox_simple(
        size = 20,
        lineheight = 1.2,
        padding = margin(t = 10, r = 10, b = 10, l = 10),
        margin = margin(t = 20, r = 0, b = 0, l = 0),
        fill = "white"
      )
    )
  )

ggsave(
  filename = "Supplementary Figure 2.png",
  plot = combined_sfig2,
  device = "png",
  width = 14,
  height = 7,
  units = "in",
  dpi = 300
)






# Supplementary Figure 3: Tumor/FLAIR measurement analysis -----------------------------
message("Supplementary Figure 3 deferred pending MRI interval and eligibility review. See mri_audit.md.")


# UNUSED FIGURES -------------------------------------------------------
# Supplementary Figure 1: Univariate survival analysis for treatment status + MGMT status sensitivity --------------------------------
supp1_tx_df <- diabetic %>% 
  mutate(safe_treatment = `Treatment Status`) %>% 
  filter(!is.na(safe_treatment))

fit_s1a <- survfit(Surv(Survival_months, Status) ~ safe_treatment, data = supp1_tx_df)
p_s1a <- fig2_km_helper(
  fit_s1a, 
  supp1_tx_df, 
  "Treatment Status", 
  c("None", "RT Only", "Chemotherapy Only", "TMZ/RT Only", "TMZ/RT & 1+ Line"), 
  tag_label = "A",
  p_coord = c(48, 0.5) 
)

supp1_mgmt_meth_df <- diabetic %>%
  mutate(
    MGMT_Sens_Meth = case_when(
      `MGMT Status` == "Unknown" ~ "Methylated",
      TRUE ~ as.character(`MGMT Status`)
    ),
    MGMT_Sens_Meth = factor(MGMT_Sens_Meth, levels = c("Methylated", "Unmethylated"))
  )

fit_s1b <- survfit(Surv(Survival_months, Status) ~ MGMT_Sens_Meth, data = supp1_mgmt_meth_df)
p_s1b <- fig2_km_helper(
  fit_s1b, 
  supp1_mgmt_meth_df, 
  expression(bolditalic("MGMT") ~ bold("Status (Unknowns=Meth)")), 
  c("Methylated", "Unmethylated"), 
  tag_label = "B"
)

supp1_mgmt_unmeth_df <- diabetic %>%
  mutate(
    MGMT_Sens_Unmeth = case_when(
      `MGMT Status` == "Unknown" ~ "Unmethylated",
      TRUE ~ as.character(`MGMT Status`)
    ),
    MGMT_Sens_Unmeth = factor(MGMT_Sens_Unmeth, levels = c("Methylated", "Unmethylated"))
  )

fit_s1c <- survfit(Surv(Survival_months, Status) ~ MGMT_Sens_Unmeth, data = supp1_mgmt_unmeth_df)
p_s1c <- fig2_km_helper(
  fit_s1c, 
  supp1_mgmt_unmeth_df, 
  expression(bolditalic("MGMT") ~ bold("Status (Unknowns=Unmeth)")), 
  c("Methylated", "Unmethylated"), 
  tag_label = "C"
)

pdf("Supplementary Figure 1.pdf", width = 18, height = 6)
gridExtra::grid.arrange(
  p_s1a$plot, p_s1b$plot, p_s1c$plot, 
  ncol = 3
)
dev.off()

# Supplementary Table 1: Multivariate survival analysis of prognostic factors (stratified age) ------------------
format_p <- function(x) { ifelse(x < 0.0001, "<0.0001", sprintf("%.4f", x)) }

shared_labels_t2 <- list(
  `Age (yrs.)`         ~ "Age at Diagnosis", 
  Baseline_KPS         ~ "Baseline KPS (Continuous)",
  `Resection Status`   ~ "Resection Status",
  `MGMT Status`        ~ "MGMT Status",
  `Treatment Status`   ~ "Treatment Status"
)

all_patients$`MGMT Status` <- relevel(factor(all_patients$`MGMT Status`), ref = "Unmethylated")

all_patients$`Treatment Status` <- relevel(factor(all_patients$`Treatment Status`), ref = "TMZ/RT Only")

t2_cox_nondiab <- coxph(
  Surv(Survival_months, Status) ~ `Age (yrs.)` + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = all_patients,
  subset = (diabetes == "Non-Diabetic")
)

t2_tbl_nondiab <- tbl_regression(
  t2_cox_nondiab, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_t2
)

t2_cox_diab <- coxph(
  Surv(Survival_months, Status) ~ `Age (yrs.)` + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = all_patients,
  subset = (diabetes == "Diabetic")
)

t2_tbl_diab <- tbl_regression(
  t2_cox_diab, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_t2
) 

tbl_merge(
  tbls = list(t2_tbl_nondiab, t2_tbl_diab),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics Only**")
) %>%
  modify_header(label = "**Prognostic Factor**") %>%
  modify_caption("**Supplementary Table 1: Prognostic Factor Multivariable Cox Models**") %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  as_gt() %>%
  tab_options(
    table.font.size = px(12),        
    data_row.padding = px(3),        
    row_group.padding = px(4)
  ) %>%
  tab_source_note(
    source_note = "Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O6-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection; RT = Radiation Therapy; TMZ = Temozolomide."
  ) %>%
  gtsave(filename = "Supplementary Table 1.pdf", vwidth = 1000, expand = 10)




#Table 2a: Removing Unknown MGMT only ----------------
df_v1 <- all_patients %>% filter(`MGMT Status` != "Unknown")

df_v1$`MGMT Status` <- relevel(factor(df_v1$`MGMT Status`), ref = "Unmethylated")
df_v1$`Treatment Status` <- relevel(factor(df_v1$`Treatment Status`), ref = "TMZ/RT Only")

format_p <- function(x) { ifelse(x < 0.0001, "<0.0001", sprintf("%.4f", x)) }

shared_labels_s1 <- list(
  Age_At_Diagnosis     ~ "Age at Diagnosis (Continuous)", 
  Baseline_KPS         ~ "Baseline KPS (Continuous)",
  `Resection Status`   ~ "Resection Status",
  `MGMT Status`        ~ "MGMT Status",
  `Treatment Status`   ~ "Treatment Status"
)

# 2. Models
supp_t1_cox_nondiab_v1 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = df_v1,
  subset = (diabetes == "Non-Diabetic")
)
supp_t1_tbl_nondiab_v1 <- tbl_regression(
  supp_t1_cox_nondiab_v1, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

supp_t1_cox_diab_v1 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = df_v1,
  subset = (diabetes == "Diabetic")
)
supp_t1_tbl_diab_v1 <- tbl_regression(
  supp_t1_cox_diab_v1, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

# 3. Table Merge & Export
tbl_merge(
  tbls = list(supp_t1_tbl_nondiab_v1, supp_t1_tbl_diab_v1),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics Only**")
) %>%
  modify_header(label = "**Prognostic Factor**") %>%
  modify_caption("**Table 2 (V1)**: Prognostic factor multivariable cox models**") %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  as_gt() %>%
  tab_options(
    table.font.size = px(12),        
    data_row.padding = px(3),        
    row_group.padding = px(4)
  ) %>%
  tab_source_note(
    source_note = "Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O6-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection; RT = Radiation Therapy; TMZ = Temozolamide."
  ) %>%
  gtsave(filename = "Table 2a (Unknown MGMT Removed Only).pdf", vwidth = 1000, expand = 10)




#Table 2b: Removing Unknown MGMT + Unmethylated* vs. Methylated ---------
# 1. Data Prep: Group Unknowns into Unmethylated*
df_v2 <- all_patients %>%
  mutate(`MGMT Status` = case_when(
    `MGMT Status` %in% c("Unmethylated", "Unknown") ~ "Unmethylated*",
    TRUE ~ as.character(`MGMT Status`)
  ))

df_v2$`MGMT Status` <- relevel(factor(df_v2$`MGMT Status`), ref = "Unmethylated*")
df_v2$`Treatment Status` <- relevel(factor(df_v2$`Treatment Status`), ref = "TMZ/RT Only")

# 2. Models
supp_t1_cox_nondiab_v2 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = df_v2,
  subset = (diabetes == "Non-Diabetic")
)
supp_t1_tbl_nondiab_v2 <- tbl_regression(
  supp_t1_cox_nondiab_v2, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

supp_t1_cox_diab_v2 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = df_v2,
  subset = (diabetes == "Diabetic")
)
supp_t1_tbl_diab_v2 <- tbl_regression(
  supp_t1_cox_diab_v2, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

# 3. Table Merge & Export
tbl_merge(
  tbls = list(supp_t1_tbl_nondiab_v2, supp_t1_tbl_diab_v2),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics Only**")
) %>%
  modify_header(label = "**Prognostic Factor**") %>%
  modify_caption("**Table 2 (V2)**: Prognostic factor multivariable cox models**") %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  as_gt() %>%
  tab_options(
    table.font.size = px(12),        
    data_row.padding = px(3),        
    row_group.padding = px(4)
  ) %>%
  tab_source_note(
    source_note = "Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O6-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection; RT = Radiation Therapy; TMZ = Temozolamide. *Unmethylated MGMT status includes patients with unknown status."
  ) %>%
  gtsave(filename = "Table 2b (Unknowns Grouped with Unmethylated.pdf", vwidth = 1000, expand = 10)

#Table 2c: Removing Unknown MGMT + Methylated* vs. Unmethylated -------
# 1. Data Prep: Group Unknowns into Methylated*
df_v3 <- all_patients %>%
  mutate(`MGMT Status` = case_when(
    `MGMT Status` %in% c("Methylated", "Unknown") ~ "Methylated*",
    TRUE ~ as.character(`MGMT Status`)
  ))

df_v3$`MGMT Status` <- relevel(factor(df_v3$`MGMT Status`), ref = "Unmethylated")
df_v3$`Treatment Status` <- relevel(factor(df_v3$`Treatment Status`), ref = "TMZ/RT Only")

# 2. Models
supp_t1_cox_nondiab_v3 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = df_v3,
  subset = (diabetes == "Non-Diabetic")
)
supp_t1_tbl_nondiab_v3 <- tbl_regression(
  supp_t1_cox_nondiab_v3, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

supp_t1_cox_diab_v3 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = df_v3,
  subset = (diabetes == "Diabetic")
)
supp_t1_tbl_diab_v3 <- tbl_regression(
  supp_t1_cox_diab_v3, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

# 3. Table Merge & Export
tbl_merge(
  tbls = list(supp_t1_tbl_nondiab_v3, supp_t1_tbl_diab_v3),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics Only**")
) %>%
  modify_header(label = "**Prognostic Factor**") %>%
  modify_caption("**Table 2 (V3)**: Prognostic factor multivariable cox models**") %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  as_gt() %>%
  tab_options(
    table.font.size = px(12),        
    data_row.padding = px(3),        
    row_group.padding = px(4)
  ) %>%
  tab_source_note(
    source_note = "Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O6-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection; RT = Radiation Therapy; TMZ = Temozolamide. *Methylated MGMT status includes patients with unknown status."
  ) %>%
  gtsave(filename = "Table 2c (Unknowns Grouped with Methylated.pdf", vwidth = 1000, expand = 10)


#Table 2d: Removing Unknown MGMT + Treatment Status -------
# 1. Data Prep: Remove unknowns
df_v4 <- all_patients %>% filter(`MGMT Status` != "Unknown")

df_v4$`MGMT Status` <- relevel(factor(df_v4$`MGMT Status`), ref = "Unmethylated")
# No need to relevel Treatment Status since we are dropping it from the model

# Adjusted labels map without Treatment Status
shared_labels_v4 <- list(
  Age_At_Diagnosis     ~ "Age at Diagnosis (Continuous)", 
  Baseline_KPS         ~ "Baseline KPS (Continuous)",
  `Resection Status`   ~ "Resection Status",
  `MGMT Status`        ~ "MGMT Status"
)

# 2. Models (Treatment Status removed from formulas)
supp_t1_cox_nondiab_v4 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status`,
  data = df_v4,
  subset = (diabetes == "Non-Diabetic")
)
supp_t1_tbl_nondiab_v4 <- tbl_regression(
  supp_t1_cox_nondiab_v4, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_v4
)

supp_t1_cox_diab_v4 <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status`,
  data = df_v4,
  subset = (diabetes == "Diabetic")
)
supp_t1_tbl_diab_v4 <- tbl_regression(
  supp_t1_cox_diab_v4, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_v4
)

# 3. Table Merge & Export
tbl_merge(
  tbls = list(supp_t1_tbl_nondiab_v4, supp_t1_tbl_diab_v4),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics Only**")
) %>%
  modify_header(label = "**Prognostic Factor**") %>%
  modify_caption("**Table 2 (V4)**: Prognostic factor multivariable cox models**") %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  as_gt() %>%
  tab_options(
    table.font.size = px(12),        
    data_row.padding = px(3),        
    row_group.padding = px(4)
  ) %>%
  tab_source_note(
    source_note = "Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O6-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection."
  ) %>%
  gtsave(filename = "Table 2d (MGMT Unknowns + Tx Status Removed).pdf", vwidth = 1000, expand = 10)

# figure 5: inverse probability weighting for insulin-use exposure ---------------------------------------------------------------
f4_data <- diabetic %>%
  filter(!is.na(Post_Diagnosis_Insulin), !is.na(Baseline_KPS)) %>%
  dplyr::select(Survival_months, Status, Post_Diagnosis_Insulin, 
                Age_At_Diagnosis, `Baseline KPS`, `Resection Status`, 
                `Treatment Status`, `MGMT Status`, Sex, `Average_Dex_Dose`, NIDM) %>%
  na.omit()

ps_model <- glm(
  Post_Diagnosis_Insulin ~ Age_At_Diagnosis + `Baseline KPS` + `Resection Status` + 
    `Treatment Status` + `MGMT Status` + Sex + `Average_Dex_Dose` + NIDM,
  family = binomial(link = "logit"),
  data = f4_data
)

f4_data$PS <- predict(ps_model, type = "response")
p_insulin <- mean(f4_data$Post_Diagnosis_Insulin == 1)

f4_data <- f4_data %>%
  mutate(
    IPW_stabilized = ifelse(
      Post_Diagnosis_Insulin == 1,
      p_insulin / PS,
      (1 - p_insulin) / (1 - PS)
    ),
    Insulin_Factor = factor(Post_Diagnosis_Insulin, 
                            levels = c(1, 0), 
                            labels = c("Insulin-User", "No Insulin"))
  )

lower_bound <- quantile(f4_data$IPW_stabilized, 0.01)
upper_bound <- quantile(f4_data$IPW_stabilized, 0.99)


f4_data <- f4_data %>%
  mutate(
    IPW_truncated = case_when(
      IPW_stabilized > upper_bound ~ upper_bound,
      IPW_stabilized < lower_bound ~ lower_bound,
      TRUE ~ IPW_stabilized
    )
  )

ipw_cox <- coxph(
  Surv(Survival_months, Status) ~ Insulin_Factor,
  data = f4_data,
  weights = IPW_truncated,
  robust = TRUE 
)

robust_p <- summary(ipw_cox)$robscore["pvalue"]
if (robust_p < 0.0001) {
  ipw_pval_str <- "p < 0.0001 (Weighted)"
} else {
  ipw_pval_str <- paste0("p = ", format(round(robust_p, 4), nsmall = 4), " (Weighted)")
}

ipw_fit <- survfit(
  Surv(Survival_months, Status) ~ Insulin_Factor,
  data = f4_data,
  weights = IPW_truncated
)

fig4_plot <- ggsurvplot(
  ipw_fit,
  data = f4_data,
  conf.int = TRUE,
  pval = ipw_pval_str, 
  pval.coord = c(48, 0.5),
  palette = "npg",
  legend.title = "IPW Adjusted Cohort",
  legend.labs = sprintf("%s (n = %d)", levels(f4_data$Insulin_Factor),
                        as.integer(table(f4_data$Insulin_Factor))),
  legend = c(0.99, 0.95),
  xlim = c(0, 80),
  xlab = "Time (months)",
  break.time.by = 6,
  ggtheme = theme_bw() + theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.text = element_text(size = 9),
    legend.title = element_text(face = "bold"),
    legend.justification = c("right", "top"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )
)

fig4_plot$plot <- fig4_plot$plot + 
  labs(title = "IPW-Adjusted Survival by Insulin-Use Exposure") +
  theme(plot.margin = margin(5, 5, 5, 5, unit="pt"))

ggsave("IPW-KM Surve.pdf", plot = fig4_plot$plot, width = 8, height = 6)







# Table 1 .docx -----
library(flextable)
library(officer)
library(gtsummary)
library(dplyr)

heavy_border <- fp_border(color = "black", width = 1.5)
light_border <- fp_border(color = "#D3D3D3", width = 0.5)

table1 <-
  tbl_summary(
    all_patients %>% dplyr::mutate(diabetes = factor(diabetes, levels = c("Non-Diabetic", "Diabetic"), labels = c("Non-Diabetics", "Diabetics"))),
    include = c(`Age (yrs.)`, `Age_At_Diagnosis`, `Sex`, `Baseline KPS`, `Baseline_KPS`, `Resection Status`, 
                `MGMT Status`, `KI67`, `Ki67`, `Treatment Status`),
    by = diabetes,
    missing = "no",
    type = all_continuous() ~ "continuous", 
    statistic = all_continuous() ~ "{median} ({min}, {max})",
    digits = list(
      `Age_At_Diagnosis` ~ function(x) ifelse(x < 1, "<1", as.character(round(x, 0)))
    ),
    label = list(
      `Age (yrs.)` ~ "Age (years)",
      KI67 ~ "Ki-67 Index",
      `Baseline KPS` ~ "Baseline KPS",
      `MGMT Status` ~ "MGMT Status"
    )
  ) |> 
  add_p(
    test = list(all_categorical() ~ "chisq.test", all_continuous() ~ "wilcox.test")
  ) %>%
  modify_footnote(everything() ~ NA) %>%
  modify_header(
    label = "Variable",
    all_stat_cols() ~ "{level}\nn = {n}¹", 
    p.value = "p value"
  ) |>
  bold_labels() |>
  modify_table_body(
    ~ .x %>%
      dplyr::mutate(
        label = ifelse(grepl("80", label) & !grepl("61", label), ">80", label), 
        label = ifelse(var_type == "continuous", "Median", label),
        row_type = ifelse(var_type == "continuous", "level", row_type),
        p_fmt = ifelse(is.na(p.value), NA_character_, 
                       ifelse(p.value < 0.0001, "<0.0001", format(round(p.value, 4), nsmall = 4))),
        p.value = dplyr::case_when(
          !is.na(p.value) & var_type %in% c("categorical", "dichotomous") ~ paste0(p_fmt, "²"),
          !is.na(p.value) & var_type == "continuous" ~ paste0(p_fmt, "³"),
          TRUE ~ p_fmt
        ),
        label = ifelse(row_type == "level", paste0("\U00A0\U00A0\U00A0\U00A0", label), label)
      ) %>%
      dplyr::select(-p_fmt)
  ) |>
  modify_fmt_fun(p.value ~ function(x) x)

table1 %>%
  as_flex_table() %>%
  border_remove() %>% 
  
  hline(part = "body", border = light_border) %>%
  hline_top(part = "header", border = heavy_border) %>%
  hline_bottom(part = "header", border = heavy_border) %>%
  hline_bottom(part = "body", border = heavy_border) %>%
  
  flextable::valign(valign = "center", part = "all") %>%           
  flextable::padding(padding = 0, part = "all") %>%                
  flextable::line_spacing(space = 1, part = "all") %>%             
  flextable::height_all(height = 0.1, part = "all") %>%            
  flextable::hrule(rule = "atleast", part = "all") %>%             
  
  set_table_properties(layout = "fixed") %>%
  width(j = 1, width = 2.5) %>%  
  width(j = 2:4, width = 1.2) %>% 
  
  flextable::font(fontname = "Arial", part = "all") %>%
  flextable::fontsize(size = 10, part = "all") %>%
  flextable::fontsize(size = 9, part = "footer") %>%
  flextable::align(j = 2:4, align = "center", part = "all") %>%
  flextable::align(j = 1, align = "left", part = "all") %>%
  flextable::bold(part = "header") %>%
  
  set_caption(caption = as_paragraph(as_b("Table 1: "), "Demographic data and univariate analysis on non-diabetic and diabetic patients."),
              align_with_table = FALSE, 
              fp_p = fp_par(text.align = "left") 
  ) %>%
  add_footer_lines(values = paste0(
    "¹ n (%); Median (Min, Max)\n",
    "² Pearson's Chi-squared test\n",
    "³ Wilcoxon rank sum test\n\n",
    "KPS = Karnofsky Performance Scale; STR = Subtotal Resection; GTR = Gross Total Resection; ",
    "MGMT = O⁶-methylguanine-DNA methyltransferase; RT = Radiation Therapy; TMZ = Temozolomide"
  )) %>%
  
  save_as_docx(path = "Table 1.docx")



# Table 2 .docx ------
format_p <- function(x) { ifelse(x < 0.0001, "<0.0001", sprintf("%.4f", x)) }

shared_labels_s1 <- list(
  Age_At_Diagnosis     ~ "Age at Diagnosis (Continuous)", 
  Baseline_KPS         ~ "Baseline KPS (Continuous)",
  `Resection Status`   ~ "Resection Status",
  `MGMT Status`        ~ "MGMT Status",
  `Treatment Status`   ~ "Treatment Status"
)

all_patients$`MGMT Status` <- relevel(factor(all_patients$`MGMT Status`), ref = "Unmethylated")

all_patients$`Treatment Status` <- factor(
  all_patients$`Treatment Status`, 
  levels = c("None", "RT Only", "Chemotherapy Only", "TMZ/RT Only", "TMZ/RT & 1+ Line")
)

supp_t1_cox_nondiab <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = all_patients,
  subset = (diabetes == "Non-Diabetic")
)

supp_t1_tbl_nondiab <- tbl_regression(
  supp_t1_cox_nondiab, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

supp_t1_cox_diab <- coxph(
  Surv(Survival_months, Status) ~ Age_At_Diagnosis + Baseline_KPS + 
    `Resection Status` + `MGMT Status` + `Treatment Status`,
  data = all_patients,
  subset = (diabetes == "Diabetic")
)

supp_t1_tbl_diab <- tbl_regression(
  supp_t1_cox_diab, exponentiate = TRUE, pvalue_fun = format_p, label = shared_labels_s1
)

std_border <- fp_border(color = "black", width = 1)

heavy_border <- fp_border(color = "black", width = 1.5)
light_border <- fp_border(color = "#D3D3D3", width = 0.5)

tbl_merge(
  tbls = list(supp_t1_tbl_nondiab, supp_t1_tbl_diab),
  tab_spanner = c("**Non-Diabetics**", "**Diabetics**") 
) %>%
  modify_header(
    label = "**Prognostic Factor**", 
    p.value_1 = "**p value**", 
    p.value_2 = "**p value**"
  ) %>%
  bold_labels() %>%
  remove_abbreviation() %>%
  modify_table_body(
    ~ .x %>%
      dplyr::mutate(
        label = ifelse(row_type == "level", paste0("\U00A0\U00A0\U00A0\U00A0", label), label)
      )
  ) %>%
  as_flex_table() %>%
  
  border_remove() %>%
  
  add_header_lines(values = as_paragraph(as_b("Table 2: "), "Multivariate survival analysis of prognostic factors on non-diabetic and diabetic patients.")) %>%
  
  hline(i = 1, part = "header", border = heavy_border) %>%          
  hline(i = 2, j = 2:4, part = "header", border = light_border) %>% 
  hline(i = 2, j = 5:7, part = "header", border = light_border) %>% 
  hline(i = 3, part = "header", border = heavy_border) %>%          
  
  
  border_inner_h(part = "body", border = light_border) %>%          
  hline_bottom(part = "body", border = heavy_border) %>%            
  
  flextable::valign(valign = "center", part = "all") %>%
  flextable::padding(padding = 0, part = "all") %>%
  
  flextable::padding(j = 4, padding.right = 25, part = "all") %>%
  flextable::padding(j = 5, padding.left = 25, part = "all") %>%
  
  flextable::line_spacing(space = 1, part = "all") %>%
  flextable::height_all(height = 0.1, part = "all") %>%
  flextable::hrule(rule = "atleast", part = "all") %>%
  
  set_table_properties(layout = "fixed") %>%
  width(j = 1, width = 2.5) %>%
  width(j = c(2, 3, 6, 7), width = 0.8) %>%
  width(j = c(4, 5), width = 1.15) %>%
  
  flextable::font(fontname = "Arial", part = "all") %>%
  flextable::fontsize(size = 10, part = "all") %>%
  flextable::fontsize(size = 9, part = "footer") %>%
  flextable::align(j = 1, align = "left", part = "all") %>%
  flextable::align(j = 2:7, align = "center", part = "all") %>%
  
  flextable::align(i = 1, align = "left", part = "header") %>%
  
  add_footer_lines(values = "Abbreviations: HR = Hazard Ratio; CI = Confidence Interval; KPS = Karnofsky Performance Status; MGMT = O⁶-methylguanine-DNA methyltransferase; STR = Subtotal Resection; GTR = Gross Total Resection; RT = Radiation Therapy; TMZ = Temozolomide.") %>%
  flextable::align(align = "left", part = "footer") %>%
  
  save_as_docx(path = "Table 2.docx")

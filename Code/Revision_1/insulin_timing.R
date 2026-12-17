# Run from the repository root with a local review CSV. See insulin_timing.md.
library(survival)
library(readxl)

read_cohort <- function(path, review_path) {
  header <- names(read_excel(path, n_max = 0))
  types <- rep("skip", length(header))
  types[header %in% c("Age_At_Diagnosis", "Status", "IDH_Type",
                      "Pre_Diagnosis_Insulin", "Post_Diagnosis_Insulin")] <- "numeric"
  types[header %in% c("Baseline_KPS", "Insulin_Dose_Review_Status")] <- "text"
  types[header %in% c("GBM_Diagnosis_Date", "Death_Date", "Lost_to_FU_Date",
                      "Post_Dx_Ins_Start_Date")] <- "list"
  x <- read_excel(path, col_types = types, na = "N/A")
  # Preserve Excel dates and ignore numeric zero placeholders.
  dates <- function(column) {
    as.Date(vapply(column, function(v) {
      if (inherits(v, "POSIXt")) as.numeric(as.Date(v)) else NA_real_
    }, numeric(1)), origin = "1970-01-01")
  }
  dx <- dates(x$GBM_Diagnosis_Date)
  d <- data.frame(
    row = seq_len(nrow(x)) + 1L, age = x$Age_At_Diagnosis, idh = x$IDH_Type,
    kps = as.numeric(x$Baseline_KPS), year = as.integer(format(dx, "%Y")),
    prior = x$Pre_Diagnosis_Insulin, post = x$Post_Diagnosis_Insulin,
    start = as.numeric(dates(x$Post_Dx_Ins_Start_Date) - dx),
    death = as.numeric(dates(x$Death_Date) - dx),
    last = as.numeric(dates(x$Lost_to_FU_Date) - dx),
    event = x$Status, active = NA_real_
  )
  d$start[d$post == 0] <- NA_real_
  d$end <- ifelse(d$event == 1, d$death, d$last)
  d$pending <- d$event == 0 & !is.na(d$death)
  revised <- which(x$Insulin_Dose_Review_Status %in% c("reviewed", "pending total"))
  review <- read.csv(review_path, colClasses = "numeric")
  stopifnot(identical(setdiff(names(review), "prior_use"), c("original_excel_row", "start_day", "endpoint_day",
                                     "event", "active_at_diagnosis")),
            !anyDuplicated(review$original_excel_row),
            all(review$original_excel_row %in% d$row),
            all(is.na(review$active_at_diagnosis) | review$active_at_diagnosis %in% 0:1),
            all(is.na(review$event) == is.na(review$endpoint_day)),
            all(is.na(review$event) | review$event %in% 0:1))
  idx <- match(review$original_excel_row, d$row)
  if (!length(revised)) stop("Use the reconciled Diabetics.xlsx from PR #1.")
  if ("prior_use" %in% names(review)) {
    known <- which(!is.na(review$prior_use))
    stopifnot(all(review$prior_use[known] %in% 0:1))
    d$prior[idx[known]] <- review$prior_use[known]
  }
  if (!all(d$row[revised] %in% review$original_excel_row[!is.na(review$start_day)])) {
    stop("Supply the reviewed starts. The earlier workbook dates are superseded.")
  }
  starts <- which(!is.na(review$start_day))
  stopifnot(all(d$post[idx[starts]] == 1), all(is.finite(review$start_day[starts])),
            all(review$start_day[starts] %% 1 == 0))
  d$start[idx[starts]] <- review$start_day[starts]
  d$active[idx] <- review$active_at_diagnosis
  endpoints <- which(!is.na(review$endpoint_day))
  d$event[idx[endpoints]] <- review$event[endpoints]
  d$end[idx[endpoints]] <- review$endpoint_day[endpoints]
  d$pending[idx[endpoints]] <- FALSE
  stopifnot(all(is.na(d$idh) | d$idh %in% 0:2),
            all(d$event %in% 0:1), all(d$post %in% 0:1),
            all(is.na(d$prior) | d$prior %in% 0:1),
            all(is.finite(d$end)), all(d$end > 0), all(d$end %% 1 == 0))
  d
}

# Before first initiation, (0, start] contributes unexposed time. On a tie,
# the endpoint precedes the switch. Day-zero starts contribute no waiting time.
split_initiation <- function(d) {
  later <- !is.na(d$start) & d$start > 0 & d$start < d$end
  first <- transform(d, from = 0, to = ifelse(later, start, end),
                     exposed = as.integer(!is.na(start) & start == 0))
  first$event[later] <- 0
  second <- transform(d[later, ], from = start, to = end, exposed = rep(1, sum(later)))
  intervals <- rbind(first, second)
  stopifnot(all(intervals$to > intervals$from),
            sum(intervals$to - intervals$from) == sum(d$end),
            sum(intervals$event) == sum(d$event))
  intervals
}

estimate <- function(d, label) {
  if (length(unique(d$exposed)) < 2) stop("Missing exposure group in ", label)
  fit <- coxph(Surv(from, to, event) ~ exposed + age + kps + year, data = d,
               na.action = na.fail)
  ci <- exp(confint(fit)["exposed", ])
  data.frame(analysis = label, patients = length(unique(d$row)), deaths = fit$nevent,
             HR = unname(exp(coef(fit)["exposed"])), lower = unname(ci[1]),
             upper = unname(ci[2]))
}

analyse <- function(d, scenario) {
  d <- d[complete.cases(d[c("age", "year", "kps")]), ]
  baseline <- transform(d, from = 0, to = end)
  primary <- NULL
  if (all(!is.na(d$active))) {
    primary <- estimate(transform(baseline, exposed = active), "Active at diagnosis")
  } else {
    message("Primary analysis deferred. Missing baseline activity for ",
            sum(is.na(d$active)), " of ", nrow(d), " eligible patients.")
  }
  proxy <- estimate(transform(subset(baseline, !is.na(prior)), exposed = prior),
                    "Prior use (proxy)")
  # Restrict initiation analyses to patients with no recorded prior use.
  incident <- subset(d, prior == 0 & (post == 0 | (!is.na(start) & start >= 0 & start <= end)))
  timed <- estimate(split_initiation(incident), "First initiation (time-dependent)")
  landmark <- subset(incident, end > 14)
  day14 <- estimate(transform(landmark, from = 14, to = end,
                              exposed = as.integer(!is.na(start) & start <= 14)),
                    "Initiated by day 14")
  message(scenario, ": ", nrow(incident) - nrow(landmark), " endpoints by day 14.")
  data.frame(scenario, rbind(primary, proxy, timed, day14))
}

analyse_censoring_scenarios <- function(d) {
  results <- analyse(subset(d, !pending), if (any(d$pending)) "Unresolved excluded" else "Adjudicated")
  if (any(d$pending)) {
    # Keep these patients censored in both scenarios. Neither date is adjudicated.
    last <- analyse(d, "Last follow-up field")
    d$end[d$pending] <- d$death[d$pending]
    stopifnot(all(d$end > 0))
    results <- rbind(results, last, analyse(d, "Death field as censor time"))
  }
  results
}

main <- function(args) {
  if (length(args) < 1L || length(args) > 2L ||
      (length(args) == 2L && args[2] != "--idh-sensitivity")) {
    stop("Usage: Rscript Code/Revision_1/insulin_timing.R REVIEW.csv [--idh-sensitivity]")
  }
  root <- Sys.getenv("GBM_REPO_ROOT", ".")
  path <- file.path(root, "Data", "Diabetics.xlsx")
  paired <- file.path(dirname(args[1]), "Diabetics.xlsx")
  if (file.exists(paired) && normalizePath(paired) != normalizePath(path)) {
    stop("The review CSV is beside a different workbook. Set GBM_REPO_ROOT to the matching study folder.")
  }
  d <- read_cohort(path, args[1])
  d <- subset(d, !idh %in% 2)
  message("Pending endpoint rows: ", paste(d$row[d$pending], collapse = ", "))
  message("Unknown prior exposure: ", paste(d$row[is.na(d$prior)], collapse = ", "))
  conflicts <- subset(d, prior == 0 & post == 1 & (is.na(start) | start < 0 | start > end))
  message("Inconsistent or missing initiation day: ", paste(conflicts$row, collapse = ", "))
  results <- analyse_censoring_scenarios(d)
  if ("--idh-sensitivity" %in% args) {
    wildtype <- subset(d, idh == 1)
    message("Confirmed IDH-wildtype before model exclusions: ", nrow(wildtype),
            " of ", nrow(d), " registry patients with diabetes.")
    results <- rbind(
      data.frame(cohort = "Historical registry", results),
      data.frame(cohort = "Confirmed IDH-wildtype", analyse_censoring_scenarios(wildtype))
    )
  }
  write.csv(results, stdout(), row.names = FALSE)
}

if (sys.nframe() == 0L) main(commandArgs(trailingOnly = TRUE))

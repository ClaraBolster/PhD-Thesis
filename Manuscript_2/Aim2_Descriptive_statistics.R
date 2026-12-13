# =============================================================================
# Aim 2 — Descriptive Statistics
# Clara Bolster-Foucault — PhD Thesis
#
# This script produces descriptive statistics for Aim 2 (ACSC-related hospitalizations and ED visits among community-dwelling older adults).
#
# Every table is produced in two versions, saved in two workbooks with the same sheets (required for ISQ output vetting):
#   Aim 2 - Descriptive_Statistics_Unweighted.xlsx — raw sample counts, unweighted percentages and means
#   Aim 2 - Descriptive_Statistics_Weighted.xlsx   — survey-weighted counts, percentages and means
#
# Sheets in each workbook:
#   1. Sample Overview          — total N, follow-up distribution, total person-years
#   2. Censoring                — reasons for end of follow-up (CHSLD admission, death, administrative censoring)
#   3. Outcomes                 — ACSC-related ED visits and hospitalizations, including the share with recurrent events
#   4. Outcome Overlap          — overlap between hospitalization and ED outcomes
#   5. ACSC Conditions - ED     — ED visit counts by condition group
#   6. ACSC Conditions - Hosp   — hospitalization counts by condition group
#   7. Table 1                  — sample characteristics, overall and by outcome, grouped by covariate block
#   8. Outcome by Exposure      — each outcome by the four social dimensions
#
# Small cell rule (ISQ disclosure requirements): any cell based on fewer than 15 participants or events (unweighted) is suppressed in BOTH workbooks.
# If only one cell in a group is below 15, the smallest remaining cell is also suppressed so that the count cannot be recovered by subtraction.
#
# Inputs:
#   cohort_0714_weighted.rds    — svrepdesign object (survey-weighted, 2007–2014)
#   hosp65_events.rds           — event-level ACSC hospitalization records (one row per episode of care)
#   med65_events.rds            — event-level ACSC ED visit records
# =============================================================================


# 1. CONFIGURATION ------------------------------------------------------------

OUTPUT_DIR <- "~/Data/40081D00/Travail/BOLCL001D/Analysis"
RESULTS_DIR <- file.path(OUTPUT_DIR, "Aim 2 - ACSC ED Hosp/Results")


# 2. LOAD PACKAGES ------------------------------------------------------------

library(survey)
library(dplyr)
library(tidyr)
library(openxlsx)


# 3. IMPORT DATA --------------------------------------------------------------

survey_design <- readRDS(file.path(OUTPUT_DIR, "cohort_0714_weighted.rds"))

# Extract the underlying data frame from the survey design object (used for unweighted statistics).
data <- survey_design$variables

# Survey weights used for weighted counts. These are the pooled CCHS weights rescaled to a mean of 1, so weighted counts sum to the sample size.
w <- data$WTS_scaled

# Event-level ACSC records (for condition-specific breakdowns)
med65  <- readRDS(file.path(OUTPUT_DIR, "med65_events.rds"))
hosp65 <- readRDS(file.path(OUTPUT_DIR, "hosp65_events.rds"))


## Helper functions ------------------------------------------------------------

# Formats a count with a thousands separator
fmt_n <- function(x) trimws(format(round(x), big.mark = ","))

# Small cell rule: returns TRUE for cells that must be suppressed, given the unweighted counts of all cells in a group.
# Cells below 15 are suppressed. If only one cell is below 15, the smallest remaining cell is also suppressed.
flag_suppressed <- function(n) {
  small <- n < 15
  if (sum(small) == 1 && length(n) > 1) small[which(n == min(n[!small]))[1]] <- TRUE
  small
}

suppression_note <- "Cells based on fewer than 15 participants or events (unweighted) have been suppressed in accordance with the Institut de la statistique du Québec's disclosure requirements."
weighting_note   <- "Weighted counts use the pooled CCHS survey weights rescaled to a mean of 1, so they sum to the sample size."


# 4. FOLLOW-UP TIME -----------------------------------------------------------
# The minimum and maximum are not reported because they are individual values.

## Unweighted ------------------------------------------------------------------

fu_q_unw <- quantile(data$fu_years, c(0.25, 0.5, 0.75))

sample_overview_unw <- data.frame(
  Measure = c("Total N",
              "Follow-up (years), mean (SD)",
              "Follow-up (years), median (IQR)",
              "Total follow-up (person-years)"),
  Value = c(fmt_n(nrow(data)),
            paste0(round(mean(data$fu_years), 1), " (", round(sd(data$fu_years), 1), ")"),
            paste0(round(fu_q_unw[2], 1), " (", round(fu_q_unw[1], 1), " - ", round(fu_q_unw[3], 1), ")"),
            fmt_n(sum(data$fu_years))))

## Weighted --------------------------------------------------------------------

fu_mean <- as.numeric(svymean(~fu_years, survey_design, na.rm = TRUE))
fu_sd   <- sqrt(as.numeric(svyvar(~fu_years, survey_design, na.rm = TRUE)))

fu_quantiles <- svyquantile(~fu_years, survey_design, quantiles = c(0.25, 0.5, 0.75), na.rm = TRUE)
fu_median <- coef(fu_quantiles)[2]
fu_iqr    <- coef(fu_quantiles)[c(1, 3)]

sample_overview_wtd <- data.frame(
  Measure = c("Total N (weighted)",
              "Follow-up (years), weighted mean (SD)",
              "Follow-up (years), weighted median (IQR)",
              "Total follow-up (weighted person-years)"),
  Value = c(fmt_n(sum(w)),
            paste0(round(fu_mean, 1), " (", round(fu_sd, 1), ")"),
            paste0(round(fu_median, 1), " (", round(fu_iqr[1], 1), " - ", round(fu_iqr[2], 1), ")"),
            fmt_n(sum(w * data$fu_years))))

sample_overview_unw
sample_overview_wtd


# 5. CENSORING EVENTS ---------------------------------------------------------
# Reasons for end of follow-up. Follow-up ends at LTC admission, death, or administrative censoring (2016-12-31), whichever occurs first.
# Deaths are counted only when they end follow-up (ltc_competing == 2); deaths that occur after LTC admission fall outside the Aim 2 follow-up period.

end_reason <- factor(data$ltc_competing, levels = c(1, 2, 0),
                     labels = c("Follow-up ended by LTC admission",
                                "Follow-up ended by death (without prior LTC admission)",
                                "Follow-up ended by administrative censoring (2016-12-31)"))

end_n      <- as.numeric(table(end_reason))
end_wn     <- as.numeric(tapply(w, end_reason, sum))
end_hidden <- flag_suppressed(end_n)

censoring_unw <- data.frame(
  Event = levels(end_reason),
  N     = ifelse(end_hidden, "Suppressed", fmt_n(end_n)),
  Pct   = ifelse(end_hidden, NA, round(100 * end_n / sum(end_n), 1)))

censoring_wtd <- data.frame(
  Event        = levels(end_reason),
  `Weighted N` = ifelse(end_hidden, "Suppressed", fmt_n(end_wn)),
  `Weighted %` = ifelse(end_hidden, NA, round(100 * end_wn / sum(end_wn), 1)),
  check.names = FALSE)

censoring_unw
censoring_wtd


# 6. OUTCOME STATISTICS --------------------------------------------------------
# Recurrence is described as the share of participants with >=2 events among those with >=1 event.
# Incidence rates use person-years (fu_years) as the denominator.

## 6a. Unweighted --------------------------------------------------------------

unw_outcome_stats <- function(count_var, bin_var, label) {
  counts <- data[[count_var]]
  binary <- data[[bin_var]]
  data.frame(
    Outcome                         = label,
    `Total events`                  = fmt_n(sum(counts)),
    `Participants with >=1 event, n` = fmt_n(sum(binary)),
    `Participants with >=1 event, %` = round(100 * mean(binary), 1),
    `Mean events, overall`          = round(mean(counts), 2),
    `Mean events, among >=1`        = round(mean(counts[binary == 1]), 2),
    `Participants with >=2 events, n` = fmt_n(sum(counts >= 2)),
    `Participants with >=2 events, % of those with >=1` = round(100 * mean(counts[binary == 1] >= 2), 1),
    `Incidence rate per 1,000 PY`   = round(1000 * sum(counts) / sum(data$fu_years), 1),
    check.names = FALSE)
}

unweighted_outcomes <- bind_rows(
  unw_outcome_stats("acsc_med_count",  "acsc_med_bin",  "ACSC-related ED visits"),
  unw_outcome_stats("acsc_hosp_count", "acsc_hosp_bin", "ACSC-related hospitalizations"))

unweighted_outcomes


## 6b. Weighted ----------------------------------------------------------------
# Weighted counts, proportions, means, and incidence rates with SEs and 95% CIs.

wtd_outcome_stats <- function(count_var, bin_var, label, design) {
  counts <- data[[count_var]]
  binary <- data[[bin_var]]
  design_events <- subset(design, get(bin_var) == 1)
  
  pct_any      <- svymean(as.formula(paste0("~", bin_var)), design)
  mean_overall <- svymean(as.formula(paste0("~", count_var)), design)
  mean_among   <- svymean(as.formula(paste0("~", count_var)), design_events)
  pct_recur    <- svymean(as.formula(paste0("~I(as.numeric(", count_var, " >= 2))")), design_events)
  
  inc_rate    <- svyratio(as.formula(paste0("~", count_var)), ~fu_years, design)
  inc_rate_ci <- confint(inc_rate)
  
  data.frame(
    Outcome = label,
    `Total events (weighted)` = fmt_n(sum(w * counts)),
    `Participants with >=1 event, weighted n` = fmt_n(sum(w * binary)),
    `Participants with >=1 event, % (SE)` = paste0(
      round(100 * coef(pct_any), 1), " (", round(100 * SE(pct_any), 1), ")"),
    `Mean events, overall (SE)` = paste0(
      round(coef(mean_overall), 2), " (", round(SE(mean_overall), 2), ")"),
    `Mean events, among >=1 (SE)` = paste0(
      round(coef(mean_among), 2), " (", round(SE(mean_among), 2), ")"),
    `Participants with >=2 events, weighted n` = fmt_n(sum(w * (counts >= 2))),
    `Participants with >=2 events, % of those with >=1 (SE)` = paste0(
      round(100 * coef(pct_recur), 1), " (", round(100 * SE(pct_recur), 1), ")"),
    `Incidence rate per 1,000 PY (95% CI)` = paste0(
      round(coef(inc_rate) * 1000, 1), " (",
      round(inc_rate_ci[1] * 1000, 1), ", ",
      round(inc_rate_ci[2] * 1000, 1), ")"),
    check.names = FALSE)
}

weighted_outcomes <- bind_rows(
  wtd_outcome_stats("acsc_med_count", "acsc_med_bin", "ACSC-related ED visits", survey_design),
  wtd_outcome_stats("acsc_hosp_count", "acsc_hosp_bin", "ACSC-related hospitalizations", survey_design))

weighted_outcomes


## 6c. Cross-tabulation of outcomes --------------------------------------------
# Overlap between ACSC hospitalizations and ED visits at the person level.

overlap <- factor(
  case_when(
    data$acsc_hosp_bin == 0 & data$acsc_med_bin == 0 ~ "Neither outcome",
    data$acsc_hosp_bin == 0 & data$acsc_med_bin == 1 ~ "ED visit only",
    data$acsc_hosp_bin == 1 & data$acsc_med_bin == 0 ~ "Hospitalization only",
    TRUE                                             ~ "Both outcomes"),
  levels = c("Neither outcome", "ED visit only", "Hospitalization only", "Both outcomes"))

overlap_n      <- as.numeric(table(overlap))
overlap_wn     <- as.numeric(tapply(w, overlap, sum))
overlap_wn[is.na(overlap_wn)] <- 0
overlap_hidden <- flag_suppressed(overlap_n)

outcome_crosstab_unw <- data.frame(
  Category = levels(overlap),
  N        = ifelse(overlap_hidden, "Suppressed", fmt_n(overlap_n)),
  Pct      = ifelse(overlap_hidden, NA, round(100 * overlap_n / sum(overlap_n), 1)))

outcome_crosstab_wtd <- data.frame(
  Category     = levels(overlap),
  `Weighted N` = ifelse(overlap_hidden, "Suppressed", fmt_n(overlap_wn)),
  `Weighted %` = ifelse(overlap_hidden, NA, round(100 * overlap_wn / sum(overlap_wn), 1)),
  check.names = FALSE)

outcome_crosstab_unw
outcome_crosstab_wtd


# 7. ACSC CONDITION BREAKDOWN -------------------------------------------------
# Event-level counts by ACSC condition group.
# Uses the event-level data (hosp65, med65) restricted to the analytic sample.
# hosp65 contains one row per episode of care (transfers between hospitals are removed in the cohort preparation script).
# Condition labels match those used in the cohort preparation script and the supplementary table of ICD codes.
# Weighted event counts weight each event by the survey weight of the participant who experienced it.
# Suppression is based on the unweighted number of events and is applied to both versions.

analytic_ids <- unique(data$NOINDIV_SRAP)
id_weights   <- data.frame(NOINDIV_SRAP = data$NOINDIV_SRAP, WTS_scaled = data$WTS_scaled)

condition_labels <- c(
  "Asthma", "CHF", "COPD", "Diabetes", "Hypertension",
  "Angina", "Seizures", "Hypotension", "Dehydration", "Pneumonia",
  "UTI", "Constipation", "Skin ulcers", "Weight loss", "Nutritional deficiency")

ed_flag_vars <- c(
  "ast_9", "chf_9", "copd_9", "dia_9", "hyperten_9",
  "ang_9", "seiz_9", "hypoten_9", "dehyd_9", "pneu_9",
  "uti_9", "fec_9", "skin_9", "weight_9", "nut_9")

hosp_flag_vars <- c(
  "ast_10", "chf_10", "copd_10", "dia_10", "hyperten_10",
  "ang_10", "seiz_10", "hypoten_10", "dehyd_10", "pneu_10",
  "uti_10", "fec_10", "skin_10", "weight_10", "nut_10")

## ED visits (ICD-9 flags) -----------------------------------------------------

ed_events <- med65 %>%
  filter(NOINDIV_SRAP %in% analytic_ids) %>%
  left_join(id_weights, by = "NOINDIV_SRAP")

ed_conditions <- data.frame(
  Condition = condition_labels,
  Events    = sapply(ed_flag_vars, function(v) sum(ed_events[[v]], na.rm = TRUE)),
  W_Events  = sapply(ed_flag_vars, function(v) sum(ed_events[[v]] * ed_events$WTS_scaled, na.rm = TRUE)),
  row.names = NULL) %>%
  arrange(desc(Events)) %>%
  mutate(
    Hidden = flag_suppressed(Events),
    Pct    = round(100 * Events / sum(Events), 1),
    W_Pct  = round(100 * W_Events / sum(W_Events), 1))

ed_condition_counts_unw <- ed_conditions %>%
  transmute(Condition,
            Events = ifelse(Hidden, "Suppressed", fmt_n(Events)),
            Pct    = ifelse(Hidden, NA, Pct))

ed_condition_counts_wtd <- ed_conditions %>%
  transmute(Condition,
            `Weighted events` = ifelse(Hidden, "Suppressed", fmt_n(W_Events)),
            `Weighted %`      = ifelse(Hidden, NA, W_Pct))

ed_condition_counts_unw
ed_condition_counts_wtd

## Hospitalizations (ICD-10 flags) ---------------------------------------------

hosp_events <- hosp65 %>%
  filter(NOINDIV_SRAP %in% analytic_ids) %>%
  left_join(id_weights, by = "NOINDIV_SRAP")

hosp_conditions <- data.frame(
  Condition = condition_labels,
  Events    = sapply(hosp_flag_vars, function(v) sum(hosp_events[[v]], na.rm = TRUE)),
  W_Events  = sapply(hosp_flag_vars, function(v) sum(hosp_events[[v]] * hosp_events$WTS_scaled, na.rm = TRUE)),
  row.names = NULL) %>%
  arrange(desc(Events)) %>%
  mutate(
    Hidden = flag_suppressed(Events),
    Pct    = round(100 * Events / sum(Events), 1),
    W_Pct  = round(100 * W_Events / sum(W_Events), 1))

hosp_condition_counts_unw <- hosp_conditions %>%
  transmute(Condition,
            Events = ifelse(Hidden, "Suppressed", fmt_n(Events)),
            Pct    = ifelse(Hidden, NA, Pct))

hosp_condition_counts_wtd <- hosp_conditions %>%
  transmute(Condition,
            `Weighted events` = ifelse(Hidden, "Suppressed", fmt_n(W_Events)),
            `Weighted %`      = ifelse(Hidden, NA, W_Pct))

hosp_condition_counts_unw
hosp_condition_counts_wtd


# 8. TABLE 1 — SAMPLE CHARACTERISTICS -----------------------------------------
# Unweighted version: n (%) for categorical variables and mean (SD) for continuous variables.
# Weighted version:   weighted n (weighted %) and weighted mean (SD).
# Columns: overall cohort, participants with >=1 ACSC-related ED visit, participants with >=1 ACSC-related hospitalization.
# Rows are grouped by the stage at which each variable enters the progressively conditioned models:
#   Social dimensions (exposures), design variables (all models), health status (Model 2), social resources (Model 3).
# Immigrant status is not included in the main models and is shown separately.

## Variable definitions --------------------------------------------------------

cat_vars <- c("gender", "education", "visible_minority", "residence", "cchs_wave", "srh", "marital_status", "living_arrangements", "immigrant")

cont_vars <- c("age", "cci")

var_labels <- c(
  "gender"              = "Gender",
  "education"           = "Educational attainment",
  "visible_minority"    = "Visible minority status",
  "residence"           = "Place of residence",
  "age"                 = "Age, years",
  "cchs_wave"           = "CCHS cycle",
  "srh"                 = "Self-rated health",
  "cci"                 = "Comorbidity index (SCH)",
  "marital_status"      = "Marital status",
  "living_arrangements" = "Living arrangements",
  "immigrant"           = "Immigrant status")

# Presentation order: block name = variables shown under that block
var_blocks <- list(
  "Social dimensions"                = c("gender", "education", "visible_minority", "residence"),
  "Design variables"                 = c("age", "cchs_wave"),
  "Health status"                    = c("srh", "cci"),
  "Social resources"                 = c("marital_status", "living_arrangements"),
  "Examined in sensitivity analyses" = c("immigrant"))

# Table 1 columns: column name = survey design and data frame for that group
table1_groups <- list(
  "Overall"                          = list(design = survey_design,
                                            data   = data),
  ">=1 ACSC-related ED visit"        = list(design = subset(survey_design, acsc_med_bin == 1),
                                            data   = data[data$acsc_med_bin == 1, ]),
  ">=1 ACSC-related hospitalization" = list(design = subset(survey_design, acsc_hosp_bin == 1),
                                            data   = data[data$acsc_hosp_bin == 1, ]))


## Categorical statistics ------------------------------------------------------
# Returns both versions of each cell: "n (%)" unweighted and "weighted n (weighted %)". Suppression is based on the unweighted n.

get_cat_stats <- function(design, data, varname) {
  n_unweighted <- table(data[[varname]])
  tbl_weighted <- svytable(as.formula(paste0("~", varname)), design)
  
  stats <- data.frame(
    variable = varname,
    level    = names(n_unweighted),
    n        = as.numeric(n_unweighted),
    pct      = as.numeric(prop.table(n_unweighted)) * 100,
    wn       = as.numeric(tbl_weighted[names(n_unweighted)]),
    wpct     = as.numeric(prop.table(tbl_weighted)[names(n_unweighted)]) * 100)
  
  hidden <- flag_suppressed(stats$n)
  
  stats$value_unw <- ifelse(hidden, "Suppressed", paste0(fmt_n(stats$n),  " (", round(stats$pct, 1),  ")"))
  stats$value_wtd <- ifelse(hidden, "Suppressed", paste0(fmt_n(stats$wn), " (", round(stats$wpct, 1), ")"))
  
  stats
}


## Continuous statistics -------------------------------------------------------

get_cont_stats <- function(design, data, varname) {
  mean_wtd <- as.numeric(svymean(as.formula(paste0("~", varname)), design, na.rm = TRUE))
  sd_wtd   <- sqrt(as.vector(svyvar(as.formula(paste0("~", varname)), design, na.rm = TRUE)))
  data.frame(
    variable  = varname,
    value_unw = paste0(round(mean(data[[varname]], na.rm = TRUE), 1), " (", round(sd(data[[varname]], na.rm = TRUE), 1), ")"),
    value_wtd = paste0(round(mean_wtd, 1), " (", round(sd_wtd, 1), ")"))
}


## Compute statistics for each column ------------------------------------------

table1_stats <- lapply(table1_groups, function(g) {
  cat_stats <- bind_rows(lapply(cat_vars, function(v) {
    tryCatch(get_cat_stats(g$design, g$data, v), error = function(e) NULL)
  }))
  cont_stats <- bind_rows(lapply(cont_vars, function(v) {
    tryCatch(get_cont_stats(g$design, g$data, v), error = function(e) NULL)
  }))
  list(cat = cat_stats, cont = cont_stats)
})

# Check that statistics were computed for every Table 1 variable (should be empty; a variable listed here is missing from the cohort file)
setdiff(unlist(var_blocks), c(table1_stats[["Overall"]]$cat$variable, table1_stats[["Overall"]]$cont$variable))


## Assemble formatted tables ---------------------------------------------------

# Returns the formatted value for one group (column), variable, and level (level = NULL for continuous variables).
# version = "unw" or "wtd"
get_value <- function(g, v, lev = NULL, version) {
  value_col <- paste0("value_", version)
  if (is.null(lev)) {
    x <- table1_stats[[g]]$cont[[value_col]][table1_stats[[g]]$cont$variable == v]
  } else {
    x <- table1_stats[[g]]$cat[[value_col]][table1_stats[[g]]$cat$variable == v & table1_stats[[g]]$cat$level == lev]
  }
  if (length(x) == 0) "" else x
}

# Builds one table row: a label followed by one value per column (blank for header rows)
make_row <- function(label, values = rep("", length(table1_groups))) {
  row <- data.frame(Characteristic = label, t(unname(values)), stringsAsFactors = FALSE)
  names(row) <- c("Characteristic", names(table1_groups))
  row
}

# Assembles Table 1 for one version ("unw" or "wtd")
assemble_table1 <- function(version) {
  
  table1_rows <- list()
  row_i <- 1
  
  # Sample size row (unweighted N, or sum of the survey weights)
  n_values <- sapply(table1_groups, function(g) {
    if (version == "unw") fmt_n(nrow(g$data)) else fmt_n(sum(g$data$WTS_scaled))
  })
  table1_rows[[row_i]] <- make_row(ifelse(version == "unw", "N", "N (weighted)"), n_values)
  row_i <- row_i + 1
  
  for (b in names(var_blocks)) {
    
    # Block header row
    table1_rows[[row_i]] <- make_row(b)
    row_i <- row_i + 1
    
    for (v in var_blocks[[b]]) {
      
      if (v %in% cont_vars) {
        # Continuous variable: single row
        table1_rows[[row_i]] <- make_row(
          paste0("  ", var_labels[v], ", mean (SD)"),
          sapply(names(table1_groups), get_value, v = v, version = version))
        row_i <- row_i + 1
        
      } else if (v %in% cat_vars) {
        # Categorical variable: header row followed by one row per level
        table1_rows[[row_i]] <- make_row(paste0("  ", var_labels[v]))
        row_i <- row_i + 1
        
        for (lev in levels(data[[v]])) {
          table1_rows[[row_i]] <- make_row(
            paste0("      ", lev),
            sapply(names(table1_groups), get_value, v = v, lev = lev, version = version))
          row_i <- row_i + 1
        }
      }
    }
  }
  
  bind_rows(table1_rows)
}

table1_unw <- assemble_table1("unw")
table1_wtd <- assemble_table1("wtd")

table1_unw
table1_wtd


# 9. OUTCOME BY EXPOSURE -------------------------------------------------------
# Each outcome (any event during follow-up) by the four social dimensions: gender, educational attainment, visible minority status, place of residence.
# Unweighted version: N, number and % with any event. Weighted version: weighted N, weighted number and weighted % with any event.
# A row is suppressed in both versions if either the number with an event or the number without an event is below 15 (unweighted).

exposures <- c("gender", "education", "visible_minority", "residence")

get_outcome_by_exposure <- function(exposure_var, outcome_var, outcome_label) {
  
  bind_rows(lapply(levels(data[[exposure_var]]), function(lev) {
    in_level <- data[[exposure_var]] == lev
    event    <- data[[outcome_var]] == 1
    
    n_total  <- sum(in_level)
    n_events <- sum(in_level & event)
    w_total  <- sum(w[in_level])
    w_events <- sum(w[in_level & event])
    hidden   <- min(n_events, n_total - n_events) < 15
    
    data.frame(
      Outcome  = outcome_label,
      Exposure = unname(var_labels[exposure_var]),
      Level    = lev,
      N        = fmt_n(n_total),
      Events_n = ifelse(hidden, "Suppressed", fmt_n(n_events)),
      Events_pct = ifelse(hidden, NA, round(100 * n_events / n_total, 1)),
      Weighted_N = fmt_n(w_total),
      Weighted_events_n = ifelse(hidden, "Suppressed", fmt_n(w_events)),
      Weighted_events_pct = ifelse(hidden, NA, round(100 * w_events / w_total, 1)))
  }))
}

outcome_by_exposure <- bind_rows(lapply(exposures, function(exp) {
  bind_rows(
    get_outcome_by_exposure(exp, "acsc_med_bin",  "ACSC-related ED visits"),
    get_outcome_by_exposure(exp, "acsc_hosp_bin", "ACSC-related hospitalizations"))
}))

outcome_by_exposure_unw <- outcome_by_exposure %>%
  dplyr::select(Outcome, Exposure, Level, N, `Events, n` = Events_n, `Events, %` = Events_pct)

outcome_by_exposure_wtd <- outcome_by_exposure %>%
  dplyr::select(Outcome, Exposure, Level, `Weighted N` = Weighted_N, `Events, weighted n` = Weighted_events_n, `Events, weighted %` = Weighted_events_pct)

outcome_by_exposure_unw
outcome_by_exposure_wtd


# 10. EXPORT TO EXCEL ---------------------------------------------------------
# Two workbooks with the same sheets: unweighted & weighted.

export_tables <- list(
  Unweighted = list(
    "Sample Overview"        = sample_overview_unw,
    "Censoring"              = censoring_unw,
    "Outcomes"               = unweighted_outcomes,
    "Outcome Overlap"        = outcome_crosstab_unw,
    "ACSC Conditions - ED"   = ed_condition_counts_unw,
    "ACSC Conditions - Hosp" = hosp_condition_counts_unw,
    "Table 1"                = table1_unw,
    "Outcome by Exposure"    = outcome_by_exposure_unw),
  Weighted = list(
    "Sample Overview"        = sample_overview_wtd,
    "Censoring"              = censoring_wtd,
    "Outcomes"               = weighted_outcomes,
    "Outcome Overlap"        = outcome_crosstab_wtd,
    "ACSC Conditions - ED"   = ed_condition_counts_wtd,
    "ACSC Conditions - Hosp" = hosp_condition_counts_wtd,
    "Table 1"                = table1_wtd,
    "Outcome by Exposure"    = outcome_by_exposure_wtd))

for (version in names(export_tables)) {
  
  wb <- createWorkbook()
  
  for (sheet in names(export_tables[[version]])) {
    tbl <- export_tables[[version]][[sheet]]
    
    addWorksheet(wb, sheet)
    writeData(wb, sheet, tbl, startRow = 1)
    
    # Notes below each table
    sheet_notes <- c(paste0(version, " version."), suppression_note)
    if (version == "Weighted") sheet_notes <- c(sheet_notes, weighting_note)
    writeData(wb, sheet, data.frame(Note = sheet_notes), startRow = nrow(tbl) + 3, colNames = FALSE)
    
    setColWidths(wb, sheet, cols = 1, widths = 45)
    setColWidths(wb, sheet, cols = 2:max(2, ncol(tbl)), widths = 26)
  }
  
  saveWorkbook(wb, file.path(RESULTS_DIR, paste0("Aim 2 - Descriptive_Statistics_", version, ".xlsx")), overwrite = TRUE)
}
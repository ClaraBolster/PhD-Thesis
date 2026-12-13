# =============================================================================
# Aim 2 — Sensitivity Analyses
# Clara Bolster-Foucault — PhD Thesis
#
# Sensitivity analyses to assess the robustness of the primary hurdle model findings for ACSC-related ED visits and hospitalizations.
# Each analysis is anchored to the progressively conditioned model (Chapter 3, Section 3.5) that corresponds to the question it addresses:
#
#   Anchored to Model 1 (total association: four social dimensions + age, health region, CCHS cycle)
#     SA1  — Minimum follow-up: restrict to respondents with >= 1 year of follow-up
#     SA3a — Unweighted: primary 2007-2014 cohort without survey weights
#     SA3b — Unweighted with 2015-2016: full 2007-2016 cohort without survey weights
#     SA4  — Immigrant status: Model 1 additionally conditioned on immigrant status
#
#   Anchored to Model 2 (Model 1 + health status)
#     SA2a — 2009-2010 and 2013-2014 CCHS cycles only (cycles in which ADL limitations were measured), without ADL
#     SA2b — Same subset, additionally conditioned on ADL limitations
#
# Variance estimation mirrors the primary analysis: bootstrap (500 CCHS replicate weights, MSE method) for all weighted models; model-based (Wald) for the unweighted models.
#
# Inputs:
#   cohort_0714_weighted.rds        — svrepdesign object (primary 2007-2014 cohort)
#   cohort_0716.rds                 — unweighted data frame (2007-2016 cohort)
#   Aim2_model[1/2]_[ed/hosp]_results.rds — primary Model 1 and Model 2 results from the main analysis script (for comparison)
#
# Outputs:
#   SA_Results.xlsx                 — all model terms for each sensitivity analysis, bootstrap convergence, sample sizes
#   SA_Summary.xlsx                 — estimates for the four social dimensions, primary and sensitivity analyses side by side
#   SA_Supplementary_Tables.docx    — supplementary tables (one per outcome)
# =============================================================================




# 1. CONFIGURATION ------------------------------------------------------------

OUTPUT_DIR  <- "~/Data/40081D00/Travail/BOLCL001D/Analysis"
RESULTS_DIR <- file.path(OUTPUT_DIR, "Aim 2 - ACSC ED Hosp/Results")


# 2. LOAD PACKAGES ------------------------------------------------------------

library(pscl)
library(splines)
library(dplyr)
library(tidyr)
library(openxlsx)
library(flextable)
library(officer)


# 3. IMPORT DATA --------------------------------------------------------------

model_vars <- c("acsc_med_count", "acsc_hosp_count",
                "gender", "education", "visible_minority", "residence",
                "age", "health_region", "cchs_wave",
                "srh", "cci",
                "living_arrangements", "marital_status",
                "immigrant",
                "fu_years")

## Primary cohort (2007-2014, weighted) -------------------------------------

survey_design <- readRDS(file.path(OUTPUT_DIR, "cohort_0714_weighted.rds"))
data_primary  <- survey_design$variables

bsw_cols <- grep("^BSW_ajust[0-9]+_scaled$", names(data_primary), value = TRUE)
length(bsw_cols) # Should be 500

# Bootstrap replicate weights stored as a separate matrix (one column per replicate), as in the main analysis script
bsw_primary <- as.matrix(data_primary[, bsw_cols])

# ADL limitations (for SA2)
# ADLF6R: 1 = sometimes/often has difficulty with ADL, 2 = never has difficulty
# The CCHS ADL module was administered in the 2009-2010 and 2013-2014 cycles only, so adl is missing for the other cycles.
data_primary <- data_primary %>%
  mutate(adl = case_when(
    ADLF6R == 1 ~ 1L,
    ADLF6R == 2 ~ 0L,
    TRUE        ~ NA_integer_))

table(data_primary$cchs_wave, data_primary$adl, useNA = "always")

data_primary <- as.data.frame(data_primary[, c(model_vars, "adl", "WTS_scaled")])
rm(survey_design)
gc()

# Checks (both should be 0): missing values would be dropped silently by the models, and follow-up time must be positive for the log transformation
sum(!complete.cases(data_primary[, c(model_vars, "WTS_scaled")]))
sum(data_primary$fu_years <= 0)

## Full cohort (2007-2016, unweighted) --------------------------------------

cohort_0716 <- readRDS(file.path(OUTPUT_DIR, "cohort_0716.rds"))
cohort_0716 <- as.data.frame(cohort_0716[, model_vars])

sum(!complete.cases(cohort_0716)) # Should be 0
sum(cohort_0716$fu_years <= 0)    # Should be 0

## Primary results (for comparison) -----------------------------------------
# Saved by the main analysis script, which must be run first.

res_m1_ed   <- readRDS(file.path(RESULTS_DIR, "Aim2_model1_ed_results.rds"))
res_m1_hosp <- readRDS(file.path(RESULTS_DIR, "Aim2_model1_hosp_results.rds"))
res_m2_ed   <- readRDS(file.path(RESULTS_DIR, "Aim2_model2_ed_results.rds"))
res_m2_hosp <- readRDS(file.path(RESULTS_DIR, "Aim2_model2_hosp_results.rds"))


# 4. SHARED INFRASTRUCTURE ----------------------------------------------------
# Model specification and functions for fitting, bootstrapping, and formatting hurdle models.
# These mirror the main analysis script to ensure consistency.

## Model terms for the four social dimensions and their labels ---------------

exposure_terms <- c("genderWomen", "educationLess than HS", "visible_minorityVisible minority", "residenceRural")

exposure_labels <- c("Women vs Men",
                     "Less than HS vs HS graduate",
                     "Visible minority vs White",
                     "Rural vs Urban")

## Covariate strings -------------------------------------------------------

# Model 1: social dimensions + design variables (total association)
covariates_m1 <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave"

# Model 2: Model 1 + health status
covariates_m2 <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave +
  srh + ns(cci, df = 2)"

# Model 1 + immigrant status (SA4)
covariates_m1_immigrant <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave +
  immigrant"

# Model 2 + ADL limitations (SA2b)
covariates_m2_adl <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave +
  srh + ns(cci, df = 2) + adl"


## Formula builder ---------------------------------------------------------
# Count component: log follow-up time as an offset. Binary component: log follow-up time as a covariate.

make_hurdle_formula <- function(outcome_var, covariate_string) {
  as.formula(paste(
    outcome_var, "~", covariate_string, "+ offset(log(fu_years)) |",
    covariate_string, "+ log(fu_years)"))
}


## Weighted hurdle fit -----------------------------------------------------
# The weights are added to the data as a column (.w) so that hurdle() finds them when it builds the model frame.

fit_weighted_hurdle <- function(f, d, w, control = hurdle.control()) {
  d$.w <- w
  environment(f) <- environment()
  hurdle(f, data = d, weights = .w,
         dist = "negbin", zero.dist = "binomial", link = "logit",
         control = control)
}


## Bootstrap function ------------------------------------------------------
# Same procedure as the main analysis script, with the dataset (d) and its matrix of replicate weights (bsw_d) passed as arguments so that each sensitivity analysis can use its own subset.
# Fits the full-sample model, then refits on each bootstrap replicate (observations with positive replicate weight).
# SEs per Statistics Canada's MSE-based formula: Var(theta) = (1/R) * sum_r (theta_r - theta_hat)^2

run_bootstrap <- function(outcome_var, covariate_string, outcome_label, model_label, d, bsw_d) {
  
  f <- make_hurdle_formula(outcome_var, covariate_string)
  
  # Full-sample fit with pooled survey weight
  mod   <- suppressWarnings(fit_weighted_hurdle(f, d, d$WTS_scaled))
  theta <- coef(mod)
  
  boot_coefs <- matrix(NA_real_, nrow = length(theta), ncol = ncol(bsw_d))
  rownames(boot_coefs) <- names(theta)
  boot_converged <- rep(NA, ncol(bsw_d))
  
  start_time <- Sys.time()
  cat("Starting", outcome_label, model_label, "bootstrap at", format(start_time), "\n")
  
  for (i in seq_len(ncol(bsw_d))) {
    if (i %% 50 == 0 || i <= 5) {
      cat("  Iteration", i, "/", ncol(bsw_d), "-",
          round(difftime(Sys.time(), start_time, units = "mins"), 1), "min\n")
    }
    
    keep      <- bsw_d[, i] > 0
    boot_data <- d[keep, ]
    boot_w    <- bsw_d[keep, i]
    
    boot_mod <- tryCatch(
      suppressWarnings(fit_weighted_hurdle(f, boot_data, boot_w, control = hurdle.control(maxit = 1000))),
      error = function(e) NULL)
    
    if (!is.null(boot_mod)) {
      boot_theta <- coef(boot_mod)
      if (length(boot_theta) == length(theta) &&
          identical(names(boot_theta), names(theta)) &&
          !any(is.na(boot_theta))) {
        boot_coefs[, i]   <- boot_theta
        boot_converged[i] <- isTRUE(boot_mod$converged)
      }
    }
  }
  
  elapsed <- round(difftime(Sys.time(), start_time, units = "mins"), 1)
  success_idx <- which(complete.cases(t(boot_coefs)))
  cat(outcome_label, model_label, ":", length(success_idx), "/", ncol(bsw_d),
      "replicates fitted (", elapsed, "min)\n")
  
  boot_clean <- boot_coefs[, success_idx, drop = FALSE]
  se <- sqrt(rowMeans((boot_clean - theta)^2))
  
  list(model = mod, theta = theta, se = se,
       n_success = length(success_idx), n_total = ncol(bsw_d),
       boot_coefs = boot_clean, success_idx = success_idx,
       full_converged = isTRUE(mod$converged),
       n_boot_converged = sum(boot_converged[success_idx]))
}


## Format results ----------------------------------------------------------
# ORs (binary component) and IRRs (count component) with 95% CIs constructed on the log scale from the bootstrap SEs.

format_results <- function(res) {
  theta <- res$theta; se <- res$se
  
  count_idx   <- grepl("^count_", names(theta))
  zero_idx    <- grepl("^zero_",  names(theta))
  clean_names <- gsub("^(count|zero)_", "", names(theta))
  
  zero_df <- data.frame(
    Component = "Binary", Term = clean_names[zero_idx],
    OR = round(exp(theta[zero_idx]), 3),
    CI_Lower = round(exp(theta[zero_idx] - 1.96 * se[zero_idx]), 3),
    CI_Upper = round(exp(theta[zero_idx] + 1.96 * se[zero_idx]), 3),
    row.names = NULL)
  
  count_df <- data.frame(
    Component = "Count", Term = clean_names[count_idx],
    IRR = round(exp(theta[count_idx]), 3),
    CI_Lower = round(exp(theta[count_idx] - 1.96 * se[count_idx]), 3),
    CI_Upper = round(exp(theta[count_idx] + 1.96 * se[count_idx]), 3),
    row.names = NULL)
  
  list(zero = zero_df, count = count_df)
}


## Unweighted hurdle fit (SA3) ---------------------------------------------
# Survey weights are not available for the 2007-2016 cohort, so these models are unweighted with model-based (Wald) 95% CIs.
# Returns results in the same format as format_results().

fit_unweighted <- function(outcome_var, covariate_string, outcome_label, model_label, d) {
  
  f <- make_hurdle_formula(outcome_var, covariate_string)
  
  mod <- suppressWarnings(hurdle(
    f, data = d,
    dist = "negbin", zero.dist = "binomial", link = "logit"))
  
  summ <- summary(mod)$coefficients
  z_val <- qnorm(0.975)
  
  tidy_component <- function(mat, component_name) {
    est <- mat[, "Estimate"]
    se  <- mat[, "Std. Error"]
    data.frame(
      Component = component_name,
      Term      = rownames(mat),
      Estimate  = round(exp(est), 3),
      CI_Lower  = round(exp(est - z_val * se), 3),
      CI_Upper  = round(exp(est + z_val * se), 3),
      row.names = NULL)
  }
  
  zero_out  <- tidy_component(summ$zero,  "Binary") %>% rename(OR = Estimate)
  count_out <- tidy_component(summ$count, "Count")  %>% rename(IRR = Estimate) %>% filter(Term != "Log(theta)")
  
  cat(outcome_label, model_label, ": model fitted (unweighted, Wald CIs)\n")
  
  list(zero = zero_out, count = count_out, converged = isTRUE(mod$converged))
}


# 5. SA1: MINIMUM FOLLOW-UP >= 1 YEAR (MODEL 1) ---------------------------------
# Restricts to respondents with at least one year of follow-up, to assess whether the total associations are influenced by individuals who died or were
# admitted to long-term care shortly after baseline, before there was meaningful opportunity for ACSC-related events to accumulate in the community.

idx_sa1  <- data_primary$fu_years >= 1
data_sa1 <- data_primary[idx_sa1, ]
bsw_sa1  <- bsw_primary[idx_sa1, ]
cat("SA1: N =", nrow(data_sa1), "\n")

res_sa1_ed   <- run_bootstrap("acsc_med_count",  covariates_m1, "ED visits",        "SA1 (>=1yr FU)", data_sa1, bsw_sa1)
res_sa1_hosp <- run_bootstrap("acsc_hosp_count", covariates_m1, "Hospitalizations", "SA1 (>=1yr FU)", data_sa1, bsw_sa1)

saveRDS(list(ed = res_sa1_ed, hosp = res_sa1_hosp), file.path(RESULTS_DIR, "Aim2_SA1_results.rds"))


# 6. SA2: ADL LIMITATIONS (MODEL 2; 2009-2010 AND 2013-2014 CYCLES ONLY) --------
# Functional limitation is an indicator of health status, so it is added to the model that conditions on health status (Model 2).
# This analysis assesses whether the Model 2 estimates change when the measured health status indicators are supplemented with ADL limitations.
# T

idx_sa2  <- data_primary$cchs_wave %in% c("2009-2010", "2013-2014") & !is.na(data_primary$adl)
data_sa2 <- data_primary[idx_sa2, ]
bsw_sa2  <- bsw_primary[idx_sa2, ]
cat("SA2: N =", nrow(data_sa2), "from the 2009-2010 and 2013-2014 cycles with non-missing ADL\n")

#### SA2a: Model 2, restricted sample ####
res_sa2a_ed   <- run_bootstrap("acsc_med_count",  covariates_m2, "ED visits",        "SA2a (2-cycle, no ADL)", data_sa2, bsw_sa2)
res_sa2a_hosp <- run_bootstrap("acsc_hosp_count", covariates_m2, "Hospitalizations", "SA2a (2-cycle, no ADL)", data_sa2, bsw_sa2)

#### SA2b: Model 2 + ADL, restricted sample ####
res_sa2b_ed   <- run_bootstrap("acsc_med_count",  covariates_m2_adl, "ED visits",        "SA2b (2-cycle, + ADL)", data_sa2, bsw_sa2)
res_sa2b_hosp <- run_bootstrap("acsc_hosp_count", covariates_m2_adl, "Hospitalizations", "SA2b (2-cycle, + ADL)", data_sa2, bsw_sa2)

saveRDS(list(a_ed = res_sa2a_ed, a_hosp = res_sa2a_hosp, b_ed = res_sa2b_ed, b_hosp = res_sa2b_hosp),
        file.path(RESULTS_DIR, "Aim2_SA2_results.rds"))


# 7. SA3: UNWEIGHTED MODELS (MODEL 1) --------------------------------------------
# The 2015-2016 CCHS cycle uses a redesigned sampling frame, so survey weights compatible with the earlier cycles are not available for the 2007-2016 cohort.
# Including that cycle therefore requires unweighted models. Two models are fitted so that the effect of removing the survey weights (SA3a vs primary Model 1)
# can be separated from the effect of adding the 2015-2016 respondents (SA3b vs SA3a).

#### SA3a: primary 2007-2014 cohort, unweighted ####
sa3a_ed   <- fit_unweighted("acsc_med_count",  covariates_m1, "ED visits",        "SA3a (2007-2014, unweighted)", data_primary)
sa3a_hosp <- fit_unweighted("acsc_hosp_count", covariates_m1, "Hospitalizations", "SA3a (2007-2014, unweighted)", data_primary)

#### SA3b: full 2007-2016 cohort, unweighted ####
sa3b_ed   <- fit_unweighted("acsc_med_count",  covariates_m1, "ED visits",        "SA3b (2007-2016, unweighted)", cohort_0716)
sa3b_hosp <- fit_unweighted("acsc_hosp_count", covariates_m1, "Hospitalizations", "SA3b (2007-2016, unweighted)", cohort_0716)


# 8. SA4: IMMIGRANT STATUS (MODEL 1) ---------------------------------------------
# Immigrant status is excluded from the main models because conditioning on it would account for part of the total association between visible minority status and the outcomes (Chapter 2, Section 2.5.2).
# It is a plausible common cause when gender, educational attainment, or place of residence is the focal exposure.
# This analysis adds immigrant status to Model 1 to show how the estimates for all four social dimensions change when it is conditioned on.

res_sa4_ed   <- run_bootstrap("acsc_med_count",  covariates_m1_immigrant, "ED visits",        "SA4 (+ immigrant status)", data_primary, bsw_primary)
res_sa4_hosp <- run_bootstrap("acsc_hosp_count", covariates_m1_immigrant, "Hospitalizations", "SA4 (+ immigrant status)", data_primary, bsw_primary)

saveRDS(list(ed = res_sa4_ed, hosp = res_sa4_hosp), file.path(RESULTS_DIR, "Aim2_SA4_results.rds"))


# 9. EXPORT RESULTS --------------------------------------------------------------

# All formatted results, organised by analysis and outcome.
# The primary Model 1 and Model 2 results are included so that each sensitivity analysis can be compared with the model it is anchored to.
sa_results <- list(
  "Primary M1" = list(ED = format_results(res_m1_ed),    Hosp = format_results(res_m1_hosp)),
  "SA1"        = list(ED = format_results(res_sa1_ed),   Hosp = format_results(res_sa1_hosp)),
  "SA3a"       = list(ED = sa3a_ed,                      Hosp = sa3a_hosp),
  "SA3b"       = list(ED = sa3b_ed,                      Hosp = sa3b_hosp),
  "SA4"        = list(ED = format_results(res_sa4_ed),   Hosp = format_results(res_sa4_hosp)),
  "Primary M2" = list(ED = format_results(res_m2_ed),    Hosp = format_results(res_m2_hosp)),
  "SA2a"       = list(ED = format_results(res_sa2a_ed),  Hosp = format_results(res_sa2a_hosp)),
  "SA2b"       = list(ED = format_results(res_sa2b_ed),  Hosp = format_results(res_sa2b_hosp)))

# Display labels (in presentation order)
sa_display_labels <- c(
  "Primary M1" = "Primary analysis (Model 1)",
  "SA1"        = "SA1: Minimum 1-year follow-up (Model 1)",
  "SA3a"       = "SA3a: 2007-2014 cohort, unweighted (Model 1)",
  "SA3b"       = "SA3b: 2007-2016 cohort, unweighted (Model 1)",
  "SA4"        = "SA4: Conditioned on immigrant status (Model 1)",
  "Primary M2" = "Primary analysis (Model 2)",
  "SA2a"       = "SA2a: 2-cycle subset, without ADL (Model 2)",
  "SA2b"       = "SA2b: 2-cycle subset, with ADL (Model 2)")


#### Excel export - full results ####
# One sheet per sensitivity analysis, outcome, and component (all model terms). Primary results are in the main analysis workbook.

wb <- createWorkbook()

for (sa in setdiff(names(sa_results), c("Primary M1", "Primary M2"))) {
  for (outcome in c("ED", "Hosp")) {
    for (component in c("zero", "count")) {
      sheet <- paste0(sa, " ", ifelse(component == "zero", "Binary", "Count"), " - ", outcome)
      addWorksheet(wb, sheet)
      writeData(wb, sheet, sa_results[[sa]][[outcome]][[component]])
      setColWidths(wb, sheet, cols = 1:5, widths = 18)
    }
  }
}

# Bootstrap convergence
# Fitted = replicates that returned a complete set of coefficients (used for variance estimation).
# Optimizer_Converged = fitted replicates in which the optimizer reported convergence.
convergence_row <- function(res, sa_label, outcome_label) {
  data.frame(
    SA                    = sa_label,
    Outcome               = outcome_label,
    Full_Sample_Converged = res$full_converged,
    Fitted                = res$n_success,
    Total                 = res$n_total,
    Pct_Fitted            = round(100 * res$n_success / res$n_total, 1),
    Optimizer_Converged   = res$n_boot_converged,
    Notes                 = "Bootstrap (MSE method)")
}

convergence <- bind_rows(
  convergence_row(res_sa1_ed,    "SA1",  "ED Visits"),
  convergence_row(res_sa1_hosp,  "SA1",  "Hospitalizations"),
  convergence_row(res_sa2a_ed,   "SA2a", "ED Visits"),
  convergence_row(res_sa2a_hosp, "SA2a", "Hospitalizations"),
  convergence_row(res_sa2b_ed,   "SA2b", "ED Visits"),
  convergence_row(res_sa2b_hosp, "SA2b", "Hospitalizations"),
  convergence_row(res_sa4_ed,    "SA4",  "ED Visits"),
  convergence_row(res_sa4_hosp,  "SA4",  "Hospitalizations"),
  data.frame(
    SA      = rep(c("SA3a", "SA3b"), each = 2),
    Outcome = rep(c("ED Visits", "Hospitalizations"), 2),
    Full_Sample_Converged = c(sa3a_ed$converged, sa3a_hosp$converged, sa3b_ed$converged, sa3b_hosp$converged),
    Notes   = "Unweighted, Wald CIs (no bootstrap)"))

addWorksheet(wb, "Convergence")
writeData(wb, "Convergence", convergence)
setColWidths(wb, "Convergence", cols = 1:8, widths = 24)

# Sample sizes
sample_sizes <- data.frame(
  Analysis = c("Primary (2007-2014, weighted)",
               "SA1 (>= 1 year of follow-up)",
               "SA2a and SA2b (2009-2010 and 2013-2014 cycles, non-missing ADL)",
               "SA3a (2007-2014, unweighted)",
               "SA3b (2007-2016, unweighted)",
               "SA4 (primary cohort, + immigrant status)"),
  N = c(nrow(data_primary), nrow(data_sa1), nrow(data_sa2), nrow(data_primary), nrow(cohort_0716), nrow(data_primary)))

addWorksheet(wb, "Sample Sizes")
writeData(wb, "Sample Sizes", sample_sizes)
setColWidths(wb, "Sample Sizes", cols = 1:2, widths = c(65, 12))

saveWorkbook(wb, file.path(RESULTS_DIR, "SA_Results.xlsx"), overwrite = TRUE)


#### Excel export - summary ####
# Side-by-side estimates for the four social dimensions across the primary and sensitivity analyses.

fmt_ci <- function(est, lo, hi) sprintf("%.2f (%.2f, %.2f)", est, lo, hi)

extract_exposure_estimates <- function(res_formatted, outcome_label, sa_label) {
  
  zero_exp <- res_formatted$zero %>%
    filter(Term %in% exposure_terms) %>%
    mutate(OR_CI = fmt_ci(OR, CI_Lower, CI_Upper)) %>%
    dplyr::select(Term, OR_CI)
  
  count_exp <- res_formatted$count %>%
    filter(Term %in% exposure_terms) %>%
    mutate(IRR_CI = fmt_ci(IRR, CI_Lower, CI_Upper)) %>%
    dplyr::select(Term, IRR_CI)
  
  zero_exp %>%
    left_join(count_exp, by = "Term") %>%
    mutate(Term    = exposure_labels[match(Term, exposure_terms)],
           Outcome = outcome_label,
           SA      = sa_label)
}

comparison <- bind_rows(lapply(names(sa_results), function(sa) {
  bind_rows(
    extract_exposure_estimates(sa_results[[sa]]$ED,comparison    extract_exposure_estimates(sa_results[[sa]]$Hosp, "Hospitalizations", sa))
    })) %>%
    mutate(Analysis = sa_display_labels[SA]) %>%
    dplyr::select(Outcome, Analysis, Term, OR_CI, IRR_CI)
  
  wb_summary <- createWorkbook()
  addWorksheet(wb_summary, "SA Comparison")
  writeData(wb_summary, "SA Comparison", comparison)
  setColWidths(wb_summary, "SA Comparison", cols = 1:5, widths = c(20, 50, 30, 22, 22))
  saveWorkbook(wb_summary, file.path(RESULTS_DIR, "SA_Summary.xlsx"), overwrite = TRUE)
  
  
  #### Word export - summary ####
  
  make_supplementary_ft <- function(comp_df, outcome_name, outcome_text, table_number) {
    
    tbl_df <- comp_df %>%
      filter(Outcome == outcome_name) %>%
      dplyr::select(Analysis, Term, OR_CI, IRR_CI)
    
    # Row index of the last row of each analysis (for horizontal lines between groups)
    group_ends <- cumsum(rle(tbl_df$Analysis)$lengths)
    group_ends <- group_ends[-length(group_ends)]
    
    ft <- flextable(tbl_df) %>%
      
      # Column labels
      set_header_labels(
        Analysis = "Analysis",
        Term     = "Social dimension",
        OR_CI    = "Occurrence: OR (95% CI)",
        IRR_CI   = "Recurrence: IRR (95% CI)") %>%
      
      # Merge analysis label cells vertically to create row groups
      merge_v(j = "Analysis") %>%
      
      # Bold analysis group labels
      bold(j = "Analysis") %>%
      
      # Align
      align(j = c("OR_CI", "IRR_CI"), align = "center", part = "all") %>%
      align(j = "Term", align = "left", part = "all") %>%
      align(j = "Analysis", align = "left", part = "all") %>%
      valign(j = "Analysis", valign = "top", part = "body") %>%
      
      # Horizontal lines between analyses
      hline(i = group_ends, border = officer::fp_border(width = 0.5)) %>%
      
      # Font
      font(fontname = "Arial", part = "all") %>%
      fontsize(size = 10, part = "all") %>%
      bold(part = "header") %>%
      
      # Padding
      padding(padding.top = 2, padding.bottom = 2, part = "all") %>%
      
      # Column widths (inches)
      width(j = "Analysis", width = 2.2) %>%
      width(j = "Term", width = 1.9) %>%
      width(j = "OR_CI", width = 1.5) %>%
      width(j = "IRR_CI", width = 1.5)
    
    # Caption
    ft <- set_caption(ft, caption = paste0(
      "Supplementary Table ", table_number,
      ". Sensitivity analysis results for associations between social dimensions and the occurrence and recurrence of ACSC-related ",
      outcome_text, " among older adults in Quebec"))
    
    # Footnotes
    ft <- add_footer_lines(ft, values = c(
      "ACSC = ambulatory care sensitive condition; ADL = activities of daily living; CCHS = Canadian Community Health Survey; CI = confidence interval; HS = high school; IRR = incidence rate ratio (count component); OR = odds ratio (binary component); SA = sensitivity analysis.",
      "Model 1 includes the four social dimensions, age, health region, and CCHS cycle and estimates the total association. Model 2 additionally conditions on health status (self-rated health and comorbidity index). Each sensitivity analysis is compared with the primary model on which it is based.",
      "SA1 = restricted to respondents with at least 1 year of follow-up.",
      "SA3a = primary 2007-2014 cohort without survey weights. SA3b = 2007-2016 cohort (adding the 2015-2016 CCHS cycle) without survey weights.",
      "SA4 = Model 1 additionally conditioned on immigrant status.",
      "SA2a = restricted to the 2009-2010 and 2013-2014 CCHS cycles (cycles in which ADL limitations were measured). SA2b = same restricti
                            "95% CIs for the primary analyses, SA1, SA2a, SA2b, and SA4 are from bootstrap variance estimation (500 CCHS replicate weights, MSE method). SA3a and SA3b use model-based (Wald) 95% CIs."))
                         
                          ft <- fontsize(ft, size = 8, part = "footer")
                          ft <- font(ft, fontname = "Arial", part = "footer")
                         
                          ft
                        }
                         
                        ft_ed   <- make_supplementary_ft(comparison, "ED Visits",        "ED visits",        3)
                        ft_hosp <- make_supplementary_ft(comparison, "Hospitalizations", "hospitalizations", 4)
                         
                         
                        ##### Export to word #####
                         
                        doc <- officer::read_docx() %>%
                         
                          # ED visits
                          body_add_flextable(ft_ed) %>%
                          body_add_break() %>%
                         
                          # Hospitalizations
                          body_add_flextable(ft_hosp)"
    ))
    ))
)
}
  )
}))
}
)
)
)
)
}
}
}
}
)
)
)
}
))
}
)
)
}
}
}
)
}
}
}
}
))
}
))
# =============================================================================
# Aim 2 — Model Selection & Main Analysis
# Clara Bolster-Foucault — PhD Thesis
#
# Fits hurdle models for ACSC-related ED visits and hospitalizations among community-dwelling older adults in Quebec.
# All models and figures in this script are survey-weighted.
#
# Models (progressively conditioned; see Chapter 3, Section 3.5):
#   Crude   — each social dimension separately, with follow-up time only
#   Model 1 — four social dimensions + design variables (age, health region, CCHS cycle); estimates the total association
#   Model 2 — Model 1 + health status (self-rated health, comorbidity index)
#   Model 3 — Model 2 + social resources (living arrangements, marital status)
#
# Workflow:
#   Part A — Model selection (Sections 5–6)
#   Part B — Main analysis (Sections 7–11)
#   Part C — Absolute measures from Model 1 (Section 12)
#
# Inputs:
#   cohort_0714_weighted.rds — svrepdesign object (2007–2014)
#
# Outputs:
#   Aim 2 - Model_Selection.xlsx          — dispersion (unweighted and weighted), AIC/BIC, specification checks, goodness-of-fit tables
#   GOF_ED.pdf, GOF_Hosp.pdf              — observed vs expected count plots (weighted)
#   Aim 2 - Figure_Data.xlsx              — table used to draw each figure (goodness-of-fit and forest plots)
#   Aim 2 - Hurdle_Results.xlsx           — crude + Models 1–3 ORs/IRRs with CIs, bootstrap convergence
#   Table_ACSC_ED.docx, Table_ACSC_Hosp.docx                — main-text tables (four social dimensions only)
#   Supp_Table_ACSC_ED_Full.docx, Supp_Table_ACSC_Hosp_Full.docx — supplementary tables (all model terms)
#   Figure_Forest_[ED/Hosp]_Model[1/2/3].pdf — forest plots (Model 1 for the main text; Models 2 and 3 for the appendix)
#   Aim 2 - Predicted_Probabilities.xlsx  — predicted probabilities, mean counts, and differences from Model 1
# =============================================================================


# 1. CONFIGURATION ------------------------------------------------------------

OUTPUT_DIR  <- "~/Data/40081D00/Travail/BOLCL001D/Analysis"
RESULTS_DIR <- file.path(OUTPUT_DIR, "Aim 2 - ACSC ED Hosp/Results")


# 2. LOAD PACKAGES ------------------------------------------------------------

library(MASS)
library(pscl)
library(splines)
library(dplyr)
library(tidyr)
library(openxlsx)
library(flextable)
library(officer)
library(ggplot2)


# 3. IMPORT DATA --------------------------------------------------------------

survey_design <- readRDS(file.path(OUTPUT_DIR, "cohort_0714_weighted.rds"))
data <- survey_design$variables

bsw_cols <- grep("^BSW_ajust[0-9]+_scaled$", names(data), value = TRUE)
length(bsw_cols) # Should be 500

# Bootstrap replicate weights are stored as a separate matrix (one column per replicate) and the data are reduced to the variables used in the models.
# Each bootstrap iteration subsets the data, so carrying the 2,000+ CCHS columns and 500 weight columns through every iteration is slow and memory-intensive.
bsw <- as.matrix(data[, bsw_cols])

model_vars <- c("acsc_med_count", "acsc_hosp_count",
                "gender", "education", "visible_minority", "residence",
                "age", "health_region", "cchs_wave",
                "srh", "cci",
                "living_arrangements", "marital_status",
                "fu_years", "WTS_scaled")

data <- as.data.frame(data[, model_vars])
rm(survey_design)
gc()

# Checks (both should be 0): missing values would be dropped by the models, and follow-up time must be positive for the log transformation
sum(!complete.cases(data))
sum(data$fu_years <= 0)


# 4. MODEL SPECIFICATION ------------------------------------------------------
# Three progressively conditioned models defined by the set of factors on which it conditions.
# Health status and social resources lie downstream of the social dimensions, so attenuation across models indicates the extent to which an association operates through the conditioned factors.
# The four social dimensions are mutually adjusted in all models.

exposures <- c("gender", "education", "visible_minority", "residence")

# Model terms for the four social dimensions (as named in the model output) and their labels in tables and figures
exposure_terms <- c("genderWomen", "educationLess than HS", "visible_minorityVisible minority", "residenceRural")

exposure_labels <- c("Women vs Men",
                     "Less than HS vs HS graduate",
                     "Visible minority vs White",
                     "Rural vs Urban")

# Model 1: social dimensions + design variables (total association)
covariates_m1 <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave"

# Model 2: Model 1 + health status
covariates_m2 <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave +
  srh + ns(cci, df = 2)"

# Model 3: Model 2 + social resources
covariates_m3 <- "gender + education + visible_minority + residence +
  ns(age, df = 3) + health_region + cchs_wave +
  srh + ns(cci, df = 2) +
  living_arrangements + marital_status"

# Formula builder
# Count component: log follow-up time as an offset (rate per unit of person-time).
# Binary component: log follow-up time as a covariate (diminishing marginal effect of additional follow-up on the probability of any event).
# fu_term is changed only in the specification check of the follow-up time functional form (Section 6).
make_hurdle_formula <- function(outcome_var, covariate_string, fu_term = "log(fu_years)") {
  as.formula(paste(
    outcome_var, "~", covariate_string, "+ offset(log(fu_years)) |",
    covariate_string, "+", fu_term))
}


# =============================================================================
# PART A: MODEL SELECTION
# =============================================================================

# 5. OUTCOME DISTRIBUTION AND OVERDISPERSION -----------------------------------
# Mean, variance, variance-to-mean ratio, and proportion of zeros for each outcome.
# Reported without and with the survey weights (both versions are required for ISQ output vetting).

describe_dispersion <- function(y, w) {
  m <- weighted.mean(y, w)
  v <- sum(w * (y - m)^2) / (sum(w) - 1)
  data.frame(
    Mean     = round(m, 3),
    Variance = round(v, 3),
    Ratio    = round(v / m, 2),
    Pct_Zero = round(100 * weighted.mean(y == 0, w), 2))
}

dispersion_unweighted <- bind_rows(
  describe_dispersion(data$acsc_med_count,  rep(1, nrow(data))),
  describe_dispersion(data$acsc_hosp_count, rep(1, nrow(data)))) %>%
  mutate(Outcome = c("ED Visits", "Hospitalizations"), .before = 1)

dispersion_weighted <- bind_rows(
  describe_dispersion(data$acsc_med_count,  data$WTS_scaled),
  describe_dispersion(data$acsc_hosp_count, data$WTS_scaled)) %>%
  mutate(Outcome = c("ED Visits", "Hospitalizations"), .before = 1)


# 6. MODEL COMPARISON ----------------------------------------------------------
# Compare Poisson, NB, ZINB, and Hurdle specifications. 
# The Hurdle model is preferred on conceptual grounds (all older adults are at potential risk; no structural zeros) and on empirical fit (AIC/BIC).
# Model selection uses the fully conditioned covariate set (Model 3) since the purpose is to identify the best distributional specification, not to compare covariate sets.
# All models are survey-weighted (weights applied as regression weights, as in the main analysis). 
# AIC and BIC are therefore based on the weighted pseudo-likelihood and are used for relative comparison between specifications only.

## ED Visits ---------------------------------------------------------------

pois_ed <- glm(
  as.formula(paste("acsc_med_count ~", covariates_m3, "+ offset(log(fu_years))")),
  data = data, weights = WTS_scaled, family = "poisson")

nb_ed <- glm.nb(
  as.formula(paste("acsc_med_count ~", covariates_m3, "+ offset(log(fu_years))")),
  data = data, weights = WTS_scaled)

zinb_ed <- zeroinfl(
  as.formula(paste("acsc_med_count ~", covariates_m3, "+ offset(log(fu_years))")),
  data = data, weights = WTS_scaled, dist = "negbin")

hurdle_ed_sel <- hurdle(
  make_hurdle_formula("acsc_med_count", covariates_m3),
  data = data, weights = WTS_scaled,
  dist = "negbin", zero.dist = "binomial", link = "logit")

aic_ed <- data.frame(
  Model = c("Poisson", "Negative Binomial", "ZINB", "Hurdle (NB)"),
  AIC   = round(c(AIC(pois_ed), AIC(nb_ed), AIC(zinb_ed), AIC(hurdle_ed_sel)), 1),
  BIC   = round(c(BIC(pois_ed), BIC(nb_ed), BIC(zinb_ed), BIC(hurdle_ed_sel)), 1))


## Hospitalizations --------------------------------------------------------

pois_hosp <- glm(
  as.formula(paste("acsc_hosp_count ~", covariates_m3, "+ offset(log(fu_years))")),
  data = data, weights = WTS_scaled, family = "poisson")

nb_hosp <- glm.nb(
  as.formula(paste("acsc_hosp_count ~", covariates_m3, "+ offset(log(fu_years))")),
  data = data, weights = WTS_scaled)

zinb_hosp <- zeroinfl(
  as.formula(paste("acsc_hosp_count ~", covariates_m3, "+ offset(log(fu_years))")),
  data = data, weights = WTS_scaled, dist = "negbin")

hurdle_hosp_sel <- suppressWarnings(hurdle(
  make_hurdle_formula("acsc_hosp_count", covariates_m3),
  data = data, weights = WTS_scaled,
  dist = "negbin", zero.dist = "binomial", link = "logit"))

aic_hosp <- data.frame(
  Model = c("Poisson", "Negative Binomial", "ZINB", "Hurdle (NB)"),
  AIC   = round(c(AIC(pois_hosp), AIC(nb_hosp), AIC(zinb_hosp), AIC(hurdle_hosp_sel)), 1),
  BIC   = round(c(BIC(pois_hosp), BIC(nb_hosp), BIC(zinb_hosp), BIC(hurdle_hosp_sel)), 1))


## Goodness of fit: observed vs expected counts ----------------------------
# Weighted observed frequencies are compared with the weighted frequencies expected under the survey-weighted hurdle model.
# Small cell rule (ISQ: unweighted counts below 15): starting from the first event count observed in fewer than 15 participants, all higher counts are 
# grouped into a single "k+" bin. If that bin still contains fewer than 15 participants, it is widened until it does.
# The function saves the plot and returns the table used to draw it (unweighted n is included for output vetting).

gof_check <- function(model, outcome_var, label, pdf_path) {
  y <- data[[outcome_var]]
  w <- data$WTS_scaled
  
  prob   <- predict(model, type = "prob")   # One row per participant, one column per event count (0 to the maximum observed)
  max_k  <- ncol(prob)
  counts <- 0:(max_k - 1)
  
  obs_unw <- as.numeric(table(factor(y, levels = counts)))
  obs_wtd <- as.numeric(tapply(w, factor(y, levels = counts), sum))
  obs_wtd[is.na(obs_wtd)] <- 0
  exp_wtd <- colSums(prob * w)
  
  # Group the upper tail so that every bin has at least 15 participants (unweighted)
  first_small <- which(obs_unw < 15)[1]
  if (!is.na(first_small)) {
    while (first_small > 1 && sum(obs_unw[first_small:max_k]) < 15) first_small <- first_small - 1
    
    keep <- seq_len(first_small - 1)
    tail <- first_small:max_k
    
    bin_names <- c(as.character(counts[keep]), paste0(counts[first_small], "+"))
    obs_unw   <- c(obs_unw[keep], sum(obs_unw[tail]))
    obs_wtd   <- c(obs_wtd[keep], sum(obs_wtd[tail]))
    exp_wtd   <- c(exp_wtd[keep], sum(exp_wtd[tail]))
  } else {
    bin_names <- as.character(counts)
  }
  
  gof_table <- data.frame(
    Event_Count           = bin_names,
    Observed_Unweighted_N = obs_unw,
    Observed_Weighted     = round(obs_wtd, 1),
    Expected_Weighted     = round(as.numeric(exp_wtd), 1))
  
  pdf(pdf_path, width = 7, height = 5)
  barplot(
    rbind(gof_table$Observed_Weighted, gof_table$Expected_Weighted),
    beside = TRUE, names.arg = gof_table$Event_Count,
    legend.text = c("Observed", "Expected"),
    main = paste("Observed vs Expected:", label),
    xlab = "Event count", ylab = "Weighted frequency")
  invisible(dev.off())
  
  gof_table
}

gof_table_ed   <- gof_check(hurdle_ed_sel,   "acsc_med_count",  "ED Visits", file.path(RESULTS_DIR, "GOF_ED.pdf"))
gof_table_hosp <- gof_check(hurdle_hosp_sel, "acsc_hosp_count", "Hospitalizations", file.path(RESULTS_DIR, "GOF_Hosp.pdf"))


## Specification checks: follow-up time and CCI ---------------------------
# The two functional forms are tested in separate steps so that each comparison isolates one choice:
#   Follow-up time 
#   CCI            

covariates_m3_lincci <- gsub("ns\\(cci, df = 2\\)", "cci", covariates_m3)

# Follow-up time: linear in the binary component
hurdle_linfu_ed <- hurdle(
  make_hurdle_formula("acsc_med_count", covariates_m3, fu_term = "fu_years"),
  data = data, weights = WTS_scaled,
  dist = "negbin", zero.dist = "binomial", link = "logit")

hurdle_linfu_hosp <- suppressWarnings(hurdle(
  make_hurdle_formula("acsc_hosp_count", covariates_m3, fu_term = "fu_years"),
  data = data, weights = WTS_scaled,
  dist = "negbin", zero.dist = "binomial", link = "logit"))

# CCI: linear
hurdle_lincci_ed <- hurdle(
  make_hurdle_formula("acsc_med_count", covariates_m3_lincci),
  data = data, weights = WTS_scaled,
  dist = "negbin", zero.dist = "binomial", link = "logit")

hurdle_lincci_hosp <- suppressWarnings(hurdle(
  make_hurdle_formula("acsc_hosp_count", covariates_m3_lincci),
  data = data, weights = WTS_scaled,
  dist = "negbin", zero.dist = "binomial", link = "logit"))

spec_check <- data.frame(
  Outcome = rep(c("ED Visits", "Hospitalizations"), each = 3),
  Specification = rep(c("Primary (log follow-up time, spline CCI)",
                        "Follow-up time check (linear follow-up time, spline CCI)",
                        "CCI check (log follow-up time, linear CCI)"), 2),
  AIC = round(c(AIC(hurdle_ed_sel),   AIC(hurdle_linfu_ed),   AIC(hurdle_lincci_ed),
                AIC(hurdle_hosp_sel), AIC(hurdle_linfu_hosp), AIC(hurdle_lincci_hosp)), 1),
  BIC = round(c(BIC(hurdle_ed_sel),   BIC(hurdle_linfu_ed),   BIC(hurdle_lincci_ed),
                BIC(hurdle_hosp_sel), BIC(hurdle_linfu_hosp), BIC(hurdle_lincci_hosp)), 1))


## Export model selection results ------------------------------------------

wb_sel <- createWorkbook()

addWorksheet(wb_sel, "Dispersion - Unweighted")
writeData(wb_sel, "Dispersion - Unweighted", dispersion_unweighted)

addWorksheet(wb_sel, "Dispersion - Weighted")
writeData(wb_sel, "Dispersion - Weighted", dispersion_weighted)

addWorksheet(wb_sel, "AIC - ED")
writeData(wb_sel, "AIC - ED", aic_ed)

addWorksheet(wb_sel, "AIC - Hosp")
writeData(wb_sel, "AIC - Hosp", aic_hosp)

addWorksheet(wb_sel, "Specification Check")
writeData(wb_sel, "Specification Check", spec_check)
setColWidths(wb_sel, "Specification Check", cols = 1:4, widths = c(20, 55, 12, 12))

addWorksheet(wb_sel, "GOF Table - ED")
writeData(wb_sel, "GOF Table - ED", gof_table_ed)
setColWidths(wb_sel, "GOF Table - ED", cols = 1:4, widths = 24)

addWorksheet(wb_sel, "GOF Table - Hosp")
writeData(wb_sel, "GOF Table - Hosp", gof_table_hosp)
setColWidths(wb_sel, "GOF Table - Hosp", cols = 1:4, widths = 24)

notes <- data.frame(
  Item = c("Weighting", "Distributional comparison", "Specification check", "Goodness of fit"),
  Result = c(
    "All models in this workbook are survey-weighted (CCHS sampling weights pooled across cycles, applied as regression weights). The dispersion table is provided without and with weights.",
    "See AIC/BIC sheets (lower values indicate better fit); weighted pseudo-likelihood, Model 3 covariate set",
    "Follow-up time and CCI functional forms compared in separate steps; see Specification Check sheet (lower AIC/BIC indicates better fit)",
    "GOF Table sheets contain the data plotted in GOF_ED.pdf and GOF_Hosp.pdf. Event counts are grouped so that every bin contains at least 15 participants (unweighted)."))

addWorksheet(wb_sel, "Summary")
writeData(wb_sel, "Summary", notes)
setColWidths(wb_sel, "Summary", cols = 1:2, widths = c(28, 120))

saveWorkbook(wb_sel, file.path(RESULTS_DIR, "Aim 2 - Model_Selection.xlsx"), overwrite = TRUE)

# Free memory before the bootstrap
rm(pois_ed, nb_ed, zinb_ed, hurdle_ed_sel, pois_hosp, nb_hosp, zinb_hosp, hurdle_hosp_sel,
   hurdle_linfu_ed, hurdle_linfu_hosp, hurdle_lincci_ed, hurdle_lincci_hosp)
gc()


# =============================================================================
# PART B: MAIN ANALYSIS
# =============================================================================

# 7. BOOTSTRAP VARIANCE ESTIMATION --------------------------------------------
# Survey weights applied as regression weights; SEs from 500 bootstrap replicate weights per Statistics Canada's MSE-based formula: Var(theta) = (1/R) * sum_r (theta_r - theta_hat)^2
# Theta_hat represents the full-sample estimate and R is the number of successful replicates.
# Observations with zero replicate weight are excluded from the corresponding replicate.
# The same procedure is used for the crude models and for Models 1-3.

## Weighted hurdle fit ---------------------------------------------------------
# The weights are added to the data as a column (.w) so that hurdle() finds them when it builds the model frame.

fit_weighted_hurdle <- function(f, d, w, control = hurdle.control()) {
  d$.w <- w
  environment(f) <- environment()
  hurdle(f, data = d, weights = .w,
         dist = "negbin", zero.dist = "binomial", link = "logit",
         control = control)
}


## Marginal standardization ----------------------------------------------------
# For each social dimension, every participant is set to a given level with all other covariates held at their observed values.
# Predictions are averaged using the survey weights, so estimates are standardized to the covariate distribution of community-dwelling older adults in Quebec.
#   prob — predicted probability of any event during follow-up
#   mean — predicted mean number of events during follow-up (hurdle mean, combining both model components)
# The first level listed for each social dimension is the reference category.

exposure_levels <- list(
  gender           = c("Men", "Women"),
  education        = c("HS graduate", "Less than HS"),
  visible_minority = c("White", "Visible minority"),
  residence        = c("Urban", "Rural"))

avg_predictions <- function(model, d, w) {
  out <- list()
  for (exp_var in names(exposure_levels)) {
    for (lev in exposure_levels[[exp_var]]) {
      temp <- d
      temp[[exp_var]] <- factor(rep(lev, nrow(d)), levels = levels(d[[exp_var]]))
      p_zero <- predict(model, newdata = temp, type = "prob", at = 0:1)[, 1]  # First column = P(no event); at = 0:1 avoids computing the full count distribution
      mu     <- predict(model, newdata = temp, type = "response")
      key    <- paste(exp_var, lev, sep = "|")
      out[[paste0(key, "|prob")]] <- weighted.mean(1 - p_zero, w)
      out[[paste0(key, "|mean")]] <- weighted.mean(mu, w)
    }
  }
  unlist(out)
}


## Bootstrap function ----------------------------------------------------------
# predictions = TRUE additionally computes the marginally standardized predictions for the full sample and for each replicate (used for Model 1 only; see Part C).

run_bootstrap <- function(outcome_var, covariate_string, outcome_label, model_label, predictions = FALSE) {
  
  f <- make_hurdle_formula(outcome_var, covariate_string)
  
  # Full-sample fit with pooled survey weight
  mod   <- suppressWarnings(fit_weighted_hurdle(f, data, data$WTS_scaled))
  theta <- coef(mod)
  
  boot_coefs <- matrix(NA_real_, nrow = length(theta), ncol = ncol(bsw))
  rownames(boot_coefs) <- names(theta)
  boot_converged <- rep(NA, ncol(bsw))
  
  pred_point <- NULL
  boot_preds <- NULL
  if (predictions) {
    pred_point <- avg_predictions(mod, data, data$WTS_scaled)
    boot_preds <- matrix(NA_real_, nrow = length(pred_point), ncol = ncol(bsw))
    rownames(boot_preds) <- names(pred_point)
  }
  
  start_time <- Sys.time()
  cat("Starting", outcome_label, model_label, "bootstrap at", format(start_time), "\n")
  
  for (i in seq_len(ncol(bsw))) {
    if (i %% 50 == 0 || i <= 5) {
      cat("  Iteration", i, "/", ncol(bsw), "-",
          round(difftime(Sys.time(), start_time, units = "mins"), 1), "min\n")
    }
    
    keep      <- bsw[, i] > 0
    boot_data <- data[keep, ]
    boot_w    <- bsw[keep, i]
    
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
        
        if (predictions) {
          boot_preds[, i] <- tryCatch(avg_predictions(boot_mod, boot_data, boot_w),
                                      error = function(e) rep(NA_real_, nrow(boot_preds)))
        }
      }
    }
  }
  
  elapsed <- round(difftime(Sys.time(), start_time, units = "mins"), 1)
  success_idx <- which(complete.cases(t(boot_coefs)))
  cat(outcome_label, model_label, ":", length(success_idx), "/", ncol(bsw),
      "replicates fitted (", elapsed, "min)\n")
  
  boot_clean <- boot_coefs[, success_idx, drop = FALSE]
  se <- sqrt(rowMeans((boot_clean - theta)^2))
  
  list(model = mod, theta = theta, se = se,
       n_success = length(success_idx), boot_coefs = boot_clean,
       success_idx = success_idx,
       full_converged = isTRUE(mod$converged),
       n_boot_converged = sum(boot_converged[success_idx]),
       pred_point = pred_point,
       boot_preds = if (predictions) boot_preds[, success_idx, drop = FALSE] else NULL)
}


# 8. FIT MODELS ----------------------------------------------------------------
# Results are saved after each model so that completed models are not lost if the session is interrupted.

## Crude models ----------------------------------------------------------------
# Each social dimension fitted separately with follow-up time only.

res_crude_ed <- lapply(exposures, function(e) run_bootstrap("acsc_med_count", e, "ED visits", paste0("Crude (", e, ")")))
names(res_crude_ed) <- exposures
saveRDS(res_crude_ed, file.path(RESULTS_DIR, "Aim2_crude_ed_results.rds"))

res_crude_hosp <- lapply(exposures, function(e) run_bootstrap("acsc_hosp_count", e, "Hospitalizations", paste0("Crude (", e, ")")))
names(res_crude_hosp) <- exposures
saveRDS(res_crude_hosp, file.path(RESULTS_DIR, "Aim2_crude_hosp_results.rds"))

## Model 1: social dimensions + design variables (total association) ----------
# Marginally standardized predictions are computed within the same bootstrap (Part C).

res_m1_ed   <- run_bootstrap("acsc_med_count",  covariates_m1, "ED visits", "Model 1", predictions = TRUE)
saveRDS(res_m1_ed, file.path(RESULTS_DIR, "Aim2_model1_ed_results.rds"))

res_m1_hosp <- run_bootstrap("acsc_hosp_count", covariates_m1, "Hospitalizations", "Model 1", predictions = TRUE)
saveRDS(res_m1_hosp, file.path(RESULTS_DIR, "Aim2_model1_hosp_results.rds"))

## Model 2: Model 1 + health status ---------------------------------------------

res_m2_ed   <- run_bootstrap("acsc_med_count",  covariates_m2, "ED visits", "Model 2")
saveRDS(res_m2_ed, file.path(RESULTS_DIR, "Aim2_model2_ed_results.rds"))

res_m2_hosp <- run_bootstrap("acsc_hosp_count", covariates_m2, "Hospitalizations", "Model 2")
saveRDS(res_m2_hosp, file.path(RESULTS_DIR, "Aim2_model2_hosp_results.rds"))

## Model 3: Model 2 + social resources -----------------------------------------

res_m3_ed   <- run_bootstrap("acsc_med_count",  covariates_m3, "ED visits", "Model 3")
saveRDS(res_m3_ed, file.path(RESULTS_DIR, "Aim2_model3_ed_results.rds"))

res_m3_hosp <- run_bootstrap("acsc_hosp_count", covariates_m3, "Hospitalizations", "Model 3")
saveRDS(res_m3_hosp, file.path(RESULTS_DIR, "Aim2_model3_hosp_results.rds"))


# 9. FORMAT RESULTS -----------------------------------------------------------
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
    P_Value  = round(2 * pnorm(-abs(theta[zero_idx] / se[zero_idx])), 4),
    row.names = NULL)
  
  count_df <- data.frame(
    Component = "Count", Term = clean_names[count_idx],
    IRR = round(exp(theta[count_idx]), 3),
    CI_Lower = round(exp(theta[count_idx] - 1.96 * se[count_idx]), 3),
    CI_Upper = round(exp(theta[count_idx] + 1.96 * se[count_idx]), 3),
    P_Value  = round(2 * pnorm(-abs(theta[count_idx] / se[count_idx])), 4),
    row.names = NULL)
  
  list(zero = zero_df, count = count_df)
}

# Crude results: one model per social dimension, combined into a single set of results (intercepts and follow-up time terms are dropped)
format_crude <- function(res_list) {
  formatted <- lapply(res_list, format_results)
  list(zero  = bind_rows(lapply(formatted, function(x) x$zero))  %>% filter(Term %in% exposure_terms),
       count = bind_rows(lapply(formatted, function(x) x$count)) %>% filter(Term %in% exposure_terms))
}

# All formatted results, organised by outcome and model
results <- list(
  ED = list(
    Crude     = format_crude(res_crude_ed),
    `Model 1` = format_results(res_m1_ed),
    `Model 2` = format_results(res_m2_ed),
    `Model 3` = format_results(res_m3_ed)),
  Hosp = list(
    Crude     = format_crude(res_crude_hosp),
    `Model 1` = format_results(res_m1_hosp),
    `Model 2` = format_results(res_m2_hosp),
    `Model 3` = format_results(res_m3_hosp)))


# 10. EXPORT REGRESSION RESULTS -----------------------------------------------

## Excel workbook -------------------------------------------------------------
# One sheet per outcome, model, and component (all model terms).

wb_results <- createWorkbook()

for (outcome in names(results)) {
  for (model in names(results[[outcome]])) {
    for (component in c("zero", "count")) {
      sheet <- paste0(gsub("Model ", "M", model), " ", ifelse(component == "zero", "Binary", "Count"), " - ", outcome)
      addWorksheet(wb_results, sheet)
      writeData(wb_results, sheet, results[[outcome]][[model]][[component]])
      setColWidths(wb_results, sheet, cols = 1:6, widths = 18)
    }
  }
}

# Bootstrap convergence
# Fitted = replicates that returned a complete set of coefficients (used for variance estimation).
# Optimizer_Converged = fitted replicates in which the optimizer reported convergence.
convergence_row <- function(res, outcome_label, model_label) {
  data.frame(
    Outcome             = outcome_label,
    Model               = model_label,
    Full_Sample_Converged = res$full_converged,
    Fitted              = res$n_success,
    Total               = ncol(bsw),
    Pct_Fitted          = round(100 * res$n_success / ncol(bsw), 1),
    Optimizer_Converged = res$n_boot_converged)
}

convergence <- bind_rows(
  bind_rows(lapply(exposures, function(e) convergence_row(res_crude_ed[[e]], "ED Visits", paste0("Crude (", e, ")")))),
  convergence_row(res_m1_ed, "ED Visits", "Model 1"),
  convergence_row(res_m2_ed, "ED Visits", "Model 2"),
  convergence_row(res_m3_ed, "ED Visits", "Model 3"),
  bind_rows(lapply(exposures, function(e) convergence_row(res_crude_hosp[[e]], "Hospitalizations", paste0("Crude (", e, ")")))),
  convergence_row(res_m1_hosp, "Hospitalizations", "Model 1"),
  convergence_row(res_m2_hosp, "Hospitalizations", "Model 2"),
  convergence_row(res_m3_hosp, "Hospitalizations", "Model 3"))

addWorksheet(wb_results, "Bootstrap Convergence")
writeData(wb_results, "Bootstrap Convergence", convergence)
setColWidths(wb_results, "Bootstrap Convergence", cols = 1:7, widths = 24)

saveWorkbook(wb_results, file.path(RESULTS_DIR, "Aim 2 - Hurdle_Results.xlsx"), overwrite = TRUE)


## Results tables -----------------------------------------------------------
# Main-text tables present the four social dimensions only, across the crude model and Models 1-3, for both components.
# Supplementary tables present all model terms for Models 1-3. Covariate estimates are shown for completeness and are not interpreted (Table 2 fallacy).

clean_term_labels <- function(term) {
  case_when(
    term == "genderWomen"                       ~ "Women vs Men",
    term == "educationLess than HS"             ~ "Less than HS vs HS graduate",
    term == "visible_minorityVisible minority"  ~ "Visible minority vs White",
    term == "residenceRural"                    ~ "Rural vs Urban",
    grepl("^ns\\(age", term)  ~ gsub("ns\\(age, df = 3\\)", "Age spline ", term),
    grepl("^ns\\(cci", term)  ~ gsub("ns\\(cci, df = 2\\)", "CCI spline ", term),
    grepl("^srh", term)       ~ gsub("^srh", "SRH: ", term),
    grepl("^living_arrangements", term)  ~ gsub("living_arrangements", "Living arrangements: ", term),
    grepl("^marital_status", term)       ~ gsub("marital_status", "Marital status: ", term),
    TRUE ~ term)
}

# Presentation order for table rows
term_order <- c(
  exposure_labels,
  "Age spline 1", "Age spline 2", "Age spline 3",
  "SRH: Very good", "SRH: Good", "SRH: Fair", "SRH: Poor",
  "CCI spline 1", "CCI spline 2",
  "Living arrangements: Alone", "Living arrangements: Others",
  "Marital status: Widowed", "Marital status: Divorced", "Marital status: Never married")

fmt_ci <- function(est, lo, hi) sprintf("%.2f (%.2f, %.2f)", est, lo, hi)

# One row per term with formatted OR and IRR columns for a given model (suffix identifies the model in the column names)
format_wide <- function(res_formatted, suffix) {
  zero_wide <- res_formatted$zero %>%
    mutate(est = fmt_ci(OR, CI_Lower, CI_Upper)) %>%
    dplyr::select(Term, est)
  names(zero_wide)[2] <- paste0("OR_", suffix)
  
  count_wide <- res_formatted$count %>%
    mutate(est = fmt_ci(IRR, CI_Lower, CI_Upper)) %>%
    dplyr::select(Term, est)
  names(count_wide)[2] <- paste0("IRR_", suffix)
  
  full_join(zero_wide, count_wide, by = "Term")
}

# Combined table of all terms across the crude model and Models 1-3 for one outcome
combine_models <- function(res_outcome) {
  format_wide(res_outcome[["Model 3"]], "M3") %>%
    left_join(format_wide(res_outcome[["Model 2"]], "M2"), by = "Term") %>%
    left_join(format_wide(res_outcome[["Model 1"]], "M1"), by = "Term") %>%
    left_join(format_wide(res_outcome[["Crude"]], "Crude"), by = "Term") %>%
    filter(!grepl("Intercept", Term),
           !grepl("^health_region", Term), !grepl("^cchs_wave", Term),
           !grepl("fu_years", Term)) %>%
    mutate(Term = clean_term_labels(Term)) %>%
    mutate(Term = factor(Term, levels = term_order)) %>%
    filter(!is.na(Term)) %>%
    arrange(Term) %>%
    mutate(Term = as.character(Term))
}

# Shared footnotes
footer_abbrev <- "OR = odds ratio; IRR = incidence rate ratio; CI = confidence interval; HS = high school; ACSC = ambulatory care sensitive condition; CCHS = Canadian Community Health Survey."
footer_crude  <- "Crude models include one social dimension and follow-up time."
footer_models <- paste0(
  "Model 1 includes the four social dimensions, age, health region, and CCHS cycle and estimates the total association.",
  "Model 2 additionally conditions on health status (self-rated health and comorbidity index).",
  "Model 3 additionally conditions on social resources (living arrangements and marital status).")
footer_components <- "The binary component models the odds of at least one event during follow-up (occurrence). The count component models the rate of events among those with at least one event (recurrence)."
footer_mutual <- "The four social dimensions are mutually adjusted in Models 1 to 3, and each estimate is interpreted as an association conditional on the other dimensions."
footer_ci     <- "95% CIs from bootstrap variance estimation (500 CCHS replicate weights, MSE method)."

### Main-text table (four social dimensions) ####

format_main_table <- function(res_outcome, outcome_label) {
  
  combine_models(res_outcome) %>%
    filter(Term %in% exposure_labels) %>%
    dplyr::select(Term, OR_Crude, OR_M1, OR_M2, OR_M3, IRR_Crude, IRR_M1, IRR_M2, IRR_M3) %>%
    flextable() %>%
    set_header_labels(
      Term = "Social dimension",
      OR_Crude  = "Crude", OR_M1  = "Model 1", OR_M2  = "Model 2", OR_M3  = "Model 3",
      IRR_Crude = "Crude", IRR_M1 = "Model 1", IRR_M2 = "Model 2", IRR_M3 = "Model 3") %>%
    add_header_row(
      values = c("", "Occurrence (binary component): OR (95% CI)", "Recurrence (count component): IRR (95% CI)"),
      colwidths = c(1, 4, 4)) %>%
    align(align = "center", part = "all") %>%
    align(j = "Term", align = "left", part = "body") %>%
    bold(part = "header") %>%
    fontsize(size = 9, part = "all") %>%
    font(fontname = "Arial", part = "all") %>%
    hline(i = 1, part = "header", border = fp_border(width = 1)) %>%
    autofit() %>%
    set_caption(paste0("Associations between social dimensions and the occurrence and recurrence of ACSC-related ", outcome_label,
                       " among older adults in Quebec, CCHS 2007-2014")) %>%
    add_footer_lines(footer_abbrev) %>%
    add_footer_lines(footer_components) %>%
    add_footer_lines(paste(footer_crude, footer_models)) %>%
    add_footer_lines(footer_mutual) %>%
    add_footer_lines(footer_ci)
}

ed_main_table   <- format_main_table(results$ED,   "ED visits")
hosp_main_table <- format_main_table(results$Hosp, "hospitalizations")

save_as_docx(ed_main_table,   path = file.path(RESULTS_DIR, "Table_ACSC_ED.docx"))
save_as_docx(hosp_main_table, path = file.path(RESULTS_DIR, "Table_ACSC_Hosp.docx"))

### Supplementary table (all model terms, Models 1-3)

format_supp_table <- function(res_outcome, outcome_label) {
  
  combine_models(res_outcome) %>%
    dplyr::select(Term, OR_M1, OR_M2, OR_M3, IRR_M1, IRR_M2, IRR_M3) %>%
    mutate(across(-Term, ~ replace_na(.x, ""))) %>%
    flextable() %>%
    set_header_labels(
      Term = "Variable",
      OR_M1  = "Model 1", OR_M2  = "Model 2", OR_M3  = "Model 3",
      IRR_M1 = "Model 1", IRR_M2 = "Model 2", IRR_M3 = "Model 3") %>%
    add_header_row(
      values = c("", "Occurrence (binary component): OR (95% CI)", "Recurrence (count component): IRR (95% CI)"),
      colwidths = c(1, 3, 3)) %>%
    align(align = "center", part = "all") %>%
    align(j = "Term", align = "left", part = "body") %>%
    bold(part = "header") %>%
    fontsize(size = 9, part = "all") %>%
    font(fontname = "Arial", part = "all") %>%
    hline(i = 1, part = "header", border = fp_border(width = 1)) %>%
    autofit() %>%
    set_caption(paste0("Full hurdle model results for ACSC-related ", outcome_label,
                       " among older adults in Quebec, CCHS 2007-2014")) %>%
    add_footer_lines(paste(footer_abbrev, "SRH = self-rated health; CCI = Combined Charlson-Elixhauser Comorbidity Index.")) %>%
    add_footer_lines(footer_components) %>%
    add_footer_lines(footer_models) %>%
    add_footer_lines("Reference categories: excellent self-rated health, living with a spouse or partner, and married or common-law. Coefficients for health region and CCHS cycle are not shown.") %>%
    add_footer_lines("Estimates for covariates other than the four social dimensions are shown for completeness. The models were not specified to estimate the association of each covariate with the outcome, and these estimates should not be interpreted as total associations.") %>%
    add_footer_lines(footer_ci)
}

ed_supp_table   <- format_supp_table(results$ED,   "ED visits")
hosp_supp_table <- format_supp_table(results$Hosp, "hospitalizations")

save_as_docx(ed_supp_table,   path = file.path(RESULTS_DIR, "Supp_Table_ACSC_ED_Full.docx"))
save_as_docx(hosp_supp_table, path = file.path(RESULTS_DIR, "Supp_Table_ACSC_Hosp_Full.docx"))


# 11. FOREST PLOTS --------------------------------------------------------------
# One figure per outcome and model, showing the four social dimensions for both components.
# Model 1 (total association) is the main-text figure; Models 2 and 3 are for the appendix.

build_forest_data <- function(res_formatted) {
  
  zero_df <- res_formatted$zero %>%
    filter(Term %in% exposure_terms) %>%
    transmute(
      Component = "Binary",
      term      = Term,
      estimate  = OR,
      conf.low  = CI_Lower,
      conf.high = CI_Upper)
  
  count_df <- res_formatted$count %>%
    filter(Term %in% exposure_terms) %>%
    transmute(
      Component = "Count",
      term      = Term,
      estimate  = IRR,
      conf.low  = CI_Lower,
      conf.high = CI_Upper)
  
  bind_rows(zero_df, count_df) %>%
    mutate(
      term = factor(term,
                    levels = rev(exposure_terms),
                    labels = rev(exposure_labels)),
      Component = factor(Component,
                         levels = c("Count", "Binary"),
                         labels = c("Recurrence: rate among those with >=1 event (IRR)",
                                    "Occurrence: odds of any event (OR)")))
}

# Symmetric log-scale limits: reciprocal bounds so the null line is visually centred (0.25 and 4.0 are equidistant from 1.0 on the log scale).
# Confidence limits beyond these bounds are drawn to the edge of the plot.
common_limits <- c(0.25, 4.0)
common_breaks <- c(0.25, 0.5, 1, 2, 4)

# Footnotes describing the conditioning set of each model
fig_captions <- c(
  "Model 1" = paste0(
    "Model 1 (total association): four social dimensions, age (spline), health region, and CCHS cycle.\n",
    "95% CIs from bootstrap variance estimation (500 replicates, MSE method)."),
  "Model 2" = paste0(
    "Model 2: Model 1 additionally conditioned on health status (self-rated health and comorbidity index [spline]).\n",
    "95% CIs from bootstrap variance estimation (500 replicates, MSE method)."),
  "Model 3" = paste0(
    "Model 3: Model 2 additionally conditioned on social resources (living arrangements and marital status).\n",
    "95% CIs from bootstrap variance estimation (500 replicates, MSE method)."))

# Plot function
plot_forest <- function(res_formatted, caption, filename) {
  
  df <- build_forest_data(res_formatted)
  
  p <- ggplot(df, aes(x = estimate, y = term, colour = Component)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey60",
               linewidth = 0.7) +
    geom_point(position = position_dodge(width = 0.6), size = 3) +
    geom_errorbar(
      aes(xmin = conf.low, xmax = conf.high),
      width = 0.2,
      position = position_dodge(width = 0.6)) +
    scale_x_log10(
      limits = common_limits,
      breaks = common_breaks,
      labels = common_breaks,
      oob    = scales::squish) +
    scale_colour_discrete(name = "") +
    labs(
      x       = "Odds ratio or incidence rate ratio (95% CI)",
      y       = NULL,
      caption = caption) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position    = "bottom",
      legend.text        = element_text(size = 10),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      plot.caption       = element_text(size = 8, hjust = 0, colour = "grey40"),
      plot.caption.position = "plot") +
    guides(colour = guide_legend(reverse = TRUE))
  
  ggsave(filename, p, width = 8, height = 4, dpi = 600, device = "pdf")
  cat("Saved:", filename, "\n")
  p
}

# Generate figures (Model 1 = main text; Models 2 and 3 = appendix)
for (outcome in names(results)) {
  for (model in c("Model 1", "Model 2", "Model 3")) {
    plot_forest(
      results[[outcome]][[model]],
      fig_captions[model],
      file.path(RESULTS_DIR, paste0("Figure_Forest_", outcome, "_", gsub(" ", "", model), ".pdf")))
  }
}


## Figure data --------------------------------------------------------------
# Tables used to draw each figure (required for ISQ output vetting): one sheet per figure.

wb_fig <- createWorkbook()

addWorksheet(wb_fig, "GOF - ED")
writeData(wb_fig, "GOF - ED", gof_table_ed)
setColWidths(wb_fig, "GOF - ED", cols = 1:4, widths = 24)

addWorksheet(wb_fig, "GOF - Hosp")
writeData(wb_fig, "GOF - Hosp", gof_table_hosp)
setColWidths(wb_fig, "GOF - Hosp", cols = 1:4, widths = 24)

for (outcome in names(results)) {
  for (model in c("Model 1", "Model 2", "Model 3")) {
    sheet <- paste0("Forest - ", outcome, " ", gsub("Model ", "M", model))
    addWorksheet(wb_fig, sheet)
    writeData(wb_fig, sheet,
              build_forest_data(results[[outcome]][[model]]) %>%
                transmute(Social_dimension = as.character(term), Component = as.character(Component),
                          Estimate = estimate, CI_Lower = conf.low, CI_Upper = conf.high))
    setColWidths(wb_fig, sheet, cols = 1:5, widths = c(30, 50, 12, 12, 12))
  }
}

saveWorkbook(wb_fig, file.path(RESULTS_DIR, "Aim 2 - Figure_Data.xlsx"), overwrite = TRUE)


# =============================================================================
# PART C: ABSOLUTE MEASURES FROM MODEL 1
# =============================================================================

# 12. PREDICTED PROBABILITIES, MEAN COUNTS, AND DIFFERENCES -------------------
# Derived from Model 1 (total association), as the total gap between social groups is the more policy-relevant quantity.
# The marginally standardized predictions were computed within the Model 1 bootstrap (Section 7): point estimates from the full-sample model and one set of predictions per replicate.
# Differences are calculated relative to the reference category of each social dimension.
# Bootstrap percentile CIs (2.5th-97.5th) from the replicate-level predictions.

exposure_var_labels <- c(
  gender           = "Gender",
  education        = "Educational attainment",
  visible_minority = "Visible minority status",
  residence        = "Place of residence")

format_predictions <- function(res, outcome_label) {
  
  point <- res$pred_point
  boot  <- res$boot_preds
  
  cat(outcome_label, ":", sum(complete.cases(t(boot))), "/", ncol(boot), "replicates produced valid predictions\n")
  
  pct_ci <- function(x) quantile(x, c(0.025, 0.975), na.rm = TRUE)
  
  rows <- list()
  for (exp_var in names(exposure_levels)) {
    lvls <- exposure_levels[[exp_var]]
    ref_prob <- paste(exp_var, lvls[1], "prob", sep = "|")
    ref_mean <- paste(exp_var, lvls[1], "mean", sep = "|")
    
    for (lev in lvls) {
      k_prob <- paste(exp_var, lev, "prob", sep = "|")
      k_mean <- paste(exp_var, lev, "mean", sep = "|")
      is_ref <- lev == lvls[1]
      
      prob_ci <- pct_ci(boot[k_prob, ])
      mean_ci <- pct_ci(boot[k_mean, ])
      rd_ci   <- pct_ci(boot[k_prob, ] - boot[ref_prob, ])
      md_ci   <- pct_ci(boot[k_mean, ] - boot[ref_mean, ])
      
      rows[[length(rows) + 1]] <- data.frame(
        Outcome  = outcome_label,
        Exposure = unname(exposure_var_labels[exp_var]),
        Level    = lev,
        `Predicted probability % (95% CI)` = sprintf("%.1f (%.1f, %.1f)",
                                                     100 * point[k_prob], 100 * prob_ci[1], 100 * prob_ci[2]),
        `Risk difference per 100 (95% CI)` = ifelse(is_ref, "Ref",
                                                    sprintf("%.1f (%.1f, %.1f)",
                                                            100 * (point[k_prob] - point[ref_prob]), 100 * rd_ci[1], 100 * rd_ci[2])),
        `Predicted mean count (95% CI)`    = sprintf("%.2f (%.2f, %.2f)",
                                                     point[k_mean], mean_ci[1], mean_ci[2]),
        `Difference in mean count (95% CI)` = ifelse(is_ref, "Ref",
                                                     sprintf("%.2f (%.2f, %.2f)",
                                                             point[k_mean] - point[ref_mean], md_ci[1], md_ci[2])),
        check.names = FALSE, row.names = NULL)
    }
  }
  
  bind_rows(rows)
}

pred_ed   <- format_predictions(res_m1_ed,   "ED Visits")
pred_hosp <- format_predictions(res_m1_hosp, "Hospitalizations")

predictions <- bind_rows(pred_ed, pred_hosp)

## Excel workbook -------------------------------------------------------------

wb_pred <- createWorkbook()
addWorksheet(wb_pred, "Predicted Probabilities")

writeData(wb_pred, "Predicted Probabilities", predictions)
writeData(wb_pred, "Predicted Probabilities",
          data.frame(Note = c(
            "Marginally standardized predictions from Model 1 (four social dimensions, age, health region, and CCHS cycle), averaged using the survey weights.",
            "Predicted probability = probability of any event during follow-up. Predicted mean count = mean number of events during follow-up.",
            "Bootstrap percentile 95% CIs (500 CCHS replicate weights).")),
          startRow = nrow(predictions) + 3, colNames = FALSE)

setColWidths(wb_pred, "Predicted Probabilities", cols = 1:7, widths = 30)
saveWorkbook(wb_pred, file.path(RESULTS_DIR, "Aim 2 - Predicted_Probabilities.xlsx"), overwrite = TRUE)

## Word table -----------------------------------------------------------
# Predicted probabilities and risk differences for both outcomes side by side, with one block of rows per social dimension.
# The reference category of each social dimension is listed first and marked "Ref" in the risk difference columns.
# Predicted mean counts are reported in the Excel workbook only.

pred_wide <- pred_ed %>%
  dplyr::select(Exposure, Level,
                ED_Prob = `Predicted probability % (95% CI)`,
                ED_RD   = `Risk difference per 100 (95% CI)`) %>%
  left_join(
    pred_hosp %>%
      dplyr::select(Exposure, Level,
                    Hosp_Prob = `Predicted probability % (95% CI)`,
                    Hosp_RD   = `Risk difference per 100 (95% CI)`),
    by = c("Exposure", "Level"))

# One header row per social dimension, followed by one row per level
pred_rows <- bind_rows(lapply(unique(pred_wide$Exposure), function(e) {
  bind_rows(
    data.frame(Label = e, ED_Prob = "", ED_RD = "", Hosp_Prob = "", Hosp_RD = "", is_header = TRUE),
    pred_wide %>%
      filter(Exposure == e) %>%
      transmute(Label = Level, ED_Prob, ED_RD, Hosp_Prob, Hosp_RD, is_header = FALSE))
}))

header_rows <- which(pred_rows$is_header)
level_rows  <- which(!pred_rows$is_header)

pred_table <- pred_rows %>%
  dplyr::select(-is_header) %>%
  flextable() %>%
  set_header_labels(
    Label     = "Social dimension",
    ED_Prob   = "Predicted probability %\n(95% CI)",
    ED_RD     = "RD per 100\n(95% CI)",
    Hosp_Prob = "Predicted probability %\n(95% CI)",
    Hosp_RD   = "RD per 100\n(95% CI)") %>%
  add_header_row(
    values = c("", "ED visits", "Hospitalizations"),
    colwidths = c(1, 2, 2)) %>%
  align(align = "center", part = "all") %>%
  align(j = "Label", align = "left", part = "all") %>%
  bold(part = "header") %>%
  bold(i = header_rows, j = "Label", part = "body") %>%
  padding(i = level_rows, j = "Label", padding.left = 15, part = "body") %>%
  fontsize(size = 9, part = "all") %>%
  font(fontname = "Arial", part = "all") %>%
  hline(i = 1, j = 2:5, part = "header", border = fp_border(width = 1)) %>%
  width(j = "Label", width = 1.7) %>%
  width(j = c("ED_Prob", "ED_RD", "Hosp_Prob", "Hosp_RD"), width = 1.2) %>%
  set_caption("Predicted probabilities of any ACSC-related ED visit and hospitalization during follow-up among older adults in Quebec, CCHS 2007-2014") %>%
  add_footer_lines("ACSC = ambulatory care sensitive condition; CCHS = Canadian Community Health Survey; CI = confidence interval; ED = emergency department; HS = high school; RD = risk difference; Ref = reference category.") %>%
  add_footer_lines("Marginally standardized predictions from Model 1 (four social dimensions, age, health region, and CCHS cycle), averaged using the survey weights.") %>%
  add_footer_lines("Risk differences are expressed per 100 older adults (percentage points) relative to the reference category of each social dimension.") %>%
  add_footer_lines("Bootstrap percentile 95% CIs (500 CCHS replicate weights).") %>%
  fontsize(size = 8, part = "footer")

save_as_docx(pred_table, path = file.path(RESULTS_DIR, "Table_ACSC_Predicted_Probabilities.docx"))

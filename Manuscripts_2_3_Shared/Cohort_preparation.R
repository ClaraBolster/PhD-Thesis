# =============================================================================
# Cohort Preparation (Aims 2 & 3) 
# Clara Bolster-Foucault 
#
# This script builds three analysis-ready cohorts from linked CCHS
#
#   cohort_0714_weighted.rds  — 2007–2014 CCHS respondents, survey-weighted   
#                               Primary analytic dataset; saved as an svrepdesign object (survey package) ready for weighted regression.
#
#   cohort_0714.rds           — 2007–2014 CCHS respondents, unweighted
#                               For descriptive analyses (Table 1, etc.)
#
#   cohort_0716.rds           — 2007–2016 CCHS respondents, unweighted
#                               For sensitivity analyses adding the 2015
# =============================================================================


# 1. CONFIGURATION ------------------------------------------------------------

DATA_DIR   <- "~/Data/40081D00/Travail/BOLCL001D/Data"
OUTPUT_DIR <- "~/Data/40081D00/Travail/BOLCL001D/Analysis"


# 2. LOAD PACKAGES ------------------------------------------------------------

library(haven)
library(tidyverse)
library(survey)


# 3. IMPORT DATA --------------------------------------------------------------

#SRAP participants file: CCHS
participants <- read_sas(file.path(DATA_DIR, "SRAP/participants_2007_2016.sas7bdat"))

#RAMQ hospitalisation records (stays)
hosp <- read_sas(file.path(DATA_DIR, "RAMQ/sej_hosp_gen.sas7bdat"))

#RAMQ hospitalisation records (diagnoses)
hosp.diag <- read_sas(file.path(DATA_DIR, "RAMQ/sej_diag_gen.sas7bdat"))

#RAMQ medical services records
med.serv <- read_sas(file.path(DATA_DIR, "RAMQ/serv_medicaux1996_2016_gen.sas7bdat"))

#CCHS questionnaire data (2007
cchs <- read_sas(file.path(DATA_DIR, "CCHS/escc_2007_2016_cvm.sas7bdat"))

#CCHS bootstrap survey weights (one file per CCHS cycle: 2007
#Each file contains one row per respondent with WTS_S_ajust (main weight) and BSW_ajust1
weights0708 <- read_sas(file.path(DATA_DIR, "CCHS/escc2007_2008_poids_ajustes.sas7bdat"))
weights0910 <- read_sas(file.path(DATA_DIR, "CCHS/escc2009_2010_poids_ajustes.sas7bdat"))
weights1112 <- read_sas(file.path(DATA_DIR, "CCHS/escc2011_2012_poids_ajustes.sas7bdat"))
weights1314 <- read_sas(file.path(DATA_DIR, "CCHS/escc2013_2014_poids_ajustes.sas7bdat"))


# 4. BUILD BASE COHORT (65+) --------------------------------------------------
# The participants file contains all CCHS respondents linked to RAMQ. (A small number of participants completed the CCHS in more than one cycle.)
# We restrict to adults aged 65+ and keep only the EARLIEST CCHS observation per individual to maximise follow-up time.

data <- participants %>%
  arrange(NOINDIV_SRAP, DAT_INTERVIEW_ESCC) %>%
  filter(AGE_INTERV_ESCC >= 65) %>%
  select(
    NOINDIV_SRAP, CYCLE_ENQUETE_ESCC, DAT_INTERVIEW_ESCC,
    SEXE_SRAP,
    DATE_NAISS_SRAP, ANNEE_NAISS_SRAP, MOIS_NAISS_SRAP,
    DATE_DECES_SRAP, ANNEE_DECES_SRAP, MOIS_DECES_SRAP,
    COMBCI_SCH_CIM9_1AN) %>%
  distinct(NOINDIV_SRAP, .keep_all = TRUE)  # Retains earliest row after arrange()

length(unique(data$NOINDIV_SRAP))


# 5. IDENTIFY COMMUNITY-DWELLING PARTICIPANTS ---------------------------------
# Exclude participants who were already residing in a CHSLD (centre d'hébergement et de soins de longue durée / long-term care facility) before or on the date of their CCHS interview.
#
# CHSLD residence is detected through two complementary RAMQ data sources:
#   (A) Hospital records: admissions from or discharges to a CHSLD
#   (B) Medical services records: physician acts billed in a CHSLD
#
# Using both sources maximises sensitivity because not all LTC residents are captured through hospitalisations alone.

# Restrict data records to cohort participants only
IDs <- data %>% select(NOINDIV_SRAP)


## Source A: Hospital admissions from / discharges to a CHSLD -----------------
# A hospitalisation is flagged if the patient's origin (provenance) or destination was a CHSLD.
# RAMQ codes:
#   3  = CHSLD (in-province)
#   10 = CHSLD (out-of-province)
#
# Date assignment logic:
#   - If admitted FROM a CHSLD (flag_admitted_from_ltc == 1): use admission date. This means the patient was already in LTC before hospitalisation.
#   - If discharged TO a CHSLD (flag_discharged_to_ltc == 1): use discharge date. This marks the transition into LTC.

hosp_cohort <- right_join(hosp, IDs, by = "NOINDIV_SRAP") %>%
  mutate(
    hosp_origin_code       = as.numeric(TYP_LIEU_SEJ_HOSP_PROVE),
    hosp_dest_code         = as.numeric(TYP_LIEU_SEJ_HOSP_DESTI),
    # %in% returns FALSE (not NA) when a code is missing, so a stay with a missing origin code and a CHSLD destination is still assigned its discharge date
    flag_admitted_from_ltc = if_else(hosp_origin_code %in% c(3, 10), 1, 0),
    flag_discharged_to_ltc = if_else(hosp_dest_code   %in% c(3, 10), 1, 0),
    flag_ltc_hosp          = if_else(flag_admitted_from_ltc == 1 | flag_discharged_to_ltc == 1, 1, 0),
    date_ltc_hosp          = if_else(flag_admitted_from_ltc == 1, DAT_ADMIS_SEJ_HOSP, DAT_DEPAR_SEJ_HOSP))

sum(is.na(hosp_cohort$hosp_origin_code) & hosp_cohort$flag_discharged_to_ltc == 1) #Stays discharged to a CHSLD with a missing origin code

ltc_hosp <- hosp_cohort %>%
  filter(flag_ltc_hosp == 1) %>%
  group_by(NOINDIV_SRAP) %>%
  slice_min(date_ltc_hosp, with_ties = FALSE) %>%   # Keep earliest LTC flag
  select(NOINDIV_SRAP, flag_admitted_from_ltc, flag_discharged_to_ltc, flag_ltc_hosp, date_ltc_hosp)

length(unique(ltc_hosp$NOINDIV_SRAP)) #LTC flags from hospital records


## Source B1: Medical acts billed in standalone CHSLDs ------------------------
# Physician services billed under these facility type codes indicate the patient was in a CHSLD at the time of the act:
#   1X5 = Centre d'accueil public (public CHSLD)
#   2X5 = Centre d'accueil privé (private CHSLD)

med_cohort <- right_join(med.serv, IDs, by = "NOINDIV_SRAP") %>%
  mutate(flag_ltc_med_chsld = if_else(TYPE_ETAB == "1X5" | TYPE_ETAB == "2X5", 1, 0))

ltc_med_chsld <- med_cohort %>%
  filter(flag_ltc_med_chsld == 1) %>%
  mutate(date_ltc_med_chsld = DATESERVICE) %>%
  group_by(NOINDIV_SRAP) %>%
  slice_min(date_ltc_med_chsld, with_ties = FALSE) %>%
  select(NOINDIV_SRAP, TYPE_ETAB, flag_ltc_med_chsld, date_ltc_med_chsld)

length(unique(ltc_med_chsld$NOINDIV_SRAP)) #LTC flags from medical acts (standalone CHSLD)


## Source B2: Medical acts billed in hospital-affiliated LTC ------------------
# Some LTC beds are located within hospitals ("soins prolongés"). These are captured by different facility type codes:
#   0X4 = Longue durée: soins prolongas (active throughout reference period)
#   0X5 = Longue durée: hébergement (disconinued in 2013-09-30)

med_cohort <- med_cohort %>%
  mutate(flag_ltc_med_soins = if_else(TYPE_ETAB == "0X4" | TYPE_ETAB == "0X5", 1, 0))

ltc_med_soins <- med_cohort %>%
  filter(flag_ltc_med_soins == 1) %>%
  mutate(date_ltc_med_soins = DATESERVICE) %>%
  group_by(NOINDIV_SRAP) %>%
  slice_min(date_ltc_med_soins, with_ties = FALSE) %>%
  select(NOINDIV_SRAP, TYPE_ETAB, flag_ltc_med_soins, date_ltc_med_soins)

length(unique(ltc_med_soins$NOINDIV_SRAP)) #LTC flags from medical acts (soins prolongés)


## Combine all LTC sources and assign earliest flag date ----------------------
# Used the earliest date across all three sources as the participant's estimated date of CHSLD entry.

ltc_flags <- ltc_hosp %>%
  full_join(ltc_med_chsld, by = "NOINDIV_SRAP") %>%
  full_join(ltc_med_soins, by = "NOINDIV_SRAP") %>%
  mutate(
    ltc_admission = 1,
    date_ltc      = pmin(date_ltc_hosp, date_ltc_med_chsld, date_ltc_med_soins, na.rm = TRUE))

length(unique(ltc_flags$NOINDIV_SRAP)) #Total unique CHSLD admissions detected


## Exclude participants already in LTC at baseline ----------------------------

data <- data %>%
  left_join(ltc_flags, by = "NOINDIV_SRAP") %>%
  # Fill LTC flag indicators with 0 for participants with no LTC record
  mutate(across(c(flag_admitted_from_ltc, flag_discharged_to_ltc, 
                  flag_ltc_hosp, flag_ltc_med_chsld, flag_ltc_med_soins, 
                  ltc_admission),
                ~ replace_na(., 0)),
         # Count how many of the three detection sources flagged each participant
         n_ltc_flags = flag_ltc_hosp + flag_ltc_med_chsld + flag_ltc_med_soins) %>%
  # Keep participants with no CHSLD record OR whose first LTC date is after their CCHS interview (indicating that they were community-dwelling at baseline)
  filter(is.na(date_ltc) | date_ltc > DAT_INTERVIEW_ESCC)

length(unique(data$NOINDIV_SRAP)) #After excluding participants in LTC at baseline


# 6. DEFINE FOLLOW-UP PERIOD --------------------------------------------------

## Date of birth --------------------------------------------------------------
# DATE_NAISS_SRAP is complete for most participants. 
# For participants missing a DATE_NAISS_SRAP, DoB is imputed conservatively from available year/month data:
#   Year + month available ? assign day 15 (midpoint of month)
#   Year only              ? assign July 1 (midpoint of year)
# These participants will have a slightly imprecise age-at-baseline value but are retained to avoid selection bias from dropping on administrative reasons.

sum(is.na(data$DATE_NAISS_SRAP)) #Check number of participants with missing DoB

data <- data %>%
  mutate(
    dob_month_imp = case_when(
      is.na(DATE_NAISS_SRAP) & !is.na(MOIS_NAISS_SRAP) ~ MOIS_NAISS_SRAP,
      is.na(DATE_NAISS_SRAP) &  is.na(MOIS_NAISS_SRAP) ~ 7,
      TRUE ~ NA_real_
    ),
    dob_day_imp = case_when(
      is.na(DATE_NAISS_SRAP) & !is.na(MOIS_NAISS_SRAP) ~ 15,
      is.na(DATE_NAISS_SRAP) &  is.na(MOIS_NAISS_SRAP) ~  1,
      TRUE ~ NA_real_
    ),
    dob_imputed = make_date(ANNEE_NAISS_SRAP, dob_month_imp, dob_day_imp),
    dob         = coalesce(DATE_NAISS_SRAP, dob_imputed)
  )

sum(is.na(data$dob)) #Should be 0

# Remove one participant with an implausible birth year (recorded as 1885)
data <- data %>% filter(dob > as.Date("1900-01-01"))

# Exact age at CCHS interview (in years)
# A small number of participants calculate to slightly under 65 if they completed the survey on their birthday or had a day/month imputed (retained for analysis)
data$age_baseline <- time_length(difftime(data$DAT_INTERVIEW_ESCC, data$dob), "years")


## Date of death --------------------------------------------------------------
# DATE_DECES_SRAP is complete for most participants. 
# For participants missing a DATE_DECES_SRAP, date of death is imputed using year and month of death, assigning day 1 of the following month (ensures the entire calendar month is included in follow-up rather than truncating at month start)

sum(!is.na(data$DATE_DECES_SRAP))   #Deaths with complete date
sum(!is.na(data$ANNEE_DECES_SRAP))  #Deaths with year of death

data <- data %>%
  mutate(
    death_date_imputed = if_else(
      !is.na(ANNEE_DECES_SRAP) & is.na(DATE_DECES_SRAP),
      # Assign day 1 of the following month (roll over to Jan of next year for December)
      if_else(
        MOIS_DECES_SRAP == 12,
        make_date(ANNEE_DECES_SRAP + 1L, 1L, 1L),
        make_date(ANNEE_DECES_SRAP, MOIS_DECES_SRAP + 1L, 1L)
      ),
      as.Date(NA)
    ),
    death_date = coalesce(DATE_DECES_SRAP, death_date_imputed),
    death      = if_else(!is.na(death_date), 1, 0))


## End-of-follow-up date ------------------------------------------------------
# Each participant's follow-up ends at whichever event occurs first:
#   1. CHSLD admission (censoring event in Aim 2; outcome of interest in Aim 3)
#   2. Death (censoring event in Aim 2; competing event in Aim 3)
#   3. Administrative censoring at 2016-12-31 (end of RAMQ data linkage period)

censoring_date <- as.Date("2016-12-31")

data <- data %>%
  mutate(
    date_end_fu = pmin(date_ltc, death_date, censoring_date, na.rm = TRUE),
    fu_years = as.numeric(date_end_fu - DAT_INTERVIEW_ESCC) / 365.25)

sum(data$fu_years < 0) #Check for negative follow-up times


# 7. MERGE CCHS QUESTIONNAIRE DATA --------------------------------------------
# The CCHS file contains survey responses (exposures and covariates). 
# A small number of participants completed the CCHS in more than one cycle.
# Join on NOINDIV_SRAP + ADM_YOI (year of interview) to guarantee covariate data come from the same cycle already selected in Section 4. 
# No two participants share the same 

data <- data %>%
  mutate(ADM_YOI = year(DAT_INTERVIEW_ESCC)) %>%
  left_join(cchs, by = c("NOINDIV_SRAP", "ADM_YOI")) %>%
  select(-ADM_YOI)


# 8. EXPOSURES ----------------------------------------------------------------
# Four social dimensions examined as exposures in Aims 2 & 3: gender, educational attainment, visible minority status, and place of residence.
# Reference categories (men, HS graduate, White, urban) are the groups historically associated with greater social privilege in the Canadian context.

#### Gender ####
# SEXE_SRAP is self-reported gender ("male" or "female") from CCHS data.

data <- data %>%
  mutate(
    gender = recode_factor(as.factor(SEXE_SRAP), F = "Women", M = "Men"),
    gender = relevel(gender, ref = "Men"))
round(prop.table(table(data$gender, useNA = "always")), 4) * 100


#### Education ####
# Education is derived in three sequential steps to minimise missingness.
# The outcome is a binary indicator: < high school vs. HS graduate or higher.
#
# Step 1: Primary derived variables
#   EDUDR04   
#   EHG2DVR3  
#   Both use: 1 = < secondary school graduation; 2+ = HS or higher; 9 = NA
#
# Step 2: EDU_2 (secondary indicator)
#   Asked only of respondents who completed Secondary 5 (EDU_1 == 3) or had missing primary education. Codes: 1 = has HS diploma, 2 = does not.
#
# Step 3: EDU_1 / EDU_3 (tertiary indicators)
#   EDU_1: highest secondary grade completed (1 = Sec 2 or less, 2 = Sec 3
#   EDU_3: completion of other (non-secondary) education; treated as HS equivalent.

data <- data %>%
  mutate(
    # Step 1: Primary derived variable
    education = case_when(
      EDUDR04 == 1  ~ 1,
      EDUDR04 >= 2  ~ 0,
      EHG2DVR3 == 1 ~ 1,
      EHG2DVR3 >= 2 ~ 0,
      TRUE          ~ NA_real_),
    # Step 2: HS diploma indicator
    education = case_when(
      !is.na(education) ~ education,
      EDU_2 == 1        ~ 0,
      EDU_2 == 2        ~ 1,
      TRUE              ~ NA_real_),
    # Step 3: Grade attainment
    education = case_when(
      !is.na(education) ~ education,
      EDU_1 == 3        ~ 0,
      EDU_3 == 1        ~ 0,
      EDU_3 == 2        ~ 1,
      TRUE              ~ NA_real_))

data$education <- recode_factor(as.factor(data$education), "0" = "HS graduate", "1" = "Less than HS")
round(prop.table(table(data$education, useNA = "always")), 4) * 100 #Missing data check


#### Visible minority status ####
# Used SDCDCGT (derived racial/ethnic origin) to classify participants as White (1) or visible minority / mixed race (2+).
#
# Indigenous respondents (SDCDABT == 1) are EXCLUDED from the cohort rather than classified as visible minorities. 
# Indigenous identity is a distinct social category with a different historical and political context, and collapsing it with visible minority status would be conceptually inappropriate and could mask differential patterns in health outcomes.

round(prop.table(table(data$SDCDABT, useNA = "ifany")), 4) * 100 #Check Indigenous identity

data <- data %>% filter(is.na(SDCDABT) | SDCDABT != 1)

round(prop.table(table(data$SDCDCGT, useNA = "ifany")), 4) * 100 #Check missing VM data

data <- data %>%
  mutate(visible_minority = case_when(
    SDCDCGT >= 2 ~ 1,
    SDCDCGT == 1 ~ 0,
    TRUE         ~ NA_real_)
  )

data$visible_minority <- recode_factor(as.factor(data$visible_minority), "0" = "White", "1" = "Visible minority")
round(prop.table(table(data$visible_minority, useNA = "ifany")), 4) * 100


#### Place of residence ####
# GEODUR2 classifies each participant's area of residence at the time of the CCHS interview (using Canadian Census data): 1 = population centre (urban), 2 = rural area.

round(prop.table(table(data$GEODUR2, useNA = "ifany")), 4) * 100
data$residence <- recode_factor(as.factor(ifelse(data$GEODUR2 == 2, 1, 0)), "0" = "Urban", "1" = "Rural")
round(prop.table(table(data$residence)), 4) * 100


# 9. COVARIATES ---------------------------------------------------------------
# Covariates enter the progressively conditioned models in three groups:
#   Design variables (all models)  
#   Health status (Model 2)        
#   Social resources (Model 3)     
# Immigrant status is not included in the main models and is used in sensitivity analyses only.

## Design variables (all models) ----------------------------------------------

#### Age ####
data$age <- data$age_baseline


#### Health region ####
# GEODHR4 identifies the participant's RSSS (régions sociosanitaires) at the time of the CCHS interview, using Statistics Canada geographic codes.

prop.table(table(data$GEODHR4, useNA = "always"))

data <- data %>%
  mutate(health_region = case_when(
    GEODHR4 == 2401 ~ "Bas-St-Laurent",
    GEODHR4 == 2402 ~ "Sag.Lac St-Jean",
    GEODHR4 == 2403 ~ "Capitale-Nationale",
    GEODHR4 == 2404 ~ "Mauricie/Ctr-Québec",
    GEODHR4 == 2405 ~ "Estrie",
    GEODHR4 == 2406 ~ "Montréal",
    GEODHR4 == 2407 ~ "Outaouais",
    GEODHR4 == 2408 ~ "Abitibi-Témiscamingue",
    GEODHR4 == 2409 ~ "Côte-Nord",
    GEODHR4 == 2410 ~ "Nord-du-Québec",
    GEODHR4 == 2411 ~ "Gaspésie/Îles-Madel.",
    GEODHR4 == 2412 ~ "Chaudière-Appalaches",
    GEODHR4 == 2413 ~ "Laval",
    GEODHR4 == 2414 ~ "Lanaudière",
    GEODHR4 == 2415 ~ "Laurentides",
    GEODHR4 == 2416 ~ "Montérégie",
    TRUE            ~ NA_character_))
                          
                          
#### CCHS Wave ####
table(data$CYCLE_ENQUETE_ESCC)
data$cchs_wave <- as.factor(data$CYCLE_ENQUETE_ESCC)


## Health status (Model 2) ----------------------------------------------------

#### Self-rated health ####
# GEN_01: 1 = Excellent / 2 = Very good / 3 = Good / 4 = Fair / 5 = Poor
round(prop.table(table(data$GEN_01, useNA = "always")), 4) * 100 #Missing data for 33 (0.14%) respondents

data <- data %>%
  mutate(
    srh = case_when(
      GEN_01 == 1   ~ "Excellent",
      GEN_01 == 2   ~ "Very good",
      GEN_01 == 3   ~ "Good",
      GEN_01 == 4   ~ "Fair",
      GEN_01 == 5   ~ "Poor",
      TRUE          ~ NA_character_),
    srh = factor(srh, levels = c("Excellent", "Very good", "Good", "Fair", "Poor")))


#### Comorbidity index ####
# Combined Charlson
# The SCH approach is preferred for use as a continuous variable because it has better mathematical properties than the original additive Charlson or Elixhauser indices.

round(prop.table(table(data$COMBCI_SCH_CIM9_1AN, useNA = "always")), 4) * 100
data$cci <- data$COMBCI_SCH_CIM9_1AN


## Social resources (Model 3) -------------------------------------------------

#### Marital status ####
# DHH_MS: 1 = Married / 2 = Common law / 3 = Widowed / 4 = Separated / 5 = Divorced / 6 = Never married

round(prop.table(table(data$DHH_MS, useNA = "always")), 4) * 100 #Missing data for 9 (0.04%) of respondents

data <- data %>%
  mutate(
    marital_status = case_when(
      DHH_MS <= 2          ~ "Married", # Married or common-law
      DHH_MS == 3          ~ "Widowed",
      DHH_MS == 4 | DHH_MS == 5 ~ "Divorced", # Divorced or separated
      DHH_MS == 6          ~ "Never married",
      TRUE                 ~ NA_character_),
    marital_status = factor(marital_status, levels = c("Married", "Widowed", "Divorced", "Never married")))


#### Living arrangements ####
# DHHDLVG: 1 = Alone / 2 = With others (not spouse/children/parent) / 3 = With spouse / 4 = With spouse and kids / 5 = With kids / 6-9 = With parents (various) / 10 = Other
#
# Distinguished three arrangements reflecting distinct caregiving and social support contexts in later life:
#   Spouse — lives with spouse or partner (reference)
#   Alone  — lives alone
#   Others — lives with others (children, siblings, other family, non-family)

round(prop.table(table(data$DHHDLVG, useNA = "always")), 4) * 100 #Missing data for 24 (0.10%) of respondents

data <- data %>%
  mutate(
    living_arrangements = case_when(
      DHHDLVG == 3                              ~ "Spouse",
      DHHDLVG == 1                              ~ "Alone",
      DHHDLVG %in% c(2, 4, 5, 6, 7, 8, 9, 10)   ~ "Others",
      TRUE                                      ~ NA_character_),
    living_arrangements = factor(living_arrangements, levels = c("Spouse", "Alone", "Others")))


## Sensitivity analyses only --------------------------------------------------

#### Immigrant status ####
# Not included in the main models: conditioning on immigrant status would account for part of the total association between visible minority status and the outcomes.
# Derived here for use in sensitivity analyses only.
#   SDCFIMM  — 2007–2014 (1 = immigrant, 2 = non-immigrant)
#   SDCDVIMM — 2015–2016 (1 = immigrant, 2 = non-immigrant)

round(prop.table(table(data$SDCFIMM,  useNA = "always")), 4) * 100
round(prop.table(table(data$SDCDVIMM, useNA = "always")), 4) * 100

data <- data %>%
  mutate(
    immigrant = case_when(
      SDCFIMM == 2 | SDCDVIMM == 2     ~ "No",
      SDCFIMM == 1 | SDCDVIMM == 1     ~ "Yes",
      TRUE                             ~ NA_character_),
    immigrant = factor(immigrant, levels = c("No", "Yes")))
round(prop.table(table(data$immigrant, useNA = "always")), 4) * 100


## Missing data checks and complete case exclusion ----------------------------

# Variables not included in the complete case filter below (all should be 0; any missing values would be dropped silently by the regression models)
sum(is.na(data$residence))
sum(is.na(data$cci))
sum(is.na(data$health_region))
sum(is.na(data$cchs_wave))

#### Complete case exclusion ####
# Respondents with missing data on any exposure or covariate are excluded.
# Immigrant status is retained in this filter although it is used in sensitivity analyses only, so that the main and sensitivity analyses are estimated on the same sample.
# Before the exclusion, the number of eligible respondents, the number excluded, and the number missing each variable are saved (complete_case_exclusion.rds)
# for the descriptive statistics scripts, overall (all cycles) and for the 2007–2014 cycles that form the primary sample.

cc_vars     <- c("education", "visible_minority", "srh", "marital_status", "living_arrangements", "immigrant")
cycles_0714 <- c("2007-2008", "2009-2010", "2011-2012", "2013-2014")

# Raw CCHS survey weights (WTS_S_ajust) for the 2007–2014 cycles, joined here so that the weighted share of excluded respondents can be reported.
# Only weighted percentages are derived from these raw weights (any rescaling constant cancels). The pooled and rescaled weights used in the analyses
# are derived in Section 13 on the analytic sample. Respondents from the 2015–2016 cycle have no compatible weight.
raw_weights <- bind_rows(
  weights0708 %>% mutate(CYCLE_ENQUETE_ESCC = "2007-2008"),
  weights0910 %>% mutate(CYCLE_ENQUETE_ESCC = "2009-2010"),
  weights1112 %>% mutate(CYCLE_ENQUETE_ESCC = "2011-2012"),
  weights1314 %>% mutate(CYCLE_ENQUETE_ESCC = "2013-2014")) %>%
  select(noindiv_srap, CYCLE_ENQUETE_ESCC, WTS_raw = WTS_S_ajust)

cc_data <- data %>%
  select(NOINDIV_SRAP, CYCLE_ENQUETE_ESCC, cchs_wave, all_of(cc_vars)) %>%
  left_join(raw_weights, by = c("NOINDIV_SRAP" = "noindiv_srap", "CYCLE_ENQUETE_ESCC" = "CYCLE_ENQUETE_ESCC"))

nrow(cc_data) == nrow(data)                                      # Should be TRUE (the join did not duplicate rows)
sum(is.na(cc_data$WTS_raw[cc_data$cchs_wave %in% cycles_0714]))  # Should be 0 (every 2007–2014 respondent has a weight)

# One row per sample: eligible N, excluded N, retained N, N missing each variable, and (2007–2014 only) the weighted percentages
cc_summary <- function(d, label, weighted) {
  complete <- complete.cases(d[, cc_vars])
  out <- data.frame(Sample = label, N_eligible = nrow(d), N_excluded = sum(!complete), N_retained = sum(complete))
  for (v in cc_vars) out[[paste0("missing_", v)]] <- sum(is.na(d[[v]]))
  out$W_pct_excluded <- if (weighted) 100 * sum(d$WTS_raw[!complete]) / sum(d$WTS_raw) else NA_real_
  for (v in cc_vars) out[[paste0("W_pct_missing_", v)]] <- if (weighted) 100 * sum(d$WTS_raw[is.na(d[[v]])]) / sum(d$WTS_raw) else NA_real_
  out
}

complete_case_exclusion <- bind_rows(
  cc_summary(cc_data,                                           "CCHS 2007-2016 (all cycles)",     weighted = FALSE),
  cc_summary(cc_data[cc_data$cchs_wave %in% cycles_0714, ],     "CCHS 2007-2014 (primary sample)", weighted = TRUE))

complete_case_exclusion
saveRDS(complete_case_exclusion, file.path(OUTPUT_DIR, "complete_case_exclusion.rds"))
rm(raw_weights, cc_data)

data <- data %>% filter(!is.na(education), !is.na(visible_minority), !is.na(srh), !is.na(marital_status), !is.na(living_arrangements), !is.na(immigrant))


# 10. AIM 2 OUTCOME IDENTIFICATION: ACSC ED VISITS & HOSPITALIZATIONS ---------

outcome_IDs <- data %>%
  select(NOINDIV_SRAP, DAT_INTERVIEW_ESCC, date_end_fu)


## ACSC emergency department visits (ICD-9) -----------------------------------

# Filter to ED visits (TYPE_ETAB: 0X7), de-duplicate per ID + date + diagnosis
med_ed <- med.serv %>%
  arrange(NOINDIV_SRAP, DATESERVICE, SMOD_COD_DIAGN_PRIMR) %>%
  filter(TYPE_ETAB == "0X7") %>%
  distinct(NOINDIV_SRAP, DATESERVICE, SMOD_COD_DIAGN_PRIMR, .keep_all = TRUE) %>%
  select(NOINDIV_SRAP, DATESERVICE, SMOD_COD_DIAGN_PRIMR)

table(nchar(med_ed$SMOD_COD_DIAGN_PRIMR), useNA = "always") #Check diagnosis code length (codes recorded with 3 characters cannot match the 4-character ACSC codes below)

# Restrict to cohort follow-up window
med65 <- inner_join(outcome_IDs, med_ed, by = "NOINDIV_SRAP") %>%
  filter(DATESERVICE >= DAT_INTERVIEW_ESCC,
         DATESERVICE <= date_end_fu)

# Flag 15 ACSC condition groups (ICD-9)
med65 <- med65 %>%
  mutate(
    ast_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("493"), 1L, 0L),
    chf_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("428") |
                           substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("3989", "5184"), 1L, 0L),
    copd_9     = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("490", "491", "492", "494", "496", "466"), 1L, 0L),
    dia_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("2500", "2501", "2502", "2503", "2508", "2510", "2512", "7902"), 1L, 0L),
    hyperten_9 = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("402") |
                           substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("4010", "4019", "4031", "4039", "4041", "4049"), 1L, 0L),
    ang_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("411", "413"), 1L, 0L),
    seiz_9     = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("345") |
                           substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("7803"), 1L, 0L),
    hypoten_9  = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("458"), 1L, 0L),
    dehyd_9    = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("584") |
                           substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("2761", "2765", "2768", "5888", "5889"), 1L, 0L),
    pneu_9     = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("480", "481", "482", "483", "485", "486") |
                           substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("5070"), 1L, 0L),
    uti_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("601") |
                           substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("5901", "5908", "5909", "5950", "5951", "5952", "5954", "5958", "5959", "5970", "5990"), 1L, 0L),
    fec_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("5603", "5640"), 1L, 0L),
    skin_9     = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("7070", "7071", "7078", "7079"), 1L, 0L),
    weight_9   = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 4) %in% c("7832", "7833"), 1L, 0L),
    nut_9      = if_else(substr(SMOD_COD_DIAGN_PRIMR, 1, 3) %in% c("260", "261", "262", "263", "268"), 1L, 0L),
    acsc_med   = if_else(rowSums(across(ast_9:nut_9)) > 0, 1L, 0L))

# Condition-level counts
ed_flag_vars <- c(
  "ast_9", "chf_9", "copd_9", "dia_9", "hyperten_9",
  "ang_9", "seiz_9", "hypoten_9", "dehyd_9", "pneu_9",
  "uti_9", "fec_9", "skin_9", "weight_9", "nut_9")

# Short labels follow the condition names in the supplementary table of ICD codes
condition_labels <- c(
  "Asthma", "CHF", "COPD", "Diabetes", "Hypertension",
  "Angina", "Seizures", "Hypotension", "Dehydration", "Pneumonia",
  "UTI", "Constipation", "Skin ulcers", "Weight loss", "Nutritional deficiency")

med65 %>%
  summarise(across(all_of(ed_flag_vars), sum)) %>%
  pivot_longer(everything(), names_to = "flag", values_to = "n") %>%
  mutate(condition = condition_labels, pct = round(n / sum(med65$acsc_med) * 100, 1)) %>%
  select(condition, n, pct) %>%
  bind_rows(tibble(condition = "TOTAL", n = sum(med65$acsc_med), pct = 100)) %>%
  print(n = 16)


# Person-level counts
med65_count <- med65 %>%
  group_by(NOINDIV_SRAP) %>%
  summarise(acsc_med_count = sum(acsc_med)) %>%
  mutate(acsc_med_bin = ifelse(acsc_med_count > 0, 1, 0))

data <- left_join(data, med65_count, by = "NOINDIV_SRAP")
prop.table(table(data$acsc_med_bin, useNA = "always")) * 100


## ACSC hospitalizations (ICD-10) --------------------------------------

# Filter hospital stays: exclude day surgeries (27) and post-mortem (29)
hosp_filtered <- hosp %>%
  arrange(NOINDIV_SRAP, NO_SEQ_SEJ_HOSP) %>%
  filter(TYPE_SOINS_SEJ_HOSP != "27" & TYPE_SOINS_SEJ_HOSP != "29")

# Primary diagnoses only
hosp_diag_primary <- hosp.diag %>%
  arrange(NOINDIV_SRAP, NO_SEQ_SEJ_HOSP, NO_SEQ_DIAGNOSTIC) %>%
  filter(TYP_DIAGN_SEJ_HOSP == "P")

# Check that the stay number is unique across participants and that each stay has a single primary diagnosis (both should be 0)
sum(duplicated(hosp_filtered$NO_SEQ_SEJ_HOSP))
sum(duplicated(hosp_diag_primary$NO_SEQ_SEJ_HOSP))

# Merge hospital stays with diagnoses
# Origin and destination codes are retained to identify transfers between hospitals below
hosp_merged <- hosp_filtered %>%
  select(NOINDIV_SRAP, NO_SEQ_SEJ_HOSP, DAT_ADMIS_SEJ_HOSP, DAT_DEPAR_SEJ_HOSP, TYPE_SOINS_SEJ_HOSP, NBR_JR_SEJ_HOSP,
         TYP_LIEU_SEJ_HOSP_PROVE, TYP_LIEU_SEJ_HOSP_DESTI) %>%
  left_join(
    hosp_diag_primary %>% select(NO_SEQ_SEJ_HOSP, NO_SEQ_SYS_CLA, COD_DIAGN_MDCAL_CLINQ),
    by = "NO_SEQ_SEJ_HOSP")

nrow(hosp_merged) == nrow(hosp_filtered) #Should be TRUE (the merge does not duplicate stays)

# Identify transfers between hospitals
# Each MED-ÉCHO record is one stay in one hospital, so a participant transferred between hospitals during the same episode of care has two (or more) records.
# A stay is flagged as a transfer if it begins on the day of, or the day after, the participant's previous discharge AND either its origin or the previous stay's destination is another acute care hospital:
#   1 = Centre hospitalier de soins généraux et spécialisés (in-province)
#   9 = Centre hospitalier de soins de courte durée (out-of-province)
# Stays beginning within one day of a previous discharge with any other origin (e.g. home) are treated as readmissions and counted as separate events.
hosp_stays <- inner_join(outcome_IDs, hosp_merged, by = "NOINDIV_SRAP") %>%
  arrange(NOINDIV_SRAP, DAT_ADMIS_SEJ_HOSP, DAT_DEPAR_SEJ_HOSP) %>%
  group_by(NOINDIV_SRAP) %>%
  mutate(
    gap_days = as.numeric(DAT_ADMIS_SEJ_HOSP - lag(DAT_DEPAR_SEJ_HOSP)),
    transfer = if_else(
      !is.na(gap_days) & gap_days <= 1 &
        (as.numeric(TYP_LIEU_SEJ_HOSP_PROVE) %in% c(1, 9) | lag(as.numeric(TYP_LIEU_SEJ_HOSP_DESTI)) %in% c(1, 9)),
      1L, 0L)) %>%
  ungroup()

table(hosp_stays$transfer) #Stays flagged as transfers (all diagnoses, before restricting to follow-up)

# Restrict to cohort follow-up window and to the first stay of each episode of care
# Transfer stays are removed so that each episode is counted once and classified by the primary diagnosis of its first stay (the reason for the initial admission).
hosp65 <- hosp_stays %>%
  filter(transfer == 0) %>%
  filter(DAT_ADMIS_SEJ_HOSP >= DAT_INTERVIEW_ESCC,
         DAT_ADMIS_SEJ_HOSP <= date_end_fu)

prop.table(table(hosp65$NO_SEQ_SYS_CLA))  # Should be 100% ICD-10

# Flag 15 ACSC condition groups (older-adult definition)
hosp65 <- hosp65 %>%
  mutate(
    ast_10      = if_else(NO_SEQ_SYS_CLA == "1" & substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("J450", "J451", "J458", "J459"), 1L, 0L),
    chf_10      = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("I50", "J81") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("I110", "I130", "I132")), 1L, 0L),
    copd_10     = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("J40", "J41", "J42", "J43", "J44", "J47") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("J209")), 1L, 0L),
    dia_10      = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("E15") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("E100", "E101", "E109", "E110", "E111", "E119", "E130", "E131", "E139", "E140", "E141", "E149", "E162", "R730") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 5) %in% c("E1063", "E1064", "E1163", "E1164", "E1363", "E1364", "E1463", "E1464")), 1L, 0L),
    hyperten_10 = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("I10", "I12") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("I119", "I131", "I139")), 1L, 0L),
    ang_10      = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("I200", "I201", "I208", "I209", "I240", "I248", "I249") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 5) %in% c("I2382")), 1L, 0L),
    seiz_10     = if_else(NO_SEQ_SYS_CLA == "1" & substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("G40", "G41", "R56"), 1L, 0L),
    hypoten_10  = if_else(NO_SEQ_SYS_CLA == "1" & substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("I95"), 1L, 0L),
    dehyd_10    = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("N17") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("E860", "E868", "E871", "E876", "N258", "N259")), 1L, 0L),
    pneu_10     = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("J12", "J13", "J14", "J15", "J16") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("J180", "J181", "J189", "J690", "A481")), 1L, 0L),
    uti_10      = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("N10", "N12", "N16", "N37", "N41", "N51") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("N159", "N300", "N301", "N302", "N308", "N309", "N340", "N351", "N390")), 1L, 0L),
    fec_10      = if_else(NO_SEQ_SYS_CLA == "1" & substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("K564", "K590"), 1L, 0L),
    skin_10     = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 3) %in% c("L89", "L97") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("L984")), 1L, 0L),
    weight_10   = if_else(NO_SEQ_SYS_CLA == "1" & substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("R628", "R633", "R634", "R636"), 1L, 0L),
    nut_10      = if_else(NO_SEQ_SYS_CLA == "1" & (substr(COD_DIAGN_MDCAL_CLINQ, 1, 2) %in% c("E4") |
                                                     substr(COD_DIAGN_MDCAL_CLINQ, 1, 4) %in% c("E550", "E643")), 1L, 0L),
    acsc_hosp   = if_else(rowSums(across(ast_10:nut_10)) > 0, 1L, 0L))

# Condition-level counts
hosp_flag_vars <- c(
  "ast_10", "chf_10", "copd_10", "dia_10", "hyperten_10",
  "ang_10", "seiz_10", "hypoten_10", "dehyd_10", "pneu_10",
  "uti_10", "fec_10", "skin_10", "weight_10", "nut_10")

hosp65 %>%
  summarise(across(all_of(hosp_flag_vars), sum)) %>%
  pivot_longer(everything(), names_to = "flag", values_to = "n") %>%
  mutate(condition = condition_labels, pct = round(n / sum(hosp65$acsc_hosp) * 100, 1)) %>%
  select(condition, n, pct) %>%
  bind_rows(tibble(condition = "TOTAL", n = sum(hosp65$acsc_hosp), pct = 100)) %>%
  print(n = 16)


sum(hosp65$acsc_hosp) #Total ACSC hospitalizations after removing transfers (5,212 before)


# Person-level counts
hosp65_count <- hosp65 %>%
  group_by(NOINDIV_SRAP) %>%
  summarise(acsc_hosp_count = sum(acsc_hosp)) %>%
  mutate(acsc_hosp_bin = ifelse(acsc_hosp_count > 0, 1, 0))

data <- left_join(data, hosp65_count, by = "NOINDIV_SRAP")
prop.table(table(data$acsc_hosp_bin, useNA = "always")) * 100


## Fill NAs with 0 for participants with no events ---------------------

data <- data %>%
  mutate(across(c(acsc_hosp_count, acsc_hosp_bin, acsc_med_count, acsc_med_bin),
                ~ replace_na(., 0)))


# 11. AIM 3 OUTCOME IDENTIFICATION: ADMISSIONS TO LTC --------------------

# Three-level outcome for the time-to-CHSLD competing risks analysis:
#   1 = CHSLD admission (event of interest)
#   2 = Death without CHSLD admission (competing event)
#   0 = Censored (survived to end of follow-up without either event)

data <- data %>%
  mutate(
    ltc_competing = case_when(
      ltc_admission == 1              ~ 1,
      ltc_admission == 0 & death == 1 ~ 2,
      TRUE                            ~ 0))

table(data$ltc_competing, useNA = "always")
round(prop.table(table(data$ltc_competing)), 4) * 100


## Age-scale survival time ----------------------------------------------
# cause-specific Cox and Fine-Gray and models use age as the time scale.
#   age_start = exact age at CCHS interview (same as age_baseline)
#   age_end   = exact age at event or censoring

data <- data %>%
  mutate(
    age_start = age_baseline,
    age_end   = time_length(difftime(date_end_fu, dob), "years"))

sum(data$age_end < data$age_start) #Verify no negative follow-up on the age scale


# 12. CREATE OUTPUT COHORTS ---------------------------------------------------

CYCLES_0714 <- c("2007-2008", "2009-2010", "2011-2012", "2013-2014")

## Unweighted 2007–2016 cohort (sensitivity analyses)
# Adds respondents from the 2015–2016 CCHS cycle. Used to test whether primary findings hold when CCHS respondents from the later cycle are included, despite reduced follow-up time for those participants.
cohort_0716 <- data

## Unweighted 2007–2014 cohort (descriptive analyses)
# Subset used for Table 1 and other descriptive work.
cohort_0714 <- data %>% filter(CYCLE_ENQUETE_ESCC %in% CYCLES_0714)
cohort_0714$cchs_wave <- droplevels(cohort_0714$cchs_wave)


# 13. SURVEY WEIGHTS (primary 2007–2014 cohort) --------------------------------
# The CCHS uses a complex stratified multi-stage sampling design. To obtain population-representative estimates, analyses must account for unequal selection probabilities using survey weights.
#
# Four CCHS cycles (2007–2014) are pooled to increase sample size and statistical power compared to a single wave.
# This requires dividing weights by the number of cycles (k = 4) so the weighted sample represents one cross-section of the Quebec population rather than four (Thomas & Wannell, 2009).

k_cycles <- 4

# Combine per-cycle weight files, tagging each with its cycle identifier.
# A small number of individuals participated in more than one CCHS cycle and will therefore have two rows after bind_rows(). 
# The subsequent left_join() matches on BOTH NOINDIV_SRAP and CYCLE_ENQUETE_ESCC to ensure each participant receives the correct cycle-specific weight.
weights <- bind_rows(
  weights0708 %>% mutate(CYCLE_ENQUETE_ESCC = "2007-2008"),
  weights0910 %>% mutate(CYCLE_ENQUETE_ESCC = "2009-2010"),
  weights1112 %>% mutate(CYCLE_ENQUETE_ESCC = "2011-2012"),
  weights1314 %>% mutate(CYCLE_ENQUETE_ESCC = "2013-2014"))

# Bootstrap replication weights (BSW_ajust1–500) are used for variance estimation.
# These were derived by Statistics Canada to account for the complex survey design, and are preferable to linearisation methods for non-linear estimators (e.g. hurdle models).
cohort_0714w <- cohort_0714 %>%
  left_join(weights,
            by = c("NOINDIV_SRAP"       = "noindiv_srap",
                   "CYCLE_ENQUETE_ESCC" = "CYCLE_ENQUETE_ESCC")) %>%
  mutate(
    WTS_pooled = WTS_S_ajust / k_cycles,
    across(starts_with("BSW_ajust"), ~ .x / k_cycles))

# Check weight distribution
hist(cohort_0714w$WTS_pooled, breaks = 50, main = "Weight Distribution")
quantile(cohort_0714w$WTS_pooled, probs = c(0.01, 0.05, 0.95, 0.99, 1))

# Rescale weights (mean = 1)
# All weights (main and all 500 bootstrap replicates) are divided by the same constant (mean of WTS_pooled). 
# This preserves the variance structure across replicates while improving numerical convergence in hurdle models.
mean_wts <- mean(cohort_0714w$WTS_pooled)

cohort_0714w <- cohort_0714w %>%
  mutate(
    WTS_scaled = WTS_pooled / mean_wts,
    across(starts_with("BSW_ajust"),
           ~ .x / mean_wts,
           .names = "{.col}_scaled")) %>%
  # Drop the 500 unscaled replicate weights to reduce memory use (only the scaled versions are used in analyses)
  select(-matches("^BSW_ajust[0-9]+$"))

# Verify scaling
cat("Scaled weight range:", range(cohort_0714w$WTS_scaled), "\n")
cat("Scaled weight mean:", mean(cohort_0714w$WTS_scaled), "\n") # Should be 1


## Create survey design object ------------------------------------------------
# svrepdesign() incorporates the main weight and 500 bootstrap replicate weights into a single object. 
# All subsequent survey:: functions (svymean, svyglm, etc.) automatically use this design for variance estimation.
#
# Options:
#   survey.lonely.psu = "adjust"     — centres any lone PSU strata to avoid variance estimation errors
#   survey.replicates.mse = TRUE     — uses MSE-based variance formula for bootstrap replicates (recommended by Statistics Canada for CCHS weights)

options(survey.lonely.psu = "adjust")

# Check repweights regex
sum(grepl("BSW_ajust[0-9]+_scaled", names(cohort_0714w)))  # Should be 500

survey.design <- svrepdesign(
  data             = cohort_0714w,
  weights          = ~ WTS_scaled,
  repweights       = "BSW_ajust[0-9]+_scaled", # Matches BSW_ajust1_scaled 
  type             = "bootstrap",
  combined.weights = TRUE,
  mse              = TRUE)


# 14. SAVE OUTPUTS ------------------------------------------------------------

saveRDS(survey.design, file.path(OUTPUT_DIR, "cohort_0714_weighted.rds"))
saveRDS(cohort_0714,   file.path(OUTPUT_DIR, "cohort_0714.rds"))
saveRDS(cohort_0716,   file.path(OUTPUT_DIR, "cohort_0716.rds"))

# Event-level ACSC data (for condition-level breakdowns in descriptive statistics)
saveRDS(hosp65, file.path(OUTPUT_DIR, "hosp65_events.rds"))
saveRDS(med65,  file.path(OUTPUT_DIR, "med65_events.rds"))


# Name: ADCDR
#
# Label: Clinical Dementia Rating Analysis Dataset
#
# Input: adsl, rs

library(admiral)
library(admiralneuro)
library(pharmaversesdtm) # Contains example datasets from the CDISC pilot project
library(dplyr)
library(lubridate)
library(stringr)

# Define project options/variables ----
# Use the admiral option functionality to store subject key variables in one
# place (note: `subject_keys` defaults to STUDYID and USUBJID)
set_admiral_options(subject_keys = exprs(STUDYID, USUBJID))

# Load source datasets ----

# Use e.g. `haven::read_sas()` to read in .sas7bdat, or other suitable functions
# as needed and assign to the variables below.
# For illustration purposes read in pharmaversesdtm and admiralneuro neuro test data
rs <- pharmaversesdtm::rs_neuro
adsl <- admiralneuro::adsl_neuro

# When SAS datasets are imported into R using haven::read_sas(), missing
# character values from SAS appear as "" characters in R, instead of appearing
# as NA values. Further details can be obtained via the following link:
# https://pharmaverse.github.io/admiral/articles/admiral.html#handling-of-missing-values # nolint
rs <- convert_blanks_to_na(rs)
adsl <- convert_blanks_to_na(adsl)

# Lookup tables ----

# Assign PARAMCD, PARAM, and PARAMN for the six CDR box scores
param_lookup <- tibble::tribble(
  ~RSTESTCD, ~PARAMCD, ~PARAM, ~PARAMN,
  "CDR0101", "CDRMEM", "Clinical Dementia Rating - Memory", 1,
  "CDR0102", "CDRORI", "Clinical Dementia Rating - Orientation", 2,
  "CDR0103", "CDRJPS", "Clinical Dementia Rating - Judgment and Problem Solving", 3,
  "CDR0104", "CDRCA", "Clinical Dementia Rating - Community Affairs", 4,
  "CDR0105", "CDRHH", "Clinical Dementia Rating - Home and Hobbies", 5,
  "CDR0106", "CDRPC", "Clinical Dementia Rating - Personal Care", 6
)
attr(param_lookup$RSTESTCD, "label") <- "RS Assessment Short Name"

# Global CDR category labels per the Knight ADRC CDR Scoring Table:
# https://knightadrc.wustl.edu/professionals-clinicians/cdr-dementia-staging-instrument/cdr-scoring-table/ # nolint
cdrgs_lookup <- tibble::tribble(
  ~AVAL, ~AVALC_GS,
  0, "Normal",
  0.5, "Very Mild Dementia",
  1, "Mild Dementia",
  2, "Moderate Dementia",
  3, "Severe Dementia"
)

# Derivations ----

# Get list of ADSL vars required for derivations
adsl_vars <- exprs(TRTSDT, TRTEDT, TRT01A, TRT01P)

adcdr <- rs %>%
  ## Keep CDR box score records ----
  # Records not done for the whole instrument (RSTESTCD = "RSALL") carry no result
  # and are not mapped to a parameter.
  filter(RSCAT == "CDR", RSTESTCD %in% param_lookup$RSTESTCD) %>%
  ## Join ADSL with RS (need TRTSDT for ADY derivation) ----
  derive_vars_merged(
    dataset_add = adsl,
    new_vars = adsl_vars,
    by_vars = get_admiral_option("subject_keys")
  ) %>%
  ## Calculate ADT, ADY ----
  derive_vars_dt(
    new_vars_prefix = "A",
    dtc = RSDTC
  ) %>%
  derive_vars_dy(reference_date = TRTSDT, source_vars = exprs(ADT))

adcdr <- adcdr %>%
  ## Add PARAMCD, PARAM and PARAMN ----
  derive_vars_merged_lookup(
    dataset_add = param_lookup,
    new_vars = exprs(PARAMCD, PARAM, PARAMN),
    by_vars = exprs(RSTESTCD)
  ) %>%
  ## Calculate AVAL and AVALC ----
  # AVAL holds the box score from RSSTRESN. AVALC holds the CDR category text
  # (e.g. "Moderate") from RSORRES, following admiralophtha's ADVFQ template:
  # RSSTRESC holds the score and would duplicate AVAL. AVALC is one-to-one with
  # AVAL within PARAMCD, per ADaMIG, and supports shift tables (BASEC to AVALC).
  mutate(
    AVAL = RSSTRESN,
    AVALC = RSORRES
  )

## CDR-specific derivations ----
# CDR Sum of Boxes and Global CDR may be supplied on the CRF or by a vendor
# (RSTESTCD = "CDR0107" and "CDR0108"). In that case, map them like the box
# scores above instead of deriving them. If they are supplied for some visits
# only and derived for the rest, populate DTYPE on the derived records.
# Derived parameters as below do not need DTYPE.

# Variables carried to the derived records
keep_vars <- c(adsl_vars, exprs(VISIT, VISITNUM, ADT, ADY))

### Derive CDR Sum of Boxes (CDRSB) ----
# Sum of the six box scores; missing if any box score is missing.
adcdr <- adcdr %>%
  derive_summary_records(
    dataset_add = adcdr,
    by_vars = c(get_admiral_option("subject_keys"), keep_vars),
    filter_add = PARAMCD %in% c("CDRMEM", "CDRORI", "CDRJPS", "CDRCA", "CDRHH", "CDRPC"),
    set_values_to = exprs(
      AVAL = if (n() == 6) sum(AVAL) else NA_real_,
      PARAMCD = "CDRSB",
      PARAM = "Clinical Dementia Rating - Sum of Boxes",
      PARAMN = 7
    )
  )

### Derive CDR Global Score (CDRGS) ----
# Washington University scoring rules (Morris, 1993), see ?compute_cdrgs.
# A record is only derived when all six box scores are present at the visit.
adcdr <- adcdr %>%
  derive_param_computed(
    by_vars = c(get_admiral_option("subject_keys"), keep_vars),
    parameters = c("CDRMEM", "CDRORI", "CDRJPS", "CDRCA", "CDRHH", "CDRPC"),
    set_values_to = exprs(
      AVAL = compute_cdrgs(
        memory = AVAL.CDRMEM,
        orientation = AVAL.CDRORI,
        judgment = AVAL.CDRJPS,
        community = AVAL.CDRCA,
        home = AVAL.CDRHH,
        personal_care = AVAL.CDRPC
      ),
      PARAMCD = "CDRGS",
      PARAM = "Clinical Dementia Rating - Global Score",
      PARAMN = 8
    )
  )

### Add Global CDR category to AVALC ----
# CDRSB has no categorical interpretation, so its AVALC stays missing.
adcdr <- adcdr %>%
  left_join(cdrgs_lookup, by = "AVAL") %>%
  mutate(AVALC = if_else(PARAMCD == "CDRGS", AVALC_GS, AVALC)) %>%
  select(-AVALC_GS)

## Get visit info ----
# See also the "Visit and Period Variables" vignette
# (https://pharmaverse.github.io/admiral/articles/visits_periods.html#visits)
adcdr <- adcdr %>%
  mutate(
    AVISIT = case_when(
      str_detect(VISIT, "SCREEN|UNSCHED|RETRIEVAL|AMBUL") ~ NA_character_,
      !is.na(VISIT) ~ str_to_title(VISIT),
      TRUE ~ NA_character_
    ),
    AVISITN = as.numeric(case_when(
      VISIT == "BASELINE" ~ "0",
      str_detect(VISIT, "WEEK") ~ str_trim(str_replace(VISIT, "WEEK", "")),
      TRUE ~ NA_character_
    )),
    BASETYPE = "LAST"
  )

## Calculate ONTRTFL ----
adcdr <- adcdr %>%
  derive_var_ontrtfl(
    start_date = ADT,
    ref_start_date = TRTSDT,
    ref_end_date = TRTEDT,
    filter_pre_timepoint = toupper(AVISIT) == "BASELINE" # Observations as not on-treatment
  )

### Derive Baseline flags ----

### Calculate ABLFL ----
adcdr <- adcdr %>%
  restrict_derivation(
    derivation = derive_var_extreme_flag,
    args = params(
      new_var = ABLFL,
      by_vars = c(get_admiral_option("subject_keys"), exprs(BASETYPE, PARAMCD)),
      order = exprs(ADT, VISITNUM),
      mode = "last"
    ),
    filter = (!is.na(AVAL) & ADT <= TRTSDT & !is.na(BASETYPE))
  )

## Derive visit flags ----

### ANL01FL: Flag last result within a visit (baseline and on-treatment records) ----
adcdr <- adcdr %>%
  restrict_derivation(
    derivation = derive_var_extreme_flag,
    args = params(
      new_var = ANL01FL,
      by_vars = c(get_admiral_option("subject_keys"), exprs(PARAMCD, AVISIT)),
      order = exprs(ADT, AVAL),
      mode = "last"
    ),
    filter = !is.na(AVISITN) & (ONTRTFL == "Y" | ABLFL == "Y")
  ) %>%
  ### ANL02FL: Flag last result within a PARAMCD (baseline and on-treatment) ----
  restrict_derivation(
    derivation = derive_var_extreme_flag,
    args = params(
      new_var = ANL02FL,
      by_vars = c(get_admiral_option("subject_keys"), exprs(PARAMCD, ABLFL)),
      order = exprs(ADT),
      mode = "last"
    ),
    filter = !is.na(AVISITN) & (ONTRTFL == "Y" | ABLFL == "Y")
  )

## Derive baseline information ----

### Calculate BASE ----
adcdr <- adcdr %>%
  derive_var_base(
    by_vars = c(get_admiral_option("subject_keys"), exprs(PARAMCD, BASETYPE)),
    source_var = AVAL,
    new_var = BASE
  ) %>%
  ### Calculate BASEC ----
  derive_var_base(
    by_vars = c(get_admiral_option("subject_keys"), exprs(PARAMCD, BASETYPE)),
    source_var = AVALC,
    new_var = BASEC
  ) %>%
  ### Calculate CHG for post-baseline records ----
  # The decision on how to populate pre-baseline and baseline values of CHG is left as a user choice
  restrict_derivation(
    derivation = derive_var_chg,
    filter = AVISITN > 0
  ) %>%
  ### Calculate PCHG for post-baseline records ----
  # How to populate pre-baseline and baseline values of PCHG is left to producer choice
  restrict_derivation(
    derivation = derive_var_pchg,
    filter = AVISITN > 0
  )

## Assign ASEQ ----
adcdr <- adcdr %>%
  derive_var_obs_number(
    new_var = ASEQ,
    by_vars = get_admiral_option("subject_keys"),
    order = exprs(PARAMN, ADT, AVISITN, VISITNUM),
    check_type = "error"
  )

# Final Steps, Select final variables and Add labels ----
# This process will be based on your metadata, no example given for this reason

admiralneuro_adcdr <- adcdr

# Save output ----

# Change to whichever directory you want to save the dataset in
dir <- tools::R_user_dir("admiralneuro_templates_data", which = "cache")

if (!file.exists(dir)) {
  # Create the folder
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
}
save(admiralneuro_adcdr, file = file.path(dir, "adcdr.rda"), compress = "bzip2")

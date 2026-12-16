# Creating a Neuro ADLB ADaM

## Introduction

This article describes creating a laboratory ADaM for neuroscience
clinical trials.

We advise you first consult the
[admiral](https://pharmaverse.github.io/admiral/) [Creating a BDS
Finding ADaM
vignette](https://pharmaverse.github.io/admiral/cran-release/articles/bds_finding.html).
The programming workflow around creating the general set-up of an `ADLB`
using [admiral](https://pharmaverse.github.io/admiral/) functions is the
same. In this vignette, we focus on common ADLB derivations in
neuroscience studies and avoid repeating information and maintaining the
same content in two places.

**Note**: *All examples assume CDISC SDTM and/or ADaM format as input
unless otherwise specified.*

### Required Packages

The following packages are required to run the examples in this
vignette.

``` r
library(admiral)
library(admiralneuro)
library(pharmaversesdtm)
library(dplyr)
library(stringr)
```

## Programming Workflow

- [Read in Data](#readdata)
- [Define Lookup Tables](#lookups)
- [Derive Core ADLB Variables](#derive_core)
- [Derive Log Transformation of Biomarkers](#neuro_params)
- [Checking the dataset against ADSL](#adsl_adlb)
- [Remaining ADLB Set-up](#adlb_end)
- [Example Script](#example)

### Read in Data

To start, all data frames needed for the creation of the ADaM dataset
should be loaded into the global environment. Reading data will usually
be a company specific process, however, for the purpose of this
vignette, we will use example data from
[pharmaversesdtm](https://pharmaverse.github.io/pharmaversesdtm/) and
[admiralneuro](https://pharmaverse.github.io/admiralneuro/). We will
utilize `LB` and `ADSL` data.

``` r
lb <- convert_blanks_to_na(pharmaversesdtm::lb_neuro)
adsl <- convert_blanks_to_na(admiralneuro::adsl_neuro)
```

### Define Lookup Tables

Define parameter lookup table used to derive `PARAMCD`, `PARAM`, and
`PARAMN` variables.

``` r
# Assign PARAMCD, PARAM, and PARAMN
param_lookup <- tibble::tribble(
  ~LBTESTCD, ~PARAMCD, ~PARAM, ~PARAMN,
  "PTAU217", "PTAU217", "Lumipulse G pTau 217 Plasma (pg/mL)", 1,
  "AMYLB42", "AMYLB42", "Lumipulse G Beta-Amyloid 1-42-N Plasma (pg/mL)", 2,
  "PTAB42R", "PTAB42R", "Lumipulse G pTau 217/Beta-Amyloid 1-42 Plasma Ratio", 3,
  "ASYNASAA", "ASYNASAA", "Alpha Synuclein Seed Amplification Assay (CSF)", 4,
  "TAU181P", "TAU181P", "Elecsys Tau Protein Phosphorylated 181", 5
)
```

### Derive Core ADLB Variables

The basic parameters and timing variables can be derived similarly to
other BDS finding ADaMs. For the derivation of analysis values, various
variable types and significant figures need to be considered.

``` r
# Get list of ADSL vars required for derivations
adsl_vars <- exprs(TRTSDT, TRTEDT, TRT01A, TRT01P)

adlb <- lb %>%
  # Join ADSL with LB data (need TRTSDT for ADY derivation) ----
  derive_vars_merged(
    dataset_add = adsl,
    new_vars = adsl_vars,
    by_vars = get_admiral_option("subject_keys")
  )

adlb <- adlb %>%
  # Add PARAMCD, PARAM and PARAMN ----
  derive_vars_merged_lookup(
    dataset_add = param_lookup,
    new_vars = exprs(PARAMCD, PARAM, PARAMN),
    by_vars = exprs(LBTESTCD)
  )

# Add analysis date (ADT)
adlb <- adlb %>%
  derive_vars_dt(new_vars_prefix = "A", dtc = LBDTC) %>%
  derive_vars_dy(reference_date = TRTSDT, source_vars = exprs(ADT))

# Derive analysis visit (AVISIT, AVISITN)
adlb <- adlb %>%
  mutate(
    AVISIT = case_when(
      !is.na(VISIT) ~ str_to_title(VISIT),
      TRUE ~ NA_character_
    ),
    AVISITN = case_when(
      AVISIT == "Baseline" ~ 0,
      str_detect(str_to_upper(VISIT), "WEEK") ~
        as.integer(str_extract(VISIT, "\\d+")),
      TRUE ~ NA_integer_
    ),
    BASETYPE = "LAST"
  )

# Derive AVAL and AVALC
adlb <- adlb %>%
  mutate(
    LBSTRESN2 = case_when(
      PARAMN == 1 ~ round(LBSTRESN, 4),
      PARAMN == 2 ~ round(LBSTRESN, 1),
      PARAMN == 3 ~ round(LBSTRESN, 5),
      PARAMN == 4 ~ LBSTRESN,
      PARAMN == 5 ~ round(LBSTRESN, 3),
      TRUE ~ NA
    ),
    AVAL = LBSTRESN,
    # Only populate AVALC if the character value is non-redundant with AVAL,
    # following standard ADaM conventions.
    AVALC = if_else(
      is.na(AVAL) | as.character(signif(LBSTRESN2, 5)) != LBSTRESC,
      LBSTRESC,
      NA_character_
    ),
    ANRLO = LBSTNRLO,
    ANRHI = LBSTNRHI
  ) %>%
  select(!LBSTRESN2)
```

For deriving visits based on time-windows, see
[admiral](https://pharmaverse.github.io/admiral/) [Visit and Period
Variables](https://pharmaverse.github.io/admiral/cran-release/articles/visits_periods.html).

### Derive Log Transformation of Biomarkers

In addition to the core ADLB variables, log transformation of fluid
biomarker values is essential for further analyses and graphing as these
values are typically skewed.

``` r
# Derive log-transformed AMYLB42 parameter for further analyses and plotting
adlb <- adlb %>%
  derive_param_computed(
    by_vars = exprs(
      !!!get_admiral_option("subject_keys"), AVISIT, AVISITN,
      ADT, ADY, !!!adsl_vars
    ),
    parameters = "AMYLB42",
    set_values_to = exprs(
      AVAL = log(AVAL.AMYLB42),
      PARAMCD = "LAMYLB42",
      PARAM = "Log-Transformed Lumipulse G Beta-Amyloid 1-42-N Plasma (pg/mL)",
      PARAMN = 6
    )
  )
```

### Checking the dataset against ADSL

This is a good point to check the dataset against ADSL. Tagging it with
its name and key variables using
[`admiral_df()`](https:/pharmaverse.github.io/admiral/cran-release/reference/admiral_df.html)
lets [`summary()`](https://rdrr.io/r/base/summary.html) also check that
there is one record per key, and passing `adsl` shows how many subjects
of the safety population have laboratory data, and whether any subject
is missing from ADSL.

``` r
adlb <- admiral_df(
  adlb,
  dataset_name = "ADLB",
  dataset_keys = exprs(STUDYID, USUBJID, PARAMCD, ADT, AVISITN, VISITNUM)
)

summary(adlb, adsl = adsl)
#> ── ADLB: BDS summary ───────────────────────────────────────────────────────────
#> Subjects (USUBJID): 15
#> Observations: 185 | Variables: 39
#> ✔ Structure: one record per STUDYID, USUBJID, PARAMCD, ADT, AVISITN, VISITNUM
#> 6 numeric parameters (AVAL):
#>   PARAMCD   records  subjects  visits  missing       min    median      max
#>   AMYLB42        34        15       3        0     92.22       531     1158
#>   ASYNASAA       15        15       1        0         0         0        1
#>   LAMYLB42       34        15       3        0     4.524     6.275    7.055
#>   PTAB42R        34        15       3        0  0.002095  0.009409  0.01193
#>   PTAU217        34        15       3        0    0.2145     4.763    11.78
#>   TAU181P        34        15       3        0    0.3151     2.921    5.236
#> Analysis visits (AVISIT): Baseline, Week 12, Week 26
#> ✔ Checks passed: every parameter has AVAL or AVALC populated
#> Subjects with records out of ADSL: 15 of 15 (100.0%) | safety population 10 of
#> 10 (100.0%)
#> Subjects with records per arm (TRT01A): No Treatment: 5 of 5 | Placebo: 5 of 5
#> | Xanomeline High Dose: 5 of 5
#> ✔ Checks passed: all subjects with records are in ADSL
```

### Remaining ADLB Set-up

The [admiral](https://pharmaverse.github.io/admiral/) [Creating a BDS
Finding ADaM
vignette](https://pharmaverse.github.io/admiral/cran-release/articles/bds_finding.html)
describes the remaining standard ADLB derivations, including how to
calculate baseline and change from baseline variables, add analysis
flags (e.g., `ANL01FL`), handle reference ranges, categorizations, and
other common ADLB requirements.

## Example Script

| ADaM   | Sourcing Command                                             |
|--------|--------------------------------------------------------------|
| `ADLB` | `admiral::use_ad_template("ADLB", package = "admiralneuro")` |

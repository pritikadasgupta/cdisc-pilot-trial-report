# Author: Golapri Rose
# File: data_builders.R
# Description: Functions that build the analysis-ready data frames used by
#   the tables and figures. The source is the CDISC pilot ADaM data in the
#   safetyData package. Nothing is changed in the source data: each builder
#   filters, selects and labels.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

# Turn the arm names in the data into an ordered factor with display labels.
#
# Args:
#   arm: character vector of arm names as in the data
#   config: list CONFIG
#
# Returns: factor with levels Placebo, low dose, high dose
label_arm <- function(arm, config) {
  factor(config$ARMS[arm], levels = unname(config$ARMS))
}

# Subject-level data: one row per randomized participant.
build_adsl <- function(config) {
  safetyData::adam_adsl %>%
    filter(STUDYID == config$STUDY) %>%
    mutate(
      arm = label_arm(TRT01P, config),
      sex = factor(SEX, levels = c("F", "M"), labels = c("Female", "Male")),
      race = factor(RACE, levels = c(
        "WHITE", "BLACK OR AFRICAN AMERICAN",
        "AMERICAN INDIAN OR ALASKA NATIVE"
      ), labels = c(
        "White", "Black or African American",
        "American Indian or Alaska Native"
      )),
      age_group = factor(AGEGR1, levels = c("<65", "65-80", ">80"),
                         labels = c("Under 65", "65 to 80", "Over 80")),
      completed_week_24 = COMP24FL == "Y",
      completed_study = DCDECOD == "COMPLETED"
    )
}

# ADAS-Cog (11) total score in the efficacy population, with missing
# Week 24 values already imputed by LOCF in the source data (ANL01FL).
#
# Args:
#   config: list CONFIG
#   week: analysis visit number (0 is baseline)
#
# Returns: one row per participant for that visit
build_adas <- function(config, week = 24) {
  safetyData::adam_adqsadas %>%
    filter(
      STUDYID == config$STUDY, EFFFL == "Y", ITTFL == "Y",
      PARAMCD == "ACTOT", ANL01FL == "Y", AVISITN == week
    ) %>%
    transmute(
      USUBJID,
      arm = label_arm(TRTP, config),
      dose = TRTPN,
      site_group = factor(SITEGR1),
      week = AVISITN,
      score = AVAL, baseline = BASE, change = CHG
    )
}

# Treatment-emergent adverse events in the safety population: one row per
# participant and preferred term.
build_teae <- function(config) {
  safetyData::adam_adae %>%
    filter(STUDYID == config$STUDY, SAFFL == "Y", TRTEMFL == "Y") %>%
    transmute(
      USUBJID,
      arm = label_arm(TRTA, config),
      soc = AEBODSYS,
      term = tools::toTitleCase(tolower(AEDECOD)),
      serious = AESER == "Y",
      dermatologic = CQ01NAM == "DERMATOLOGIC EVENTS"
    ) %>%
    group_by(USUBJID, arm, soc, term) %>%
    summarize(serious = any(serious), dermatologic = any(dermatologic),
              .groups = "drop")
}

# Time to first dermatologic event in the safety population.
build_ttde <- function(config) {
  safetyData::adam_adtte %>%
    filter(STUDYID == config$STUDY, SAFFL == "Y", PARAMCD == "TTDE") %>%
    transmute(
      USUBJID,
      arm = label_arm(TRTA, config),
      days = AVAL,
      event = as.integer(CNSR == 0)
    )
}

# Peak post-baseline liver tests per participant, as multiples of the upper
# limit of normal, for the eDISH plot.
build_liver_peaks <- function(config) {
  safetyData::adam_adlbc %>%
    filter(
      STUDYID == config$STUDY, SAFFL == "Y",
      PARAMCD %in% c("ALT", "AST", "BILI"),
      ADY > 1, !is.na(AVAL), !is.na(A1HI)
    ) %>%
    mutate(arm = label_arm(TRTA, config), times_uln = AVAL / A1HI) %>%
    group_by(USUBJID, arm, PARAMCD) %>%
    summarize(peak = max(times_uln), .groups = "drop") %>%
    pivot_wider(names_from = PARAMCD, values_from = peak) %>%
    rename(alt = ALT, ast = AST, bili = BILI)
}

# Author: Golapri Rose
# File: table_demographics.R
# Description: Table 14-2.01, demographic and baseline characteristics in
#   the intent-to-treat population. The summaries come from the helpers in
#   R/commons.R.

# Summary rows for one continuous characteristic.
#
# Args:
#   adsl: subject-level data from build_adsl()
#   var: column name
#   label: row-group label, with units
#   digits: decimals for the mean and median
#   range_digits: decimals for the minimum and maximum
#
# Returns: data.frame with characteristic, statistic, one column per arm,
#   and Total
summarize_continuous <- function(adsl, var, label, digits = 1,
                                 range_digits = digits) {
  by_arm <- summarize_numeric_by_group(var, "arm", adsl)
  overall <- summarize_numeric_overall(var, "arm", adsl)
  # The helpers in commons.R report the minimum but not the maximum.
  by_arm$max <- compute_group_max(adsl, var, by_arm$grp)
  overall$max <- max(adsl[[var]], na.rm = TRUE)
  stats <- rbind(
    by_arm[, c("grp", "n", "mean", "sd", "median", "min", "max")],
    data.frame(grp = "Total", overall[, c("n", "mean", "sd", "median",
                                          "min", "max")])
  )
  cells <- rbind(
    "n" = as.character(stats$n),
    "Mean (SD)" = format_mean_sd(stats$mean, stats$sd, digits),
    "Median" = format_number(stats$median, digits),
    "Min, max" = paste0(format_number(stats$min, range_digits), ", ",
                        format_number(stats$max, range_digits))
  )
  colnames(cells) <- stats$grp
  data.frame(characteristic = label, statistic = rownames(cells), cells,
             check.names = FALSE, row.names = NULL)
}

# Largest value of `var` in each arm.
compute_group_max <- function(data, var, arms) {
  vapply(arms, function(arm) {
    max(data[[var]][data$arm == arm], na.rm = TRUE)
  }, numeric(1), USE.NAMES = FALSE)
}

# Count and percent rows for one categorical characteristic.
summarize_categorical <- function(adsl, var, label) {
  arms <- levels(adsl$arm)
  categories <- levels(adsl[[var]])
  by_arm <- tabulate_by_group(var, "arm", adsl)
  overall <- tabulate_oneway(var, "arm", adsl)
  cell <- function(arm, category) {
    row <- by_arm[by_arm$grp == arm & by_arm$level == category, ]
    format_count_percent(row$n, sum(adsl$arm == arm))
  }
  cells <- vapply(arms, function(arm) {
    vapply(categories, function(category) cell(arm, category), character(1))
  }, character(length(categories)))
  cells <- matrix(cells, nrow = length(categories),
                  dimnames = list(categories, arms))
  total_n <- overall$n[match(categories, overall$level)]
  total_n[is.na(total_n)] <- 0L
  data.frame(
    characteristic = label, statistic = categories, cells,
    Total = format_count_percent(total_n, nrow(adsl)),
    check.names = FALSE, row.names = NULL
  )
}

# Build Table 14-2.01.
#
# Args:
#   adsl: subject-level data from build_adsl()
#
# Returns: data.frame, one row per statistic
build_demographics_table <- function(adsl) {
  rbind(
    summarize_continuous(adsl, "AGE", "Age (years)", range_digits = 0),
    summarize_categorical(adsl, "age_group", "Age group"),
    summarize_categorical(adsl, "sex", "Sex"),
    summarize_categorical(adsl, "race", "Race"),
    summarize_continuous(adsl, "MMSETOT", "MMSE total score",
                         range_digits = 0),
    summarize_continuous(adsl, "DURDIS",
                         "Duration of disease (months)"),
    summarize_continuous(adsl, "WEIGHTBL", "Baseline weight (kg)"),
    summarize_continuous(adsl, "HEIGHTBL", "Baseline height (cm)"),
    summarize_continuous(adsl, "BMIBL", "Baseline BMI (kg/m\u00b2)")
  )
}

# Build Table 14-1.01, analysis populations and completion.
build_populations_table <- function(adsl) {
  groups <- c(split(adsl, adsl$arm), list(Total = adsl))
  rows <- list(
    "Intent-to-treat" = function(d) d$ITTFL == "Y",
    "Safety" = function(d) d$SAFFL == "Y",
    "Efficacy" = function(d) d$EFFFL == "Y",
    "Completed Week 24" = function(d) d$completed_week_24,
    "Completed the study" = function(d) d$completed_study
  )
  cells <- vapply(groups, function(d) {
    vapply(rows, function(is_in) {
      format_count_percent(sum(is_in(d)), nrow(d), digits = 0)
    }, character(1))
  }, character(length(rows)))
  data.frame(population = names(rows), cells, check.names = FALSE,
             row.names = NULL)
}

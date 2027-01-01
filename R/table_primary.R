# sapkit: analysis_id = A1 ; endpoint = E1 ; analysis_set = EFF ; spec_version = 1.0
#
# Author: Golapri Rose
# File: table_primary.R
# Description: Table 14-3.01, primary analysis of the ADAS-Cog (11) total
#   score: change from baseline to Week 24 with LOCF, efficacy population.
#   ANCOVA with treatment, site group and baseline score.

# Fit the two ANCOVA models of the plan.
#
# Args:
#   adas: Week 24 data from build_adas()
#
# Returns: list with `dose` (treatment as continuous dose, for the test of
#   dose response) and `arm` (treatment as a factor, for pairwise
#   comparisons)
fit_adas_models <- function(adas) {
  list(
    dose = stats::lm(change ~ dose + site_group + baseline, data = adas),
    arm = stats::lm(change ~ arm + site_group + baseline, data = adas)
  )
}

# Pairwise differences in adjusted (least-squares) means between arms.
# With no interaction terms in the model, the difference between two
# adjusted means is the difference between the two arm coefficients, so it
# is computed directly from the coefficients and their covariance matrix.
# No adjustment is made for multiple comparisons, as in the plan.
#
# Args:
#   model: the `arm` model from fit_adas_models()
#
# Returns: data.frame with contrast, estimate, se, lower, upper, p_value
compare_arms <- function(model) {
  arms <- levels(model$model$arm)
  beta <- stats::coef(model)
  covariance <- stats::vcov(model)
  # Weights on the arm coefficients; the first arm is the reference level.
  weights_for <- function(treated, reference) {
    weights <- stats::setNames(numeric(length(beta)), names(beta))
    for (arm in c(treated, reference)) {
      term <- paste0("arm", arm)
      if (term %in% names(beta)) {
        weights[term] <- if (arm == treated) 1 else -1
      }
    }
    weights
  }
  pairs <- list(c(arms[2], arms[1]), c(arms[3], arms[1]),
                c(arms[3], arms[2]))
  df <- stats::df.residual(model)
  rows <- lapply(pairs, function(pair) {
    weights <- weights_for(pair[1], pair[2])
    estimate <- sum(weights * beta)
    se <- sqrt(drop(t(weights) %*% covariance %*% weights))
    half <- stats::qt(0.975, df) * se
    data.frame(
      contrast = paste(pair[1], "minus", tolower(pair[2])),
      estimate = estimate, se = se,
      lower = estimate - half, upper = estimate + half,
      p_value = 2 * stats::pt(-abs(estimate / se), df)
    )
  })
  do.call(rbind, rows)
}

# Build Table 14-3.01.
#
# Args:
#   adas_baseline: baseline data from build_adas(week = 0)
#   adas_week_24: Week 24 data from build_adas(week = 24)
#
# Returns: data.frame with section, statistic and one column per arm
build_primary_table <- function(adas_baseline, adas_week_24) {
  arms <- levels(adas_week_24$arm)
  describe <- function(data, var, section) {
    by_arm <- summarize_numeric_by_group(var, "arm", data)
    by_arm$max <- compute_group_max(data, var, by_arm$grp)
    cells <- rbind(
      "n" = as.character(by_arm$n),
      "Mean (SD)" = format_mean_sd(by_arm$mean, by_arm$sd),
      "Median (min, max)" = paste0(
        format_number(by_arm$median), " (", format_number(by_arm$min, 0),
        ", ", format_number(by_arm$max, 0), ")"
      )
    )
    colnames(cells) <- by_arm$grp
    data.frame(section = section, statistic = rownames(cells), cells,
               check.names = FALSE, row.names = NULL)
  }
  model_rows <- function(section, statistic, values) {
    out <- data.frame(section = section, statistic = statistic,
                      matrix("", nrow = length(statistic), ncol = 3))
    names(out)[3:5] <- arms
    for (arm in names(values)) {
      out[[arm]] <- values[[arm]]
    }
    out
  }
  describe_contrast <- function(row) {
    c(
      paste0(format_number(row$estimate), " (", format_number(row$se, 2),
             ")"),
      paste0("(", format_number(row$lower), ", ", format_number(row$upper),
             ")"),
      format_p_value(row$p_value)
    )
  }

  models <- fit_adas_models(adas_week_24)
  dose_p <- summary(models$dose)$coefficients["dose", "Pr(>|t|)"]
  contrasts <- compare_arms(models$arm)
  contrast_stats <- c("Difference in LS means (SE)", "95% CI", "p-value")

  rbind(
    describe(adas_baseline, "score", "Baseline"),
    describe(adas_week_24, "score", "Week 24"),
    describe(adas_week_24, "change", "Change from baseline"),
    model_rows("Dose response", "p-value",
               stats::setNames(list(format_p_value(dose_p)), arms[3])),
    model_rows(
      "Xanomeline minus placebo", contrast_stats,
      stats::setNames(list(describe_contrast(contrasts[1, ]),
                           describe_contrast(contrasts[2, ])), arms[2:3])
    ),
    model_rows(
      "High dose minus low dose", contrast_stats,
      stats::setNames(list(describe_contrast(contrasts[3, ])), arms[3])
    )
  )
}

# sapkit: analysis_id = A3 ; endpoint = E3 ; analysis_set = SAF ; spec_version = 1.0
#
# Author: Golapri Rose
# File: plot_km.R
# Description: Figure 14-1, time to first dermatologic event by treatment
#   group, safety population. Kaplan-Meier estimates with a log-rank test.

suppressPackageStartupMessages({
  library(survival)
  library(patchwork)
})

# Fit the Kaplan-Meier curves.
#
# The confidence limits use the linear ("plain") transformation. It
# reproduces the intervals for the median in the published study report.
# R's default, the log transformation, gives slightly different limits.
fit_ttde <- function(ttde) {
  survival::survfit(survival::Surv(days, event) ~ arm, data = ttde,
                    conf.type = "plain")
}

# Numbers quoted in the report: events, median time with 95% CI, and the
# log-rank test across the three arms.
#
# Returns: list with `by_arm` (data.frame) and `log_rank_p`
summarize_ttde <- function(ttde) {
  fit <- fit_ttde(ttde)
  table <- summary(fit)$table
  test <- survival::survdiff(survival::Surv(days, event) ~ arm, data = ttde)
  list(
    by_arm = data.frame(
      arm = levels(ttde$arm),
      n = unname(table[, "records"]),
      events = unname(table[, "events"]),
      median = unname(table[, "median"]),
      lower = unname(table[, "0.95LCL"]),
      upper = unname(table[, "0.95UCL"])
    ),
    log_rank_p = stats::pchisq(test$chisq, df = length(test$n) - 1,
                               lower.tail = FALSE)
  )
}

# Draw the cumulative incidence curves with a table of numbers at risk.
#
# Args:
#   ttde: data from build_ttde()
#   config: list CONFIG
#
# Returns: patchwork object (curves above, numbers at risk below)
plot_time_to_dermatologic_event <- function(ttde, config) {
  fit <- fit_ttde(ttde)
  arms <- levels(ttde$arm)
  colors <- config$PALETTE$arms
  steps <- summary(fit)
  curve <- data.frame(
    arm = factor(sub("^arm=", "", steps$strata), levels = arms),
    days = steps$time,
    incidence = 100 * (1 - steps$surv)
  )
  # Start every curve at zero and carry it to its last follow-up day.
  last_day <- tapply(ttde$days, ttde$arm, max)
  last_value <- tapply(curve$incidence, curve$arm, max)
  curve <- rbind(
    data.frame(arm = factor(arms, levels = arms), days = 0, incidence = 0),
    curve,
    data.frame(arm = factor(arms, levels = arms),
               days = as.numeric(last_day[arms]),
               incidence = as.numeric(last_value[arms]))
  )
  curve <- curve[order(curve$arm, curve$days, curve$incidence), ]

  breaks <- seq(0, 180, by = 30)
  at_risk <- summary(fit, times = breaks, extend = TRUE)
  risk <- data.frame(
    arm = factor(sub("^arm=", "", at_risk$strata), levels = rev(arms)),
    days = at_risk$time,
    n = at_risk$n.risk
  )

  numbers <- summarize_ttde(ttde)
  median_text <- function(i) {
    row <- numbers$by_arm[i, ]
    paste0(row$median, " days (95% CI ", row$lower, " to ", row$upper, ")")
  }
  caption <- paste0(
    "Median time to a first event: ", median_text(2), " with the low dose",
    " and ", median_text(3), " with the high dose.\n",
    "Not reached with placebo. Log-rank test across the three arms: p ",
    sub("^<", "< ", format_p_value(numbers$log_rank_p)), ".\n",
    "Data: CDISC pilot study, ADTTE. Program: R/plot_km.R."
  )

  curves <- ggplot(curve, aes(days, incidence, color = arm)) +
    geom_step(linewidth = 0.9) +
    scale_color_manual(values = colors, name = NULL) +
    scale_x_continuous(breaks = breaks, limits = c(0, 200),
                       expand = expansion(mult = c(0.02, 0.02))) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(
      title = "Skin reactions came sooner and more often with xanomeline",
      subtitle = paste0(
        "Participants with a first dermatologic event, safety population",
        "\n(Kaplan-Meier estimate of cumulative incidence)"
      ),
      x = "Days since first dose", y = NULL
    ) +
    apply_trial_theme(config, grid = "y") +
    theme(legend.position = "top", legend.justification = "left",
          legend.margin = margin(0, 0, 0, 0),
          legend.text = element_text(size = config$TEXT_SIZES$axis_title),
          legend.key.width = grid::unit(18, "pt"),
          plot.margin = margin(14, 16, 4, 14))

  table <- ggplot(risk, aes(days, arm, label = n)) +
    geom_text(size = config$TEXT_SIZES$label, family = config$FONTS$base,
              color = config$PALETTE$text_main) +
    scale_x_continuous(breaks = breaks, limits = c(0, 200),
                       expand = expansion(mult = c(0.02, 0.02))) +
    labs(title = "Number still at risk", x = NULL, y = NULL,
         caption = caption) +
    apply_trial_theme(config, grid = "none") +
    theme(
      plot.title = element_text(family = config$FONTS$base, face = "plain",
                                size = config$TEXT_SIZES$axis_title,
                                color = config$PALETTE$text_sub),
      axis.text.x = element_blank(),
      plot.margin = margin(4, 16, 10, 14)
    )

  curves / table + patchwork::plot_layout(heights = c(4, 1))
}

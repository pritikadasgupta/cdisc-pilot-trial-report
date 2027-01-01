# Author: Golapri Rose
# File: stats_helpers.R
# Description: Small statistical and formatting helpers shared by the
#   tables and figures.

# Wilson score interval for a proportion.
#
# Args:
#   x: number of events
#   n: number of participants
#   conf_level: confidence level
#
# Returns: data.frame with estimate, lower, upper
compute_wilson_ci <- function(x, n, conf_level = 0.95) {
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  p <- x / n
  center <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  data.frame(estimate = p, lower = center - half, upper = center + half)
}

# Difference between two proportions with Newcombe's hybrid score interval
# (method 10 in Newcombe, Statistics in Medicine 1998;17:873-890). It stays
# inside -1 to 1 and behaves well when counts are small or zero, which is
# common for adverse events.
#
# Args:
#   x1, n1: events and participants in the treated arm
#   x0, n0: events and participants in the reference arm
#   conf_level: confidence level
#
# Returns: data.frame with estimate, lower, upper (treated minus reference)
compute_risk_difference <- function(x1, n1, x0, n0, conf_level = 0.95) {
  treated <- compute_wilson_ci(x1, n1, conf_level)
  reference <- compute_wilson_ci(x0, n0, conf_level)
  difference <- treated$estimate - reference$estimate
  data.frame(
    estimate = difference,
    lower = difference - sqrt(
      (treated$estimate - treated$lower)^2 +
        (reference$upper - reference$estimate)^2
    ),
    upper = difference + sqrt(
      (treated$upper - treated$estimate)^2 +
        (reference$estimate - reference$lower)^2
    )
  )
}

# Formatting -------------------------------------------------------------------

# A number with a fixed count of decimals. A true minus sign replaces the
# hyphen so negative values read correctly in tables.
format_number <- function(x, digits = 1) {
  text <- formatC(x, format = "f", digits = digits)
  text <- sub("^-(0\\.?0*)$", "\\1", text)
  sub("^-", "\u2212", text)
}

# "8 (9.3%)"
format_count_percent <- function(n, total, digits = 1) {
  paste0(n, " (", formatC(100 * n / total, format = "f", digits = digits),
         "%)")
}

# "24.1 (12.19)": the SD takes one more decimal than the mean.
format_mean_sd <- function(mean, sd, digits = 1) {
  paste0(format_number(mean, digits), " (", format_number(sd, digits + 1),
         ")")
}

# p-values to three decimals, with a floor.
format_p_value <- function(p) {
  ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))
}

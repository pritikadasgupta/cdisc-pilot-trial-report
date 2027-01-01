# sapkit: analysis_id = A4 ; endpoint = E4 ; analysis_set = SAF ; spec_version = 1.0
#
# Author: Golapri Rose
# File: table_adverse_events.R
# Description: Treatment-emergent adverse events in the safety population:
#   participants with at least one event, by preferred term, with the risk
#   difference from placebo. Based on Table 14-5.01 of the study report.

# Count participants with each event and compare each dose with placebo.
#
# Args:
#   teae: events from build_teae(), one row per participant and term
#   adsl: subject-level data from build_adsl(), for the denominators
#   min_percent: keep terms reported by at least this percent of
#     participants in any arm
#
# Returns: data.frame with one row per term and arm: n, total, percent,
#   and the risk difference from placebo with its 95% CI (NA for placebo).
#   The first rows, with term "Any adverse event", count participants with
#   at least one event of any kind.
build_teae_summary <- function(teae, adsl, min_percent = 5) {
  arms <- levels(adsl$arm)
  totals <- table(adsl$arm[adsl$SAFFL == "Y"])
  any_event <- teae %>%
    distinct(USUBJID, arm) %>%
    mutate(term = "Any adverse event")
  counts <- bind_rows(any_event, teae %>% distinct(USUBJID, arm, term)) %>%
    count(term, arm, name = "n") %>%
    complete(term, arm = factor(arms, levels = arms), fill = list(n = 0L)) %>%
    mutate(total = as.integer(totals[as.character(arm)]),
           percent = 100 * n / total)

  common <- counts %>%
    group_by(term) %>%
    summarize(top = max(percent), .groups = "drop") %>%
    filter(top >= min_percent)
  counts <- counts %>% filter(term %in% common$term)

  placebo <- counts %>%
    filter(arm == arms[1]) %>%
    select(term, n0 = n, total0 = total)
  counts <- counts %>% left_join(placebo, by = "term")
  risk <- compute_risk_difference(counts$n, counts$total, counts$n0,
                                  counts$total0)
  is_placebo <- counts$arm == arms[1]
  counts$difference <- ifelse(is_placebo, NA, 100 * risk$estimate)
  counts$lower <- ifelse(is_placebo, NA, 100 * risk$lower)
  counts$upper <- ifelse(is_placebo, NA, 100 * risk$upper)
  counts %>% select(-n0, -total0)
}

# Lay the summary out as a display table: one row per term, sorted by the
# high-dose risk difference.
#
# Args:
#   summary: output of build_teae_summary()
#
# Returns: data.frame with term, n (%) per arm, and the risk difference
#   (95% CI) for each dose
build_teae_table <- function(summary) {
  arms <- levels(summary$arm)
  order_terms <- order_teae_terms(summary)
  cell <- function(term, arm, what) {
    row <- summary[summary$term == term & summary$arm == arm, ]
    if (what == "count") {
      return(format_count_percent(row$n, row$total))
    }
    paste0(format_number(row$difference), " (", format_number(row$lower),
           ", ", format_number(row$upper), ")")
  }
  rows <- lapply(order_terms, function(term) {
    data.frame(
      term = term,
      placebo = cell(term, arms[1], "count"),
      low = cell(term, arms[2], "count"),
      high = cell(term, arms[3], "count"),
      low_difference = cell(term, arms[2], "difference"),
      high_difference = cell(term, arms[3], "difference")
    )
  })
  out <- do.call(rbind, rows)
  names(out) <- c(
    "Preferred term", arms,
    paste(c("Low dose", "High dose"), "minus placebo, % (95% CI)")
  )
  out
}

# Terms in display order: "Any adverse event" first, then by the high-dose
# risk difference, largest first.
order_teae_terms <- function(summary) {
  high <- summary[summary$arm == levels(summary$arm)[3], ]
  high <- high[order(-high$difference), ]
  c("Any adverse event", setdiff(high$term, "Any adverse event"))
}

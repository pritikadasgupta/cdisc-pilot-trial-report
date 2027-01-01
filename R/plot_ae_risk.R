# sapkit: analysis_id = A4 ; endpoint = E4 ; analysis_set = SAF ; spec_version = 1.0
#
# Author: Golapri Rose
# File: plot_ae_risk.R
# Description: Common adverse events as a two-panel dot plot: the percent of
#   participants with each event, and the risk difference from placebo with
#   its 95% confidence interval. The layout follows Amit, Heiberger and
#   Lane, Pharmaceutical Statistics 2008;7:20-35.

# Args:
#   summary: output of build_teae_summary()
#   config: list CONFIG
#
# Returns: patchwork object (percent on the left, difference on the right)
plot_ae_risk_difference <- function(summary, config) {
  arms <- levels(summary$arm)
  colors <- config$PALETTE$arms
  terms <- setdiff(order_teae_terms(summary), "Any adverse event")
  data <- summary[summary$term %in% terms, ]
  data$term <- factor(data$term, levels = rev(terms))
  spread <- data %>%
    group_by(term) %>%
    summarize(low = min(percent), high = max(percent), .groups = "drop")
  doses <- data[data$arm != arms[1], ]
  # Offset the two doses so their intervals do not overlap.
  doses$position <- as.numeric(doses$term) +
    ifelse(doses$arm == arms[2], 0.17, -0.17)

  percent <- ggplot(data, aes(percent, term)) +
    geom_segment(data = spread, aes(x = low, xend = high, yend = term),
                 color = config$PALETTE$grid_major, linewidth = 1.2) +
    geom_point(aes(fill = arm), shape = 21, color = "white", stroke = 0.6,
               size = 2.9) +
    scale_fill_manual(values = colors, name = NULL) +
    scale_x_continuous(labels = function(x) paste0(x, "%"),
                       limits = c(0, NA),
                       expand = expansion(mult = c(0.02, 0.06))) +
    labs(x = "Participants with the event", y = NULL) +
    apply_trial_theme(config, grid = "x") +
    theme(legend.position = "top", legend.justification = "left",
          legend.margin = margin(0, 0, 0, 0),
          legend.text = element_text(size = config$TEXT_SIZES$axis_title),
          plot.margin = margin(4, 8, 10, 14))

  difference <- ggplot(doses, aes(difference, position)) +
    geom_vline(xintercept = 0, color = config$PALETTE$reference,
               linewidth = 0.5) +
    geom_segment(aes(x = lower, xend = upper, yend = position,
                     color = arm), linewidth = 0.7) +
    geom_point(aes(fill = arm), shape = 21, color = "white", stroke = 0.6,
               size = 2.6) +
    scale_color_manual(values = colors, guide = "none") +
    scale_fill_manual(values = colors, guide = "none") +
    scale_x_continuous(labels = function(x) sub("^-", "\u2212", x)) +
    scale_y_continuous(limits = c(0.4, length(terms) + 0.6),
                       expand = c(0, 0)) +
    labs(x = "Difference from placebo, percentage points (95% CI)",
         y = NULL) +
    apply_trial_theme(config, grid = "x") +
    theme(axis.text.y = element_blank(),
          plot.margin = margin(4, 16, 10, 8))

  percent <- percent +
    scale_y_discrete(expand = expansion(add = 0.6))

  (percent | difference) +
    patchwork::plot_layout(widths = c(1, 1.05)) +
    patchwork::plot_annotation(
      title = "Application-site and skin events drove the difference",
      subtitle = paste0(
        "Adverse events reported by 5% or more of any arm, safety ",
        "population, sorted by the high-dose difference"
      ),
      caption = paste0(
        "Intervals are Newcombe hybrid score intervals, not adjusted for ",
        "multiple comparisons.\n",
        "Data: CDISC pilot study, ADAE. Program: R/plot_ae_risk.R."
      ),
      theme = apply_trial_theme(config) +
        theme(plot.margin = margin(14, 0, 6, 0),
              plot.title = element_text(margin = margin(b = 4, l = 14)),
              plot.subtitle = element_text(margin = margin(b = 8, l = 14)),
              plot.caption = element_text(margin = margin(t = 4, l = 14)))
    )
}

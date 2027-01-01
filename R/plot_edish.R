# Author: Golapri Rose
# File: plot_edish.R
# Description: eDISH plot (evaluation of drug-induced serious
#   hepatotoxicity): each participant's peak ALT against peak total
#   bilirubin after baseline, as multiples of the upper limit of normal.
#   The reference lines are the usual screening thresholds of 3 x ULN for
#   ALT and 2 x ULN for bilirubin. The two peaks need not fall on the same
#   day, so a point in the upper right is a prompt to read the case, not a
#   finding.

# Count participants in each quadrant of the plot.
#
# Returns: data.frame with arm, alt_high, bili_high and n
count_edish_quadrants <- function(liver) {
  liver %>%
    filter(!is.na(alt), !is.na(bili)) %>%
    mutate(alt_high = alt >= 3, bili_high = bili >= 2) %>%
    count(arm, alt_high, bili_high, name = "n")
}

# Args:
#   liver: data from build_liver_peaks()
#   config: list CONFIG
#
# Returns: ggplot object
plot_edish <- function(liver, config) {
  liver <- liver[!is.na(liver$alt) & !is.na(liver$bili), ]
  labels <- data.frame(
    x = c(0.2, 0.2, 9.5, 9.5),
    y = c(0.2, 9.5, 0.2, 9.5),
    hjust = c(0, 0, 1, 1),
    vjust = c(0, 1, 0, 1),
    label = c("Both within range", "Bilirubin raised alone",
              "ALT raised alone", "Both raised:\nreview for Hy's Law")
  )
  axis_breaks <- c(0.25, 0.5, 1, 2, 3, 5, 10)
  ggplot(liver, aes(alt, bili)) +
    geom_vline(xintercept = 3, color = config$PALETTE$reference,
               linewidth = 0.4, linetype = "dashed") +
    geom_hline(yintercept = 2, color = config$PALETTE$reference,
               linewidth = 0.4, linetype = "dashed") +
    geom_text(data = labels,
              aes(x, y, label = label, hjust = hjust, vjust = vjust),
              size = config$TEXT_SIZES$label, lineheight = 0.95,
              family = config$FONTS$base,
              color = config$PALETTE$text_light) +
    geom_point(aes(fill = arm), shape = 21, color = "white", stroke = 0.5,
               size = 2.6, alpha = 0.9) +
    scale_fill_manual(values = config$PALETTE$arms, name = NULL) +
    scale_x_log10(breaks = axis_breaks, limits = c(0.19, 10),
                  labels = function(x) paste0(x, "\u00d7")) +
    scale_y_log10(breaks = axis_breaks, limits = c(0.19, 10),
                  labels = function(x) paste0(x, "\u00d7")) +
    labs(
      title = "One participant, on placebo, crossed both liver thresholds",
      subtitle = paste0(
        "Peak ALT against peak total bilirubin after baseline, as ",
        "multiples of the\nupper limit of normal (eDISH plot), safety ",
        "population"
      ),
      x = "Peak ALT", y = "Peak total bilirubin",
      caption = paste0(
        "Dashed lines mark 3 times the upper limit of normal for ALT and ",
        "2 times for bilirubin. Log scales.\n",
        "Data: CDISC pilot study, ADLBC. Program: R/plot_edish.R."
      )
    ) +
    apply_trial_theme(config, grid = "none") +
    theme(legend.position = "top", legend.justification = "left",
          legend.margin = margin(0, 0, 0, 0),
          legend.text = element_text(size = config$TEXT_SIZES$axis_title),
          panel.border = element_rect(fill = NA,
                                      color = config$PALETTE$grid_major))
}

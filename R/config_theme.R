# Author: Golapri Rose
# File: config_theme.R
# Description: Global CONFIG, font loading, and the project ggplot theme.
#   Adapted from R/config_theme.R in my substack-visualizations repository.

suppressPackageStartupMessages({
  library(ggplot2)
  library(sysfonts)
  library(showtext)
})

CONFIG <- list(
  STUDY = "CDISCPILOT01",
  # Arm names as they appear in the data, in display order, with the labels
  # used in tables and figures.
  ARMS = c(
    "Placebo" = "Placebo",
    "Xanomeline Low Dose" = "Xanomeline low dose",
    "Xanomeline High Dose" = "Xanomeline high dose"
  ),
  FONTS = list(base = "Open Sans", head = "Montserrat"),
  PALETTE = list(
    background = "#FFFFFF",
    text_main  = "#2c2c2c", text_sub = "#555555", text_light = "#767676",
    grid_major = "#EAEAEA", reference = "#8A8A8A",
    # Placebo is the reference arm and stays gray. The two doses share one
    # hue, light to dark, so the color carries the dose order. The blues are
    # the Okabe-Ito sky blue and blue.
    arms = c(
      "Placebo" = "#6C757D",
      "Xanomeline low dose" = "#56B4E9",
      "Xanomeline high dose" = "#0072B2"
    )
  ),
  TEXT_SIZES = list(
    title = 15, subtitle = 11, caption = 8.5, axis_title = 10,
    axis_text = 9.5, label = 3.4
  )
)

# Register the bundled fonts so figures look the same on every machine.
#
# Args:
#   config: list CONFIG
#   font_dir: folder that holds the .ttf files
#
# Returns: TRUE when the bundled fonts were found, FALSE when the figures
#   fall back to the default sans font.
register_fonts <- function(config, font_dir = "fonts") {
  files <- file.path(font_dir, c(
    "OpenSans-Regular.ttf", "OpenSans-Bold.ttf", "OpenSans-Italic.ttf",
    "Montserrat-SemiBold.ttf", "Montserrat-Bold.ttf"
  ))
  if (!all(file.exists(files))) {
    message("Bundled fonts not found in '", font_dir, "'. Using sans.")
    return(invisible(FALSE))
  }
  sysfonts::font_add(config$FONTS$base, regular = files[1], bold = files[2],
                     italic = files[3])
  sysfonts::font_add(config$FONTS$head, regular = files[4], bold = files[5])
  showtext::showtext_auto()
  showtext::showtext_opts(dpi = 300)
  invisible(TRUE)
}

# Apply the house theme to a trial figure.
#
# Args:
#   config: list CONFIG
#   grid: "none", "x", "y" or "xy"
#
# Returns: ggplot2 theme object
apply_trial_theme <- function(config, grid = "y") {
  sizes <- config$TEXT_SIZES
  palette <- config$PALETTE
  grid_line <- element_line(color = palette$grid_major, linewidth = 0.35)
  theme_minimal(base_family = config$FONTS$base) +
    theme(
      plot.background = element_rect(fill = palette$background, color = NA),
      panel.background = element_rect(fill = palette$background, color = NA),
      text = element_text(color = palette$text_main),
      plot.title.position = "plot",
      plot.title = element_text(
        family = config$FONTS$head, size = sizes$title, face = "bold",
        hjust = 0, margin = margin(b = 4)
      ),
      plot.subtitle = element_text(
        size = sizes$subtitle, hjust = 0, color = palette$text_sub,
        margin = margin(b = 12), lineheight = 1.15
      ),
      plot.caption.position = "plot",
      plot.caption = element_text(
        size = sizes$caption, hjust = 0, color = palette$text_light,
        margin = margin(t = 12), lineheight = 1.2
      ),
      axis.title = element_text(size = sizes$axis_title,
                                color = palette$text_sub),
      axis.text = element_text(size = sizes$axis_text,
                               color = palette$text_main),
      strip.text = element_text(family = config$FONTS$head, face = "bold",
                                size = sizes$axis_title, hjust = 0),
      legend.position = "none",
      panel.grid.minor = element_blank(),
      panel.grid.major.y = if (grid %in% c("y", "xy")) grid_line else
        element_blank(),
      panel.grid.major.x = if (grid %in% c("x", "xy")) grid_line else
        element_blank(),
      plot.margin = margin(14, 16, 10, 14)
    )
}

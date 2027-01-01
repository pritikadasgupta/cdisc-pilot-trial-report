# Author: Golapri Rose
# File: build_all.R
# Description: Rebuild every table and figure from the source data.
#   Run from the project root: Rscript scripts/build_all.R

for (file in c("config_theme.R", "commons.R", "stats_helpers.R",
               "data_builders.R", "table_demographics.R", "table_primary.R",
               "table_adverse_events.R", "plot_km.R", "plot_ae_risk.R",
               "plot_edish.R", "export.R")) {
  source(file.path("R", file))
}
register_fonts(CONFIG)

# Data -------------------------------------------------------------------------

adsl <- build_adsl(CONFIG)
adas_baseline <- build_adas(CONFIG, week = 0)
adas_week_24 <- build_adas(CONFIG, week = 24)
teae <- build_teae(CONFIG)
ttde <- build_ttde(CONFIG)
liver <- build_liver_peaks(CONFIG)

# Tables -----------------------------------------------------------------------

teae_summary <- build_teae_summary(teae, adsl)
tables <- list(
  "t14-1-01_populations" = build_populations_table(adsl),
  "t14-2-01_demographics" = build_demographics_table(adsl),
  "t14-3-01_adas_cog_week_24" = build_primary_table(adas_baseline,
                                                    adas_week_24),
  "t14-5-01_adverse_events" = build_teae_table(teae_summary)
)
for (name in names(tables)) {
  export_table_csv(tables[[name]],
                   file.path("outputs", "tables", paste0(name, ".csv")))
}

# Figures ----------------------------------------------------------------------

export_plot_png(plot_time_to_dermatologic_event(ttde, CONFIG),
                "outputs/figs/f14-1_time_to_dermatologic_event.png",
                width = 8, height = 6.4)
export_plot_png(plot_ae_risk_difference(teae_summary, CONFIG),
                "outputs/figs/adverse_event_risk_difference.png",
                width = 9.5, height = 7.4)
export_plot_png(plot_edish(liver, CONFIG),
                "outputs/figs/edish_liver_tests.png",
                width = 7, height = 6.6)

message("Built ", length(tables), " tables and 3 figures in outputs/.")

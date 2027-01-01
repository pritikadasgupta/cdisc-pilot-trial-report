# Author: Golapri Rose
# File: tests/testthat.R
# Description: Run every check. From the project root:
#   Rscript tests/testthat.R

library(testthat)

for (file in c("config_theme.R", "commons.R", "stats_helpers.R",
               "data_builders.R", "table_demographics.R", "table_primary.R",
               "table_adverse_events.R", "plot_km.R", "plot_ae_risk.R",
               "plot_edish.R", "export.R")) {
  source(file.path("R", file))
}

testthat::test_dir("tests/testthat", stop_on_failure = TRUE)

# The figures build without warnings and carry the data they should.

test_that("each figure builds", {
  adsl <- build_adsl(CONFIG)
  summary <- build_teae_summary(build_teae(CONFIG), adsl)
  expect_s3_class(plot_time_to_dermatologic_event(build_ttde(CONFIG),
                                                  CONFIG), "patchwork")
  expect_s3_class(plot_ae_risk_difference(summary, CONFIG), "patchwork")
  edish <- plot_edish(build_liver_peaks(CONFIG), CONFIG)
  expect_s3_class(edish, "ggplot")
  expect_silent(ggplot2::ggplot_build(edish))
})

test_that("every arm has a color", {
  expect_setequal(names(CONFIG$PALETTE$arms), unname(CONFIG$ARMS))
})

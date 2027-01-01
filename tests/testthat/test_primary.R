# Published values: Table 14-3.01 as reproduced by the R Consortium
# R Submission Pilot 1 (output/tlf-primary.rtf).

adas_baseline <- build_adas(CONFIG, week = 0)
adas_week_24 <- build_adas(CONFIG, week = 24)
models <- fit_adas_models(adas_week_24)

test_that("the efficacy population has 79, 81 and 74 participants", {
  expect_equal(as.vector(table(adas_week_24$arm)), c(79, 81, 74))
  expect_equal(as.vector(table(adas_baseline$arm)), c(79, 81, 74))
})

test_that("summary statistics match the published table", {
  mean_by_arm <- function(x, arm) round(as.vector(tapply(x, arm, mean)), 1)
  sd_by_arm <- function(x, arm) round(as.vector(tapply(x, arm, sd)), 2)
  expect_equal(mean_by_arm(adas_baseline$score, adas_baseline$arm),
               c(24.1, 24.4, 21.3))
  expect_equal(sd_by_arm(adas_baseline$score, adas_baseline$arm),
               c(12.19, 12.92, 11.74))
  expect_equal(mean_by_arm(adas_week_24$score, adas_week_24$arm),
               c(26.7, 26.4, 22.8))
  expect_equal(mean_by_arm(adas_week_24$change, adas_week_24$arm),
               c(2.5, 2.0, 1.5))
  expect_equal(sd_by_arm(adas_week_24$change, adas_week_24$arm),
               c(5.80, 5.55, 4.26))
})

test_that("the dose-response p-value is 0.245", {
  p <- summary(models$dose)$coefficients["dose", "Pr(>|t|)"]
  expect_equal(round(p, 3), 0.245)
})

test_that("pairwise differences in LS means match the published table", {
  contrasts <- compare_arms(models$arm)
  expect_equal(round(contrasts$estimate, 1), c(-0.5, -1.0, -0.5))
  expect_equal(round(contrasts$se, 2), c(0.82, 0.84, 0.84))
  expect_equal(round(contrasts$lower, 1), c(-2.1, -2.7, -2.2))
  expect_equal(round(contrasts$upper, 1), c(1.1, 0.7, 1.1))
  expect_equal(round(contrasts$p_value, 3), c(0.569, 0.233, 0.520))
})

test_that("the contrasts agree with refitting on a new reference arm", {
  # An independent route to the high minus low comparison.
  releveled <- adas_week_24
  releveled$arm <- stats::relevel(releveled$arm, ref = "Xanomeline low dose")
  refit <- stats::lm(change ~ arm + site_group + baseline, data = releveled)
  direct <- summary(refit)$coefficients["armXanomeline high dose", ]
  contrasts <- compare_arms(models$arm)
  expect_equal(contrasts$estimate[3], unname(direct["Estimate"]))
  expect_equal(contrasts$se[3], unname(direct["Std. Error"]))
  expect_equal(contrasts$p_value[3], unname(direct["Pr(>|t|)"]))
})

test_that("the display table carries the same numbers", {
  table <- build_primary_table(adas_baseline, adas_week_24)
  dose <- table[table$section == "Dose response", ]
  expect_equal(dose[["Xanomeline high dose"]], "0.245")
  high <- table[table$section == "Xanomeline minus placebo",
                "Xanomeline high dose"]
  expect_equal(high, c("\u22121.0 (0.84)", "(\u22122.7, 0.7)", "0.233"))
})

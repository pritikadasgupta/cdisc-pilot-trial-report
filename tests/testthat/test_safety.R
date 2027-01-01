# Published values: Table 12-1, section 12.3.3 and Figure 14-1 of the CDISC
# pilot study report.

adsl <- build_adsl(CONFIG)
teae <- build_teae(CONFIG)
summary <- build_teae_summary(teae, adsl)
ttde <- build_ttde(CONFIG)

counts_for <- function(term) {
  rows <- summary[summary$term == term, ]
  rows$n[order(rows$arm)]
}

test_that("participants with any adverse event match the report", {
  expect_equal(counts_for("Any adverse event"), c(65, 77, 76))
  placebo <- summary[summary$term == "Any adverse event" &
                       summary$arm == "Placebo", ]
  expect_equal(round(placebo$percent, 1), 75.6)
})

test_that("the common adverse events match Table 12-1", {
  published <- list(
    "Sinus Bradycardia" = c(2, 7, 8),
    "Vomiting" = c(3, 3, 7),
    "Nausea" = c(3, 3, 6),
    "Diarrhoea" = c(9, 4, 4),
    "Application Site Pruritus" = c(6, 22, 22),
    "Application Site Erythema" = c(3, 12, 15),
    "Application Site Irritation" = c(3, 9, 9),
    "Application Site Dermatitis" = c(5, 9, 7),
    "Application Site Vesicles" = c(1, 4, 6),
    "Fatigue" = c(1, 5, 5),
    "Nasopharyngitis" = c(2, 4, 6),
    "Upper Respiratory Tract Infection" = c(6, 1, 3),
    "Dizziness" = c(2, 8, 11),
    "Headache" = c(3, 3, 5),
    "Cough" = c(1, 5, 5),
    "Pruritus" = c(8, 21, 26),
    "Erythema" = c(8, 14, 14),
    "Rash" = c(5, 13, 9),
    "Hyperhidrosis" = c(2, 4, 8),
    "Skin Irritation" = c(3, 6, 5),
    "Blister" = c(0, 5, 1)
  )
  expect_setequal(setdiff(unique(summary$term), "Any adverse event"),
                  names(published))
  for (term in names(published)) {
    expect_equal(counts_for(term), published[[term]], info = term)
  }
})

test_that("the risk difference interval matches Newcombe's example", {
  # Newcombe 1998, 56/70 against 48/80, method 10: 0.0524 to 0.3339.
  result <- compute_risk_difference(56, 70, 48, 80)
  expect_equal(result$estimate, 0.2)
  expect_equal(round(result$lower, 4), 0.0524)
  expect_equal(round(result$upper, 4), 0.3339)
})

test_that("risk differences stay within bounds when a count is zero", {
  blister <- summary[summary$term == "Blister" &
                       summary$arm == "Xanomeline low dose", ]
  expect_gt(blister$lower, -100)
  expect_lt(blister$upper, 100)
  expect_lt(blister$lower, blister$difference)
  expect_true(all(is.na(summary$difference[summary$arm == "Placebo"])))
})

test_that("dermatologic events match the report: 29, 62 and 61", {
  expect_equal(as.vector(tapply(ttde$event, ttde$arm, sum)), c(29, 62, 61))
  expect_equal(as.vector(table(ttde$arm)), c(86, 84, 84))
})

test_that("median time to a first event matches the report", {
  numbers <- summarize_ttde(ttde)$by_arm
  expect_true(is.na(numbers$median[1]))
  expect_equal(numbers$median[2:3], c(33, 36))
  expect_equal(numbers$lower[2:3], c(27, 24))
  expect_equal(numbers$upper[2:3], c(48, 46))
  expect_lt(summarize_ttde(ttde)$log_rank_p, 0.0001)
})

test_that("one participant, on placebo, is above both liver thresholds", {
  quadrants <- count_edish_quadrants(build_liver_peaks(CONFIG))
  both <- quadrants[quadrants$alt_high & quadrants$bili_high, ]
  expect_equal(nrow(both), 1)
  expect_equal(as.character(both$arm), "Placebo")
  expect_equal(both$n, 1)
})

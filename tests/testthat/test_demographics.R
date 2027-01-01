# Published values: the demographics table of the R Consortium R Submission
# Pilot 1 (output/tlf-demographic.out), which FDA reviewed, and Table
# 14-2.01 of the study report.

adsl <- build_adsl(CONFIG)
table <- build_demographics_table(adsl)

cell <- function(characteristic, statistic, column) {
  table[table$characteristic == characteristic &
          table$statistic == statistic, column]
}

test_that("age matches the published table", {
  expect_equal(cell("Age (years)", "Mean (SD)", "Placebo"), "75.2 (8.59)")
  expect_equal(cell("Age (years)", "Mean (SD)", "Xanomeline low dose"),
               "75.7 (8.29)")
  expect_equal(cell("Age (years)", "Mean (SD)", "Xanomeline high dose"),
               "74.4 (7.89)")
  expect_equal(cell("Age (years)", "Median", "Xanomeline low dose"), "77.5")
  expect_equal(cell("Age (years)", "Min, max", "Placebo"), "52, 89")
})

test_that("age groups and race match the published counts", {
  counts <- function(characteristic, statistic) {
    arms <- levels(adsl$arm)
    as.integer(sub(" .*", "", unlist(
      table[table$characteristic == characteristic &
              table$statistic == statistic, arms]
    )))
  }
  expect_equal(counts("Age group", "Under 65"), c(14, 8, 11))
  expect_equal(counts("Age group", "65 to 80"), c(42, 47, 55))
  expect_equal(counts("Age group", "Over 80"), c(30, 29, 18))
  expect_equal(counts("Race", "White"), c(78, 78, 74))
  expect_equal(counts("Race", "Black or African American"), c(8, 6, 9))
  expect_equal(counts("Race", "American Indian or Alaska Native"),
               c(0, 0, 1))
})

test_that("baseline measures match the published table", {
  expect_equal(cell("MMSE total score", "Mean (SD)", "Xanomeline high dose"),
               "18.5 (4.16)")
  expect_equal(cell("Baseline weight (kg)", "Mean (SD)", "Placebo"),
               "62.8 (12.77)")
  expect_equal(cell("Baseline height (cm)", "Min, max",
                    "Xanomeline low dose"), "135.9, 195.6")
  expect_equal(cell("Baseline BMI (kg/m\u00b2)", "Mean (SD)",
                    "Xanomeline low dose"), "25.1 (4.27)")
})

test_that("percentages in each arm add up to 100", {
  for (arm in levels(adsl$arm)) {
    sex <- table[table$characteristic == "Sex", arm]
    percent <- as.numeric(sub(".*\\((.*)%\\)", "\\1", sex))
    expect_equal(sum(percent), 100, tolerance = 0.11)
  }
})

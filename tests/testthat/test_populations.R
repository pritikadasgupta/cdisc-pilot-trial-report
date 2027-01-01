# Published values: Table 14-1.01 of the CDISC pilot study report.

adsl <- build_adsl(CONFIG)

test_that("254 participants were randomized, 86, 84 and 84 per arm", {
  expect_equal(nrow(adsl), 254)
  expect_equal(as.vector(table(adsl$arm)), c(86, 84, 84))
  expect_equal(anyDuplicated(adsl$USUBJID), 0)
})

test_that("population counts match Table 14-1.01", {
  count <- function(flag) as.vector(tapply(flag, adsl$arm, sum))
  expect_equal(count(adsl$SAFFL == "Y"), c(86, 84, 84))
  expect_equal(count(adsl$EFFFL == "Y"), c(79, 81, 74))
  expect_equal(count(adsl$completed_week_24), c(60, 28, 30))
  expect_equal(count(adsl$completed_study), c(58, 25, 27))
})

test_that("the populations table shows the same counts", {
  table <- build_populations_table(adsl)
  expect_equal(table$Placebo[table$population == "Efficacy"], "79 (92%)")
  expect_equal(table$Total[table$population == "Completed the study"],
               "110 (43%)")
})

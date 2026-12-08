## initialB = NA (start at maxANPP in Biomass_core) must error clearly, not be silently reinterpreted.

test_that("initialB = NA errors with an explanation", {
  expect_error(checkInitialB(NA, 9), "NA.*not allowed.*maxANPP")
  expect_error(checkInitialB(NA_real_, 9), "not allowed")
})

test_that("initialB not above minCohortBiomass errors", {
  expect_error(checkInitialB(9, 9), "greater than")
  expect_error(checkInitialB(5, 9), "greater than")
})

test_that("a valid initialB passes", {
  expect_true(checkInitialB(10, 9))
})

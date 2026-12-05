test_that("cleaning records invalid observations", {
  d <- data.frame(Concentration = c(1:8, 1, -1), Absorbance = c(1:8, 1, NA))
  x <- cmc_clean_data(d)
  expect_equal(nrow(x$data), 8)
  expect_equal(nrow(x$removed), 2)
})

test_that("cleaning fails informatively for insufficient data", {
  d <- data.frame(Concentration = 1:4, Absorbance = 1:4)
  expect_error(cmc_clean_data(d), "Insufficient valid observations")
})

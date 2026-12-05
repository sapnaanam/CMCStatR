test_that("the bundled synthetic example has its documented structure", {
  workbook <- system.file("extdata", "example_CMC.xlsx", package = "CMCStatR")
  expect_identical(readxl::excel_sheets(workbook), "Sheet1")
  data <- readxl::read_excel(workbook)
  expect_identical(names(data), c("Concentration", "Absorbance"))
  expect_equal(nrow(data), 24L)
  expect_equal(data$Concentration, round(seq(0.001, 0.012, length.out = 24L), 12L))
  expect_true(all(is.finite(data$Absorbance) & data$Absorbance > 0))
})

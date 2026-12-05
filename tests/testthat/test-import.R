test_that("import validates absent input", {
  expect_error(cmc_import_excel("does-not-exist.xlsx"), "cannot be found")
})

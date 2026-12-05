test_that("input audit records ordinary and Unicode cleaning", {
  data <- cmc_breakpoint_fixture()
  data$Concentration <- as.character(data$Concentration)
  data$Absorbance <- as.character(data$Absorbance)
  data$Concentration[1] <- paste0(" ", data$Concentration[1], "\u00a0")
  data$Absorbance[2] <- paste0("\u200b", data$Absorbance[2], " ")
  path <- cmc_fixture_workbook(data)

  imported <- cmc_import_excel(path)
  audit <- attr(imported, "input_cleaning")
  expect_equal(audit$cells_cleaned, 2L)
  expect_equal(audit$unicode_cells_cleaned, 1L)
  expect_equal(audit$whitespace_cells_cleaned, 2L)
  expect_equal(imported$Concentration[1], cmc_breakpoint_fixture()$Concentration[1])
})

test_that("scientific notation is imported as numeric data", {
  data <- cmc_breakpoint_fixture()
  data$Concentration <- sprintf("%.2e", data$Concentration)
  path <- cmc_fixture_workbook(data)
  imported <- cmc_import_excel(path)
  expect_equal(imported$Concentration, as.numeric(data$Concentration))
})

test_that("multiple worksheets require an explicit valid selection", {
  path <- tempfile(fileext = ".xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "First")
  openxlsx::writeData(wb, "First", cmc_breakpoint_fixture())
  openxlsx::addWorksheet(wb, "Second")
  openxlsx::writeData(wb, "Second", cmc_breakpoint_fixture())
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)

  expect_error(cmc_import_excel(path), "multiple worksheets")
  expect_error(cmc_import_excel(path, sheet = "Absent"), "Incorrect sheet selection")
  expect_equal(nrow(cmc_import_excel(path, sheet = "Second")), 14L)
})

test_that("invalid numeric cells identify their Excel row and column", {
  data <- cmc_breakpoint_fixture()
  data$Absorbance[4] <- "not-a-number"
  path <- cmc_fixture_workbook(data)
  expect_error(cmc_import_excel(path), "Absorbance data rows 4")
})

test_that("duplicate rows are audited while non-identical replicates are retained", {
  data <- cmc_breakpoint_fixture()
  data <- rbind(data, data[1, ], transform(data[2, ], Absorbance = Absorbance + 0.002))
  cleaned <- cmc_clean_data(data)
  expect_equal(cleaned$duplicate_rows, 1L)
  expect_true(any(cleaned$data$Concentration == data$Concentration[2]))
  reps <- CMCStatR:::.cmc_replicate_summary(cleaned$data)
  expect_true(reps$number_of_replicates >= 1L)
})

test_that("replicate summaries retain high-precision concentration groups", {
  concentration <- c(0.001234567890123, 0.001234567890123,
                     0.002345678901234, 0.002345678901234,
                     0.003456789012345)
  data <- data.frame(Concentration = concentration, Absorbance = c(1, 3, 2, 5, 9))
  summary <- CMCStatR:::.cmc_replicate_summary(data)

  expect_equal(summary$number_of_replicates, 2L)
  expect_equal(summary$table$observations, c(2L, 2L))
  expect_equal(summary$table$mean_absorbance, c(2, 3.5))
  expect_equal(summary$table$min_absorbance, c(1, 2))
  expect_equal(summary$table$max_absorbance, c(3, 5))
  expect_true(all(is.finite(unlist(summary$table[c("min_absorbance", "max_absorbance")]))) )
})

test_that("audit wording reflects cleaning and import behaviour", {
  data <- cmc_breakpoint_fixture()
  data$Absorbance[1] <- -0.1
  imported <- data
  attr(imported, "input_audit") <- list(
    column_names_detected = names(imported), sheet_used = "Sheet1",
    available_sheets = "Sheet1", warnings = character()
  )
  cleaned <- cmc_clean_data(imported)
  audit <- CMCStatR:::.cmc_input_audit(imported, cleaned)
  audit_table <- CMCStatR:::.cmc_input_audit_table(audit)

  expect_true(any(cleaned$removed$reason_removed == "negative absorbance"))
  expect_false(any(grepl("Negative absorbance values were retained", audit$import_warnings, fixed = TRUE)))
  expect_true("Rows removed during cleaning" %in% audit_table$Metric)
  expect_true("Invalid rows removed during cleaning" %in% audit_table$Metric)
})

test_that("cleaned-data checksums are deterministic", {
  data <- cmc_breakpoint_fixture()
  expect_identical(CMCStatR:::.cmc_sha256(data), CMCStatR:::.cmc_sha256(data))
  expect_match(CMCStatR:::.cmc_sha256(data), "^[a-f0-9]{64}$")
})

test_that("report export includes audit content and companion files", {
  skip_on_cran()
  path <- cmc_fixture_workbook()
  result <- cmc_analyze(path, bootstrap_reps = 200L, seed = 99L)
  out <- tempfile("cmc-audit-")
  files <- cmc_export_results(result, out)
  report <- readLines(files[["markdown"]], warn = FALSE)
  expect_true(any(grepl("Cleaned Data Preview", report, fixed = TRUE)))
  expect_true(file.exists(files[["cleaned_csv"]]))
  expect_true(file.exists(files[["audit_log"]]))
})

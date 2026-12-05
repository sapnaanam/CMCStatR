test_that("segmented regression recovers a known breakpoint", {
  fit <- CMCStatR:::.cmc_fit_segmented(cmc_breakpoint_fixture())

  expect_s3_class(fit$model, "segmented")
  expect_lt(abs(unname(fit$estimate) - 0.006), 0.002)
  gradient_ci <- segmented::confint.segmented(fit$model, method = "gradient")
  expect_equal(
    fit$confidence_interval,
    unname(as.numeric(gradient_ci[1, grep("CI.*\\.(low|up)$", colnames(gradient_ci), ignore.case = TRUE)]))
  )
  expect_true(is.finite(fit$davies$p_value))
})

test_that("Davies test does not support a breakpoint in linear data", {
  fit <- CMCStatR:::.cmc_fit_segmented(cmc_no_breakpoint_fixture())

  expect_true(is.finite(fit$davies$p_value))
  expect_gte(fit$davies$p_value, 0.05)
})

test_that("two-line fitting validates its primary breakpoint", {
  fit <- CMCStatR:::.cmc_fit_twoline(cmc_breakpoint_fixture())
  invalid <- CMCStatR:::.cmc_fit_twoline(data.frame(
    Concentration = 1:12,
    Absorbance = 1 + 2 * (1:12)
  ))

  expect_lt(abs(unname(fit$estimate) - 0.006), 0.002)
  expect_true(is.na(invalid$estimate))
  expect_match(invalid$validation_warning, "not reported")
})

test_that("diagnostics return observation-level and test summaries", {
  fit <- CMCStatR:::.cmc_fit_segmented(cmc_breakpoint_fixture(), compute_davies = FALSE)
  diagnostics <- CMCStatR:::.cmc_diagnostics(fit$model)

  expect_equal(nrow(diagnostics$table), nrow(cmc_breakpoint_fixture()))
  expect_true(all(c("Shapiro_Wilk_p", "Breusch_Pagan_p", "Durbin_Watson_p") %in% names(diagnostics$summary)))
  expect_true(all(c("residual", "qq", "influence") %in% names(diagnostics$plots)))
})

test_that("analysis, plot, and export complete for a valid Excel workbook", {
  result <- cmc_analyze(cmc_fixture_workbook(), bootstrap_reps = 200L, seed = 42L)
  output <- tempfile("cmc_export_")
  files <- cmc_export_results(result, output)

  expect_s3_class(result, "cmc_result")
  expect_true(all(c("segmented", "twoline", "bootstrap", "leave_one_out", "diagnostics") %in% names(result)))
  expect_s3_class(cmc_plot_main(result), "ggplot")
  expect_true(file.exists(files[["workbook"]]))
  expect_true(file.exists(files[["markdown"]]))
  expect_match(result$interpretation, "statistical evidence of a change in slope")
  expect_match(result$interpretation, "requires appropriate experimental evidence")
  expect_true(any(readLines(files[["markdown"]]) == result$interpretation))
  expect_true(dir.exists(files[["figures"]]))
})

test_that("parallel bootstrap requests are explicitly reported as serial", {
  expect_message(
    CMCStatR:::.cmc_bootstrap(cmc_breakpoint_fixture(), reps = 200L, seed = 42L, parallel = TRUE, ncpus = 2L),
    "not implemented"
  )
})

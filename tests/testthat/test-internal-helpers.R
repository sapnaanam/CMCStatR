test_that("internal helper registry is complete", {
  ns <- asNamespace("CMCStatR")
  required <- c(
    ".cmc_abort", ".cmc_try", ".cmc_log", ".cmc_metrics", ".cmc_theme",
    ".cmc_ci", ".cmc_explore", ".cmc_fit_linear", ".cmc_fit_segmented",
    ".cmc_fit_twoline", ".cmc_bootstrap", ".cmc_leave_one_out",
    ".cmc_diagnostics", ".cmc_compare", ".cmc_interpret", ".cmc_render_reports"
  )
  expect_true(all(vapply(required, exists, logical(1), envir = ns, inherits = FALSE)))
})

test_that("Monte Carlo dataset generation is deterministic and continuous", {
  data <- CMCStatR:::mc_generate_dataset(0.5, 11, 0, 1, 2, 4, 1)
  expect_identical(names(data), c("Concentration", "Absorbance"))
  expect_identical(data, CMCStatR:::mc_generate_dataset(0.5, 11, 0, 1, 2, 4, 1))
  expect_equal(2 + 4 * 0.5, 2 + 4 * 0.5 + 1 * (0.5 - 0.5))
  expect_equal(data$Absorbance[6], 4)
})

test_that("noise is reproducible and preserves concentrations", {
  data <- CMCStatR:::mc_generate_dataset(0.5, 11, 0, 1, 2, 4, 1)
  first <- CMCStatR:::mc_add_noise(data, sigma = 0.1, seed = 11)
  second <- CMCStatR:::mc_add_noise(data, sigma = 0.1, seed = 11)
  expect_identical(first, second)
  expect_identical(first$Concentration, data$Concentration)
  expect_identical(CMCStatR:::mc_add_noise(data, sigma = 0, seed = 1)$Absorbance, data$Absorbance)
})

test_that("noise preserves extra columns, validates absorbance, and preserves RNG state", {
  data <- CMCStatR:::mc_generate_dataset(0.5, 11, 0, 1, 2, 4, 1)
  data$label <- letters[seq_len(nrow(data))]
  first <- CMCStatR:::mc_add_noise(data, sigma = 0.1, seed = 1)
  second <- CMCStatR:::mc_add_noise(data, sigma = 0.1, seed = 2)
  expect_identical(first$label, data$label)
  expect_false(identical(first$Absorbance, second$Absorbance))
  expect_error(CMCStatR:::mc_add_noise(transform(data, Absorbance = as.character(Absorbance)), 0.1), "Invalid simulated absorbance")

  set.seed(123)
  before <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  CMCStatR:::mc_add_noise(data, sigma = 0.1, seed = 1)
  expect_identical(get(".Random.seed", envir = .GlobalEnv, inherits = FALSE), before)
})

test_that("seeded noise does not create a caller RNG state when none exists", {
  data <- CMCStatR:::mc_generate_dataset(0.5, 11, 0, 1, 2, 4, 1)
  had_random_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_random_seed) original_random_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_random_seed) assign(".Random.seed", original_random_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  if (had_random_seed) rm(".Random.seed", envir = .GlobalEnv)

  CMCStatR:::mc_add_noise(data, sigma = 0.1, seed = 1)
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})

test_that("Monte Carlo helpers reject invalid input", {
  expect_error(CMCStatR:::mc_generate_dataset(0.5, 3, 0, 1, 0, 1, 2), "n_points")
  expect_error(CMCStatR:::mc_generate_dataset(1, 10, 0, 1, 0, 1, 2), "true_cmc")
  expect_error(CMCStatR:::mc_add_noise(data.frame(x = 1), 0.1), "Concentration")
  expect_error(CMCStatR:::mc_add_noise(data.frame(Concentration = 1, Absorbance = 1), -1), "sigma")
})

test_that("a single simulation returns the required result structure", {
  design <- list(id = 1, true_cmc = 0.006, n_points = 14,
                 concentration_min = 0.001, concentration_max = 0.012,
                 intercept = 0.08, slope_before = 15, slope_after = 3,
                 sigma = 0.001, seed = 10)
  result <- CMCStatR:::mc_run_one_simulation(design)
  required <- c("id", "true_cmc", "has_breakpoint", "n", "concentration_min",
                "concentration_max", "intercept", "slope_before", "slope_after",
                "sigma", "seed", "estimated_cmc", "ci_lower", "ci_upper",
                "ci_covers_true", "error", "absolute_error", "fit_success",
                "davies_statistic", "davies_p_value", "R_squared",
                "Adjusted_R_squared", "RMSE", "RSS", "AIC", "BIC")
  expect_equal(nrow(result), 1L)
  expect_true(all(required %in% names(result)))
  expect_true(is.logical(result$fit_success))
})

noiseless_null_design <- list(
  id = 1, true_cmc = 0.5, n_points = 4,
  concentration_min = 0, concentration_max = 1,
  intercept = 0, slope_before = 1, slope_after = 1,
  sigma = 0, seed = 1, has_breakpoint = FALSE
)

test_that("failed fits are retained rather than propagated", {
  local_mocked_bindings(
    .cmc_fit_segmented = function(...) stop("injected segmented fitting error"),
    .package = "CMCStatR"
  )
  result <- CMCStatR:::mc_run_one_simulation(noiseless_null_design)
  expect_equal(nrow(result), 1L)
  expect_identical(result$id, 1L)
  expect_false(result$fit_success)
  expect_identical(result$error, "injected segmented fitting error")
  unavailable <- c("estimated_cmc", "ci_lower", "ci_upper", "ci_covers_true",
                   "absolute_error", "davies_statistic", "davies_p_value",
                   "R_squared", "Adjusted_R_squared", "RMSE", "RSS", "AIC", "BIC")
  expect_true(all(is.na(result[unavailable])))

  combined <- mc_summarize_results(result)
  expect_equal(combined$total_simulations, 1L)
  expect_equal(combined$successful_fits, 0L)
  expect_equal(combined$failed_fits, 1L)
  expect_equal(combined$convergence_rate, 0)
  expect_true(is.na(combined$false_positive_rate))
  expect_equal(combined$all_attempt_false_positive_rate, 0)
})

test_that("the real noiseless null fit respects the reporting contract", {
  result <- CMCStatR:::mc_run_one_simulation(noiseless_null_design)
  expect_equal(nrow(result), 1L)
  expect_false(result$has_breakpoint)
  expect_identical(result$fit_success, is.finite(result$estimated_cmc))
  expect_type(result$error, "character")
  if (result$fit_success) {
    expect_true(is.na(result$error))
    expect_true(all(is.finite(c(result$ci_lower, result$ci_upper))))
  } else {
    expect_true(all(is.na(result[c("estimated_cmc", "ci_lower", "ci_upper")])))
  }
  expect_true(all(is.na(result[c("absolute_error", "ci_covers_true")])))

  combined <- mc_summarize_results(result)
  expect_equal(combined$total_simulations, 1L)
  expect_equal(combined$successful_fits, as.integer(result$fit_success))
  expect_equal(combined$failed_fits, as.integer(!result$fit_success))
  expect_equal(combined$convergence_rate, as.numeric(result$fit_success))
  expect_true(all(is.na(combined[c("bias", "RMSE", "ci_coverage_rate")])))

  eligible <- result$fit_success && is.finite(result$davies_p_value)
  rejected <- eligible && result$davies_p_value < 0.05
  expect_equal(combined$false_positive_rate,
               if (eligible) as.numeric(rejected) else NA_real_)
  expect_equal(combined$all_attempt_false_positive_rate, as.numeric(rejected))
})

test_that("summary uses eligible denominators and never produces NaN", {
  results <- data.frame(
    true_cmc = c(1, 1, 1), has_breakpoint = TRUE, n = 20L, sigma = 0.1,
    slope_before = 2, slope_after = 1, estimated_cmc = c(1.1, NA, 0.9),
    fit_success = c(TRUE, FALSE, TRUE), ci_lower = c(0.8, NA, 0.8),
    ci_upper = c(1.2, NA, 1.2), ci_covers_true = c(TRUE, NA, TRUE),
    davies_p_value = c(0.01, NA, 0.02), R_squared = c(0.9, NA, 0.8)
  )
  summary <- mc_summarize_results(results)
  expect_equal(summary$total_simulations, 3)
  expect_equal(summary$successful_fits, 2)
  expect_equal(summary$failed_fits, 1)
  expect_equal(summary$convergence_rate, 2 / 3)
  expect_equal(summary$ci_coverage_rate, 1)
  expect_false(any(is.nan(as.matrix(summary[vapply(summary, is.numeric, logical(1))]))))
})

test_that("summary returns NA for groups without estimates or confidence intervals", {
  no_estimates <- data.frame(
    true_cmc = c(1, 1), has_breakpoint = TRUE, n = 20L, sigma = 0.1,
    slope_before = 2, slope_after = 1, estimated_cmc = c(NA_real_, NA_real_),
    fit_success = c(FALSE, FALSE), ci_lower = c(NA_real_, NA_real_),
    ci_upper = c(NA_real_, NA_real_), ci_covers_true = c(NA, NA),
    davies_p_value = c(NA_real_, NA_real_), R_squared = c(NA_real_, NA_real_)
  )
  summary <- mc_summarize_results(no_estimates)
  expect_equal(summary$successful_fits, 0L)
  expect_true(all(is.na(summary[c("mean_estimated_cmc", "bias", "absolute_bias", "empirical_sd", "RMSE", "mean_absolute_error", "ci_coverage_rate", "mean_ci_width", "median_davies_p_value", "mean_R_squared")])))
  expect_false(any(is.nan(as.matrix(summary[vapply(summary, is.numeric, logical(1))]))))

  no_ci <- no_estimates
  no_ci$estimated_cmc <- c(0.9, 1.1)
  no_ci$fit_success <- c(TRUE, TRUE)
  no_ci$R_squared <- c(0.8, 0.9)
  summary_no_ci <- mc_summarize_results(no_ci)
  expect_true(is.na(summary_no_ci$ci_coverage_rate))
  expect_true(is.na(summary_no_ci$mean_ci_width))
})

test_that("the documented small Monte Carlo example executes", {
  validation <- mc_validate(
    true_cmc = 0.006, n_points = 14, sigma = 0.001,
    slope_before = 15, slope_after = 3, replications = 2,
    concentration_min = 0.001, concentration_max = 0.012,
    intercept = 0.08, seed = 2026, progress = FALSE
  )
  expect_s3_class(validation, "cmc_mc_validation")
  expect_s3_class(mc_summarize_results(validation$results), "data.frame")
})

test_that("null designs use a single linear response", {
  true_cmc <- 0.5
  null_data <- CMCStatR:::mc_generate_dataset(
    true_cmc = true_cmc, n_points = 11, concentration_min = 0,
    concentration_max = 1, intercept = 2, slope_before = 4, slope_after = 4
  )
  expect_lt(max(abs(stats::residuals(stats::lm(Absorbance ~ Concentration, data = null_data)))), 1e-12)
  result <- suppressWarnings(CMCStatR:::mc_run_one_simulation(list(
    id = 1, true_cmc = true_cmc, n_points = 11, concentration_min = 0,
    concentration_max = 1, intercept = 2, slope_before = 4, slope_after = 1,
    sigma = 0, seed = 1, has_breakpoint = FALSE
  )))
  expect_false(result$has_breakpoint)
  expect_true(is.na(result$absolute_error))
  expect_true(is.na(result$ci_covers_true))
})

test_that("mc_validate is deterministic and supports condition grids", {
  args <- list(true_cmc = c(0.005, 0.006), n_points = 14, sigma = c(0.001, 0.002),
               replications = 1, concentration_min = 0.001, concentration_max = 0.012,
               intercept = 0.08, slope_before = 15, slope_after = 3,
               seed = 42, progress = FALSE)
  first <- do.call(mc_validate, args)
  second <- do.call(mc_validate, args)
  expect_s3_class(first, "cmc_mc_validation")
  expect_named(first, c("results", "summary", "settings"))
  expect_equal(nrow(first$results), 4L)
  expect_identical(first, second)
})


test_that("legacy null rows retain detection metrics without nominal CMC errors", {
  rows <- data.frame(
    true_cmc = 1, has_breakpoint = FALSE, n = 20L, sigma = 0.1,
    slope_before = 2, slope_after = 1, estimated_cmc = c(1.1, 0.9, NA),
    fit_success = c(TRUE, TRUE, FALSE), ci_lower = c(0.8, 0.8, NA),
    ci_upper = c(1.2, 1.2, NA), ci_covers_true = c(TRUE, TRUE, NA),
    davies_p_value = c(0.01, 0.05, NA), R_squared = c(0.9, 0.8, NA)
  )
  null <- mc_summarize_results(rows)
  expect_true(all(is.na(null[c("bias", "absolute_bias", "RMSE",
                              "mean_absolute_error", "ci_coverage_rate")])))
  expect_equal(null$false_positive_rate, 1 / 2)
  expect_equal(null$all_attempt_false_positive_rate, 1 / 3)
  expect_equal(null$convergence_rate, 2 / 3)
  expect_equal(null$failed_fits, 1L)

  rows$has_breakpoint <- TRUE
  signal <- mc_summarize_results(rows)
  expect_equal(signal$RMSE, 0.1)
  expect_equal(signal$ci_coverage_rate, 1)
  expect_true(is.na(signal$false_positive_rate))
})

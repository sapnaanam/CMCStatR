# Monte Carlo validation utilities ---------------------------------------

.mc_assert_numeric_scalar <- function(x, name, lower = -Inf, inclusive = TRUE) {
  valid <- is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x)
  if (valid) valid <- if (inclusive) x >= lower else x > lower
  if (!valid) {
    comparator <- if (inclusive) "at least" else "greater than"
    .cmc_abort(
      paste0("Invalid `", name, "`"),
      paste0("`", name, "` must be one finite numeric value ", comparator, " ", lower, "."),
      "Correct the simulation design and run the validation again."
    )
  }
  invisible(TRUE)
}

.mc_mean_or_na <- function(x) if (length(x)) mean(x) else NA_real_
.mc_median_or_na <- function(x) if (length(x)) stats::median(x) else NA_real_

#' Generate a synthetic continuous two-phase CMC dataset
#'
#' Creates a noise-free dataset from two lines joined continuously at a known
#' critical micelle concentration (CMC). This function is intended for
#' validation of the package's existing estimator; it does not alter the
#' analysis workflow.
#'
#' @param true_cmc Numeric scalar giving the known CMC, strictly inside the
#'   concentration range.
#' @param n_points Integer-like scalar giving the number of observations
#'   (at least four).
#' @param concentration_min,concentration_max Finite numeric scalars defining
#'   the concentration range.
#' @param intercept Numeric scalar intercept of the line below the CMC.
#' @param slope_before,slope_after Numeric scalars giving the slopes below and
#'   above the CMC, respectively.
#'
#' @return A data frame with exactly `Concentration` and `Absorbance` columns.
#' @details The line above the CMC is anchored at the value of the lower line
#'   at `true_cmc`, ensuring that the simulated response is continuous.
#' @keywords internal
#' @examples
#' data <- CMCStatR:::mc_generate_dataset(
#'   true_cmc = 0.006, n_points = 12,
#'   concentration_min = 0.001, concentration_max = 0.012,
#'   intercept = 0.08, slope_before = 15, slope_after = 3
#' )
#' head(data)
mc_generate_dataset <- function(true_cmc,
                                n_points,
                                concentration_min,
                                concentration_max,
                                intercept,
                                slope_before,
                                slope_after) {
  .mc_assert_numeric_scalar(true_cmc, "true_cmc")
  .mc_assert_numeric_scalar(n_points, "n_points", lower = 4)
  .mc_assert_numeric_scalar(concentration_min, "concentration_min")
  .mc_assert_numeric_scalar(concentration_max, "concentration_max")
  .mc_assert_numeric_scalar(intercept, "intercept")
  .mc_assert_numeric_scalar(slope_before, "slope_before")
  .mc_assert_numeric_scalar(slope_after, "slope_after")
  if (n_points != as.integer(n_points)) {
    .cmc_abort("Invalid `n_points`", "`n_points` must be an integer-like value.", "Supply a whole number of simulated observations.")
  }
  if (concentration_min >= concentration_max) {
    .cmc_abort("Invalid concentration range", "`concentration_min` must be less than `concentration_max`.", "Supply an increasing concentration range.")
  }
  if (true_cmc <= concentration_min || true_cmc >= concentration_max) {
    .cmc_abort("Invalid true CMC", "`true_cmc` must lie strictly inside the concentration range.", "Choose a true CMC between the minimum and maximum concentration.")
  }

  concentration <- seq(concentration_min, concentration_max, length.out = as.integer(n_points))
  breakpoint_value <- intercept + slope_before * true_cmc
  below <- concentration < true_cmc
  absorbance <- numeric(length(concentration))
  absorbance[below] <- intercept + slope_before * concentration[below]
  absorbance[!below] <- breakpoint_value + slope_after * (concentration[!below] - true_cmc)
  data.frame(Concentration = concentration, Absorbance = absorbance)
}

#' Add independent Gaussian noise to a simulated CMC dataset
#'
#' @param data A data frame containing `Concentration` and `Absorbance`.
#' @param sigma Finite, non-negative numeric scalar; the Gaussian noise
#'   standard deviation.
#' @param seed Optional integer-like random-number seed.
#'
#' @return `data` with independent Gaussian noise added to `Absorbance`; all
#'   other columns, including `Concentration`, are preserved unchanged.
#' @details When `seed` is supplied, the same input produces the same noisy
#'   absorbance values without changing the caller's random-number state.
#'   Supplying `sigma = 0` leaves the absorbance values unchanged.
#' @keywords internal
#' @examples
#' noiseless <- CMCStatR:::mc_generate_dataset(0.006, 12, 0.001, 0.012, 0.08, 15, 3)
#' noisy <- CMCStatR:::mc_add_noise(noiseless, sigma = 0.002, seed = 1)
mc_add_noise <- function(data, sigma, seed = NULL) {
  if (!is.data.frame(data) || !all(c("Concentration", "Absorbance") %in% names(data))) {
    .cmc_abort("Invalid simulated data", "`data` must be a data frame containing Concentration and Absorbance columns.", "Generate data with mc_generate_dataset() or supply the required columns.")
  }
  if (!is.numeric(data$Absorbance) || any(!is.finite(data$Absorbance))) {
    .cmc_abort("Invalid simulated absorbance", "`Absorbance` must contain only finite numeric values before noise is added.", "Supply numeric simulated absorbance values or generate data with mc_generate_dataset().")
  }
  .mc_assert_numeric_scalar(sigma, "sigma", lower = 0)
  if (!is.null(seed)) {
    .mc_assert_numeric_scalar(seed, "seed")
    if (seed != as.integer(seed)) .cmc_abort("Invalid `seed`", "`seed` must be integer-like.", "Supply one whole-number random seed or NULL.")
    had_random_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    if (had_random_seed) original_random_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    on.exit({
      if (had_random_seed) {
        assign(".Random.seed", original_random_seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(as.integer(seed))
  }
  output <- data
  output$Absorbance <- output$Absorbance + stats::rnorm(nrow(output), mean = 0, sd = sigma)
  output
}

#' Run one Monte Carlo CMC simulation
#'
#' @param design A named list with required simulation-design fields: `id`,
#'   `true_cmc`, `n_points`, `concentration_min`, `concentration_max`,
#'   `intercept`, `slope_before`, `slope_after`, `sigma`, and `seed`.
#'   `has_breakpoint` is optional and defaults to `TRUE`.
#'
#' @return A one-row data frame containing design settings, segmented-fit
#'   results, confidence-interval coverage, model metrics, and any fitting
#'   error. A failed fit is recorded rather than stopping a validation run.
#'   Breakpoint absolute error and coverage are NA under the null. The raw RMSE
#'   column measures response-model fit in absorbance units.
#' @details For `has_breakpoint = FALSE`, the generated response uses the
#'   `slope_before` value on both sides of `true_cmc`, creating a single-line
#'   null dataset while retaining the requested concentration design.
#' @keywords internal
mc_run_one_simulation <- function(design) {
  required <- c("id", "true_cmc", "n_points", "concentration_min", "concentration_max",
                "intercept", "slope_before", "slope_after", "sigma", "seed")
  if (!is.list(design) || is.null(names(design)) || !all(required %in% names(design))) {
    .cmc_abort("Invalid simulation design", paste0("`design` must be a named list containing: ", paste(required, collapse = ", "), "."), "Supply a complete simulation design created by mc_validate().")
  }
  has_breakpoint <- design$has_breakpoint %||% TRUE
  if (!is.logical(has_breakpoint) || length(has_breakpoint) != 1L || is.na(has_breakpoint)) {
    .cmc_abort("Invalid `has_breakpoint`", "`has_breakpoint` must be TRUE or FALSE.", "Supply one logical value.")
  }
  for (name in required) .mc_assert_numeric_scalar(design[[name]], name)
  if (design$id != as.integer(design$id) || design$seed != as.integer(design$seed)) {
    .cmc_abort("Invalid simulation identifier or seed", "`id` and `seed` must be integer-like.", "Supply whole-number identifiers and seeds.")
  }

  empty_result <- data.frame(
    id = as.integer(design$id), true_cmc = design$true_cmc, has_breakpoint = has_breakpoint,
    n = as.integer(design$n_points), concentration_min = design$concentration_min,
    concentration_max = design$concentration_max, intercept = design$intercept,
    slope_before = design$slope_before, slope_after = design$slope_after,
    sigma = design$sigma, seed = as.integer(design$seed), estimated_cmc = NA_real_,
    ci_lower = NA_real_, ci_upper = NA_real_, ci_covers_true = NA,
    error = NA_character_, absolute_error = NA_real_, fit_success = FALSE,
    davies_statistic = NA_real_, davies_p_value = NA_real_, R_squared = NA_real_,
    Adjusted_R_squared = NA_real_, RMSE = NA_real_, RSS = NA_real_, AIC = NA_real_, BIC = NA_real_,
    stringsAsFactors = FALSE
  )

  result <- tryCatch({
    dataset <- mc_generate_dataset(
      true_cmc = design$true_cmc, n_points = design$n_points,
      concentration_min = design$concentration_min, concentration_max = design$concentration_max,
      intercept = design$intercept, slope_before = design$slope_before,
      slope_after = if (has_breakpoint) design$slope_after else design$slope_before
    )
    dataset <- mc_add_noise(dataset, sigma = design$sigma, seed = design$seed)
    fit <- .cmc_fit_segmented(dataset)
    estimate <- unname(fit$estimate)
    ci <- unname(as.numeric(fit$confidence_interval))
    metrics <- fit$metrics[1, , drop = FALSE]
    success <- is.finite(estimate)
    empty_result$estimated_cmc <- if (success) estimate else NA_real_
    empty_result$fit_success <- success
    if (length(ci) >= 2L && all(is.finite(ci[1:2]))) {
      empty_result$ci_lower <- ci[1]
      empty_result$ci_upper <- ci[2]
      if (has_breakpoint) {
        empty_result$ci_covers_true <- ci[1] <= design$true_cmc && design$true_cmc <= ci[2]
      }
    }
    if (success && has_breakpoint) empty_result$absolute_error <- abs(estimate - design$true_cmc)
    empty_result$davies_statistic <- unname(fit$davies$statistic)
    empty_result$davies_p_value <- unname(fit$davies$p_value)
    for (metric in c("R_squared", "Adjusted_R_squared", "RMSE", "RSS", "AIC", "BIC")) {
      empty_result[[metric]] <- unname(metrics[[metric]])
    }
    empty_result
  }, error = function(e) {
    empty_result$error <- conditionMessage(e)
    empty_result
  })
  result
}

#' Summarize Monte Carlo CMC validation results
#'
#' @param results A data frame produced by repeated calls to
#'   `mc_run_one_simulation()`.
#'
#' @return A data frame with one row per simulation condition. It reports the
#'   number of simulations, fitting success, estimation error, confidence-
#'   interval coverage and width, Davies-test, and R-squared summaries.
#' @details Convergence is calculated over all simulations. Estimation metrics
#'   use only successful finite estimates; confidence-interval coverage uses
#'   only rows with finite interval limits. Breakpoint error and coverage are NA
#' for null conditions. Null false positives use Davies p < 0.05 among successful
#' fits with finite p-values, or among all attempts for the all-attempt rate. Groups without eligible data return
#'   `NA`, never `NaN`.
#' @export
#' @examples
#' \donttest{
#' validation <- mc_validate(replications = 2, progress = FALSE, seed = 1)
#' mc_summarize_results(validation$results)
#' }
mc_summarize_results <- function(results) {
  required <- c("true_cmc", "has_breakpoint", "n", "sigma", "slope_before", "slope_after",
                "estimated_cmc", "fit_success", "ci_lower", "ci_upper", "davies_p_value", "R_squared")
  if (!is.data.frame(results) || !all(required %in% names(results))) {
    .cmc_abort("Invalid simulation results", paste0("`results` must contain: ", paste(required, collapse = ", "), "."), "Use the `results` element returned by mc_validate().")
  }
  groups <- c("true_cmc", "has_breakpoint", "n", "sigma", "slope_before", "slope_after")
  if (!nrow(results)) return(data.frame())
  index <- split(seq_len(nrow(results)), interaction(results[groups], drop = TRUE, lex.order = TRUE))
  rows <- lapply(index, function(i) {
    x <- results[i, , drop = FALSE]
    estimated <- as.logical(x$fit_success) & is.finite(x$estimated_cmc)
    ci_available <- is.finite(x$ci_lower) & is.finite(x$ci_upper)
    estimate_values <- x$estimated_cmc[estimated]
    has_breakpoint <- x$has_breakpoint[1L]
    errors <- if (has_breakpoint) estimate_values - x$true_cmc[estimated] else numeric()
    eligible <- estimated & is.finite(x$davies_p_value)
    false_positives <- sum(x$davies_p_value[eligible] < 0.05)
    data.frame(
      true_cmc = x$true_cmc[1], has_breakpoint = x$has_breakpoint[1], n = x$n[1],
      sigma = x$sigma[1], slope_before = x$slope_before[1], slope_after = x$slope_after[1],
      total_simulations = nrow(x), successful_fits = sum(estimated), failed_fits = sum(!estimated),
      convergence_rate = mean(estimated), mean_estimated_cmc = .mc_mean_or_na(estimate_values),
      bias = .mc_mean_or_na(errors), absolute_bias = .mc_mean_or_na(abs(errors)),
      empirical_sd = if (length(estimate_values) > 1L) stats::sd(estimate_values) else NA_real_,
      RMSE = if (length(errors)) sqrt(mean(errors^2)) else NA_real_,
      mean_absolute_error = .mc_mean_or_na(abs(errors)),
      ci_coverage_rate = if (has_breakpoint && any(ci_available)) mean(x$ci_covers_true[ci_available]) else NA_real_,
      mean_ci_width = if (any(ci_available)) .mc_mean_or_na(x$ci_upper[ci_available] - x$ci_lower[ci_available]) else NA_real_,
      median_davies_p_value = .mc_median_or_na(x$davies_p_value[is.finite(x$davies_p_value)]),
      false_positive_rate = if (!has_breakpoint && any(eligible)) false_positives / sum(eligible) else NA_real_,
      all_attempt_false_positive_rate = if (!has_breakpoint) false_positives / nrow(x) else NA_real_,
      mean_R_squared = .mc_mean_or_na(x$R_squared[estimated & is.finite(x$R_squared)]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Run a reproducible Monte Carlo validation of the segmented CMC estimator
#'
#' Constructs a full factorial simulation design, evaluates the package's
#' existing internal segmented-regression fit for each simulated dataset, and
#' returns raw and condition-level validation results.
#'
#' @param true_cmc,n_points,sigma,slope_before,slope_after Vectors of simulation
#'   conditions. Their Cartesian product defines the validation design.
#' @param replications Integer-like scalar number of independent replicates per
#'   condition.
#' @param concentration_min,concentration_max Finite numeric scalars defining
#'   the simulated concentration range.
#' @param intercept Finite numeric scalar intercept below the CMC.
#' @param seed Integer-like master seed. Per-simulation seeds are deterministically
#'   derived from this value and the simulation identifier.
#' @param has_breakpoint Logical vector. For `FALSE`, a single-line null dataset
#'   is generated so false-positive breakpoint behaviour can be assessed.
#' @param progress Logical scalar; show a text progress bar when interactive.
#'
#' @return A list with `results` (one row per simulated dataset), `summary`
#'   (one row per condition), and `settings` (the validated design settings).
#' @details This function calls `.cmc_fit_segmented()` directly, using the
#' existing packaged segmented-regression implementation and its gradient
#' confidence interval. It neither changes nor reimplements that estimator.
#' @export
#' @examples
#' \donttest{
#' validation <- mc_validate(
#'   true_cmc = 0.006, n_points = 14, sigma = 0.001,
#'   slope_before = 15, slope_after = 3, replications = 2,
#'   concentration_min = 0.001, concentration_max = 0.012,
#'   intercept = 0.08, seed = 2026, progress = FALSE
#' )
#' validation$summary
#' }
mc_validate <- function(true_cmc = 0.006,
                        n_points = 20,
                        sigma = 0.001,
                        replications = 100,
                        concentration_min = 0.001,
                        concentration_max = 0.012,
                        intercept = 0.08,
                        slope_before = 15,
                        slope_after = 3,
                        seed = 1,
                        has_breakpoint = TRUE,
                        progress = interactive()) {
  numeric_vectors <- list(true_cmc = true_cmc, n_points = n_points, sigma = sigma,
                          slope_before = slope_before, slope_after = slope_after)
  for (name in names(numeric_vectors)) {
    value <- numeric_vectors[[name]]
    if (!is.numeric(value) || !length(value) || any(!is.finite(value))) {
      .cmc_abort(paste0("Invalid `", name, "`"), paste0("`", name, "` must be a non-empty vector of finite numeric values."), "Supply valid simulation conditions.")
    }
  }
  if (any(n_points < 4 | n_points != as.integer(n_points))) .cmc_abort("Invalid `n_points`", "All `n_points` values must be integer-like and at least 4.", "Supply valid sample sizes.")
  if (any(sigma < 0)) .cmc_abort("Invalid `sigma`", "All `sigma` values must be non-negative.", "Supply non-negative noise standard deviations.")
  .mc_assert_numeric_scalar(replications, "replications", lower = 1)
  if (replications != as.integer(replications)) .cmc_abort("Invalid `replications`", "`replications` must be integer-like.", "Supply a whole number of replicates.")
  .mc_assert_numeric_scalar(concentration_min, "concentration_min")
  .mc_assert_numeric_scalar(concentration_max, "concentration_max")
  .mc_assert_numeric_scalar(intercept, "intercept")
  .mc_assert_numeric_scalar(seed, "seed")
  if (seed != as.integer(seed)) .cmc_abort("Invalid `seed`", "`seed` must be integer-like.", "Supply one whole-number master seed.")
  if (concentration_min >= concentration_max) .cmc_abort("Invalid concentration range", "`concentration_min` must be less than `concentration_max`.", "Supply an increasing concentration range.")
  if (any(true_cmc <= concentration_min | true_cmc >= concentration_max)) .cmc_abort("Invalid true CMC", "Every `true_cmc` must lie strictly inside the concentration range.", "Choose CMC values between the minimum and maximum concentration.")
  if (!is.logical(has_breakpoint) || !length(has_breakpoint) || anyNA(has_breakpoint)) .cmc_abort("Invalid `has_breakpoint`", "`has_breakpoint` must be a non-empty logical vector.", "Supply TRUE and/or FALSE.")
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress)) .cmc_abort("Invalid `progress`", "`progress` must be TRUE or FALSE.", "Supply one logical value.")

  conditions <- expand.grid(
    true_cmc = true_cmc, n_points = as.integer(n_points), sigma = sigma,
    slope_before = slope_before, slope_after = slope_after,
    has_breakpoint = has_breakpoint, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE
  )
  design <- conditions[rep(seq_len(nrow(conditions)), each = as.integer(replications)), , drop = FALSE]
  design$id <- seq_len(nrow(design))
  design$seed <- as.integer((as.double(seed) + design$id - 1) %% .Machine$integer.max)
  design$concentration_min <- concentration_min
  design$concentration_max <- concentration_max
  design$intercept <- intercept
  design <- design[c("id", "true_cmc", "n_points", "concentration_min", "concentration_max",
                     "intercept", "slope_before", "slope_after", "sigma", "seed", "has_breakpoint")]

  show_progress <- isTRUE(progress) && interactive()
  progress_bar <- if (show_progress) utils::txtProgressBar(min = 0, max = nrow(design), style = 3) else NULL
  on.exit(if (!is.null(progress_bar)) close(progress_bar), add = TRUE)
  results <- vector("list", nrow(design))
  for (i in seq_len(nrow(design))) {
    results[[i]] <- mc_run_one_simulation(as.list(design[i, , drop = FALSE]))
    if (show_progress) utils::setTxtProgressBar(progress_bar, i)
  }
  results <- do.call(rbind, results)
  settings <- list(
    true_cmc = true_cmc, n_points = n_points, sigma = sigma,
    replications = as.integer(replications), concentration_min = concentration_min,
    concentration_max = concentration_max, intercept = intercept,
    slope_before = slope_before, slope_after = slope_after, seed = as.integer(seed),
    has_breakpoint = has_breakpoint, progress = isTRUE(progress)
  )
  structure(list(results = results, summary = mc_summarize_results(results), settings = settings), class = "cmc_mc_validation")
}

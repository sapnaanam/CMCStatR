#' Analyze Critical Micelle Concentration data
#'
#' Runs imported-data validation, cleaning, exploratory analysis, baseline and
#' segmented regression, exhaustive two-line fitting, bootstrap uncertainty,
#' leave-one-out sensitivity, and diagnostics. The segmented estimate is
#' primary only when Davies' test is significant.
#' @param path Path to an `.xls` or `.xlsx` workbook.
#' @param sheet Worksheet name or position. Required only for workbooks with
#'   multiple worksheets.
#' @param bootstrap_reps Number of bootstrap resamples.
#' @param seed Random seed for reproducibility.
#' @param remove_outliers Whether to apply optional robust outlier removal.
#' @param parallel Request parallel bootstrap execution. Parallel execution is
#'   not currently implemented; requested runs continue serially with an
#'   informative message.
#' @param ncpus Requested number of bootstrap workers. This is currently a
#'   placeholder and does not change serial execution.
#' @param progress Optional progress callback accepting a message and fraction.
#' @return An object of class `cmc_result`, including additional overall and
#'   per-segment reporting summaries.
#' @export
cmc_analyze <- function(path, bootstrap_reps = 1000L, seed = 20260712L, remove_outliers = FALSE, parallel = FALSE, ncpus = 1L, progress = NULL, sheet = NULL) {
  log <- character(); note <- function(message, fraction = NULL) { log <<- .cmc_log(log, message); if (is.function(progress)) progress(message, fraction) }
  note("Importing workbook", .05); raw <- cmc_import_excel(path, sheet = sheet)
  input_cleaning <- attr(raw, "input_cleaning")
  note(sprintf("Input cleaning: %d cell(s) required whitespace or hidden-character cleaning (%d Concentration, %d Absorbance)", input_cleaning$cells_cleaned, input_cleaning$concentration_cells_cleaned, input_cleaning$absorbance_cells_cleaned), .05)
  note("Validating and cleaning data", .12); cleaned <- cmc_clean_data(raw, remove_outliers = remove_outliers)
  input_audit <- .cmc_input_audit(raw, cleaned)
  note(sprintf("Input audit: %d rows read; %d analysed; %d removed; SHA-256 %s", input_audit$original_rows, input_audit$rows_analysed, input_audit$removed_rows, input_audit$checksum_sha256), .15)
  if (length(input_audit$import_warnings)) for (warning in input_audit$import_warnings) note(paste("Input warning:", warning), .15)
  note("Producing exploratory analysis", .2); explore <- .cmc_explore(cleaned$data)
  note("Fitting baseline linear regression", .3); linear <- .cmc_fit_linear(cleaned$data)
  note("Estimating segmented breakpoint and Davies test", .45); segmented <- .cmc_fit_segmented(cleaned$data)
  note("Searching exhaustive two-line models", .55); twoline <- .cmc_fit_twoline(cleaned$data)
  if (!is.null(twoline$validation_warning)) note(paste("Warning:", twoline$validation_warning), .55)
  note("Bootstrapping CMC uncertainty", .65); bootstrap <- .cmc_bootstrap(cleaned$data, reps = bootstrap_reps, seed = seed, parallel = parallel, ncpus = ncpus)
  note("Running leave-one-out sensitivity analysis", .82); loo <- .cmc_leave_one_out(cleaned$data)
  note("Computing model diagnostics", .9); diagnostics <- .cmc_diagnostics(segmented$model)
  comparison <- .cmc_compare(linear, segmented, twoline, bootstrap, loo)
  analysis_summary <- .cmc_analysis_summary(segmented)
  segment_diagnostics <- .cmc_segment_diagnostics(cleaned$data, segmented$estimate)
  significant <- is.finite(segmented$davies$p_value) && segmented$davies$p_value < .05
  interpretation <- .cmc_interpret(segmented, bootstrap, twoline, comparison, significant)
  note("Analysis complete", 1)
  reproducibility <- .cmc_reproducibility(seed)
  result <- structure(list(input_path = attr(raw, "input_path"), cleaned = cleaned, input_audit = input_audit, reproducibility = reproducibility, exploratory = explore, linear = linear, segmented = segmented, twoline = twoline, bootstrap = bootstrap, leave_one_out = loo, diagnostics = diagnostics, comparison = comparison, analysis_summary = analysis_summary, segment_diagnostics = segment_diagnostics, primary_estimate = if (significant) segmented$estimate else NA_real_, interpretation = interpretation, log = log, session = reproducibility$session), class = "cmc_result")
  print(result)
  result
}

.cmc_analysis_summary <- function(segmented) {
  metrics <- segmented$metrics
  data.frame(
    Metric = c("Estimated CMC", "Standard error", "95% confidence interval lower", "95% confidence interval upper", "Davies statistic", "Davies p-value", "Overall R^2", "Adjusted R^2", "RMSE", "RSS", "AIC", "BIC"),
    Value = c(segmented$estimate, segmented$standard_error, segmented$confidence_interval[1], segmented$confidence_interval[2], segmented$davies$statistic, segmented$davies$p_value, metrics$R_squared, metrics$Adjusted_R_squared, metrics$RMSE, metrics$RSS, metrics$AIC, metrics$BIC),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

.cmc_segment_diagnostics <- function(data, breakpoint) {
  empty <- function(label, n) data.frame(Segment = label, observations = n, slope = NA_real_, intercept = NA_real_, R_squared = NA_real_, RMSE = NA_real_, stringsAsFactors = FALSE)
  fit_segment <- function(segment_data, label) {
    n <- nrow(segment_data)
    if (n < 2L || length(unique(segment_data$Concentration)) < 2L) return(empty(label, n))
    fit <- stats::lm(Absorbance ~ Concentration, data = segment_data)
    residuals <- stats::residuals(fit)
    data.frame(Segment = label, observations = n, slope = unname(stats::coef(fit)["Concentration"]), intercept = unname(stats::coef(fit)["(Intercept)"]), R_squared = unname(summary(fit)$r.squared), RMSE = sqrt(mean(residuals^2)), stringsAsFactors = FALSE)
  }
  if (!is.finite(breakpoint)) return(rbind(empty("Below CMC", NA_integer_), empty("Above CMC", NA_integer_)))
  rbind(
    fit_segment(data[data$Concentration <= breakpoint, , drop = FALSE], "Below CMC"),
    fit_segment(data[data$Concentration > breakpoint, , drop = FALSE], "Above CMC")
  )
}

.cmc_compare <- function(linear, segmented, twoline, bootstrap, loo) {
  sm <- segmented$metrics; tm <- data.frame(RMSE = sqrt(twoline$RSS / max(1, nrow(loo$table) - 4)), RSS = twoline$RSS, AIC = NA_real_, BIC = NA_real_)
  data.frame(Method = c("Segmented regression", "Exhaustive two-line RSS", "Bootstrap median (two-line)", "Leave-one-out average"), CMC = c(segmented$estimate, twoline$estimate, bootstrap$median, loo$stability$mean), CI_lower = c(segmented$confidence_interval[1], NA_real_, bootstrap$percentile_CI[1], NA_real_), CI_upper = c(segmented$confidence_interval[2], NA_real_, bootstrap$percentile_CI[2], NA_real_), RMSE = c(sm$RMSE, tm$RMSE, NA_real_, NA_real_), RSS = c(sm$RSS, tm$RSS, NA_real_, NA_real_), AIC = c(sm$AIC, tm$AIC, NA_real_, NA_real_), BIC = c(sm$BIC, tm$BIC, NA_real_, NA_real_))
}

.cmc_interpret <- function(segmented, bootstrap, twoline, comparison, significant) {
  p <- segmented$davies$p_value
  if (!significant) return(sprintf("Davies' test did not detect a statistically significant breakpoint (p = %.3g, alpha = 0.05). Any fitted breakpoint is exploratory. Chemical interpretation as micellization requires appropriate experimental evidence.", p))
  rss_best <- comparison$Method[which.min(comparison$RSS)][1]
  sprintf("Davies' test provides statistical evidence of a change in slope (p = %.3g). A chemical interpretation as micellization requires appropriate experimental evidence. Segmented regression gives the primary statistical CMC estimate of %.5g (95%% CI %.5g to %.5g). Bootstrap analysis of the exhaustive two-line estimator (%d successful resamples) gave a percentile 95%% interval of %.5g to %.5g; this is a sensitivity result and not a confidence interval for the segmented estimate. The exhaustive two-line estimate was %.5g. Among fitted models, %s had the lower RSS; the segmented model remains the primary estimate because it is the prespecified inferential breakpoint model and Davies' test supports it.", p, segmented$estimate, segmented$confidence_interval[1], segmented$confidence_interval[2], bootstrap$successful, bootstrap$percentile_CI[1], bootstrap$percentile_CI[2], twoline$estimate, rss_best)
}

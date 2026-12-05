#' Fit baseline linear regression
#' @param data Cleaned CMC data.
#' @return A list with model, coefficient table, confidence intervals, and metrics.
.cmc_fit_linear <- function(data) {
  fit <- stats::lm(Absorbance ~ Concentration, data = data)
  list(model = fit, coefficients = as.data.frame(summary(fit)$coefficients), confidence_intervals = as.data.frame(stats::confint(fit)), metrics = .cmc_metrics(fit))
}

#' Fit segmented regression and test for a breakpoint
#' @param data Cleaned CMC data.
#' @param compute_davies Whether to compute Davies' test for this fit.
#' @return Segmented fit, CMC estimate, gradient confidence interval, Davies test, and convergence notes.
.cmc_fit_segmented <- function(data, compute_davies = TRUE) {
  # Rebuild the model in this function's data scope. segmented() may re-evaluate
  # the lm call; retaining a caller-local data symbol breaks bootstrap and LOO fits.
  linear_fit <- stats::lm(Absorbance ~ Concentration, data = data)
  x <- data$Concentration; starts <- unique(stats::quantile(x, c(.25, .4, .5, .6, .75), names = FALSE))
  # Davies' test is required for the original analysis only. Repeating it for
  # every bootstrap and leave-one-out refit adds run time without contributing
  # to those uncertainty estimates.
  davies <- if (isTRUE(compute_davies)) {
    tryCatch(segmented::davies.test(linear_fit, seg.Z = ~ Concentration), error = function(e) NULL)
  } else {
    NULL
  }
  candidates <- lapply(starts, function(start) tryCatch(segmented::segmented(linear_fit, seg.Z = ~ Concentration, psi = start, control = segmented::seg.control(it.max = 100, display = FALSE)), error = function(e) NULL))
  candidates <- Filter(Negate(is.null), candidates)
  if (!length(candidates)) .cmc_abort("Segmented regression did not converge", "No stable breakpoint could be estimated from the supplied data.", "Inspect the scatter plot, add observations around the transition, and verify concentration units.")
  rss <- vapply(candidates, function(z) sum(residuals(z)^2), numeric(1)); fit <- candidates[[which.min(rss)]]
  psi <- fit$psi[1, "Est."]; se <- fit$psi[1, "St.Err"]
  gradient_ci <- segmented::confint.segmented(fit, method = "gradient")
  ci_columns <- grep("CI.*\\.(low|up)$", colnames(gradient_ci), ignore.case = TRUE)
  if (length(ci_columns) != 2L) .cmc_abort("Gradient confidence interval could not be extracted", "segmented::confint.segmented() did not return lower and upper confidence limits for the breakpoint.", "Update the segmented package or inspect the fitted segmented model.")
  ci <- unname(as.numeric(gradient_ci[1, ci_columns]))
  if (!all(is.finite(ci))) .cmc_abort("Gradient confidence interval could not be estimated", "segmented::confint.segmented(method = 'gradient') returned a non-finite breakpoint interval.", "Inspect the scatter plot and add observations around the transition.")
  list(model = fit, estimate = unname(psi), standard_error = unname(se), confidence_interval = unname(ci), breakpoint_confidence_interval = unname(ci), davies = list(statistic = if (is.null(davies)) NA_real_ else unname(davies$statistic), p_value = if (is.null(davies)) NA_real_ else davies$p.value), convergence = data.frame(starting_values_tried = length(starts), successful_fits = length(candidates), selected_RSS = min(rss)), metrics = .cmc_metrics(fit), coefficients = as.data.frame(summary(fit)$coefficients))
}

#' Fit an exhaustive two-line residual-sum-of-squares model
#' @param data Cleaned CMC data.
#' @param minimum_points Minimum observations per fitted line.
#' @return Exhaustive-search result.
.cmc_fit_twoline <- function(data, minimum_points = 3L) {
  n <- nrow(data); indices <- seq.int(minimum_points, n - minimum_points)
  if (!length(indices)) .cmc_abort("Two-line model cannot be fitted", "There are too few observations for two lines with the requested minimum points.", "Supply more data or lower minimum_points to at least 2.")
  # Matrix algebra avoids repeated formula parsing during exhaustive search.
  one <- function(i) {
    left <- data[seq_len(i), ]; right <- data[(i + 1L):n, ]
    cl <- stats::coef(stats::lm.fit(cbind(1, left$Concentration), left$Absorbance)); cr <- stats::coef(stats::lm.fit(cbind(1, right$Concentration), right$Absorbance))
    rss <- sum((left$Absorbance - cbind(1, left$Concentration) %*% cl)^2) + sum((right$Absorbance - cbind(1, right$Concentration) %*% cr)^2)
    c(index = i, RSS = rss, left_intercept = cl[1], left_slope = cl[2], right_intercept = cr[1], right_slope = cr[2])
  }
  search <- as.data.frame(do.call(rbind, lapply(indices, one))); best <- search[which.min(search$RSS), , drop = FALSE]
  denominator <- best$left_slope - best$right_slope
  breakpoint <- if (abs(denominator) < sqrt(.Machine$double.eps)) NA_real_ else (best$right_intercept - best$left_intercept) / denominator
  valid <- .cmc_is_valid_bootstrap_breakpoint(breakpoint, range(data$Concentration, na.rm = TRUE))
  if (!valid) breakpoint <- NA_real_
  list(search = search, estimate = breakpoint, split_index = best$index, RSS = best$RSS, residual_variance = best$RSS / (n - 4), coefficients = best, validation_warning = if (valid) NULL else "The exhaustive two-line intersection was non-finite, non-positive, or outside the observed concentration range; it was not reported.")
}

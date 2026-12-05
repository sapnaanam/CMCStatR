#' Bootstrap the CMC breakpoint estimate
#' @param data Cleaned CMC data.
#' @param reps Number of bootstrap resamples.
#' @param seed Reproducible random seed.
#' @param parallel Logical; reserved for future parallel execution.
#' @param ncpus Number of CPUs requested for future parallel execution.
#' @return Bootstrap estimates, percentile and BCa intervals, and distribution plot.
.cmc_bootstrap <- function(data, reps = 1000L, seed = 20260712L, parallel = FALSE, ncpus = 1L) {
  if (!is.numeric(reps) || reps < 200L) .cmc_abort("Too few bootstrap resamples", "BCa intervals need a sufficiently large bootstrap sample.", "Use at least 200 resamples; 1000 or more is recommended for publication.")
  if (isTRUE(parallel) || (!is.na(ncpus) && ncpus != 1L)) message("CMCStatR: parallel bootstrap execution is not implemented; `parallel` and `ncpus` are currently placeholders, so bootstrap is running serially.")
  reps <- as.integer(reps)
  concentration_range <- range(data$Concentration, na.rm = TRUE)
  is_valid_breakpoint <- function(x) .cmc_is_valid_bootstrap_breakpoint(x, concentration_range)
  statistic <- function(d, idx) {
    z <- d[idx, , drop = FALSE]; z$Concentration <- z$Concentration + stats::runif(nrow(z), -1e-10, 1e-10)
    # Resampling changes row order; segmented fitting must receive increasing concentration.
    z <- z[order(z$Concentration), , drop = FALSE]
    # The resampling estimate uses the package's exhaustive two-line fit. It
    # is deterministic and robust to concentration ties introduced by
    # resampling. It is reported as an uncertainty analysis for the two-line
    # sensitivity estimator, not as a confidence interval for the segmented
    # primary estimate.
    tryCatch(.cmc_fit_twoline(z)$estimate, error = function(e) NA_real_)
  }
  had_random_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_random_seed) original_random_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_random_seed) {
      assign(".Random.seed", original_random_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  # A two-line fit is not constrained to intersect within the experimental
  # domain.  Keep drawing until exactly `reps` physically valid intersections
  # have been obtained; do not let rejected fits enter any summary.
  values <- numeric(reps)
  accepted <- 0L
  attempts <- 0L
  max_attempts <- max(10000L, reps * 100L)
  while (accepted < reps && attempts < max_attempts) {
    attempts <- attempts + 1L
    estimate <- statistic(data, sample.int(nrow(data), nrow(data), replace = TRUE))
    if (is_valid_breakpoint(estimate)) {
      accepted <- accepted + 1L
      values[accepted] <- estimate
    }
  }
  if (accepted != reps) .cmc_abort("Bootstrap convergence was inadequate", "The resampled datasets did not yield enough physically valid breakpoints.", "Increase data density near the transition or inspect data quality.")
  # BCa quantiles are calculated from the same accepted vector as every other
  # bootstrap summary.  Invalid jackknife fits make BCa unavailable, rather
  # than allowing an invalid estimate into the interval calculation.
  bca <- .cmc_bootstrap_bca(values, data, statistic, is_valid_breakpoint)
  plot <- ggplot2::ggplot(data.frame(CMC = values), ggplot2::aes(CMC)) + ggplot2::geom_histogram(bins = 30, fill = "#009E73", colour = "white") + ggplot2::geom_vline(xintercept = stats::median(values), colour = "#D55E00", linewidth = .8) + .cmc_theme() + ggplot2::labs(title = "Bootstrap CMC distribution", subtitle = sprintf("%d successful resamples", length(values)))
  list(estimates = values, estimator = "exhaustive two-line RSS", reps = reps, successful = length(values), attempts = attempts, percentile_CI = .cmc_ci(values), BCa_CI = bca, median = stats::median(values), mean = mean(values), plot = plot)
}

# Test whether a bootstrap intersection is physically admissible for the
# observed concentration domain.
.cmc_is_valid_bootstrap_breakpoint <- function(x, concentration_range) {
  length(x) == 1L && is.finite(x) && x > 0 &&
    x >= concentration_range[1] && x <= concentration_range[2]
}

# Compute a BCa interval from accepted bootstrap estimates only.
.cmc_bootstrap_bca <- function(values, data, statistic, is_valid_breakpoint) {
  original <- statistic(data, seq_len(nrow(data)))
  if (!is_valid_breakpoint(original)) return(c(NA_real_, NA_real_))
  jackknife <- vapply(seq_len(nrow(data)), function(i) {
    d <- data[-i, , drop = FALSE]
    statistic(d, seq_len(nrow(d)))
  }, numeric(1))
  if (!all(vapply(jackknife, is_valid_breakpoint, logical(1)))) return(c(NA_real_, NA_real_))
  proportion_below <- mean(values < original)
  if (proportion_below <= 0 || proportion_below >= 1) return(c(NA_real_, NA_real_))
  z0 <- stats::qnorm(proportion_below)
  centered <- mean(jackknife) - jackknife
  denominator <- 6 * sum(centered^2)^(3 / 2)
  if (!is.finite(denominator) || denominator == 0) return(c(NA_real_, NA_real_))
  acceleration <- sum(centered^3) / denominator
  z <- stats::qnorm(c(.025, .975))
  probabilities <- stats::pnorm(z0 + (z0 + z) / (1 - acceleration * (z0 + z)))
  if (any(!is.finite(probabilities)) || any(probabilities <= 0 | probabilities >= 1)) return(c(NA_real_, NA_real_))
  stats::quantile(values, probabilities, names = FALSE)
}

#' Perform leave-one-out CMC sensitivity analysis
#' @param data Cleaned CMC data.
#' @return Observation-level CMC estimates, stability summaries, and plot.
.cmc_leave_one_out <- function(data) {
  concentration_range <- range(data$Concentration, na.rm = TRUE)
  ans <- lapply(seq_len(nrow(data)), function(i) {
    d <- data[-i, , drop = FALSE]
    x <- tryCatch(
      suppressWarnings(.cmc_fit_segmented(d, compute_davies = FALSE)$estimate),
      error = function(e) NA_real_
    )
    if (!.cmc_is_valid_bootstrap_breakpoint(x, concentration_range)) x <- NA_real_
    data.frame(removed_row = i, removed_concentration = data$Concentration[i], CMC = x)
  })
  table <- do.call(rbind, ans); stable <- table$CMC[is.finite(table$CMC)]
  centre <- if (length(stable)) mean(stable) else NA_real_
  plot <- ggplot2::ggplot(table, ggplot2::aes(removed_row, CMC)) + ggplot2::geom_hline(yintercept = centre, linetype = 2, colour = "#D55E00") + ggplot2::geom_point(colour = "#0072B2", size = 2) + .cmc_theme() + ggplot2::labs(title = "Leave-one-out CMC sensitivity", x = "Removed observation")
  list(table = table, stability = data.frame(mean = centre, sd = if (length(stable) > 1L) stats::sd(stable) else NA_real_, minimum = if (length(stable)) min(stable) else NA_real_, maximum = if (length(stable)) max(stable) else NA_real_, successful = length(stable)), plot = plot)
}

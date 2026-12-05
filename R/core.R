# Internal core utilities -------------------------------------------------

# Construct a consistent, actionable package error.
.cmc_abort <- function(what, why, fix) {
  stop(sprintf("CMCStatR error: %s\nWhy: %s\nHow to fix it: %s", what, why, fix), call. = FALSE)
}

# Evaluate a fallible operation and convert low-level errors to actionable CMCStatR errors.
# This is intentionally internal: public functions use it to report import and I/O failures
# without exposing implementation-specific messages as the only guidance.
.cmc_try <- function(expr, what, why, fix) {
  tryCatch(expr, error = function(e) .cmc_abort(
    paste0(what, " (", conditionMessage(e), ")"), why, fix
  ))
}

# Add time-stamped records to the analysis log.
.cmc_log <- function(lines, text) c(lines, sprintf("[%s] %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), text))

# Compute consistently named regression metrics.
.cmc_metrics <- function(model) {
  s <- summary(model); r <- residuals(model); n <- length(r); p <- length(coef(model))
  data.frame(R_squared = unname(s$r.squared), Adjusted_R_squared = unname(s$adj.r.squared), RMSE = sqrt(sum(r^2) / max(1, n - p)), RSS = sum(r^2), AIC = AIC(model), BIC = BIC(model))
}

# Shared accessible, journal-style plotting theme.
.cmc_theme <- function() ggplot2::theme_classic(base_size = 12) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"), legend.position = "bottom")

# Percentile interval helper used throughout uncertainty calculations.
.cmc_ci <- function(x, level = .95) stats::quantile(x, c((1 - level) / 2, 1 - (1 - level) / 2), na.rm = TRUE, names = FALSE)

# Null-coalescing helper for optional import metadata.
`%||%` <- function(x, y) if (is.null(x)) y else x

# Column names evaluated by ggplot2 are data-masked rather than package globals.
utils::globalVariables(c(
  "Absorbance", "CMC", "Concentration", "cooks_distance", "fitted",
  "observation", "removed_row", "residual", "value", "variable", "x", "y"
))

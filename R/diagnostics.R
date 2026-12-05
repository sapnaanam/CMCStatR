#' Compute diagnostics compatible with segmented regression
#' @param model A fitted segmented model.
#' @return Observation diagnostics, test results, and plots.
.cmc_diagnostics <- function(model) {
  r <- residuals(model); n <- length(r); p <- length(coef(model)); h <- tryCatch(stats::hatvalues(model), error = function(e) rep(NA_real_, n))
  mse <- sum(r^2) / max(1, n - p); standardized <- r / sqrt(pmax(mse * (1 - h), .Machine$double.eps)); studentized <- tryCatch(stats::rstudent(model), error = function(e) standardized)
  cook <- tryCatch(stats::cooks.distance(model), error = function(e) (standardized^2 * h) / (p * pmax(1 - h, .Machine$double.eps)))
  dffits <- tryCatch(stats::dffits(model), error = function(e) standardized * sqrt(h / pmax(1 - h, .Machine$double.eps)))
  dfbetas <- tryCatch(as.data.frame(stats::dfbetas(model)), error = function(e) NULL)
  bp <- tryCatch(lmtest::bptest(model), error = function(e) NULL); dw <- tryCatch(lmtest::dwtest(model), error = function(e) NULL); sw <- stats::shapiro.test(r)
  table <- data.frame(observation = seq_len(n), fitted = fitted(model), residual = r, standardized_residual = standardized, studentized_residual = studentized, cooks_distance = cook, leverage = h, DFFITS = dffits)
  qq <- stats::qqnorm(r, plot.it = FALSE); qfit <- coef(stats::lm(qq$y ~ qq$x))
  plots <- list(residual = ggplot2::ggplot(table, ggplot2::aes(fitted, residual)) + ggplot2::geom_hline(yintercept = 0, linetype = 2) + ggplot2::geom_point(colour = "#0072B2") + .cmc_theme() + ggplot2::labs(title = "Residuals versus fitted values"), qq = ggplot2::ggplot(data.frame(x = qq$x, y = qq$y), ggplot2::aes(x, y)) + ggplot2::geom_point(colour = "#0072B2") + ggplot2::geom_abline(intercept = qfit[1], slope = qfit[2]) + .cmc_theme() + ggplot2::labs(title = "Normal Q-Q plot"), influence = ggplot2::ggplot(table, ggplot2::aes(observation, cooks_distance)) + ggplot2::geom_col(fill = "#CC79A7") + ggplot2::geom_hline(yintercept = 4/n, linetype = 2) + .cmc_theme() + ggplot2::labs(title = "Cook's distance"))
  list(summary = data.frame(Shapiro_Wilk_W = unname(sw$statistic), Shapiro_Wilk_p = sw$p.value, Breusch_Pagan_statistic = if (is.null(bp)) NA_real_ else unname(bp$statistic), Breusch_Pagan_p = if (is.null(bp)) NA_real_ else bp$p.value, Durbin_Watson_statistic = if (is.null(dw)) NA_real_ else unname(dw$statistic), Durbin_Watson_p = if (is.null(dw)) NA_real_ else dw$p.value, max_Cooks_distance = max(cook, na.rm = TRUE), max_leverage = max(h, na.rm = TRUE)), table = table, dfbetas = dfbetas, plots = plots)
}

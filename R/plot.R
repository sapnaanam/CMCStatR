#' Create a publication-quality primary CMC figure
#' @param result A `cmc_result` object.
#' @return A ggplot object.
#' @export
cmc_plot_main <- function(result) {
  if (!inherits(result, "cmc_result")) .cmc_abort("Invalid result", "The supplied object is not produced by cmc_analyze().", "Run cmc_analyze() and pass its returned object.")
  d <- result$cleaned$data; s <- result$segmented; grid <- data.frame(Concentration = seq(min(d$Concentration), max(d$Concentration), length.out = 500)); grid$Absorbance <- predict(s$model, newdata = grid)
  ci <- s$confidence_interval; equation <- sprintf("CMC = %.4g\n95%% CI %.4g to %.4g\nR-squared = %.3f\nDavies p = %.3g", s$estimate, ci[1], ci[2], s$metrics$R_squared, s$davies$p_value)
  significant <- is.finite(s$davies$p_value) && s$davies$p_value < .05
  if (!significant) {
    equation <- sprintf("Exploratory breakpoint = %.4g\nDavies p = %.3g (not significant)", s$estimate, s$davies$p_value)
    ci <- c(NA_real_, NA_real_)
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(Concentration, Absorbance)) + ggplot2::geom_point(size = 2.7, colour = "#0072B2") + ggplot2::geom_line(data = grid, colour = "#D55E00", linewidth = 1) + ggplot2::annotate("text", x = max(d$Concentration), y = max(d$Absorbance), label = equation, hjust = 1.05, vjust = 1.3, size = 3.5) + .cmc_theme() + ggplot2::labs(title = "Critical micelle concentration from UV-Visible absorbance", subtitle = if (significant) "Statistical slope change from segmented regression" else "Exploratory segmented breakpoint", x = "Concentration", y = "Absorbance")
  if (significant) p <- p + ggplot2::geom_vline(xintercept = s$estimate, colour = "#009E73", linewidth = .8) + ggplot2::annotate("rect", xmin = ci[1], xmax = ci[2], ymin = -Inf, ymax = Inf, alpha = .12, fill = "#009E73")
  p
}

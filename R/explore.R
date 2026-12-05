#' Create exploratory CMC graphics and summaries
#' @param data Cleaned CMC data.
#' @return A list containing summary statistics, correlation, and ggplot objects.
.cmc_explore <- function(data) {
  long <- data.frame(value = c(data$Concentration, data$Absorbance), variable = rep(c("Concentration", "Absorbance"), each = nrow(data)))
  plots <- list(
    scatter = ggplot2::ggplot(data, ggplot2::aes(Concentration, Absorbance)) + ggplot2::geom_point(size = 2.4, colour = "#0072B2") + .cmc_theme() + ggplot2::labs(title = "UV-Visible absorbance response"),
    histogram = ggplot2::ggplot(long, ggplot2::aes(value)) + ggplot2::geom_histogram(bins = 20, fill = "#56B4E9", colour = "white") + ggplot2::facet_wrap(~variable, scales = "free") + .cmc_theme() + ggplot2::labs(title = "Distributions"),
    density = ggplot2::ggplot(long, ggplot2::aes(value, fill = variable)) + ggplot2::geom_density(alpha = .55) + ggplot2::facet_wrap(~variable, scales = "free") + .cmc_theme() + ggplot2::guides(fill = "none") + ggplot2::labs(title = "Density estimates"),
    boxplot = ggplot2::ggplot(long, ggplot2::aes(variable, value, fill = variable)) + ggplot2::geom_boxplot() + ggplot2::facet_wrap(~variable, scales = "free_y") + .cmc_theme() + ggplot2::guides(fill = "none") + ggplot2::labs(title = "Boxplots")
  )
  list(summary = do.call(rbind, lapply(data, function(x) c(n = length(x), mean = mean(x), sd = sd(x), median = median(x), min = min(x), max = max(x)))), correlation = stats::cor(data$Concentration, data$Absorbance), plots = plots)
}

# Run with Rscript generate_example_CMC.R [example_CMC.xlsx].
# Requires openxlsx. See example_CMC_provenance.md for units and assumptions.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Supply at most one output workbook path.")
output <- if (length(args)) args[[1L]] else "example_CMC.xlsx"
RNGkind(kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
set.seed(20261205)
concentration <- seq(0.001, 0.012, length.out = 24L)
breakpoint <- 0.0065
mean_absorbance <- 0.08 + 15 * concentration - 12 * pmax(concentration - breakpoint, 0)
data <- data.frame(
  Concentration = round(concentration, 12L),
  Absorbance = round(mean_absorbance + stats::rnorm(length(concentration), sd = 0.001), 12L)
)
openxlsx::write.xlsx(list(Sheet1 = data), output, creator = "CMCStatR", overwrite = FALSE)

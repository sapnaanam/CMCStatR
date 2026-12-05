#' Validate and clean CMC data
#'
#' Missing, non-numeric, duplicated, and physically impossible observations are
#' reported. Optional outlier removal uses robust median absolute deviation
#' residual screening; removed rows are always retained in the audit table.
#' @param data Data frame with Concentration and Absorbance columns.
#' @param remove_outliers Logical; remove robust residual outliers when `TRUE`.
#' @param outlier_z Robust z-score threshold.
#' @details Because residuals are computed from a single-line model,
#'   observations near a genuine CMC transition may appear as outliers. Use
#'   optional outlier removal cautiously.
#' @return A list containing `data`, `removed`, and `summary`.
#' @export
cmc_clean_data <- function(data, remove_outliers = FALSE, outlier_z = 3.5) {
  if (!is.data.frame(data) || !identical(names(data), c("Concentration", "Absorbance"))) .cmc_abort("Invalid data object", "The required canonical columns are absent.", "Import the file with cmc_import_excel() before cleaning.")
  input_cleaning <- attr(data, "input_cleaning") %||% list(cells_cleaned = 0L, unicode_cells_cleaned = 0L, whitespace_cells_cleaned = 0L, concentration_cells_cleaned = 0L, absorbance_cells_cleaned = 0L, rows_cleaned = integer())
  d <- data.frame(Concentration = suppressWarnings(as.numeric(data$Concentration)), Absorbance = suppressWarnings(as.numeric(data$Absorbance)), original_row = seq_len(nrow(data)))
  reason <- rep("", nrow(d)); reason[!stats::complete.cases(d[, 1:2])] <- "missing or non-numeric value"
  reason[d$Concentration < 0 & reason == ""] <- "negative concentration"
  reason[d$Absorbance < 0 & reason == ""] <- "negative absorbance"
  # Retain the first occurrence and report each subsequently duplicated row.
  duplicate <- duplicated(d[, c("Concentration", "Absorbance")])
  reason[duplicate & reason == ""] <- "duplicated observation"
  keep <- reason == ""; clean <- d[keep, c("Concentration", "Absorbance", "original_row"), drop = FALSE]
  if (remove_outliers && nrow(clean) >= 6L) {
    fit <- stats::lm(Absorbance ~ Concentration, clean); z <- abs(residuals(fit) - stats::median(residuals(fit))) / max(stats::mad(residuals(fit)), .Machine$double.eps)
    flagged <- z > outlier_z; reason[clean$original_row[flagged]] <- "robust residual outlier"; clean <- clean[!flagged, , drop = FALSE]
  }
  retained_original_rows <- clean$original_row[order(clean$Concentration)]
  clean <- clean[order(clean$Concentration), c("Concentration", "Absorbance"), drop = FALSE]
  if (nrow(clean) < 8L || length(unique(clean$Concentration)) < 6L) .cmc_abort("Insufficient valid observations", "At least eight usable rows and six unique concentrations are needed for stable breakpoint fitting.", "Correct or add observations; do not remove most of the data as outliers.")
  list(
    data = clean,
    removed = data.frame(
      original_row = d$original_row[reason != ""],
      Concentration = d$Concentration[reason != ""],
      Absorbance = d$Absorbance[reason != ""],
      reason_removed = reason[reason != ""],
      row.names = NULL
    ),
    summary = data.frame(
      input_rows = nrow(data), missing_before_cleaning = sum(attr(data, "missing_before_cleaning") %||% 0),
      cells_cleaned_before_analysis = input_cleaning$cells_cleaned, retained = nrow(clean), removed = sum(reason != "")
    ),
    input_cleaning = input_cleaning,
    original_rows_retained = retained_original_rows,
    duplicate_rows = sum(duplicate),
    missing_rows = sum(!stats::complete.cases(d[, 1:2])),
    invalid_rows = sum(!stats::complete.cases(d[, 1:2]) & !(is.na(data$Concentration) | is.na(data$Absorbance)))
  )
}

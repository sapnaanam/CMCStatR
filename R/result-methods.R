# S3 presentation methods for completed analyses -------------------------

.cmc_display_number <- function(x, digits = 5L) {
  if (length(x) != 1L || !is.finite(x)) return("NA")
  formatC(x, digits = digits, format = "g")
}

#' Print a concise CMC analysis summary
#' @name print.cmc_result
#' @method print cmc_result
#' @param x A `cmc_result` object.
#' @param ... Unused.
#' @return The input object, invisibly.
#' @export
print.cmc_result <- function(x, ...) {
  cat("CMCStatR analysis result\n")
  if (!is.null(x$input_path)) cat("Input: ", x$input_path, "\n", sep = "")
  audit <- x$input_audit
  cat("\n==========================\nINPUT SUMMARY\n==========================\n")
  cat("Rows read: ", audit$original_rows, "\n", sep = "")
  cat("Rows analysed: ", audit$rows_analysed, "\n", sep = "")
  cat("Rows removed: ", audit$removed_rows, "\n", sep = "")
  cat("Unicode cleaned: ", audit$unicode_cleaned_cells, "\n", sep = "")
  cat("Whitespace cleaned: ", audit$whitespace_cleaned_cells, "\n", sep = "")
  cat("Duplicates: ", audit$duplicate_rows, "\n", sep = "")
  cat("Replicates: ", audit$replicates$number_of_replicates, "\n", sep = "")
  cat("Cleaned-data SHA-256: ", audit$checksum_sha256, "\n", sep = "")

  estimate <- x$segmented$estimate
  interval <- x$segmented$confidence_interval
  p_value <- x$segmented$davies$p_value
  if (is.finite(x$primary_estimate)) {
    cat("Primary segmented CMC: ", .cmc_display_number(x$primary_estimate),
      " (95% CI ", .cmc_display_number(interval[1]), " to ",
      .cmc_display_number(interval[2]), ")\n", sep = ""
    )
  } else {
    cat("Primary segmented CMC: not reported (Davies test not significant)\n")
    cat("Exploratory segmented breakpoint: ", .cmc_display_number(estimate), "\n", sep = "")
  }
  cat("Davies test p-value: ", .cmc_display_number(p_value, digits = 4L), "\n", sep = "")

  cat("\n==========================\nMODEL SUMMARY\n==========================\n")
  cat("Segmented regression summary:\n")
  print(x$analysis_summary, row.names = FALSE)

  cat("\nSegment diagnostics:\n")
  print(x$segment_diagnostics, row.names = FALSE)

  bootstrap <- x$bootstrap
  cat("Bootstrap (", bootstrap$estimator, "): median ",
    .cmc_display_number(bootstrap$median), " (95% interval ",
    .cmc_display_number(bootstrap$percentile_CI[1]), " to ",
    .cmc_display_number(bootstrap$percentile_CI[2]), "; ",
    bootstrap$successful, " successful)\n", sep = ""
  )

  loo <- x$leave_one_out$stability
  cat("Leave-one-out: mean ", .cmc_display_number(loo$mean),
    ", SD ", .cmc_display_number(loo$sd), "; ", loo$successful,
    " successful refits\n", sep = ""
  )

  cat("Model comparison (CMC):\n")
  comparison <- x$comparison[, c("Method", "CMC"), drop = FALSE]
  print(comparison, row.names = FALSE)
  invisible(x)
}

#' Summarize a CMC analysis result
#' @name summary.cmc_result
#' @method summary cmc_result
#' @param object A `cmc_result` object.
#' @param ... Unused.
#' @return A compact data frame of analysis, uncertainty, and diagnostic summaries.
#' @export
summary.cmc_result <- function(object, ...) {
  cleaned <- object$cleaned$summary
  segmented <- object$segmented
  bootstrap <- object$bootstrap
  loo <- object$leave_one_out$stability
  diagnostics <- object$diagnostics$summary
  primary <- if (is.finite(object$primary_estimate)) {
    .cmc_display_number(object$primary_estimate)
  } else {
    "not reported"
  }

  summary_table <- data.frame(
    Section = c(
      "Data quality", "Data quality", "Data quality", "Primary result", "Segmented regression",
      "Segmented regression", "Bootstrap", "Bootstrap", "Leave-one-out",
      "Leave-one-out", "Diagnostics", "Diagnostics"
    ),
    Metric = c(
      "Input rows", "Retained rows", "Cells cleaned before analysis", "Primary CMC", "Davies test p-value",
      "Segmented 95% CI", "Estimator", "Percentile 95% interval",
      "Mean CMC", "Successful refits", "Maximum Cook's distance", "Maximum leverage"
    ),
    Value = c(
      cleaned$input_rows, cleaned$retained, cleaned$cells_cleaned_before_analysis, primary,
      .cmc_display_number(segmented$davies$p_value, digits = 4L),
      paste(.cmc_display_number(segmented$confidence_interval[1]), "to",
        .cmc_display_number(segmented$confidence_interval[2])),
      bootstrap$estimator,
      paste(.cmc_display_number(bootstrap$percentile_CI[1]), "to",
        .cmc_display_number(bootstrap$percentile_CI[2])),
      .cmc_display_number(loo$mean), loo$successful,
      .cmc_display_number(diagnostics$max_Cooks_distance),
      .cmc_display_number(diagnostics$max_leverage)
    ),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  overall <- object$analysis_summary
  segment_summary <- do.call(rbind, lapply(seq_len(nrow(object$segment_diagnostics)), function(i) {
    segment <- object$segment_diagnostics[i, , drop = FALSE]
    data.frame(
      Section = "Segment diagnostics",
      Metric = paste(segment$Segment, c("observations", "slope", "intercept", "R^2", "RMSE"), sep = ": "),
      Value = c(segment$observations, .cmc_display_number(segment$slope), .cmc_display_number(segment$intercept), .cmc_display_number(segment$R_squared), .cmc_display_number(segment$RMSE)),
      stringsAsFactors = FALSE
    )
  }))
  data.frame(
    Section = c(rep("Segmented regression", nrow(overall)), summary_table$Section, segment_summary$Section),
    Metric = c(overall$Metric, summary_table$Metric, segment_summary$Metric),
    Value = c(vapply(overall$Value, .cmc_display_number, character(1)), summary_table$Value, segment_summary$Value),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

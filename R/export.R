#' Export CMC analysis results
#'
#' Writes an Excel workbook, Markdown report, figures (PNG, PDF, SVG), session
#' information, and log. HTML, Word, and PDF reports are rendered when the
#' optional `rmarkdown` package and the required external renderer are available.
#' @param result A `cmc_result` object.
#' @param output_dir New or existing output directory.
#' @param audit_exports Whether to write cleaned-data, removed-row, and audit
#'   companion files in addition to the main workbook and report.
#' @return Named vector of files written.
#' @export
cmc_export_results <- function(result, output_dir, audit_exports = TRUE) {
  if (!inherits(result, "cmc_result")) .cmc_abort("Invalid result", "Exports require an object returned by cmc_analyze().", "Run cmc_analyze() first.")
  if (!is.character(output_dir) || length(output_dir) != 1L) .cmc_abort("Invalid output folder", "output_dir must be one folder path.", "Provide a writable folder name.")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE); if (!dir.exists(output_dir)) .cmc_abort("Cannot create output folder", "R lacks permission to write there.", "Choose a writable location such as your Documents folder.")
  fig_dir <- file.path(output_dir, "figures"); dir.create(fig_dir, showWarnings = FALSE)
  main <- cmc_plot_main(result); plots <- c(list(main_CMC = main), result$exploratory$plots, result$diagnostics$plots, list(bootstrap = result$bootstrap$plot, leave_one_out = result$leave_one_out$plot))
  for (nm in names(plots)) { base <- file.path(fig_dir, nm); ggplot2::ggsave(paste0(base, ".png"), plots[[nm]], width = 7.5, height = 5.2, dpi = 600, bg = "white"); ggplot2::ggsave(paste0(base, ".pdf"), plots[[nm]], width = 7.5, height = 5.2); ggplot2::ggsave(paste0(base, ".svg"), plots[[nm]], width = 7.5, height = 5.2, device = grDevices::svg) }
  wb <- openxlsx::createWorkbook(); add <- function(sheet, x) { openxlsx::addWorksheet(wb, sheet); openxlsx::writeData(wb, sheet, x); openxlsx::freezePane(wb, sheet, firstRow = TRUE) }
  add("Input audit", .cmc_input_audit_table(result$input_audit)); add("Cleaned data", result$cleaned$data); add("Removed observations", result$cleaned$removed); add("Preview first 10", result$input_audit$preview$first); add("Preview last 10", result$input_audit$preview$last); add("Replicate summary", result$input_audit$replicates$table); add("Summary statistics", data.frame(variable = rownames(result$exploratory$summary), result$exploratory$summary, row.names = NULL)); add("Analysis summary", result$analysis_summary); add("Segment diagnostics", result$segment_diagnostics); add("Model comparison", result$comparison); add("Linear coefficients", result$linear$coefficients); add("Segmented coefficients", result$segmented$coefficients); add("Two-line search", result$twoline$search); add("Bootstrap", data.frame(CMC = result$bootstrap$estimates)); add("Leave-one-out", result$leave_one_out$table); add("Diagnostics", result$diagnostics$table); add("Diagnostic tests", result$diagnostics$summary)
  xlsx <- file.path(output_dir, "CMCStatR_results.xlsx"); openxlsx::saveWorkbook(wb, xlsx, overwrite = TRUE)
  format_number <- function(x, digits = 6L) ifelse(is.finite(x), formatC(x, digits = digits, format = "g"), "NA")
  markdown_table <- function(x) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    for (column in names(x)) if (is.numeric(x[[column]])) x[[column]] <- format_number(x[[column]])
    c(
      paste0("| ", paste(names(x), collapse = " | "), " |"),
      paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
      vapply(seq_len(nrow(x)), function(i) paste0("| ", paste(x[i, ], collapse = " | "), " |"), character(1))
    )
  }
  segmented_summary <- result$analysis_summary
  segmented_summary$Value <- vapply(segmented_summary$Value, format_number, character(1))
  interval_rows <- segmented_summary$Metric %in% c("95% confidence interval lower", "95% confidence interval upper")
  segmented_summary$Metric[segmented_summary$Metric == "95% confidence interval lower"] <- "95% confidence interval"
  segmented_summary$Value[segmented_summary$Metric == "95% confidence interval"] <- paste(format_number(result$segmented$confidence_interval[1]), "to", format_number(result$segmented$confidence_interval[2]))
  segmented_summary <- segmented_summary[!interval_rows | segmented_summary$Metric == "95% confidence interval", , drop = FALSE]
  bootstrap_summary <- data.frame(
    Metric = c("Estimator", "Successful resamples", "Median estimate", "Percentile 95% interval", "BCa 95% interval"),
    Value = c(
      result$bootstrap$estimator, result$bootstrap$successful,
      format_number(result$bootstrap$median),
      paste(format_number(result$bootstrap$percentile_CI[1]), "to", format_number(result$bootstrap$percentile_CI[2])),
      paste(format_number(result$bootstrap$BCa_CI[1]), "to", format_number(result$bootstrap$BCa_CI[2]))
    ),
    stringsAsFactors = FALSE
  )
  loo <- result$leave_one_out$stability
  loo_summary <- data.frame(
    Metric = c("Mean CMC", "Minimum CMC", "Maximum CMC", "Standard deviation"),
    Value = c(format_number(loo$mean), format_number(loo$minimum), format_number(loo$maximum), format_number(loo$sd)),
    stringsAsFactors = FALSE
  )
  data_quality <- .cmc_input_audit_table(result$input_audit)
  checksum <- data_quality$Metric == "Cleaned-data SHA-256"
  data_quality$Value[checksum] <- sub(
    "^([0-9a-fA-F]{32})([0-9a-fA-F]{32})$",
    "\\1\\\\allowbreak{}\\2", data_quality$Value[checksum]
  )
  replicate_display <- result$input_audit$replicates$table
  names(replicate_display) <- gsub("_", " ", names(replicate_display), fixed = TRUE)
  md <- file.path(output_dir, "CMCStatR_report.md")
  lines <- c(
    "# CMCStatR analysis report", "",
    "## Data Quality", markdown_table(data_quality), "",
    "### Import Warnings", if (length(result$input_audit$import_warnings)) paste0("- ", result$input_audit$import_warnings) else "None.", "",
    "### Cleaned Data Preview: First 10 Rows", markdown_table(result$input_audit$preview$first), "",
    "### Cleaned Data Preview: Last 10 Rows", markdown_table(result$input_audit$preview$last), "",
    "### Removed Data", if (nrow(result$cleaned$removed)) markdown_table(result$cleaned$removed) else "No rows were removed.", "",
    "### Duplicate and Replicate Summary", sprintf("Replicate observations: %d. Replicate concentrations: %s.", result$input_audit$replicates$number_of_replicates, if (length(result$input_audit$replicates$concentrations)) paste(result$input_audit$replicates$concentrations, collapse = ", ") else "none"), "", markdown_table(replicate_display), "",
    "## Primary Result", ifelse(is.na(result$primary_estimate), "No statistically significant primary CMC.", sprintf("Segmented CMC: %.6g", result$primary_estimate)), "",
    "## Segmented Regression", markdown_table(segmented_summary), "",
    "## Segment Diagnostics", "Observations with concentration less than or equal to the estimated CMC are reported below the CMC; remaining observations are reported above it.", "", markdown_table(result$segment_diagnostics), "",
    "## Bootstrap Summary", markdown_table(bootstrap_summary), "",
    "## Leave-One-Out Summary", markdown_table(loo_summary), "",
    "## Model Comparison", markdown_table(result$comparison), "",
    "## Interpretation of Fit Statistics", "The overall goodness-of-fit statistics describe the complete segmented regression model.", "The segment diagnostics describe the individual linear regressions below and above the estimated breakpoint.", "",
    "## Reproducibility", paste0("CMCStatR version: ", result$reproducibility$CMCStatR_version), paste0("R version: ", result$reproducibility$R_version), paste0("Operating system: ", result$reproducibility$operating_system), paste0("Analysis timestamp (UTC): ", result$reproducibility$analysis_timestamp_UTC), paste0("Random seed: ", result$reproducibility$random_seed), paste0("Pandoc version: ", result$reproducibility$Pandoc_version), "Session information: `sessionInfo.txt` in this output directory.", "Log file: `CMCStatR.log` in this output directory.", "",
    "## Scientific Interpretation", result$interpretation
  )
  writeLines(lines, md); writeLines(result$session, file.path(output_dir, "sessionInfo.txt")); writeLines(result$log, file.path(output_dir, "CMCStatR.log"))
  audit_log <- c("CMCStatR input audit", utils::capture.output(print(.cmc_input_audit_table(result$input_audit), row.names = FALSE)), "", "Import warnings:", if (length(result$input_audit$import_warnings)) result$input_audit$import_warnings else "None")
  if (isTRUE(audit_exports)) {
    utils::write.csv(result$cleaned$data, file.path(output_dir, "cleaned_data.csv"), row.names = FALSE)
    utils::write.csv(result$cleaned$removed, file.path(output_dir, "removed_rows.csv"), row.names = FALSE)
    audit_wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(audit_wb, "Cleaned data"); openxlsx::writeData(audit_wb, "Cleaned data", result$cleaned$data); openxlsx::saveWorkbook(audit_wb, file.path(output_dir, "cleaned_data.xlsx"), overwrite = TRUE)
    writeLines(audit_log, file.path(output_dir, "audit_log.txt"))
  }
  .cmc_render_reports(md, output_dir)
  files <- c(workbook = xlsx, markdown = md, figures = fig_dir)
  if (isTRUE(audit_exports)) files <- c(files, cleaned_csv = file.path(output_dir, "cleaned_data.csv"), cleaned_xlsx = file.path(output_dir, "cleaned_data.xlsx"), removed_csv = file.path(output_dir, "removed_rows.csv"), audit_log = file.path(output_dir, "audit_log.txt"))
  files
}

.cmc_render_reports <- function(markdown, output_dir) {
  note_file <- file.path(output_dir, "report_rendering_note.txt")
  if (file.exists(note_file)) unlink(note_file)
  append_note <- function(text) cat(text, "\n", file = note_file, append = TRUE, sep = "")
  if (!requireNamespace("rmarkdown", quietly = TRUE) || !rmarkdown::pandoc_available()) { append_note("Optional reports were not rendered: install rmarkdown and Pandoc to create HTML, Word, and PDF reports."); return(invisible(FALSE)) }
  for (format in c("html_document", "word_document", "pdf_document")) tryCatch(rmarkdown::render(markdown, output_format = format, output_dir = output_dir, quiet = TRUE), error = function(e) append_note(sprintf("%s was not rendered: %s", format, conditionMessage(e))))
  invisible(TRUE)
}

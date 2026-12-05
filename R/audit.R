# Input-audit and reproducibility helpers ---------------------------------

.cmc_sha256 <- function(data) {
  # A tab-delimited serialisation is used so the checksum is independent of
  # platform-specific row names and records exactly the analysed data values.
  text <- paste(utils::capture.output(utils::write.table(
    data, row.names = FALSE, col.names = TRUE, sep = "\t", quote = TRUE,
    na = "NA"
  )), collapse = "\n")
  digest::digest(text, algo = "sha256", serialize = FALSE)
}

.cmc_data_preview <- function(data, n = 10L) {
  list(
    first = utils::head(data, n),
    last = utils::tail(data, n)
  )
}

.cmc_replicate_summary <- function(data) {
  concentrations <- unique(data$Concentration)
  group_index <- match(data$Concentration, concentrations)
  groups <- split(data$Absorbance, group_index)
  counts <- lengths(groups)
  repeated <- which(counts > 1L)
  if (!length(repeated)) {
    return(list(number_of_replicates = 0L, concentrations = numeric(), table = data.frame(
      Concentration = numeric(), observations = integer(), mean_absorbance = numeric(),
      sd_absorbance = numeric(), min_absorbance = numeric(), max_absorbance = numeric()
    )))
  }
  rows <- lapply(repeated, function(i) {
    values <- groups[[i]]
    data.frame(
      Concentration = concentrations[[i]], observations = length(values), mean_absorbance = mean(values),
      sd_absorbance = if (length(values) > 1L) stats::sd(values) else NA_real_,
      min_absorbance = min(values), max_absorbance = max(values)
    )
  })
  list(number_of_replicates = sum(counts[repeated] - 1L), concentrations = concentrations[repeated],
       table = do.call(rbind, rows))
}

.cmc_audit_warnings <- function(data, original_row_order) {
  warnings <- character()
  if (length(unique(data$Concentration)) == 1L) warnings <- c(warnings, "All retained concentration values are identical.")
  if (diff(range(data$Concentration)) <= .Machine$double.eps * max(1, max(abs(data$Concentration)))) {
    warnings <- c(warnings, "The retained concentration range is extremely small.")
  }
  if (any(abs(data$Absorbance) > 1e6)) warnings <- c(warnings, "Extremely large absorbance values were retained without modification.")
  if (length(unique(data$Absorbance)) == 1L) warnings <- c(warnings, "All retained absorbance values are constant.")
  if (stats::sd(data$Absorbance) <= .Machine$double.eps * max(1, mean(abs(data$Absorbance)))) {
    warnings <- c(warnings, "Retained absorbance variation is very small.")
  }
  list(warnings = warnings, reordered_rows = !identical(original_row_order, sort(original_row_order)))
}

.cmc_reproducibility <- function(seed) {
  pandoc <- if (requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()) {
    as.character(rmarkdown::pandoc_version())
  } else {
    NA_character_
  }
  list(
    CMCStatR_version = as.character(utils::packageVersion("CMCStatR")),
    R_version = R.version.string,
    operating_system = Sys.info()[["sysname"]],
    analysis_timestamp_UTC = format(Sys.time(), tz = "UTC", usetz = TRUE),
    random_seed = seed,
    Pandoc_version = pandoc,
    dependencies = vapply(c("ggplot2", "lmtest", "openxlsx", "readxl", "segmented", "digest"),
      function(pkg) if (requireNamespace(pkg, quietly = TRUE)) as.character(utils::packageVersion(pkg)) else NA_character_,
      character(1)
    ),
    session = utils::capture.output(utils::sessionInfo())
  )
}

.cmc_input_audit <- function(raw, cleaned) {
  import <- attr(raw, "input_audit")
  input_cleaning <- cleaned$input_cleaning
  quality <- .cmc_audit_warnings(cleaned$data, cleaned$original_rows_retained)
  replicates <- .cmc_replicate_summary(cleaned$data)
  list(
    original_rows = nrow(raw),
    rows_analysed = nrow(cleaned$data),
    removed_rows = nrow(cleaned$removed),
    duplicate_rows = cleaned$duplicate_rows,
    missing_rows = cleaned$missing_rows,
    invalid_rows = cleaned$invalid_rows,
    unicode_cleaned_cells = input_cleaning$unicode_cells_cleaned,
    whitespace_cleaned_cells = input_cleaning$whitespace_cells_cleaned,
    cells_cleaned = input_cleaning$cells_cleaned,
    reordered_rows = quality$reordered_rows,
    column_names_detected = import$column_names_detected,
    sheet_used = import$sheet_used,
    available_sheets = import$available_sheets,
    import_warnings = unique(c(import$warnings, quality$warnings)),
    checksum_sha256 = .cmc_sha256(cleaned$data),
    preview = .cmc_data_preview(cleaned$data),
    replicates = replicates
  )
}

.cmc_input_audit_table <- function(audit) {
  data.frame(
    Metric = c("Original rows", "Rows analysed", "Rows removed during cleaning", "Duplicate rows", "Missing rows",
      "Invalid rows removed during cleaning", "Unicode-cleaned cells", "Whitespace-cleaned cells", "All cleaned cells",
      "Rows reordered", "Columns detected", "Sheet used", "Cleaned-data SHA-256"),
    Value = c(audit$original_rows, audit$rows_analysed, audit$removed_rows, audit$duplicate_rows,
      audit$missing_rows, audit$invalid_rows, audit$unicode_cleaned_cells,
      audit$whitespace_cleaned_cells, audit$cells_cleaned, audit$reordered_rows,
      paste(audit$column_names_detected, collapse = ", "), audit$sheet_used, audit$checksum_sha256),
    stringsAsFactors = FALSE
  )
}

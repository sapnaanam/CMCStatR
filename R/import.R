#' Import a CMC Excel workbook safely
#'
#' Reads `.xls` and `.xlsx` files, recognizes `Concentration` and `Absorbance`
#' headings without regard to capitalization or surrounding spaces, and cleans
#' leading/trailing whitespace and hidden characters from numeric cells.
#' Nonblank cells that remain non-numeric stop the import; their locations are
#' reported as imported data rows rather than literal worksheet row numbers.
#' @param path Path to an Excel file.
#' @param sheet Worksheet name or position. When a workbook has multiple
#'   sheets, this must be supplied; available sheet names are reported.
#' @return A data frame with canonical column names and import metadata in attributes.
#' @export
cmc_import_excel <- function(path, sheet = NULL) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) .cmc_abort("The selected file cannot be found", "The path does not point to an existing file.", "Use Browse and select a readable .xls or .xlsx file.")
  if (!grepl("\\.(xls|xlsx)$", path, ignore.case = TRUE)) .cmc_abort("Unsupported file type", "CMCStatR reads Excel .xls and .xlsx files only.", "Select an Excel workbook with one of these extensions.")
  sheets <- .cmc_try(readxl::excel_sheets(path), "Excel import failed", "The workbook may be corrupted, password-protected, or unreadable.", "Open and resave the workbook in Excel, then try again.")
  if (!length(sheets)) .cmc_abort("Workbook contains no worksheets", "No worksheet could be read from the selected workbook.", "Add a data worksheet and try again.")
  if (is.null(sheet)) {
    if (length(sheets) > 1L) .cmc_abort("Workbook has multiple worksheets", paste0("Available sheets: ", paste(sheets, collapse = ", "), "."), "Specify the sheet argument, for example cmc_analyze(path, sheet = 'Sheet1').")
    sheet <- sheets[[1L]]
  }
  if (is.numeric(sheet) && (length(sheet) != 1L || is.na(sheet) || sheet < 1L || sheet > length(sheets))) .cmc_abort("Incorrect sheet selection", paste0("Available sheets: ", paste(sheets, collapse = ", "), "."), "Supply a valid sheet name or position.")
  if (is.character(sheet) && (length(sheet) != 1L || !sheet %in% sheets)) .cmc_abort("Incorrect sheet selection", paste0("Available sheets: ", paste(sheets, collapse = ", "), "."), "Supply a valid sheet name or position.")
  sheet_used <- if (is.numeric(sheet)) sheets[[sheet]] else sheet
  warnings <- character()
  raw <- .cmc_try(withCallingHandlers(
    readxl::read_excel(path, sheet = sheet_used, .name_repair = "minimal", trim_ws = FALSE),
    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }
  ), "Excel import failed", "The workbook or selected sheet could not be read.", "Open and resave the workbook in Excel, then select a readable data sheet.")
  detected_names <- names(raw)
  names(raw) <- trimws(names(raw)); canonical <- tolower(names(raw))
  if (ncol(raw) != 2L || !setequal(canonical, c("concentration", "absorbance"))) .cmc_abort("Incorrect column names", "The selected worksheet must contain exactly two columns named Concentration and Absorbance (case-insensitive).", "Rename the two headings and remove any extra columns.")
  raw <- raw[, match(c("concentration", "absorbance"), canonical), drop = FALSE]
  names(raw) <- c("Concentration", "Absorbance")
  cleaned_cells <- lapply(names(raw), function(column) .cmc_clean_numeric_cells(raw[[column]]))
  names(cleaned_cells) <- names(raw)
  invalid <- lapply(names(cleaned_cells), function(column) which(cleaned_cells[[column]]$invalid))
  names(invalid) <- names(raw)
  if (any(lengths(invalid) > 0L)) {
    affected <- vapply(names(invalid)[lengths(invalid) > 0L], function(column) {
      paste0(column, " data rows ", paste(invalid[[column]], collapse = ", "))
    }, character(1))
    .cmc_abort(
      "Non-numeric Concentration or Absorbance values remain after cleaning",
      paste("The following nonblank cells could not be converted to numeric values:", paste(affected, collapse = "; ")),
      "Correct the listed Excel cells so they contain numeric values only, then run the analysis again."
    )
  }
  raw <- data.frame(
    Concentration = cleaned_cells$Concentration$value,
    Absorbance = cleaned_cells$Absorbance$value
  )
  attr(raw, "input_path") <- normalizePath(path, winslash = "/", mustWork = TRUE)
  attr(raw, "missing_before_cleaning") <- vapply(raw, function(x) sum(is.na(x)), integer(1))
  attr(raw, "input_cleaning") <- list(
    cells_cleaned = sum(vapply(cleaned_cells, function(x) sum(x$changed), integer(1))),
    unicode_cells_cleaned = sum(vapply(cleaned_cells, function(x) sum(x$unicode_changed), integer(1))),
    whitespace_cells_cleaned = sum(vapply(cleaned_cells, function(x) sum(x$whitespace_changed), integer(1))),
    concentration_cells_cleaned = sum(cleaned_cells$Concentration$changed),
    absorbance_cells_cleaned = sum(cleaned_cells$Absorbance$changed),
    rows_cleaned = sort(unique(unlist(lapply(cleaned_cells, function(x) which(x$changed)), use.names = FALSE)))
  )
  attr(raw, "input_audit") <- list(column_names_detected = detected_names, sheet_used = sheet_used, available_sheets = sheets, warnings = warnings)
  raw
}

.cmc_clean_numeric_cells <- function(x) {
  original <- as.character(x)
  cleaned <- original
  # Remove zero-width and byte-order characters, then trim regular and Unicode
  # whitespace at the beginning and end of each cell.
  no_unicode <- gsub("[\u200B\u200C\u200D\u2060\uFEFF]", "", cleaned, perl = TRUE)
  whitespace <- "[[:space:]\u00A0\u1680\u2000-\u200A\u202F\u205F\u3000]"
  cleaned <- gsub(paste0("^", whitespace, "+|", whitespace, "+$"), "", no_unicode, perl = TRUE)
  value <- suppressWarnings(as.numeric(cleaned))
  missing <- is.na(original) | is.na(cleaned) | cleaned == ""
  list(
    value = value,
    changed = !is.na(original) & original != cleaned,
    unicode_changed = !is.na(original) & original != no_unicode,
    whitespace_changed = !is.na(no_unicode) & no_unicode != cleaned,
    invalid = !missing & !is.finite(value)
  )
}

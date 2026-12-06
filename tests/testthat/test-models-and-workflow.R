test_that("segmented regression recovers a known breakpoint", {
  fit <- CMCStatR:::.cmc_fit_segmented(cmc_breakpoint_fixture())

  expect_s3_class(fit$model, "segmented")
  expect_lt(abs(unname(fit$estimate) - 0.006), 0.002)
  gradient_ci <- segmented::confint.segmented(fit$model, method = "gradient")
  expect_equal(
    fit$confidence_interval,
    unname(as.numeric(gradient_ci[1, grep("CI.*\\.(low|up)$", colnames(gradient_ci), ignore.case = TRUE)]))
  )
  expect_true(is.finite(fit$davies$p_value))
})

test_that("Davies test does not support a breakpoint in linear data", {
  fit <- CMCStatR:::.cmc_fit_segmented(cmc_no_breakpoint_fixture())

  expect_true(is.finite(fit$davies$p_value))
  expect_gte(fit$davies$p_value, 0.05)
})

test_that("two-line fitting validates its primary breakpoint", {
  fit <- CMCStatR:::.cmc_fit_twoline(cmc_breakpoint_fixture())
  invalid <- CMCStatR:::.cmc_fit_twoline(data.frame(
    Concentration = 1:12,
    Absorbance = 1 + 2 * (1:12)
  ))

  expect_lt(abs(unname(fit$estimate) - 0.006), 0.002)
  expect_true(is.na(invalid$estimate))
  expect_match(invalid$validation_warning, "not reported")
})

test_that("diagnostics return observation-level and test summaries", {
  fit <- CMCStatR:::.cmc_fit_segmented(cmc_breakpoint_fixture(), compute_davies = FALSE)
  diagnostics <- CMCStatR:::.cmc_diagnostics(fit$model)

  expect_equal(nrow(diagnostics$table), nrow(cmc_breakpoint_fixture()))
  expect_true(all(c("Shapiro_Wilk_p", "Breusch_Pagan_p", "Durbin_Watson_p") %in% names(diagnostics$summary)))
  expect_true(all(c("residual", "qq", "influence") %in% names(diagnostics$plots)))
})

test_that("analysis, plot, and export complete for a valid Excel workbook", {
  result <- cmc_analyze(cmc_fixture_workbook(), bootstrap_reps = 200L, seed = 42L)
  output <- tempfile("cmc_export_")
  files <- cmc_export_results(result, output)

  expect_s3_class(result, "cmc_result")
  expect_true(all(c("segmented", "twoline", "bootstrap", "leave_one_out", "diagnostics") %in% names(result)))
  expect_s3_class(cmc_plot_main(result), "ggplot")
  expect_true(file.exists(files[["workbook"]]))
  expect_true(file.exists(files[["markdown"]]))
  expect_match(result$interpretation, "statistical evidence of a change in slope")
  expect_match(result$interpretation, "requires appropriate experimental evidence")
  expect_true(any(readLines(files[["markdown"]]) == result$interpretation))
  report <- readLines(files[["markdown"]])
  for (heading in c("### Duplicate and Replicate Summary", "## Segment Diagnostics")) {
    row <- match(heading, report)
    expect_identical(report[row + 2L], "")
    expect_match(report[row + 3L], "^\\| .+ \\|$")
  }
  pdf_engine <- nzchar(Sys.which("pdflatex"))
  pandoc <- requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()
  strict <- identical(Sys.getenv("CMCSTATR_REQUIRE_FULL_EXPORTS"), "true")
  if (strict) {
    expect_true(pandoc)
    expect_true(pdf_engine)
    expect_true(capabilities("cairo"))
  }

  workbook <- files[["workbook"]]
  expect_true(file.size(workbook) > 0)
  expect_true("Bootstrap" %in% readxl::excel_sheets(workbook))
  expect_equal(readxl::read_excel(workbook, sheet = "Bootstrap")$CMC,
               result$bootstrap$estimates)
  expect_true(file.size(files[["markdown"]]) > 0)

  figure <- file.path(files[["figures"]], "main_CMC")
  png <- paste0(figure, ".png")
  fig_pdf <- paste0(figure, ".pdf")
  svg <- paste0(figure, ".svg")
  expect_true(all(file.size(c(png, fig_pdf, svg)) > 0))
  expect_identical(readBin(png, "raw", n = 8L),
                   as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)))
  expect_identical(rawToChar(readBin(fig_pdf, "raw", n = 5L)), "%PDF-")
  expect_true(any(grepl("<svg[[:space:]>]", readLines(svg, n = 12L))))

  if (pandoc || strict) {
    html <- file.path(output, "CMCStatR_report.html")
    word <- file.path(output, "CMCStatR_report.docx")
    expect_true(all(file.size(c(html, word)) > 0))
    expect_true(any(grepl("<html[[:space:]>]", readLines(html, n = 12L), ignore.case = TRUE)))
    expect_true("word/document.xml" %in% utils::unzip(word, list = TRUE)$Name)
  }
  if ((pandoc && pdf_engine) || strict) {
    pdf <- file.path(output, "CMCStatR_report.pdf")
    expect_true(file.size(pdf) > 0)
    expect_identical(rawToChar(readBin(pdf, "raw", n = 5L)), "%PDF-")
  }
})

test_that("parallel bootstrap requests are explicitly reported as serial", {
  expect_message(
    CMCStatR:::.cmc_bootstrap(cmc_breakpoint_fixture(), reps = 200L, seed = 42L, parallel = TRUE, ncpus = 2L),
    "not implemented"
  )
})


test_that("missing optional renderer leaves Markdown and explains omitted reports", {
  if (requireNamespace("rmarkdown", quietly = TRUE)) {
    local_mocked_bindings(pandoc_available = function(...) FALSE, .package = "rmarkdown")
  }
  output <- tempfile("cmc_no_renderer_")
  dir.create(output)
  markdown <- file.path(output, "CMCStatR_report.md")
  writeLines("# Synthetic report", markdown)

  expect_false(CMCStatR:::.cmc_render_reports(markdown, output))
  expect_identical(readLines(markdown), "# Synthetic report")
  expect_match(readLines(file.path(output, "report_rendering_note.txt")),
               "Optional reports were not rendered")
  expect_false(any(file.exists(file.path(
    output, paste0("CMCStatR_report.", c("html", "docx", "pdf"))
  ))))
})

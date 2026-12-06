args <- commandArgs(trailingOnly = TRUE)
print(sessionInfo())
print(extSoftVersion())
print(La_library())
for (p in c("digest", "ggplot2", "lmtest", "openxlsx", "readxl", "segmented",
            "knitr", "rmarkdown", "shiny", "testthat", "tinytex")) {
  if (requireNamespace(p, quietly = TRUE)) cat(p, as.character(packageVersion(p)), "\n")
}
cat("Pandoc:", as.character(rmarkdown::pandoc_version()), "\n")
print(Sys.which(c("pdflatex", "latex", "makeindex", "kpsewhich", "tlmgr", "texi2dvi")))

library(CMCStatR, lib.loc = args[[1L]])
stopifnot(as.character(packageVersion("CMCStatR")) == "1.3.2")
z <- CMCStatR:::mc_run_one_simulation(list(
  id = 1L, true_cmc = 0.5, n_points = 4,
  concentration_min = 0, concentration_max = 1,
  intercept = 0, slope_before = 1, slope_after = 1,
  sigma = 0, seed = 1L, has_breakpoint = FALSE
))
s <- mc_summarize_results(z)
eligible <- z$fit_success && is.finite(z$davies_p_value)
cat("Noiseless null-design result\n")
print(z[c("fit_success", "estimated_cmc", "davies_p_value", "error",
          "absolute_error", "ci_covers_true")], row.names = FALSE)
print(s[c("total_simulations", "successful_fits", "failed_fits",
          "convergence_rate", "bias", "RMSE", "ci_coverage_rate",
          "false_positive_rate", "all_attempt_false_positive_rate")], row.names = FALSE)
cat("Eligible conditional denominator:", as.integer(eligible), "\n")
stopifnot(nrow(z) == 1L, nrow(s) == 1L, is.na(z$absolute_error),
          is.na(z$ci_covers_true), identical(z$fit_success, is.finite(z$estimated_cmc)),
          s$successful_fits == as.integer(z$fit_success),
          s$failed_fits == as.integer(!z$fit_success),
          is.na(s$false_positive_rate) == !eligible)

book <- system.file("extdata", "example_CMC.xlsx", package = "CMCStatR")
x <- cmc_analyze(book, bootstrap_reps = 200L, seed = 42L)
dir <- args[[2L]]
options(tinytex.clean = FALSE, tinytex.install_packages = FALSE)
if (.Platform$OS.type == "windows") {
  root <- normalizePath(file.path(Sys.getenv("RUNNER_TEMP"), "cmcstatr-diagnostics", "texlive"),
                        winslash = "/", mustWork = TRUE)
  options(tinytex.tlmgr.path = file.path(root, "bin/windows/tlmgr.bat"))
  paths <- c(Sys.which(c("pdflatex", "makeindex", "kpsewhich")),
             vapply(c("booktabs.sty", "footnote.sty", "xkeyval.sty", "pcrr8t.tfm", "pcrr8c.tfm"),
                    function(f) system2("kpsewhich", f, stdout = TRUE)[1L], character(1L)))
  print(paths)
  stopifnot(all(startsWith(tolower(normalizePath(paths, winslash = "/", mustWork = TRUE)),
                           paste0(tolower(root), "/"))))
}
cmc_export_results(x, dir)
files <- file.path(dir, c("CMCStatR_results.xlsx", "CMCStatR_report.md",
                         "CMCStatR_report.html", "CMCStatR_report.docx",
                         "CMCStatR_report.pdf", "figures/main_CMC.png",
                         "figures/main_CMC.pdf", "figures/main_CMC.svg"))
pdf <- function(path) identical(rawToChar(readBin(path, "raw", n = 5L)), "%PDF-")
checks <- c(
  Excel = "Bootstrap" %in% readxl::excel_sheets(files[1L]),
  Markdown = any(grepl("Scientific Interpretation", readLines(files[2L]))),
  HTML = any(grepl("<html[[:space:]>]", readLines(files[3L], n = 12L), ignore.case = TRUE)),
  Word = "word/document.xml" %in% utils::unzip(files[4L], list = TRUE)$Name,
  PDF_report = pdf(files[5L]),
  PNG_figure = identical(readBin(files[6L], "raw", n = 8L),
                         as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))),
  PDF_figure = pdf(files[7L]),
  SVG_figure = any(grepl("<svg[[:space:]>]", readLines(files[8L], n = 12L)))
)
print(data.frame(format = names(checks), bytes = file.size(files),
                 valid = unname(checks)), row.names = FALSE)
stopifnot(all(file.size(files) > 0), all(checks))

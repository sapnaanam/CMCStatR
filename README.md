# CMCStatR

![R version](https://img.shields.io/badge/R-%3E%3D%204.0-276DC3?logo=r)
![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24946518.svg)](https://doi.org/10.5281/zenodo.24946518)
CMCStatR analyzes critical micelle concentration (CMC) from UV-Visible
absorbance data using linear concentration.

## Install from an archive

1. Install [R](https://cran.r-project.org/) 4.0.0 or later and open R or RStudio.
2. Open the [v1.3.2 release](https://github.com/sapnaanam/CMCStatR/releases/tag/v1.3.2)
   and download [CMCStatR_1.3.2.tar.gz](https://github.com/sapnaanam/CMCStatR/releases/download/v1.3.2/CMCStatR_1.3.2.tar.gz).
   The [SHA-256 manifest](https://github.com/sapnaanam/CMCStatR/releases/download/v1.3.2/SHA256SUMS.txt)
   is available alongside the archive.
3. Run the commands below. Select the downloaded CMCStatR archive in the file chooser.

```r
install.packages(c("digest", "ggplot2", "lmtest", "openxlsx", "readxl",
                   "segmented", "zip"), repos = "https://cloud.r-project.org")
install.packages(file.choose(), repos = NULL, type = "source")
packageVersion("CMCStatR")
```

## Quick start

```r
library(CMCStatR)
path <- system.file(
    "extdata",
    "example_CMC.xlsx",
    package = "CMCStatR"
)

result <- cmc_analyze(path)
cmc_export_results(result, "CMC_results")
```

The input workbook must have exactly one concentration column and one absorbance column. Column names are matched case-insensitively (`Concentration`, `Absorbance`). For a workbook with multiple sheets, choose the data sheet explicitly: `cmc_analyze(path, sheet = "Data")`.

## Input audit and reproducibility

Before fitting, CMCStatR records the source row count, retained and removed
rows, exact duplicate rows, missing rows, Unicode and ordinary-whitespace
cleaning, the selected worksheet, detected column names, import warnings, and
whether concentrations were reordered. It retains a first/last-ten-row preview
of the cleaned data, a replicate summary, and a SHA-256 checksum of the exact
cleaned dataset used for analysis. These audit details are available in
`result$input_audit`, printed in the console summary, and included in the
Excel and Markdown exports.

`cmc_export_results(result, "CMC_results")` also writes optional companion
files by default: `cleaned_data.csv`, `cleaned_data.xlsx`, `removed_rows.csv`,
and `audit_log.txt`. Set `audit_exports = FALSE` to omit those companion files.

`example_CMC.xlsx` contains 24 fully synthetic observations with concentration
in mol/L and absorbance in AU. The simulated slope change is at 0.0065 mol/L.
The [generation script](inst/extdata/generate_example_CMC.R) and
[provenance record](inst/extdata/example_CMC_provenance.md) document the model
and seed. The dataset illustrates the workflow and provides no experimental
evidence of micellization. Replace `path` with your own `.xls` or `.xlsx` workbook for an
experimental analysis.

## Use the Shiny interface

Install Shiny once. Copy the bundled synthetic Excel workbook to your current
working directory. Run `getwd()` to see that folder, or use a different
writable destination in `file.copy()`.

```r
install.packages("shiny", repos = "https://cloud.r-project.org")
example <- system.file("extdata", "example_CMC.xlsx", package = "CMCStatR")
file.copy(example, file.path(getwd(), "example_CMC.xlsx"))
shiny::runApp(CMCStatR::cmc_app(), host = "127.0.0.1", launch.browser = TRUE)
```

Keep R running. If the browser does not open, copy the current **Listening on**
address into a browser on the same computer. Upload `example_CMC.xlsx`, select a
worksheet if prompted, click **Run analysis**, then click **Download complete
results**. Extract the ZIP from your browser's download folder.

## Optional reports

The standard download includes Excel, Markdown, figures and audit files.
Set up the optional tools below if you also want HTML, Word or PDF.

1. **HTML and Word:** Install the R package `rmarkdown`. These formats also
   require Pandoc, a separate document converter. RStudio may already provide a
   copy. If the check returns `FALSE`, install [Pandoc](https://pandoc.org/installing.html),
   restart R or RStudio, and run the check again.

```r
install.packages("rmarkdown")
rmarkdown::pandoc_available()
```

2. **PDF:** Keep `rmarkdown` and Pandoc, and install a LaTeX distribution.
   [TinyTeX](https://yihui.org/tinytex/) is one option. Installing the R package
   `tinytex` gives you the installer function. Run the second command to install
   the separate LaTeX distribution. If you already have working LaTeX, you can use it.

```r
install.packages("tinytex")
tinytex::install_tinytex()
```

   Restart R or RStudio and run `Sys.which("pdflatex")`. A nonempty path means
   R can find the PDF engine. LaTeX also needs the report's style files, including
   `booktabs.sty` and `footnote.sty`.

Run the export or download again after setup. If an optional report is missing,
open `report_rendering_note.txt` inside the results folder or ZIP for the reason.

## What the analysis returns

`cmc_analyze()` returns a `cmc_result` object. Its principal components are the
segmented-regression estimate, Davies' test, exhaustive two-line sensitivity
fit, bootstrap and leave-one-out summaries, diagnostics, model comparison,
input audit, and reproducibility record. Use `print(result)` for a concise
summary and `summary(result)` for a compact tabular overview.

`cmc_export_results()` writes the Excel workbook, self-contained Markdown
report, figures, cleaned-data/audit companions, log, and session information. HTML and Word reports require rmarkdown and Pandoc. PDF
report rendering also requires a working LaTeX installation with pdflatex
on the PATH visible to R. TinyTeX is one option on Windows, Linux and macOS.
SVG figures use R's Cairo-backed grDevices::svg(). Use an R build with Cairo
support and its runtime libraries on Linux. On macOS, CRAN R builds that
link Cairo to X11 require XQuartz. On Windows, use a Cairo-enabled R build.
Check the PDF engine with Sys.which("pdflatex") and the SVG device by
creating a small SVG from the same R session used for analysis.

## Interpretation

Davies' test evaluates statistical evidence of a slope change. When its
p-value is below 0.05, the segmented breakpoint is the primary statistical
estimate. Chemical interpretation as micellization requires appropriate
experimental evidence. With weaker statistical evidence, treat fitted
breakpoints as exploratory. CMCStatR integrates established methods in a
reproducible CMC workflow.

Monte Carlo summaries retain the condition flag and report breakpoint error
and coverage as NA when no true breakpoint exists. For null simulations,
use convergence, failures, and Davies false-positive rates. Restrict plots of
breakpoint bias, RMSE, or coverage to breakpoint-present conditions. Simulation
findings apply to the evaluated designs.

Bootstrap percentile and BCa intervals are calculated from validated resamples
of the exhaustive two-line RSS estimator; they are a sensitivity analysis and
not confidence intervals for the segmented-regression primary estimate.
Leave-one-out summaries include only finite breakpoints inside the observed
concentration range.

## Troubleshooting

| Situation | What to do |
|:--|:--|
| Workbook has multiple sheets | Specify `sheet = "Data"` in `cmc_analyze()`, or select the worksheet in the optional Shiny interface. |
| Numeric import error | Check the reported row and column, including hidden Unicode spaces or text values. |
| No primary CMC reported | Review Davies' test and report the fitted breakpoint only as exploratory when the test is not significant. |
| Bootstrap is slow | Use the default 1,000 resamples for final analyses; development checks may use the supported minimum of 200. |
| Large dataset | The BCa interval includes leave-one-observation-out jackknife refits, so runtime grows with the number of rows. |

## Support and contributing

Use the [GitHub issue tracker](https://github.com/sapnaanam/CMCStatR/issues). Please read [SUPPORT.md](SUPPORT.md) before opening an issue, and see
[CONTRIBUTING.md](CONTRIBUTING.md) for contribution and scientific-safeguard
guidance. Report security concerns privately as described in [SECURITY.md](SECURITY.md).

## Authors and contributions

Sapna Anam (Physical Chemistry) led software development and is the sole
package maintainer. Rubina Ghulam Akbar (Statistics) provided ongoing
statistical consultation, discussed results at different stages of development,
and advised on statistical decisions that informed the methodology.

Sapna Anam: [ORCID 0009-0000-2861-7481](https://orcid.org/0009-0000-2861-7481).

Rubina Ghulam Akbar: [ORCID 0009-0005-6723-0390](https://orcid.org/0009-0005-6723-0390).

## License

CMCStatR is distributed under the [MIT license](LICENSE.md).

## Zenodo publication and archival information

CMCStatR v1.3.2 was archived on Zenodo on December 7, 2026. The
[Zenodo record](https://zenodo.org/records/24946519) contains the same
source archive and SHA-256 manifest as the
[GitHub v1.3.2 release](https://github.com/sapnaanam/CMCStatR/releases/tag/v1.3.2).

- [Version-specific DOI](https://doi.org/10.5281/zenodo.24946519)
  identifies the exact v1.3.2 archive. Use it when citing this version.
- [Concept DOI](https://doi.org/10.5281/zenodo.24946518)
  identifies CMCStatR across archived versions and resolves to the latest
  published version on Zenodo.

## Citation

Anam, S., & Ghulam Akbar, R. (2026). CMCStatR: Critical Micelle Concentration Analysis from UV-Visible Data (Version 1.3.2) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.24946519](https://doi.org/10.5281/zenodo.24946519)

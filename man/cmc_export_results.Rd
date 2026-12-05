\name{cmc_export_results}
\alias{cmc_export_results}
\title{Export CMC analysis results}
\usage{cmc_export_results(result, output_dir, audit_exports = TRUE)}
\arguments{\item{result}{A \code{cmc_result} object.}\item{output_dir}{Output directory.}\item{audit_exports}{Whether to write cleaned-data and audit companion files.}}
\value{Named paths to output artifacts.}
\description{Writes Excel, Markdown, figures, log, and session information. The
Excel workbook and Markdown report include overall segmented-regression and
per-segment diagnostic summaries, input audit, previews, checksum, and optional
rendered reports. By default, cleaned-data and audit companion files are also written.}
\examples{\dontrun{cmc_export_results(result, "results")}}

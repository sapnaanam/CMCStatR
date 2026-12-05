\name{cmc_analyze}
\alias{cmc_analyze}
\title{Analyze Critical Micelle Concentration data}
\usage{cmc_analyze(path, bootstrap_reps = 1000L, seed = 20260712L,
  remove_outliers = FALSE, parallel = FALSE, ncpus = 1L, progress = NULL,
  sheet = NULL)}
\arguments{\item{path}{Path to an Excel workbook.}\item{bootstrap_reps}{Number of bootstrap resamples.}\item{seed}{Random seed.}\item{remove_outliers}{Whether to remove robust residual outliers.}\item{parallel}{Request parallel bootstrap execution. Parallel execution is not currently implemented; requested runs continue serially with an informative message.}\item{ncpus}{Requested number of bootstrap workers. This is currently a placeholder and does not change serial execution.}\item{progress}{Optional progress callback.}\item{sheet}{Worksheet name or position; required only when a workbook has multiple worksheets.}}
\value{An object of class \code{cmc_result}, including overall segmented-regression
and per-segment reporting summaries, input audit, and reproducibility record.}
\description{Runs the complete CMCStatR workflow on linear concentration data and
prints a concise professional analysis summary.}
\examples{\dontrun{result <- cmc_analyze("experiment.xlsx")}}

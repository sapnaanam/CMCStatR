\name{cmc_import_excel}
\alias{cmc_import_excel}
\title{Import a CMC Excel workbook safely}
\usage{cmc_import_excel(path, sheet = NULL)}
\arguments{\item{path}{Path to an \code{.xls} or \code{.xlsx} workbook.}
\item{sheet}{Worksheet name or position. Required when a workbook contains multiple worksheets.}}
\value{A data frame with canonical Concentration and Absorbance columns and import-audit attributes.}
\description{Reads the selected worksheet and validates its two required headings
case-insensitively. Leading/trailing ordinary or Unicode whitespace and hidden
characters are removed from numeric cells before conversion; nonblank values
that remain nonnumeric are reported with their affected data rows and columns.
Data-row positions refer to imported observations, not literal worksheet row
numbers.}
\examples{\dontrun{data <- cmc_import_excel("experiment.xlsx")}}

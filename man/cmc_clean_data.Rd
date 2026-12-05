\name{cmc_clean_data}
\alias{cmc_clean_data}
\title{Validate and clean CMC data}
\usage{cmc_clean_data(data, remove_outliers = FALSE, outlier_z = 3.5)}
\arguments{\item{data}{Data imported by \code{cmc_import_excel}.}\item{remove_outliers}{Whether to remove robust outliers.}\item{outlier_z}{Robust z-score cutoff.}}
\value{A list containing cleaned data and an audit table.}
\description{Audits missing, non-numeric, duplicated, and impossible values before fitting.}
\details{Because residuals are computed from a single-line model, observations
near a genuine CMC transition may appear as outliers. Use optional outlier
removal cautiously.}

\name{cmc_app}
\alias{cmc_app}
\title{Launch the CMCStatR graphical interface}
\usage{cmc_app()}
\value{A Shiny application object.}
\description{Launches the point-and-click CMC analysis interface. When an uploaded workbook has multiple worksheets, the GUI displays a worksheet selector and passes the selected sheet to the existing analysis workflow. The GUI is optional: this function gives installation guidance when the suggested \pkg{shiny} package is unavailable. Core CMCStatR analysis functions do not require Shiny.}
\examples{\dontrun{cmc_app()}}

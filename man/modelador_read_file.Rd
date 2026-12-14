\name{modelador_read_file}
\alias{modelador_read_file}
\title{Read a CSV or XLSX file into a tibble}
\usage{
modelador_read_file(path, sheet = NULL)
}
\arguments{
\item{path}{Path to the file.}
\item{sheet}{Sheet name or index, used for Excel files only.}
}
\value{
A tibble with the content of the file.
}
\description{
Reads a CSV file with \code{readr} or an Excel file with \code{readxl},
the two formats accepted by the data tab of the application.
}
\examples{
path <- system.file('extdata', 'demo_sales.csv', package = 'modelador')
if (nzchar(path)) {
  head(modelador::modelador_read_file(path))
}
}

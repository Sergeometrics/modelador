\name{modelador_module}
\alias{modelador_module}
\title{Use modelador inside another shiny application}
\usage{
modelador_module(id, data = NULL)
}
\arguments{
\item{id}{Module id, unique within the application.}
\item{data}{Optional data frame to start with.}
}
\value{
A shiny UI definition to insert in the page.
}
\description{
Returns the user interface of the application, ready to be embedded in
another shiny app. The matching server function is
\code{\link{modelador_module_server}}.
}
\examples{
if (interactive()) {
  shiny::shinyApp(
    ui = modelador::modelador_module('mod'),
    server = function(input, output, session) {
      modelador::modelador_module_server('mod')
    }
  )
}
}

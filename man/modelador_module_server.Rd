\name{modelador_module_server}
\alias{modelador_module_server}
\title{Server counterpart of modelador_module}
\usage{
modelador_module_server(id, data = NULL)
}
\arguments{
\item{id}{Module id, must match the one used in
\code{\link{modelador_module}}.}
\item{data}{Optional data frame to start with.}
}
\value{
Called for its side effect.
}
\description{
Initializes the modelador modules inside a host application.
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

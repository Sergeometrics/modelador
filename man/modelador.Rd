\name{modelador}
\alias{modelador}
\title{Launch the modelador application}
\usage{
modelador(data = NULL, launch.browser = TRUE, ...)
}
\arguments{
\item{data}{Optional data frame to start with.}
\item{launch.browser}{Logical. Whether the application should be opened in a
browser window.}
\item{...}{Not used, present for future extensions.}
}
\value{
A shiny application object. When \code{launch.browser} is \code{TRUE} the
function does not return until the application is closed.
}
\description{
A point and click interface for linear (\code{lm}), generalized linear
(\code{glm}) and multinomial models. Variables are dragged and dropped into
the response and predictor areas, they can be transformed interactively, and
the resulting models are inspected, automatically optimized, compared with
residual diagnostics and exported as reproducible R code.
}
\examples{
if (interactive()) {
  modelador::modelador()
}
}

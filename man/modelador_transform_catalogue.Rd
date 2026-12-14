\name{modelador_transform_catalogue}
\alias{modelador_transform_catalogue}
\title{Transformations available for the dragged variables}
\usage{
modelador_transform_catalogue()
}
\value{
A data frame with one row per transformation and the columns \code{id},
\code{display} (how the transformation is shown in the interface),
\code{expr} (the expression inserted in the model formula),
\code{numeric_only} and \code{positive_only}.
}
\description{
The catalogue drives the contextual menu that appears when a variable is
right clicked in the model builder.
}
\examples{
modelador::modelador_transform_catalogue()
}

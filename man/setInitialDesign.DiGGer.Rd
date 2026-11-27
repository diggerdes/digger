\name{setInitialDesign}
\alias{setInitialDesign}
\alias{setInitialDesign.DiGGer}
\title{ Set an Initial Design for a DiGGer search. }
\description{
  Use a supplied design or use the \code{DiGGer} search parameters to
  create a design to use as the starting design in a \code{DiGGer}
  search.
}
\usage{
\method{setInitialDesign}{DiGGer}(this, design = NULL, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{design}{ If supplied \code{design} must be a matrix of design
    numbers conforming to the design specifications of the \code{DiGGer}
    search. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{programming}
\keyword{methods}

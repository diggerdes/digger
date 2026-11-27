\name{getIntermediateDesign}
\alias{getIntermediateDesign}
\alias{getIntermediateDesign.DiGGer}
\title{ Get the design from a DiGGer search phase.}
\description{
  Get the design, the matrix of design numbers, after the specified
  phase has run from a \code{DiGGer} search object.
}
\usage{
\method{getIntermediateDesign}{DiGGer}(this, phaseNo=1,...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object.}
  \item{phaseNo}{ The DiGGer \code{phase} number to be queried.}
  \item{\dots}{ Not used.}
}
\value{
  A matrix of design numbers.
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

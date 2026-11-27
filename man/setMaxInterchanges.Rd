\name{setMaxInterchanges}
\alias{setMaxInterchanges}
\alias{setMaxInterchanges.DiGGer}
\alias{setMaxInterchanges.Phase}
\title{ Set the maximum number of treatment interchanges in a
  DiGGer search Phase. }
\description{
  Set the maximum number of treatment interchanges in a \code{DiGGer}
  search Phase.
}
\usage{
\method{setMaxInterchanges}{DiGGer}(this, phaseNo = 1, maxInterchanges = 1e+05,
...)
\method{setMaxInterchanges}{Phase}(this, maxInterchanges = 1e+05, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The phase number of the \code{DiGGer} search to be
    modified. }
  \item{maxInterchanges}{ The maximum number of interchanges to test in
    this search \code{Phase}. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{programming}
\keyword{methods}

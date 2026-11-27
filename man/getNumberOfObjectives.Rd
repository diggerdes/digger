\name{getNumberOfObjectives}
\alias{getNumberOfObjectives}
\alias{getNumberOfObjectives.DiGGer}
\alias{getNumberOfObjectives.Phase}
\title{ Get the number of objectives in a DiGGer search phase. }
\description{
  Get the number of objectives to be optimised in a DiGGer search
  phase.
}
\usage{
\method{getNumberOfObjectives}{DiGGer}(this, phaseNo = 1, ...)
\method{getNumberOfObjectives}{Phase}(this, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} or \code{Phase} object from a DiGGer
    search.}
  \item{phaseNo}{The \code{Phase} number to be queried. }
  \item{\dots}{ Not used. }
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

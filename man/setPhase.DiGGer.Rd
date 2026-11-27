\name{setPhase}
\alias{setPhase}
\alias{setPhase.DiGGer}
\title{ Modify a DiGGer search Phase. }
\description{
  Modify an existing \code{DiGGer} search Phase.
}
\usage{
\method{setPhase}{DiGGer}(this, phaseNo = 1, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The \code{Phase} number of the DiGGer object to be
    modified. }
  \item{\dots}{ A DiGGer \code{Phase()} object. }
}
\details{
  A DiGGer \code{Phase} object controls a search within DiGGer.  The
  initial phase will use the initial design supplied to, or constructed
  by, the \code{DiGGer()} constructor function.  Subsequent search
  phases use the best design found in the previous search phase.

  The search \code{Phase} defines the template blocks for allowable
  swaps and for blocks of correlated error.  The A-measure type, target
  A-measure, maximum treatment interchanges to test and search intensity
  paramaters are specified.  The number of objectives is given
  \code{numberOfObjectives >= 1}, and an \code{Objective} object supplied
  for each of these objectives.
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

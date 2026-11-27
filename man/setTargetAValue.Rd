\name{setTargetAValue}
\alias{setTargetAValue}
\alias{setTargetAValue.DiGGer}
\alias{setTargetAValue.Phase}
\title{ Set the target A-value. }
\description{
  Set the A-value to be used as a stopping rule in a \code{DiGGer}
  search Phase.  A value of \code{0.0} is unattainable so this default
  ignores the A-value efficiency measure as a stopping rule in the
  search.
}
\usage{
\method{setTargetAValue}{DiGGer}(this, phaseNo = 1, targetAValue = 0, ...)
\method{setTargetAValue}{Phase}(this, targetAValue = 0, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{phaseNo}{ The \code{Phase} number to be modified. }
  \item{targetAValue}{ The A-value used to stop a DiGGer search phase.
    When the current A-value falls below the \code{targetAValue} the
    current search phase is stopped. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

\name{setCorrelation}
\alias{setCorrelation}
\alias{setCorrelation.DiGGer}
\alias{setCorrelation.Phase}
\alias{setCorrelation.Objective}
\title{ Modify a Correlation object in a DiGGer search. }
\description{
  Modify a Correlation object in a \code{DiGGer} search.
}
\usage{
\method{setCorrelation}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, rowModel =
"AR", rowParameter = 0.5, columnModel = "AR", columnParameter = 0.5,
spatialVarianceRatio = 1, ...)
\method{setCorrelation}{Phase}(this, objectiveNo = 1, rowModel =
"AR", rowParameter = 0.5, columnModel = "AR", columnParameter = 0.5,
spatialVarianceRatio = 1, ...)
\method{setCorrelation}{Objective}(this, rowModel =
"AR", rowParameter = 0.5, columnModel = "AR", columnParameter = 0.5,
spatialVarianceRatio = 1, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The Phase number to be modified. }
  \item{objectiveNo}{ The Objective number to be modified. }
  \item{rowModel}{ \code{"AR"} for AutoRegressive, \code{"MA"} for
    Moving Average or \code{"ID"} for identity (no correlation). }
  \item{rowParameter}{ A value (-1,1) for \code{"AR"}, (-0.5,0.5) for
    \code{"MA"} or [0.0] for \code{"ID"}. }
  \item{columnModel}{ \code{"AR"} for AutoRegressive, \code{"MA"} for
    Moving Average or \code{"ID"} for identity (no correlation). }
  \item{columnParameter}{ A value (-1,1) for \code{"AR"}, (-0.5,0.5) for
    \code{"MA"} or [0.0] for \code{"ID"}. }
  \item{spatialVarianceRatio}{ A positive variance ratio. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\seealso{ \code{\link{Correlation}}}
\keyword{programming}
\keyword{methods}

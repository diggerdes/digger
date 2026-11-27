\name{getLinearCovariate}
\alias{getLinearCovariate}
\alias{getLinearCovariate.DiGGer}
\alias{getLinearCovariate.Phase}
\alias{getLinearCovariate.Objective}
\title{ Get the linear covariate from a DiGGer objective. }
\description{
   Get the linear covariate from a DiGGer objective.
}
\usage{
\method{getLinearCovariate}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{getLinearCovariate}{Phase}(this, objectiveNo = 1, ...)
\method{getLinearCovariate}{Objective}(this, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer}, \code{Phase} or \code{Objective}
    object of a DiGGer search. }
  \item{phaseNo}{The \code{Phase} of the DiGGer search to be accessed.}
  \item{objectiveNo}{The \code{Objective} of the DiGGer search to be accessed.}
  \item{\dots}{ Not used.}
}
\value{
  A text "NONE", "ROWS", "COLUMNS" or "BOTH".
}
\author{Neil Coombes }
\keyword{programming}
\keyword{methods}

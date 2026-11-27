\name{getObjective}
\alias{getObjective}
\alias{getObjective.DiGGer}
\alias{getObjective.Phase}
\title{ Get an objective from a DiGGer search. }
\description{
  Get an objective from a DiGGer search.
}
\usage{
\method{getObjective}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{getObjective}{Phase}(this, objectiveNo = 1, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} or \code{Phase} object from a DiGGer
    search.}
  \item{phaseNo}{ The \code{Phase} number to be queried. }
  \item{objectiveNo}{ The \code{Objective} to be returned. }
  \item{\dots}{ Not used. }
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

\name{getObjectiveWeight}
\alias{getObjectiveWeight}
\alias{getObjectiveWeight.DiGGer}
\alias{getObjectiveWeight.Phase}
\alias{getObjectiveWeight.Objective}
\title{ Get the weight used for a DiGGer objective. }
\description{
  Get the weight used to scale the A-measure associated with a
  DiGGer objective.

}
\usage{
\method{getObjectiveWeight}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{getObjectiveWeight}{Phase}(this, objectiveNo = 1, ...)
\method{getObjectiveWeight}{Objective}(this, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer}, \code{Phase} or \code{Objective} from
    a DiGGer search. }
  \item{phaseNo}{ The \code{Phase} to be queried. }
  \item{objectiveNo}{ The \code{Objective} to be queried. }
  \item{\dots}{ Not used. }
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

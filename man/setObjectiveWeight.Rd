\name{setObjectiveWeight}
\alias{setObjectiveWeight}
\alias{setObjectiveWeight.DiGGer}
\alias{setObjectiveWeight.Phase}
\alias{setObjectiveWeight.Objective}
\title{ Set the scaling weight for a DiGGer Objective. }
\description{
  Modify the multiplication factor for the A-measure of a DiGGer
  \code{Objective}.
}
\usage{
\method{setObjectiveWeight}{DiGGer}(this, phaseNo = 1, objectiveNo = 1,
objectiveWeight = 1, ...)
\method{setObjectiveWeight}{Phase}(this, objectiveNo = 1,
objectiveWeight = 1, ...)
\method{setObjectiveWeight}{Objective}(this, objectiveWeight = 1, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search or component object. }
  \item{phaseNo}{ The \code{Phase} number to be modified. }
  \item{objectiveNo}{ The \code{Objective} number to be modified. }
  \item{objectiveWeight}{ The multiplication factor for the A-measure of
    this objective. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

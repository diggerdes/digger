\name{setObjective}
\alias{setObjective}
\alias{setObjective.DiGGer}
\alias{setObjective.Phase}
\title{ Set an Objective to optimise in a DiGGer search }
\description{
  Modify an existing \code{Objective} to be optimised in a DiGGer
  search.
}
\usage{
\method{setObjective}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{setObjective}{Phase}(this, objectiveNo, weight=1.00,
                     linearCovariate="NONE", blocks=NULL,
                     corr=Correlation(), ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{phaseNo}{ The \code{Phase} number to be modified. }
  \item{objectiveNo}{ The \code{Objective} number to be modified. }
  \item{weight}{Weight to multiply the A-measure associated with the
    objective.}
  \item{linearCovariate}{Code for the linear covariate of this
    objective.  One of "NONE", "ROWS","COLUMNS" or "BOTH".}
  \item{blocks}{Either \code{NULL} or a list of \code{Block} objects.}
  \item{corr}{The \code{Correlation} object of this objective.}
  \item{\dots}{ Not used.}
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

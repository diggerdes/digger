\name{setLinearCovariate}
\alias{setLinearCovariate}
\alias{setLinearCovariate.DiGGer}
\alias{setLinearCovariate.Phase}
\alias{setLinearCovariate.Objective}
\title{ Set the Linear Covariate in a DiGGer search objective. }
\description{
  Set the Linear Covariate in a \code{DiGGer} search objective.
}
\usage{
\method{setLinearCovariate}{DiGGer}(this, phaseNo = 1, objectiveNo = 1,
linearCovariate = "NONE", ...)

\method{setLinearCovariate}{Phase}(this, objectiveNo = 1,
linearCovariate = "NONE", ...)

\method{setLinearCovariate}{Objective}(this, linearCovariate = "NONE", ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The phase number of the DiGGer search to be
    modified. }
  \item{objectiveNo}{ The objective number of the DiGGer search phase to
    be modified. }
  \item{linearCovariate}{ A text specifying the linear covariate:
    \code{"NONE"} for no linear covariate, \code{"ROWS"} for a linear
    covariate based on row number, \code{"COLUMNS"} for a linear
    covariate based on column number or \code{"BOTH"} for two
    covariates, one for rows and one for columns in the design. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{programming}
\keyword{methods}

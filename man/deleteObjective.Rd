\name{deleteObjective}
\alias{deleteObjective}
\alias{deleteObjective.DiGGer}
\alias{deleteObjective.Phase}
\title{Delete an Objective from a DiGGer search}
\description{
Delete an \code{Objective} from a DiGGer search.
}
\usage{
\method{deleteObjective}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{deleteObjective}{Phase}(this, objectiveNo = 1, ...)
}
\arguments{
  \item{this}{The DiGGer object to be modified}
  \item{phaseNo}{The Phase of the DiGGer search to be modified.}
  \item{objectiveNo}{The Objective to be deleted from the search.}
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

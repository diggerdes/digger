\name{deleteBlock}
\alias{deleteBlock}
\alias{deleteBlock.DiGGer}
\alias{deleteBlock.Phase}
\alias{deleteBlock.Objective}
\title{Delete a Block from an objective in a DiGGer search}
\description{
Delete a \code{Block} from an objective in a DiGGer search.
}
\usage{
\method{deleteBlock}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, blockNo = 1, ...)
\method{deleteBlock}{Phase}(this, objectiveNo = 1, blockNo = 1, ...)
\method{deleteBlock}{Objective}(this, blockNo = 1, ...)
}
\arguments{
  \item{this}{The DiGGer object to be modified}
  \item{phaseNo}{The Phase of the DiGGer search to be modified.}
  \item{objectiveNo}{The Objective to be modified.}
  \item{blockNo}{The block to be deleted from the objective.}
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

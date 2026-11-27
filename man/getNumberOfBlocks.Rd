\name{getNumberOfBlocks}
\alias{getNumberOfBlocks}
\alias{getNumberOfBlocks.DiGGer}
\alias{getNumberOfBlocks.Phase}
\alias{getNumberOfBlocks.Objective}
\title{ Get the number of block factors in a DiGGer objective }
\description{
  Get the number of block factors in a \code{DiGGer} objective.
}
\usage{
\method{getNumberOfBlocks}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{getNumberOfBlocks}{Phase}(this, objectiveNo = 1, ...)
\method{getNumberOfBlocks}{Objective}(this, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{phaseNo}{ The \code{Phase} number to be queried. }
  \item{objectiveNo}{ The \code{Objective} number to be queried. }
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

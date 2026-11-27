\name{addBlock}
\alias{addBlock}
\alias{addBlock.DiGGer}
\alias{addBlock.Phase}
\alias{addBlock.Objective}
\title{Add a block to an objective in a DiGGer object.}
\description{
  Add a \code{Block()} object to a search objective in a DiGGer search
  object.
}
\usage{
\method{addBlock}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, newBlock = Block(), ...)
\method{addBlock}{Phase}(this, objectiveNo = 1, newBlock = Block(), ...)
\method{addBlock}{Objective}(this, newBlock = Block(), ...)
}
\arguments{
  \item{this}{The DiGGer object to be modified.}
  \item{phaseNo}{The Phase of the DiGGer search to be modified.}
  \item{objectiveNo}{The Objective to be modified.}
  \item{newBlock}{The \code{Block()} object to be added to the search
    objective.  The default adds a "nugget" variance,
    \code{rowsInBlock=1}, \code{columnsInBlock=1},
    \code{blockVarianceRatio=0.1}.}
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\seealso{ \code{\link{Block}} }
\keyword{programming}
\keyword{methods}


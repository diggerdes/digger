\name{getBlock}
\alias{getBlock}
\alias{getBlock.DiGGer}
\alias{getBlock.Phase}
\alias{getBlock.Objective}
\title{Get a Block object from a DiGGer search object.}
\description{
  Get a copy of a \code{Block} object from a DiGGer search object.
}
\usage{
\method{getBlock}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, blockNo =
1, allBlocks=FALSE, ...)
\method{getBlock}{Phase}(this, objectiveNo = 1, blockNo = 1, ...)
\method{getBlock}{Objective}(this, blockNo = 1, ...)
}
\arguments{
  \item{this}{A \code{DiGGer}, component object from a DiGGer search.}
  \item{phaseNo}{The \code{Phase} to be queried.}
  \item{objectiveNo}{The \code{Objective} to be queried.}
  \item{blockNo}{The \code{Block} to be returned.}
  \item{allBlocks}{If \code{TRUE} a dataframe of all blocks in the
    design is returned.}
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\section{Warning}{Modification of this \code{Block} object will also
  modify the copy in its original context, \code{Objective},
  \code{Phase}, \code{DiGGer}.  A new \code{Block()} assignment to
  this object will not affect the original context.
}
\keyword{programming}
\keyword{methods}

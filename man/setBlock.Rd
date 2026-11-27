\name{setBlock}
\alias{setBlock}
\alias{setBlock.DiGGer}
\alias{setBlock.Phase}
\alias{setBlock.Objective}
\title{ Modify the parameters for a Block object. }
\description{
  Modify the number of rows and the number of columns in the template of
  a DiGGer \code{Block}.  Define the random block variance ratio or set
  to a non-positive value for fixed blocks.  The \code{Block} object
  must already exist.
}
\usage{
\method{setBlock}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, blockNo = 1,
rowsInBlock = 1, columnsInBlock = 1, blockVarianceRatio = 0.1, ...)
\method{setBlock}{Phase}(this, objectiveNo = 1, blockNo = 1,
rowsInBlock = 1, columnsInBlock = 1, blockVarianceRatio = 0.1, ...)
\method{setBlock}{Objective}(this, blockNo = 1,
rowsInBlock = 1, columnsInBlock = 1, blockVarianceRatio = 0.1, ...)
}
\arguments{
  \item{this}{ The \code{DiGGer} object to be modified. }
  \item{phaseNo}{ The Phase number of the DiGGer search to be
    modified. }
  \item{objectiveNo}{ The Objective number to be modified. }
  \item{blockNo}{ The Block number to be modified. }
  \item{rowsInBlock}{ Number of rows in the block template. }
  \item{columnsInBlock}{ Number of columns in the block template. }
  \item{blockVarianceRatio}{ The block variance ratio, positive for
    random blocks, fixed blocks otherwise. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\seealso{ \code{\link{Block}}}
\keyword{programming}
\keyword{methods}

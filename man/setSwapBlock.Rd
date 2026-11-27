\name{setSwapBlock}
\alias{setSwapBlock}
\alias{setSwapBlock.DiGGer}
\alias{setSwapBlock.Phase}
\title{ Set the template for the swap blocks in a DiGGer search
  Phase. }
\description{
  Set the template for the swap blocks in a \code{DiGGer} search
  Phase.
}
\usage{
\method{setSwapBlock}{DiGGer}(this, phaseNo = 1, rowsInSwapBlock,
columnsInSwapBlock, ...)
\method{setSwapBlock}{Phase}(this, rowsInSwapBlock,
columnsInSwapBlock, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The \code{Phase} number to be modified. }
  \item{rowsInSwapBlock}{ Number of rows in the swap block template. }
  \item{columnsInSwapBlock}{ Number of columns in the swap block
    template. }
  \item{\dots}{ Not used. }
}
\details{
  Treatment interchanges are allowed in the DiGGer search between plots
  in the same swap block having the same swap code. Swap blocks are
  determined by tiling the template from Row 1, Column 1 down and then
  across the design.  Unless initiial swap codes are supplied all
  experimental units have the same swap code.
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

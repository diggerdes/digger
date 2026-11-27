\name{setCorrelationBlock}
\alias{setCorrelationBlock}
\alias{setCorrelationBlock.DiGGer}
\alias{setCorrelationBlock.Phase}
\title{ Set the template for blocks of correlated error. }
\description{
  Set the template for blocks of correlated error in a \code{DiGGer}
  search phase.
}
\usage{
\method{setCorrelationBlock}{DiGGer}(this, phaseNo = 1, rowsInCorrelationBlock,
columnsInCorrelationBlock, ...)
\method{setCorrelationBlock}{Phase}(this, rowsInCorrelationBlock,
columnsInCorrelationBlock, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{phaseNo}{ The search phase number to be modified. }
  \item{rowsInCorrelationBlock}{ Number of rows in the template
    correlation block. }
  \item{columnsInCorrelationBlock}{ Number of columns in the template
    correlation block }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{programming}
\keyword{methods}

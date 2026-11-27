\name{addPhase}
\alias{addPhase}
\alias{addPhase.DiGGer}
\title{Add a Phase object to a DiGGer search.}
\description{
Add a \code{Phase()} object to a DiGGer search.
}
\usage{
\method{addPhase}{DiGGer}(this, newphase = Phase(), ...)
}
\arguments{
  \item{this}{The \code{DiGGer} object to be modified.}
  \item{newphase}{A DiGGer \code{Phase} object.  The default
    \code{Phase()} object must be modified by specifying swap block
    parameters, \code{rowsInSwapBlock}, \code{columnsInSwapBlock}, and
    correlation block parameters, \code{rowsInCorrelationBlock},
    \code{columnsInCorrelationBlock} which all have default values of 1.
    }
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\section{Warning }{Failure to modify the default \code{Phase()} settings
will result in errors in swap block dimensions and correlation block
dimensions.}
\seealso{\code{\link{Phase}}.}
\keyword{programming}
\keyword{methods}

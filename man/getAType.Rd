\name{getAType}
\alias{getAType}
\alias{getAType.DiGGer}
\alias{getAType.Phase}
\title{Get the A-efficiency code in a DiGGer search phase}
\description{
  Get the A-efficiency code in a DiGGer search phase.
}
\usage{
\method{getAType}{DiGGer}(this, phaseNo = 1, ...)
\method{getAType}{Phase}(this, ...)
}
\arguments{
  \item{this}{A \code{DiGGer} or \code{Phase} object.}
  \item{phaseNo}{The \code{Phase} of the \code{DiGGer} object to be queried.}
  \item{\dots}{ Not used.}
}
\value{
  A three character vector string: "A++", "Agg", "A22","A11","A1+",
  "Aa2" or "Aaa".
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

\name{getCorrelation}
\alias{getCorrelation}
\alias{getCorrelation.DiGGer}
\alias{getCorrelation.Phase}
\alias{getCorrelation.Objective}
\title{ Get a Correlation object from a DiGGer search.}
\description{
  Get a \code{Correlation} object from an objective in a DiGGer search.
}
\usage{
\method{getCorrelation}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, ...)
\method{getCorrelation}{Phase}(this, objectiveNo = 1, ...)
\method{getCorrelation}{Objective}(this, ...)
}
\arguments{
  \item{this}{ A component object from a DiGGer search.}
  \item{phaseNo}{The \code{Phase} to be accessed.}
  \item{objectiveNo}{The \code{Objective} to be accessed.}
  \item{\dots}{ Not used.}
}
\author{Neil Coombes}
\section{Warning}{Modification of this \code{Correlation} object will
  also modify the copy in its DiGGer context.  A
  new \code{Correlation()} assignment to this object will not affect the
  DiGGer \code{Objective} correlation.}
\keyword{programming}
\keyword{methods}

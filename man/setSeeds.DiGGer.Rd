\name{setSeeds}
\alias{setSeeds}
\alias{setSeeds.DiGGer}
\title{ Set the Random Number Generator Seeds for a DiGGer search. }
\description{
  Set the Random Number Generator (RNG) seeds for a DiGGer Search.  The
  two seeds initialise the RNG.
}
\usage{
\method{setSeeds}{DiGGer}(this, s1 = -1, s2 = -1, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{s1}{ An integer in [0,31328]. }
  \item{s2}{ An integer in [0,30081]. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

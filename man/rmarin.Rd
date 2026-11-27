\name{rmarin}
\alias{rmarin}
\title{ Initialise the random number generator. }
\description{
  The random number generator is initialised using two seed numbers,
  \code{ij} and \code{kl}.
}
\usage{
rmarin(ij, kl)
}
\arguments{
  \item{ij}{ An integer in [0,31328]. }
  \item{kl}{ An integer in [0,30081]. }
}
\value{
  \code{rmarin} produces a list of values which represents the current
  state of the random number generator.
}
\author{Neil Coombes}

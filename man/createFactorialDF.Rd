\name{createFactorialDF}
\alias{createFactorialDF}
\title{Create a factorial treatment data frame.}
\description{
Create a factorial treatment data frame with factor levels and
replication levels.
}
\usage{
createFactorialDF(nlevelsVector = NULL, treatName = NULL, treatRepPerRep
= NULL)
}
\arguments{
  \item{nlevelsVector}{A vector of the number of levels in each factor.}
  \item{treatName}{A list of named vectors.  Each vector may contain
    labels associated with the levels of each factor.}
  \item{treatRepPerRep}{Repeats per replicate of each factor
    combination.  If
    not given each treatment combination has a repeats value of 1.}
}
\details{
  Creates a treatment data frame with numeric levels and factor labels
  for factors with replication levels per replicate.
}
\author{Neil Coombes}
\keyword{programming}
\keyword{utilities}

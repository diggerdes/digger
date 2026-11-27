\name{indi}
\alias{indi}
\title{ Form an indicator matrix. }
\description{
  Form the indicator matrix of the supplied argument in vec order.  The
  matrix will have \code{maxt} columns if supplied.
}
\usage{
indi(vec1, maxt = NA)
}
\arguments{
  \item{vec1}{ A matrix or vector of integers. }
  \item{maxt}{ The number of columns in the answer. }
}
\value{
  \code{indi(x)} produces a zeroed matrix with \code{length(x)} rows and
  1 in position \code{i,x[i]}.
}
\author{Neil Coombes}
\keyword{array}

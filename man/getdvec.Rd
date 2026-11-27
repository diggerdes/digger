\name{getdvec}
\alias{getdvec}
\title{ Create vector arguments for calls to digger.dll. }
\description{
  Create vector arguments for calls to \code{digger.dll}
}
\usage{
getdvec(s1)
}
\arguments{
  \item{s1}{ A \code{DiGGer} search object }
}
\value{
  \item{ivecin }{Integer vector of paramaters for \code{digger.dll}.}
  \item{dvecin }{Double precision vector of parameters for
    \code{digger.dll}.}
  \item{iphase}{Integer vector of phase break indices of \code{ivecin}.}
  \item{dphase}{Integer vector of phase break indices of \code{dvecin}.}
}
\author{Neil Coombes }
\keyword{programming}
\keyword{utilities}
\keyword{internal}

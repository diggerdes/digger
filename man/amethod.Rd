\name{amethod}
\alias{amethod}
\title{Get an integer code for an A-value type.}
\description{
Internal function used by the \code{run} method for DiGGer. Not a user
function. 
}
\usage{
amethod(atype)
}
\arguments{
  \item{atype}{A code "A++", "Agg", "A22", "A11", "A1+", "Aa2" or "Aaa"
    to be converted to an integer.}
}
\value{
  An integer [0:7].
}
\author{Neil Coombes}
\keyword{programming}
\keyword{internal}

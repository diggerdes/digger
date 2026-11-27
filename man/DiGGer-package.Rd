\name{DiGGer-package}
\alias{DiGGer-package}
\docType{package}
\title{
DiGGer experimental design generator.
}
\description{
DiGGer generates A-efficient experimental designs under specified
correlation and/or blocking.
}
\details{
\tabular{ll}{
Package: \tab DiGGer\cr
Type: \tab Package\cr
Version: \tab 1.0.5\cr
Date: \tab 2020-04-25\cr
License: \tab MIT\cr
}
The \code{DiGGer} function creates a \code{DiGGer} search object which
may be modified before being run using the \code{run} method.
}
\author{
Neil Coombes

Maintainer: Neil Coombes <diggerdes@yahoo.com.au>
}
\references{
  Coombes, N.E. (2002) The Reactive Tabu Search for Efficient Correlated
  Experimental Designs.  PhD Thesis, Liverpool John Moores University.
}
\keyword{ package }
\keyword{ design }
\examples{
#
# Example of search set up for 21 treatments
# arranged in 21 rows by 3 columns
# with replicates 21 rows by 1 column
d21 <- corDiGGer(21, 21,3, 21,1)
#dmatrix <- getDesign(d21)
#dframe <- d21$dlist
}

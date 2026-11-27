\name{getidsgn}
\alias{getidsgn}
\title{ Generate an initial design for a DiGGer search.}
\description{
  Generate an initial design for a \code{DiGGer} search.
}
\usage{
getidsgn(ntrt, trep = NULL, nrbd, ncbd, nrbr, ncbr)
}
\arguments{
  \item{ntrt}{ Number of distinct treatments in the design. }
  \item{trep}{ Vector of treatment replications for each treatment in a
    design replicate. }
  \item{nrbd}{ Number of rows in the design. }
  \item{ncbd}{ Number of columns in the design. }
  \item{nrbr}{ Number of rows in each replicate. }
  \item{ncbr}{ Number of columns in each replicate. }
}
\value{
  A matrix of design numbers matching the layout and replication levels
  specified. 
}
\author{Neil Coombes}
\keyword{programming}
\keyword{design}
\keyword{utilities}


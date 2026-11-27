\name{Phase}
\alias{Phase}
\title{ DiGGer Phase object constructor function. }
\description{
  Create a \code{Phase} object component of a DiGGer search.
}
\usage{
Phase(rowsInSwapBlock = 1, columnsInSwapBlock = 1,
rowsInCorrelationBlock = 1, columnsInCorrelationBlock = 1, aType =
"A++", targetAValue = 0, maxInterchanges = 1e+05, searchIntensity = 100,
numberOfObjectives = 1, objectives = list(Objective()))
}
\arguments{
  \item{rowsInSwapBlock}{Number of rows in the Swap Block template.}
  \item{columnsInSwapBlock}{Number of columns in the Swap Block
    template.}
  \item{rowsInCorrelationBlock}{Number of rows in the blocks of
    correlated error.}
  \item{columnsInCorrelationBlock}{Number of columns in the blocks of
    correlated error.}
  \item{aType}{The A-measure code, "A++", "Agg", "A22", "A11", "A1+",
    "Aa2" or "Aaa".}
  \item{targetAValue}{A-measure stopping rule for this \code{Phase}.}
  \item{maxInterchanges}{Maximum number of treatment interchanges
    stopping rule for this \code{Phase}.}
  \item{searchIntensity}{Percentage of interchanges to be considered for
    non-improving treatment interchange.}
  \item{numberOfObjectives}{Number of objectives in this search
    \code{Phase}.}
  \item{objectives}{List of DiGGer \code{Objective()} objects to be
    optimised.}
}
\details{
  A DiGGer search \code{Phase} is the framework for a call to the DiGGer
  search program.  The \code{Phase} object is a component of a
  \code{DiGGer} object.  When the \code{DiGGer} search is run each
  \code{Phase} optimises the current design subject to the A-measure
  \code{aType} measured on the \code{Objective}s specified.  A DiGGer
  search may have more than one \code{Phase}.  After a search
  \code{Phase} the optimised design is carried forward to the next
  \code{Phase} of the search.

  In this way a DiGGer search involves progressive refinement of a
  design.

  Swap block dimensions should be adjusted at the start of each search
  \code{Phase} so that objectives already optimised are not
  compromised.  This will mean that swap blocks should not be bigger
  than the smallest block in a completed search \code{Phase}.

  The blocks of correlated error defined by
  \code{rowsInCorrelationBlock} and \code{columnsInCorrelationBlock}
  must tile evenly over the design dimensions.
}
\value{
  \item{.nrbs}{Number of rows in the Swap Block template.}
  \item{.ncbs}{Number of columns in the Swap Block template.}
  \item{.nrbv}{Number of rows in the blocks of correlated error.}
  \item{.ncbv}{Number of columns in the blocks of correlated error.}
  \item{.atype}{A-measure code.}
  \item{.targa}{Target A-measure.}
  \item{.maxint}{Maximum interchanges to test.}
  \item{.srchint}{Search intensity.}
  \item{.nobj}{Number of objectives.}
  \item{.objve}{List of DiGGer \code{Objective}s.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

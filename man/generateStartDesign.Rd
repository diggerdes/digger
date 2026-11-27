\name{generateInitialDesign}
\alias{generateInitialDesign}
\title{
  Function to generate an initial design matrix.
}
\description{
\code{generateInitialDesign} produces a matrix of treament numbers which
satisfy the given design layout dimensions and treatment replication
specifications. 
}
\usage{
generateInitialDesign(numberOfTreatments, rowsInDesign, columnsInDesign,
rowsInReplicate = NULL, columnsInReplicate = NULL,
treatRepPerRep = NULL, rngSeeds = NULL, rngState = NULL)
}
\arguments{
  \item{numberOfTreatments}{The number of treatments in the design.}
  \item{rowsInDesign}{The number of rows in the design.}
  \item{columnsInDesign}{The number of columns in the design.}
  \item{rowsInReplicate}{The number or rows in the template replicate
    block.}
  \item{columnsInReplicate}{The number of columns in the template
    replicate block.}
  \item{treatRepPerRep}{Vector of replication levels for
    each treatment within each replicate template block.}
  \item{rngSeeds}{Seeds c(s1,s2) to control the DiGGer search. s1
    must be in the range [0,31328], s2 must be in the range
    [0,30081].}
  \item{rngState}{Current state of the random number generator.}
}
\details{
\code{generateInitialDesign} creates a matrix of randomised treatment
numbers matching design and replicate layout using the treatment
replications per replicate.  If \code{rngState} is not given the random
number generator will be initialised using \code{rngSeeds} if given or
using generated seeds.
}
\value{
 A list of lenght two. \code{$initialDesign} is a randomised matrix of
 treatment numbers. \code{$rngState} is the current state of the random
 number generator.
}
\references{
  Coombes, N.E. (2002) The Reactive Tabu Search for Efficient Correlated
  Experimental Designs.  PhD Thesis, Liverpool John Moores University.
}
\author{Neil Coombes}
\examples{
# Example generates a randomised replicated design
# with replicates 8 rows by 1 column in a design of
# 8 rows by 3 columns.
dmat <- generateInitialDesign(8, 8, 3, 8, 1)
}
\keyword{programming}
\keyword{methods}
\keyword{design}

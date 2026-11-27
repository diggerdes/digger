\name{DiGGer}
\alias{DiGGer}
\title{Constructor function for a DiGGer design.}
\description{
\code{DiGGer} initialises a DiGGer object which may be modified to
create a search for producing efficient experimental designs.
}
\usage{
DiGGer(numberOfTreatments = 18, rowsInDesign = 18, columnsInDesign = 3,
rowsInReplicate = NULL, columnsInReplicate = NULL,
treatName = NULL, treatNumber = NULL,
treatRepPerRep = NULL, treatGroup = NULL,
treatType = "FIXED", treatVarianceRatio = -1, initialDesign = NULL,
initialSwap = NULL, rngSeeds = NULL, rngState = NULL)
}
\arguments{
  \item{numberOfTreatments}{The number of treatments in the design.}
  \item{rowsInDesign}{The number of rows in the design.}
  \item{columnsInDesign}{The number of columns in the design.}
  \item{rowsInReplicate}{The number or rows in the template replicate
    block.}
  \item{columnsInReplicate}{The number of columns in the template
    replicate block.}
  \item{treatName}{Vector of treatment names to be associated with
    the design numbers.}
  \item{treatNumber}{Vector of treatment numbers to be associated
    with the design numbers.}
  \item{treatRepPerRep}{Vector of replication levels for
    each treatment within each replicate template block.}
  \item{treatGroup}{Vector of group codes (up to 200 distinct
    values) associated with treatments.  Group codes may be used to
    modify the A-efficiency measure in the optimisation.}
  \item{treatType}{By default treatments are of "FIXED"
    type. Treatments of "RANDOM" type require a
    \code{treatVarianceRatio}.}
  \item{treatVarianceRatio}{A positive value is required for
    "RANDOM" treatment types, otherwise treatments are "FIXED".}
  \item{initialDesign}{A matrix \code{rowsInDesign} by
    \code{columnsInDesign} giving design numbers in the initial design.}
  \item{initialSwap}{A matrix \code{rowsInDesign} by
    \code{columnsInDesign} of swap codes.  Only plots with the same swap
    code may have treatment interchanges during the DiGGer search.}
  \item{rngSeeds}{Seeds c(s1,s2) to control the DiGGer search. s1
    must be in the range [0,31328], s2 must be in the range
    [0,30081].}
  \item{rngState}{Current state of the random number generator.}
}
\details{
\code{DiGGer} constructs a framework for a DiGGer search for efficient
experimental designs.  The random number generator is initialised.
Treatment information is used to create a treatment data frame.

\code{DiGGer} establishes an \code{initialDesign}
and an \code{initialSwap} matrix.
If no \code{initialDesign} is supplied the parameters,
\code{numberOfTreatments}, \code{rowsInDesign}, \code{columnsInDesign},
\code{rowsInReplicate}, \code{columnsInReplicate} and
\code{treatRepPerRep}, are used to generate an initial
design.  If no \code{initialSwap} matrix is supplied a matrix of 1s is
set up to allow all treatment plot interchanges within a replicate.

Wrapper functions are applied to the \code{DiGGer} object to create
searches for common design types.  Alternatively constructor functions
\code{Block}, \code{Correlation}, \code{Objective} and \code{Phase} may
be used to modify the search framework to create a set of search
instructions.
}
\value{
 A \code{DiGGer} search object for a null search.
  \item{idsgn}{An initial design matrix of design numbers.}
  \item{iswap}{An initial matrix of swap codes.  Swaps are possible
    between units with the same swap code.}
  \item{treatment}{A treatment data frame with columns \code{ID},
    \code{ENTRY}, \code{Repeats} and \code{Group}.}
  \item{ddphase}{An empty list to be populated with search
    instructions.}
}
\author{Neil Coombes}
\examples{
# Example of initialisation for 21 treatments
# arranged in 21 rows by 3 columns
# with replicates 21 rows by 1 column
d21 <- DiGGer(21, 21,3, 21,1)
}
\keyword{programming}
\keyword{methods}
\keyword{design}

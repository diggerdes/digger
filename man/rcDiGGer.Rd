\name{rcDiGGer}
\alias{rcDiGGer}
\title{
  Function to search for a row-column design using DiGGer.
}
\description{
\code{rcDiGGer} modifies a DiGGer object to search for a row-column
design.
}
\usage{
rcDiGGer(numberOfTreatments, rowsInDesign, columnsInDesign,
rowsInReplicate = NULL, columnsInReplicate = NULL,
twoPhase = TRUE, nested = TRUE, fixedBlocks = FALSE,
blockGammas = list(rGamma = 1, cGamma =1), aType = NULL,
targetAValue = 0, maxInterchanges = 1e+05,
searchIntensity = c(0,100), runSearch = TRUE,
rngSeeds = NULL, rngState = NULL, treatName = NULL,
treatNumber = NULL, treatRepPerRep = NULL, treatGroup = NULL,
initialDesign = NULL, initialSwap = NULL)
}
\arguments{
  \item{numberOfTreatments}{The number of treatments in the design.}
  \item{rowsInDesign}{The number of rows in the design.}
  \item{columnsInDesign}{The number of columns in the design.}
  \item{rowsInReplicate}{The number or rows in the template replicate
    block.}
  \item{columnsInReplicate}{The number of columns in the template
    replicate block.}
  \item{twoPhase}{If \code{TRUE} the bigger block is optimised in the
    first phase of the search and the smaller in the second phase.  The
    order of the optimisation can be specified as \code{"rowThenCol"} or
    \code{"colThenRow"}.  If \code{FALSE} both blocks are optimised in
    one search phase.}
  \item{nested}{If \code{TRUE} blocks do not extend past replicates.  If
    a pair of numbers given, the first is the number of rows in a
    column-block, the second is the number of columns in a row-block.
    If nested is \code{FALSE}, row and column blocks extend across the
    whole design.}
  \item{fixedBlocks}{Logical value whether blocks are treated as fixed.}
  \item{blockGammas}{Variance component assigned to random row blocks,
    \code{rgamma} and random column blocks, \code{cgamma}.}
  \item{aType}{A \code{DiGGer} A-measure type: "A++", "Agg", "A22",
    "A11", "A1+", "Aa2" or "Aaa".  The default is "A++" for equally
    replicated treatments, "Agg" for unequal replication.}
  \item{targetAValue}{The search stops in each search phase when the A
    value is below this value.}
  \item{maxInterchanges}{number of treatment interchanges to test in
    each search phase.  If \code{twoPhase = TRUE} two numbers may be
    given.}
  \item{searchIntensity}{Percentage of possible interchanges to consider
    for non-improving interchanges. Two figures may be given for two
    phase searches.}
  \item{runSearch}{Logical value, whether to run the search immediately.}
  \item{rngSeeds}{Seeds c(s1,s2) to control the DiGGer search. s1
    must be in the range [0,31328], s2 must be in the range
    [0,30081].}
  \item{rngState}{Current state of the random number generator.}
  \item{treatName}{Vector of treatment names to be associated with
    the design numbers.}
  \item{treatNumber}{Vector of treatment numbers to be associated
    with the design numbers.}
  \item{treatRepPerRep}{Vector of replication levels for
    each treatment within each replicate template block.}
  \item{treatGroup}{Vector of group codes (up to 200 distinct
    values) associated with treatments.  Group codes may be used to
    modify the A-efficiency measure in the optimisation.}
  \item{initialDesign}{A matrix \code{rowsInDesign} by
    \code{columnsInDesign} giving design numbers in the initial design.}
  \item{initialSwap}{A dimension pair or a matrix \code{rowsInDesign} by
    \code{columnsInDesign} of swap codes.  Only plots with the same swap
    code may have treatment interchanges during the DiGGer search.}
}
\details{
\code{rcDiGGer} constructs a framework for a DiGGer row-column design
search.  Row-column searches may be run in two phases, optimising rows
then columns or columns then rows, or in a single phase.  Blocks may be
considered to be nested within sections of the design.  Blocks are
treated as random by default.  The search may fail with fixed blocks if
the blocks become disjointed.  When \code{runSearch = TRUE} the search
is run when \code{rcDiGGer} is called otherwise the \code{run} function
may be called to run the search.

If there is more than one \code{treatGroup} code the search may
optimise comparisons between treatments in different treatment groups,
\code{aType="Agg"}.  If \code{aType=NULL} the default code for equally
replicated treatments is \code{"A++"} and for unequal replication it is
\code{"Agg"}.
}
\value{
 A \code{DiGGer} search object.
  \item{ddphase}{A list with an element for each phase of the search.
    An element is populated with
    \code{seeds}, \code{design}, \code{aMeasures} and
    \code{lastImprovement} as each search phase is
    completed. }
  \item{dlist}{A dataframe of the design after a search has been
    \code{run()}. }
}
\references{
  Coombes, N.E. (2002) The Reactive Tabu Search for Efficient Correlated
  Experimental Designs.  PhD Thesis, Liverpool John Moores University.
}
\author{Neil Coombes}
\examples{
# Example of search run for 12 treatments
# in 3 3-row by 4-column replicates
# and default nested rows and columns
rc12 <- rcDiGGer(12, 3,12, 3,4)
}
\keyword{programming}
\keyword{methods}
\keyword{design}

\name{corDiGGer}
\alias{corDiGGer}
\title{
  Function for a spatially adjusted incomplete block DiGGer design
  search.
}
\description{
\code{corDiGGer} modifies a DiGGer object by optionally adding blocking
search phases before a final spatial, row-column search phase.
}
\usage{
corDiGGer(numberOfTreatments, rowsInDesign, columnsInDesign,
rowsInReplicate = NULL, columnsInReplicate = NULL,
blockSequence = NULL, independentBlocks = NULL,
maxInterchanges = 1e+05, searchIntensity = 100,
aType = NULL, targetAValue = 0, runSearch = TRUE,
rngSeeds = NULL, rngState = NULL, treatName = NULL,
treatNumber = NULL, treatRepPerRep = NULL, treatGroup = NULL,
spatial = TRUE, rowColumn = TRUE, nuggetVar = 0.1,
initialDesign = NULL, initialSwap = NULL, treatType = "FIXED",
treatVarianceRatio = -1)
}
\arguments{
  \item{numberOfTreatments}{The number of treatments in the design.}
  \item{rowsInDesign}{The number of rows in the design.}
  \item{columnsInDesign}{The number of columns in the design.}
  \item{rowsInReplicate}{The number or rows in the template replicate
    block.}
  \item{columnsInReplicate}{The number of columns in the template
    replicate block.}
  \item{blockSequence}{Text 'default' or a list of dimension pairs of
    nested blocks to be optimised in sequence.}
  \item{independentBlocks}{Size of blocks of correlated plots which must
    tile evenly within the design.}
  \item{maxInterchanges}{Number of treatment interchanges to test in
    each search phase.}
  \item{searchIntensity}{Percentage of possible interchanges to consider
    for non-improving interchanges.}
  \item{aType}{A \code{DiGGer} A-measure type: "A++", "Agg", "A22",
    "A11", "A1+", "Aa2" or "Aaa".}
  \item{targetAValue}{The search stops in each search phase when the A
    value is below this value.}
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
  \item{spatial}{If TRUE separable AR processes between rows and between
    columns are specified in the final DiGGer search phase.}
  \item{rowColumn}{If TRUE random rows, random columns and random error
    are specified in the final DiGGer search phase.}
  \item{nuggetVar}{Additional plot variance component.}
  \item{initialDesign}{A matrix \code{rowsInDesign} by
    \code{columnsInDesign} giving design numbers in the initial design.}
  \item{initialSwap}{A dimension pair or a matrix \code{rowsInDesign} by
    \code{columnsInDesign} of swap codes.  Only plots with the same swap
    code may have treatment interchanges during the DiGGer search.}
  \item{treatType}{By default treatments are of "FIXED"
    type. Treatments of "RANDOM" type require a
    \code{TreatmentVarianceRatio}.}
  \item{treatVarianceRatio}{A positive value is required for
    "RANDOM" treatment types, otherwise treatments are "FIXED".}
}
\details{
\code{corDiGGer} constructs a framework for a DiGGer search for efficient
experimental designs.
A DiGGer search is conducted in a number of
search phases.  Treatments are interchanged between experimental units
to improve an efficiency measure on the design.  Initial phases set up
coarse blocking structures in the
absence of correlation.  The efficient design found in a search phase is
carried forward to the next search phase for refinement.  The final
search phase may adjust the location of treatments within blocks in the
presence of correlation.

Initialisation of a DiGGer design establishes an \code{initialDesign}
and an \code{initialSwap} matrix.
If no \code{initialDesign} is supplied the parameters,
\code{numberOfTreatments}, \code{rowsInDesign}, \code{columnsInDesign},
\code{rowsInReplicate}, \code{columnsInDesign} and
\code{treatRepPerRep}, are used to generate an initial
design.  If no \code{initialSwap} matrix is supplied a matrix of 1s is
set up to allow all treatment plot interchanges within a replicate.

The \code{blockSequence} code is actioned first.  If
\code{blockSequence='default'}
and replicates are not in a two-dimensional array the default action is
to divide each design dimension into nearly equal blocks.
Alternatively, if a list of dimension pairs \code{c(r,c)} is supplied
each pair sets up a DiGGer search with up to three block templates:
\code{r} by \code{columnsInDesign}, \code{rowsInDesign} by \code{c} and
the intersection \code{r} by \code{c}.  The \code{objectiveWeight} or
the \code{blockVarianceRatio} generated is used to control the dominance
of the intersection blocks in the efficiency calculation of the search.
Subsequent elements in the list are used in the same way with the
possible swaps adjusted to respect the blocking that has already been
actioned.

The final search phase will optimise the spatial positioning of
treatments if \code{spatial=TRUE} and will optimise random row, column
and error blocks if \code{rowColumn=TRUE}.  The \code{independentBlocks}
setting will determine the limits of the extent of correlation and
blocks in the search.  Independent blocks must tile evenly across the
design with no missing values allowed.

If there is more than one \code{treatGroup} code the search may
optimise comparisons between treatments in different treatment groups,
\code{aType="Agg"}.  If \code{aType=NULL} the default code for equally
replicated treatments is \code{"A++"} and for unequal replication it is
\code{"Agg"}.

At this stage the framework for a DiGGer search has been created.  If
\code{runSearch=TRUE} the search is run immediately.  Otherwise the
search may be modified using \code{set}, \code{add} and \code{delete}
methods associated with the search parameters and the \code{run}
function then used to run the search.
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
# Example of search run for 21 treatments
# arranged in 21 rows by 3 columns
# with replicates 21 rows by 1 column
d21 <- corDiGGer(21, 21,3, 21,1)
}
\keyword{programming}
\keyword{methods}
\keyword{design}

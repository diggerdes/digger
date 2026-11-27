\name{r2dDiGGer}
\alias{r2dDiGGer}
\title{
  Function for strict two dimensional replicates  from a DiGGer design
  search.
}
\description{
\code{r2dDiGGer} attempts to form replicates in two directions in a
DiGGer search.  Replicates in the second direction may not be
rectangular.
}
\usage{
r2dDiGGer(numberOfTreatments, rowsInDesign, columnsInDesign,
rowsInReplicate = NULL, columnsInReplicate = NULL,
maxInterchanges = 1e+05, searchIntensity = 100,
aType = NULL, runSearch = TRUE, rngSeeds = NULL,
treatName = NULL, treatNumber = NULL, treatRepPerRep = NULL,
treatGroup = NULL, spatial = TRUE, rowColumn = TRUE)
}
\arguments{
  \item{numberOfTreatments}{The number of treatments in the design.}
  \item{rowsInDesign}{The number of rows in the design.}
  \item{columnsInDesign}{The number of columns in the design.}
  \item{rowsInReplicate}{The number or rows in the template replicate
    block.}
  \item{columnsInReplicate}{The number of columns in the template
    replicate block.}
  \item{maxInterchanges}{Number of treatment interchanges to test in
    each search phase.}
  \item{searchIntensity}{Percentage of possible interchanges to consider
    for non-improving interchanges.}
  \item{aType}{A \code{DiGGer} A-measure type: "A++", "Agg", "A22",
    "A11", "A1+", "Aa2" or "Aaa".}
  \item{runSearch}{Logical value, whether to run the search immediately.}
  \item{rngSeeds}{Seeds c(s1,s2) to control the DiGGer search. s1
    must be in the range [0,31328], s2 must be in the range
    [0,30081].}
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
}
\details{
\code{r2dDiGGer} attempts to create a design that is strictly replicated
in two directions.  The second set of replicates may not be
rectangular.  Treatments are arranged within the sub-blocks to optimise
the design with respect to the \code{spatial} and \code{rowColumn}
parameters specified.

Note that two replicate designs will not be replicated in two directions
as sub-blocks are disconnected in this case.

If there is more than one \code{treatGroup} code the search may
optimise comparisons between treatments in different treatment groups,
\code{aType="Agg"}.  If \code{aType=NULL} the default code for equally
replicated treatments is \code{"A++"} and for unequal replication it is
\code{"Agg"}.

The search to replicate in two directions is run immediately, the final
row-column and /or spatial search is run immediately if
\code{runSearch=TRUE}.  Otherwise the final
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
# Example of search run for 20 treatments
# arranged in 20 rows by 3 columns
# with replicates 20 rows by 1 column
d20 <- r2dDiGGer(20, 20,3, 20,1)
}
\keyword{design}

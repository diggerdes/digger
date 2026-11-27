\name{facDiGGer}
\Rdversion{1.1}
\alias{facDiGGer}
\title{Function to generate a DiGGer search for a factorial design}
\description{
  Generate a DiGGer search for designs with factorial treatments.
}
\usage{
facDiGGer(factorNames = NULL, rowsInDesign = NULL, columnsInDesign =
NULL, rowsInReplicate = NULL, columnsInReplicate = NULL, mainPlotSizes =
NULL, treatDataFrame = NULL, treatRepColumn = "Repeats",
blockSequence = NULL, objectiveWeight = c(0.8, 0.2), searchIntensity =
100, chequerboard = FALSE, spatial = TRUE, rowColumn = TRUE,
designLayoutTemplate = NULL, maxInterchanges = 100000, rngSeeds =
NULL, rngState = NULL)
}
\arguments{
  \item{factorNames}{Text vector of factor names.}
  \item{rowsInDesign}{Number of rows in the design.}
  \item{columnsInDesign}{Number of columns in the design.}
  \item{rowsInReplicate}{Number or rows in each replicate block.}
  \item{columnsInReplicate}{Number of columns in each replicate block.}
  \item{mainPlotSizes}{A list of dimension pairs indicating main plot
    sizes.  Randomised factorial designs have main plot sizes of
    \code{c(1,1)} whereas split plot designs have the dimensions of the
    main plots.}
  \item{treatDataFrame}{Data frame with treatment factors and
    repeats per replicate.}
  \item{treatRepColumn}{Text name of the column in the
    \code{treatDataFrame} with treatment repeats information.}
  \item{blockSequence}{List of dimension pairs of blocks to be optimised
    in sequence.}
  \item{objectiveWeight}{Relative weights for multiple objectives --
    limited use.}
  \item{searchIntensity}{Percentage of possible interchanges to consider
    for non-improving interchanges -- limited use.}
  \item{chequerboard}{Used with 2 level factors.  If \code{FALSE} the
    \code{spatial} setting is not used with this factor, otherwise
    spatial correlation will favour a chequerboard arrangement of the
    factor levels.}
  \item{spatial}{If \code{TRUE} separable AR processes between rows and
    between columns are specified in the final DiGGer search phase for
    each factor.}
  \item{rowColumn}{If \code{TRUE} random rows, random columns and random
    error
    are specified in the final DiGGer search phase for each factor.}
  \item{designLayoutTemplate}{An optional matrix showing replicate
    numbers with missing plots coded as 0.}
  \item{maxInterchanges}{Maximum number of interchanges used in each
    search phase.}
  \item{rngSeeds}{Seeds c(s1,s2) to control the DiGGer search. s1
    must be in the range [0,31328], s2 must be in the range
    [0,30081].}
  \item{rngState}{Current state of the random number generator.}
}
\details{
  \code{facDiGGer} is a one factor at a time search which optimises the
  first factor across the whole design before considering each
  subsequent factor in order.  As each factor is added to the design the
  number of treatments in the design is increased and the levels of the
  latest factor added are used as a group code.  The last factor added
  may have limited randomisation.

  Split-plot designs are created by creating main plots and expanding
  them to the appropriate size before adding subsequent factors.

  The \code{createFactorialDF} function is provided to help create
  factorial treatment data frames.
}
\value{
  A \code{DiGGer} object with the sequentially optimised design.
}
\references{
  Coombes, N.E. (2002) The Reactive Tabu Search for Efficient Correlated
  Experimental Designs.  PhD Thesis, Liverpool John Moores University.
}
\author{
  Neil Coombes
}
\examples{
# 3x3x3 factorial
# blocked to give replicates in two directions
DF27 <- createFactorialDF(c(3,3,3))
test27 <- facDiGGer(c("F1","F2","F3"),
                    27,3, 27,1, treatDataFrame = DF27,
                    rngSeeds = c(2468, 1357),
                    blockSequence = list(c(9,1)))
}
\keyword{design}

\name{subOpt}
\Rdversion{1.1}
\alias{subOpt}
\title{Function to optimise sub-blocks of a large p-rep design}
\description{
  Takes the \code{DiGGer} search object produced from \code{prDiGGer}
  and independently optimises sub-blocks of the full design.
}
\usage{
subOpt(dobj, rowsInSubBlock, columnsInSubBlock)
}
\arguments{
  \item{dobj}{Output of first run of \code{prDiGGer}.}
  \item{rowsInSubBlock}{Number of rows in each sub-block.}
  \item{columnsInSubBlock}{Number of columns in each sub-block.}
}
\details{
  \code{subOpt} is a workaround for designs that are too big for a
  standard \code{prDiGGer} call. After the initial call to
  \code{prDiGGer} the block optimised design is split into sub-blocks
  which are independently optimised for thr standard ROW, COLUMN and
  SPATIAL objective.  The sub-blocks must tile evenly within the full
  design.
}
\value{
  A list \code{dlist} and \code{dmat}. \code{dlist} is a fieldbook
  listing of the full design.  \code{dmat} is the design in matrix
  form.
}
\author{
  Neil Coombes
}
\examples{
# design for 1598 entries [88x24] with block sequence
# [44x24], [22x6] and [22x1].
# The first 1585 treatments are of interest - Group 1
# Sub-blocks [22x6] will be independently optimised.
#pr1598 <- prDiGGer(numberOfTreatments=1598,
#                    rowsInDesign=88,
#                    columnsInDesign=24,
#                    treatRepPerRep=rep(c(1,2,4,6,8),c(1150,435,1,4,8)),
#                    treatGroup=rep(c(1,1,2,2,2),c(1150,435,1,4,8)),
#                    blockSequence=list(c(44,24),c(22,6),c(22,1)),
#                    maxInt = 10000, runSearch = FALSE)
# pr1598 is block optimised for replicated treatments
# now optimise [22x6] blocks for Row, Column and Spatial
#pr1598 <- subOpt(pr1598, 22, 6)
#desPlot(pr1598$dmat, 1591:1598, col=2, new=TRUE, label=FALSE)
#desPlot(pr1598$dmat, 1587:1590, col=3, new=FALSE, label=FALSE)
#desPlot(pr1598$dmat, 1586, col=5, new=FALSE, label=FALSE)
#desPlot(pr1598$dmat, 1151:1585, col=6, new=FALSE, label=FALSE)
}
\keyword{design}

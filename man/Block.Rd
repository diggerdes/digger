\name{Block}
\alias{Block}
\title{DiGGer Block object constructor.}
\description{
Create a \code{Block} object component of a DiGGer objective.
}
\usage{
Block(rowsInBlock = 1, columnsInBlock = 1, blockVarianceRatio = 0.1)
}
\arguments{
  \item{rowsInBlock}{Number of rows in the template block for this
    \code{Block} object.} 
  \item{columnsInBlock}{Number of columns in the template block for this
    \code{Block} object.} 
  \item{blockVarianceRatio}{Variance component ratio for this block.  A
    random block has a positive component otherwise the block is a fixed
    block.} 
}
\details{
  Blocks, fixed or random, are component objects in a DiGGer search
  \code{Objective}.  Blocks tile down and across from Row 1 and Column 1
  of a matrix representation of the design.  The final block in a column
  or row may be truncated to conform to the shape of the design.  The
  default \code{Block()} will add a "nugget" variance component when
  added to a DiGGer \code{Objective}.   
}
\value{
  \item{.nrpb}{Number of rows in the template block.}
  \item{.ncpb}{Number of columns in the template block.}
  \item{.gamma}{The variance component ratio associated with the
    blocking factor.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

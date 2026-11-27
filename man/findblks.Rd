\name{findblks}
\alias{findblks}
\title{Generate block codes.}
\description{
\code{findblks} uses the design dimensions and the block dimensions to
generate a block code for each experimental unit in a design.
}
\usage{
findblks(nrbd, ncbd, nrpb, ncpb)
}
\arguments{
  \item{nrbd}{Number of rows in the design.}
  \item{ncbd}{Number of columns in the design.}
  \item{nrpb}{Number of rows in the template block.}
  \item{ncpb}{Number of columns in the template block.}
}
\details{
Blocks are tiled from row 1, column 1 down and across the design with
blocks numbered in vec order.  The final block in a row or column may
contain fewer units.
}
\value{
  A matrix of block identifying numbers.
}
\author{Neil Coombes}
\keyword{array}

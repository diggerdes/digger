\name{desTab}
\alias{desTab}
\title{Tabulate replication levels of treatments in blocks.}
\description{
Tabulate replication levels of treatments or index factor
within each block of a design.
}
\usage{
desTab(designMat, rowsInBlock, columnsInBlock, groupCode=NULL)
}
\arguments{
  \item{designMat}{A matrix representation of a design.}
  \item{rowsInBlock}{Number of rows in the block template.}
  \item{columnsInBlock}{Number of columns in the block template.}
  \item{groupCode}{An index of codes associated with the design numbers
    to be tabulated.}
}
\details{
  Table of frequencies of treatments or index codes within each block.
}
\author{Neil Coombes}
\keyword{programming}
\keyword{utilities}

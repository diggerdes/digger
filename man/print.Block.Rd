\name{print.Block}
\alias{print.Block}
\title{Print a Block object.}
\description{
  Print a \code{Block} object.
}
\usage{
\method{print}{Block}(this, blockid = "", type = "description", rowsInDesign =
NULL, columnsInDesign = NULL, ...)
}
\arguments{
  \item{this}{A DiGGer \code{Bock} object.}
  \item{blockid}{A block number to be printed.}
  \item{type}{Print a \code{type="description"} of the \code{Block}
    object or \code{type="list"} produce a listing of block number for
    each unit in the design.}
  \item{rowsInDesign}{Number of rows in the design, needed for
    \code{type="list"}.}
  \item{columnsInDesign}{Number of columns in the design, needed for
    \code{type="list"}.}
  \item{\dots}{Not used.}
}
\details{
  Prints a description of the \code{Block} object to the terminal screen
  when \code{type="description"}.  Creates a column vector of block
  numbers when \code{type="list"} and \code{rowsInDesign} and
  \code{columnsInDesign} are supplied.
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

\name{run}
\alias{run}
\alias{run.DiGGer}
\title{ Run a DiGGer search. }
\description{
  Run a \code{DiGGer} search to optimise a design subject to specified
  correlation, blocking and A-measure type.
}
\usage{
\method{run}{DiGGer}(this, newStart = FALSE, newPath = FALSE, err =
errcodes, continue=FALSE, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{newStart}{ If \code{newStart} is \code{TRUE} create a new
    starting design else use the current starting design. }
  \item{newPath}{ If \code{newPath} is \code{TRUE} the random number
    generator is re-initialised.}
  \item{err}{ Data file of error codes. }
  \item{continue}{ If \code{TRUE} a search will be run even if the
    DiGGer object contains a completed search, otherwise a search will
    not be run to prevent overwriting the current search. }
  \item{\dots}{ Not used. }
}
\value{
  A \code{DiGGer} design object.
  \item{ddphase}{A list with an element for each phase of the search
    initially set \code{NULL}.  An element is populated with
    \code{seeds}, \code{design}, \code{aMeasures} and
    \code{lastImprovement} as each search phase is
    completed. }
  \item{dlist}{A data frame holding the field-book listing of the
    design, with rows nested within columns of the design. }
  \item{errcode}{The numeric code for the error status of the DiGGer
    run.  Non-zero codes indicate a fault in the search.}
  \item{idsgn}{ The matrix of design numbers used as the
    \code{InitialDesign} in the search.}
  \item{iswap}{ The matrix of swap codes used to restrict interchanges
    between experimental units of the design.}
  \item{treatment}{ A dataframe with columns \code{Name}, \code{Number},
    \code{Repeats} and \code{Group} detailing the treatment
    specifications for the design.}
}
\references{
  Coombes, N.E. (2002) The Reactive Tabu Search for Efficient Correlated
  Experimental Designs.  PhD Thesis, Liverpool John Moores University.
}
\author{ Neil Coombes }
\examples{
# Example of search set up for 21 treatments
# arranged in 21 rows by 3 columns
# with replicates 21 rows by 1 column
d21 <- corDiGGer(21, 21,3, 21,1, runSearch = FALSE)
d21 <- run(d21)
}
\keyword{programming}
\keyword{methods}
\keyword{design}

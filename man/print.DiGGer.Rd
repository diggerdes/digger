\name{print.DiGGer}
\alias{print.DiGGer}
\title{Print a DiGGer search object.}
\description{
  Print a \code{DiGGer} search object.
}
\usage{
\method{print}{DiGGer}(this, option = "search", file = NULL, ...)
}
\arguments{
  \item{this}{A \code{DiGGer} search object.}
  \item{option}{The default \code{option="search"} prints a summary of
    the planned search to the screen if \code{file=NULL} or prints to a
    file in the format required to run DiGGer externally. Other options
    print: the initial design with \code{option="idsgn"}, the initial
    swap codes with \code{option="swap"}, the treatment information
    details with \code{option="treatment"}, and the field book listing
    of the final design with \code{option="list"}. }
  \item{file}{The file basename to print to.}
  \item{\dots}{Not used.}
}
\details{
  Printing a \code{DiGGer} object with \code{option="search"} to the
  computer screen gives a schematic
  representation of the DiGGer search.

  Search initialisation
  information precedes the information for each \code{Phase} call to the
  DiGGer program.  This includes the number and type of treatments, the
  dimensions of the design and the dimensions of each replicate within
  the design.

  The \code{Phase} header information shows the
  dimensions of swap and correlation template blocks, the DiGGer
  stopping rules, target A-measure and maximum interchanges, and the
  type of A-measure and search intensity.

  Each phase has at least one \code{Objective} and the weight, linear
  covariate, spatial model and blocking structures are summarised.

  With \code{option="idsgn"} the matrix representation of the initial
  design is printed.

  With \code{option="iswap"} the matrix of initial swap codes is
  printed.

  With \code{option="treatment"} the data frame of treatment names,
  treatment numbers, treatment repeats per replicate and treatment group
  codes is printed.

  \code{option="list"} should only be used once the DiGGer search has
  been run.  This produces a field-book listing of the design, rows
  nested within columns, with treatment and design information.

  \code{option="all"} prints all of the above.

  Printing to file produces the files needed for DiGGer to be run from a
  command window using the standalone program.
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

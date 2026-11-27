\name{Objective}
\alias{Objective}
\title{ Constructor function for a DiGGer Objective. }
\description{
  Construct a DiGGer \code{Objective} for use in a DiGGer search.
}
\usage{
Objective(weight = 1, linearCovariate = "NONE", numberOfBlocks = 0,
blocks = NULL, corr = Correlation())
}
\arguments{
  \item{weight}{ The \code{weight} to scale the A-measure for this
    objective.}
  \item{linearCovariate}{ Code for the linear covariate to include in
    the objective: "NONE", "ROWS", "COLUMNS" or "BOTH". }
  \item{numberOfBlocks}{ Number of block factors in the
    \code{Objective}. }
  \item{blocks}{ List of \code{Block()} objects. }
  \item{corr}{ A \code{Correlation()} object. }
}
\details{
  A DiGGer \code{Objective()} creates a covariance between experimental
  units which is used to calculate the efficiency of the design using an
  A-measure criterion.  The efficiency measure is scaled by the
  \code{weight} parameter and may be summed with efficiency measures of
  other objectives.

  A DiGGer \code{Objective} may include fixed covariates based on row or
  column number and fixed block effects.  Random components will include
  a component for variability between experimental units which may have
  separable correlation processes, auto-regressive "AR" or moving
  average "MA" between rows and columns.  Random blocks may also be
  present.
}
\value{
  \item{.weight }{weight used to scale the A-measure associated with
  this objective.}
  \item{.lincov }{Code for the linear covariates, "NONE", "ROWS",
    "COLUMNS" or "BOTH".}
  \item{.nblk}{Number of block factors.}
  \item{.blk}{List of \code{Block()} factors.}
  \item{.corri}{A \code{Correlation()} object.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

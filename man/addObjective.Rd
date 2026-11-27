\name{addObjective}
\alias{addObjective}
\alias{addObjective.DiGGer}
\alias{addObjective.Phase}
\title{Add an Objective to a DiGGer search.}
\description{
Add an \code{Objective} to a search phase in a DiGGer search.
}
\usage{
\method{addObjective}{DiGGer}(this, phaseNo = 1, newObjective =
Objective(), ...)
\method{addObjective}{Phase}(this, newObjective = Objective(weight = 1.00,
linearCovariate = "NONE", numberOfBlocks = 0, blocks=NULL,
corr=Correlation(), ...), ...)
}
\arguments{
  \item{this}{The \code{DiGGer} component object to be modified.}
  \item{phaseNo}{The \code{Phase} of the DiGGer search to be modified.}
  \item{newObjective}{The \code{Objective()} to be added. The default
    objective has autoregressive (AR(0.5)) spatial correlations between
    rows and between columns with no blocks.}
  \item{\dots}{Not used.}
}
\author{Neil Coombes}
\seealso{\code{\link{Objective}}.}
\keyword{programming}
\keyword{methods}

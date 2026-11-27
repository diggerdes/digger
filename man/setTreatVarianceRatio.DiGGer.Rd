\name{setTreatVarianceRatio}
\alias{setTreatVarianceRatio}
\alias{setTreatVarianceRatio.DiGGer}
\title{ Set the treatment variance ratio. }
\description{
  For treatments considered random the treatment variance ratio is
  positive, a zero or negative treatment variance ratio causes
  treatments to be considered fixed, the default.
}
\usage{
\method{setTreatVarianceRatio}{DiGGer}(this, treatVarianceRatio = -1, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} object. }
  \item{treatVarianceRatio}{ The treatment variance ratio, if
    \code{treatVarianceRatio>0} treatments are considered random,
    otherwise treatments are considered fixed. }
  \item{\dots}{ Not used. }
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

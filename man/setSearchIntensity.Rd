\name{setSearchIntensity}
\alias{setSearchIntensity}
\alias{setSearchIntensity.DiGGer}
\alias{setSearchIntensity.Phase}
\title{ Set the Search Intensity for a DiGGer search phase. }
\description{
  Modify the Search Intensity parameter for a \code{DiGGer} search phase
  to control the percentage of possible interchanges to consider for a
  non-improving treatment interchange.
}
\usage{
\method{setSearchIntensity}{DiGGer}(this, phaseNo = 1, searchIntensity = 100, ...)
\method{setSearchIntensity}{Phase}(this, searchIntensity = 100, ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The DiGGer \code{Phase} number to be modified. }
  \item{searchIntensity}{ A value [0,100], representing the percentage
    of interchanges to consider for a non-improving treatment
    interchange.  If \code{searchIntensity=0} the first valid randomly
    chosen treatment interchange is used. }
  \item{\dots}{ Not used. }
}
\details{
  The DiGGer search uses a randomisation of all possible treatment plot
  interchanges to find an improvement to the current design in the
  search.  If no improvement is found after all interchanges have been
  tested the \code{searchIntensity} defines the percentage of
  interchanges to consider for a non-improving move.  Low search
  intensities are useful for finding optimal designs with a single block
  factor.
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

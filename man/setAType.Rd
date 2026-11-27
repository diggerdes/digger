\name{setAType}
\alias{setAType}
\alias{setAType.DiGGer}
\alias{setAType.Phase}
\title{ Set the type of A-Measure for a DiGGer search phase. }
\description{
  Set the A-measure type for a phase of a \code{DiGGer} search.
}
\usage{
\method{setAType}{DiGGer}(this, phaseNo = 1, aType = "A++", ...)
\method{setAType}{Phase}(this, aType = "A++", ...)
}
\arguments{
  \item{this}{ A \code{DiGGer} search object. }
  \item{phaseNo}{ The \code{Phase} number to be modified. }
  \item{aType}{ A \code{DiGGer} A-measure type: "A++", "Agg", "A22",
    "A11", "A1+", "Aa2" or "Aaa". }
  \item{\dots}{ Not used. }
}
\details{
  DiGGer optimisation is based on the average variance of treatment
  contrasts.  The default, \code{aType="A++"}, optimises the average
  variance of pairwise contrasts amongst all treatments.  Other
  A-measure types are based on the treatment group code defined for each
  treatment in the design.

  If \code{aType="Agg"} the average variance between all pairs of
  treatments from different treatment groups is minimised.

  If \code{aType="A22"} the average variance of pairwise comparisons of
  treatments in group 2 is optimised.

  If \code{aType="A11"} the average variance of pairwise comparisons of
  treatments in group 1 is optimised.

  If \code{aType="A1+"} the average variance of pairwise comparisons of
  treatments in group 1 with treatments in other groups is optimised.

  If \code{aType="Aa2"} the comparisons optimised are between the
  average of group 1 treatments and each treatment in group 2.

  If \code{aType="Aaa"} the comparison optimised is the average of
  group 1 treatments with the average of group 2 treatments.
}
\author{ Neil Coombes }
\keyword{ programming }
\keyword{ methods }

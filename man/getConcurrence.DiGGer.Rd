\name{getConcurrence.DiGGer}
\alias{getConcurrence.DiGGer}
\alias{getConcurrence}
\title{Get a Treatment-Block or Block-Treatment concurrence table summary.}
\description{
  Get a Treatment-Block or Block-Treatment concurrence table summary for
  a \code{DiGGer} experimental design.
}
\usage{
\method{getConcurrence}{DiGGer}(this, phaseNo = 1, objectiveNo = 1, blockNo = 1,
type = "Treatment-Block", ...)
}
\arguments{
  \item{this}{A \code{DiGGer} design object.}
  \item{phaseNo}{The \code{Phase} containing the \code{Block} object
    of interest.}
  \item{objectiveNo}{The \code{Objective} containing the \code{Block}
    object of interest.}
  \item{blockNo}{The \code{Block} object to be used in the summary.}
  \item{type}{Either \code{"Treatment-Block"} or
    \code{"Block-Treatment"} concurrences to be tabulated.}
  \item{\dots}{Not used.}
}
\details{
  \code{getConcurrence} uses \code{Ntb=table(design,block)} to tabulate
  treatment concurrences in blocks then produces the summary table of
  the lower triangular matrix \code{Ntb\%*\%t(Ntb)} for the concurrences
  of pairs of treatments within blocks, or \code{t(Ntb)\%*\%Ntb} for the
  number of treatments in common between pairs of blocks.
}
\value{
  Table of concurrences
}
\author{Neil Coombes}
\keyword{design}


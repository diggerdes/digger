\name{plot.DiGGer}
\alias{plot.DiGGer}
\alias{plot}
\title{Plot DiGGer design labels.}
\description{
  Plot the matrix of \code{DiGGer} design numbers from a \code{DiGGer}
  search object using the \code{des.plot} function.
}
\usage{
\method{plot}{DiGGer}(this, option = "design", bwidth = 3, bcolour = 4, new =
TRUE, ...)
}
\arguments{
  \item{this}{A DiGGer design object. }
  \item{option}{The only option currently available is "design".}
  \item{bwidth}{Border width for plotting block boundaries.}
  \item{bcolour}{Border colour for plotting block boundaries.}
  \item{new}{Create a new plot (\code{TRUE}) or add to existing plot
    (\code{FALSE}). }
  \item{\dots}{other parameters to \code{des.plot} or \code{par}.}
}
\details{
  If a search has not been run, the initial design is plotted.  If the
  search has been run the final design is plotted.
}
\author{Neil Coombes}
\keyword{hplot}

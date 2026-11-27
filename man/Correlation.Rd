\name{Correlation}
\alias{Correlation}
\title{DiGGer Correlation object constructor.}
\description{
  Create a \code{Correlation} object component of a DiGGer objective.
}
\usage{
Correlation(rowModel = "AR", rowParameter = 0.5, columnModel = "AR",
columnParameter = 0.5, spatialVarianceRatio = 1) 
}
\arguments{
  \item{rowModel}{The correlation pattern between rows may be "AR"
    AutoRegressive, "MA" Moving Average, or "ID" no correlation. }
  \item{rowParameter}{Valid parameter values p, for "AR" -1<p<1, for "MA"
    -0.5<p<0.5 and for "ID" p=0.}
  \item{columnModel}{As for \code{rowModel}.}
  \item{columnParameter}{As for \code{rowParameter}.}
  \item{spatialVarianceRatio}{The variance component ratio associated
    with the correlation between experimental units.}
}
\details{
The correlation in an "AR" process with parameter p decreases with
separation according to p^|i-j| where |i-j| is the separation between
rows or columns.  The correlation in an "MA" process is p for adjacent
rows or columns and 0 otherwise. There is no correlation between rows or
columns for an identity, "ID", model.
}
\value{  
  \item{.rmod}{Row model of correlation object.}
  \item{.rhor}{Correlation parameter for rows.}
  \item{.cmod}{Column model of correlation object.}
  \item{.rhoc}{Correlation parameter for columns.}
  \item{.gamma}{Variance component ratio of correlation object.}
}
\author{Neil Coombes}
\keyword{programming}
\keyword{methods}

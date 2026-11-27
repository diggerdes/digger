\name{ranmar}
\alias{ranmar}
\title{Form a randomisation of a sequence of numbers. }
\description{
  Form a randomisation of length \code{len}, an integer. The
  randomisation uses the current state of the random number generator
  given by \code{rng}, output from the \code{rmarin} function.
}
\usage{
ranmar(len, rng)
}
\arguments{
  \item{len}{ An integer, the length of the required randomisation. }
  \item{rng}{ A saved list from \code{rmarin} or a previous call to
    \code{ranmar}. } 
}
\value{
  \code{ranmar} produces a list. \code{$rvec} is the randomisation of
  the sequence of length \code{len}.  \code{$rng} on output is a list
  holding the new state of the random number generator.
}
\author{Neil Coombes}


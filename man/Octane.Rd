\name{Octane}
\alias{Octane}
\alias{Octanespectrum}
\alias{Octanevalues}
\docType{data}
\title{Gasoline NIR Spectra and Octane Numbers}
\description{
This data set comprises near-infrared (NIR) spectra of 60 gasoline samples, measured in 2 nm intervals from 900 to 1700 nm. The response variable is the octane number of each sample.
}
\usage{
data(Octanespectrum)
data(Octanevalues)
}
\format{
Octanespectrum is an object of class \code{\link[rainbow]{fds}}.

Octanevalues is a numeric object.
}
\references{
J. H. Kalivas (1997) "Two data sets of near infrared spectra", \emph{Chemometrics and Intelligent Laboratory Systems}, \bold{37}(2), 255-259.

P. T. Reiss and R. T. Ogden (2009) "Smoothing parameter selection for a class of semiparametric linear models", \emph{Journal of the Royal Statistical Society: Series B}, \bold{71}(2), 505-523.
}
\note{
We thank Professor John Kalivas for permission to redistribute this data set.
}
\examples{
plot(Octanespectrum)
}
\keyword{datasets}

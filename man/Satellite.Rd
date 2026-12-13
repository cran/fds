\encoding{UTF-8}
\name{Satellite}
\alias{Satellite}
\docType{data}
\title{TOPEX/Poseidon Satellite Altimetry Waveforms}
\description{
The data were recorded by the TOPEX/Poseidon satellite over a 25 km stretch of the Amazon River. 
Each waveform is recorded at 70 points, and the satellite registers 10 curves per second; in total, there are 472 curves.
}
\usage{
data(Satellite)
}
\format{
An object of class \code{\link[rainbow]{fds}}.
}
\details{
The shape of each waveform depends on the type of ground surface beneath the satellite. The aim in the Amazon basin is to use the waveforms for altimetry and hydrology.
}
\source{
F. Frappart (2003). Catalogue des formes d'onde de l'altimètre Topex/Poseidon sur le bassin amazonien. Technical Report, CNES, Toulouse, France. 

This data set can also be found at the NonParametric Functional Data Analysis website. 

F. Ferraty and P. Vieu (2006) \emph{Nonparametric functional data analysis}, New York: Springer.
}
\references{
S. Dabo-Niang and F. Ferraty and P. Vieu (2007) "On the using of modal curves for radar waveforms classification", \emph{Computational Statistics and Data Analysis}, \bold{51}(10), 4878-4890.
}
\note{
We thank Professor Frederic Ferraty for permission to redistribute this data set.
}
\examples{
plot(Satellite)
}
\keyword{datasets}

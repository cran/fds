\encoding{UTF-8}
\name{Satellite}
\alias{Satellite}
\docType{data}
\title{Satellite TOPEX/Poseidon}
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
Note that each wave is linked to the kind of ground surveyed by the satellite, and the idea for the Amazonian basin
 is to use these waveforms for altimetric and hydrological purposes.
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
We thank Professor Frederic Ferraty for the permission to redistribute this data set.
}
\examples{
plot(Satellite)
}
\keyword{datasets}

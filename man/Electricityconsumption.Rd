\encoding{UTF-8}
\name{Electricityconsumption}
\alias{Electricityconsumption}
\docType{data}
\title{Electricity consumption time series}
\description{
This set of time series contains monthly US electricity consumption by the residential and commercial sectors from January 1973 to December 2000 (336 months). This data set is a subset of the original series, which is available at \url{https://www.eia.gov/totalenergy/data/browser/csv.php?tbl=T07.06}. 
}
\usage{
data(Electricityconsumption)
}
\format{
An object of class \code{sfts}.
}
\details{
We eliminated the heteroscedasticity and the linear trend by differencing the log-transformed data. 
}
\source{
NonParametric Functional Data Analysis (NPFDA) website.
}
\references{
F. Ferraty and A. Rabhi and P. Vieu (2005) "Conditional quantiles for dependent functional data with application to the climatic El Niño phenomenon", \emph{Sankhya: The Indian Journal of Statistics}, \bold{67}(2), 378-398.

F. Ferraty and P. Vieu (2006) \emph{Nonparametric Functional Data Analysis: Theory and Practice}, New York: Springer.
}
\note{
We thank Professor Frederic Ferraty for permission to redistribute this dataset.
}
\examples{
plot(Electricityconsumption)
}
\keyword{datasets}


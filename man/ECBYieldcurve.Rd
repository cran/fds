\name{ECBYieldcurve}
\alias{ECBYieldcurve}
\docType{data}
\title{Euro area yield curve spot rates}
\description{
Provided by the European Central Bank, this data set contains daily yield curve spot rates from 29 December 2006 to 24 July 2009 for nominal AAA-rated Euro area central government bonds, with maturities of 3 and 6 months and 1 to 30 years.
}
\usage{
data(ECBYieldcurve)
}
\format{
An object of class \code{fts}.
}
\note{
We thank Mr. Sergio S. Guirreri for the permission to redistribute this data set.
}
\source{
European Central Bank: \url{https://www.ecb.europa.eu/stats/financial_markets_and_interest_rates/euro_area_yield_curves/html/index.en.html}.
}
\examples{
plot(ECBYieldcurve)
}
\keyword{datasets}


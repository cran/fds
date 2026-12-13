\name{Yieldcurve}
\alias{Yieldcurve}
\docType{data}
\title{US Treasury bond yields}
\description{
This data set contains monthly US Treasury bond yields from January 1970 through December 2002, with maturities of 3, 6, 12, 24, 36, 60, 84, 120, 180, 240 and 360 months. The data are end-of-month price quotes based on the bid-ask midpoint.
}
\usage{
data(Yieldcurve)
}
\format{
An object of class \code{fts}.
}
\details{
This data set is filtered to eliminate bonds with special options, such as callable and flower bonds. Illiquid securities, such as Treasury bills with less than one month to maturity and Treasury notes and bonds with less than one year to maturity, are excluded from the sample.
}
\source{
CRSP US Treasury Database (\url{https://indexes.morningstar.com/research-data-products/crsp-us-treasury-database}).
}
\examples{
plot(Yieldcurve)
}
\keyword{datasets}


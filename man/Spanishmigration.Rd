\encoding{UTF-8}
\name{Spanishmigration}
\alias{femalemigration}
\alias{malemigration}
\alias{Spanishmigration}
\docType{data}
\title{Spanish migration from 1999 to 2003}
\description{
Numbers of migrants (in thousands) in Spain from 1999 to 2003, by sex and nine age groups: 0-9, 10-15, 16-19, 20-29, 30-39, 40-49, 50-59, 60-64, and 65+.
}
\usage{
data(femalemigration)
data(malemigration)
}
\format{
Each object is of class \code{fts} (9 age groups x 5 years). 
}
\details{
This data set was calculated according to the 2002 methodology of INE's Economically Active Population Survey (EAPS) and are not comparable with results under the EAPS-2005 methodology.
}
\source{
Instituto Nacional de Estadística website.
}
\references{
D. Reher and M. Requena (2009) "The National Immigration Survey of Spain: A new data source for migration studies in Europe", \emph{Demographic Research}, \bold{20}, 253-278. 
}
\examples{
plot(femalemigration)
plot(malemigration)
}
\keyword{datasets}


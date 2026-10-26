\name{Electricitydemand}
\alias{mondaydemand}
\alias{tuesdaydemand}
\alias{wednesdaydemand}
\alias{thursdaydemand}
\alias{fridaydemand}
\alias{saturdaydemand}
\alias{sundaydemand}
\alias{SAelectdemand}
\alias{Electricitydemand}
\docType{data}
\title{Electricity demand in Adelaide}
\description{
These data sets consist of half-hourly electricity demand from Sunday to Saturday in Adelaide between 6 July, 1997 and 31 March, 2007. 
}
\usage{
data(mondaydemand)
data(tuesdaydemand)
data(wednesdaydemand)
data(thursdaydemand)
data(fridaydemand)
data(saturdaydemand)
data(sundaydemand)
data(SAelectdemand)
}
\format{
An object of class \code{sfts}.
}
\details{
In Adelaide, the electricity demand in summer is very volatile and highly dependent on the associated temperatures. Analyses were performed to test whether or not, under different temperature scenarios, there will be enough capacity to satisfy the electricity demand. 
}
\references{
L. Magnano and J. Boland and R. J. Hyndman (2008) "Generation of synthetic sequences of half-hourly temperature", \emph{Environmetrics}, \bold{19}(8), 818-835.
}
\examples{
plot(mondaydemand)
plot(tuesdaydemand)
plot(wednesdaydemand)
plot(thursdaydemand)
plot(fridaydemand)
plot(saturdaydemand)
plot(sundaydemand)
plot(SAelectdemand)
}
\keyword{datasets}




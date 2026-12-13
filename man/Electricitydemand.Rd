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
These data sets contain half-hourly electricity demand in Adelaide from Sunday 6 July, 1997 to Saturday 31 March, 2007 (3,556 days). Each weekday object (mondaydemand, ..., sundaydemand) contains the 508 days falling on that weekday; SAelectdemand contains all days. 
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
Each object is of class \code{sfts}.
}
\details{
In Adelaide, the electricity demand in summer is very volatile and highly dependent on the associated temperatures. Analyses were performed to test whether, under different temperature scenarios, there would be enough capacity to meet demand. 
}
\source{
Derived from the data used in Magnano et al. (2008); see References.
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




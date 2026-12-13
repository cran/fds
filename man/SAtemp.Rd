\name{SAtemp}
\alias{mondaytempkent}
\alias{mondaytempairport}
\alias{tuesdaytempkent}
\alias{tuesdaytempairport}
\alias{wednesdaytempkent}
\alias{wednesdaytempairport}
\alias{thursdaytempkent}
\alias{thursdaytempairport}
\alias{fridaytempkent}
\alias{fridaytempairport}
\alias{saturdaytempkent}
\alias{saturdaytempairport}
\alias{sundaytempkent}
\alias{sundaytempairport}
\alias{tempkent}
\alias{tempairport}
\alias{SAtemp}
\docType{data}
\title{
Half-Hourly Temperatures in Adelaide (both stations are in Adelaide, South Australia)
}
\description{
These data sets consist of half-hourly temperatures measured at Kent Town and Adelaide Airport from Sunday 6 July, 1997 to Saturday 31 March, 2007. 
}
\usage{
data(mondaytempkent)
data(mondaytempairport)
data(tuesdaytempkent)
data(tuesdaytempairport)
data(wednesdaytempkent)
data(wednesdaytempairport)
data(thursdaytempkent)
data(thursdaytempairport)
data(fridaytempkent)
data(fridaytempairport)
data(saturdaytempkent)
data(saturdaytempairport)
data(sundaytempkent)
data(sundaytempairport)
data(tempkent)
data(tempairport)
}
\format{
Each object is of class \code{sfts}.
}
\details{
Temperatures were recorded at two stations, Kent Town (central Adelaide) and Adelaide airport. They are the main driver of summer electricity demand; see Electricitydemand.
}
\source{
Derived from the data used in Magnano et al. (2008); see References.
}
\references{
L. Magnano and J. Boland and R. J. Hyndman (2008) "Generation of synthetic sequences of half-hourly temperature", \emph{Environmetrics}, \bold{19}(8), 818-835.
}
\examples{
plot(mondaytempkent)
plot(tuesdaytempkent)
plot(wednesdaytempkent)
plot(thursdaytempkent)
plot(fridaytempkent)
plot(saturdaytempkent)
plot(sundaytempkent)
plot(tempkent)
}
\keyword{datasets}



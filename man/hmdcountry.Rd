\name{hmdcountry}
\alias{hmdcountry}
\title{
Download all HMD series for one country
}
\description{
Downloads births, deaths, population, exposures, death rates and period life expectancy at birth for one country from the HMD.
}
\usage{
hmdcountry(Country, sex, username, password)
}
\arguments{
  \item{Country}{HMD country code, e.g., "AUS".}
  \item{sex}{Possible options are "Male", "Female", "Total".}
  \item{username}{E-mail address registered with the HMD.}
  \item{password}{Password for the HMD account.}
}
\details{
In order to read the data sets, users are required to create an account via the HMD website (\url{https://www.mortality.org/}). The username is the e-mail address registered with the HMD. 
}
\value{
A named list of six objects of class \code{fts}: Birthcount, Deathcount, Population, Exposure, Mortalityrate and Lifeexpectancy.
}
\author{
Han Lin Shang and Rob J Hyndman
}
\seealso{
\code{\link[fds]{read.hmd}}, \code{\link[fds]{hmdstatistic}}
}
\keyword{utilities}

\name{hmdstatistic}
\alias{hmdstatistic}
\title{
Download one HMD series for all countries
}
\description{
Downloads one type of data (e.g., mortality rates) for every country in a built-in list of HMD country codes, and returns the results as a list.
}
\usage{
hmdstatistic(sex, type = c("birth count", "death count", "population", "exposure", 
 "mortality rate", "life expectancy"), username, password)
}
\arguments{
  \item{sex}{Possible options are "Male", "Female", "Total".}
  \item{type}{Type of data to download: one of "birth count", "death count", "population", "exposure", "mortality rate" or "life expectancy".}
  \item{username}{E-mail address registered with the HMD.}
  \item{password}{Password for the HMD account.}
}
\details{
In order to read the data sets, users are required to create an account via the HMD website (\url{https://www.mortality.org/}) and obtain a valid username and password. 
}
\value{
A list of objects of class \code{fts}, named by HMD country code.
}
\author{
Han Lin Shang and Rob J Hyndman
}
\seealso{
\code{\link[fds]{read.hmd}}, \code{\link[fds]{hmdcountry}}
}
\keyword{utilities}

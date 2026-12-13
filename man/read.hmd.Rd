\encoding{UTF-8}
\name{read.hmd}
\alias{read.hmd}
\title{
Read Data from the Human Mortality Database
}
\description{
Downloads one data file from the Human Mortality Database (HMD) and returns it as a functional time series object.
}
\usage{
read.hmd(country, sex = c("Female", "Male", "Total"), file = "Mx_1x1.txt", 
	username, password, yname = NULL, handle = NULL)
}
\arguments{
  \item{country}{HMD country code, e.g., "AUS" for Australia.}
  \item{sex}{Column to return: "Female" (default), "Male", "Total".}
  \item{file}{Name of a file in the country's HMD STATS directory, e.g., "Mx_1x1.txt" (default), "Deaths_1x1.txt" or "E0per.txt".}
  \item{username}{E-mail address registered with the HMD.}
  \item{password}{Authenticate password.}
  \item{yname}{Label for the y variable, used by the plot methods. Defaults to "Count" for annual files and "Unknown" for age-by-year files.}
  \item{handle}{An \code{httr} handle object carrying the session cookie, or \code{NULL} (default) to log in with username and password.}
}
\details{
In order to read the data sets, users are required to create an account on the HMD website (\url{https://www.mortality.org/}). The username is the e-mail address registered with the HMD.
}
\value{
An object of class c("fts", "fds"). For age-by-year files (e.g., Mx_1x1.txt), y is an age x year matrix; for annual files (e.g., Births.txt, E0per.txt), y is a vector indexed by year.
}
\author{
Han Lin Shang and Rob J Hyndman
}
\seealso{
\code{\link[fds]{hmdstatistic}}, \code{\link[fds]{hmdcountry}}
}
\keyword{utilities}

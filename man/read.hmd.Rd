\encoding{UTF-8}
\name{read.hmd}
\alias{read.hmd}
\title{
Function to read data sets from the Human Mortality Database
}
\description{
This function allows users to read any data set from the Human Mortality Database (HMD). 
}
\usage{
read.hmd(country, sex = c("Female", "Male", "Total"), file = "Mx_1x1.txt", 
	username, password, yname = NULL, handle = NULL)
}
\arguments{
  \item{country}{Directory abbreviation from the HMD country code, e.g. Australia = "AUS".}
  \item{sex}{Possible options are "Male", "Female", "Total".}
  \item{file}{Directory abbreviation from the HMD STATS directory, e.g., "Mx_1x1.txt".}
  \item{username}{E-mail address registered with the HMD.}
  \item{password}{Authenticate password.}
  \item{yname}{Type of data.}
  \item{handle}{An \code{httr} handle object carrying the session cookie, or NULL to log in automatically.}
}
\details{
In order to read the data sets, users are required to create an account via the HMD website (\url{https://www.mortality.org/}) and obtain a valid username and password. 
}
\value{
An object of class \code{fts}.
}
\author{
Han Lin Shang and Rob J Hyndman
}
\seealso{
\code{\link[fds]{hmdstatistic}}, \code{\link[fds]{hmdcountry}}
}
\keyword{utilities}

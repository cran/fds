\name{read.jpn_death}
\alias{read.jpn_death}
\title{
Read Death Counts from the Japanese Mortality Database (JMD)
}
\description{
This function allows users to read death counts from the Japanese Mortality Database (JMD).
}
\usage{
read.jpn_death(region, label = region)
}
\arguments{
  \item{region}{Number index of the prefecture in Japan.}
  \item{label}{Label stored in the returned object; defaults to region.}
}
\details{
In order to use the datasets, users are required to acknowledge the Japanese Mortality Database (JMD).
}
\value{
A list with components type, label, lambda, year, age, rate and pop. rate and pop are lists (female, male, total) of age-by-year matrices of death rates and exposures.
}
\references{
H. L. Shang and R. J. Hyndman (2017), "Grouped functional time series forecasting: An application to age-specific mortality rates", \emph{Journal of Computational and Graphical Statistics}, \bold{26}(2), 330-343.
}
\author{
Han Lin Shang
}
\seealso{
\code{\link[fds]{read.jpn}}
}
\keyword{utilities}

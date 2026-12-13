\name{read.jpn}
\alias{read.jpn}
\title{
Read Death Rates from the Japanese Mortality Database (JMD)
}
\description{
Downloads death rates and exposures for Japan or one of its prefectures from the Japanese Mortality Database (JMD).
}
\usage{
read.jpn(region, label = region)
}
\arguments{
  \item{region}{Two-digit prefecture code as a character string (e.g., "00" for all of Japan).}
  \item{label}{Label stored in the returned object; defaults to region.}
}
\details{
Users of these data should acknowledge the Japanese Mortality Database (JMD).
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
\code{\link[fds]{read.jpn_death}}
}
\keyword{utilities}

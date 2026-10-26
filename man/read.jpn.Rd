\name{read.jpn}
\alias{read.jpn}
\title{
Function to read datasets from the Japanese Human Mortality Database}
\description{
This function allows users to read death rates from the Japanese Human Mortality Database.
}
\usage{
read.jpn(region, label = region)
}
\arguments{
  \item{region}{Two-digit prefecture code as a character string (e.g., "00" for all of Japan)}
  \item{label}{Name of the prefecture in Japan}
}
\details{
In order to use the datasets, users are required to acknowledge the Japanese Human Mortality Database.
}
\value{
A list of two data frames: Deaths (death counts) and pop (exposures)
}
\references{
H. L. Shang and R. J. Hyndman (2017), ''Grouped functional time series forecasting: An application to age-specific mortality rates'', \emph{Journal of Computational and Graphical Statistics}, \bold{26}(2), 330-343.
}
\author{
Han Lin Shang
}
\seealso{
\code{\link[fds]{read.jpn_death}}
}
\examples{
\donttest{
Japan_rate = read.jpn(region = "00", label = "Japan")
}
}
\keyword{utilities}

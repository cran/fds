\name{Pigweight}
\alias{Pigweight}
\docType{data}
\title{Pig weight data}
\description{
The pig weight dataset has 9 repeated weight measurements on 48 pigs.}
\usage{
data(Pigweight)
}
\format{
An object of class \code{\link[rainbow]{fds}}.
}
\details{
\code{Pigweight$x}: Number of weeks since measurements commenced.

\code{Pigweight$y}: Body weight (kg) of each pig in each week.
}
\source{
P. J. Diggle, P. Heagerty, K.-Y. Liang and S. L. Zeger (2002) \emph{Analysis of Longitudinal Data}, 2nd edn, Oxford: Oxford University Press.
}
\references{
D. Ruppert, M. Wand and R. Carroll (2003) \emph{Semiparametric Regression}, Cambridge: Cambridge University Press.
}
\note{
We thank Professor Matt Wand for permission to redistribute this dataset.
}
\examples{
plot(Pigweight)
}
\keyword{datasets}

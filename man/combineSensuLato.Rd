\name{ combine }

\alias{combineSensuLato}

\title{ Pool Taxa in Vegsoup Object }

\description{
  Pool Taxa in Vegsoup Object.
}

\usage{
combineSensuLato(x)
}

\arguments{
  \item{ x }{
    vegsoup object.
  }
}

\details{
  This function can be used to automatically collapse taxa in the \emph{s.lat.} case. The function internally calls \code{\link[linktaxa]{groupSensuLato}} from \pkg{linktaxa}. Run this function alone to see which taxa are going to be merged. Under recent versions of \R this needs \pkg{linktaxa} 0.1-4 or later.
}

\value{
vegsoup object.
}

\author{ Roland Kaiser }

\examples{
require(vegsoup)

data(windsfeld)
x <- updateVegsoup(windsfeld)

if (packageVersion("linktaxa") >= "0.1-4") {
  # see candidates
  print(linktaxa::groupSensuLato(taxon(x)))

  # perform replacement
  x <- combineSensuLato(x)

  #	now list is empty
  print(linktaxa::groupSensuLato(taxon(x)))
}
}

\keyword{ manip }

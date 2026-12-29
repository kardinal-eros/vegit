\name{ join }

\alias{join}

\title{ Join Taxonomy }

\description{
  Join abbreviations from a taxonomic reference list.
}

\usage{
join(x, y, schema = list(x = c("taxon", "matched.taxon"),
     y = c("abbr", "taxon")), make.names = TRUE)
}

\arguments{
  \item{ x }{
    \code{data.frame}. Table to be matched against (argument \code{y}).
  }
  \item{ y }{
    \code{data.frame}. Table where matches of \code{x} are sought.
  }
  \item{ schema }{
    \code{list}. List with column names to be searched for.
  }
  \item{ make.names }{
    \code{logical}. See \code{\link{make.names}}.
  }

}

\details{
  This function can be used to query abbreviations found in a reference list to
  a table of taxonomic relations.
  \tabular{ll}{
  taxon \tab abbr \cr
  matched.taxon \tab taxon \cr
  }
}

\value{
\code{data.frame} with the columns of \code{x} given in \code{schema} and column \code{abbr}. Missing values, duplicates and unmatched taxa cause an error.
}

\author{ Roland Kaiser }

\examples{
x <- data.frame(taxon = "Veronica lutea", matched.taxon = "Paederota lutea")
y <- data.frame(abbr = "paed lute", taxon = "Paederota lutea")
join(x, y)
}

\keyword{ manip }

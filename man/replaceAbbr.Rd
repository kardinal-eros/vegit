\name{replaceAbbr}

\alias{replaceAbbr}

\title{ Replace Abbreviations in Project Folders }

\description{
  Replace abbreviations of taxa in the species data of all projects.
}

\usage{
replaceAbbr(x, y, path, z, run = FALSE, file = "species.csv", sep = ",")
}

\arguments{
  \item{ x, y }{
    \code{character}. Abbreviations to be replaced (\code{x}) and their replacements (\code{y}), vectors of the same length.
  }
  \item{ path }{
    \code{character}. A project folder, or a folder with projects, e.g. a local copy of vegsoup-data.
  }
  \item{ z }{
    \code{data.frame}. Taxonomic reference list with column \code{"abbr"}. If given, all elements of \code{y} have to be part of it.
  }
  \item{ run }{
    \code{logical}. Files are only changed if \code{TRUE}.
  }
  \item{ file }{
    \code{character}. Name of the file in the project folders, it needs a column \code{"abbr"}.
  }
  \item{ sep }{
    \code{character}. Separator of the csv files.
  }
}

\details{
Only complete abbreviations are replaced. All replacements refer to the original values, so it is possible to swap two abbreviations.

Changes are recorded in column \code{history} with a time stamp. Files without this column are changed without a record, there is a warning in this case. Lines without a replacement are not touched. Files are written only after all of them have been processed.
}

\value{
\code{data.frame} with columns \code{project}, \code{from}, \code{to}, \code{rows} (number of rows changed) and \code{duplicates} (number of these rows, that have the same plot, taxon and layer as another row after the replacement).
}

\author{ Roland Kaiser }

\seealso{ \code{\link{checkProject}}, \code{\link{replaceTaxon}} for text arrays }

\examples{
path <- file.path(tempdir(), "aich dta")
dir.create(path)
writeLines(c("plot,abbr,layer,cov,history", "ai01,poa prat,hl,1,", "ai01,poa triv,hl,1,"),
  file.path(path, "species.csv"))

#	see what would change
replaceAbbr("poa prat", "poa angu", path)

#	change files
replaceAbbr("poa prat", "poa angu", path, run = TRUE)
readLines(file.path(path, "species.csv"))
}

\keyword{ manip }

\name{checkProject}

\alias{checkProject}

\title{ Check Project Folders }

\description{
  Search project folders of the vegsoup-data repository for typical errors.
}

\usage{
checkProject(path, z, sep = ",")
}

\arguments{
  \item{ path }{
    \code{character}. A project folder, or a folder with projects, e.g. a local copy of vegsoup-data.
  }
  \item{ z }{
    \code{data.frame}. Taxonomic reference list with column \code{"abbr"}. If missing, abbreviations are not checked.
  }
  \item{ sep }{
    \code{character}. Separator of the csv files.
  }
}

\details{
A project usually consists of the files \file{species.csv}, \file{sites wide.csv}, \file{references.bib} and \file{MakeVegsoup.R}. The function reports
\itemize{
\item missing files (data from literature may be stored in other files than \file{species.csv}, then only \file{references.bib} and \file{MakeVegsoup.R} are expected)
\item missing columns and empty cells in the columns \code{plot}, \code{abbr}, \code{layer} and \code{cov} (or \code{cover})
\item species given more than once in the same layer of a plot
\item abbreviations not found in the reference list
\item duplicated plots, plots without species and plots without sites data
}
Not all of them are errors, for example projects may use their own taxonomy. No files are changed.
}

\value{
\code{data.frame} with one row for each kind of problem in a file and columns \code{project}, \code{file}, \code{problem}, \code{n} (number of different values) and \code{values}. For empty cells \code{values} gives the lines in the file. No rows, if nothing was found.
}

\author{ Roland Kaiser }

\seealso{ \code{\link{replaceAbbr}} }

\examples{
path <- file.path(tempdir(), "adnet dta")
dir.create(path)
writeLines(c("plot,abbr,layer,cov", "ad01,poa prat,hl,1", "ad02,poa parte,hl,"),
  file.path(path, "species.csv"))
writeLines(c("plot,elevation", "ad01,520"), file.path(path, "sites wide.csv"))

z <- read.csv(system.file("extdata/dune-standard.csv", package = "vegit"))
checkProject(path, z)
}

\keyword{ manip }

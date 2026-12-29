\name{ tables }

\alias{csv2txt}
\alias{extractTaxon}
\alias{replaceTaxon}
\alias{splitArray}
\alias{trimTaxon}

\title{ Data as Text Arrays }

\description{
  This is a set of functions that help in the process of developing \code{Vegsoup} objects
  as defined in the \pkg{vegsoup} package from scanned vegetation tables.
  
  The functions operate on CSV files, most likely output
  from OCR software, or on text arrays, themselves possibly developed from OCR
  transcripts. Text arrays, in this context, are tabular respectively matrix like plain text
  files. Rows (lines) give species. Positions along each line, the columns, give the plots
  respectively the abundance/presence of a species in a plot. As a consequence, in a file
  corresponding to this type of text array each species with it's abundances in plots
  consist of a single line. For a particular plot all the abundances for the therein
  occurring species have width of one letter and each plot aligns vertically.
  There might also be a header part containing information on the sampling
  units, not the species. At least the header includes the plot names.
}

\usage{
csv2txt(x, header.rows, merge.cols, sep = ";", width = 1, vertical = TRUE,
        collapse = " ", overwrite = FALSE, ...)

extractTaxon(x, col, row, blank = "blank")

replaceTaxon(x, y, z, schema = c("taxon", "abbr"), col, row = NULL,
             file, keywords = FALSE, overwrite = FALSE)

splitArray(x, col, row = NULL, blank = "blank")

trimTaxon(x, pad = "@hl", sep = ";")
}

\arguments{
  \item{ x }{
    \code{character}. Text array with species abundances, one element for each line,
    respectively the path to a csv file for \code{csv2txt} and \code{trimTaxon}.
    (See \sQuote{Details}).
  }
  \item{ y }{
    \code{data.frame}. Two column matrix of taxon matches.
    See \code{\link[linktaxa:linktaxa]{linktaxa}}. Columns \code{"taxon"} (source) and
    \code{"matched.taxon"} are used, if present, otherwise the first column is giving the
    source, second column the matched taxon.
  }
  \item{ z }{
    \code{data.frame}. Taxonomic reference list, must hold the columns given in \code{schema}.
  }
  \item{ row, col }{
    \code{integer}. Row (lines) and column (position along a line) positions
    of a text array (\emph{cursor coordinates}). \code{col} defines the width of characters
    (\code{\link{nchar}}) for splitting horizontally, \code{row} sets the vertical split.
  }
  \item{ header.rows }{
    \code{integer}. Like above, the number of rows the header part claims
    in the table. If the table has no header data, the first row is still
    expected to give the plots, \code{header.rows = 0} is the same as \code{header.rows = 1}.
  }
  \item{ merge.cols }{
    \code{integer}. Columns to merge into one, separated by \code{"@"}. Typically
    species names and layers. A single number \code{n} is the same as \code{1:n}. Names are
    padded to equal width as needed by \code{read.verbatim}.
  }
  \item{ width }{
    \code{integer}. Additional space to adjust column width.
  }
  \item{ vertical }{
    \code{logical}. Write values of the header from top to bottom, one character
    in each line. If \code{FALSE}, format header horizontal, then must define width.
  }
  \item{ collapse }{
    \code{character}. Currently not used.
  }
  \item{ schema }{
    \code{character}. Column names of taxa and abbreviations in argument \code{z}.
  }
  \item{ keywords }{
    \code{logical}. If \code{TRUE} and \code{row} is given wrap header
    and taxa block into paired keywords (BEGIN HEAD, END HEAD, BEGIN TABLE, END TABLE).
  }
  \item{ blank }{
    \code{character}. Value to be filled in for empty lines. Not used by
    \code{splitArray}.
  }
  \item{ sep }{
    \code{character}. Separator for \code{\link{read.csv}}.
  }
  \item{ pad }{
    \code{character}. Padding string to species names.
  }
  \item{ file }{
    \code{character}. Output file name.
  }
  \item{ overwrite }{
    \code{logical}. Overwrite existing files.
  }
  \item{ \dots }{
    arguments passed to \code{\link{read.csv}}.
  }
}

\details{

See \code{vignette("vegit")} for a complete example.

\describe{

\item{ \code{splitArray} }{
splits taxa and abundance part of text arrays and returns them as lists. The
functions demands an argument \code{col}. If also the \code{row} argument is given,
\code{splitArray} will return a list of lists. First the header part, then the
taxa block. If only \code{col} is supply, and it must, the functions splits
the text array into first species and second abundances part, left and right
blocks of columns in the array respectively.
}

\item{ \code{trimTaxon} }{
trims and pads strings of species names as part of a csv file. The
function selects the first column. The file has no header, the first line is
a species too.
}

\item{ \code{csv2txt} }{
takes a csv file and transforms it to a text array. The file is written next to
the csv file with extension txt. Integers in a vertical header have leading zeros,
other values and empty cells are filled with dots. Decimals get lost in a vertical header,
because \code{read.verbatim} removes dots, use \code{vertical = FALSE} instead. There is a
warning in this case, and also if values are too wide for argument \code{width}.
Files with non ASCII characters may need argument \code{fileEncoding}, see \code{\link{read.csv}}.
}

\item{ \code{replaceTaxon} }{
replaces species name of source with an abbr(eviation) queried
against a reference list. In order to accomplish this, three objects need
to be supplied (see \sQuote{Arguments}). If \code{keywords = TRUE} the functions
places the keywords searched by \code{read.verbatim} of package \pkg{vegsoup}.
Only complete names are replaced, layers added with \code{"@"} are retained. Species
without a match keep their names and give a warning.
}

\item{ \code{extractTaxon} }{
extracts species from text array. The function will remove keywords (see \sQuote{Arguments}) if present.
}

}
}

\value{
\code{csv2txt} returns the table as \code{data.frame}, \code{splitArray} a list and
the other functions a character vector.
}

\author{ Roland Kaiser }

\examples{
file <- file.path(tempdir(), "dune.csv")
file.copy(system.file("extdata/dune.csv", package = "vegit"), file)

#	columns 1 and 2 are species and layers
r <- csv2txt(file, header.rows = 2, merge.cols = 2, sep = ",", width = 2,
  overwrite = TRUE)
x <- readLines(file.path(tempdir(), "dune.txt"))
head(x)

extractTaxon(x, col = 24, row = 4)

y <- data.frame(taxon = "Aira praecox", matched.taxon = "Aira praecox")
z <- read.csv(system.file("extdata/dune-standard.csv", package = "vegit"))
replaceTaxon(x[c(1:3, 6)], y, z, col = 27, row = 4, keywords = TRUE)
}

\keyword{ manip }

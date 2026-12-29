\name{ coordinates }

\alias{char2dd}

\title{ Clean Coordinate Formats }

\description{
  The function converts coordinates stored as degree, minute, decimal second values (\emph{dms}) to decimal degrees (\emph{dd}).
}

\usage{
char2dd(x, chd = "\u00B0", chm = "\"", chs = "\"\"", NS = TRUE)
}

\arguments{
  \item{ x }{
    \code{character}, vector of coordinates
  }
  \item{ chd }{
    \code{character}, degree character terminator
  }
  \item{ chm }{
    \code{character}, minute character terminator
  }
  \item{ chs }{
    \code{character}, second character terminator
  }
  \item{ NS }{
    \code{logical}, \code{TRUE} for north/south, \code{FALSE} for east/west coordinates. Only used to check the range of values
  }  
}

\details{
Argument \code{x} may be composed of mixed \emph{dms} and \emph{dd} values. Quotation marks need to be escaped (\emph{"} \code{"\""}). The function replaces the decimals as comma with dot and trims blanks from both ends. Minutes and seconds are optional.

A letter N, S, E or W at the end is allowed, coordinates with S and W become negative. Values that can not be converted give \code{NA} with a warning.
}

\value{
numeric
}

\author{ Roland Kaiser }

\examples{
char2dd(c("47\\u00B030'15\\"", "47,5042"), chm = "'", chs = "\\"")
char2dd("13\\u00B030'W", chm = "'", chs = "\\"", NS = FALSE)
}

\keyword{ manip }

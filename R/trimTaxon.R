trimTaxon <- function (x, pad = "@hl", sep = ";") {
	if (!inherits(x, "character"))
		stop("x must be the path to a csv file", call. = FALSE)

	#	the file has no header, the first line is a species too
	x <- read.csv(x, sep = sep, header = FALSE, colClasses = "character")[, 1]
	x <- str_trim(x)
	x <- str_pad(x, width = max(nchar(x)), side = "right")
	return(paste0(x, pad))
}

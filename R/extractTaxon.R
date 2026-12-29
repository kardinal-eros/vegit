extractTaxon <- function (x, col, row, blank = "blank") {
	if (missing(col) | missing(row))
		stop("need starting row and width of chars for taxa block")

	stopifnot(inherits(x, "character"))
	if (row > length(x))
		stop("row is ", row, ", but x has only ", length(x), " lines", call. = FALSE)

	x <- x[row:length(x)]
	#	skip keywords, if present, and before lines are truncated
	x <- x[!grepl(paste(.KEYWORDS, collapse = "|"), x)]
	x <- str_trim(substring(x, 1, col))
	x[x == ""] <- blank

	if (any(is.na(x)))
		stop("NAs introduced")
	return(x)
}

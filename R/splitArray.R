splitArray <- function (x, col, row = NULL, blank = "blank") {
	if (missing(col))
		stop("need width of chars (col) for splitting")
	stopifnot(inherits(x, "character"))

	n <- max(nchar(x))
	s <- substring(x, 1, col)
	t <- substring(x, col + 1, n)

	if (!is.null(row)) {
		if (row < 2 | row > length(x))
			stop("row must be the first line of the taxa block, below the header", call. = FALSE)
		message("split header and taxa block")
		h <- seq_len(row - 1)
		s <- list(s[ h ], s[ -h ])
		t <- list(t[ h ], t[ -h ])
	}
	return(list(s, t))
}

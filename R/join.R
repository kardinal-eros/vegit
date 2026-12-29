join <- function (x, y, schema = list(x = c("taxon", "matched.taxon"), y = c("abbr", "taxon")), make.names = TRUE) {
	#	columns of x
	x1 <- schema[[ 1 ]][ 1 ] # taxon
	x2 <- schema[[ 1 ]][ 2 ] # matched.taxon
	#	columns of y
	y1 <- schema[[ 2 ]][ 1 ] # abbr
	y2 <- schema[[ 2 ]][ 2 ] # taxon

	test <- setdiff(c(x1, x2), names(x))
	if (length(test) > 0)
		stop("missing column(s) in x: ", paste(test, collapse = ", "), call. = FALSE)
	test <- setdiff(c(y1, y2), names(y))
	if (length(test) > 0)
		stop("missing column(s) in y: ", paste(test, collapse = ", "), call. = FALSE)

	x <- x[ , c(x1, x2) ]
	y <- y[ , c(y1, y2) ]

	rows <- function (i) paste(x[[ x1 ]][ i ], x[[ x2 ]][ i ], sep = ": ", collapse = "\n")

	test <- is.na(x[[ x1 ]]) | is.na(x[[ x2 ]])
	if (any(test))
		stop("NA found in argument x\n", rows(test), call. = FALSE)

	test <- duplicated(x)
	if (any(test))
		stop("duplicates found\n", rows(test), call. = FALSE)

	i <- match(x[[ x2 ]], y[[ y2 ]])
	if (any(is.na(i)))
		stop("unmatched elements: ",
			paste(unique(x[[ x2 ]][ is.na(i) ]), collapse = ", "), call. = FALSE)
	x$abbr <- y[[ y1 ]][ i ]

	if (make.names) {
		x$abbr <- make.names(x$abbr)
		x[[ x2 ]] <- make.names(x[[ x2 ]])
		x[[ x1 ]] <- make.names(x[[ x1 ]])
	}

	return(x)
}

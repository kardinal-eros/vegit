#	format vertical, shrink to width 1
.vertical <-
function (x) {
	#	format to equal width, add leading zeros (integers)
	#	or dots (other numbers, character strings and empty cells)

	stopifnot(mode(x) == "character")
	l <- x[, 1]
	v <- x[, -1, drop = FALSE]
	m <- NULL

	for (i in seq_along(l)) {
		vi <- v[i, ]
		w <- max(nchar(vi), 1)
		t <- class(type.convert(vi, as.is = TRUE))
		e <- vi == ""
		if (t == "integer") {
			vi[!e] <- sprintf(paste0("%0", w, "d"), as.integer(vi[!e]))
		}
		if (t == "numeric") {
			warning("decimals in header row ", l[i],
				" get lost in vertical format, consider vertical = FALSE", call. = FALSE)
		}
		#	numbers are right justified, character strings are left justified
		vi <- str_pad(vi, width = w,
			side = ifelse(t %in% c("integer", "numeric"), "left", "right"))
		vi <- gsub("[[:space:]]", ".", vi)
		vi <- matrix(unlist(strsplit(vi, "")), nrow = w, ncol = ncol(v))
		#	assign label to first row only
		m <- rbind(m, cbind(c(l[i], rep("", w - 1)), vi))
	}
	return(m)
}

#	merge columns into the first one, separated by @
#	names have equal width because read.verbatim() needs @ in the same position
.merge <-
function (x, j, n) {
	y <- x[, j, drop = FALSE]
	h <- seq_len(n)
	b <- apply(y == "", 1, all)
	r <- y
	for (i in seq_len(ncol(y))[-ncol(y)]) {
		r[, i] <- str_pad(y[, i], width = max(nchar(y[-h, i]), 0), side = "right")
	}
	r <- apply(r, 1, paste, collapse = "@")
	r[b] <- ""
	#	the header has no layers
	r[h] <- str_trim(apply(y[h, , drop = FALSE], 1, paste, collapse = " "))
	return(unname(cbind(r, x[, -j, drop = FALSE])))
}

csv2txt <-
function (x, header.rows, merge.cols, sep = ";", width = 1, vertical = TRUE, collapse = " ", overwrite = FALSE, ...) {
	if (missing(header.rows)) {
		stop("please define the number of header rows", call. = FALSE)
	} else {
		n <- as.integer(header.rows)
		stopifnot(n >= 0)
		#	without header data the first row still gives the plots
		n <- max(n, 1)
	}
	if (!vertical & missing(width)) {
		stop("must define width if vertical = FALSE")
	}

	#	output filename
	f <- sub("\\.csv$", ".txt", x, ignore.case = TRUE)
	if (f == x) {
		stop("x must have file extension csv", call. = FALSE)
	}
	if (file.exists(f) & !overwrite) {
		stop("output file with txt extension exits:\n", f,
			"\nuse overwrite = TRUE", call. = FALSE)
	}

	#	read file
	x <- read.csv(x, sep = sep, colClasses = "character", header = FALSE, ...)
	x <- unname(as.matrix(x))
	x[is.na(x)] <- ""
	if (nrow(x) <= n) {
		stop("found no species below ", n, " header row(s)", call. = FALSE)
	}

	if (!missing(merge.cols)) {
		j <- as.integer(merge.cols)
		#	a single number gives the last of the columns to merge
		if (length(j) == 1) j <- seq_len(j)
		stopifnot(j >= 1, j <= ncol(x))
		if (length(j) > 1) x <- .merge(x, j, n)
	}
	if (ncol(x) < 2) {
		stop("found only a single column, check argument sep", call. = FALSE)
	}

	#	header and taxa block
	h <- x[  seq_len(n), , drop = FALSE ]
	v <- x[ -seq_len(n), , drop = FALSE ]

	#	width of first column, the species names
	w <- max(nchar(x)) + 1

	#	transform header
	if (vertical) h <- .vertical(h)

	#	there may be empty rows separating blocks?
	b <- v[ , 1 ] == ""
	v[ v == "" ] <- "."
	v[ b, ] <- ""

	#	combine with header, result (r) to be returned by function
	r <- rbind(h, v)

	#	columns run into each other if values are too wide
	test <- max(nchar(r[, -1]))
	if (vertical & test > width | !vertical & test >= width) {
		warning("values with up to ", test, " characters do not fit width = ", width,
			call. = FALSE)
	}

	#	format width of first and remaining columns
	t <- r
	t[, 1] <- str_pad(t[, 1], width = w, side = "right")
	t[, -1] <- str_pad(t[, -1], width = width, side = "left")

	#	save matrix as text
	writeLines(apply(t, 1, paste0, collapse = ""), f)

	#	return matrix
	return(as.data.frame(r, stringsAsFactors = FALSE))
}

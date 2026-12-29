replaceTaxon <- function (x, y, z, schema = c("taxon", "abbr"), col, row = NULL, file, keywords = FALSE, overwrite = FALSE) {

	stopifnot(inherits(x, "character"))
	stopifnot(is.data.frame(y), is.data.frame(z))
	stopifnot(ncol(y) >= 2)
	if (!all(schema %in% names(z)))
		stop("need to find schema columns")

	if (missing(col))
		stop("need width (number of chars) for taxa block")

	if (!missing(file)) {
		if (file.exists(file) & !overwrite)
			stop("output file exits:\n", file,
				"\nuse overwrite = TRUE", call. = FALSE)
	}

	#	an unedited result of linktaxa() starts with column penalty
	j <- c("taxon", "matched.taxon")
	if (!all(j %in% names(y))) j <- 1:2
	from <- str_trim(y[[ j[1] ]])
	to <- z[[ schema[2] ]][ match(y[[ j[2] ]], z[[ schema[1] ]]) ]

	#	break apart
	x <- splitArray(x, col = col, row = row)

	#	taxa block
	if (!is.null(row)) {
		h <- str_trim(x[[1]][[1]]) # header variables
		t <- str_trim(x[[1]][[2]]) # taxa
		v <- x[[2]][[1]]           # header values
		a <- x[[2]][[2]]           # abundances
	} else {
		h <- character(0)
		t <- str_trim(x[[1]])
		v <- x[[2]]
	}

	#	layers may be assigned with @
	l <- ifelse(grepl("@", t, fixed = TRUE), sub("^[^@]*", "", t), "")
	t <- str_trim(sub("@.*$", "", t))

	#	replace complete names only, otherwise "Abies" also matches "Abies alba"
	r <- to[ match(t, from) ]
	i <- is.na(r) & t != "" & !(t %in% .KEYWORDS)
	if (any(i))
		warning("no replacement found for: ",
			paste(unique(t[i]), collapse = ", "), call. = FALSE)
	t <- ifelse(is.na(r), t, r)

	#	align layers
	i <- l != ""
	if (any(i)) t[i] <- paste0(str_pad(t[i], width = max(nchar(t[i])), side = "right"), l[i])

	#	minimal indent of taxa (and header) block
	w <- max(nchar(c(t, h)))
	t <- str_pad(t, width = w, side = "right")
	h <- str_pad(h, width = w, side = "right")

	#	assemble
	if (!is.null(row)) {
		if (keywords) {
			k <- .KEYWORDS
			r <- c(paste(c(k[1], h, k[2]), c("", v, "")),
				   paste(c(k[3], t, k[4]), c("", a, "")))
		} else {
			r <- paste(c(h, t), c(v, a))
		}
	} else {
		r <- paste(t, v)
	}
	#	set empty lines
	r <- gsub("[[:space:]]*$", "", r)

	#	write file
	if (!missing(file)) {
		writeLines(r, file)
	}
	return(r)
}

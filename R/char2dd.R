#	must avoid non-ASCII character, degree sign is "\u00B0"

char2dd <- function (x, chd = "\u00B0", chm = "\"", chs = "\"\"", NS = TRUE) {
	n <- length(x)
	x <- gsub("^\\s+|\\s+$", "", x)      # trim both ends, instantly convert to character
	x <- gsub(",", ".", x, fixed = TRUE) # decimals
	x[x == ""] <- NA

	#	a hemisphere letter overrides argument NS
	h <- sub("^.*[^NSEW]", "", x)
	x <- sub("\\s*[NSEW]$", "", x)

	x <- gsub(chd, "d", x, fixed = TRUE) # degree
	#	seconds first, because the terminator may consist of doubled minute characters
	x <- gsub(chs, "s", x, fixed = TRUE) # seconds
	x <- gsub(chm, "m", x, fixed = TRUE) # minutes
	x <- gsub("\\s+", "", x)

	#	decimal degrees, or degrees followed by optional minutes and seconds
	num <- "([0-9]+\\.?[0-9]*)"
	dd <- paste0("^[+-]?", num, "d?$")
	dms <- paste0("^([+-]?)", num, "d(", num, "m)?(", num, "s)?$")

	r <- rep(NA_real_, n)
	i <- grepl(dd, x)
	r[i] <- as.numeric(sub("d$", "", x[i]))

	j <- !i & grepl(dms, x)
	if (any(j)) {
		part <- function (k) {
			p <- as.numeric(sub(dms, paste0("\\", k), x[j]))
			ifelse(is.na(p), 0, p)
		}
		r[j] <- part(2) + part(4) / 60 + part(6) / 3600
		s <- grepl("^-", x[j])
		r[j][s] <- -r[j][s]
	}

	#	south and west are negative
	s <- !is.na(h) & h %in% c("S", "W") & !is.na(r)
	r[s] <- -abs(r[s])

	#	coordinates out of range
	l <- ifelse(is.na(h) | h == "", ifelse(NS, 90, 180), ifelse(h %in% c("N", "S"), 90, 180))
	test <- !is.na(r) & abs(r) > l
	if (any(test)) {
		warning("coordinates out of range: ", paste(r[test], collapse = ", "), call. = FALSE)
	}
	test <- !is.na(x) & is.na(r)
	if (any(test)) {
		warning("can not convert element(s) ", paste(which(test), collapse = ", "),
			", returning NA", call. = FALSE)
	}
	return(r)
}

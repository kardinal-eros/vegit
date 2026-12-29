turbovegLayers <- function (x, no.layer = "0l") {
	stopifnot(inherits(x, "Vegsoup"))
	l1 <- 0:9
	l2 <- c(no.layer,
		"tl1", "tl2", "tl3",
		"sl1", "sl2",
		"hl", "jl", "sl",
		"ml")

	l <- layers(x)
	i <- match(l, l1)
	#	layers() drops all species on layers that are NA
	if (any(is.na(i)))
		stop("not a Turboveg layer code (0 to 9): ",
			paste(l[is.na(i)], collapse = ", "), call. = FALSE)

	return(layers(x, collapse = l2[i]))
}

combineSensuLato <- function (x) {
	stopifnot(inherits(x, "Vegsoup"))
	l <- groupSensuLato(taxon(x))
	#	nothing to combine
	if (length(l) == 0) return(x)

	#	rather very slow
	pb <- txtProgressBar(min = 0, max = length(l),
		char = ".", width = 45, style = 3)
	on.exit(close(pb))
	for (i in seq_along(l)) {
		x <- combine(x, list(from = l[[ i ]], to = names(l)[ i ]))
		setTxtProgressBar(pb, i)
	}
	return(x)
}

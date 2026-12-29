checkProject <- function (path, z, sep = ",") {
	files <- c("species.csv", "sites wide.csv", "references.bib", "MakeVegsoup.R")
	p <- .projects(path, files)
	r <- NULL

	for (i in p) {
		add <- function (file, problem, values = "") {
			values <- unique(values)
			r <<- rbind(r, data.frame(project = basename(i), file = file, problem = problem,
				n = length(values),
				values = paste(values, collapse = ", "), stringsAsFactors = FALSE))
		}

		#	literature data may come in other files than species.csv
		test <- file.exists(file.path(i, files))
		names(test) <- files
		if (!test["species.csv"]) test["sites wide.csv"] <- TRUE
		for (f in setdiff(files[!test], "species.csv")) add(f, "file is missing")
		if (!test["species.csv"]) next

		s <- .readCsv(file.path(i, "species.csv"), sep)
		#	the first four columns are used by package vegsoup
		key <- c("plot", "abbr", "layer")
		j <- setdiff(key, names(s))
		if (length(j) > 0) {
			add("species.csv", "column is missing", j)
			next
		}
		j <- key
		cov <- intersect(c("cov", "cover"), names(s))
		if (length(cov) == 0) add("species.csv", "column is missing", "cov") else j <- c(j, cov[1])

		#	row numbers as seen in a text editor or spreadsheet
		for (k in j) {
			test <- str_trim(s[[k]]) == ""
			if (any(test)) add("species.csv", paste("empty cells in column", k), which(test) + 1)
		}
		test <- duplicated(s[key]) & s$abbr != ""
		if (any(test)) {
			add("species.csv", "duplicated species in plot",
				paste0(s$plot, ": ", s$abbr, "@", s$layer)[test])
		}
		if (!missing(z)) {
			#	package vegsoup compares abbreviations after make.names()
			test <- !make.names(s$abbr) %in% make.names(z$abbr) & str_trim(s$abbr) != ""
			if (any(test)) add("species.csv", "abbr not in reference list", s$abbr[test])
		}

		f <- file.path(i, "sites wide.csv")
		if (!file.exists(f)) next
		y <- .readCsv(f, sep)
		if (!"plot" %in% names(y)) {
			add("sites wide.csv", "column is missing", "plot")
			next
		}
		test <- duplicated(y$plot)
		if (any(test)) add("sites wide.csv", "duplicated plots", y$plot[test])
		test <- setdiff(s$plot, y$plot)
		if (length(test) > 0) add("sites wide.csv", "plots without sites data", test)
		test <- setdiff(y$plot, s$plot)
		if (length(test) > 0) add("species.csv", "plots without species", test)
	}

	if (is.null(r)) {
		r <- data.frame(project = character(0), file = character(0), problem = character(0),
			n = integer(0), values = character(0), stringsAsFactors = FALSE)
	}
	return(r)
}

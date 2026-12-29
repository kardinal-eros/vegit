#	quote only where needed, as in the files of vegsoup-data
.quote <-
function (x, sep) {
	i <- grepl("[\"\r\n]", x) | grepl(sep, x, fixed = TRUE)
	x[i] <- paste0("\"", gsub("\"", "\"\"", x[i], fixed = TRUE), "\"")
	return(x)
}

#	read all cells as character, also "NA"
.readCsv <-
function (file, sep) {
	read.csv(file, sep = sep, colClasses = "character", na.strings = character(0),
		check.names = FALSE, encoding = "UTF-8")
}

#	path may be a single project or a folder with projects
.projects <-
function (path, file = "species.csv") {
	test <- !dir.exists(path)
	if (any(test))
		stop("folder does not exist: ", paste(path[test], collapse = ", "), call. = FALSE)

	r <- lapply(path, function (x) {
		if (any(file.exists(file.path(x, file)))) return(x)
		x <- list.dirs(x, recursive = FALSE)
		x <- x[!grepl("^\\.", basename(x))]
		x[vapply(x, function (y) any(file.exists(file.path(y, file))), NA)]
	})
	return(unique(unlist(r)))
}

replaceAbbr <- function (x, y, path, z, run = FALSE, file = "species.csv", sep = ",") {
	stopifnot(is.character(x), is.character(y), length(x) == length(y))
	x <- str_trim(x)
	y <- str_trim(y)
	if (any(is.na(c(x, y))) | any(c(x, y) == ""))
		stop("empty abbreviations not allowed", call. = FALSE)
	if (any(duplicated(x)))
		stop("duplicates found in x: ", paste(unique(x[duplicated(x)]), collapse = ", "), call. = FALSE)
	if (!missing(z)) {
		test <- setdiff(y, z$abbr)
		if (length(test) > 0)
			stop("not in reference list: ", paste(test, collapse = ", "), call. = FALSE)
	}

	r <- NULL
	out <- list()
	for (i in .projects(path, file)) {
		f <- file.path(i, file)
		s <- .readCsv(f, sep)
		if (!"abbr" %in% names(s)) {
			warning("skip ", f, ", it has no column abbr", call. = FALSE)
			next
		}

		#	all replacements refer to the original values, chains and swaps are safe
		m <- match(str_trim(s$abbr), x)
		j <- which(!is.na(m) & y[m] != x[m])
		if (length(j) == 0) next

		h <- "history" %in% names(s)
		if (!h) warning(f, " has no history column, changes are not recorded", call. = FALSE)

		#	change only the lines concerned, a line has to be a row
		l <- readLines(f, encoding = "UTF-8", warn = FALSE)
		k <- which(l != "")
		if (length(k) != nrow(s) + 1)
			stop("can not assign lines to rows, line breaks in cells of ", f, "?", call. = FALSE)

		n <- s[j, , drop = FALSE]
		if (h) {
			n$history <- str_trim(paste(n$history, "| Changed", x[m[j]], "To", y[m[j]],
				format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
		}
		n$abbr <- y[m[j]]
		l[k[j + 1]] <- do.call(paste, c(unname(lapply(n, .quote, sep = sep)), sep = sep))
		out[[f]] <- l

		#	new duplicates, two taxa become one
		key <- c("plot", "abbr", "layer")
		d <- rep(FALSE, nrow(s))
		if (all(key %in% names(s))) {
			new <- s[key]
			new$abbr[j] <- y[m[j]]
			d <- duplicated(new) | duplicated(new, fromLast = TRUE)
		}

		for (u in unique(m[j])) {
			r <- rbind(r, data.frame(project = basename(i), from = x[u], to = y[u],
				rows = sum(m[j] == u), duplicates = sum(d[j[m[j] == u]]),
				stringsAsFactors = FALSE))
		}
	}

	if (is.null(r)) {
		r <- data.frame(project = character(0), from = character(0), to = character(0),
			rows = integer(0), duplicates = integer(0), stringsAsFactors = FALSE)
	}

	#	write files only after all of them passed
	if (run) {
		for (f in names(out)) {
			#	keep line endings
			crlf <- any(readBin(f, "raw", file.size(f)) == as.raw(13))
			con <- file(f, "wb")
			writeLines(out[[f]], con, sep = ifelse(crlf, "\r\n", "\n"), useBytes = TRUE)
			close(con)
		}
	} else {
		if (nrow(r) > 0) message("nothing written, use run = TRUE to change files")
	}
	return(r)
}

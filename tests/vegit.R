library(vegit)
library(vegsoup)

error <- function (x) inherits(try(x, silent = TRUE), "try-error")
warns <- function (x) {
	r <- FALSE
	withCallingHandlers(x, warning = function (w) {
		r <<- TRUE
		invokeRestart("muffleWarning")
	})
	r
}

dir <- tempfile("vegit")
dir.create(dir)
csv <- file.path(dir, "a.csv")
txt <- file.path(dir, "a.txt")

###	char2dd
d <- "\u00b0"
x <- char2dd(c(paste0("47", d, "30\"15\"\""), "13,5", paste0("47", d)))
stopifnot(all.equal(x, c(47 + 30 / 60 + 15 / 3600, 13.5, 47)))
#	seconds given as doubled minutes
x <- char2dd(paste0("47", d, "30'15.5''"), chm = "'", chs = "''")
stopifnot(all.equal(x, 47 + 30 / 60 + 15.5 / 3600))
#	hemisphere
x <- char2dd(paste0("13", d, "30'", c("E", "W", " N", "S")), chm = "'", chs = "\"")
stopifnot(all.equal(x, c(13.5, -13.5, 13.5, -13.5)))
stopifnot(identical(char2dd(c("47.1", NA, "")), c(47.1, NA, NA)))
stopifnot(length(char2dd(character(0))) == 0)
stopifnot(warns(char2dd("abc")), warns(char2dd("95")), !warns(char2dd("95", NS = FALSE)))

###	csv2txt
writeLines(c("plot;9;10;11", "exp;N;SW;", "cov;5;70;100", ";;;",
	"Abies alba;1;.;+", "Picea abies;;2;r"), csv)
x <- csv2txt(csv, header.rows = 3)
stopifnot(identical(readLines(txt), c(
	"plot        011",
	"            901",
	"exp         NS.",
	"            .W.",
	"cov         001",
	"            070",
	"            500",
	"               ",
	"Abies alba  1.+",
	"Picea abies .2r")))
stopifnot(identical(dim(x), c(10L, 4L)))
#	do not overwrite
stopifnot(error(csv2txt(csv, header.rows = 3)))
#	never overwrite the source
stopifnot(error(csv2txt(txt, header.rows = 3, overwrite = TRUE)))

x <- csv2txt(csv, header.rows = 3, vertical = FALSE, width = 5, overwrite = TRUE)
stopifnot(identical(readLines(txt)[c(1, 5)], c(
	"plot            9   10   11",
	"Abies alba      1    .    +")))
stopifnot(warns(csv2txt(csv, header.rows = 3, vertical = FALSE, width = 3, overwrite = TRUE)))

#	plots only
writeLines(c("plot;1;2", "Abies alba;1;.", "Picea abies;2;"), csv)
x0 <- csv2txt(csv, header.rows = 0, overwrite = TRUE)
x1 <- csv2txt(csv, header.rows = 1, overwrite = TRUE)
stopifnot(identical(x0, x1), nrow(x0) == 3)
x0 <- csv2txt(csv, header.rows = 0, vertical = FALSE, width = 3, overwrite = TRUE)
stopifnot(identical(x0, x1))

#	merge layers, @ is aligned
writeLines(c("plot;;1;2", ";;;", "Abies alba;tl;1;.", "Poa;hl;2;"), csv)
x <- csv2txt(csv, header.rows = 1, merge.cols = 2, overwrite = TRUE)
stopifnot(identical(x[, 1], c("plot", "", "Abies alba@tl", "Poa       @hl")))
stopifnot(identical(x, csv2txt(csv, header.rows = 1, merge.cols = 1:2, overwrite = TRUE)))

#	decimals
writeLines(c("plot;1;2", "ph;5.5;7", "Poa;1;."), csv)
stopifnot(warns(csv2txt(csv, header.rows = 2, overwrite = TRUE)))

###	trimTaxon
writeLines(c("Abies alba;1", "Poa;2"), csv)
stopifnot(identical(trimTaxon(csv), c("Abies alba@hl", "Poa       @hl")))

###	extractTaxon, splitArray
x <- c("BEGIN HEAD", "plot        123", "END HEAD", "BEGIN TABLE",
	"Abies       1.+", "", "Abies alba  .2.", "END TABLE")
stopifnot(identical(extractTaxon(x, col = 12, row = 1), c("plot", "Abies", "blank", "Abies alba")))
stopifnot(identical(extractTaxon(x, col = 12, row = 5, blank = ""), c("Abies", "", "Abies alba")))
stopifnot(error(extractTaxon(x, col = 12, row = 9)))
s <- splitArray(x, col = 12, row = 5)
stopifnot(identical(s[[2]][[2]], c("1.+", "", ".2.", "")))
stopifnot(length(s[[1]][[1]]) == 4, error(splitArray(x, col = 12, row = 1)))

###	replaceTaxon
z <- data.frame(abbr = c("abie spec", "abie alba"), taxon = c("Abies sp.", "Abies alba"))
y <- data.frame(taxon = c("Abies", "Abies alba"), matched.taxon = c("Abies sp.", "Abies alba"))
#	"Abies" must not be replaced in "Abies alba"
r <- replaceTaxon(x[c(2, 5:7)], y, z, col = 12, row = 2, keywords = TRUE)
stopifnot(identical(r, c("BEGIN HEAD", "plot      123", "END HEAD",
	"BEGIN TABLE", "abie spec 1.+", "", "abie alba .2.", "END TABLE")))
#	other names of columns, result of linktaxa
zz <- data.frame(code = z$abbr, name = z$taxon)
yy <- data.frame(penalty = 0, y)
stopifnot(identical(r, replaceTaxon(x[c(2, 5:7)], yy, zz, schema = c("name", "code"),
	col = 12, row = 2, keywords = TRUE)))
#	keep names without a match
y$matched.taxon[1] <- NA
stopifnot(warns(r <- replaceTaxon(x[c(5, 7)], y, z, col = 12)))
stopifnot(identical(r, c("Abies     1.+", "abie alba .2.")))
#	layers
r <- replaceTaxon(c("Abies alba@tl 1", "Abies     @hl 2"),
	data.frame(c("Abies alba", "Abies"), z$taxon[2:1]), z, col = 13)
stopifnot(identical(r, c("abie alba@tl  1", "abie spec@hl  2")))

###	join
x <- data.frame(taxon = c("a", "b"), matched.taxon = c("Abies alba", "Abies sp."))
stopifnot(identical(join(x, z)$abbr, c("abie.alba", "abie.spec")))
stopifnot(identical(join(x, z, make.names = FALSE)$abbr, c("abie alba", "abie spec")))
stopifnot(error(join(rbind(x, x), z)), error(join(x, z[1, ])))
stopifnot(error(join(x, data.frame(a = 1))))
x$matched.taxon[1] <- NA
stopifnot(error(join(x, z)))

###	from csv to Vegsoup, compare with the original data
file.copy(system.file("extdata/dune.csv", package = "vegit"), dir)
z <- read.csv(system.file("extdata/dune-standard.csv", package = "vegit"))
x <- csv2txt(file.path(dir, "dune.csv"), header.rows = 2, merge.cols = 2, sep = ",", width = 2)
x <- readLines(file.path(dir, "dune.txt"))
xx <- extractTaxon(x, col = 24, row = 4)
xx <- xx[xx != "blank"]
y <- data.frame(taxon = xx, matched.taxon = xx)
z <- data.frame(abbr = make.names(xx), taxon = xx)
file <- file.path(dir, "dune taxon2standard.txt")
r <- replaceTaxon(x, y, z, col = 27, row = 4, keywords = TRUE, file = file)
v <- read.verbatim(file, "plot", layers = "@")
m <- matrix(as.numeric(gsub(".", "0", unclass(v), fixed = TRUE)), nrow(v))
data(dune, package = "vegan")
dune <- as.matrix(dune[order(as.numeric(rownames(dune))), ])
stopifnot(identical(dim(m), rev(dim(dune))))
#	names of species differ, but not their values
stopifnot(identical(sort(apply(m, 1, paste, collapse = "")),
	sort(unname(apply(dune, 2, paste, collapse = "")))))

###	turbovegLayers
data(windsfeld)
x <- updateVegsoup(windsfeld)
stopifnot(error(turbovegLayers(x)))
x6 <- layers(x, collapse = rep("6", length(layers(x))))
stopifnot(identical(layers(turbovegLayers(x6)), "hl"))

###	combineSensuLato
if (packageVersion("linktaxa") >= "0.1-4") {
	x <- combineSensuLato(x)
	stopifnot(length(linktaxa::groupSensuLato(taxon(x))) == 0)
	#	nothing left
	stopifnot(identical(combineSensuLato(x), x))
}

library(vegit)

error <- function (x) inherits(try(x, silent = TRUE), "try-error")

path <- tempfile("vegsoup-data")
p <- file.path(path, c("a dta", "b dta", "c1999"))
for (i in p) {
	dir.create(i, recursive = TRUE)
	file.create(file.path(i, c("references.bib", "MakeVegsoup.R")))
}
a <- c("plot,abbr,layer,cov,comment,history",
	"01,poa prat,hl,1,\"mown, \"\"grazed\"\"\",old",
	"01,poa angu,hl,2,NA,",
	"02,poa triv,hl,+,\"untouched\",",
	"02,poa prat prat,hl,+,m\u00e4hen,")
fa <- file.path(p[1], "species.csv")
fb <- file.path(p[2], "species.csv")
con <- file(fa, "wb"); writeLines(enc2utf8(a), con, sep = "\r\n", useBytes = TRUE); close(con)
writeLines(c("plot,abbr,layer", "01,abie alba,tl"), fb)
writeLines(c("plot,elevation", "01,500", "02,600"), file.path(p[1], "sites wide.csv"))

###	replaceAbbr
#	nothing written by default
m <- tools::md5sum(c(fa, fb))
r <- replaceAbbr("poa prat", "poa angu", path)
stopifnot(identical(m, tools::md5sum(c(fa, fb))))
stopifnot(nrow(r) == 1, r$project == "a dta", r$rows == 1, r$duplicates == 1)

#	swap, other lines and line endings are retained
r <- replaceAbbr(c("poa prat", "poa angu"), c("poa angu", "poa prat"), path, run = TRUE)
stopifnot(nrow(r) == 2, all(r$rows == 1), all(r$duplicates == 0))
b <- readLines(fa, encoding = "UTF-8")
stopifnot(identical(b[c(1, 4, 5)], a[c(1, 4, 5)]))
stopifnot(grepl("^01,poa angu,hl,1,\"mown, \"\"grazed\"\"\",old \\| Changed poa prat To poa angu [0-9: -]+$", b[2]))
stopifnot(grepl("^01,poa prat,hl,2,NA,\\| Changed poa angu To poa prat [0-9: -]+$", b[3]))
stopifnot(sum(readBin(fa, "raw", 1e4) == as.raw(13)) == 5)
stopifnot(identical(unname(m[2]), unname(tools::md5sum(fb))))

#	no match, not in reference list, wrong path
stopifnot(nrow(replaceAbbr("x", "y", path)) == 0)
stopifnot(error(replaceAbbr("poa triv", "y", path, z = data.frame(abbr = "poa triv"))))
stopifnot(error(replaceAbbr("poa triv", "y", file.path(path, "d"))))
stopifnot(error(replaceAbbr("poa triv", c("x", "y"), path)))

###	checkProject
z <- data.frame(abbr = c("poa prat", "poa angu", "poa triv", "poa prat prat"))
#	a single project without problems, literature data without species.csv
stopifnot(nrow(checkProject(p[1], z)) == 0, nrow(checkProject(p[3], z)) == 0)

r <- checkProject(path, z)
stopifnot(all(r$project == "b dta"))
stopifnot(identical(r$problem, c("file is missing", "column is missing", "abbr not in reference list")))
stopifnot(identical(r$file[1], "sites wide.csv"), identical(r$values[2:3], c("cov", "abie alba")))
stopifnot(nrow(checkProject(path)) == 2)

writeLines(c("plot,abbr,layer,cover", "01,poa prat,hl,1", "01,poa prat,hl,+", "03,poa triv,hl,"), fb)
writeLines(c("plot,elevation", "01,500", "01,500", "02,600"), file.path(p[2], "sites wide.csv"))
unlink(file.path(p[2], "references.bib"))
r <- checkProject(p[2], z)
r <- setNames(r$values, r$problem)
stopifnot(length(r) == 6)
stopifnot(r["empty cells in column cover"] == "4")
stopifnot(r["duplicated species in plot"] == "01: poa prat@hl")
stopifnot(r["duplicated plots"] == "01")
stopifnot(r["plots without sites data"] == "03", r["plots without species"] == "02")

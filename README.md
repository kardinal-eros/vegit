vegit
=====

Build status
------------

[![R-CMD-check](https://github.com/kardinal-eros/vegit/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kardinal-eros/vegit/actions/workflows/R-CMD-check.yaml)
<!-- [![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/vegit)](http://cran.r-project.org/package=vegit) -->

These are utility functions to maintain, extend and create data inside and for the [**vegsoup-data** repository](https://github.com/kardinal-eros/vegsoup-data). The package is closely related to the [**vegsoup** *R*-package](https://github.com/kardinal-eros/vegsoup) and contains functions that are not – and will (maybe) never be – part of that package.

Installation
------------

You may directly install the package from GitHub using the below set of commands. The packages [vegsoup](https://github.com/kardinal-eros/vegsoup) and [linktaxa](https://github.com/kardinal-eros/linktaxa) are installed along with it.

```R
# if not already installed
install.packages("devtools")

library(devtools)

install_github("kardinal-eros/vegit", build_vignettes = TRUE)

library(vegit)
```

Functionality
-------------

Digitize printed vegetation tables, especially with regard to the `read.verbatim` function supplied by the *vegsoup* package:

+ `csv2txt` turns a csv file, e.g. from OCR software, into a monospaced text table
+ `extractTaxon` gets the species names from a text table
+ `replaceTaxon` replaces species names with the abbreviations of a reference list
+ `splitArray` splits a text table into species and abundances
+ `trimTaxon` gets species names from a csv file and adds a layer

Taxonomy, coordinates and layers:

+ `join` helps in joining taxonomic reference lists
+ `combineSensuLato` pools taxa with their *s.lat.* taxon
+ `char2dd` helps in converting coordinate formats
+ `turbovegLayers` translates the layer codes of Turboveg

Maintain the project folders of *vegsoup-data*:

+ `checkProject` searches projects for missing files, unknown abbreviations, duplicates and plots without data
+ `replaceAbbr` replaces abbreviations in all projects and records the changes

Usage
-----

From a csv file to a table that `read.verbatim` understands:

```R
# writes table.txt
csv2txt("table.csv", header.rows = 2, sep = ",")
x <- readLines("table.txt")

# match species with a reference list z, edit the result
y <- linktaxa::linktaxa(extractTaxon(x, col = 30, row = 4), z$taxon, order = FALSE)

# replace names with abbreviations
replaceTaxon(x, y, z, col = 30, row = 4, keywords = TRUE, file = "table taxon2standard.txt")
```

Check a local copy of *vegsoup-data* and replace an abbreviation in all projects:

```R
checkProject("~/Documents/vegsoup-data", z)

# only shows what would change
replaceAbbr("poa prat", "poa angu", "~/Documents/vegsoup-data")

# change files
replaceAbbr("poa prat", "poa angu", "~/Documents/vegsoup-data", run = TRUE)
```

See `vignette("vegit")` for a complete example with the Dune Meadow data.

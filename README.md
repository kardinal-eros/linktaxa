linktaxa
========

Build status
------------

[![R-CMD-check](https://github.com/kardinal-eros/linktaxa/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kardinal-eros/linktaxa/actions/workflows/R-CMD-check.yaml)
<!-- [![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/linktaxa)](http://cran.r-project.org/package=linktaxa) -->

About
-----

Link two related, but not necessarily identical lists of scientific species names. The main function `linktaxa` takes two character vectors of taxon names and performs an exhaustive search for possible analogs, using approximate string matching. It copes with spelling errors and with different notations such as *s.str.*, *s.lat.* and *ssp.* The package further provides tools to accommodate various tasks on species names.

Installation
------------

You may directly install the package from GitHub using the below set of commands.

```R
# if not already installed
install.packages("devtools")

library(devtools)

install_github("kardinal-eros/linktaxa")

library(linktaxa)
```

Usage
-----

```R
x <- c("Dryas octopetala", "Carex curvulla", "Festuca rubra ssp. rubra",
	"Leontodon hispidus s.lat.", "Silene vulgaris")

# the reference list
y <- c("Dryas octopetala", "Carex curvula", "Festuca rubra s.str.", "Festuca rubra",
	"Leontodon hispidus", "Silene vulgaris s.lat.", "Silene acaulis")

linktaxa(x, y)
```

```
  penalty                     taxon        matched.taxon                 guess1
1       2            Carex curvulla                 <NA>          Carex curvula
2       2           Silene vulgaris                 <NA> Silene vulgaris s.lat.
3       1  Festuca rubra ssp. rubra Festuca rubra s.str.          Festuca rubra
4       0          Dryas octopetala     Dryas octopetala                   <NA>
5       0 Leontodon hispidus s.lat.   Leontodon hispidus                   <NA>
```

A `penalty` of zero is a good match. The higher the penalty, the more a match needs attention, and these taxa come first (use `order = FALSE` to keep the order of `x`). If there is no `matched.taxon`, the candidates are given as `guess1`, `guess2` and so on.

Usually the result is written to a csv file, where missing matches are filled in by hand:

```R
linktaxa(x, y, file = "taxon2standard.csv")
```

The package [vegit](https://github.com/kardinal-eros/vegit) uses such a table to replace the species names in a digitized vegetation table, see `vignette("vegit")` there for a complete example.

Functionality
-------------

Link species lists:

+ `linktaxa` links two lists and returns or writes a table of matches
+ `seekTaxon`, `seekTaxa` search for a single or several taxa
+ `judgePenalty`, `queuePenalty`, `relaxPenalty`, `zeroPenalty` rate and order the matches
+ `compareGenus` compares the genera of two vectors

Test and modify taxon names:

+ `isSensuLato`, `isSubspecies`, `isHybrid`, `isAffinis` and others test the type of a name, `isWhat` tests all of them
+ `stripAll`, `stripSensuLato`, `stripSensuStricto`, `stripAffinis` remove additions such as *s.lat.* or *cf.*
+ `addSensuStricto`, `asSensuStricto`, `expandSensuStricto` deal with *s.str.*, e.g. *Festuca rubra s.str.* becomes *Festuca rubra ssp. rubra*
+ `dropIntraspecific`, `pruneSpecies`, `pruneGenus` shorten names to species or genus
+ `groupSensuLato` finds taxa that can be pooled under a *s.lat.* taxon

Example data are available with `data(taxa)`.

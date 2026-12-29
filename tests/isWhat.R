library(linktaxa)

#	class() of a matrix has length 2 since R 4.0
x <- c("Quercus pubescens s.lat.", "Quercus pubescens ssp. pubescens",
	"Quercus pubescens ssp. lanuginosa", "Quercus robur")
r <- isWhat(x)
stopifnot(identical(dim(r), c(4L, 11L)))
stopifnot(identical(unname(unlist(r[, "isSensuLato"])), c(TRUE, FALSE, FALSE, FALSE)))
stopifnot(identical(unname(unlist(r[, "isSensuStrictoSubspecies"])), c(FALSE, TRUE, FALSE, FALSE)))
#	only one element is TRUE
stopifnot(identical(unname(unlist(r[, "isSubspecies"])), c(FALSE, FALSE, TRUE, FALSE)))

r <- groupSensuLato(x)
stopifnot(identical(names(r), "Quercus pubescens s.lat."))
stopifnot(length(r[[1]]) == 3)

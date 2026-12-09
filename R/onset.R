# Built-in onset rule. Age 0 never has merchantable volume.
.ageThreshold <- function(x, tables, minMerchAge) {
  x$age >= minMerchAge & x$age > 0
}

.onLoad <- function(libname, pkgname) {
  # The only load-time registration: the built-in onset rule.
  .registry$onset <- list(ageThreshold = .ageThreshold)
  invisible()
}

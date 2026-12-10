# Built-in onset rule. Age 0 never has merchantable volume.
.ageThreshold <- function(x, tables, minMerchAge) {
  x$age >= minMerchAge & x$age > 0
}

.onLoad <- function(libname, pkgname) {
  # Load-time registrations: the built-in onset rule, then the Boudewyn family (boudewyn.R).
  .registry$onset <- list(ageThreshold = .ageThreshold)
  .registerBoudewyn()
  invisible()
}

#' Stand biomass from merchantable volume
#'
#' Converts merchantable volume (m3/ha, on the basis of the fitted model; see [merchVolume()]) to
#' aboveground biomass and its components (t/ha) with a registered `"toBiomass"` method (see [registerMerchVolumeMethod()]). The method is a
#' whole-chain function `function(x, tables)` returning a `data.table` with `AGB`, `stem`,
#' `merchStem`, `bark`, `branches`, `foliage`.
#'
#' Shared rules: `vol` <= 0 gives 0 for every component; `NA` `vol` gives `NA` with a warning. The
#' method is called only for rows with `vol` > 0, in input order. A result with the wrong length, or
#' with negative or non-finite values, is an error naming the method. The method receives the rows
#' with volume in input order and must return its rows in that order (see the *Row alignment* section
#' of [merchVolume()]; the hidden `.mvRow` guard applies here too). A method of direction
#' `"toVolume"` is rejected. `paramVersion` is filled as for [merchVolume()].
#'
#' @param x A `data.table` with `vol` (m3/ha, merchantable, on the basis of the fitted model), `canfi_species`, `juris_id`,
#'   `ecozone`.
#' @param method A registered `"toBiomass"` method name, a method list with
#'   `direction = "toBiomass"`, or a bare function with `attr(fun, "direction") <- "toBiomass"`.
#' @param tables Table sets passed to the method (or `NULL`).
#' @return `x` (a copy, input order kept) plus `AGB`, `stem`, `merchStem`, `bark`, `branches`,
#'   `foliage` (t/ha), `method`, `paramVersion`.
#' @export
standBiomass <- function(x, method = "boudewynForward", tables = NULL) {
  x <- .checkInput(x, c("vol", "canfi_species", "juris_id", "ecozone"))
  if (!.isSingleMethod(method) && !(is.character(method) && length(method) == 1L))
    stop("`method` must be a single method.", call. = FALSE)
  m <- merchVolumeMethod(method)
  .checkDirection(m, "toBiomass", "standBiomass")
  n <- nrow(x)
  vol <- x$vol
  if (anyNA(vol))
    warning(sprintf("%d NA value(s) in `vol` give NA biomass.", sum(is.na(vol))), call. = FALSE)
  cols <- c("AGB", "stem", "merchStem", "bark", "branches", "foliage")
  res <- lapply(stats::setNames(nm = cols), function(cc) {
    v <- numeric(n); v[is.na(vol)] <- NA_real_; v
  })
  idx <- which(!is.na(vol) & vol > 0)
  k <- length(idx)
  if (k > 0L) {
    xs <- .subsetRows(x, idx)
    data.table::set(xs, j = ".mvRow", value = seq_len(k))
    chainOut <- .alignRows(m$chain(xs, tables), k, m)
    .checkChainTable(chainOut, k, cols, m)
    for (cc in cols) {
      .checkOutput(chainOut[[cc]], k, sprintf("`%s`", cc), m)
      res[[cc]][idx] <- chainOut[[cc]]
    }
  }
  out <- data.table::copy(x)
  for (cc in cols) data.table::set(out, j = cc, value = res[[cc]])
  data.table::set(out, j = "method", value = rep(m$name, n))
  data.table::set(out, j = "paramVersion", value = rep(.paramVersionOf(m, tables), n))
  out[]
}

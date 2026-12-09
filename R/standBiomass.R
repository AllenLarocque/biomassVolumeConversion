#' Stand biomass from merchantable volume
#'
#' Converts gross merchantable volume (m3/ha) to aboveground biomass and its components (t/ha) with
#' a registered `"toBiomass"` method (see [registerMerchVolumeMethod()]). The method is a
#' whole-chain function `function(x, tables)` returning a `data.table` with `AGB`, `stem`,
#' `merchStem`, `bark`, `branches`, `foliage`.
#'
#' Shared rules: `vol` <= 0 gives 0 for every component; `NA` `vol` gives `NA` with a warning. The
#' method is called only for rows with `vol` > 0, in input order. A result with the wrong length, or
#' with negative or non-finite values, is an error naming the method. A method of direction
#' `"toVolume"` is rejected. `paramVersion` is filled as for [merchVolume()].
#'
#' @param x A `data.table` with `vol` (m3/ha, gross merchantable), `canfi_species`, `juris_id`,
#'   `ecozone`.
#' @param method A registered `"toBiomass"` method name, a method list with
#'   `direction = "toBiomass"`, or a bare function with `attr(fun, "direction") <- "toBiomass"`.
#' @param tables Table sets passed to the method (or `NULL`).
#' @return `x` (a copy, input order kept) plus `AGB`, `stem`, `merchStem`, `bark`, `branches`,
#'   `foliage` (t/ha), `method`, `paramVersion`.
#' @export
standBiomass <- function(x, method = "boudewynForward", tables = NULL) {
  x <- .checkInput(x, c("vol", "canfi_species", "juris_id", "ecozone"))
  if (!is.function(method) && !(is.list(method) && "chain" %in% names(method)) &&
      length(method) != 1L)
    stop("`method` must be a single method.", call. = FALSE)
  m <- merchVolumeMethod(method)
  .checkDirection(m, "toBiomass", "standBiomass")
  n <- nrow(x)
  vol <- x$vol
  if (anyNA(vol))
    warning(sprintf("Method '%s': %d NA value(s) in `vol` give NA biomass.", m$name, sum(is.na(vol))),
            call. = FALSE)
  cols <- c("AGB", "stem", "merchStem", "bark", "branches", "foliage")
  res <- stats::setNames(rep(list(numeric(n)), length(cols)), cols)
  res <- lapply(res, function(v) { v[is.na(vol)] <- NA_real_; v })
  use <- !is.na(vol) & vol > 0
  k <- sum(use)
  if (k > 0L) {
    out <- m$chain(data.table::copy(x[use]), tables)
    .checkChainTable(out, k, cols, m)
    for (cc in cols) {
      .checkOutput(out[[cc]], k, sprintf("`%s`", cc), m)
      res[[cc]][use] <- out[[cc]]
    }
  }
  out <- data.table::copy(x)
  for (cc in cols) data.table::set(out, j = cc, value = res[[cc]])
  out[, `:=`(method = m$name, paramVersion = .paramVersionOf(m, tables))]
  out[]
}

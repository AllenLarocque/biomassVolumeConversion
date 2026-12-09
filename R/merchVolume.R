#' Merchantable volume from stand biomass
#'
#' Converts aboveground biomass (t/ha) to gross merchantable volume (m3/ha) with a registered
#' method (see [registerMerchVolumeMethod()]).
#'
#' @section Shared rules:
#' These apply around every method. Required columns are checked first. `AGB` <= 0 gives volume 0.
#' `NA` `AGB` gives volume 0 with a warning. The method's onset rule decides which rows have any
#' merchantable volume; the rest get 0 and the method's functions are not called for them (the
#' onset is applied by `merchVolume()` before any method runs, and `minMerchAge` reaches only the
#' onset rule). A method result with the wrong length, or with negative or non-finite `vol`, is an
#' error naming the method. Whole-chain functions and stage functions are called with `(x, tables)`
#' for the rows that have volume, in input order.
#'
#' @section paramVersion:
#' A method declares the table sets it uses (`tables = <names>`, on the method or on its registered
#' stages). `paramVersion` is taken from `attr(tables, "paramVersion")[[set]]` for those sets (several
#' distinct values are joined with `"; "`), and is `NA_character_` when `tables` has no such
#' attribute or the method declares no sets. Loading tables and setting the attribute is not part
#' of this package skeleton.
#'
#' @param x A `data.table` with one row per point: `AGB` (t/ha, total aboveground biomass of one
#'   species), `age`, `canfi_species`, `juris_id`, `ecozone`. Mixed stands are one row per species;
#'   the caller sums volumes.
#' @param method A registered method name, a method list, a bare function (a whole-chain method
#'   `function(x, tables)`), or a vector or list of these. More than one method is comparison mode:
#'   one block of rows per method, in the order given.
#' @param tables Table sets passed to the methods (or `NULL`).
#' @param minMerchAge Minimum age for merchantable volume, passed to the onset rule.
#' @param intermediates Also return `stem` and `merchStem` (t/ha)?
#' @return `x` (a copy, input order kept) plus `vol` (m3/ha), `lowConfidence` (logical), `method`
#'   (the registered name, or the label of an unregistered method), `paramVersion`; with
#'   `intermediates`, also `stem` and `merchStem`.
#' @export
merchVolume <- function(x, method = "boudewynSplit", tables = NULL, minMerchAge = 15L,
                        intermediates = FALSE) {
  x <- .checkInput(x, c("AGB", "age", "canfi_species", "juris_id", "ecozone"))
  methods <- .resolveMethods(method)
  for (m in methods) .checkDirection(m, "toVolume", "merchVolume")
  blocks <- lapply(methods, .merchVolumeOne, x = x, tables = tables, minMerchAge = minMerchAge,
                   intermediates = intermediates)
  if (length(blocks) == 1L) blocks[[1L]] else data.table::rbindlist(blocks, use.names = TRUE)
}

.merchVolumeOne <- function(m, x, tables, minMerchAge, intermediates) {
  n <- nrow(x)
  AGB <- x$AGB
  if (anyNA(AGB)) {
    warning(sprintf("Method '%s': %d NA value(s) in `AGB` set to 0 volume.", m$name, sum(is.na(AGB))),
            call. = FALSE)
    AGB[is.na(AGB)] <- 0
  }
  onset <- if (is.character(m$onset)) .registry$onset[[m$onset]] else m$onset
  has <- onset(x, tables, minMerchAge)
  if (!is.logical(has) || length(has) != n)
    stop(sprintf("Method '%s': the onset rule must return a logical of length %d.", m$name, n),
         call. = FALSE)
  if (anyNA(has)) {
    warning(sprintf("Method '%s': the onset rule gave NA for %d row(s); they get 0 volume.",
                    m$name, sum(is.na(has))), call. = FALSE)
    has[is.na(has)] <- FALSE
  }
  use <- has & AGB > 0

  vol <- stem <- merchStem <- numeric(n)
  low <- logical(n)
  k <- sum(use)
  if (k > 0L) {
    xs <- data.table::copy(x[use])
    data.table::set(xs, j = "AGB", value = AGB[use])
    if (!is.null(m$chain)) {
      res <- m$chain(xs, tables)
      .checkChainTable(res, k, c("vol", "lowConfidence", "stem", "merchStem"), m)
      .checkOutput(res$vol, k, "`vol`", m)
      .checkOutput(res$stem, k, "`stem`", m)
      .checkOutput(res$merchStem, k, "`merchStem`", m)
      vol[use] <- res$vol; stem[use] <- res$stem; merchStem[use] <- res$merchStem
      low[use] <- .lowFlag(res$lowConfidence, k, m)
    } else {
      fun <- function(s) if (is.character(m$stages[[s]])) .registry[[s]][[m$stages[[s]]]] else m$stages[[s]]
      st <- fun("stem")(xs, tables)
      .checkOutput(st, k, "stem stage output", m)
      ms <- fun("merch")(st, xs, tables)
      .checkOutput(ms, k, "merch stage output", m)
      vres <- fun("volume")(ms, xs, tables)
      .checkChainTable(vres, k, c("vol", "lowConfidence"), m)
      .checkOutput(vres$vol, k, "`vol`", m)
      flags <- .lowFlag(vres$lowConfidence, k, m)
      flags <- flags | .lowFlag(attr(st, "lowConfidence"), k, m) |
        .lowFlag(attr(ms, "lowConfidence"), k, m)
      vol[use] <- vres$vol; stem[use] <- st; merchStem[use] <- ms
      low[use] <- flags
    }
  }
  out <- data.table::copy(x)
  out[, `:=`(vol = vol, lowConfidence = low, method = m$name,
             paramVersion = .paramVersionOf(m, tables))]
  if (intermediates) out[, `:=`(stem = stem, merchStem = merchStem)]
  out[]
}

# A missing flag counts as FALSE; a flag of the wrong length is an error.
.lowFlag <- function(f, n, m) {
  if (is.null(f)) return(rep(FALSE, n))
  if (length(f) != n)
    stop(sprintf("Method '%s': `lowConfidence` has length %d, expected %d.", m$name, length(f), n),
         call. = FALSE)
  f <- as.logical(f)
  f[is.na(f)] <- FALSE
  f
}

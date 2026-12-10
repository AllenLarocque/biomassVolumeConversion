#' Merchantable volume from stand biomass
#'
#' Converts aboveground biomass (t/ha) to merchantable volume (m3/ha) with a registered method. The
#' volume is on the basis of the fitted model: for the Boudewyn family, gross merchantable volume
#' as the 2007 report describes it, except net for its published BC fits (the basis of the current,
#' refitted NFI tables is undocumented). For methods, see [registerMerchVolumeMethod()].
#'
#' @section Shared rules:
#' These apply around every method. Required columns are checked first. `AGB` <= 0 gives volume 0.
#' `NA` `AGB` gives volume 0 with a warning. The method's onset rule decides which rows have any
#' merchantable volume; the rest get 0 and the method's functions are not called for them (the
#' onset is applied by `merchVolume()` before any method runs, and `minMerchAge` reaches only the
#' onset rule). An onset rule that returns `NA` for a row gives that row volume 0, with a warning.
#' A method result with the wrong length, or with negative or non-finite `vol`, is an
#' error naming the method. In comparison mode, warnings about the input (`NA` `AGB`, `NA` onset)
#' are given once per call, not once per method.
#'
#' @section Comparison mode:
#' With more than one method, the result stacks one block of rows per method, in the order given.
#' The method names (the `method` column) must be distinct: two methods with the same name, such as
#' two bare functions both labelled `"custom"` or a modified copy of a registered method object, are
#' an error naming the duplicates; give each a distinct `label` (bare function: `attr(fun,
#' "label")`) or `name`.
#'
#' An error from the **first** method stops the call. An error from any later method becomes a
#' warning, and the method is re-run key by key (`canfi_species`, `juris_id`, `ecozone`):
#' * Every row of a key that fails gets `NA` `vol` (and `NA` `lowConfidence`, `stem` and
#'   `merchStem`), including rows that would otherwise get 0 from the onset rule. The rows of the
#'   other keys convert as in a call on their own.
#' * The warning (class `"mvMethodFailure"`, with fields `method`, `keys` and `error`, one error
#'   message per key) leads with the first error, then names at most 10 keys and how many more;
#'   when every key fails it says "failed for all N keys".
#' * The full list is `attr(result, "failures")`: a `data.table` with `method`, `key` and `error`,
#'   one row per failing key (the attribute is absent when nothing failed).
#' * If no single key fails (the method fails only on the whole call, or `x` has no rows), the rows
#'   are kept as converted key by key, and the warning names the method and the whole-call error;
#'   `failures` then has one row with `key` `NA`.
#' * Warnings raised during a whole call that then fails are dropped. Those of the key-by-key
#'   re-run are given once per distinct message, with the number of keys that gave it.
#'
#' @section Row alignment:
#' The column name `.mvRow` is reserved: an `x` that has one is an error.
#' The rows that have volume are passed to the method's functions in input order, and **row `i` of
#' every output must correspond to row `i` of the input it received**. A member that merges or sorts
#' by key must restore the received order. As a guard, the received table carries a hidden row-id
#' column `.mvRow`; when a whole-chain function (or a volume stage) returns a table that still has
#' a `.mvRow` column, `merchVolume()` checks it and reorders the rows by it. Without that column,
#' position is trusted. Per-row `lowConfidence` attributes follow the same reordering. `.mvRow` is
#' never returned to the caller.
#'
#' @section Stage and chain signatures:
#' Stage functions are `stem(x, tables)`, `merch(stem, x, tables)` and
#' `volume(merchStem, x, tables)`; a whole-chain function is `chain(x, tables)`. The `stem` and
#' `merch` outputs and the `lowConfidence` of the other stages are combined as described in
#' [registerMerchVolumeStage()]. Per-row flags that are `NA` count as `FALSE`.
#'
#' @section paramVersion:
#' A method declares the table sets it uses (`tables = <names>`, on the method or on its registered
#' stages). `paramVersion` is built from `attr(tables, "paramVersion")`, a named list or named
#' character vector with one version per table set: the declared sets that are present (matched by
#' name) and not `NA` are joined with `";"` in declared order. It is `NA_character_` when `tables`
#' has no such attribute, the method declares no sets, or none of the declared sets has a version.
#' Loading tables and setting the attribute is not part of this package skeleton.
#'
#' @param x A `data.table` with one row per point: `AGB` (t/ha, total aboveground biomass of one
#'   species), `age`, `canfi_species`, `juris_id`, `ecozone`. Mixed stands are one row per species;
#'   the caller sums volumes.
#' @param method A registered method name, a method list, a bare function (a whole-chain method
#'   `function(x, tables)`), or a vector or list of these. More than one method is comparison mode:
#'   one block of rows per method, in the order given. A plain list is read as ONE method only when
#'   it has `stages` or `chain` and every name is a method field (`onset`, `stages`, `chain`,
#'   `tables`, `label`, `direction`, `name`); any other list is a comparison list, resolved element
#'   by element (registered name, `merchVolumeMethod()` object, method-shaped list or bare function)
#'   and its element names are ignored, so `merchVolumeMethods()` can be passed or subset directly.
#'   The fields of a method-shaped list are validated, and the error names the field.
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
  .checkMinMerchAge(minMerchAge)
  methods <- .resolveMethods(method)
  for (m in methods) .checkDirection(m, "toVolume", "merchVolume")
  .checkDistinctNames(methods)
  if (anyNA(x$AGB))
    warning(sprintf("%d NA value(s) in `AGB` set to 0 volume.", sum(is.na(x$AGB))), call. = FALSE)
  blocks <- vector("list", length(methods))
  naOnset <- integer(length(methods))
  failures <- list()
  for (i in seq_along(methods)) {
    r <- if (i == 1L) .merchVolumeOne(methods[[i]], x, tables, minMerchAge, intermediates)
    else .merchVolumeExtra(methods[[i]], x, tables, minMerchAge, intermediates)
    blocks[[i]] <- r$block
    naOnset[i] <- r$naOnset
    if (!is.null(r$failures)) failures[[length(failures) + 1L]] <- r$failures
  }
  if (any(naOnset > 0L))
    warning(sprintf("The onset rule gave NA for up to %d row(s) (method(s): %s); they get 0 volume.",
                    max(naOnset),
                    paste0("'", unique(vapply(methods[naOnset > 0L], function(m) m$name, "")), "'",
                           collapse = ", ")), call. = FALSE)
  out <- if (length(blocks) == 1L) blocks[[1L]] else data.table::rbindlist(blocks, use.names = TRUE)
  data.table::setattr(out, "failures",
                      if (length(failures)) data.table::rbindlist(failures) else NULL)
  out
}

.merchVolumeOne <- function(m, x, tables, minMerchAge, intermediates) {
  n <- nrow(x)
  on <- .onsetRows(m, x, tables, minMerchAge)
  idx <- on$idx
  nNA <- on$nNA

  vol <- stem <- merchStem <- numeric(n)
  low <- logical(n)
  k <- length(idx)
  if (k > 0L) {
    xs <- .subsetRows(x, idx)
    data.table::set(xs, j = ".mvRow", value = seq_len(k))
    r <- .runRows(m, xs, tables)
    vol[idx] <- r$vol; stem[idx] <- r$stem; merchStem[idx] <- r$merch
    low[idx] <- r$low
  }
  out <- data.table::copy(x)
  data.table::set(out, j = "vol", value = vol)
  data.table::set(out, j = "lowConfidence", value = low)
  data.table::set(out, j = "method", value = rep(m$name, n))
  data.table::set(out, j = "paramVersion", value = rep(.paramVersionOf(m, tables), n))
  if (intermediates) {
    data.table::set(out, j = "stem", value = stem)
    data.table::set(out, j = "merchStem", value = merchStem)
  }
  list(block = out[], naOnset = nNA)
}

# The rows of `x` that have merchantable volume under the onset rule of `m` (onset TRUE and AGB > 0;
# NA AGB counts as 0, NA onset as FALSE) and the number of NA onset values.
.onsetRows <- function(m, x, tables, minMerchAge) {
  n <- nrow(x)
  AGB <- x$AGB
  AGB[is.na(AGB)] <- 0
  has <- .resolveMember("onset", m$onset, m)(x, tables, minMerchAge)
  if (!is.logical(has) || length(has) != n)
    stop(sprintf("Method '%s': the onset rule must return a logical of length %d.", m$name, n),
         call. = FALSE)
  nNA <- sum(is.na(has))
  has[is.na(has)] <- FALSE
  list(idx = which(has & AGB > 0), nNA = nNA)
}

# Runs method `m` on `xs`, the k rows that have volume (with the hidden `.mvRow` column). Returns
# the stage outputs as they were passed downstream (`stem`, `merch`: the stage results with their
# attributes, or the chain's columns), `vol` and the combined `low` flags. Used by merchVolume() and
# attributeStages().
.runRows <- function(m, xs, tables) {
  k <- nrow(xs)
  if (!is.null(m$chain)) {
    res <- .alignRows(m$chain(xs, tables), k, m)
    .checkChainTable(res, k, c("vol", "lowConfidence", "stem", "merchStem"), m)
    .checkOutput(res$vol, k, "`vol`", m)
    .checkOutput(res$stem, k, "`stem`", m)
    .checkOutput(res$merchStem, k, "`merchStem`", m)
    return(list(stem = res$stem, merch = res$merchStem, vol = res$vol,
                low = .lowFlag(res$lowConfidence, k, m) | .lowFlag(attr(res, "lowConfidence"), k, m)))
  }
  st <- .resolveMember("stem", m$stages$stem, m)(xs, tables)
  .checkOutput(st, k, "stem stage output", m)
  ms <- .runMerch(.resolveMember("merch", m$stages$merch, m), st, xs, tables, m)
  v <- .runVolume(.resolveMember("volume", m$stages$volume, m), ms, xs, tables, m)
  list(stem = st, merch = ms, vol = v$vol,
       low = v$low | .lowFlag(attr(st, "lowConfidence"), k, m) | .lowFlag(attr(ms, "lowConfidence"), k, m))
}

# One merch stage call, validated; the result keeps its attributes.
.runMerch <- function(fun, st, xs, tables, m) {
  ms <- fun(st, xs, tables)
  .checkOutput(ms, nrow(xs), "merch stage output", m)
  ms
}

# One volume stage call, aligned and validated: list(vol, low).
.runVolume <- function(fun, ms, xs, tables, m) {
  k <- nrow(xs)
  vres <- .alignRows(fun(ms, xs, tables), k, m)
  .checkChainTable(vres, k, c("vol", "lowConfidence"), m)
  .checkOutput(vres$vol, k, "`vol`", m)
  list(vol = vres$vol,
       low = .lowFlag(vres$lowConfidence, k, m) | .lowFlag(attr(vres, "lowConfidence"), k, m) |
         .lowFlag(attr(vres$vol, "lowConfidence"), k, m))
}

# A missing flag (NULL) counts as FALSE, and so does an NA entry; a flag of the wrong length is an
# error.
.lowFlag <- function(f, n, m) {
  if (is.null(f)) return(rep(FALSE, n))
  if (length(f) != n)
    stop(sprintf("Method '%s': `lowConfidence` has length %d, expected %d.", m$name, length(f), n),
         call. = FALSE)
  f <- as.logical(f)
  f[is.na(f)] <- FALSE
  f
}

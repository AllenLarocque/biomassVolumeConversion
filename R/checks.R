.checkInput <- function(x, required) {
  if (!is.data.frame(x)) stop("`x` must be a data.table or data.frame.", call. = FALSE)
  missingCols <- setdiff(required, names(x))
  if (length(missingCols))
    stop("`x` is missing required column(s): ", paste(missingCols, collapse = ", "), ".",
         call. = FALSE)
  if (".mvRow" %in% names(x))
    stop("`x` must not contain a column named .mvRow, which is reserved.", call. = FALSE)
  data.table::as.data.table(x)
}

.checkDirection <- function(m, wanted, entry) {
  if (!identical(m$direction, wanted))
    stop(sprintf("Method '%s' has direction '%s' and cannot be used by %s() (needs '%s').",
                 m$name, m$direction, entry, wanted), call. = FALSE)
}

# Checks one numeric output column of a method: length, finiteness, non-negativity.
.checkOutput <- function(v, n, what, m) {
  if (!is.numeric(v) || length(v) != n)
    stop(sprintf("Method '%s': %s has length %d, expected a numeric of length %d.",
                 m$name, what, length(v), n), call. = FALSE)
  if (any(!is.finite(v)))
    stop(sprintf("Method '%s': %s has non-finite values.", m$name, what), call. = FALSE)
  if (any(v < 0, na.rm = TRUE))
    stop(sprintf("Method '%s': %s has negative values.", m$name, what), call. = FALSE)
  invisible(v)
}

.checkChainTable <- function(res, n, cols, m) {
  if (!is.data.frame(res) || nrow(res) != n || !all(cols %in% names(res)))
    stop(sprintf("Method '%s': the chain must return a data.table with %d row(s) and columns %s.",
                 m$name, n, paste(cols, collapse = ", ")), call. = FALSE)
}

# Row subset by position, native data.table subsetting (key and other attributes survive when
# `idx` is ascending). `idx` is embedded as a constant so no input column can shadow it.
.subsetRows <- function(x, idx) {
  x <- data.table::as.data.table(x)
  eval(bquote(x[.(idx)]))
}

# Hidden row-id guard: a member result that carries `.mvRow` is checked and put back in the order
# of the rows it received (ids 1..k). Per-row `lowConfidence` attributes (on the table and on `vol`)
# follow the same permutation. Without the column, or when already in order, the result is
# returned as is: position is trusted.
.alignRows <- function(res, k, m) {
  if (!is.data.frame(res) || !".mvRow" %in% names(res)) return(res)
  r <- res[[".mvRow"]]
  if (!is.numeric(r) || length(r) != k || anyNA(r) || any(r != round(r)))
    stop(sprintf("Method '%s': the `.mvRow` column it returned must be the whole-number ids it received.",
                 m$name), call. = FALSE)
  r <- as.integer(r)
  idx <- match(seq_len(k), r)
  if (anyNA(idx) || anyDuplicated(r))
    stop(sprintf("Method '%s': the `.mvRow` column it returned does not match the rows it received.",
                 m$name), call. = FALSE)
  if (identical(idx, seq_len(k))) return(res)
  tabFlag <- attr(res, "lowConfidence")
  volFlag <- attr(res[["vol"]], "lowConfidence")
  out <- .subsetRows(res, idx)
  if (length(tabFlag) == k) attr(out, "lowConfidence") <- tabFlag[idx]
  else if (!is.null(tabFlag)) attr(out, "lowConfidence") <- tabFlag
  if (!is.null(volFlag)) {
    v <- out[["vol"]]
    attr(v, "lowConfidence") <- if (length(volFlag) == k) volFlag[idx] else volFlag
    data.table::set(out, j = "vol", value = v)
  }
  out
}

.checkMinMerchAge <- function(minMerchAge) {
  if (!is.numeric(minMerchAge) || length(minMerchAge) != 1L || is.na(minMerchAge) || minMerchAge < 0)
    stop("`minMerchAge` must be a single non-NA number >= 0.", call. = FALSE)
  invisible(minMerchAge)
}

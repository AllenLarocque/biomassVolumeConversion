.checkInput <- function(x, required) {
  if (!is.data.frame(x)) stop("`x` must be a data.table or data.frame.", call. = FALSE)
  missingCols <- setdiff(required, names(x))
  if (length(missingCols))
    stop("`x` is missing required column(s): ", paste(missingCols, collapse = ", "), ".",
         call. = FALSE)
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

# Row subset by position that cannot be confused by input columns named like local variables.
.subsetRows <- function(x, idx) {
  out <- lapply(x, function(col) col[idx])
  data.table::setDT(out)
  out[]
}

# Hidden row-id guard: a member result that carries `.mvRow` is checked and put back in the order
# of the rows it received (ids 1..k). Without the column, position is trusted.
.alignRows <- function(res, k, m) {
  if (!is.data.frame(res) || !".mvRow" %in% names(res)) return(res)
  r <- res[[".mvRow"]]
  if (length(r) != k || anyNA(match(seq_len(k), r)) || anyDuplicated(r))
    stop(sprintf("Method '%s': the `.mvRow` column it returned does not match the rows it received.",
                 m$name), call. = FALSE)
  .subsetRows(res, match(seq_len(k), r))
}

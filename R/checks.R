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
.checkOutput <- function(v, n, what, m, allowNA = FALSE) {
  if (!is.numeric(v) || length(v) != n)
    stop(sprintf("Method '%s': %s has length %d, expected a numeric of length %d.",
                 m$name, what, length(v), n), call. = FALSE)
  bad <- if (allowNA) is.infinite(v) else !is.finite(v)
  if (any(bad))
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

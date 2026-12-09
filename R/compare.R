# Comparison mode (failure rule for the extra methods, distinct names) and stage attribution.

# Method names in comparison mode must be distinct: an error naming the duplicates.
.checkDistinctNames <- function(methods) {
  nm <- vapply(methods, function(m) m$name, character(1))
  dup <- unique(nm[duplicated(nm)])
  if (length(dup))
    stop(sprintf(paste0("In comparison mode the methods must have distinct names; duplicated: %s. ",
                        "Give each a distinct `label` (bare function: attr(fun, \"label\")) or `name`."),
                 paste0("'", dup, "'", collapse = ", ")), call. = FALSE)
  invisible()
}

# Evaluates `expr`, holding back its warnings. Returns list(ok, value or error, warnings).
.tryHeld <- function(expr) {
  ws <- list()
  res <- withCallingHandlers(
    tryCatch(list(ok = TRUE, value = expr), error = function(e) list(ok = FALSE, error = e)),
    warning = function(w) {
      ws[[length(ws) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
  res$warnings <- ws
  res
}

.reWarn <- function(ws) for (w in ws) warning(w)

# A method after the first in comparison mode: on error, re-run key by key; the failing keys get NA
# rows and one warning naming the method, the keys and the first error.
.merchVolumeExtra <- function(m, x, tables, minMerchAge, intermediates) {
  r <- .tryHeld(.merchVolumeOne(m, x, tables, minMerchAge, intermediates))
  if (r$ok) {
    .reWarn(r$warnings)
    return(r$value)
  }
  n <- nrow(x)
  g <- .keyGroups(x)
  vol <- stem <- merchStem <- rep(NA_real_, n)
  low <- rep(NA, n)
  naOnset <- 0L
  failed <- character()
  firstError <- NULL
  if (length(g) == 1L) {
    failed <- names(g)
    firstError <- conditionMessage(r$error)
  } else {
    for (k in names(g)) {
      idx <- g[[k]]
      rk <- .tryHeld(.merchVolumeOne(m, .subsetRows(x, idx), tables, minMerchAge, intermediates))
      .reWarn(rk$warnings)
      if (!rk$ok) {
        failed <- c(failed, k)
        if (is.null(firstError)) firstError <- conditionMessage(rk$error)
        next
      }
      b <- rk$value$block
      vol[idx] <- b$vol
      low[idx] <- b$lowConfidence
      if (intermediates) { stem[idx] <- b$stem; merchStem[idx] <- b$merchStem }
      naOnset <- naOnset + rk$value$naOnset
    }
  }
  warning(sprintf(paste0("Method '%s' failed for %d key(s) (canfi_species/juris_id/ecozone): %s; ",
                         "their rows get NA `vol`. First error: %s"),
                  m$name, length(failed), paste(failed, collapse = ", "), firstError), call. = FALSE)
  out <- data.table::copy(x)
  data.table::set(out, j = "vol", value = vol)
  data.table::set(out, j = "lowConfidence", value = low)
  data.table::set(out, j = "method", value = rep(m$name, n))
  data.table::set(out, j = "paramVersion", value = rep(.paramVersionOf(m, tables), n))
  if (intermediates) {
    data.table::set(out, j = "stem", value = stem)
    data.table::set(out, j = "merchStem", value = merchStem)
  }
  list(block = out[], naOnset = naOnset)
}

# ---- attribution ------------------------------------------------------------------------------

# The merch and volume stage functions of a method: its registered stages, or for a whole-chain
# method the `attributionStages` attribute of its chain (set by boudewynInverse and
# boudewynInverse2007).
.attributionStagesOf <- function(m) {
  if (is.null(m$chain))
    return(list(merch = .resolveMember("merch", m$stages$merch, m),
                volume = .resolveMember("volume", m$stages$volume, m)))
  st <- attr(m$chain, "attributionStages")
  if (is.null(st) || !is.function(st$merch) || !is.function(st$volume))
    stop(sprintf(paste0("Method '%s' is whole-chain: attribution needs stage models (a stages-based ",
                        "method, or boudewynInverse / boudewynInverse2007, whose chains carry them)."),
                 m$name), call. = FALSE)
  st
}

# after / before, with 0 / 0 = 1 and x / 0 = NA (x > 0).
.stepRatio <- function(after, before) {
  r <- after / before
  r[before == 0 & after == 0] <- 1
  r[before == 0 & after != 0] <- NA_real_
  r
}

#' Attribute the gap between two methods to their stages
#'
#' Swaps the stages of `from` for those of `to` one at a time and reports, per row of `x`, the
#' volume ratio each swap causes. The product of the ratios is `total`, the volume of `to` divided
#' by that of `from`. This is the calculation behind a "where the gap comes from" figure.
#'
#' @section Stages and whole-chain methods:
#' The three stages are `stem` (total stemwood from `AGB`), `merch` (merchantable stemwood from total
#' stemwood) and `volume` (merchantable volume from merchantable stemwood). A stages-based method
#' provides them directly. A whole-chain method provides them only when its chain carries stage
#' models: `boudewynInverse` and `boudewynInverse2007`, whose `merch` and `volume` stages are the
#' inverses of equations 2-3 (`eq23Inverse`) and 1 (`eq1Inverse`) on their own table set
#' (`"nfi_current"` and `"nfi_2007"`). Its `stem` (and, while its own `merch` stage is kept, its
#' merchantable stemwood) are the `stem` and `merchStem` the chain reports: the forward chain at the
#' solved volume. Any other whole-chain method, as `from` or as `to`, is an error.
#'
#' @section Order:
#' With `order = "forward"` the stages are swapped in stage order: `stem`, then `merch`, then
#' `volume`. For a whole-chain `from` the first step is the hybrid that takes `to`'s stem stage and
#' inverts `from`'s equations 2-3 and 1 (for `boudewynInverse` to `boudewynSplit`, that is
#' `boudewynHybrid`). With `order = "reverse"` they are swapped `volume`, then `merch`, then `stem`;
#' for a whole-chain `from` the volume step applies `to`'s volume stage to `from`'s merchantable
#' stemwood, the merch step applies `to`'s merch and volume stages to `from`'s total stemwood, and
#' the last step (the stem swap) ends at `to`. When stages interact, the two orders give different
#' ratios for the same total.
#'
#' @section Zero volumes:
#' A ratio is after / before. When both are 0 the ratio is 1; when the before volume is 0 and the
#' after volume is not, the ratio is `NA` and `note` says so (`total` follows the same rule).
#' Rows without merchantable volume (onset rule `FALSE` or `NA`, or `AGB` <= 0 or `NA`) have every
#' volume 0, so every ratio and `total` is 1, with a note. The product of the ratios equals `total`
#' whenever no ratio is `NA`; it can differ only when an intermediate volume is 0 while the end
#' volumes are not.
#'
#' `from` and `to` must use the same onset rule (the same registered name or the same function),
#' so that the same rows have volume at every step.
#'
#' @param x A `data.table` as for [merchVolume()].
#' @param from,to One method each, as for [merchVolume()] (registered name, method object or list).
#' @param tables Table sets passed to the stage models (or `NULL`).
#' @param minMerchAge Minimum age for merchantable volume, passed to the onset rule.
#' @param order `"forward"` (stage order) or `"reverse"`.
#' @return A `data.table` with three rows per row of `x`, in input order and in swap order: `row`
#'   (row number in `x`), `AGB`, `age`, `canfi_species`, `juris_id`, `ecozone`, `step` (`"stem"`,
#'   `"merch"`, `"volume"`), `volBefore` and `volAfter` (m3/ha, before and after the swap), `ratio`
#'   (`volAfter / volBefore`), `total` (volume of `to` / volume of `from`) and `note` (`NA`, or why a
#'   ratio is `NA` or the row has no volume).
#' @examples
#' \dontrun{
#' tb <- merchVolumeTables()
#' x <- data.table::data.table(AGB = c(10, 60), age = 80L, canfi_species = 105L,
#'                             juris_id = "BC", ecozone = 9L)
#' attributeStages(x, "boudewynInverse", "boudewynSplit", tables = tb)
#' }
#' @export
attributeStages <- function(x, from, to, tables = NULL, minMerchAge = 15L,
                            order = c("forward", "reverse")) {
  order <- match.arg(order)
  x <- .checkInput(x, c("AGB", "age", "canfi_species", "juris_id", "ecozone"))
  .checkMinMerchAge(minMerchAge)
  fm <- merchVolumeMethod(from)
  tm <- merchVolumeMethod(to)
  .checkDirection(fm, "toVolume", "attributeStages")
  .checkDirection(tm, "toVolume", "attributeStages")
  fs <- .attributionStagesOf(fm)
  ts <- .attributionStagesOf(tm)
  if (!identical(fm$onset, tm$onset))
    stop(sprintf("Methods '%s' and '%s' use different onset rules; attribution needs the same one.",
                 fm$name, tm$name), call. = FALSE)

  n <- nrow(x)
  fr <- merchVolume(x, fm, tables, minMerchAge, intermediates = TRUE)
  tr <- merchVolume(x, tm, tables, minMerchAge, intermediates = TRUE)
  # the rows that have volume, by the shared rule of merchVolume()
  AGB <- x$AGB
  AGB[is.na(AGB)] <- 0
  has <- suppressWarnings(.resolveMember("onset", fm$onset, fm)(x, tables, minMerchAge))
  has[is.na(has)] <- FALSE
  idx <- which(has & AGB > 0)
  k <- length(idx)

  steps <- if (order == "forward") c("stem", "merch", "volume") else c("volume", "merch", "stem")
  V <- matrix(0, n, 4L)   # volume before the first swap and after each swap
  if (k > 0L) {
    xs <- .subsetRows(x, idx)
    data.table::set(xs, j = ".mvRow", value = seq_len(k))
    volOf <- function(fun, ms, m) {
      .checkOutput(ms, k, "merch stage output", m)
      res <- .alignRows(fun(ms, xs, tables), k, m)
      .checkChainTable(res, k, c("vol", "lowConfidence"), m)
      .checkOutput(res$vol, k, "`vol`", m)
      as.numeric(res$vol)
    }
    merchOf <- function(fun, st, m) as.numeric(fun(st, xs, tables))
    stemF <- fr$stem[idx]; merchF <- fr$merchStem[idx]
    stemT <- tr$stem[idx]; merchT <- tr$merchStem[idx]
    V[idx, 1L] <- fr$vol[idx]
    V[idx, 4L] <- tr$vol[idx]
    if (order == "forward") {
      V[idx, 2L] <- volOf(fs$volume, merchOf(fs$merch, stemT, fm), fm)   # to's stem
      V[idx, 3L] <- volOf(fs$volume, merchT, fm)                         # to's stem and merch
    } else {
      V[idx, 2L] <- volOf(ts$volume, merchF, tm)                         # to's volume
      V[idx, 3L] <- volOf(ts$volume, merchOf(ts$merch, stemF, tm), tm)   # to's merch and volume
    }
  }
  total <- .stepRatio(V[, 4L], V[, 1L])
  totalNote <- ifelse(is.na(total), sprintf("volume of '%s' is 0, that of '%s' is not", fm$name, tm$name),
                      NA_character_)
  noVol <- !seq_len(n) %in% idx
  out <- lapply(seq_len(3L), function(s) {
    before <- V[, s]; after <- V[, s + 1L]
    ratio <- .stepRatio(after, before)
    note <- ifelse(is.na(ratio), "volume before this swap is 0, after it is not", totalNote)
    note[noVol] <- "no merchantable volume (onset rule, or AGB <= 0 or NA)"
    data.table::data.table(row = seq_len(n), AGB = x$AGB, age = x$age,
                           canfi_species = x$canfi_species, juris_id = x$juris_id,
                           ecozone = x$ecozone, step = steps[s], volBefore = before,
                           volAfter = after, ratio = ratio, total = total, note = note, .s = s)
  })
  out <- data.table::rbindlist(out)
  data.table::setorderv(out, c("row", ".s"))
  data.table::set(out, j = ".s", value = NULL)
  out[]
}

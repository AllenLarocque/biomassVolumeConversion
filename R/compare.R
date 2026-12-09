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

# Re-issues the warnings held during the key-by-key pass once per distinct class and message.
# `keys` gives the retry key of each warning. The re-issued condition is the first occurrence (class
# and fields kept); one given for more than one distinct key also gets the class
# "mvRepeatedWarning" (first) and the field `nKeys`, and conditionMessage() appends the count, so
# the count shows whatever renderer the original class has.
.reWarnCounted <- function(ws, keys) {
  if (!length(ws)) return(invisible())
  ids <- vapply(ws, function(w) paste(c(class(w), conditionMessage(w)), collapse = "\r"), character(1))
  for (u in unique(ids)) {
    i <- which(ids == u)
    w <- ws[[i[1L]]]
    nk <- length(unique(keys[i]))
    if (nk > 1L) {
      w$nKeys <- nk
      class(w) <- c("mvRepeatedWarning", class(w))
    }
    warning(w)
  }
  invisible()
}

#' @export
conditionMessage.mvRepeatedWarning <- function(c) {
  inner <- c
  class(inner) <- setdiff(class(c), "mvRepeatedWarning")
  sprintf("%s (given for %d keys)", conditionMessage(inner), c$nKeys)
}

.clip <- function(s, n = 300L) if (nchar(s) > n) paste0(substr(s, 1L, n), " [...]") else s

.maxKeysShown <- 10L

# A method after the first in comparison mode: on error, re-run key by key; the failing keys get NA
# rows, and one warning (class "mvMethodFailure") leads with the first error and names at most
# .maxKeysShown keys. Returns list(block, naOnset, failures), `failures` a data.table or NULL.
.merchVolumeExtra <- function(m, x, tables, minMerchAge, intermediates) {
  r <- .tryHeld(.merchVolumeOne(m, x, tables, minMerchAge, intermediates))
  if (r$ok) {
    .reWarn(r$warnings)
    return(r$value)
  }
  batchError <- conditionMessage(r$error)
  n <- nrow(x)
  g <- .keyGroups(x)
  vol <- stem <- merchStem <- rep(NA_real_, n)
  low <- rep(NA, n)
  naOnset <- 0L
  failed <- errs <- character()
  held <- list()
  heldKeys <- character()
  if (length(g) == 1L) {
    # one key: the whole call was the key's own call
    failed <- names(g)
    errs <- batchError
  } else {
    for (k in names(g)) {
      idx <- g[[k]]
      rk <- .tryHeld(.merchVolumeOne(m, .subsetRows(x, idx), tables, minMerchAge, intermediates))
      held <- c(held, rk$warnings)
      heldKeys <- c(heldKeys, rep(k, length(rk$warnings)))
      if (!rk$ok) {
        failed <- c(failed, k)
        errs <- c(errs, conditionMessage(rk$error))
        next
      }
      b <- rk$value$block
      vol[idx] <- b$vol
      low[idx] <- b$lowConfidence
      if (intermediates) { stem[idx] <- b$stem; merchStem[idx] <- b$merchStem }
      naOnset <- naOnset + rk$value$naOnset
    }
  }
  .reWarnCounted(held, heldKeys)
  nk <- length(g)
  nf <- length(failed)
  if (nf > 0L) {
    what <- if (nf == nk) sprintf("all %d key(s)", nk) else sprintf("%d of %d keys", nf, nk)
    more <- if (nf > .maxKeysShown) sprintf(" ... and %d more", nf - .maxKeysShown) else ""
    msg <- sprintf(paste0("Method '%s' failed for %s: %s Key(s) (canfi_species/juris_id/ecozone): %s%s; ",
                          "their rows get NA `vol` (full list: attr(result, \"failures\"))."),
                   m$name, what, .clip(errs[1L]), paste(utils::head(failed, .maxKeysShown), collapse = ", "),
                   more)
    warning(warningCondition(msg, method = m$name, keys = failed, error = errs,
                             class = "mvMethodFailure"))
    failures <- data.table::as.data.table(list(method = m$name, key = failed, error = errs))
  } else {
    msg <- sprintf(paste0("Method '%s' failed on the whole call, but no single key failed (%d key(s) ",
                          "converted on their own; their rows are kept). Whole-call error: %s"),
                   m$name, nk, .clip(batchError))
    warning(warningCondition(msg, method = m$name, keys = character(), error = batchError,
                             class = "mvMethodFailure"))
    failures <- data.table::as.data.table(list(method = m$name, key = NA_character_, error = batchError))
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
  list(block = out[], naOnset = naOnset, failures = failures)
}

# ---- attribution ------------------------------------------------------------------------------

# One side of an attribution: the method, its stage models and its own run on the rows with volume.
# `stem` is the stem model (the registered stem function, or the chain for a whole-chain method);
# `merch` and `volume` are the stage functions, for a whole-chain method the `attributionStages`
# attribute of its chain (set by boudewynInverse and boudewynInverse2007).
.attributionSide <- function(m) {
  if (is.null(m$chain))
    return(list(m = m, stem = .resolveMember("stem", m$stages$stem, m),
                merch = .resolveMember("merch", m$stages$merch, m),
                volume = .resolveMember("volume", m$stages$volume, m)))
  st <- attr(m$chain, "attributionStages")
  if (is.null(st) || !is.function(st$merch) || !is.function(st$volume))
    stop(sprintf(paste0("Method '%s' is whole-chain: attribution needs stage models (a stages-based ",
                        "method, or boudewynInverse / boudewynInverse2007, whose chains carry them)."),
                 m$name), call. = FALSE)
  list(m = m, stem = m$chain, merch = st$merch, volume = st$volume)
}

# Same stage model? By the stable identity attr "stageId" when both carry one, else the same function.
.sameModel <- function(f, g) {
  a <- attr(f, "stageId")
  b <- attr(g, "stageId")
  if (!is.null(a) && !is.null(b)) return(identical(a, b))
  identical(f, g)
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
#' (`"nfi_current"` and `"nfi_2007"`). Its stem stage is the chain itself: its stemwood and
#' merchantable stemwood are the `stem` and `merchStem` the chain reports (the forward chain at the
#' solved volume). Any other whole-chain method, as `from` or as `to`, is an error.
#'
#' @section Unchanged stages are not re-solved:
#' Each method is run once, and its stage outputs are kept as they were passed downstream (with
#' their attributes). A step evaluates a stage model only where its input differs from that
#' model's input in one of the two runs. Where the stage model is the same on both sides
#' (recognised by its identity, e.g. `eq23Inverse` on `"nfi_current"`, whichever method carries
#' it), the step reuses the output already computed, so its ratio is exactly 1. Attributing a method
#' to itself gives ratio 1 at every step.
#'
#' This matters where equations 2-3 have several roots (the ambiguous range of the Boudewyn
#' inverse, e.g. white spruce BC 9 near 55-65 t/ha). A whole-chain inverse picks its root by
#' blending on `AGB`. The `eq23Inverse` stage, applied to stemwood that comes from the other method,
#' blends on the position of that stemwood in the dip instead, and flags the row low confidence. So
#' a mixed step that re-solves equations 2-3 (for example the forward stem step from
#' `boudewynInverse` to `boudewynSplit`, which is `boudewynHybrid`) carries both the change of
#' stemwood and the change of root choice. Steps where the eq. 2-3 model is unchanged keep the
#' chain's own root.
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
#' after volume is not, the ratio is `NA` and `note` says so. `total` follows the same rule but is
#' computed from the end volumes only. Rows without merchantable volume (onset rule `FALSE` or `NA`,
#' or `AGB` <= 0 or `NA`) have every volume 0, so every ratio and `total` is 1, with a note. The
#' product of the ratios equals `total` whenever no ratio is `NA`. Any step from 0 to a positive
#' volume makes the product `NA`, while `total` may still be defined (for example volumes 0, 80, 0,
#' 0 give ratios `NA`, 0, 1 and `total` 1).
#'
#' Each evaluation path (each method's run and each mixed step) works on its own copy of `x`, passed
#' through that path's stages in order. A mixed step starts from a fresh copy: an edit that a stem
#' stage makes to `x` by reference does not reach a mixed step that uses its stem output. Stages
#' should not pass information downstream by editing `x`.
#'
#' `from` and `to` must use the same onset rule (the same function, whether given by registered name
#' or directly), so that the same rows have volume at every step. Warnings about the input (`NA`
#' `AGB`, `NA` onset) are given once.
#'
#' @param x A `data.table` as for [merchVolume()].
#' @param from,to One method each, as for [merchVolume()] (registered name, method object or list).
#' @param tables Table sets passed to the stage models (or `NULL`).
#' @param minMerchAge Minimum age for merchantable volume, passed to the onset rule.
#' @param order `"forward"` (stage order) or `"reverse"`.
#' @return A `data.table` with three rows per row of `x`, in input order and in swap order: `row`
#'   (row number in `x`), `AGB`, `age`, `canfi_species`, `juris_id`, `ecozone`, `step` (`"stem"`,
#'   `"merch"`, `"volume"`), `volBefore` and `volAfter` (m3/ha, before and after the swap), `ratio`
#'   (`volAfter / volBefore`), `total` (volume of `to` / volume of `from`), `lowConfidence` (per row
#'   of `x`: `TRUE` when either method or any stage evaluated in a mixed step flagged it) and `note`
#'   (`NA`, or why a ratio is `NA` or the row has no volume).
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
  fs <- .attributionSide(fm)
  ts <- .attributionSide(tm)
  if (!identical(.resolveMember("onset", fm$onset, fm), .resolveMember("onset", tm$onset, tm)))
    stop(sprintf("Methods '%s' and '%s' use different onset rules; attribution needs the same one.",
                 fm$name, tm$name), call. = FALSE)

  n <- nrow(x)
  if (anyNA(x$AGB))
    warning(sprintf("%d NA value(s) in `AGB` set to 0 volume.", sum(is.na(x$AGB))), call. = FALSE)
  on <- .onsetRows(fm, x, tables, minMerchAge)
  if (on$nNA > 0L)
    warning(sprintf("The onset rule gave NA for %d row(s); they get 0 volume.", on$nNA), call. = FALSE)
  idx <- on$idx
  k <- length(idx)

  steps <- if (order == "forward") c("stem", "merch", "volume") else c("volume", "merch", "stem")
  V <- matrix(0, n, 4L)   # volume before the first swap and after each swap
  low <- logical(n)
  if (k > 0L) {
    xs <- .subsetRows(x, idx)
    data.table::set(xs, j = ".mvRow", value = seq_len(k))
    # every evaluation path (each run and each mixed step) gets one private copy of the working
    # table, passed through that path's stages in order, so that edits a member makes to `x` by
    # reference reach the later stages of its own path and no other path
    fs$run <- .runRows(fm, data.table::copy(xs), tables)
    ts$run <- .runRows(tm, data.table::copy(xs), tables)
    lowMix <- logical(k)
    # Volume with a's stem output, b's merch model and c's volume model, reusing outputs already
    # computed wherever the model and its input are those of a run.
    combo <- function(a, b, c) {
      xp <- data.table::copy(xs)
      d <- NULL
      if (.sameModel(b$merch, a$merch)) {
        M <- a$run$merch; d <- a
      } else if (.sameModel(a$stem, b$stem)) {
        M <- b$run$merch; d <- b
      } else {
        M <- .runMerch(b$merch, a$run$stem, xp, tables, b$m)
        lowMix <<- lowMix | .lowFlag(attr(M, "lowConfidence"), k, b$m)
      }
      if (!is.null(d)) {
        if (.sameModel(c$volume, d$volume)) return(d$run$vol)
        if (.sameModel(c$stem, d$stem) && .sameModel(c$merch, d$merch)) return(c$run$vol)
      }
      v <- .runVolume(c$volume, M, xp, tables, c$m)
      lowMix <<- lowMix | v$low
      v$vol
    }
    V[idx, 1L] <- fs$run$vol
    V[idx, 4L] <- ts$run$vol
    if (order == "forward") {
      V[idx, 2L] <- combo(ts, fs, fs)   # to's stem
      V[idx, 3L] <- combo(ts, ts, fs)   # to's stem and merch
    } else {
      V[idx, 2L] <- combo(fs, fs, ts)   # to's volume
      V[idx, 3L] <- combo(fs, ts, ts)   # to's merch and volume
    }
    low[idx] <- fs$run$low | ts$run$low | lowMix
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
                           volAfter = after, ratio = ratio, total = total, lowConfidence = low,
                           note = note, .s = s)
  })
  out <- data.table::rbindlist(out)
  data.table::setorderv(out, c("row", ".s"))
  data.table::set(out, j = ".s", value = NULL)
  out[]
}

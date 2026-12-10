# The Boudewyn family: stage models (built by factories that take the table set), whole-chain
# inverse members, and forward (volume to biomass) members. Registered at load time (.onLoad).
#
# Stage models and chains receive only the rows that have merchantable volume (merchVolume()) or
# volume (standBiomass()), in input order, and work key by key (canfi_species, juris_id, ecozone).
# A key absent from a table a member needs is an error naming the member and every missing key.

# ---- helpers ----------------------------------------------------------------------------------

.keyOf <- function(x) paste(x$canfi_species, x$juris_id, x$ecozone, sep = "/")

# Row indices of `x` by key, keys in order of first appearance.
.keyGroups <- function(x) {
  k <- .keyOf(x)
  split(seq_along(k), factor(k, levels = unique(k)))
}

.needSet <- function(tables, set, member) {
  tb <- if (is.list(tables)) tables[[set]]
  if (is.null(tb))
    stop(sprintf("%s needs table set '%s' (load it with merchVolumeTables()).", member, set),
         call. = FALSE)
  tb
}

.missingKeys <- function(member, set, what, keys) {
  stop(sprintf("%s: no parameters in table set '%s' (%s) for key(s) canfi_species/juris_id/ecozone: %s.",
               member, set, what, paste(keys, collapse = ", ")), call. = FALSE)
}

# One row of `cols` of `tbl` per row of `x`, matched on the key. Several rows for one key (e.g. one
# per variety) must agree on `cols`; the first is used.
.rowsByKey <- function(x, tbl, cols, member, set, what) {
  tbl <- as.data.frame(tbl)
  miss <- setdiff(cols, names(tbl))
  if (length(miss))
    stop(sprintf("%s: table '%s' of set '%s' lacks column(s) %s.", member, what, set,
                 paste(miss, collapse = ", ")), call. = FALSE)
  kx <- .keyOf(x)
  kt <- .keyOf(tbl)
  uk <- unique(kx)
  absent <- uk[!uk %in% kt]
  if (length(absent)) .missingKeys(member, set, what, absent)
  for (k in uk) {
    r <- which(kt == k)
    if (length(r) > 1L && nrow(unique(tbl[r, cols, drop = FALSE])) > 1L)
      stop(sprintf("%s: table '%s' of set '%s' has rows for key %s that disagree on %s.", member,
                   what, set, k, paste(cols, collapse = ", ")), call. = FALSE)
  }
  data.table::as.data.table(tbl[match(kx, kt), cols, drop = FALSE])
}

# Re-raises error `e` with the member, table set and key in front, so a failure in CBMutils names
# the key.
.keyError <- function(e, member, set, key) {
  stop(sprintf("%s (table set '%s', key canfi_species/juris_id/ecozone %s): %s", member, set, key,
               conditionMessage(e)), call. = FALSE)
}

# Every value of each vector in `vals` must be finite; otherwise an error naming member and key.
.checkFinite <- function(vals, member, set, key) {
  bad <- names(vals)[!vapply(vals, function(v) all(is.finite(v)), logical(1))]
  if (length(bad))
    stop(sprintf("%s (table set '%s', key canfi_species/juris_id/ecozone %s): non-finite %s.", member,
                 set, key, paste(bad, collapse = ", ")), call. = FALSE)
  invisible()
}

# CBMutils::boudewynParamsM3() for each key of `x`; collects every key that fails before stopping.
# `tables = "3-5"` selects only what equations 2-3 use: the key's Table 4 row and the Table 5 row of
# its genus (from Table 3), with CBMutils' Table 5 jurisdiction substitutes. boudewynParamsM3() also
# picks Table 6 and 7 rows; Table 3 stands in for them there, so a key without Table 6 or 7 rows
# still resolves, and those two entries are dropped from the result.
.paramsByKey <- function(x, tb, member, set, tables = c("3-7", "3-5")) {
  tables <- match.arg(tables)
  g <- .keyGroups(x)
  bt <- if (tables == "3-7") tb[c("table3", "table4", "table5", "table6", "table7")]
  else list(table3 = tb$table3, table4 = tb$table4, table5 = tb$table5,
            table6 = tb$table3, table7 = tb$table3)
  bad <- character()
  params <- lapply(seq_along(g), function(i) {
    j <- g[[i]][1L]
    tryCatch(CBMutils::boudewynParamsM3(x$canfi_species[j], x$juris_id[j], x$ecozone[j], bTables = bt),
             error = function(e) {
               bad <<- c(bad, sprintf("%s (%s)", names(g)[i], conditionMessage(e)))
               NULL
             })
  })
  if (length(bad)) .missingKeys(member, set, paste("Tables", tables), bad)
  if (tables == "3-5") params <- lapply(params, function(p) p[c("table3", "table4", "table5")])
  list(groups = g, params = params)
}

# Forward chain of Boudewyn et al. (2007) at volume `vol` for one parameter set, with the parts
# CBMutils::m3ToAGB() computes (same calls, same arithmetic, so `AGB` is identical to it).
.forwardParts <- function(vol, params, factorLowerLimit = 1) {
  n <- length(vol)
  out <- list(AGB = numeric(n), b_m = numeric(n), b_n = numeric(n), b_s = numeric(n),
              pstem = rep(NA_real_, n), pbark = rep(NA_real_, n), pbranches = rep(NA_real_, n),
              pfol = rep(NA_real_, n))
  pos <- !is.na(vol) & vol > 0
  if (any(pos)) {
    v <- vol[pos]
    suppressMessages({
      eq1   <- CBMutils::b_m(v, bTable3 = params$table3)
      eq2   <- CBMutils::nmfac(eq1, v, bTable4 = params$table4, lowerLimit = factorLowerLimit)
      eq3   <- CBMutils::sapfac(eq2, v, bTable5 = params$table5, lowerLimit = factorLowerLimit)
      prop  <- CBMutils::biomProp(v, type = "volume", bTable6 = params$table6, bTable7 = params$table7)
    })
    out$AGB[pos] <- unname((eq1 + eq2[, "b_n"] + eq3) / prop[, "pstem"])
    out$b_m[pos] <- unname(eq1)
    out$b_n[pos] <- unname(eq2[, "b_n"])
    out$b_s[pos] <- unname(eq3)
    out$pstem[pos] <- prop[, "pstem"]; out$pbark[pos] <- prop[, "pbark"]
    out$pbranches[pos] <- prop[, "pbranches"]; out$pfol[pos] <- prop[, "pfol"]
  }
  out
}

# Total stemwood (equations 1 to 3: b_m + b_n + b_s) as a function of b_m, with the factor lower
# limit of CBMutils::m3ToAGB() (1). The volume argument of nmfac() and sapfac() only feeds a range
# message, so b_m is passed there.
.stemOfB_m <- function(bm, params) {
  suppressMessages({
    eq2 <- CBMutils::nmfac(bm, bm, bTable4 = params$table4, lowerLimit = 1)
    eq3 <- CBMutils::sapfac(eq2, bm, bTable5 = params$table5, lowerLimit = 1)
  })
  unname(bm + eq2[, "b_n"] + eq3)
}

# Stage models carry a stable identity, "<model>:<table set>" (attr "stageId"), so that
# attributeStages() recognises the same model on both sides even when the closures differ.
.withStageId <- function(id, fun) {
  attr(fun, "stageId") <- id
  fun
}

# ---- stage models -----------------------------------------------------------------------------

# stem: AGB times the stemwood share of the biomass-keyed Tables 6_tb and 7_tb (CBMutils::biomPropAGB()).
# A 7_tb row without its biomass range (`biom_min`, `biom_max`; e.g. 3400/SK/6) applies the 6_tb
# curve at every biomass, with no caps: flagged low confidence.
agbKeyedOn <- function(set = "nfi_current") {
  member <- "Stage model 'agbKeyed'"
  .withStageId(paste0("agbKeyed:", set), function(x, tables) {
    tb <- .needSet(tables, set, member)
    p6 <- .rowsByKey(x, tb$table6_tb, c("a1", "a2", "a3", "b1", "b2", "b3", "c1", "c2", "c3"),
                     member, set, "table6_tb")
    p7 <- .rowsByKey(x, tb$table7_tb, c("biom_min", "biom_max", "p_sw_low", "p_sb_low", "p_br_low",
                                        "p_fl_low", "p_sw_high", "p_sb_high", "p_br_high", "p_fl_high"),
                     member, set, "table7_tb")
    prm <- cbind(data.table::data.table(B = x$AGB), p6, p7)
    out <- numeric(nrow(x))
    g <- .keyGroups(x)
    for (k in names(g)) {
      idx <- g[[k]]
      out[idx] <- tryCatch(unname(x$AGB[idx] * CBMutils::biomPropAGB(.subsetRows(prm, idx))[, "pstem"]),
                           error = function(e) .keyError(e, member, set, k))
      .checkFinite(list(stem = out[idx]), member, set, k)
    }
    attr(out, "lowConfidence") <- is.na(p7$biom_min) | is.na(p7$biom_max)
    out
  })
}

# merch: CBMutils' propMerch() share of total stemwood, from tableMerch. A row with only `cap`
# (a, b or k missing) gives the constant share `cap` and is flagged low confidence.
tableMerchOn <- function(set = "tableMerch") {
  member <- "Stage model 'tableMerch'"
  .withStageId(paste0("tableMerch:", set), function(stem, x, tables) {
    tm <- .needSet(tables, set, member)
    if (!"minAge" %in% names(tm)) { tm <- data.table::copy(tm); tm[, minAge := 0] }
    rows <- .rowsByKey(x, tm, c("a", "b", "k", "cap", "minAge"), member, set, "tableMerch")
    noCap <- is.na(rows$cap)
    if (any(noCap))
      stop(sprintf("%s: tableMerch has no `cap` for key(s) %s.", member,
                   paste(unique(.keyOf(x)[noCap]), collapse = ", ")), call. = FALSE)
    capOnly <- is.na(rows$a) | is.na(rows$b) | is.na(rows$k)
    out <- numeric(length(stem))
    g <- .keyGroups(x)
    for (k in names(g)) {
      idx <- g[[k]]
      out[idx] <- tryCatch(.propMerch()(stem[idx], x$age[idx], .subsetRows(rows, idx)) * stem[idx],
                           error = function(e) .keyError(e, member, set, k))
      .checkFinite(list(merchStem = out[idx]), member, set, k)
    }
    attr(out, "lowConfidence") <- capOnly
    out
  })
}

# CBMutils' propMerch() is not exported; reached through its namespace.
.propMerch <- function() utils::getFromNamespace("propMerch", "CBMutils")

# Blend across an ambiguous range: the same rule as the boudewynInverse chain. `target` lies in the
# dip of the forward curve `fwd` between `lo` (smallest root) and `hi` (largest root); the result
# moves from `lo` to `hi` with the position of `target` between the dip's trough and peak values.
.blendRoots <- function(target, lo, hi, fwd) {
  edges <- vapply(seq_along(target), function(i) {
    v <- seq(lo[i], hi[i], length.out = 401)
    f <- fwd(v)
    a <- stats::optimize(fwd, range(v[max(1, which.min(f) - 1):min(401, which.min(f) + 1)]))$objective
    b <- stats::optimize(fwd, range(v[max(1, which.max(f) - 1):min(401, which.max(f) + 1)]),
                         maximum = TRUE)$objective
    c(min(a, f), max(b, f))
  }, numeric(2))
  w <- (target - edges[1, ]) / (edges[2, ] - edges[1, ])
  lo + pmin(pmax(w, 0), 1) * (hi - lo)
}

# merch: inverse of equations 2-3 given total stemwood (CBMutils::b_mFromStem()). Where several b_m
# give the stem, the blend between the smallest and the largest (flagged low confidence); stem
# beyond the curve's reach gives 0 with a warning, flagged.
eq23InverseOn <- function(set = "nfi_current") {
  member <- "Stage model 'eq23Inverse'"
  .withStageId(paste0("eq23Inverse:", set), function(stem, x, tables) {
    tb <- .needSet(tables, set, member)
    pk <- .paramsByKey(x, tb, member, set, tables = "3-5")
    out <- numeric(length(stem))
    low <- logical(length(stem))
    for (i in seq_along(pk$groups)) {
      idx <- pk$groups[[i]]
      p <- pk$params[[i]]
      key <- names(pk$groups)[i]
      tryCatch({
        r <- CBMutils::b_mFromStem(stem[idx], p)
        bm <- r$b_m
        amb <- which(r$ambiguous %in% TRUE)
        if (length(amb))
          bm[amb] <- .blendRoots(stem[idx][amb], r$b_m[amb], r$b_mMax[amb],
                                 function(b) .stemOfB_m(b, p))
      }, error = function(e) .keyError(e, member, set, key))
      .checkFinite(list(merchStem = bm[!is.na(bm)]), member, set, key)   # NA: unreachable, below
      out[idx] <- bm
      low[idx] <- r$ambiguous %in% TRUE
    }
    unresolved <- is.na(out)
    if (any(unresolved)) {
      warning(sprintf("eq23Inverse: %d row(s) with unreachable stemwood; set to 0 and flagged low confidence.",
                      sum(unresolved)), call. = FALSE)
      out[unresolved] <- 0
    }
    attr(out, "lowConfidence") <- low | unresolved
    out
  })
}

# volume: inverse of equation 1 (CBMutils::b_mToM3()), flagged low confidence above Table 3 `volm`.
eq1InverseOn <- function(set = "nfi_current") {
  member <- "Stage model 'eq1Inverse'"
  .withStageId(paste0("eq1Inverse:", set), function(merchStem, x, tables) {
    t3 <- as.data.frame(.needSet(tables, set, member)$table3)
    kt <- .keyOf(t3)
    g <- .keyGroups(x)
    absent <- names(g)[!names(g) %in% kt]
    if (length(absent)) .missingKeys(member, set, "table3", absent)
    vol <- numeric(length(merchStem))
    low <- logical(length(merchStem))
    for (k in names(g)) {
      idx <- g[[k]]
      rows <- t3[kt == k, , drop = FALSE]
      vol[idx] <- tryCatch(CBMutils::b_mToM3(merchStem[idx], rows),
                           error = function(e) .keyError(e, member, set, k))
      .checkFinite(list(vol = vol[idx]), member, set, k)
      volm <- rows$volm[1]
      low[idx] <- !is.na(volm) & vol[idx] > volm
    }
    data.table::data.table(vol = vol, lowConfidence = low)
  })
}

# ---- whole-chain members ----------------------------------------------------------------------

# Exact inverse of the forward chain (CBMutils::AGBtoM3()) with the blend across ambiguous ranges:
# the body of biomass_yieldTablesWS3's boudewynBiomassToVol() (module version 0.3.x), moved
# unchanged except that age is handled by the onset rule and AGB arrives in t/ha. Reports `stem`
# and `merchStem` of the forward chain at the solved volume.
.inverseChainOn <- function(set, name) {
  chain <- function(x, tables) {
    tb <- .needSet(tables, set, sprintf("Method '%s'", name))
    pk <- .paramsByKey(x, tb, sprintf("Method '%s'", name), set)
    n <- nrow(x)
    volOut <- stemOut <- merchOut <- numeric(n)
    lowOut <- logical(n)
    nUnresolved <- 0L
    member <- sprintf("Method '%s'", name)
    for (gi in seq_along(pk$groups)) {
      idx <- pk$groups[[gi]]
      params <- pk$params[[gi]]
      key <- names(pk$groups)[gi]
      B <- x$AGB[idx]
      tryCatch({   # today's body, kept at its original indentation
      inv <- CBMutils::AGBtoM3(B, params)
      vol <- inv$vol
      amb <- which(inv$ambiguous %in% TRUE)
      if (length(amb) > 0) {
        # trough and peak biomass of the dip between each point's smallest and largest match
        edges <- vapply(amb, function(i) {
          v <- seq(inv$vol[i], inv$volMax[i], length.out = 401)
          f <- CBMutils::m3ToAGB(v, params)
          lo <- stats::optimize(function(x) CBMutils::m3ToAGB(x, params), range(v[max(1, which.min(f) - 1):min(401, which.min(f) + 1)]))$objective
          hi <- stats::optimize(function(x) CBMutils::m3ToAGB(x, params), range(v[max(1, which.max(f) - 1):min(401, which.max(f) + 1)]), maximum = TRUE)$objective
          c(min(lo, f), max(hi, f))
        }, numeric(2))
        w <- (B[amb] - edges[1, ]) / (edges[2, ] - edges[1, ])
        vol[amb] <- inv$vol[amb] + pmin(pmax(w, 0), 1) * (inv$volMax[amb] - inv$vol[amb])
      }
      }, error = function(e) .keyError(e, member, set, key))
      unresolved <- is.na(vol)
      nUnresolved <- nUnresolved + sum(unresolved)
      vol[unresolved] <- 0
      volOut[idx] <- pmax(0, vol)
      lowOut[idx] <- (inv$lowConfidence & vol > 0) %in% TRUE | unresolved
      parts <- tryCatch(.forwardParts(volOut[idx], params),
                        error = function(e) .keyError(e, member, set, key))
      stemOut[idx] <- parts$b_m + parts$b_n + parts$b_s
      merchOut[idx] <- parts$b_m
      .checkFinite(list(vol = volOut[idx], stem = stemOut[idx], merchStem = merchOut[idx]),
                   member, set, key)
    }
    if (nUnresolved > 0)
      warning(sprintf("%s: %d row(s) with missing or unreachable biomass; volume set to 0 and flagged low confidence.",
                      name, nUnresolved), call. = FALSE)
    data.table::data.table(vol = volOut, lowConfidence = lowOut, stem = stemOut, merchStem = merchOut)
  }
  # Stage models for attributeStages(): equations 2-3 and 1 inverted on the same table set.
  attr(chain, "attributionStages") <- list(merch = eq23InverseOn(set), volume = eq1InverseOn(set))
  attr(chain, "stageId") <- paste0("inverseChain:", set)
  chain
}

# Volume to biomass: the forward chain (CBMutils::m3ToAGB()) with its components. stem = b_m + b_n +
# b_s and merchStem = b_m; bark, branches and foliage share the rest of AGB in the Table 6-7
# proportions (rescaled to sum exactly to 1 - pstem, which matters only where the Table 7
# proportions, rounded to 3 digits, do not sum to 1).
.forwardChainOn <- function(set, name) {
  function(x, tables) {
    tb <- .needSet(tables, set, sprintf("Method '%s'", name))
    pk <- .paramsByKey(x, tb, sprintf("Method '%s'", name), set)
    n <- nrow(x)
    res <- lapply(stats::setNames(nm = c("AGB", "stem", "merchStem", "bark", "branches", "foliage")),
                  function(i) numeric(n))
    member <- sprintf("Method '%s'", name)
    for (gi in seq_along(pk$groups)) {
      idx <- pk$groups[[gi]]
      key <- names(pk$groups)[gi]
      pt <- tryCatch(.forwardParts(x$vol[idx], pk$params[[gi]]),
                     error = function(e) .keyError(e, member, set, key))
      stem <- pt$b_m + pt$b_n + pt$b_s
      rest <- pt$AGB - stem
      other <- pt$pbark + pt$pbranches + pt$pfol
      res$AGB[idx] <- pt$AGB
      res$stem[idx] <- stem
      res$merchStem[idx] <- pt$b_m
      res$bark[idx] <- rest * pt$pbark / other
      res$branches[idx] <- rest * pt$pbranches / other
      res$foliage[idx] <- rest * pt$pfol / other
      .checkFinite(lapply(res, function(v) v[idx]), member, set, key)
    }
    data.table::as.data.table(res)
  }
}

# ---- registration -----------------------------------------------------------------------------

.registerBoudewyn <- function() {
  registerMerchVolumeStage("stem", "agbKeyed", agbKeyedOn("nfi_current"), tables = "nfi_current",
                           overwrite = TRUE)
  registerMerchVolumeStage("merch", "tableMerch", tableMerchOn("tableMerch"), tables = "tableMerch",
                           overwrite = TRUE)
  registerMerchVolumeStage("merch", "eq23Inverse", eq23InverseOn("nfi_current"),
                           tables = "nfi_current", overwrite = TRUE)
  registerMerchVolumeStage("volume", "eq1Inverse", eq1InverseOn("nfi_current"),
                           tables = "nfi_current", overwrite = TRUE)
  registerMerchVolumeMethod("boudewynSplit", list(
    onset = "ageThreshold",
    stages = list(stem = "agbKeyed", merch = "tableMerch", volume = "eq1Inverse"),
    tables = c("nfi_current", "tableMerch"),
    label = "Boudewyn2007 split (6_tb, tableMerch, eq. 1)"), overwrite = TRUE)
  registerMerchVolumeMethod("boudewynHybrid", list(
    onset = "ageThreshold",
    stages = list(stem = "agbKeyed", merch = "eq23Inverse", volume = "eq1Inverse"),
    tables = "nfi_current",
    label = "Boudewyn2007 hybrid (6_tb, eq. 2-3, eq. 1)"), overwrite = TRUE)
  registerMerchVolumeMethod("boudewynInverse", list(
    onset = "ageThreshold", chain = .inverseChainOn("nfi_current", "boudewynInverse"),
    tables = "nfi_current", label = "Boudewyn2007 exact inverse (CBMutils::AGBtoM3)"), overwrite = TRUE)
  registerMerchVolumeMethod("boudewynInverse2007", list(
    onset = "ageThreshold", chain = .inverseChainOn("nfi_2007", "boudewynInverse2007"),
    tables = "nfi_2007", label = "Boudewyn2007 exact inverse, 2007 printed tables"), overwrite = TRUE)
  registerMerchVolumeMethod("boudewynForward", list(
    direction = "toBiomass", chain = .forwardChainOn("nfi_current", "boudewynForward"),
    tables = "nfi_current", label = "Boudewyn2007 volume to biomass"), overwrite = TRUE)
  registerMerchVolumeMethod("boudewynForward2007", list(
    direction = "toBiomass", chain = .forwardChainOn("nfi_2007", "boudewynForward2007"),
    tables = "nfi_2007", label = "Boudewyn2007 volume to biomass, 2007 printed tables"),
    overwrite = TRUE)
  invisible()
}

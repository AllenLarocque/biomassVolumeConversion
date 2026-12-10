# Table sets: where each file comes from, how it is read and normalised, and the version records.

.nfiBase <- "https://nfi.nfis.org/resources/biomass_models/"
.tableMerchUrl <- "https://drive.google.com/file/d/1wa2QMd7Eo-bPpfigchdpPPPxo7NVpPiC"

# Files of each table set, named by table.
.tableSources <- list(
  nfi_current = c(table3 = "appendix2_table3.csv", table4 = "appendix2_table4.csv",
                  table5 = "appendix2_table5.csv", table6 = "appendix2_table6.csv",
                  table7 = "appendix2_table7.csv", table6_tb = "appendix2_table6_tb.csv",
                  table7_tb = "appendix2_table7_tb.csv"),
  nfi_2007 = c(table3 = "appendix2_table3_v2.csv", table4 = "appendix2_table4_v2.csv",
               table5 = "appendix2_table5_v2.csv", table6 = "appendix2_table6_v2.csv",
               table7 = "appendix2_table7_v2.csv"),
  tableMerch = c(tableMerch = "merchantabilityParams.csv"))

.versionPrefix <- c(nfi_current = "NFI-current", nfi_2007 = "NFI-2007", tableMerch = "tableMerch")

.tableUrl <- function(set, file) if (set == "tableMerch") .tableMerchUrl else paste0(.nfiBase, file)

# The 2007 files key Table 5 on the predominant-genus classes of Boudewyn et al. (2007), Appendix 7
# (BC-X-411, p. 107): 1 spruce, 2 pine, 3 fir, 4 hemlock, 5 Douglas-fir, 6 larch, 7 cedar and other
# conifers (Thuja, Juniperus, Taxus, Chamaecyparis), 8 unspecified conifers, 9 poplar, 10 birch,
# 11 maple, 12 other broadleaved species (the named hardwood genera, Carya to Sorbus), 13 unspecified
# broadleaved species. The 2007 Table 3 gets its class from the species code (Appendix 7 species
# list), by genus code (canfi_species %/% 100):
.class2007 <- c(`1` = 1L, `2` = 2L, `3` = 3L, `4` = 4L, `5` = 5L, `6` = 6L,
                `7` = 7L, `8` = 7L, `9` = 7L, `10` = 7L,          # Thuja, Juniperus, Taxus, Chamaecyparis
                `11` = 8L,                                        # 1100 other softwoods, 1150 unspecified softwoods
                `12` = 9L, `13` = 10L, `14` = 11L,
                `15` = 12L,                                       # 1500 other hardwoods (1550: class 13, below)
                stats::setNames(rep(12L, 24L), 16:39))            # Carya ... Sorbus
# Species codes whose class is not that of their genus code.
.class2007Species <- c(`1550` = 13L)                               # unspecified broadleaved species
# Codes 4000 (tolerant hardwoods), 4500, 5000 (intolerant hardwoods) and 5500 are species groups with
# no single predominant genus: no class, so the Table 5 lookup stops on them, naming the key.
.classOf2007 <- function(canfi_species) {
  cls <- unname(.class2007[as.character(canfi_species %/% 100L)])
  sp <- as.character(canfi_species)
  hit <- sp %in% names(.class2007Species)
  cls[hit] <- unname(.class2007Species[sp[hit]])
  cls
}

#' Load the parameter tables of the registered methods
#'
#' Fetches the table sets that `methods` declare (and only those), with
#' `reproducible::prepInputs(url =, destinationPath = dir, targetFile =, fun = NA)`, one call per
#' file, and reads them with [data.table::fread()]. Sets:
#' * `nfi_current`: NFI Appendix 2 Tables 3 to 7, 6_tb and 7_tb
#'   (`https://nfi.nfis.org/resources/biomass_models/appendix2_<table>.csv`), the current online set;
#' * `nfi_2007`: Tables 3 to 7 as printed in 2007 (NFI's "old version (as published)" files,
#'   `appendix2_<table>_v2.csv`, same folder);
#' * `tableMerch`: `merchantabilityParams.csv`, the merchantable-share parameters of LandRCBM, from
#'   Google Drive (`https://drive.google.com/file/d/1wa2QMd7Eo-bPpfigchdpPPPxo7NVpPiC`). On machines
#'   without a Google Drive login or service account, the download may need `googledrive`
#'   authentication (`googledrive::drive_auth()`); or pass the table with `tableMerch`.
#'
#' All tables are normalised to the current set's column names: `canfi_spec` becomes
#' `canfi_species` and header spaces are dropped; in the 2007 files `jur`, `eco` and `species` become
#' `juris_id`, `ecozone` and `canfi_species`, and Newfoundland's `NF` and Yukon's `YK` become `NL`
#' and `YT`, as in the current set, so Yukon keys reach the 2007 tables. The 2007 Table 5 has no
#' Yukon rows: [CBMutils::boudewynParamsM3()] uses the NT rows at the same ecozone instead, so
#' Yukon keys convert only in ecozones that NT covers in Table 5; the others stop at Table 5 with
#' an error naming the key. The 2007 Table 5 is keyed on the predominant-genus classes of
#' Boudewyn et al. (2007, Appendix 7; 1 spruce ... 12 other broadleaved species, 13 unspecified
#' broadleaved species), which stay numeric in `genus`; the 2007 Table 3 gets the class of each
#' species in `genus` (species groups such as 4000 tolerant hardwoods have none, and stop with an
#' error naming the key). `tableMerch` gets `minAge = 0` (the onset rule handles age).
#'
#' Some 2007 Table 4 and 5 rows have `a = 0` with a large exponent `b` (e.g. -2 897 571): the factor is
#' the constant `k`, but `0 * x^b` is `NaN` for small `x`. On load, `b` is set to 0 where `a` is 0,
#' which leaves the equation unchanged; `attr(tables$nfi_2007, "zeroAmplitude")` records the
#' number of rows changed per table.
#'
#' The 2007 Table 7 gives its proportions to 3 digits, so many of its sets of four proportions
#' (`p_sw_low`, `p_sb_low`, `p_br_low`, `p_fl_low`, and the same for `_high`) sum to 1 +/- 0.001 or
#' a little more, which [CBMutils::biomProp()] refuses. On load, each set that sums to between 0.99
#' and 1.01 is divided by its sum; sets further off are kept as they are, so the conversion stops on
#' those keys with an error naming them. `attr(tables$nfi_2007, "rescaled")` records the number of
#' table rows and of proportion sets rescaled and the largest adjustment (`|sum - 1|`). The
#' recorded SHA-256 is still that of the downloaded file (as for the `zeroAmplitude` change).
#'
#' A cached `merchantabilityParams.csv` (with its entry in `CHECKSUMS.txt`) is reused without
#' contacting Google Drive.
#'
#' Table sets a method declares that are not one of these three are left to the caller.
#'
#' @param methods Methods whose tables to load: names, method objects or a list of them (see
#'   [merchVolumeMethod()]). Default: every registered method.
#' @param dir Folder to download into (and look in first), e.g. a module's `inputPath(sim)`.
#' @param tableMerch `NULL` (fetch from Google Drive), the path of a local copy of
#'   `merchantabilityParams.csv`, or an already-loaded table. Used only when a method needs it.
#' @return A list with one element per loaded set (`nfi_current`, `nfi_2007`: named lists of
#'   `data.table`s; `tableMerch`: a `data.table`) and `versions`, a `data.table(set, file, sha256)`
#'   with the SHA-256 of every file (for a `tableMerch` given as a table, `file` is `NA` and
#'   `sha256` is the hash of its normalised key and parameter columns, so the same table read with
#'   [data.table::fread()] or [utils::read.csv()] gives the same version). `attr(, "paramVersion")` is a named character
#'   vector, one entry per loaded set, from [paramVersionOf()]; [merchVolume()] and
#'   [standBiomass()] copy it into their `paramVersion` column.
#' @export
merchVolumeTables <- function(methods = names(merchVolumeMethods()), dir, tableMerch = NULL) {
  if (missing(dir) || !.isString(dir)) stop("`dir` must be a folder path.", call. = FALSE)
  ms <- if (length(methods)) .resolveMethods(methods) else list()
  sets <- unique(unlist(lapply(ms, .methodTableSets)))
  sets <- intersect(names(.tableSources), sets)
  supplied <- NULL
  if ("tableMerch" %in% sets && !is.null(tableMerch)) {
    supplied <- tableMerch
    sets <- setdiff(sets, "tableMerch")
  }
  if (length(sets)) dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  paths <- lapply(stats::setNames(nm = sets), function(set) {
    files <- .tableSources[[set]]
    vapply(files, function(f) {
      # archive = NA: for the Google Drive file, prepInputs() otherwise asks Drive about the file
      # before it looks for the cached copy
      p <- if (set == "tableMerch")
        reproducible::prepInputs(url = .tableUrl(set, f), destinationPath = dir, targetFile = f,
                                 archive = NA, fun = NA)
      else reproducible::prepInputs(url = .tableUrl(set, f), destinationPath = dir, targetFile = f,
                                    fun = NA)
      p <- as.character(p)
      if (length(p) != 1L || !file.exists(p)) p <- file.path(dir, f)
      p
    }, character(1))
  })
  .readTableSets(paths, tableMerch = supplied)
}

# Reads the files of each set (`paths`: list set -> named character vector table -> file path) and
# builds the tables object. `tableMerch`, when given (a path or a table), stands in for the
# tableMerch set.
.readTableSets <- function(paths, tableMerch = NULL) {
  out <- list()
  versions <- list()
  for (set in intersect(names(.tableSources), names(paths))) {
    files <- paths[[set]]
    tabs <- lapply(stats::setNames(nm = names(files)), function(t) .readTableFile(set, t, files[[t]]))
    if (set == "nfi_2007") {
      rs <- .rescale2007Table7(tabs$table7)
      tabs$table7 <- rs$table
      zero <- c(table4 = 0L, table5 = 0L)
      for (t in c("table4", "table5")) {
        za <- .zeroAmplitude(tabs[[t]])
        tabs[[t]] <- za$table
        zero[[t]] <- za$n
      }
    }
    out[[set]] <- if (set == "tableMerch") tabs[[1]] else tabs
    if (set == "nfi_2007") {
      attr(out[[set]], "rescaled") <- rs$record
      attr(out[[set]], "zeroAmplitude") <- as.list(zero)
    }
    versions[[set]] <- data.table::data.table(
      set = set, file = basename(unname(files)),
      sha256 = vapply(unname(files), function(f) digest::digest(file = f, algo = "sha256"), ""))
  }
  if (!is.null(tableMerch)) {
    if (is.character(tableMerch)) {
      if (!.isString(tableMerch) || !file.exists(tableMerch))
        stop("`tableMerch` must be an existing file path or a table.", call. = FALSE)
      out$tableMerch <- .readTableFile("tableMerch", "tableMerch", tableMerch)
      versions$tableMerch <- data.table::data.table(
        set = "tableMerch", file = basename(tableMerch),
        sha256 = digest::digest(file = tableMerch, algo = "sha256"))
    } else if (is.data.frame(tableMerch)) {
      out$tableMerch <- .normaliseTable("tableMerch", "tableMerch", data.table::as.data.table(tableMerch))
      versions$tableMerch <- data.table::data.table(
        set = "tableMerch", file = NA_character_,
        sha256 = .tableMerchHash(out$tableMerch))
    } else {
      stop("`tableMerch` must be NULL, a file path or a table.", call. = FALSE)
    }
  }
  sets <- intersect(names(.tableSources), names(out))
  out <- out[sets]
  out$versions <- if (length(versions)) data.table::rbindlist(versions[sets])
  else data.table::data.table(set = character(), file = character(), sha256 = character())
  attr(out, "paramVersion") <- vapply(stats::setNames(nm = sets), function(s) paramVersionOf(out, s), "")
  out
}

.readTableFile <- function(set, table, path) {
  dt <- data.table::fread(path, fill = TRUE, showProgress = FALSE)
  .normaliseTable(set, table, dt)
}

.normaliseTable <- function(set, table, dt) {
  dt <- data.table::copy(dt)
  data.table::setnames(dt, trimws(names(dt)))
  data.table::setnames(dt, "canfi_spec", "canfi_species", skip_absent = TRUE)
  if (set == "nfi_2007") {
    data.table::setnames(dt, c("jur", "eco"), c("juris_id", "ecozone"), skip_absent = TRUE)
    if (table == "table5") {
      dt[, genus := as.integer(genus)]              # predominant-genus class (Appendix 7)
    } else {
      data.table::setnames(dt, "species", "canfi_species", skip_absent = TRUE)
    }
    if (table == "table3") dt[, genus := .classOf2007(as.integer(canfi_species))]
    # 2007 jurisdiction codes that differ from the current tables (and callers)
    dt[juris_id == "NF", juris_id := "NL"]           # Newfoundland and Labrador
    dt[juris_id == "YK", juris_id := "YT"]           # Yukon
  }
  if ("juris_id" %in% names(dt)) dt[, juris_id := as.character(juris_id)]
  if ("ecozone" %in% names(dt)) dt[, ecozone := as.integer(ecozone)]
  if ("canfi_species" %in% names(dt)) dt[, canfi_species := as.integer(canfi_species)]
  if (set == "tableMerch") dt[, minAge := 0]
  dt[]
}

# The 2007 printed Table 7 gives each set of four proportions (stemwood, bark, branches, foliage;
# `_low` and `_high`) to 3 digits, so many sum to 1 +/- 0.001 or a little more, which
# CBMutils::biomProp() refuses (it allows 0.001). Sets within 0.01 of 1 are divided by their sum;
# sets further off are kept, so biomProp() stops on them. Returns the table and a record:
# `rows` (table rows with at least one set rescaled), `sets` (proportion sets rescaled) and
# `maxAdjustment` (largest |sum - 1| among them).
.rescale2007Table7 <- function(t7) {
  t7 <- data.table::copy(t7)
  nSets <- 0L; maxAdj <- 0; touched <- logical(nrow(t7))
  for (side in c("low", "high")) {
    cols <- paste0(c("p_sw_", "p_sb_", "p_br_", "p_fl_"), side)
    if (!all(cols %in% names(t7))) next
    m <- as.matrix(t7[, cols, with = FALSE])
    tot <- rowSums(m)
    dev <- abs(tot - 1)
    # bounds with a floating-point allowance (0.99 - 1 is not exactly -0.01); 1e-9: noise is no rescale
    fix <- which(!is.na(tot) & tot >= 0.99 - 1e-9 & tot <= 1.01 + 1e-9 & dev > 1e-9)
    if (length(fix)) {
      m[fix, ] <- m[fix, , drop = FALSE] / tot[fix]
      for (j in seq_along(cols)) data.table::set(t7, j = cols[j], value = m[, j])
      nSets <- nSets + length(fix)
      maxAdj <- max(maxAdj, dev[fix])
      touched[fix] <- TRUE
    }
  }
  list(table = t7, record = list(rows = sum(touched), sets = nSets, maxAdjustment = maxAdj))
}

# 2007 Table 4/5 rows with a = 0: the factor k + a * x^b is the constant k, but with a large
# negative b, x^b overflows for small x and 0 * Inf is NaN. Setting b = 0 there keeps the equation.
.zeroAmplitude <- function(tbl) {
  if (!all(c("a", "b") %in% names(tbl))) return(list(table = tbl, n = 0L))
  tbl <- data.table::copy(tbl)
  hit <- which(!is.na(tbl$a) & tbl$a == 0 & !is.na(tbl$b) & tbl$b != 0)
  if (length(hit)) data.table::set(tbl, i = hit, j = "b", value = 0)
  list(table = tbl, n = length(hit))
}

# Hash of a tableMerch given as a table: its key and parameter columns in a fixed order and type, so
# the version does not depend on how the table was read.
.tableMerchHash <- function(tm) {
  df <- data.frame(juris_id = as.character(tm$juris_id), ecozone = as.integer(tm$ecozone),
                   canfi_species = as.integer(tm$canfi_species), a = as.double(tm$a),
                   b = as.double(tm$b), k = as.double(tm$k), cap = as.double(tm$cap),
                   stringsAsFactors = FALSE)
  digest::digest(df, algo = "sha256")
}

#' Parameter version of a table set
#'
#' The version string recorded in `paramVersion` and in consumers' cache keys:
#' `NFI-current@<8 hex>`, `NFI-2007@<8 hex>` and `tableMerch@<8 hex>`.
#'
#' For `nfi_current` and `nfi_2007` the 8 hexadecimal digits identify every file of the set: they
#' are the first 8 of the SHA-256 of the set's `"<file>:<sha256>"` pairs from `tables$versions`,
#' sorted (C-locale order) and joined with newlines. So an edit to any file of the set (e.g.
#' Table 6_tb, which `boudewynSplit` reads, or the 2007 Table 5) gives a new version. Exactly the
#' files recorded in `tables$versions` for the set are hashed: [merchVolumeTables()] always loads
#' and records every file of a set, whichever methods asked for it, so its versions depend only on
#' the file contents; a tables object recording a different subset of a set's files has a
#' different version. If any recorded entry of the set lacks its file name or SHA-256 (`NA`,
#' empty, or `tables$versions` has no `file` or `sha256` column), the version is `NA_character_`.
#'
#' For `tableMerch` they are the first 8 of the SHA-256 of `merchantabilityParams.csv`, or of the
#' normalised table when it was given as a table.
#'
#' The full SHA-256 of every file is in `tables$versions`.
#'
#' @param tables A tables object from [merchVolumeTables()].
#' @param set One of `"nfi_current"`, `"nfi_2007"`, `"tableMerch"`.
#' @return A string; `NA_character_` when the set was not loaded, or (`nfi_current`,
#'   `nfi_2007`) when an entry of the set in `tables$versions` is incomplete.
#' @export
paramVersionOf <- function(tables, set) {
  if (!.isString(set) || !set %in% names(.versionPrefix))
    stop("`set` must be one of ", paste0("'", names(.versionPrefix), "'", collapse = ", "), ".",
         call. = FALSE)
  v <- tables$versions
  if (is.null(v) || !set %in% v$set) return(NA_character_)
  # plain vectors: inside data.table's [ ], `set` would be read as the column
  use <- which(v$set == set)
  sha <- v$sha256[use]
  if (length(sha) == 0L) return(NA_character_)
  if (set != "tableMerch") {
    # every file of the set: a digest of its sorted file:sha256 pairs; an incomplete pair (file
    # contents unknown, or a missing `file`/`sha256` column) gives no version rather than one that
    # looks valid. [[ ]]: exact column names
    f <- as.character(v[["file"]][use])
    sha <- as.character(v[["sha256"]][use])
    if (length(f) != length(use) || length(sha) != length(use) ||
        anyNA(f) || anyNA(sha) || any(!nzchar(f)) || any(!nzchar(sha))) return(NA_character_)
    pairs <- sort(paste0(f, ":", sha), method = "radix")
    sha <- digest::digest(paste(pairs, collapse = "\n"), algo = "sha256", serialize = FALSE)
  }
  paste0(.versionPrefix[[set]], "@", substr(sha[1], 1L, 8L))
}

utils::globalVariables(c("genus", "canfi_genus", "canfi_species", "juris_id", "ecozone", "minAge"))

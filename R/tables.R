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

# The 2007 files code genera by number. Table 5 genus numbers, as the current NFI Table 5 names them
# (its canfi_genus and genus columns); 12 and 13 are both generic hardwoods there.
.genusTable5 <- c(`1` = "PICE", `2` = "PINU", `3` = "ABIE", `4` = "TSUG", `5` = "PSEU", `6` = "LARI",
                  `7` = "THUJ", `8` = "GENC", `9` = "POPU", `10` = "BETU", `11` = "ACER",
                  `12` = "GENH", `13` = "GENH")
# Genus of a CanFI species code (canfi_species %/% 100), as the current NFI Table 3 names them.
# Codes the current Table 3 gives two genera (19, 29, 39) or none (40, 45, 50, 55) are left out:
# their genus is NA and the Table 5 lookup stops on them with an error naming the key.
.genusOfSpecies <- c(`1` = "PICE", `2` = "PINU", `3` = "ABIE", `4` = "TSUG", `5` = "PSEU",
                     `6` = "LARI", `7` = "THUJ", `8` = "JUNI", `9` = "TAXU", `10` = "CHAM",
                     `11` = "GENC", `12` = "POPU", `13` = "BETU", `14` = "ACER", `15` = "GENH",
                     `16` = "CARY", `17` = "JUGL", `18` = "ALNU", `20` = "FAGU", `21` = "QUER",
                     `22` = "ULMU", `26` = "SASS", `27` = "PLAT", `28` = "PRUN", `30` = "TILI",
                     `33` = "ARBU", `34` = "FRAX", `35` = "SALI")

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
#' `juris_id`, `ecozone` and `canfi_species`, Newfoundland's `NF` becomes `NL`, numeric Table 5
#' genera become the current genus codes (`PICE`, ...), and Table 3 gets a `genus` column from the
#' species code. `tableMerch` gets `minAge = 0` (the onset rule handles age).
#'
#' The 2007 Table 7 gives its proportions to 3 digits, so many of its sets of four proportions
#' (`p_sw_low`, `p_sb_low`, `p_br_low`, `p_fl_low`, and the same for `_high`) sum to 1 +/- 0.001 or
#' a little more, which [CBMutils::biomProp()] refuses. On load, each set that sums to within 0.01
#' of 1 is divided by its sum; sets further off are kept as they are, so the conversion stops on
#' those keys with an error naming them. `attr(tables$nfi_2007, "rescaled")` records the number of
#' table rows and of proportion sets rescaled and the largest adjustment (`|sum - 1|`). The
#' recorded SHA-256 is still that of the downloaded file.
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
#'   `sha256` is the hash of the serialised table). `attr(, "paramVersion")` is a named character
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
      p <- reproducible::prepInputs(url = .tableUrl(set, f), destinationPath = dir, targetFile = f,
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
    }
    out[[set]] <- if (set == "tableMerch") tabs[[1]] else tabs
    if (set == "nfi_2007") attr(out[[set]], "rescaled") <- rs$record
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
        sha256 = digest::digest(as.data.frame(tableMerch), algo = "sha256"))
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
      data.table::setnames(dt, "genus", "canfi_genus")
      dt[, genus := unname(.genusTable5[as.character(canfi_genus)])]
    } else {
      data.table::setnames(dt, "species", "canfi_species", skip_absent = TRUE)
    }
    if (table == "table3")
      dt[, genus := unname(.genusOfSpecies[as.character(canfi_species %/% 100L)])]
    dt[juris_id == "NF", juris_id := "NL"]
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
    fix <- which(!is.na(tot) & dev > 1e-9 & dev <= 0.01)   # 1e-9: floating-point noise is not a rescale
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

#' Parameter version of a table set
#'
#' The version string recorded in `paramVersion` and in consumers' cache keys:
#' `NFI-current@<8 hex>` and `NFI-2007@<8 hex>` (the first 8 hexadecimal digits of the SHA-256 of
#' that set's Table 3 file) and `tableMerch@<8 hex>` (of `merchantabilityParams.csv`, or of the
#' serialised table when it was given as a table). The full SHA-256 of every file is in
#' `tables$versions`.
#'
#' @param tables A tables object from [merchVolumeTables()].
#' @param set One of `"nfi_current"`, `"nfi_2007"`, `"tableMerch"`.
#' @return A string; `NA_character_` when the set was not loaded.
#' @export
paramVersionOf <- function(tables, set) {
  if (!.isString(set) || !set %in% names(.versionPrefix))
    stop("`set` must be one of ", paste0("'", names(.versionPrefix), "'", collapse = ", "), ".",
         call. = FALSE)
  v <- tables$versions
  if (is.null(v) || !set %in% v$set) return(NA_character_)
  # plain vectors: inside data.table's [ ], `set` would be read as the column
  use <- v$set == set
  if (set != "tableMerch") use <- use & v$file %in% .tableSources[[set]][["table3"]]
  sha <- v$sha256[which(use)]
  if (length(sha) == 0L) return(NA_character_)
  paste0(.versionPrefix[[set]], "@", substr(sha[1], 1L, 8L))
}

utils::globalVariables(c("genus", "canfi_genus", "canfi_species", "juris_id", "ecozone", "minAge"))

# merchVolumeTables() on a local fixture folder (no network), and the forward members.

localOpts <- function() {
  old <- options(reproducible.inputPaths = NULL, reproducible.urlLog = FALSE,
                 reproducible.verbose = -2)
  function() options(old)
}

sha <- function(path) digest::digest(file = path, algo = "sha256")

test_that("merchVolumeTables records SHA-256 per file and loads only the sets the methods need", {
  restore <- localOpts(); on.exit(restore(), add = TRUE)
  nfiFiles <- setdiff(names(fixtureCsv), "merchantabilityParams.csv")
  d <- fixtureDir(nfiFiles, checksums = TRUE)
  current <- c("appendix2_table3.csv", "appendix2_table4.csv", "appendix2_table5.csv",
               "appendix2_table6.csv", "appendix2_table7.csv", "appendix2_table6_tb.csv",
               "appendix2_table7_tb.csv")

  tb <- merchVolumeTables("boudewynInverse", dir = d)
  expect_setequal(setdiff(names(tb), "versions"), "nfi_current")
  expect_setequal(names(tb$nfi_current), c(paste0("table", 3:7), "table6_tb", "table7_tb"))
  expect_s3_class(tb$versions, "data.table")
  expect_identical(names(tb$versions), c("set", "file", "sha256"))
  expect_setequal(tb$versions$file, current)
  expect_true(all(tb$versions$set == "nfi_current"))
  expect_identical(tb$versions$sha256, vapply(file.path(d, tb$versions$file), sha, "", USE.NAMES = FALSE))
  # the version identifies all seven files: the digest of the sorted file:sha256 pairs
  setDigest <- function(files) {
    pairs <- sort(paste0(files, ":", vapply(file.path(d, files), sha, "", USE.NAMES = FALSE)),
                  method = "radix")
    substr(digest::digest(paste(pairs, collapse = "\n"), algo = "sha256", serialize = FALSE), 1, 8)
  }
  expect_identical(attr(tb, "paramVersion"), c(nfi_current = paste0("NFI-current@", setDigest(current))))
  expect_identical(paramVersionOf(tb, "nfi_current"), attr(tb, "paramVersion")[["nfi_current"]])
  expect_identical(paramVersionOf(tb, "nfi_2007"), NA_character_)

  tb07 <- merchVolumeTables(c("boudewynInverse2007", "boudewynForward2007"), dir = d)
  expect_setequal(setdiff(names(tb07), "versions"), "nfi_2007")
  expect_setequal(names(tb07$nfi_2007), paste0("table", 3:7))
  expect_match(paramVersionOf(tb07, "nfi_2007"), "^NFI-2007@[0-9a-f]{8}$")
  expect_identical(substr(paramVersionOf(tb07, "nfi_2007"), 10, 17),
                   setDigest(paste0("appendix2_table", 3:7, "_v2.csv")))
})

test_that("tableMerch is taken from the argument (a path or a table), with minAge 0", {
  restore <- localOpts(); on.exit(restore(), add = TRUE)
  d <- fixtureDir(setdiff(names(fixtureCsv), "merchantabilityParams.csv"), checksums = TRUE)
  m <- fixtureDir("merchantabilityParams.csv")
  mpath <- file.path(m, "merchantabilityParams.csv")
  tb <- merchVolumeTables(c("boudewynSplit", "boudewynInverse2007"), dir = d, tableMerch = mpath)
  expect_setequal(setdiff(names(tb), "versions"), c("nfi_current", "nfi_2007", "tableMerch"))
  expect_true(all(tb$tableMerch$minAge == 0))
  expect_identical(tb$versions[set == "tableMerch", sha256], sha(mpath))
  expect_identical(paramVersionOf(tb, "tableMerch"), paste0("tableMerch@", substr(sha(mpath), 1, 8)))
  expect_identical(names(attr(tb, "paramVersion")), c("nfi_current", "nfi_2007", "tableMerch"))
  # an already-loaded table
  tm <- data.table::fread(mpath)
  tb2 <- merchVolumeTables("boudewynSplit", dir = d, tableMerch = tm)
  expect_true(all(tb2$tableMerch$minAge == 0))
  expect_match(paramVersionOf(tb2, "tableMerch"), "^tableMerch@[0-9a-f]{8}$")
  expect_false("nfi_2007" %in% names(tb2))
  # methods not needing tableMerch do not load it, even when given
  expect_false("tableMerch" %in% names(merchVolumeTables("boudewynInverse", dir = d, tableMerch = tm)))
})

test_that("loaded tables are normalised to one schema (both NFI versions)", {
  tb <- fixtureTables()
  for (t in c("table6_tb", "table7_tb", "table3")) {
    expect_true(all(c("canfi_species", "juris_id", "ecozone") %in% names(tb$nfi_current[[t]])), info = t)
  }
  t3 <- tb$nfi_2007$table3
  expect_true(all(c("canfi_species", "juris_id", "ecozone", "genus", "a", "b", "volm") %in% names(t3)))
  # predominant-genus classes (Boudewyn et al. 2007, Appendix 7)
  expect_identical(t3[canfi_species == 105L, genus][1], 1L)
  expect_identical(t3[canfi_species == 1201L, genus][1], 9L)
  expect_true(all(c(1L, 2L, 9L, 7L, 12L, 13L) %in% tb$nfi_2007$table5$genus))
  expect_true("ecozone" %in% names(tb$nfi_2007$table6))
  expect_type(tb$nfi_2007$table3$canfi_species, "integer")
  p <- CBMutils::boudewynParamsM3(1201L, "BC", 9L, tb$nfi_2007)
  expect_identical(p$table5$genus, 9L)
})

test_that("standBiomass: boudewynForward gives CBMutils::m3ToAGB and components summing to AGB", {
  tb <- fixtureTables()
  for (set in c("nfi_current", "nfi_2007")) {
    m <- if (set == "nfi_current") "boudewynForward" else "boudewynForward2007"
    x <- data.table::data.table(vol = c(13.2, 100), canfi_species = 105L, juris_id = "BC", ecozone = 9L)
    out <- standBiomass(x, m, tables = tb)
    p <- CBMutils::boudewynParamsM3(105L, "BC", 9L, tb[[set]][paste0("table", 3:7)])
    expect_equal(out$AGB, CBMutils::m3ToAGB(x$vol, p), tolerance = 1e-10, info = m)
    expect_equal(out$stem + out$bark + out$branches + out$foliage, out$AGB, tolerance = 1e-12, info = m)
    expect_equal(out$merchStem, CBMutils::b_m(x$vol, p$table3), info = m)
    expect_true(all(out$stem > out$merchStem))
  }
})

test_that("round trip: merchVolume(standBiomass(vol)$AGB, 'boudewynInverse') returns vol", {
  tb <- fixtureTables()
  for (sp in c(101L, 105L, 204L, 1201L)) {
    x <- data.table::data.table(vol = c(13.2, 100), canfi_species = sp, juris_id = "BC", ecozone = 9L)
    fw <- standBiomass(x, "boudewynForward", tables = tb)
    back <- merchVolume(data.table::data.table(AGB = fw$AGB, age = 100L, canfi_species = sp,
                                               juris_id = "BC", ecozone = 9L),
                        "boudewynInverse", tables = tb)
    p <- CBMutils::boudewynParamsM3(sp, "BC", 9L, tb$nfi_current[paste0("table", 3:7)])
    unique1 <- !CBMutils::AGBtoM3(fw$AGB, p)$ambiguous
    expect_true(any(unique1))
    expectNear(back$vol[unique1], x$vol[unique1], 1e-6, info = sp)
  }
})

test_that("tableMerch = NULL reuses a cached merchantabilityParams.csv without contacting Drive", {
  restore <- localOpts(); on.exit(restore(), add = TRUE)
  proxies <- c("https_proxy", "http_proxy", "HTTPS_PROXY", "HTTP_PROXY", "no_proxy", "NO_PROXY")
  oldEnv <- Sys.getenv(proxies, unset = NA)
  on.exit({
    for (v in proxies) if (is.na(oldEnv[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(oldEnv[v]))
  }, add = TRUE)
  # any network attempt fails at once
  Sys.setenv(https_proxy = "http://127.0.0.1:9", http_proxy = "http://127.0.0.1:9",
             HTTPS_PROXY = "http://127.0.0.1:9", HTTP_PROXY = "http://127.0.0.1:9",
             no_proxy = "", NO_PROXY = "")
  d <- fixtureDir(checksums = TRUE)    # every file, merchantabilityParams.csv included
  tb <- merchVolumeTables("boudewynSplit", dir = d)
  mpath <- file.path(d, "merchantabilityParams.csv")
  expect_identical(tb$versions[set == "tableMerch", sha256], sha(mpath))
  expect_identical(paramVersionOf(tb, "tableMerch"), paste0("tableMerch@", substr(sha(mpath), 1, 8)))
  expect_true(all(tb$tableMerch$minAge == 0))
})

test_that("the version of a tableMerch given as a table does not depend on how it was read", {
  restore <- localOpts(); on.exit(restore(), add = TRUE)
  d <- fixtureDir(setdiff(names(fixtureCsv), "merchantabilityParams.csv"), checksums = TRUE)
  mpath <- file.path(fixtureDir("merchantabilityParams.csv"), "merchantabilityParams.csv")
  a <- merchVolumeTables("boudewynSplit", dir = d, tableMerch = data.table::fread(mpath))
  b <- merchVolumeTables("boudewynSplit", dir = d, tableMerch = utils::read.csv(mpath))
  expect_identical(paramVersionOf(a, "tableMerch"), paramVersionOf(b, "tableMerch"))
  expect_match(paramVersionOf(a, "tableMerch"), "^tableMerch@[0-9a-f]{8}$")
})

# The tables object built from the fixture files, after `edit(lines)` changes the lines of `file`.
fixtureTablesEdited <- function(file = NULL, edit = identity) {
  d <- fixtureDir()
  if (!is.null(file)) writeLines(edit(fixtureCsv[[file]]), file.path(d, file))
  src <- biomassVolumeConversion:::.tableSources
  paths <- lapply(src, function(files) stats::setNames(file.path(d, files), names(files)))
  biomassVolumeConversion:::.readTableSets(paths)
}

test_that("paramVersionOf identifies every file of a set, not only Table 3", {
  base <- fixtureTablesEdited()
  # identical files give identical versions (also from another folder)
  again <- fixtureTablesEdited()
  for (s in c("nfi_current", "nfi_2007", "tableMerch"))
    expect_identical(paramVersionOf(again, s), paramVersionOf(base, s), info = s)
  expect_match(paramVersionOf(base, "nfi_current"), "^NFI-current@[0-9a-f]{8}$")
  expect_match(paramVersionOf(base, "nfi_2007"), "^NFI-2007@[0-9a-f]{8}$")
  expect_match(paramVersionOf(base, "tableMerch"), "^tableMerch@[0-9a-f]{8}$")

  # one 6_tb coefficient (read by boudewynSplit) changes the current set's version only
  tb6 <- fixtureTablesEdited("appendix2_table6_tb.csv",
                             function(l) sub("^BC,9,105,PICE,GLA,,-1.636758", "BC,9,105,PICE,GLA,,-1.5", l))
  expect_false(identical(paramVersionOf(tb6, "nfi_current"), paramVersionOf(base, "nfi_current")))
  expect_match(paramVersionOf(tb6, "nfi_current"), "^NFI-current@[0-9a-f]{8}$")
  expect_identical(paramVersionOf(tb6, "nfi_2007"), paramVersionOf(base, "nfi_2007"))
  expect_identical(attr(tb6, "paramVersion")[["nfi_current"]], paramVersionOf(tb6, "nfi_current"))

  # one 2007 Table 5 row changes the 2007 set's version only
  tb5 <- fixtureTablesEdited("appendix2_table5_v2.csv",
                             function(l) sub("^AB,9,1,650,32,11.55899", "AB,9,1,650,32,12", l))
  expect_false(identical(paramVersionOf(tb5, "nfi_2007"), paramVersionOf(base, "nfi_2007")))
  expect_match(paramVersionOf(tb5, "nfi_2007"), "^NFI-2007@[0-9a-f]{8}$")
  expect_identical(paramVersionOf(tb5, "nfi_current"), paramVersionOf(base, "nfi_current"))
})

test_that("an NFI version is the digest of the set's sorted file:sha256 pairs", {
  tb <- fixtureTablesEdited()
  v <- tb$versions
  for (s in c("nfi_current", "nfi_2007")) {
    vs <- v[v$set == s]
    pairs <- sort(paste0(vs$file, ":", vs$sha256), method = "radix")
    h <- digest::digest(paste(pairs, collapse = "\n"), algo = "sha256", serialize = FALSE)
    pre <- c(nfi_current = "NFI-current", nfi_2007 = "NFI-2007")[[s]]
    expect_identical(paramVersionOf(tb, s), paste0(pre, "@", substr(h, 1, 8)), info = s)
  }
  # the row order of `versions` does not matter
  tb2 <- tb
  tb2$versions <- tb$versions[rev(seq_len(nrow(tb$versions)))]
  expect_identical(paramVersionOf(tb2, "nfi_current"), paramVersionOf(tb, "nfi_current"))
  # a different subset of files recorded gives a different version
  tb3 <- tb
  tb3$versions <- tb$versions[!(tb$versions$set == "nfi_current" &
                                  tb$versions$file == "appendix2_table7_tb.csv")]
  expect_false(identical(paramVersionOf(tb3, "nfi_current"), paramVersionOf(tb, "nfi_current")))
})

test_that("an NFI set with an incomplete file:sha256 pair in versions has no version", {
  tb <- fixtureTablesEdited()
  cur <- which(tb$versions$set == "nfi_current")
  broken <- function(col, value) {
    b <- tb
    b$versions <- data.table::copy(tb$versions)
    data.table::set(b$versions, i = cur[2], j = col, value = value)
    b
  }
  expect_identical(paramVersionOf(broken("sha256", NA_character_), "nfi_current"), NA_character_)
  expect_identical(paramVersionOf(broken("sha256", ""), "nfi_current"), NA_character_)
  expect_identical(paramVersionOf(broken("file", NA_character_), "nfi_current"), NA_character_)
  expect_identical(paramVersionOf(broken("file", ""), "nfi_current"), NA_character_)
  # the other set keeps its version
  expect_identical(paramVersionOf(broken("sha256", NA_character_), "nfi_2007"),
                   paramVersionOf(tb, "nfi_2007"))
  # a deliberate subset whose pairs are complete still gets a version
  sub <- tb
  sub$versions <- tb$versions[-cur[2]]
  expect_match(paramVersionOf(sub, "nfi_current"), "^NFI-current@[0-9a-f]{8}$")
})

test_that("an NFI set whose versions lack the file or sha256 column has no version", {
  tb <- fixtureTablesEdited()
  for (col in c("file", "sha256")) {
    b <- tb
    b$versions <- data.table::copy(tb$versions)[, (col) := NULL]
    expect_identical(paramVersionOf(b, "nfi_current"), NA_character_, info = col)
    expect_identical(paramVersionOf(b, "nfi_2007"), NA_character_, info = col)
  }
  # a plain data.frame, as a hand-built object would be
  expect_identical(paramVersionOf(list(versions = data.frame(set = "nfi_current", sha256 = "abc")),
                                  "nfi_current"), NA_character_)
  expect_identical(paramVersionOf(list(versions = data.frame(set = "nfi_2007", file = "a.csv")),
                                  "nfi_2007"), NA_character_)
  # complete hand-built entries still get a version
  expect_match(paramVersionOf(list(versions = data.frame(set = "nfi_current", file = "a.csv",
                                                         sha256 = "abc")), "nfi_current"),
               "^NFI-current@[0-9a-f]{8}$")
})

test_that("the 2007 tables' Yukon code YK is read as YT; YT keys convert where Table 5 has NT rows", {
  # Fixture shaped like the 2007 set: Yukon rows coded YK in Tables 3, 4, 6 and 7 (white spruce,
  # ecozones 4 and 12, copied from BC 9); Table 5 has no Yukon rows, and an NT row for class 1
  # (spruce) at ecozone 4 only (copied from BC 9). CBMutils::boudewynParamsM3() uses NT's Table 5
  # rows for Yukon at the same ecozone.
  add <- list(
    appendix2_table3_v2.csv = c("^BC,9,105,", "YK,4,105,", "YK,12,105,"),
    appendix2_table4_v2.csv = c("^BC,9,105,", "YK,4,105,", "YK,12,105,"),
    appendix2_table6_v2.csv = c("^BC,9,105,", "YK,4,105,", "YK,12,105,"),
    appendix2_table7_v2.csv = c("^BC,9,105,", "YK,4,105,", "YK,12,105,"),
    appendix2_table5_v2.csv = c("^BC,9,1,", "NT,4,1,"))
  d <- fixtureDir()
  for (f in names(add)) {
    lines <- fixtureCsv[[f]]
    row <- grep(add[[f]][1], lines, value = TRUE)
    expect_length(row, 1L)
    writeLines(c(lines, vapply(add[[f]][-1], function(to) sub(add[[f]][1], to, row), "")),
               file.path(d, f))
  }
  src <- biomassVolumeConversion:::.tableSources
  tb <- biomassVolumeConversion:::.readTableSets(
    list(nfi_2007 = stats::setNames(file.path(d, src$nfi_2007), names(src$nfi_2007))))
  for (t in paste0("table", c(3, 4, 6, 7))) {
    j <- tb$nfi_2007[[t]]$juris_id
    expect_false("YK" %in% j, info = t)
    expect_identical(sum(j == "YT"), 2L, info = t)
  }
  expect_false(any(c("YK", "YT") %in% tb$nfi_2007$table5$juris_id))
  expect_identical(tb$nfi_2007$table3[juris_id == "YT", genus], c(1L, 1L))

  # ecozone 4: Table 5 through NT 4, a copy of BC 9, so the same volumes as BC 9
  yt <- data.table::data.table(canfi_species = 105L, juris_id = "YT", ecozone = 4L,
                               AGB = c(30, 70), age = 100L)
  bc <- data.table::copy(yt)[, `:=`(juris_id = "BC", ecozone = 9L)]
  vYT <- merchVolume(yt, "boudewynInverse2007", tables = tb)$vol
  expect_true(all(vYT > 0))
  expect_equal(vYT, merchVolume(bc, "boudewynInverse2007", tables = tb)$vol)
  s <- data.table::data.table(canfi_species = 105L, juris_id = "YT", ecozone = 4L, vol = vYT)
  expect_equal(standBiomass(s, "boudewynForward2007", tables = tb)$AGB, c(30, 70), tolerance = 1e-6)

  # ecozone 12: NT has no Table 5 row there, so the key still stops, at Table 5
  y12 <- data.table::copy(yt)[, ecozone := 12L]
  expect_error(merchVolume(y12, "boudewynInverse2007", tables = tb),
               "105/YT/12.*Table 5 parameters for genus 1, juris_id NT, ecozone 12")
  expect_error(standBiomass(data.table::copy(s)[, ecozone := 12L], "boudewynForward2007", tables = tb),
               "105/YT/12.*Table 5 parameters for genus 1, juris_id NT, ecozone 12")

  # the 2007 code itself is no longer a key
  expect_error(merchVolume(data.table::copy(yt)[, juris_id := "YK"], "boudewynInverse2007", tables = tb),
               "no parameters in table set 'nfi_2007'.*105/YK/4")
})

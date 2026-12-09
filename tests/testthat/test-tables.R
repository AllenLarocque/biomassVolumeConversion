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
  expect_identical(attr(tb, "paramVersion"),
                   c(nfi_current = paste0("NFI-current@", substr(sha(file.path(d, "appendix2_table3.csv")), 1, 8))))
  expect_identical(paramVersionOf(tb, "nfi_current"), attr(tb, "paramVersion")[["nfi_current"]])
  expect_identical(paramVersionOf(tb, "nfi_2007"), NA_character_)

  tb07 <- merchVolumeTables(c("boudewynInverse2007", "boudewynForward2007"), dir = d)
  expect_setequal(setdiff(names(tb07), "versions"), "nfi_2007")
  expect_setequal(names(tb07$nfi_2007), paste0("table", 3:7))
  expect_match(paramVersionOf(tb07, "nfi_2007"), "^NFI-2007@[0-9a-f]{8}$")
  expect_identical(substr(paramVersionOf(tb07, "nfi_2007"), 10, 17),
                   substr(sha(file.path(d, "appendix2_table3_v2.csv")), 1, 8))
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

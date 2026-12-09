# The Boudewyn family on the fixture tables (BC ecozone 9). Expected values: the 2026-12-08 scratch
# analysis (brief of Task 3), reproduced on 2026-12-08 (see the PR).

toVolume <- c("boudewynSplit", "boudewynInverse", "boudewynHybrid", "boudewynInverse2007")
toBiomass <- c("boudewynForward", "boudewynForward2007")

test_that("the six members are registered with their labels, directions and table sets", {
  labels <- c(
    boudewynSplit = "Boudewyn2007 split (6_tb, tableMerch, eq. 1)",
    boudewynInverse = "Boudewyn2007 exact inverse (CBMutils::AGBtoM3)",
    boudewynHybrid = "Boudewyn2007 hybrid (6_tb, eq. 2-3, eq. 1)",
    boudewynInverse2007 = "Boudewyn2007 exact inverse, 2007 printed tables",
    boudewynForward = "Boudewyn2007 volume to biomass",
    boudewynForward2007 = "Boudewyn2007 volume to biomass, 2007 printed tables")
  for (nm in names(labels)) expect_identical(merchVolumeMethod(nm)$label, labels[[nm]], info = nm)
  expect_true(all(toVolume %in% names(merchVolumeMethods("toVolume"))))
  expect_true(all(toBiomass %in% names(merchVolumeMethods("toBiomass"))))
  expect_identical(merchVolumeMethod("boudewynSplit")$stages,
                   list(stem = "agbKeyed", merch = "tableMerch", volume = "eq1Inverse"))
  expect_identical(merchVolumeMethod("boudewynHybrid")$stages,
                   list(stem = "agbKeyed", merch = "eq23Inverse", volume = "eq1Inverse"))
  expect_identical(merchVolumeMethod("boudewynSplit")$tables, c("nfi_current", "tableMerch"))
  expect_identical(merchVolumeMethod("boudewynInverse2007")$tables, "nfi_2007")
  expect_identical(merchVolumeMethod("boudewynForward2007")$tables, "nfi_2007")
})

test_that("white spruce BC 9 at age 100 reproduces the scratch volumes", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, 60, 100, 200))
  expectNear(merchVolume(x, "boudewynInverse", tables = tb)$vol, c(1.6, 12.7, 110.1, 308.1), 0.05,
             "boudewynInverse")
  expectNear(merchVolume(x, "boudewynSplit", tables = tb)$vol, c(1.0, 27.0, 109.2, 321.6), 0.05,
             "boudewynSplit")
  # Exact roots. The scratch's 1.0 / 108.4 / 311.0 came from a 0.1 m3/ha volume grid (first grid
  # point at or above the crossing); ruled 2026-12-08 to pin the exact roots instead.
  expectNear(merchVolume(x[c(1, 3, 4)], "boudewynHybrid", tables = tb)$vol, c(0.953, 108.344, 311.039),
             0.005, "boudewynHybrid")
})

test_that("the hybrid's 60 t/ha volume lies between the volumes of b_m and b_mMax", {
  tb <- fixtureTables()
  p <- CBMutils::boudewynParamsM3(105L, "BC", 9L, tb$nfi_current[paste0("table", 3:7)])
  for (agb in c(60, 59.75)) {
    out <- merchVolume(bc9(105, AGB = agb), "boudewynHybrid", tables = tb, intermediates = TRUE)
    r <- CBMutils::b_mFromStem(out$stem, p)
    v <- CBMutils::b_mToM3(c(r$b_m, r$b_mMax), p$table3)
    expect_true(out$vol >= v[1] - 1e-9 && out$vol <= v[2] + 1e-9, info = agb)
    if (agb == 59.75) {
      # this stem lies inside the eq. 2-3 dip: several b_m match, the volume is blended and flagged
      expect_true(r$ambiguous)
      expect_true(out$vol > v[1] + 0.1 && out$vol < v[2] - 0.1)
      expect_true(out$lowConfidence)
    }
  }
})

test_that("aspen at 70 t/ha: split / inverse ratio is 1.47", {
  tb <- fixtureTables()
  x <- bc9(1201, AGB = 70)
  r <- merchVolume(x, "boudewynSplit", tables = tb)$vol / merchVolume(x, "boudewynInverse", tables = tb)$vol
  expectNear(r, 1.47, 0.01)
})

test_that("boudewynInverse is CBMutils::AGBtoM3 where the inverse is unique, and reports the forward stem", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, 60, 100, 200))
  out <- merchVolume(x, "boudewynInverse", tables = tb, intermediates = TRUE)
  p <- CBMutils::boudewynParamsM3(105L, "BC", 9L, tb$nfi_current[paste0("table", 3:7)])
  inv <- CBMutils::AGBtoM3(x$AGB, p)
  expect_identical(out$vol, inv$vol)
  expect_equal(out$merchStem, CBMutils::b_m(inv$vol, p$table3))
  # stem at the solved volume: forward AGB times the Table 6-7 stemwood share gives AGB back
  pst <- suppressMessages(CBMutils::biomProp(inv$vol, "volume", p$table6, p$table7))[, "pstem"]
  expect_equal(out$stem / pst, x$AGB, tolerance = 1e-8)
})

test_that("mixed keys: repeated species across locations, shuffled; batch equals per-key calls", {
  tb <- fixtureTables()
  keys <- data.table::data.table(canfi_species = c(100L, 101L, 105L, 204L, 1201L, 105L, 1201L, 105L),
                                 juris_id = c(rep("BC", 5), "AB", "AB", "BC"),
                                 ecozone = c(rep(9L, 7), 13L))
  set.seed(3)
  x <- keys[sample(nrow(keys), 40, TRUE)]
  x[, `:=`(AGB = round(runif(.N, 5, 250), 1), age = sample(c(10L, 50L, 120L), .N, TRUE))]
  keyOf <- paste(x$canfi_species, x$juris_id, x$ecozone)
  # white spruce appears in BC 9, BC 13 and AB 9, aspen in BC 9 and AB 9; 100/BC/9 is cap-only in tableMerch
  expect_true(all(c("105 AB 9", "105 BC 9", "105 BC 13", "1201 AB 9", "1201 BC 9", "100 BC 9") %in% keyOf))
  perKey <- function(fun, v) {
    out <- numeric(nrow(x))
    for (k in unique(keyOf)) { i <- which(keyOf == k); out[i] <- fun(x[i])[[v]] }
    out
  }
  for (m in toVolume) {
    out <- merchVolume(x, m, tables = tb)
    expect_equal(out$vol, perKey(function(z) merchVolume(z, m, tables = tb), "vol"),
                 tolerance = 1e-7, info = m)
    expect_identical(out$lowConfidence,
                     as.logical(perKey(function(z) merchVolume(z, m, tables = tb), "lowConfidence")),
                     info = m)
    expect_equal(out$AGB, x$AGB)
  }
  # species alone would not do: the same species gives different volumes in BC 9 and AB 9
  sp <- merchVolume(x, "boudewynSplit", tables = tb)
  i1 <- which(keyOf == "105 BC 9" & x$age >= 15)[1]
  z <- x[i1]; z[, juris_id := "AB"]
  expect_false(isTRUE(all.equal(sp$vol[i1], merchVolume(z, "boudewynSplit", tables = tb)$vol)))
  # nor would species and jurisdiction: the same species gives different volumes in BC 9 and BC 13
  for (m in toVolume) {
    z <- x[i1]; z[, ecozone := 13L]
    expect_false(isTRUE(all.equal(merchVolume(x[i1], m, tables = tb)$vol, merchVolume(z, m, tables = tb)$vol)),
                 info = m)
  }
  # the cap-only row is flagged, its neighbours are not (unless for another reason)
  capRows <- keyOf == "100 BC 9" & x$age >= 15
  expect_true(all(sp$lowConfidence[capRows]))
  expect_false(any(sp$lowConfidence[!capRows & keyOf %in% c("105 BC 9", "105 AB 9") & sp$vol < 500]))
  # forward direction
  y <- data.table::copy(keys[sample(nrow(keys), 30, TRUE)])
  y[, vol := round(runif(.N, 0.5, 400), 1)]
  keyY <- paste(y$canfi_species, y$juris_id, y$ecozone)
  expect_true(all(c("105 AB 9", "105 BC 9", "105 BC 13") %in% keyY))
  for (m in toBiomass) {
    out <- standBiomass(y, m, tables = tb)
    for (k in unique(keyY)) {
      i <- which(keyY == k)
      one <- standBiomass(y[i], m, tables = tb)
      for (cc in c("AGB", "stem", "merchStem", "bark", "branches", "foliage"))
        expect_identical(out[[cc]][i], one[[cc]], info = paste(m, k, cc))
    }
  }
})

test_that("2007 Table 7 proportion sets within 0.01 of 1 are rescaled on load; others stop naming the key", {
  tb <- fixtureTables()
  # 2007 Table 7 as printed: 11 proportion sets in 9 of the fixture's 13 rows sum to 0.999 or 1.001
  # (aspen BC 9 in both sets, white spruce BC 13 in one); rescaled, so aspen now converts
  rec <- attr(tb$nfi_2007, "rescaled")
  expect_identical(rec$rows, 9L)
  expect_identical(rec$sets, 11L)
  expect_equal(rec$maxAdjustment, 0.001, tolerance = 1e-9)
  a7 <- tb$nfi_2007$table7[canfi_species == 1201L & juris_id == "BC"]
  expect_equal(a7[, p_sw_low + p_sb_low + p_br_low + p_fl_low], 1, tolerance = 1e-12)
  expect_equal(a7$p_sw_low, 0.647 / 1.001)
  expect_true(merchVolume(bc9(1201, AGB = 70), "boudewynInverse2007", tables = tb)$vol > 0)
  s <- data.table::data.table(vol = c(0.5, 50), canfi_species = 1201L, juris_id = "BC", ecozone = 9L)
  expect_no_error(standBiomass(s, "boudewynForward2007", tables = tb))

  # edited sets: 1.0006 (white spruce BC 9), exactly 0.990 (white spruce AB 9) and 1.010 (aspen AB 9),
  # all rescaled; 1.020 (black spruce BC 9), kept
  lines <- fixtureCsv[["appendix2_table7_v2.csv"]]
  lines <- sub("^BC,9,105,8,525,0.433,0.06,0.321,0.186,", "BC,9,105,8,525,0.433,0.06,0.321,0.1866,", lines)
  lines <- sub("^BC,9,101,2,380,0.553,0.148,0.115,0.184,", "BC,9,101,2,380,0.553,0.148,0.115,0.204,", lines)
  lines <- sub("^AB,9,105,8,648,0.457,0.082,0.22,0.24,", "AB,9,105,8,648,0.457,0.082,0.22,0.231,", lines)
  lines <- sub("^AB,9,1201,1,803,0.687,0.208,0.051,0.055,", "AB,9,1201,1,803,0.687,0.208,0.051,0.064,", lines)
  expect_length(grep("0.1866,|0.204,|0.231,|0.064,", lines), 4L)
  d <- fixtureDir()
  writeLines(lines, file.path(d, "appendix2_table7_v2.csv"))
  src <- biomassVolumeConversion:::.tableSources
  tb2 <- biomassVolumeConversion:::.readTableSets(
    list(nfi_2007 = stats::setNames(file.path(d, src$nfi_2007), names(src$nfi_2007))))
  rec2 <- attr(tb2$nfi_2007, "rescaled")
  expect_identical(rec2$rows, 10L)              # the 9 above and white spruce BC 9; black spruce kept
  expect_equal(rec2$maxAdjustment, 0.01, tolerance = 1e-9)
  ab <- tb2$nfi_2007$table7[juris_id == "AB" & canfi_species %in% c(105L, 1201L)]
  expect_equal(ab[, p_sw_low + p_sb_low + p_br_low + p_fl_low], c(1, 1), tolerance = 1e-12)
  expect_equal(ab$p_fl_low, c(0.231 / 0.990, 0.064 / 1.010))
  w7 <- tb2$nfi_2007$table7[canfi_species == 105L & juris_id == "BC" & ecozone == 9L]
  expect_equal(w7$p_fl_low, 0.1866 / 1.0006)
  expect_equal(w7[, p_sw_low + p_sb_low + p_br_low + p_fl_low], 1, tolerance = 1e-12)
  b7 <- tb2$nfi_2007$table7[canfi_species == 101L & juris_id == "BC"]
  expect_equal(b7$p_fl_low, 0.204)             # unchanged
  expect_identical(tb2$versions[file == "appendix2_table7_v2.csv", sha256],
                   digest::digest(file = file.path(d, "appendix2_table7_v2.csv"), algo = "sha256"))
  expect_true(merchVolume(bc9(105, AGB = 70), "boudewynInverse2007", tables = tb2)$vol > 0)
  expect_error(merchVolume(bc9(101, AGB = 70), "boudewynInverse2007", tables = tb2),
               "boudewynInverse2007.*101/BC/9.*sum to 1")
  s1 <- data.table::data.table(vol = 0.5, canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  expect_error(standBiomass(s1, "boudewynForward2007", tables = tb2), "boudewynForward2007.*101/BC/9")
})

test_that("Review Focus 1: minMerchAge = 0 with age-0 rows holding biomass gives 0 without error", {
  tb <- fixtureTables()
  x <- bc9(c(105), AGB = c(50, 50), age = c(0L, 40L))
  for (m in toVolume) {
    expect_no_error(out <- merchVolume(x, m, tables = tb, minMerchAge = 0))
    expect_equal(out$vol[1], 0, info = m)
    expect_true(out$vol[2] > 0, info = m)
  }
})

test_that("Review Focus 2: a key absent from a needed table is an error naming the member and the key", {
  tb <- fixtureTables()
  x <- rbind(bc9(105, AGB = 50), bc9(9999, AGB = 50), bc9(1201, AGB = 50)[, juris_id := "QC"])
  msgs <- c(boudewynSplit = "agbKeyed", boudewynHybrid = "agbKeyed", boudewynInverse = "boudewynInverse",
            boudewynInverse2007 = "boudewynInverse2007")
  for (m in names(msgs)) {
    err <- tryCatch(merchVolume(x, m, tables = tb), error = function(e) conditionMessage(e))
    expect_match(err, msgs[[m]], fixed = TRUE, info = m)
    expect_match(err, "9999/BC/9", fixed = TRUE, info = m)
    expect_match(err, "1201/QC/9", fixed = TRUE, info = m)
  }
  # each stage model names itself
  tm <- data.table::copy(tb); tm$tableMerch <- tm$tableMerch[canfi_species != 105L]
  expect_error(merchVolume(bc9(105, AGB = 50), "boudewynSplit", tables = tm), "tableMerch.*105/BC/9")
  t3 <- data.table::copy(tb); t3$nfi_current$table3 <- t3$nfi_current$table3[canfi_species != 105L]
  expect_error(merchVolume(bc9(105, AGB = 50), "boudewynSplit", tables = t3), "eq1Inverse.*105/BC/9")
  expect_error(merchVolume(bc9(105, AGB = 50), "boudewynHybrid", tables = t3), "eq23Inverse.*105/BC/9")
  s <- data.table::data.table(vol = 10, canfi_species = 9999L, juris_id = "BC", ecozone = 9L)
  expect_error(standBiomass(s, "boudewynForward", tables = tb), "boudewynForward.*9999/BC/9")
  # a missing table set is named too
  expect_error(merchVolume(bc9(105, AGB = 50), "boudewynInverse2007", tables = tb["nfi_current"]),
               "nfi_2007.*merchVolumeTables")
  expect_error(merchVolume(bc9(105, AGB = 50), "boudewynSplit", tables = NULL), "nfi_current")
})

test_that("Review Focus 2: a cap-only tableMerch row gives a constant share, flagged low confidence", {
  tb <- fixtureTables()
  tm <- data.table::copy(tb)
  tm$tableMerch[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, c("a", "b", "k") := NA_real_]
  cap <- tm$tableMerch[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, cap][1]
  x <- bc9(105, AGB = c(30, 80, 200))
  out <- merchVolume(x, "boudewynSplit", tables = tm, intermediates = TRUE)
  expect_equal(out$merchStem / out$stem, rep(cap, 3))
  expect_true(all(out$lowConfidence))
  normal <- merchVolume(x, "boudewynSplit", tables = tb)
  expect_false(any(normal$lowConfidence))
})

test_that("Review Focus 5: unreachable biomass gives 0 with a warning, flagged", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(50, 1e7))
  for (m in c("boudewynInverse", "boudewynInverse2007", "boudewynHybrid")) {
    w <- character()
    out <- withCallingHandlers(merchVolume(x, m, tables = tb), warning = function(cnd) {
      w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning")
    })
    expect_true(any(grepl("unreachable", w)), info = m)
    expect_equal(out$vol[2], 0, info = m)
    expect_true(out$lowConfidence[2], info = m)
    expect_true(out$vol[1] > 0, info = m)
  }
})

test_that("Review Focus 5: volume above Table 3 volm is flagged for every member", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(100, 500))
  for (m in toVolume) {
    out <- merchVolume(x, m, tables = tb)
    set <- if (m == "boudewynInverse2007") "nfi_2007" else "nfi_current"
    volm <- tb[[set]]$table3[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, volm][1]
    expect_true(out$vol[2] > volm, info = m)
    expect_true(out$lowConfidence[2], info = m)
  }
  # eq1Inverse on its own
  e1 <- biomassVolumeConversion:::eq1InverseOn("nfi_current")
  r <- e1(c(10, 1000), bc9(105, AGB = c(1, 1)), tb)
  expect_equal(r$lowConfidence, c(FALSE, TRUE))
})

test_that("paramVersion names the table sets each member uses", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = 80)
  pv <- function(m) unique(merchVolume(x, m, tables = tb)$paramVersion)
  expect_match(pv("boudewynSplit"), "^NFI-current@[0-9a-f]{8};tableMerch@[0-9a-f]{8}$")
  expect_match(pv("boudewynInverse"), "^NFI-current@[0-9a-f]{8}$")
  expect_match(pv("boudewynHybrid"), "^NFI-current@[0-9a-f]{8}$")
  expect_match(pv("boudewynInverse2007"), "^NFI-2007@[0-9a-f]{8}$")
  expect_identical(pv("boudewynInverse"), paramVersionOf(tb, "nfi_current"))
  s <- data.table::data.table(vol = 50, canfi_species = 105L, juris_id = "BC", ecozone = 9L)
  expect_identical(unique(standBiomass(s, "boudewynForward2007", tables = tb)$paramVersion),
                   paramVersionOf(tb, "nfi_2007"))
})

test_that("the 2007 printed tables give different volumes from the current set", {
  tb <- fixtureTables()
  x <- bc9(c(105), AGB = c(60, 150))
  a <- merchVolume(x, "boudewynInverse", tables = tb)$vol
  b <- merchVolume(x, "boudewynInverse2007", tables = tb)$vol
  expect_true(all(b > 0))
  expect_true(all(abs(a / b - 1) > 0.01))
})

test_that("factories build stage models on another table set", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(80, 150))
  st <- biomassVolumeConversion:::agbKeyedOn("nfi_current")(x, tb)
  ms <- biomassVolumeConversion:::eq23InverseOn("nfi_2007")(st, x, tb)
  vol07 <- biomassVolumeConversion:::eq1InverseOn("nfi_2007")(ms, x, tb)$vol
  p07 <- CBMutils::boudewynParamsM3(105L, "BC", 9L, tb$nfi_2007)
  expect_equal(vol07, CBMutils::b_mToM3(CBMutils::b_mFromStem(st, p07)$b_m, p07$table3), tolerance = 1e-6)
})

test_that("2007 crosswalk: Appendix 7 predominant-genus classes, 12 and 13 kept apart", {
  tb <- fixtureTables()
  cls <- biomassVolumeConversion:::.classOf2007
  expect_identical(cls(c(101L, 204L, 701L, 802L, 901L, 1001L, 1150L, 1201L, 1303L, 1401L)),
                   c(1L, 2L, 7L, 7L, 7L, 7L, 8L, 9L, 10L, 11L))
  expect_identical(cls(c(1500L, 1550L, 1802L, 2104L, 3402L, 3500L, 3960L)), c(12L, 13L, 12L, 12L, 12L, 12L, 12L))
  expect_identical(cls(c(4000L, 4500L, 5000L, 5500L)), rep(NA_integer_, 4))
  p <- function(sp, j, ez) CBMutils::boudewynParamsM3(sp, j, ez, tb$nfi_2007)
  expect_identical(p(1001L, "BC", 13L)$table5$genus, 7L)     # yellow cypress: cedar and other conifers
  expect_identical(p(1802L, "BC", 13L)$table5$genus, 12L)    # red alder: other broadleaved species
  expect_identical(p(1500L, "AB", 9L)$table5$genus, 12L)     # other hardwoods
  expect_identical(p(1550L, "AB", 9L)$table5$genus, 13L)     # unspecified broadleaved species
  x <- rbind(bc9(1001, AGB = c(30, 150)), bc9(1802, AGB = c(30, 150)))[, ecozone := 13L]
  out <- merchVolume(x, "boudewynInverse2007", tables = tb)
  expect_true(all(out$vol > 0))
  s <- data.table::data.table(vol = c(0.5, 50, 0.5, 50), canfi_species = rep(c(1001L, 1802L), each = 2),
                              juris_id = "BC", ecozone = 13L)
  expect_true(all(standBiomass(s, "boudewynForward2007", tables = tb)$AGB > 0))
  # a key whose class has no Table 5 row there is still a named error
  t5 <- data.table::copy(tb); t5$nfi_2007$table5 <- t5$nfi_2007$table5[!(juris_id == "BC" & genus == 12L)]
  expect_error(merchVolume(x, "boudewynInverse2007", tables = t5), "1802/BC/13")
})

test_that("eq23Inverse needs only Tables 3-5: the hybrid works without the key's Table 6 and 7 rows", {
  tb <- data.table::copy(fixtureTables())
  for (t in c("table6", "table7"))
    tb$nfi_current[[t]] <- tb$nfi_current[[t]][!(canfi_species == 105L & juris_id == "BC" & ecozone == 9L)]
  x <- bc9(105, AGB = c(60, 150))
  ref <- merchVolume(x, "boudewynHybrid", tables = fixtureTables())$vol
  expect_identical(merchVolume(x, "boudewynHybrid", tables = tb)$vol, ref)
  expect_error(merchVolume(x, "boudewynInverse", tables = tb), "boudewynInverse.*105/BC/9")
  # Table 5 jurisdiction substitute still applies (via CBMutils): 401/NS/7 uses NB's 2007 Table 5 row
  st <- c(5, 40)
  z <- data.table::data.table(canfi_species = 401L, juris_id = "NS", ecozone = 7L, AGB = c(10, 80), age = 50L)
  eq23 <- biomassVolumeConversion:::eq23InverseOn("nfi_2007")
  t0 <- fixtureTables()
  expect_false(any(t0$nfi_2007$table5$juris_id == "NS"))
  p5 <- CBMutils::boudewynParamsM3(401L, "NS", 7L, bTables = t0$nfi_2007)$table5
  expect_identical(c(p5$juris_id, as.character(p5$ecozone), as.character(p5$genus)), c("NB", "7", "4"))
  ref <- eq23(st, z, t0)
  expect_true(all(is.finite(ref)))
  # NB's row is the one used: changing it changes the result, removing it fails naming the key
  nb <- data.table::copy(t0); nb$nfi_2007$table5[juris_id == "NB" & ecozone == 7L & genus == 4L,
                            c("k", "cap") := list(1.05, 1.1)]
  expect_false(isTRUE(all.equal(eq23(st, z, nb), ref)))
  no <- data.table::copy(t0); no$nfi_2007$table5 <- no$nfi_2007$table5[juris_id != "NB"]
  expect_error(eq23(st, z, no), "401/NS/7")
})

test_that("2007 Table 4 rows with a = 0 and a huge exponent: b set to 0 on load, finite results", {
  tb <- fixtureTables()
  expect_identical(attr(tb$nfi_2007, "zeroAmplitude"), list(table4 = 1L, table5 = 0L))
  r4 <- tb$nfi_2007$table4[canfi_species == 401L & juris_id == "NS"]
  expect_identical(c(r4$a, r4$b), c(0, 0))
  expect_true(any(grepl("-2897570.962", fixtureCsv[["appendix2_table4_v2.csv"]], fixed = TRUE)))  # raw file unchanged
  s <- data.table::data.table(vol = c(0.5, 50), canfi_species = 401L, juris_id = "NS", ecozone = 7L)
  fw <- standBiomass(s, "boudewynForward2007", tables = tb)
  expect_true(all(is.finite(fw$AGB) & fw$AGB > 0))
  x <- data.table::data.table(AGB = c(10, 70), age = 50L, canfi_species = 401L, juris_id = "NS", ecozone = 7L)
  expect_true(all(merchVolume(x, "boudewynInverse2007", tables = tb)$vol > 0))
  # without the fix, the forward chain's NaN is caught inside the key: error names method and key
  raw <- data.table::copy(tb); raw$nfi_2007$table4[canfi_species == 401L & juris_id == "NS", b := -2897570.962]
  expect_error(standBiomass(s, "boudewynForward2007", tables = raw), "boudewynForward2007.*401/NS/7.*non-finite")
})

test_that("CBMutils stops inside stage models name the key", {
  tb <- fixtureTables()
  bad <- data.table::copy(tb); bad$tableMerch[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, cap := 1.5]
  expect_error(merchVolume(bc9(105, AGB = 80), "boudewynSplit", tables = bad),
               "tableMerch.*105/BC/9.*unrealistic")
  bad7 <- data.table::copy(tb)
  bad7$nfi_current$table7_tb[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, p_sw_low := 0.9]
  bmin <- tb$nfi_current$table7_tb[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, biom_min][1]
  expect_error(merchVolume(bc9(105, AGB = bmin / 2), "boudewynSplit", tables = bad7),
               "agbKeyed.*105/BC/9.*sum to 1")
})

test_that("a non-finite eq. 1 volume fails naming eq1Inverse and the key", {
  tb <- fixtureTables()
  bad <- data.table::copy(tb); bad$nfi_current$table3[canfi_species == 105L & juris_id == "BC" & ecozone == 9L, a := 0]
  expect_error(merchVolume(bc9(105, AGB = 80), "boudewynSplit", tables = bad), "eq1Inverse.*105/BC/9.*non-finite")
  # the other keys of the batch are unaffected
  z <- data.table::data.table(canfi_species = 105L, juris_id = "BC", ecozone = 13L, AGB = 80, age = 100L)
  expect_identical(merchVolume(z, "boudewynSplit", tables = bad)$vol, merchVolume(z, "boudewynSplit", tables = tb)$vol)
})

test_that("a 7_tb row without its biomass range is flagged low confidence", {
  tb <- data.table::copy(fixtureTables())
  tb$nfi_current$table7_tb[canfi_species == 105L & juris_id == "AB", c("biom_min", "biom_max") := NA_real_]
  x <- rbind(bc9(105, AGB = 80), bc9(105, AGB = 80)[, juris_id := "AB"])
  out <- merchVolume(x, "boudewynSplit", tables = tb)
  expect_identical(out$lowConfidence, c(FALSE, TRUE))
  expect_true(all(out$vol > 0))
})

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
  # The scratch hybrid inverted stemwood on a 0.1 m3/ha volume grid and took the first grid point at
  # or above the crossing (1.0, 108.4, 311.1 with that method); the exact roots are 0.953, 108.344,
  # 311.039. Hence 0.1 here rather than 0.05.
  expectNear(merchVolume(x[c(1, 3, 4)], "boudewynHybrid", tables = tb)$vol, c(1.0, 108.4, 311.0), 0.1,
             "boudewynHybrid")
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

test_that("mixed keys in unsorted input: each row converted with its own key, input order kept", {
  tb <- fixtureTables()
  set.seed(3)
  x <- data.table::data.table(canfi_species = sample(c(101L, 105L, 204L, 1201L), 24, TRUE),
                              juris_id = "BC", ecozone = 9L, AGB = round(runif(24, 5, 250), 1),
                              age = sample(c(10L, 50L, 120L), 24, TRUE))
  for (m in toVolume) {
    if (m == "boudewynInverse2007") x <- x[canfi_species != 1201L]   # see the next test
    out <- merchVolume(x, m, tables = tb)
    one <- numeric(nrow(x))
    for (sp in unique(x$canfi_species)) {
      i <- which(x$canfi_species == sp)
      one[i] <- merchVolume(x[i], m, tables = tb)$vol
    }
    expect_equal(out$vol, one, tolerance = 1e-7, info = m)
    expect_equal(out$AGB, x$AGB)
  }
})

test_that("known limit: 2007 Table 7 rows whose rounded proportions sum to 1.001 stop CBMutils", {
  # CBMutils::biomProp() requires the four Table 7 proportions to sum to 1 within 0.001; 355 of the
  # 893 rows of the 2007 printed Table 7 (aspen BC 9 among them) miss that by rounding. Until that is
  # settled (CBMutils tolerance or a loader rescale), the 2007 members stop on those keys.
  tb <- fixtureTables()
  expect_error(merchVolume(bc9(1201, AGB = 70), "boudewynInverse2007", tables = tb), "sum to 1")
  # forward: only below vol_min (1 m3/ha here), where the Table 7 proportions are used
  s <- data.table::data.table(vol = c(0.5, 50), canfi_species = 1201L, juris_id = "BC", ecozone = 9L)
  expect_error(standBiomass(s, "boudewynForward2007", tables = tb), "sum to 1")
  expect_no_error(standBiomass(s[2], "boudewynForward2007", tables = tb))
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
  x <- rbind(bc9(105, AGB = 50), bc9(9999, AGB = 50), bc9(1201, AGB = 50)[, juris_id := "AB"])
  msgs <- c(boudewynSplit = "agbKeyed", boudewynHybrid = "agbKeyed", boudewynInverse = "boudewynInverse",
            boudewynInverse2007 = "boudewynInverse2007")
  for (m in names(msgs)) {
    err <- tryCatch(merchVolume(x, m, tables = tb), error = function(e) conditionMessage(e))
    expect_match(err, msgs[[m]], fixed = TRUE, info = m)
    expect_match(err, "9999/BC/9", fixed = TRUE, info = m)
    expect_match(err, "1201/AB/9", fixed = TRUE, info = m)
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
  tm$tableMerch[canfi_species == 105L, c("a", "b", "k") := NA_real_]
  cap <- tm$tableMerch[canfi_species == 105L, cap][1]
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
    volm <- tb[[set]]$table3[canfi_species == 105L, volm][1]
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

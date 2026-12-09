test_that("split method gives vol = 2 * 0.8 * 0.5 * AGB and keeps input columns", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()
  out <- merchVolume(x, "toySplit")
  expect_equal(out$vol, c(80, 0, 32, 0, 0))
  expect_equal(out$AGB, x$AGB)
  expect_identical(out$method, rep("toySplit", 5))
  expect_false(any(out$lowConfidence))
  expect_true(all(is.na(out$paramVersion)))
  expect_false("stem" %in% names(out))
})

test_that("onset FALSE and AGB <= 0 rows get 0 and the stages never see them", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  out <- merchVolume(toyData(), "toySplit", minMerchAge = 15L)
  expect_equal(toyCalls$stem, 2L)      # rows 1 and 3 only
  expect_equal(toyCalls$volume, 2L)
  out2 <- merchVolume(toyData(), "toySplit", minMerchAge = 60L)
  expect_equal(out2$vol, c(0, 0, 32, 0, 0))
  # minMerchAge changes which rows have volume
  expect_equal(merchVolume(toyData()[2], "toySplit", minMerchAge = 5L)$vol, 32 * 100 / 40)
})

test_that("age 0 never has merchantable volume, even with minMerchAge 0", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[1]; x[, age := 0L]
  expect_equal(merchVolume(x, "toySplit", minMerchAge = 0L)$vol, 0)
})

test_that("shuffled multi-key input keeps order and per-row values (key-dependent members)", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  set.seed(1)
  x <- data.table::data.table(AGB = round(runif(60, 1, 300)), age = sample(1:120, 60, TRUE),
                              canfi_species = sample(c(101L, 204L, 304L), 60, TRUE),
                              juris_id = sample(c("BC", "AB"), 60, TRUE),
                              ecozone = sample(c(9L, 14L), 60, TRUE))
  mult <- c(`101` = 1, `204` = 2, `304` = 3)[as.character(x$canfi_species)]
  expected <- ifelse(x$age >= 15, x$AGB * mult, 0)
  expect_equal(merchVolume(x, "toyKeyed")$vol, unname(expected))
  out <- merchVolume(x, "toyKeyedId")   # member sorts by key; the .mvRow guard restores order
  expect_equal(out$vol, unname(expected))
  expect_equal(out$AGB, x$AGB)
  y <- x[sample(.N)]
  mult2 <- c(`101` = 1, `204` = 2, `304` = 3)[as.character(y$canfi_species)]
  expect_equal(merchVolume(y, "toyKeyedId")$vol, unname(ifelse(y$age >= 15, y$AGB * mult2, 0)))
  expect_equal(merchVolume(y, "toySplit")$vol, ifelse(y$age >= 15, 0.8 * y$AGB, 0))
})

test_that("a bad .mvRow column is an error naming the method", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB,
                                                  merchStem = x$AGB, .mvRow = rep(1L, nrow(x)))
  attr(f, "label") <- "badId"
  expect_error(merchVolume(toyData(), f), "badId.*mvRow")
})

test_that("NA AGB gives 0 with a warning", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData(); x$AGB[1] <- NA
  expect_warning(out <- merchVolume(x, "toySplit"), "NA")
  expect_equal(out$vol[1], 0)
  expect_equal(out$vol[3], 32)
})

test_that("bare function is a whole-chain method labelled custom or by attribute", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) {
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  out <- merchVolume(toyData(), f)
  expect_equal(out$method, rep("custom", 5))
  expect_equal(out$vol, c(100, 0, 40, 0, 0))
  attr(f, "label") <- "mine"
  expect_equal(merchVolumeMethod(f)$label, "mine")
  expect_equal(unique(merchVolume(toyData(), f)$method), "mine")
  expect_equal(merchVolumeMethod("toySplit")$label, "toy split")
})

test_that("method output with wrong length, negative or non-finite vol errors naming the method", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  expect_error(merchVolume(toyData(), "toyBadLength"), "toyBadLength")
  expect_error(merchVolume(toyData(), "toyNegative"), "toyNegative")
  inf <- function(x, tables) data.table::data.table(vol = rep(Inf, nrow(x)),
                                                   lowConfidence = FALSE, stem = 1, merchStem = 1)
  attr(inf, "label") <- "infMethod"
  expect_error(merchVolume(toyData(), inf), "infMethod")
})

test_that("missing columns are named", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[, !c("age", "ecozone")]
  expect_error(merchVolume(x, "toySplit"), "age.*ecozone")
  expect_error(standBiomass(data.table::data.table(vol = 1), "toyForward"),
               "canfi_species.*juris_id.*ecozone")
})

test_that("intermediates adds stem and merchStem", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  out <- merchVolume(toyData(), "toySplit", intermediates = TRUE)
  expect_equal(out$stem, c(50, 0, 20, 0, 0))
  expect_equal(out$merchStem, c(40, 0, 16, 0, 0))
  out2 <- merchVolume(toyData(), "toyChain", intermediates = TRUE)
  expect_equal(out2$merchStem, c(40, 0, 16, 0, 0))
})

test_that("lowConfidence from chain and from stage attributes is ORed", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData(); x$AGB[1] <- 200
  expect_equal(merchVolume(x, "toyChain")$lowConfidence, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  registerMerchVolumeStage("stem", "toyStemFlag", function(x, tables) {
    r <- 0.5 * x$AGB; attr(r, "lowConfidence") <- x$AGB > 50; r
  })
  on.exit(unregisterMerchVolumeMember("stem", "toyStemFlag"), add = TRUE)
  m <- merchVolumeMethod("toySplit"); m$stages$stem <- "toyStemFlag"
  out <- merchVolume(x, m)
  expect_equal(out$lowConfidence, c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("paramVersion comes from the tables attribute for declared sets", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  tb <- structure(list(), paramVersion = list(toySet = "NFI-current@abc"))
  expect_equal(unique(merchVolume(toyData(), "toyChain", tables = tb)$paramVersion), "NFI-current@abc")
  expect_equal(unique(merchVolume(toyData(), "toySplit", tables = tb)$paramVersion), "NFI-current@abc")
  expect_true(all(is.na(merchVolume(toyData(), "toyChain")$paramVersion)))
  expect_true(all(is.na(merchVolume(toyData(), "toyChain",
                                    tables = structure(list(), paramVersion = list(other = "z")))$paramVersion)))
})

test_that("a list of methods stacks blocks in order", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  out <- merchVolume(toyData(), c("toyChain", "toySplit"))
  expect_equal(nrow(out), 10L)
  expect_equal(out$method, rep(c("toyChain", "toySplit"), each = 5))
  out2 <- merchVolume(toyData(), list("toySplit", merchVolumeMethod("toyChain")))
  expect_equal(nrow(out2), 10L)
  expect_equal(out2$method[1], "toySplit")
})

test_that("standBiomass runs a toBiomass method", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- data.table::data.table(vol = c(10, 0, -1, NA), canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  expect_warning(out <- standBiomass(x, "toyForward"), "NA")
  expect_equal(out$AGB, c(20, 0, 0, NA))
  expect_equal(out$stem, c(10, 0, 0, NA))
  expect_true(all(c("merchStem", "bark", "branches", "foliage", "method", "paramVersion") %in% names(out)))
  expect_equal(unique(out$method), "toyForward")
})

test_that("each entry point rejects the other direction", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  expect_error(merchVolume(toyData(), "toyForward"), "toyForward.*toBiomass")
  x <- data.table::data.table(vol = 1, canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  expect_error(standBiomass(x, "toyChain"), "toyChain.*toVolume")
})

test_that("merchVolumeMethods lists by direction", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  expect_true(all(c("toySplit", "toyChain", "toyForward") %in% names(merchVolumeMethods())))
  expect_equal(names(merchVolumeMethods("toBiomass")), "toyForward")
  expect_false("toyForward" %in% names(merchVolumeMethods("toVolume")))
  expect_error(merchVolumeMethods("sideways"), "direction")
})

test_that("registration is validated and ageThreshold is built in", {
  expect_true("ageThreshold" %in% names(merchVolumeOnsets()))
  expect_error(registerMerchVolumeStage("bogus", "a", identity), "stage")
  expect_error(registerMerchVolumeMethod("m", list(onset = "ageThreshold")), "stages|chain")
  expect_error(registerMerchVolumeMethod("m", list(chain = identity, stages = list())), "both|either")
  expect_error(registerMerchVolumeMethod("m", list(onset = "noSuchOnset", chain = identity)), "noSuchOnset")
  expect_error(merchVolumeMethod("noSuchMethod"), "noSuchMethod")
  expect_error(registerMerchVolumeMethod("m", list(chain = identity, direction = "toBiomass", stages = NULL, onset = "x")), NA)
  unregisterMerchVolumeMember("method", "m")
})

test_that("custom onset rule is used", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  registerMerchVolumeOnset("toyOnset", function(x, tables, minMerchAge) x$ecozone == 9L)
  on.exit(unregisterMerchVolumeMember("onset", "toyOnset"), add = TRUE)
  m <- merchVolumeMethod("toyChain"); m$onset <- "toyOnset"
  x <- toyData(); x$ecozone[3] <- 14L
  expect_equal(merchVolume(x, m)$vol, c(80, 80, 0, 0, 0))
})

test_that("input columns named like results or locals do not shadow computed values", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()
  x[, `:=`(vol = 999, stem = 7, merchStem = 3, lowConfidence = TRUE, method = "old",
           paramVersion = "old", low = TRUE, m = "m", use = FALSE, k = 1, idx = 1L, n = 5)]
  out <- merchVolume(x, "toySplit", intermediates = TRUE)
  expect_equal(out$vol, c(80, 0, 32, 0, 0))
  expect_equal(out$stem, c(50, 0, 20, 0, 0))
  expect_equal(out$merchStem, c(40, 0, 16, 0, 0))
  expect_false(any(out$lowConfidence))
  expect_equal(unique(out$method), "toySplit")
  expect_true(all(is.na(out$paramVersion)))
  # feeding output back in with AGB doubled
  y <- merchVolume(toyData(), "toySplit", intermediates = TRUE)
  y[, AGB := AGB * 2]
  expect_equal(merchVolume(y, "toySplit")$vol, c(160, 0, 64, 0, 0))
  z <- data.table::data.table(vol = c(10, 0), canfi_species = 101L, juris_id = "BC", ecozone = 9L,
                              AGB = 1, stem = 1, merchStem = 1, bark = 1, branches = 1, foliage = 1,
                              method = "old", paramVersion = "old", m = "m", use = FALSE, k = 3)
  o <- standBiomass(z, "toyForward")
  expect_equal(o$AGB, c(20, 0)); expect_equal(o$bark, c(1, 0)); expect_equal(unique(o$method), "toyForward")
})

test_that("a volume stage's own lowConfidence attribute is ORed", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  vtab <- function(ms, x, tables) {
    r <- data.table::data.table(vol = 2 * ms, lowConfidence = FALSE)
    attr(r, "lowConfidence") <- x$AGB > 50; r
  }
  m <- merchVolumeMethod("toySplit"); m$stages$volume <- vtab
  x <- toyData(); x$AGB[3] <- 40
  expect_equal(merchVolume(x, m)$lowConfidence, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  vcol <- function(ms, x, tables) {
    v <- 2 * ms; attr(v, "lowConfidence") <- x$AGB > 50
    data.table::data.table(vol = v, lowConfidence = FALSE)
  }
  m$stages$volume <- vcol
  expect_equal(merchVolume(x, m)$lowConfidence, c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("paramVersion matches set names, drops NA, joins in declared order", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  two <- function(sets) list(chain = function(x, tables)
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB),
    tables = sets, label = "two")
  pv <- function(tb, sets) unique(merchVolume(toyData(), two(sets), tables = tb)$paramVersion)
  chr <- structure(list(), paramVersion = c(setB = "vB", setA = "vA"))
  lst <- structure(list(), paramVersion = list(setB = "vB", setA = "vA"))
  for (tb in list(chr, lst)) {
    expect_equal(pv(tb, c("setA", "setB")), "vA;vB")
    expect_equal(pv(tb, c("setB", "setA")), "vB;vA")
    expect_equal(pv(tb, c("setA", "setC")), "vA")
    expect_equal(pv(tb, "setC"), NA_character_)
  }
  expect_equal(pv(structure(list(), paramVersion = list(setA = NA_character_)), "setA"), NA_character_)
  expect_equal(pv(structure(list(), paramVersion = c(setA = NA, setB = "vB")), c("setA", "setB")), "vB")
  expect_equal(unique(standBiomass(data.table::data.table(vol = 1, canfi_species = 1L, juris_id = "BC",
                                   ecozone = 9L), "toyForward", tables = chr)$paramVersion), NA_character_)
})

test_that("named comparison lists and malformed methods are parsed by shape", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  out <- merchVolume(toyData(), list(chain = "toyChain", stages = merchVolumeMethod("toySplit")))
  expect_equal(nrow(out), 10L)
  expect_equal(out$method, rep(c("toyChain", "toySplit"), each = 5))
  expect_error(merchVolume(toyData(), list(onset = "ageThreshold", label = "oops")), "stages|chain")
  # a stages-based toVolume object sent to standBiomass names the direction
  x <- data.table::data.table(vol = 1, canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  expect_error(standBiomass(x, merchVolumeMethod("toySplit")), "toySplit.*toVolume")
  expect_error(standBiomass(x, c("toyForward", "toyForward")), "single")
})

test_that("stage and onset references resolve with a clear error", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  unregisterMerchVolumeMember("stem", "toyStem")
  expect_error(merchVolume(toyData(), "toySplit"), "toySplit.*stem.*toyStem")
  expect_error(merchVolume(toyData(), merchVolumeMethod("toySplit")), "stem stage 'toyStem' is not registered")
})

test_that("standBiomass output is validated naming the method", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- data.table::data.table(vol = c(1, 2), canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  mk <- function(fun, lab) { f <- fun; attr(f, "direction") <- "toBiomass"; attr(f, "label") <- lab; f }
  good <- function(x, tables) data.table::data.table(AGB = x$vol, stem = x$vol, merchStem = x$vol,
                                                     bark = x$vol, branches = x$vol, foliage = x$vol)
  expect_error(standBiomass(x, mk(function(x, tables) good(x, tables)[1], "shortOut")), "shortOut")
  expect_error(standBiomass(x, mk(function(x, tables) { g <- good(x, tables); g$AGB <- -1; g }, "negOut")), "negOut")
  expect_error(standBiomass(x, mk(function(x, tables) { g <- good(x, tables); g$bark <- Inf; g }, "infOut")), "infOut")
  expect_error(standBiomass(x, mk(function(x, tables) good(x, tables)[, !"bark"], "noBark")), "noBark")
  expect_equal(standBiomass(x, mk(good, "ok"))$AGB, c(1, 2))
})

test_that("stage-path outputs are validated naming the method", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  m <- merchVolumeMethod("toySplit")
  m1 <- m; m1$label <- "x"; m1$name <- "badStem"; m1$stages$stem <- function(x, tables) 1
  expect_error(merchVolume(toyData(), m1), "badStem")
  m2 <- m; m2$name <- "negMerch"; m2$stages$merch <- function(stem, x, tables) -stem
  expect_error(merchVolume(toyData(), m2), "negMerch")
  m3 <- m; m3$name <- "badVol"; m3$stages$volume <- function(ms, x, tables)
    data.table::data.table(vol = 1, lowConfidence = FALSE)
  expect_error(merchVolume(toyData(), m3), "badVol")
  m4 <- m; m4$name <- "negVol"; m4$stages$volume <- function(ms, x, tables)
    data.table::data.table(vol = -ms - 1, lowConfidence = FALSE)
  expect_error(merchVolume(toyData(), m4), "negVol")
})

test_that("overwrite = FALSE refuses duplicates and TRUE replaces", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  expect_error(registerMerchVolumeMethod("toyChain", list(chain = identity)), "already registered")
  expect_error(registerMerchVolumeStage("stem", "toyStem", identity), "already registered")
  expect_error(registerMerchVolumeOnset("ageThreshold", identity), "already registered")
  expect_error(registerMerchVolumeStage("stem", "toyStem", function(x, tables) 0.25 * x$AGB, overwrite = TRUE), NA)
  expect_equal(merchVolume(toyData(), "toySplit")$vol[1], 2 * 0.8 * 25)
})

test_that("an NA onset gives 0 with a single warning per call, also in comparison mode", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData(); x$age[1] <- NA
  n <- 0L
  out <- withCallingHandlers(merchVolume(x, c("toySplit", "toyChain")),
                             warning = function(w) { n <<- n + 1L; invokeRestart("muffleWarning") })
  expect_equal(n, 1L)
  expect_equal(out$vol[c(1, 6)], c(0, 0))
  x$AGB[2] <- NA
  n <- 0L
  withCallingHandlers(merchVolume(x, c("toySplit", "toyChain")),
                      warning = function(w) { n <<- n + 1L; invokeRestart("muffleWarning") })
  expect_equal(n, 2L)   # one for AGB, one for the onset
})

test_that("minMerchAge is validated", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  for (bad in list(NA, "15", -1, c(1, 2), NULL))
    expect_error(merchVolume(toyData(), "toySplit", minMerchAge = bad), "minMerchAge")
  expect_error(merchVolume(toyData(), "toySplit", minMerchAge = 0), NA)
})

test_that("a zero-row x works in both directions", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  out <- merchVolume(toyData()[0], "toySplit", intermediates = TRUE)
  expect_equal(nrow(out), 0L)
  expect_true(all(c("vol", "lowConfidence", "method", "paramVersion", "stem", "merchStem") %in% names(out)))
  x <- data.table::data.table(vol = numeric(), canfi_species = integer(), juris_id = character(), ecozone = integer())
  o <- standBiomass(x, "toyForward")
  expect_equal(nrow(o), 0L)
  expect_true(all(c("AGB", "foliage", "method", "paramVersion") %in% names(o)))
})

test_that("tests do not leak registrations", {
  expect_false(any(grepl("^toy", names(merchVolumeMethods()))))
})

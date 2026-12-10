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
  expect_true("toyForward" %in% names(merchVolumeMethods("toBiomass")))
  expect_true(all(vapply(merchVolumeMethods("toBiomass"), function(m) m$direction, "") == "toBiomass"))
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
  expect_error(registerMerchVolumeMethod("m", list(chain = identity, direction = "toBiomass", stages = NULL)), NA)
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

test_that("method objects, comparison lists and malformed methods are parsed by the rule", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  expect_s3_class(merchVolumeMethod("toySplit"), "mvMethod")
  # names of a comparison list are ignored, even when they are method fields
  out <- merchVolume(toyData(), list(label = "toyChain", other = "toySplit"))
  expect_equal(out$method, rep(c("toyChain", "toySplit"), each = 5))
  f <- function(x, tables) data.table::data.table(vol = x$AGB, lowConfidence = FALSE,
                                                  stem = x$AGB, merchStem = x$AGB)
  attr(f, "label") <- "bare"
  out <- merchVolume(toyData(), list(chain = f, x = "toySplit"))
  expect_equal(out$method, rep(c("bare", "toySplit"), each = 5))
  out <- merchVolume(toyData(), list(onset = "toyChain", tables = "toySplit"))
  expect_equal(unique(out$method), c("toyChain", "toySplit"))
  # a method-shaped list with an invalid field names the field
  expect_error(merchVolume(toyData(), list(chain = "invalid")), "`chain` must be a function")
  expect_error(merchVolume(toyData(), list(chain = f, direction = "sideways")), "direction")
  # a named comparison list built from merchVolumeMethods()
  ms <- merchVolumeMethods("toVolume")[c("toySplit", "toyChain")]
  out <- merchVolume(toyData(), ms)
  expect_equal(out$method, rep(c("toySplit", "toyChain"), each = 5))
  # a method-shaped plain list is one method
  expect_equal(unique(merchVolume(toyData(), list(chain = f, label = "own"))$method), "own")
  # a stages-based toVolume object sent to standBiomass names the direction
  x <- data.table::data.table(vol = 1, canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  expect_error(standBiomass(x, merchVolumeMethod("toySplit")), "toySplit.*toVolume")
  expect_error(standBiomass(x, c("toyForward", "toyForward")), "single")
})

test_that("a resolved method object with an unregistered member names the method and member", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  m <- merchVolumeMethod("toySplit")
  unregisterMerchVolumeMember("stem", "toyStem")
  expect_error(merchVolume(toyData(), "toySplit"), "toySplit.*stem.*toyStem")
  expect_error(merchVolume(toyData(), m), "toySplit.*stem.*toyStem")
  registerMerchVolumeOnset("toyOnset2", function(x, tables, minMerchAge) rep(TRUE, nrow(x)))
  mc <- merchVolumeMethod("toyChain"); mc$onset <- "toyOnset2"
  unregisterMerchVolumeMember("onset", "toyOnset2")
  expect_error(merchVolume(toyData(), mc), "toyChain.*onset.*toyOnset2")
  # registration-time check on a plain list also names the method
  expect_error(registerMerchVolumeMethod("zz", list(chain = identity, onset = "nope")), "zz.*nope")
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

test_that("onset-NA counts are tracked by method position, not label", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  mk <- function(lab, nm = NULL) {
    f <- function(x, tables) data.table::data.table(vol = x$AGB, lowConfidence = FALSE,
                                                    stem = x$AGB, merchStem = x$AGB)
    attr(f, "label") <- lab; f
  }
  x <- toyData(); x$age[1] <- NA
  for (lab in c("", ".local", "custom")) {
    expect_warning(out <- merchVolume(x, mk(lab)), "NA for up to 1 row")
    expect_equal(out$vol[1], 0)
  }
  # two methods with the same label (distinct names, as comparison mode requires): the larger
  # count is kept
  onsetFew <- function(x, tables, minMerchAge) c(NA, rep(TRUE, nrow(x) - 1L))
  onsetMore <- function(x, tables, minMerchAge) c(NA, NA, NA, rep(TRUE, nrow(x) - 3L))
  m1 <- merchVolumeMethod(mk("same")); m1$onset <- onsetMore
  m2 <- merchVolumeMethod(mk("same")); m2$onset <- onsetFew; m2$name <- "same2"
  expect_warning(merchVolume(toyData(), list(m1, m2)), "up to 3 row")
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

test_that("confidence attributes follow the .mvRow reorder (chain and volume stage)", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[c(1, 3)]; x[, AGB := c(100, 40)]   # two active rows
  # chain returns reversed rows with .mvRow; the only TRUE flag is in the table attribute
  rev1 <- function(x, tables) {
    r <- data.table::data.table(vol = 0.8 * x$AGB, lowConfidence = FALSE, stem = x$AGB,
                                merchStem = x$AGB, .mvRow = x$.mvRow)[.N:1]
    attr(r, "lowConfidence") <- x$AGB[nrow(x):1] > 50; r
  }
  attr(rev1, "label") <- "rev1"
  out <- merchVolume(x, rev1)
  expect_equal(out$vol, c(80, 32)); expect_equal(out$lowConfidence, c(TRUE, FALSE))
  # volume stage: attribute on the table, and on vol, with reversed rows and .mvRow
  mk <- function(where) function(ms, x, tables) {
    v <- 2 * ms
    r <- data.table::data.table(vol = v, lowConfidence = FALSE, .mvRow = x$.mvRow)
    flag <- x$AGB > 50
    if (where == "table") attr(r, "lowConfidence") <- flag
    else { v <- r$vol; attr(v, "lowConfidence") <- flag; data.table::set(r, j = "vol", value = v) }
    r[.N:1]  # reversal after attaching: flags reversed with the rows
  }
  rev2 <- function(where) function(ms, x, tables) {
    r <- mk(where)(ms, x, tables)
    # re-attach flags so that they correspond to the reversed rows
    flag <- rev(x$AGB > 50)
    if (where == "table") attr(r, "lowConfidence") <- flag
    else { v <- r$vol; attr(v, "lowConfidence") <- flag; data.table::set(r, j = "vol", value = v) }
    r
  }
  for (w in c("table", "vol")) {
    m <- merchVolumeMethod("toySplit"); m$stages$volume <- rev2(w)
    out <- merchVolume(x, m)
    expect_equal(out$vol, c(80, 32))
    expect_equal(out$lowConfidence, c(TRUE, FALSE), info = w)
  }
  # in-order .mvRow keeps the attribute too
  inorder <- function(ms, x, tables) {
    r <- data.table::data.table(vol = 2 * ms, lowConfidence = FALSE, .mvRow = x$.mvRow)
    attr(r, "lowConfidence") <- x$AGB > 50; r
  }
  m <- merchVolumeMethod("toySplit"); m$stages$volume <- inorder
  expect_equal(merchVolume(x, m)$lowConfidence, c(TRUE, FALSE))
})

test_that("callbacks receive input with its data.table key", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData(); data.table::setkey(x, canfi_species)
  lookup <- data.table::data.table(canfi_species = c(101L, 204L), mult = c(1, 2))
  f <- function(x, tables) {
    r <- x[lookup]     # needs the key on canfi_species
    data.table::data.table(vol = r$AGB * r$mult, lowConfidence = FALSE, stem = r$AGB, merchStem = r$AGB)
  }
  attr(f, "label") <- "keyed lookup"
  out <- merchVolume(x, f)
  expect_equal(out$vol, ifelse(out$age >= 15 & out$AGB > 0, out$AGB * c(`101` = 1, `204` = 2)[as.character(out$canfi_species)], 0),
               ignore_attr = TRUE)
  g <- function(x, tables) {
    r <- x[lookup]
    data.table::data.table(AGB = r$vol * r$mult, stem = r$vol, merchStem = r$vol, bark = r$vol,
                           branches = r$vol, foliage = r$vol)
  }
  attr(g, "direction") <- "toBiomass"
  z <- data.table::data.table(vol = c(5, 10), canfi_species = c(101L, 204L), juris_id = "BC", ecozone = 9L)
  data.table::setkey(z, canfi_species)
  expect_equal(standBiomass(z, g)$AGB, c(5, 20))
})

test_that(".mvRow must be whole-number ids; factor ids are rejected, doubles are accepted", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[c(1, 3)]   # AGB 100, 40, both active
  mk <- function(conv, lab) {
    f <- function(x, tables) {
      data.table::data.table(vol = 0.8 * x$AGB, lowConfidence = FALSE, stem = x$AGB,
                             merchStem = x$AGB, .mvRow = conv(x$.mvRow))[.N:1]
    }
    attr(f, "label") <- lab; f
  }
  expect_error(merchVolume(x, mk(function(i) factor(i, levels = rev(unique(i))), "facId")), "facId.*mvRow")
  expect_error(merchVolume(x, mk(as.character, "chrId")), "chrId.*mvRow")
  expect_error(merchVolume(x, mk(function(i) i + 0.5, "fracId")), "fracId.*mvRow")
  out <- merchVolume(x, mk(as.numeric, "dblId"))
  expect_equal(out$vol, c(80, 32))
})

test_that("a three-row cycle in .mvRow is undone (forward permutation, flags follow)", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[c(1, 1, 3, 3)]; x[, AGB := c(100, 60, 40, 10)]
  f <- function(x, tables) {
    ord <- c(2L, 3L, 1L, 4L)
    r <- data.table::data.table(vol = 0.8 * x$AGB, lowConfidence = FALSE, stem = x$AGB,
                                merchStem = x$AGB, .mvRow = x$.mvRow)[ord]
    attr(r, "lowConfidence") <- (x$AGB > 50)[ord]; r
  }
  attr(f, "label") <- "cycle"
  out <- merchVolume(x, f)
  expect_equal(out$vol, 0.8 * c(100, 60, 40, 10))
  expect_equal(out$lowConfidence, c(TRUE, TRUE, FALSE, FALSE))
})

test_that("input keyed on AGB keeps its key in callbacks", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[AGB > 0]; data.table::setkey(x, AGB)
  lookup <- data.table::data.table(AGB = c(40, 100), mult = c(3, 1))
  f <- function(x, tables) {
    r <- x[lookup]
    data.table::data.table(vol = r$AGB * r$mult, lowConfidence = FALSE, stem = r$AGB, merchStem = r$AGB)
  }
  attr(f, "label") <- "aggKey"
  out <- merchVolume(x, f)
  expect_equal(out$vol[out$AGB == 40], 120)
  expect_equal(out$vol[out$AGB == 100 & out$age == 50], 100)
})

test_that("fields of a method-shaped list are validated, naming the field", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) data.table::data.table(vol = x$AGB, lowConfidence = FALSE,
                                                  stem = x$AGB, merchStem = x$AGB)
  expect_error(merchVolume(toyData(), list(chain = f, label = 1L)), "`label`")
  expect_error(merchVolume(toyData(), list(chain = f, name = c("one", "two"))), "`name`")
  expect_error(merchVolume(toyData(), list(chain = f, label = NA_character_)), "`label`")
  expect_error(merchVolume(toyData(), list(chain = f, onset = 1)), "`onset`")
  expect_error(merchVolume(toyData(), list(chain = f, onset = c("a", "b"))), "`onset`")
  expect_error(merchVolume(toyData(), list(chain = f, tables = 1)), "`tables`")
  expect_error(merchVolume(toyData(), list(chain = f, direction = c("toVolume", "toBiomass"))), "`direction`")
  expect_error(merchVolume(toyData(), list(stages = list(stem = "toyStem", merch = "toyMerch"))), "`stages`")
  expect_error(merchVolume(toyData(), list(stages = list(stem = "toyStem", merch = "toyMerch", volume = 1))),
               "stages\\$volume")
  expect_error(merchVolume(toyData(), list(chain = 1)), "`chain`")
})

test_that("a missing member is reported before rows are processed, even for inactive input", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  m <- merchVolumeMethod("toySplit")
  unregisterMerchVolumeMember("stem", "toyStem")
  x <- toyData(); x$age <- 0L
  expect_error(merchVolume(x, m), "toySplit.*stem.*toyStem")
  expect_error(merchVolume(x, "toySplit"), "toySplit.*stem.*toyStem")
})

test_that("a caller-supplied .mvRow column is an error", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData(); x[, .mvRow := 1:5]
  expect_error(merchVolume(x, "toySplit"), "\\.mvRow.*reserved")
  z <- data.table::data.table(vol = 1, canfi_species = 101L, juris_id = "BC", ecozone = 9L, .mvRow = 1L)
  expect_error(standBiomass(z, "toyForward"), "\\.mvRow.*reserved")
})

test_that("tests do not leak registrations", {
  expect_false(any(grepl("^toy", names(merchVolumeMethods()))))
})

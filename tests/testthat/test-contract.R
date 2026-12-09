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

test_that("shuffled multi-key input keeps order and per-row values", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  set.seed(1)
  x <- data.table::data.table(AGB = round(runif(60, 1, 300)), age = sample(1:120, 60, TRUE),
                              canfi_species = sample(c(101L, 204L, 304L), 60, TRUE),
                              juris_id = sample(c("BC", "AB"), 60, TRUE),
                              ecozone = sample(c(9L, 14L), 60, TRUE))
  out <- merchVolume(x, "toySplit")
  expect_equal(out$AGB, x$AGB)
  expect_equal(out$vol, ifelse(x$age >= 15, 0.8 * x$AGB, 0))
  y <- x[sample(.N)]
  out2 <- merchVolume(y, "toyChain")
  expect_equal(out2$vol, ifelse(y$age >= 15, 0.8 * y$AGB, 0))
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

test_that("tests do not leak registrations", {
  expect_false(any(grepl("^toy", names(merchVolumeMethods()))))
})

# Comparison mode (failure rule, duplicate names) and attributeStages().

mixedKeys <- function() {
  # 105/BC/9 is in every fixture set; 1001/BC/13 and 1802/BC/13 are only in the 2007 set.
  data.table::data.table(AGB = c(60, 80, 60, 100, 5), age = c(50L, 50L, 50L, 80L, 10L),
                         canfi_species = c(105L, 1001L, 1802L, 105L, 1001L),
                         juris_id = "BC", ecozone = c(9L, 13L, 13L, 9L, 13L))
}

test_that("an error from the first method stops a comparison call", {
  tb <- fixtureTables()
  expect_error(merchVolume(mixedKeys(), c("boudewynInverse", "boudewynInverse2007"), tables = tb),
               "boudewynInverse.*1001/BC/13")
})

test_that("an extra method's error is a warning naming method and keys, with NA for those keys only", {
  tb <- fixtureTables()
  x <- mixedKeys()
  ws <- character()
  out <- withCallingHandlers(
    merchVolume(x, c("boudewynInverse2007", "boudewynInverse"), tables = tb, intermediates = TRUE),
    warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_length(ws, 1L)
  expect_match(ws, "boudewynInverse")
  expect_match(ws, "1001/BC/13")
  expect_match(ws, "1802/BC/13")
  expect_false(grepl("105/BC/9", ws, fixed = TRUE))
  expect_equal(nrow(out), 10L)
  expect_equal(out$method, rep(c("boudewynInverse2007", "boudewynInverse"), each = 5))
  first <- out[method == "boudewynInverse2007"]
  expect_false(anyNA(first$vol))
  second <- out[method == "boudewynInverse"]
  bad <- second$canfi_species != 105L
  # rows of the failing keys are NA, including the young row (age 10) of 1001/BC/13
  expect_true(all(is.na(second$vol[bad])))
  expect_true(all(is.na(second$stem[bad])))
  expect_true(all(is.na(second$merchStem[bad])))
  expect_true(all(is.na(second$lowConfidence[bad])))
  # the other rows of that block still convert, exactly as a call on their own
  alone <- merchVolume(x[!bad], "boudewynInverse", tables = tb, intermediates = TRUE)
  expect_equal(second$vol[!bad], alone$vol)
  expect_equal(second$stem[!bad], alone$stem)
  expect_equal(second$lowConfidence[!bad], alone$lowConfidence)
  expect_equal(unique(second$paramVersion), unique(alone$paramVersion))
  # the input columns and their order are kept
  expect_equal(second[, names(x), with = FALSE], x)
})

test_that("an extra method failing on every key gives an all-NA block and one warning", {
  tb <- fixtureTables()
  x <- mixedKeys()[c(2, 3)]
  expect_warning(out <- merchVolume(x, c("boudewynInverse2007", "boudewynSplit"), tables = tb),
                 "boudewynSplit.*1001/BC/13.*1802/BC/13")
  expect_true(all(is.na(out[method == "boudewynSplit"]$vol)))
  expect_false(anyNA(out[method == "boudewynInverse2007"]$vol))
})

test_that("warnings of an extra method that succeeds are given once", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  warny <- function(x, tables) {
    warning("toy warning")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(warny, "label") <- "warny"
  ws <- character()
  withCallingHandlers(merchVolume(toyData(), list("toySplit", warny)),
                      warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_identical(ws, "toy warning")
})

test_that("an extra method that fails for one key keeps the warnings of the keys that succeed", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) {
    if (any(x$canfi_species == 204L)) stop("no parameters for 204")
    warning("from 101")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "picky"
  ws <- character()
  out <- withCallingHandlers(merchVolume(toyData(), list("toySplit", f)),
                             warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_equal(sum(ws == "from 101"), 1L)
  expect_true(any(grepl("picky.*204/BC/9.*no parameters for 204", ws)))
  p <- out[method == "picky"]
  expect_equal(p$vol, c(100, 0, NA, NA, 0))
})

test_that("comparison mode refuses duplicate method names, naming them", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  expect_error(merchVolume(toyData(), c("toySplit", "toyChain", "toySplit")),
               "distinct.*'toySplit'")
  f <- function(x, tables) data.table::data.table(vol = x$AGB, lowConfidence = FALSE,
                                                  stem = x$AGB, merchStem = x$AGB)
  expect_error(merchVolume(toyData(), list(f, f)), "distinct.*'custom'")
  m <- merchVolumeMethod("toySplit")
  m$stages$merch <- function(stem, x, tables) stem
  expect_error(merchVolume(toyData(), list("toySplit", m)), "distinct.*'toySplit'")
  m$name <- "toySplitNoMerch"
  expect_equal(unique(merchVolume(toyData(), list("toySplit", m))$method),
               c("toySplit", "toySplitNoMerch"))
})

# ---- attributeStages -------------------------------------------------------------------------

test_that("white spruce BC 9: stage attribution from boudewynInverse to boudewynSplit", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, 60, 100, 200))
  a <- attributeStages(x, "boudewynInverse", "boudewynSplit", tables = tb)
  expect_equal(nrow(a), 12L)
  expect_equal(a$step, rep(c("stem", "merch", "volume"), 4))
  expect_true(all(c("AGB", "canfi_species", "juris_id", "ecozone", "step", "ratio", "total") %in% names(a)))
  r <- function(agb, s) a[AGB == agb & step == s]$ratio
  # brief values (2026-12-08 scratch analysis)
  expectNear(c(r(60, "stem"), r(60, "merch"), r(60, "volume")), c(1.66, 1.28, 1.00), 0.01, "60 t/ha")
  expectNear(c(r(10, "stem"), r(10, "merch")), c(0.60, 1.02), 0.01, "10 t/ha")
  # values the code gives (exact eq. 2-3 roots; see the PR for the 10 t/ha stem ratio)
  expectNear(c(r(60, "stem"), r(60, "merch")), c(1.6565, 1.2849), 5e-4, "60 t/ha, pinned")
  expectNear(c(r(10, "stem"), r(10, "merch")), c(0.5912, 1.0251), 5e-4, "10 t/ha, pinned")
  # the first step is the hybrid, the last ends at the split
  A <- merchVolume(x, "boudewynInverse", tables = tb)$vol
  H <- merchVolume(x, "boudewynHybrid", tables = tb)$vol
  B <- merchVolume(x, "boudewynSplit", tables = tb)$vol
  expect_equal(a[step == "stem"]$volBefore, A)
  expect_equal(a[step == "stem"]$volAfter, H)
  expect_equal(a[step == "volume"]$volAfter, B)
  expect_equal(a[step == "stem"]$total, B / A)
})

test_that("the product of the step ratios is the total, in both orders", {
  tb <- fixtureTables()
  x <- data.table::data.table(AGB = c(10, 60, 59.75, 100, 200, 70, 150, 40),
                              age = 80L, canfi_species = c(105L, 105L, 105L, 105L, 105L, 1201L, 204L, 101L),
                              juris_id = "BC", ecozone = 9L)
  for (ord in c("forward", "reverse")) for (pair in list(c("boudewynInverse", "boudewynSplit"),
                                                         c("boudewynSplit", "boudewynInverse"),
                                                         c("boudewynHybrid", "boudewynSplit"),
                                                         c("boudewynInverse2007", "boudewynSplit"))) {
    a <- attributeStages(x, pair[1], pair[2], tables = tb, order = ord)
    p <- a[, .(prod = prod(ratio), total = total[1]), by = row]
    expect_equal(p$prod, p$total, tolerance = 1e-9, info = paste(ord, pair[1], pair[2]))
    expect_false(anyNA(p$prod), info = paste(ord, pair[1], pair[2]))
  }
})

test_that("reverse order swaps volume, merch, then stem", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, 60))
  a <- attributeStages(x, "boudewynInverse", "boudewynSplit", tables = tb, order = "reverse")
  expect_equal(a$step, rep(c("volume", "merch", "stem"), 2))
  A <- merchVolume(x, "boudewynInverse", tables = tb, intermediates = TRUE)
  B <- merchVolume(x, "boudewynSplit", tables = tb)$vol
  # both use eq. 1 on the same Table 3: swapping the volume stage changes nothing
  expect_equal(a[step == "volume"]$ratio, c(1, 1), tolerance = 1e-9)
  # the merch swap applies tableMerch to the inverse's own stemwood
  ms <- tableMerchOn("tableMerch")(A$stem, x, tb)
  v2 <- eq1InverseOn("nfi_current")(as.numeric(ms), x, tb)$vol
  expect_equal(a[step == "merch"]$volAfter, v2)
  expect_equal(a[step == "stem"]$volAfter, B)
})

test_that("a stages-based from swaps its own stages", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, 60, 200))
  a <- attributeStages(x, "boudewynHybrid", "boudewynSplit", tables = tb)
  expect_equal(a[step == "stem"]$ratio, rep(1, 3))       # same stem stage
  expect_equal(a[step == "volume"]$ratio, rep(1, 3))     # same volume stage
  H <- merchVolume(x, "boudewynHybrid", tables = tb)$vol
  B <- merchVolume(x, "boudewynSplit", tables = tb)$vol
  expect_equal(a[step == "merch"]$ratio, B / H)
})

test_that("boudewynInverse2007 uses the 2007 stage models for its first step", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, 60, 200))
  a <- attributeStages(x, "boudewynInverse2007", "boudewynSplit", tables = tb)
  st <- agbKeyedOn("nfi_current")(x, tb)
  ms <- eq23InverseOn("nfi_2007")(as.numeric(st), x, tb)
  v1 <- eq1InverseOn("nfi_2007")(as.numeric(ms), x, tb)$vol
  expect_equal(a[step == "stem"]$volAfter, v1)
  expect_equal(a[step == "stem"]$volBefore, merchVolume(x, "boudewynInverse2007", tables = tb)$vol)
  # the volume swap moves from the 2007 Table 3 to the current one, so it is not 1
  expect_false(isTRUE(all.equal(a[step == "volume"]$ratio, rep(1, 3))))
})

test_that("rows without merchantable volume give ratio 1 and a note; 0 before a positive after gives NA", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()   # rows 2 (age 10), 4 (AGB 0), 5 (AGB < 0) have no volume
  a <- attributeStages(x, "toySplit", "toySplit")
  expect_equal(a$ratio, rep(1, 15))
  expect_equal(a$total, rep(1, 15))
  expect_true(all(!is.na(a[row %in% c(2, 4, 5)]$note)))
  expect_true(all(is.na(a[row %in% c(1, 3)]$note)))
  # a merch stage giving 0: the next step's before is 0 and its after positive -> NA with a note
  registerMerchVolumeStage("merch", "toyZero", function(stem, x, tables) 0 * stem)
  registerMerchVolumeStage("volume", "toyPlusOne", function(merchStem, x, tables)
    data.table::data.table(vol = merchStem + 1, lowConfidence = FALSE))
  on.exit({ unregisterMerchVolumeMember("merch", "toyZero")
            unregisterMerchVolumeMember("volume", "toyPlusOne") }, add = TRUE)
  zero <- list(stages = list(stem = "toyStem", merch = "toyZero", volume = "toyVolume"), name = "zero")
  plus <- list(stages = list(stem = "toyStem", merch = "toyMerch", volume = "toyPlusOne"), name = "plus")
  a <- attributeStages(x[1], zero, plus)
  # volumes: start 0; stem swap 0; merch swap 2 * 40 = 80; volume swap 40 + 1 = 41
  expect_equal(a$volBefore, c(0, 0, 80))
  expect_equal(a$ratio[1], 1)
  expect_true(is.na(a$ratio[2]))
  expect_match(a$note[2], "0")
  expect_true(is.na(a$total[1]))
  expect_match(a$note[1], "0")
})

test_that("whole-chain methods without stage models, different onsets and wrong directions are errors", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  tb <- fixtureTables()
  expect_error(attributeStages(toyData(), "toyChain", "toySplit"), "toyChain.*stage models")
  expect_error(attributeStages(toyData(), "toySplit", "toyChain"), "toyChain.*stage models")
  m <- merchVolumeMethod("toySplit")
  m$onset <- function(x, tables, minMerchAge) rep(TRUE, nrow(x))
  m$name <- "anyAge"
  expect_error(attributeStages(toyData(), "toySplit", m), "onset")
  expect_error(attributeStages(toyData(), "toySplit", "toyForward"), "toBiomass")
  expect_error(attributeStages(toyData(), c("toySplit", "toyChain"), "toySplit"), "single")
  expect_error(attributeStages(toyData(), "toySplit", "toySplit", order = "sideways"))
})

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
  expect_equal(second[, names(x), with = FALSE], x, ignore_attr = "failures")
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

test_that("an extra method that fails for one key gives the warnings of the other keys once, with counts", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) {
    if (any(x$canfi_species == 204L)) stop("no parameters for 204")
    warning("from an ok key")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "picky"
  x <- rbind(toyData(), data.table::data.table(AGB = 30, age = 50L, canfi_species = 304L,
                                                juris_id = "BC", ecozone = 9L))
  ws <- character()
  out <- withCallingHandlers(merchVolume(x, list("toySplit", f)),
                             warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_identical(ws[1], "from an ok key (given for 2 keys)")
  expect_length(ws, 2L)
  expect_match(ws[2], "picky' failed for 1 of 3 keys: no parameters for 204 Key\\(s\\).*204/BC/9")
  p <- out[method == "picky"]
  expect_equal(p$vol, c(100, 0, NA, NA, 0, 30))
  fl <- attr(out, "failures")
  expect_equal(fl$method, "picky")
  expect_equal(fl$key, "204/BC/9")
  expect_match(fl$error, "no parameters for 204")
})

test_that("a failure warning lists at most 10 keys, and the classed condition and attribute hold all", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- data.table::data.table(AGB = 50, age = 50L, canfi_species = 101L:113L, juris_id = "BC",
                              ecozone = 9L)
  f <- function(x, tables) {
    if (any(x$canfi_species != 101L)) stop("no parameters")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "sparse"
  cond <- NULL
  out <- withCallingHandlers(merchVolume(x, list("toySplit", f)),
                             mvMethodFailure = function(w) { cond <<- w; invokeRestart("muffleWarning") })
  msg <- conditionMessage(cond)
  expect_match(msg, "^Method 'sparse' failed for 12 of 13 keys: no parameters")
  expect_match(msg, "111/BC/9 \\.\\.\\. and 2 more")
  expect_false(grepl("112/BC/9", msg, fixed = TRUE))
  expect_lt(nchar(msg), 1000)
  expect_equal(cond$method, "sparse")
  expect_equal(cond$keys, paste0(102:113, "/BC/9"))
  expect_equal(cond$error, rep("no parameters", 12))
  expect_equal(nrow(attr(out, "failures")), 12L)
  expect_equal(out[method == "sparse"]$vol, c(50, rep(NA, 12)))
})

test_that("a single-key call and a non-key error fail for all keys, keeping extra columns", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  x <- toyData()[3]
  x[, plot := "p1"]
  expect_warning(out <- merchVolume(x, c("toySplit", "toyNegative")), "failed for all 1 key\\(s\\)")
  expect_true(is.na(out[method == "toyNegative"]$vol))
  expect_equal(out[method == "toyNegative"]$plot, "p1")
  x <- toyData(); x[, plot := paste0("p", 1:5)]
  expect_warning(out <- merchVolume(x, c("toySplit", "toyNegative")),
                 "toyNegative' failed for all 2 key\\(s\\): Method 'toyNegative'.*negative")
  b <- out[method == "toyNegative"]
  expect_true(all(is.na(b$vol)))
  expect_equal(b$plot, paste0("p", 1:5))
  expect_equal(b$AGB, x$AGB)
  expect_equal(nrow(attr(out, "failures")), 2L)
})

test_that("a whole-call error that no single key reproduces keeps the rows and names the error", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) {
    if (length(unique(x$canfi_species)) > 1L) stop("mixed keys refused")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "oneKeyOnly"
  expect_warning(out <- merchVolume(toyData(), list("toySplit", f)),
                 "oneKeyOnly' failed on the whole call, but no single key failed.*mixed keys refused")
  expect_equal(out[method == "oneKeyOnly"]$vol, c(100, 0, 40, 0, 0))
  fl <- attr(out, "failures")
  expect_true(is.na(fl$key))
  expect_match(fl$error, "mixed keys refused")
  # an error on empty input: no keys to retry
  m <- merchVolumeMethod("toyChain")
  m$onset <- function(x, tables, minMerchAge) if (nrow(x) == 0L) stop("empty input") else x$age > 15
  m$name <- "emptyFails"
  expect_warning(out <- merchVolume(toyData()[0], list("toySplit", m)), "emptyFails.*empty input")
  expect_equal(nrow(out), 0L)
  expect_match(attr(out, "failures")$error, "empty input")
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

test_that("a method attributed to itself gives ratio exactly 1 at every step, across the ambiguous range", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(10, seq(55, 70, by = 0.25), 61, 100, 200), age = 80L)
  for (m in c("boudewynSplit", "boudewynHybrid", "boudewynInverse", "boudewynInverse2007"))
    for (ord in c("forward", "reverse")) {
      a <- attributeStages(x, m, m, tables = tb, order = ord)
      expect_true(all(a$ratio == 1), info = paste(m, ord))
      expect_true(all(a$total == 1), info = paste(m, ord))
    }
})

test_that("inverse vs hybrid at 61 t/ha: the shared eq. 2-3 and eq. 1 stages give ratio exactly 1", {
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(59.75, 60, 61, 65), age = 80L)
  A <- merchVolume(x, "boudewynInverse", tables = tb)$vol
  H <- merchVolume(x, "boudewynHybrid", tables = tb)$vol
  for (ord in c("forward", "reverse")) {
    a <- attributeStages(x, "boudewynInverse", "boudewynHybrid", tables = tb, order = ord)
    expect_true(all(a[step != "stem"]$ratio == 1), info = ord)
    expect_equal(a[step == "stem"]$ratio, H / A, info = ord)
    b <- attributeStages(x, "boudewynHybrid", "boudewynInverse", tables = tb, order = ord)
    expect_true(all(b[step != "stem"]$ratio == 1), info = ord)
    expect_equal(b[step == "stem"]$ratio, A / H, info = ord)
  }
})

test_that("mixed steps pass stage outputs downstream with their attributes", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  scaled <- function(f, s) function(stem, x, tables) structure(f * stem, scale = s)
  volOf <- function(f) function(merchStem, x, tables) {
    sc <- attr(merchStem, "scale")
    if (is.null(sc)) stop("merch output lost its attribute")
    data.table::data.table(vol = f * as.numeric(merchStem) * sc, lowConfidence = FALSE)
  }
  from <- list(stages = list(stem = "toyStem", merch = scaled(0.8, 2), volume = volOf(1)), name = "f")
  to <- list(stages = list(stem = function(x, tables) 0.25 * x$AGB, merch = scaled(0.5, 3),
                           volume = volOf(2)), name = "t")
  x <- toyData()[1]   # AGB 100: from 50 -> 40 -> 80; to 25 -> 12.5 -> 75
  a <- attributeStages(x, from, to)
  expect_equal(a$volAfter, c(40, 37.5, 75))
  expect_equal(a$ratio, c(0.5, 0.9375, 2))
  a <- attributeStages(x, from, to, order = "reverse")
  expect_equal(a$volAfter, c(160, 150, 75))
  expect_equal(prod(a$ratio), a$total[1])
})

test_that("a step from 0 to a positive volume makes the product NA while total is defined", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  registerMerchVolumeStage("merch", "toyZero", function(stem, x, tables) 0 * stem)
  registerMerchVolumeStage("volume", "toyVZero", function(merchStem, x, tables)
    data.table::data.table(vol = 0 * merchStem, lowConfidence = FALSE))
  on.exit({ unregisterMerchVolumeMember("merch", "toyZero")
            unregisterMerchVolumeMember("volume", "toyVZero") }, add = TRUE)
  from <- list(stages = list(stem = "toyStem", merch = "toyMerch", volume = "toyVZero"), name = "f")
  to <- list(stages = list(stem = "toyStem", merch = "toyZero", volume = "toyVolume"), name = "t")
  a <- attributeStages(toyData()[1], from, to, order = "reverse")
  expect_equal(c(a$volBefore, a$volAfter[3]), c(0, 80, 0, 0))
  expect_equal(a$ratio, c(NA, 0, 1))
  expect_equal(a$total, rep(1, 3))
  expect_true(is.na(prod(a$ratio)))
})

test_that("attributeStages: onset compared after resolving, input warnings once, lowConfidence per row", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  m <- merchVolumeMethod("toySplit")
  m$onset <- merchVolumeOnsets()[["ageThreshold"]]
  m$name <- "sameOnsetAsFunction"
  expect_error(attributeStages(toyData(), "toySplit", m), NA)
  x <- toyData(); x$AGB[2] <- NA; x$age[3] <- NA
  ws <- character()
  withCallingHandlers(attributeStages(x, "toySplit", "toySplit"),
                      warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_length(ws, 2L)
  expect_match(ws[1], "AGB")
  expect_match(ws[2], "onset")
  tb <- fixtureTables()
  x <- bc9(105, AGB = c(59.75, 100), age = 80L)
  a <- attributeStages(x, "boudewynInverse", "boudewynSplit", tables = tb)
  lowH <- merchVolume(x, "boudewynHybrid", tables = tb)$lowConfidence
  expect_true(all(a[row == 1]$lowConfidence))   # the mixed step's eq. 2-3 root is blended
  expect_equal(a[step == "stem"]$lowConfidence, lowH | merchVolume(x, "boudewynInverse", tables = tb)$lowConfidence |
                 merchVolume(x, "boudewynSplit", tables = tb)$lowConfidence)
})

test_that("exact-1 invariants hold at the edges of the inverse's ambiguous range (105/BC/9)", {
  tb <- fixtureTables()
  p <- CBMutils::boudewynParamsM3(105L, "BC", 9L, tb$nfi_current[paste0("table", 3:7)])
  # the solver's ambiguity flag; one solver call per vector (each call costs ~0.4 s)
  ambV <- function(B) suppressMessages(CBMutils::AGBtoM3(B, p))$ambiguous %in% TRUE
  grid <- seq(55, 70, by = 0.01)
  flags <- ambV(grid)
  sw <- which(diff(flags) != 0)
  expect_length(sw, 2L)   # one ambiguous interval on the fixtures
  # refine both switch points together: 100 sub-points per bracket per call
  lo <- grid[sw]; hi <- grid[sw + 1L]
  for (it in 1:7) {
    pts <- lapply(seq_along(lo), function(j) seq(lo[j], hi[j], length.out = 101))
    f <- ambV(unlist(pts))
    for (j in seq_along(lo)) {
      fj <- f[(j - 1L) * 101L + 1:101]
      i <- which(diff(fj) != 0)[1L]
      lo[j] <- pts[[j]][i]; hi[j] <- pts[[j]][i + 1L]
    }
  }
  edges <- (lo + hi) / 2
  expect_true(all(abs(edges - c(60.247087382161, 62.210357777489)) < 1e-6))  # Codex's re-review
  B <- sort(c(edges, edges - 1e-6, edges + 1e-6))
  expect_equal(ambV(edges + c(-1e-6, 1e-6, -1e-6, 1e-6)[c(1, 3)]), c(FALSE, TRUE))
  expect_equal(ambV(edges + 1e-6), c(TRUE, FALSE))
  x <- bc9(105, AGB = B, age = 80L)
  for (ord in c("forward", "reverse")) {
    for (m in c("boudewynInverse", "boudewynHybrid", "boudewynSplit", "boudewynInverse2007")) {
      a <- attributeStages(x, m, m, tables = tb, order = ord)
      expect_true(all(a$ratio == 1) && all(a$total == 1), info = paste(m, ord))
    }
    a <- attributeStages(x, "boudewynInverse", "boudewynHybrid", tables = tb, order = ord)
    expect_true(all(a[step != "stem"]$ratio == 1), info = ord)
    b <- attributeStages(x, "boudewynHybrid", "boudewynInverse", tables = tb, order = ord)
    expect_true(all(b[step != "stem"]$ratio == 1), info = ord)
  }
})

test_that("edits a member makes to x by reference do not reach the other method", {
  setFactor <- function(x, tables) { data.table::set(x, j = "factor", value = 2); x$AGB }
  plainStem <- function(x, tables) x$AGB
  idMerch <- function(stem, x, tables) stem
  byFactor <- function(merchStem, x, tables)
    data.table::data.table(vol = merchStem * x$factor, lowConfidence = FALSE)
  from <- list(stages = list(stem = setFactor, merch = idMerch, volume = byFactor), name = "setsFactor")
  to <- list(stages = list(stem = plainStem, merch = idMerch, volume = byFactor), name = "plain")
  x <- data.table::data.table(AGB = 100, age = 50L, canfi_species = 101L, juris_id = "BC",
                              ecozone = 9L, factor = 1)
  expect_equal(merchVolume(x, list(from, to))$vol, c(200, 100))
  for (ord in c("forward", "reverse")) {
    a <- attributeStages(x, from, to, order = ord)
    expect_equal(a$total, rep(0.5, 3), info = ord)
    expect_equal(prod(a$ratio), 0.5, info = ord)
    expect_equal(a[step == "stem"]$ratio, 0.5, info = ord)
  }
  expect_equal(x$factor, 1)
})

test_that("retry warnings are counted by distinct key and keep their class and fields", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) {
    if (any(x$canfi_species == 204L)) stop("no parameters for 204")
    w <- warningCondition("classed note", class = "toyNote", detail = "d1")
    nTimes <- if (all(x$canfi_species == 101L)) 2L else 1L
    for (i in seq_len(nTimes)) warning(w)
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "noisy"
  x <- rbind(toyData(), data.table::data.table(AGB = 30, age = 50L, canfi_species = 304L,
                                                juris_id = "BC", ecozone = 9L))
  notes <- list()
  withCallingHandlers(merchVolume(x, list("toySplit", f)),
                      toyNote = function(w) { notes[[length(notes) + 1L]] <<- w; invokeRestart("muffleWarning") },
                      mvMethodFailure = function(w) invokeRestart("muffleWarning"))
  expect_length(notes, 1L)
  expect_equal(conditionMessage(notes[[1]]), "classed note (given for 2 keys)")
  expect_s3_class(notes[[1]], "toyNote")
  expect_equal(notes[[1]]$detail, "d1")
})

test_that("a result without failures carries no stale failures attribute", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  f <- function(x, tables) {
    if (any(x$canfi_species == 204L)) stop("no parameters for 204")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "picky"
  out <- suppressWarnings(merchVolume(toyData(), list("toySplit", f)))
  expect_false(is.null(attr(out, "failures")))
  sub <- out[method == "toySplit"]
  data.table::set(sub, j = c("vol", "lowConfidence", "method", "paramVersion"), value = NULL)
  expect_false(is.null(attr(sub, "failures")))
  expect_null(attr(merchVolume(sub, "toySplit"), "failures"))
  expect_null(attr(merchVolume(sub, c("toySplit", "toyChain")), "failures"))
})

test_that("a mixed step passes one working table through its own stages", {
  plain <- function(x, tables) x$AGB
  merchSets <- function(stem, x, tables) { data.table::set(x, j = "factor", value = 2); stem }
  byFactor <- function(merchStem, x, tables)
    data.table::data.table(vol = merchStem * x$factor, lowConfidence = FALSE)
  from <- list(stages = list(stem = plain, merch = merchSets, volume = byFactor), name = "src")
  to <- list(stages = list(stem = function(x, tables) 2 * x$AGB, merch = function(stem, x, tables) stem,
                           volume = function(merchStem, x, tables)
                             data.table::data.table(vol = merchStem, lowConfidence = FALSE)),
             name = "tgt")
  x <- data.table::data.table(AGB = 100, age = 50L, canfi_species = 101L, juris_id = "BC",
                              ecozone = 9L, factor = 1)
  expect_equal(merchVolume(x, list(from, to))$vol, c(200, 200))
  a <- attributeStages(x, from, to)
  expect_equal(a$volAfter[1], 400)
  expect_equal(a[step == "stem"]$ratio, 2)
  expect_equal(a$total, rep(1, 3))
  expect_equal(x$factor, 1)
})

test_that("a repeated warning shows its count through a custom renderer and keeps distinct classes", {
  rm <- registerToys(); on.exit(rm(), add = TRUE)
  registerS3method("conditionMessage", "toyRendered", function(c) paste("rendered", c$detail))
  f <- function(x, tables) {
    if (any(x$canfi_species == 204L)) stop("no parameters for 204")
    warning(warningCondition("ignored", class = "toyRendered", detail = "d"))
    cls <- if (all(x$canfi_species == 101L)) "clsA" else "clsB"
    warning(warningCondition("same text", class = cls))
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }
  attr(f, "label") <- "rendered"
  x <- rbind(toyData(), data.table::data.table(AGB = 30, age = 50L, canfi_species = 304L,
                                                juris_id = "BC", ecozone = 9L))
  got <- list()
  withCallingHandlers(merchVolume(x, list("toySplit", f)),
                      warning = function(w) {
                        if (!inherits(w, "mvMethodFailure")) got[[length(got) + 1L]] <<- w
                        invokeRestart("muffleWarning")
                      })
  r <- Filter(function(w) inherits(w, "toyRendered"), got)
  expect_length(r, 1L)
  expect_equal(conditionMessage(r[[1]]), "rendered d (given for 2 keys)")
  expect_s3_class(r[[1]], "mvRepeatedWarning")
  expect_equal(r[[1]]$detail, "d")
  expect_length(Filter(function(w) inherits(w, "clsA"), got), 1L)
  expect_length(Filter(function(w) inherits(w, "clsB"), got), 1L)
})

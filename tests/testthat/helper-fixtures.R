unregisterMerchVolumeMember <- biomassVolumeConversion:::unregisterMerchVolumeMember
merchVolumeOnsets <- biomassVolumeConversion:::merchVolumeOnsets

# Toy members: stem = 0.5 * AGB, merch = 0.8 * stem, volume = 2 * merchStem.
# Each call records the number of rows it received in `toyCalls`.
toyCalls <- new.env()

# Registers the toy stages and methods; returns a function that removes them.
registerToys <- function() {
  toyCalls$stem <- toyCalls$merch <- toyCalls$volume <- integer()
  registerMerchVolumeStage("stem", "toyStem", function(x, tables) {
    toyCalls$stem <- c(toyCalls$stem, nrow(x)); 0.5 * x$AGB
  })
  registerMerchVolumeStage("merch", "toyMerch", function(stem, x, tables) {
    toyCalls$merch <- c(toyCalls$merch, nrow(x)); 0.8 * stem
  })
  registerMerchVolumeStage("volume", "toyVolume", function(merchStem, x, tables) {
    toyCalls$volume <- c(toyCalls$volume, nrow(x))
    data.table::data.table(vol = 2 * merchStem, lowConfidence = rep(FALSE, length(merchStem)))
  }, tables = "toySet")
  registerMerchVolumeMethod("toySplit", list(
    onset = "ageThreshold",
    stages = list(stem = "toyStem", merch = "toyMerch", volume = "toyVolume"),
    label = "toy split"))
  registerMerchVolumeMethod("toyChain", list(
    onset = "ageThreshold",
    chain = function(x, tables) {
      data.table::data.table(vol = 0.8 * x$AGB, lowConfidence = x$AGB > 150,
                             stem = 0.5 * x$AGB, merchStem = 0.4 * x$AGB)
    },
    tables = "toySet", label = "toy chain"))
  registerMerchVolumeMethod("toyBadLength", list(
    onset = "ageThreshold",
    chain = function(x, tables) {
      data.table::data.table(vol = 1, lowConfidence = FALSE, stem = 1, merchStem = 1)
    }, label = "bad"))
  registerMerchVolumeMethod("toyNegative", list(
    onset = "ageThreshold",
    chain = function(x, tables) {
      data.table::data.table(vol = rep(-1, nrow(x)), lowConfidence = FALSE,
                             stem = 1, merchStem = 1)
    }, label = "neg"))
  # key-dependent members: a per-species multiplier through a keyed merge (which sorts by key)
  mult <- data.table::data.table(canfi_species = c(101L, 204L, 304L), mult = c(1, 2, 3))
  keyedChain <- function(restore) function(x, tables) {
    r <- merge(data.table::data.table(canfi_species = x$canfi_species, AGB = x$AGB,
                                      .mvRow = x$.mvRow, ord = seq_len(nrow(x))),
               mult, by = "canfi_species")
    if (restore) r <- r[order(r$ord)]
    out <- data.table::data.table(vol = r$AGB * r$mult, lowConfidence = FALSE,
                                  stem = r$AGB, merchStem = r$AGB)
    if (!restore) out[, .mvRow := r$.mvRow]  # sorted by key, but carries the row id
    out
  }
  registerMerchVolumeMethod("toyKeyed", list(onset = "ageThreshold", chain = keyedChain(TRUE),
                                             label = "keyed"))
  registerMerchVolumeMethod("toyKeyedId", list(onset = "ageThreshold", chain = keyedChain(FALSE),
                                               label = "keyed id"))
  registerMerchVolumeMethod("toyForward", list(
    direction = "toBiomass",
    chain = function(x, tables) {
      data.table::data.table(AGB = 2 * x$vol, stem = x$vol, merchStem = 0.5 * x$vol,
                             bark = 0.1 * x$vol, branches = 0.2 * x$vol,
                             foliage = 0.1 * x$vol)
    },
    tables = "toySet", label = "toy forward"))
  function() {
    for (n in c("toySplit", "toyChain", "toyBadLength", "toyNegative", "toyForward", "toyKeyed", "toyKeyedId"))
      unregisterMerchVolumeMember("method", n)
    unregisterMerchVolumeMember("stem", "toyStem")
    unregisterMerchVolumeMember("merch", "toyMerch")
    unregisterMerchVolumeMember("volume", "toyVolume")
    invisible()
  }
}

toyData <- function() {
  data.table::data.table(AGB = c(100, 100, 40, 0, -5), age = c(50L, 10L, 80L, 60L, 60L),
                         canfi_species = c(101L, 101L, 204L, 204L, 101L),
                         juris_id = "BC", ecozone = 9L)
}

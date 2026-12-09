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
  registerMerchVolumeMethod("toyForward", list(
    direction = "toBiomass",
    chain = function(x, tables) {
      data.table::data.table(AGB = 2 * x$vol, stem = x$vol, merchStem = 0.5 * x$vol,
                             bark = 0.1 * x$vol, branches = 0.2 * x$vol,
                             foliage = 0.1 * x$vol)
    },
    tables = "toySet", label = "toy forward"))
  function() {
    for (n in c("toySplit", "toyChain", "toyBadLength", "toyNegative", "toyForward"))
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

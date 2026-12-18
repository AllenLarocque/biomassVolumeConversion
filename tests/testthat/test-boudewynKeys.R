# Expected keys, hard-coded from the species lookup of biomass_yieldTablesWS3
# (data/species_boudewyn_lookup.csv): speciesCode, canfi_species, ecozone_default (all BC).
expectedKeys <- data.frame(
  speciesCode = c("Pice_mar", "Pice_gla", "Pice_eng", "Pinu_ban", "Pinu_con", "Abie_bal",
                  "Abie_las", "Popu_tre", "Popu_bal", "Betu_pap", "Lari_lar", "Pseu_men",
                  "Pice_eng_gla", "Thuj_pli", "Tsug_het"),
  canfi_species = c(101L, 105L, 104L, 203L, 204L, 302L, 304L, 1201L, 1203L, 1303L, 602L, 500L,
                    105L, 702L, 402L),
  ecozone = 9L,
  stringsAsFactors = FALSE
)

test_that("same keys as biomass_yieldTablesWS3 for every species", {
  for (i in seq_len(nrow(expectedKeys))) {
    k <- boudewynKeys(expectedKeys$speciesCode[i], "BC")
    expect_s3_class(k, "data.table")
    expect_named(k, c("speciesCode", "canfi_species", "juris_id", "ecozone"))
    expect_identical(k$speciesCode, expectedKeys$speciesCode[i])
    expect_equal(k$canfi_species, expectedKeys$canfi_species[i])
    expect_identical(k$juris_id, "BC")
    expect_identical(k$ecozone, expectedKeys$ecozone[i])
  }
  all <- boudewynKeys(rev(expectedKeys$speciesCode), "BC")
  expect_identical(all$speciesCode, rev(expectedKeys$speciesCode))
  expect_equal(all$canfi_species, rev(expectedKeys$canfi_species))
})

test_that("ecozone overrides the default", {
  expect_identical(boudewynKeys("Pice_mar", "BC", 14L)$ecozone, 14L)
  expect_identical(boudewynKeys(c("Pice_mar", "Popu_tre"), "BC", 14)$ecozone, c(14L, 14L))
})

test_that("a custom lookup is used", {
  lut <- data.table::data.table(speciesCode = "Aaaa_bbb", canfi_species = 7L, sw_hw = "sw",
                                juris_id = "AB", ecozone_default = 6L)
  k <- boudewynKeys("Aaaa_bbb", "AB", lookup = lut)
  expect_equal(k$canfi_species, 7L)
  expect_identical(k$ecozone, 6L)
})

test_that("missing species stop, all named", {
  expect_error(boudewynKeys(c("Xxx_yyy", "Zzz_zzz")), "Xxx_yyy.*Zzz_zzz")
  expect_error(boudewynKeys(c("Pice_mar", "Xxx_yyy")), "Xxx_yyy")
  expect_error(boudewynKeys("Pice_mar", "ZZ"), "Pice_mar.*ZZ")
})

test_that("a lookup column named like an argument does not shadow it", {
  lut <- data.table::data.table(
    speciesCode = c("Aaaa_bbb", "Aaaa_bbb"), canfi_species = c(7L, 8L), sw_hw = "sw",
    juris_id = c("AB", "BC"), ecozone_default = c(6L, 9L),
    jurisdiction = c("BC", "AB"))
  k <- boudewynKeys("Aaaa_bbb", "AB", lookup = lut)
  expect_equal(k$canfi_species, 7L)
  expect_identical(k$ecozone, 6L)
  expect_equal(boudewynKeys("Aaaa_bbb", "BC", lookup = lut)$canfi_species, 8L)
})

test_that("ecozone is validated; a vector is per species with NA using the default", {
  expect_error(boudewynKeys("Pice_mar", "BC", Inf), "ecozone")
  expect_error(boudewynKeys("Pice_mar", "BC", 1.5), "ecozone")
  expect_error(boudewynKeys("Pice_mar", "BC", "a"), "ecozone")
  expect_error(boudewynKeys(c("Pice_mar", "Popu_tre"), "BC", 1:3), "ecozone")
  k <- boudewynKeys(c("Pice_mar", "Popu_tre"), "BC", c(14L, NA))
  expect_identical(k$ecozone, c(14L, 9L))
})

test_that("foreign lookup columns named like local variables do not shadow them", {
  lut <- data.table::data.table(
    speciesCode = c("Aaaa_bbb", "Cccc_ddd"), canfi_species = c(7L, 8L), sw_hw = "sw",
    juris_id = "AB", ecozone_default = c(6L, 5L),
    inJuris = FALSE, hit = c(2L, 1L), rows = "x", ez = 99L)
  k <- boudewynKeys(c("Cccc_ddd", "Aaaa_bbb"), "AB", lookup = lut)
  expect_equal(k$canfi_species, c(8L, 7L))
  expect_identical(k$ecozone, c(5L, 6L))
})

test_that("ecozone beyond the integer range is an error", {
  expect_error(boudewynKeys("Pice_mar", "BC", 1e10), "ecozone")
  expect_error(boudewynKeys("Pice_mar", "BC", -1e10), "ecozone")
})

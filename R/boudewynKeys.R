#' Species to Boudewyn parameter keys
#'
#' Looks up, for each species, the keys that select its parameters in the Boudewyn et al. (2007)
#' tables: the CanFI species code (`canfi_species`), the jurisdiction (`juris_id`) and the
#' ecozone (`ecozone`). The lookup table is read from the package file
#' `extdata/species_boudewyn_lookup.csv` on each call unless `lookup` is given.
#'
#' @param speciesCode Character vector of LandR species codes (for example `"Pice_mar"`).
#' @param jurisdiction Single jurisdiction code matching the lookup's `juris_id`. Default `"BC"`.
#' @param ecozone Whole number(s), or `NA` (the default), of length 1 or `length(speciesCode)`. `NA` uses
#'   that species' `ecozone_default` from the lookup; a number is used as given. `Inf` or fractions are an error.
#' @param lookup `NULL` (the default: the package's table) or a table with the columns
#'   `speciesCode`, `canfi_species`, `juris_id` and `ecozone_default`.
#'
#' @return A [data.table::data.table()] with columns `speciesCode`, `canfi_species`, `juris_id`
#'   and `ecozone` (integer), one row per element of `speciesCode`, in the input order.
#'   An error names every species with no row for `jurisdiction`.
#'
#' @examples
#' boudewynKeys(c("Pice_mar", "Popu_tre"), "BC")
#' boudewynKeys("Pice_mar", "BC", ecozone = 14L)
#' @export
boudewynKeys <- function(speciesCode, jurisdiction = "BC", ecozone = NA_integer_, lookup = NULL) {
  if (!is.character(speciesCode) || anyNA(speciesCode))
    stop("speciesCode must be a character vector without NA")
  if (!is.character(jurisdiction) || length(jurisdiction) != 1L || is.na(jurisdiction))
    stop("jurisdiction must be a single string")
  if (!(length(ecozone) %in% c(1L, length(speciesCode))) || !(is.numeric(ecozone) || all(is.na(ecozone))) ||
      any(is.infinite(ecozone)) || any(abs(ecozone) > .Machine$integer.max, na.rm = TRUE) || any(ecozone != round(ecozone), na.rm = TRUE))
    stop("ecozone must be whole numbers (finite) or NA, of length 1 or length(speciesCode)")
  if (is.null(lookup)) {
    lookup <- data.table::fread(system.file("extdata", "species_boudewyn_lookup.csv",
                                            package = "biomassVolumeConversion"))
  }
  lookup <- data.table::as.data.table(lookup)
  need <- c("speciesCode", "canfi_species", "juris_id", "ecozone_default")
  if (!all(need %in% names(lookup)))
    stop("lookup lacks the column(s): ", paste(setdiff(need, names(lookup)), collapse = ", "))

  # keep only the needed columns: no foreign column can shadow a local name inside `[`
  lookup <- lookup[, need, with = FALSE]
  inJuris <- lookup$juris_id == jurisdiction
  rows <- lookup[which(inJuris)]
  hit <- match(speciesCode, rows$speciesCode)
  if (anyNA(hit)) {
    missing <- unique(speciesCode[is.na(hit)])
    stop("No Boudewyn lookup entry for species ", paste0("'", missing, "'", collapse = ", "),
         " in jurisdiction '", jurisdiction, "'")
  }
  rows <- rows[hit]
  ez <- rep_len(as.integer(ecozone), length(speciesCode))
  data.table::data.table(
    speciesCode   = speciesCode,
    canfi_species = rows$canfi_species,
    juris_id      = jurisdiction,
    ecozone       = data.table::fifelse(is.na(ez), as.integer(rows$ecozone_default), ez)
  )
}

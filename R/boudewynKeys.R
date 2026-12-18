#' Species to Boudewyn parameter keys
#'
#' Looks up, for each species, the keys that select its parameters in the Boudewyn et al. (2007)
#' tables: the CanFI species code (`canfi_species`), the jurisdiction (`juris_id`) and the
#' ecozone (`ecozone`). The lookup table is read from the package file
#' `extdata/species_boudewyn_lookup.csv` on each call unless `lookup` is given.
#'
#' @param speciesCode Character vector of LandR species codes (for example `"Pice_mar"`).
#' @param jurisdiction Single jurisdiction code matching the lookup's `juris_id`. Default `"BC"`.
#' @param ecozone Single whole number, or `NA` (the default). `NA` uses each species' `ecozone_default`
#'   from the lookup; a number is used for every species.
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
  if (length(ecozone) != 1L || !(is.na(ecozone) ||
      (is.numeric(ecozone) && ecozone == round(ecozone))))
    stop("ecozone must be a single whole number or NA")
  if (is.null(lookup)) {
    lookup <- data.table::fread(system.file("extdata", "species_boudewyn_lookup.csv",
                                            package = "biomassVolumeConversion"))
  }
  lookup <- data.table::as.data.table(lookup)
  need <- c("speciesCode", "canfi_species", "juris_id", "ecozone_default")
  if (!all(need %in% names(lookup)))
    stop("lookup lacks the column(s): ", paste(setdiff(need, names(lookup)), collapse = ", "))

  rows <- lookup[lookup$juris_id == jurisdiction]
  hit <- match(speciesCode, rows$speciesCode)
  if (anyNA(hit)) {
    missing <- unique(speciesCode[is.na(hit)])
    stop("No Boudewyn lookup entry for species ", paste0("'", missing, "'", collapse = ", "),
         " in jurisdiction '", jurisdiction, "'")
  }
  rows <- rows[hit]
  data.table::data.table(
    speciesCode   = speciesCode,
    canfi_species = rows$canfi_species,
    juris_id      = jurisdiction,
    ecozone       = if (is.na(ecozone)) as.integer(rows$ecozone_default) else as.integer(ecozone)
  )
}

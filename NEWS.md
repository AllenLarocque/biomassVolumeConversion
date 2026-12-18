# biomassVolumeConversion 0.1.1

* `boudewynKeys()`: the species to Boudewyn parameter keys lookup (CanFI species code, jurisdiction,
  ecozone) that biomass_yieldTablesWS3 keeps in its own table. The table ships as
  `inst/extdata/species_boudewyn_lookup.csv` (a byte-for-byte copy of the module's); an ecozone
  argument overrides the table's default, and species with no row are all named in the error.

# biomassVolumeConversion 0.1.0

* Package skeleton: the `merchVolume()` (biomass to volume) and `standBiomass()` (volume to
  biomass) contracts, registries for onset rules, stage models and methods (with a `direction`),
  `merchVolumeMethods()`, and the shared input and output rules. Built-in onset `ageThreshold`.
  The Boudewyn family members, table loading, comparison and docs follow.
* Comparison mode: an error from a method after the first becomes a warning (class
  `"mvMethodFailure"`) that leads with the first error and names at most 10 failing keys; those keys'
  rows get `NA` (the method is re-run key by key) and the full list is `attr(result, "failures")`.
  Method names must be distinct (duplicates are an error).
* `attributeStages()`: the volume ratio each stage swap causes between two methods, in stage order
  or reverse, with a per-row `lowConfidence`. Unchanged stage models reuse the outputs already
  computed (ratio exactly 1); whole-chain `boudewynInverse` and `boudewynInverse2007` take part
  through their equation 2-3 and 1 inverses. Stage factories carry a `stageId`.
* README: both contracts with examples, the members of each direction, and "The broad issue"
  (why converting biomass to volume has no right answer, with sources).
* Vignette `boudewyn-family` (precomputed; re-knit with `data-raw/knit-vignette.R`): the onset and
  three-stage diagram, each stage's data basis, per-stage curves and attribution in both swap orders
  for four BC species, coverage of every member over all NFI keys, and, for every BC key, the
  largest and the smallest ratio `boudewynSplit` / `boudewynInverse`, with the AGB and stage of
  each (`data-raw/familySummary.R`).
* Bug fix: `paramVersionOf()` now identifies every file of the `nfi_current` and `nfi_2007` sets
  (the digest of the set's sorted `file:sha256` pairs in `tables$versions`), not only Table 3. An
  edit to Table 6_tb or 7_tb, or to the 2007 Tables 4 to 7, used to leave `paramVersion` unchanged,
  so cache keys built on it reused stale volumes. The format (`NFI-current@<8 hex>`,
  `NFI-2007@<8 hex>`) is unchanged; the digits of existing versions change once. `tableMerch`
  versions are unchanged. An NFI set with an incomplete entry in `tables$versions` (a missing file
  name, an `NA` or empty SHA-256, or no `file` or `sha256` column) has version `NA_character_`.
* Bug fix: the 2007 tables (`nfi_2007`) code Yukon `YK`; callers and the current tables use `YT`, so
  no Yukon key reached the 2007 tables in `boudewynInverse2007` and `boudewynForward2007`. On load,
  `YK` now becomes `YT`, next to the existing `NF` to `NL` mapping. The 2007 Table 5 has no Yukon
  rows, so Yukon keys convert only in ecozones that NT covers in Table 5 (through the NT substitute
  of `CBMutils::boudewynParamsM3()`); the others still stop at Table 5. A caller passing `"YK"` to
  these members now gets "no parameters".
* Vignette section 5, "Effect on a harvest plan": the TSA 40 comparison run (`boudewynSplit`
  against `boudewynInverse` in `biomass_yieldTablesWS3` 0.4.0 and ws3), Figure 8 and Table 9.

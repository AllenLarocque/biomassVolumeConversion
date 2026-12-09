# biomassVolumeConversion 0.0.0.9000 (development version)

* Package skeleton: the `merchVolume()` (biomass to volume) and `standBiomass()` (volume to
  biomass) contracts, registries for onset rules, stage models and methods (with a `direction`),
  `merchVolumeMethods()`, and the shared input and output rules. Built-in onset `ageThreshold`.
  The Boudewyn family members, table loading, comparison and docs follow.
* Comparison mode: an error from a method after the first becomes a warning naming the method and
  the failing keys, whose rows get `NA` (the method is re-run key by key); method names must be
  distinct (duplicates are an error).
* `attributeStages()`: the volume ratio each stage swap causes between two methods, in stage order
  or reverse; whole-chain `boudewynInverse` and `boudewynInverse2007` take part through their
  equation 2-3 and 1 inverses.

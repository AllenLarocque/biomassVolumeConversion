# biomassVolumeConversion

Stand-level conversions between aboveground biomass and gross merchantable volume, in both
directions, built from registered methods. This README is a stub; the full documentation follows.

## Contracts

```r
merchVolume(x, method = "boudewynSplit", tables = NULL, minMerchAge = 15L, intermediates = FALSE)
standBiomass(x, method = "boudewynForward", tables = NULL)
```

* `merchVolume()`: `x` has `AGB` (t/ha), `age`, `canfi_species`, `juris_id`, `ecozone`; returns `x`
  plus `vol` (m3/ha), `lowConfidence`, `method`, `paramVersion` (and `stem`, `merchStem` with
  `intermediates = TRUE`).
* `standBiomass()`: `x` has `vol`, `canfi_species`, `juris_id`, `ecozone`; returns `x` plus `AGB`,
  `stem`, `merchStem`, `bark`, `branches`, `foliage` (t/ha), `method`, `paramVersion`.

Methods are registered with `registerMerchVolumeMethod()` (stages with
`registerMerchVolumeStage()`, onset rules with `registerMerchVolumeOnset()`) and carry a
`direction` (`"toVolume"` or `"toBiomass"`); each entry point rejects the other direction's
methods. `merchVolumeMethods()` lists them.

# biomassVolumeConversion

Stand-level conversions between aboveground biomass and merchantable volume, in both directions:

* `merchVolume()`: aboveground biomass of one species (t/ha) to merchantable volume (m³/ha), on
  the volume basis of the fitted model (see *Volume basis* below).
  A forest simulator such as LandR grows biomass, and a harvest planner such as ws3 plans on
  volume; this function connects the two.
* `standBiomass()`: merchantable volume to aboveground biomass and its components (t/ha), the
  direction in which Canada's national stand-level models were built.

Each conversion is a registered **method**. The package ships the *Boudewyn family*: methods built
on the national volume-to-biomass models of Boudewyn et al. (2007) and their parameter tables from
the National Forest Inventory (NFI). Several methods can run in one call, so the spread between them
is part of the output. The vignette `vignette("boudewyn-family")` shows where and why they disagree.

## Installation

In a SpaDES project, list the package in `setupProject(packages = )` or in a module's `reqdPkgs`:

```r
reqdPkgs = list("AllenLarocque/biomassVolumeConversion@allen-dev")
```

Outside SpaDES:

```r
remotes::install_github("AllenLarocque/biomassVolumeConversion@allen-dev")
```

Until the package reaches the default branch (`main`), install from `allen-dev` as above; after the
0.1.0 release, use `@v0.1.0`.

The package depends on CBMutils, which holds the Boudewyn equations (the `Remotes` field in
`DESCRIPTION` pins the version).

## Parameter tables

```r
library(biomassVolumeConversion)
tb <- merchVolumeTables(dir = "inputs")   # e.g. inputPath(sim) inside a module
```

`merchVolumeTables()` downloads, with `reproducible::prepInputs()`, only the tables that the
requested methods need:

* `nfi_current`: NFI Appendix 2 Tables 3–7 and the biomass-keyed Tables 6_tb and 7_tb, the set the
  NFI serves today;
* `nfi_2007`: Tables 3–7 as printed in the 2007 report (NFI's "old version (as published)");
* `tableMerch`: the merchantable-share parameters used by LandRCBM (a Google Drive file).

It records the SHA-256 of every file. Each result carries a `paramVersion` such as
`NFI-current@a59eb360;tableMerch@47981475`, so a consumer can put it in its cache keys and a change
of tables cannot pass unnoticed.

## Volume basis

Every member returns merchantable volume on the basis its Boudewyn model was fitted to, and takes
volume on that basis in the other direction; the package converts no basis. The 2007 report and
CBMutils describe that input as gross merchantable volume, except for the published BC fits, which
used net merchantable volume. Whether the NFI's current (refitted) tables keep the same basis is not
documented, so this is an open question for every member equally.

## Biomass to volume: `merchVolume()`

```r
merchVolume(x, method = "boudewynSplit", tables = NULL, minMerchAge = 15L, intermediates = FALSE)
```

`x` is a `data.table` with one row per species and point: `AGB` (t/ha, aboveground biomass of that
species), `age`, `canfi_species` (the national species code), `juris_id` (province or territory)
and `ecozone`. For a mixed stand, give one row per species and add up the volumes.

```r
library(data.table)
x <- data.table(AGB = c(10, 60, 150), age = c(12L, 40L, 90L),
                canfi_species = 105L, juris_id = "BC", ecozone = 9L)   # white spruce, Boreal Plains
merchVolume(x, tables = tb)
#>    AGB age canfi_species juris_id ecozone       vol lowConfidence        method
#> 1:  10  12           105       BC       9   0.00000         FALSE boudewynSplit
#> 2:  60  40           105       BC       9  26.95841         FALSE boudewynSplit
#> 3: 150  90           105       BC       9 217.75193         FALSE boudewynSplit
#> (paramVersion column omitted)
```

The first row is younger than `minMerchAge`, so the onset rule gives it no merchantable volume.
`lowConfidence` flags rows a member considers unreliable (for example, AGB where several volumes give
the same biomass, or outside the range of a share table). With `intermediates = TRUE` the result also
has `stem` and `merchStem` (t/ha), the total and merchantable stemwood between the stages.

Give several methods to compare them. The first is the one to use; the others are stacked below it:

```r
merchVolume(x, c("boudewynSplit", "boudewynInverse"), tables = tb)
#>    AGB age          method   vol
#> 1:  10  12   boudewynSplit   0.0
#> 2:  60  40   boudewynSplit  27.0
#> 3: 150  90   boudewynSplit 217.8
#> 4:  10  12 boudewynInverse   0.0
#> 5:  60  40 boudewynInverse  12.7
#> 6: 150  90 boudewynInverse 206.9
#> (columns selected and vol rounded for display)
```

If a method after the first cannot convert a key, its rows get `NA` with a warning of class
`mvMethodFailure`, and `attr(result, "failures")` lists the keys. `attributeStages()` splits the
ratio between two methods into the part each stage causes.

### Members (direction `"toVolume"`)

| Method | Onset | Stages (stem → merch → volume) | Label | Tables |
|---|---|---|---|---|
| `boudewynSplit` (default) | `ageThreshold` | `agbKeyed` → `tableMerch` → `eq1Inverse` | Boudewyn2007 split (6_tb, tableMerch, eq. 1) | `nfi_current`, `tableMerch` |
| `boudewynHybrid` | `ageThreshold` | `agbKeyed` → `eq23Inverse` → `eq1Inverse` | Boudewyn2007 hybrid (6_tb, eq. 2-3, eq. 1) | `nfi_current` |
| `boudewynInverse` | `ageThreshold` | whole chain (`CBMutils::AGBtoM3()`) | Boudewyn2007 exact inverse (CBMutils::AGBtoM3) | `nfi_current` |
| `boudewynInverse2007` | `ageThreshold` | whole chain, as `boudewynInverse` | Boudewyn2007 exact inverse, 2007 printed tables | `nfi_2007` |

Coverage: only `boudewynSplit` converts every key of the current NFI tables. The others stop for
keys whose Boudewyn Table 5 lookup fails (432 of 1,525 current keys, most in QC and ON; 302 of 893
for the 2007 member); see `vignette("boudewyn-family")`, section "Over all keys".

The stages:

* `agbKeyed`: stemwood share of AGB from the biomass-keyed Tables 6_tb and 7_tb.
* `tableMerch`: merchantable share of stemwood from LandRCBM's `tableMerch`, a smooth curve with a
  floor.
* `eq23Inverse`: Boudewyn's equations 2–3 (Tables 4–5) solved for merchantable stemwood.
* `eq1Inverse`: Boudewyn's equation 1 (Table 3) solved for volume.

A whole-chain method solves all three stages together, because its stemwood share (Tables 6–7) is
keyed on the volume it is solving for.

## Volume to biomass: `standBiomass()`

```r
standBiomass(x, method = "boudewynForward", tables = NULL)
```

`x` has `vol` (m³/ha, merchantable, on the basis of the fitted model), `canfi_species`, `juris_id` and `ecozone`. The result
adds `AGB`, `stem`, `merchStem`, `bark`, `branches` and `foliage` (t/ha). Here `stem` is all
stemwood (merchantable trees, non-merchantable trees and saplings) and `merchStem` the stemwood of
merchantable trees.

```r
v <- data.table(vol = c(50, 150), canfi_species = 105L, juris_id = "BC", ecozone = 9L)
standBiomass(v, tables = tb)
#>    vol       AGB     stem merchStem      bark branches  foliage          method
#> 1:  50  69.65982 44.63849  24.17872  6.512504 10.86920 7.639621 boudewynForward
#> 2: 150 120.79779 84.04436  66.03524 11.998161 15.51317 9.242101 boudewynForward
#> (key and paramVersion columns omitted)
```

Where the inverse has a single solution, `boudewynInverse` takes these AGB values back to 50 and
150 m³/ha.

### Members (direction `"toBiomass"`)

| Method | Stages | Label | Tables |
|---|---|---|---|
| `boudewynForward` (default) | whole chain (`CBMutils::m3ToAGB()`) | Boudewyn2007 volume to biomass | `nfi_current` |
| `boudewynForward2007` | whole chain, as `boudewynForward` | Boudewyn2007 volume to biomass, 2007 printed tables | `nfi_2007` |

Coverage: both forward members use the same Table 5 lookup as the inverse, so they stop for the
same keys (432 of 1,525 current, 302 of 893 in 2007); see the vignette.

## Adding methods

`registerMerchVolumeStage()`, `registerMerchVolumeOnset()` and `registerMerchVolumeMethod()` add
members, and `merchVolumeMethods()` lists them. A method can also be given directly as a list or a
function. Consumers name a method; they need not know how it works.

## The broad issue

**1. The national models run one way.** Harvest planners work in merchantable volume, while
landscape simulators such as LandR produce biomass. Canada's national stand-level models
(Boudewyn et al. 2007, with parameters served by the NFI) start from merchantable volume. In
order, they compute the stemwood of merchantable trees (equation 1), add the stemwood of smaller
trees and saplings (equations 2–3), divide total stemwood by its share of AGB (equations 4–7) to
get AGB, and use the same shares to split AGB into stemwood, bark, branches and foliage. Nothing in
the report goes from biomass back to volume.

**2. Nobody has published the reverse chain.** We found no framework that runs the whole chain
backwards. The closest is a technical note from the European Commission's Joint Research Centre
that inverts equation 1 alone, to get volume from merchantable carbon (Pilli & Blujdea 2017). The
Centre's later methods report names the problem directly: its harvest tool converts biomass to
volume with constant factors, while the forward models are non-linear, so the two directions can
disagree (Blujdea et al. 2026).

**3. Going backwards is a calibration problem.** Predicting x from a model fitted as y on x has two
standard answers. One solves the published model for x; the other fits x on y directly. Eisenhart
(1939) argued for solving the fitted model when the x values were set or restricted in the sample.
Krutchkoff (1967) found that fitting the needed direction gives a smaller mean squared error, and
Krutchkoff (1969) that solving the model can do better when predicting outside the range of the
data. Which is better therefore depends on how closely the stands being converted resemble the
plots the model was fitted to. Simulated cohorts may not resemble them. In this package,
`boudewynInverse` solves the published model, and `boudewynSplit` uses tables refitted on biomass
(6_tb and 7_tb) for the first stage.

**4. Below merchantable size, biomass says nothing about volume.** A young stand has biomass but no
merchantable volume. In the forward system its biomass comes from separate look-up tables, not
from volume (Boudewyn et al. 2007, scenario 3). Practice therefore uses a threshold: Penner et al.
(1997) computed no conversion factor where the mean stand diameter was below the merchantable
limit, and BC's VDYP7 advances a young stand's age until it reaches a height of about 6–8 m (BC
Ministry of Forests 2019). This package does the same, with an onset rule (by default, age at least
`minMerchAge`), not by inverting a curve.

**5. The forward models have known weak points.** The 2007 authors report a small positive bias in
their non-merchantable and sapling factors, mostly in stands with small or few trees, and add that
the true factors may be larger, because some plots did not measure the smallest trees (Boudewyn et
al. 2007). A national comparison with NFI plots found the non-merchantable component significantly
biased, always as an overestimate, for 11 of 16 leading species (Shaw et al. 2014). The models have
no age or density term, which can overstate stemwood in older, low-density aspen stands (Lau et al.
2026). And assigning one leading species to a mixed stand adds error (Shaw et al. 2014; Heffner et
al. 2021); this package converts each species separately.

**6. Which parameters, exactly?** The NFI's online tables are a refit of those printed in 2007, and
the refit is not documented beyond a note that the parameters were updated (NFI, biomass help
page). Tables 6_tb and 7_tb, keyed on biomass, are not in the 2007 report and have no published
method; according to the Internet Archive record we were pointed to, they were absent from a
capture of January 2022 and present in one of March 2024. `tableMerch`, the merchantable-share curve of
LandRCBM, was fitted by the LandRCBM team in 2025 (CBMutils pull request #66). The package therefore
records the version of every table it used, and treats the 2007 printed tables as a separate family
member.

**7. The spread between members shows sensitivity to method choice.** When one fitted model is
applied to every cohort, its bias and parameter error are shared by all of them and do not shrink
when cohorts are summed over a landscape (Roxburgh & Paul 2025). The package reports the spread
between coherent members, which shows how much the choice of method matters. It is not the full
error: biases shared by every member (equation 1 and its Table 3 are common to all of them) do not
appear in that spread, so it is a lower bound on the uncertainty from model choice. Its default,
`boudewynSplit`, is chosen for consistency with LandRCBM, which splits biomass into carbon pools with
the same tables (LandRCBM_split3pools); it is not claimed to be the most accurate member.

**8. "Volume" is not one quantity.** Provinces measure merchantable volume to different standards
(minimum diameter, top diameter, stump height, gross or net), and every member returns volume on
the basis its Boudewyn model was fitted to (see *Volume basis*). There are routes outside the
family: tree-level national biomass equations (Lambert et al. 2005) combined with national stem
taper models (Ung et al. 2013), or models that predict merchantable
volume directly (e.g. Ung et al. 2009). No member has been tested against plot data yet. Québec's
open temporary-plot inventories carry gross merchantable volume and component biomass on the same
plots (MRNF 2026), which allows such a test; it is planned.

## References

* Blujdea, V.N.B., et al. (2026). *JRC Forest Carbon Model: Scientific Approach, Methodology and
  Use.* European Commission, Joint Research Centre. <https://doi.org/10.2760/9180058>
* Boudewyn, P., Song, X., Magnussen, S., Gillis, M.D. (2007). *Model-based, volume-to-biomass
  conversion for forested and vegetated land in Canada.* Information Report BC-X-411. Natural
  Resources Canada, Canadian Forest Service, Pacific Forestry Centre, Victoria, BC.
  <https://ostrnrcan-dostrncan.canada.ca/handle/1845/221201>
* British Columbia Ministry of Forests, Forest Analysis and Inventory Branch (2019). *Variable
  Density Yield Projection, Volume 1 – VDYP7 Overview*, version 2.1.
  <https://www2.gov.bc.ca/assets/gov/farming-natural-resources-and-industry/forestry/stewardship/forest-analysis-inventory/software/vdyp/volume_1_vdypoverview.pdf>
* CBMutils pull request #66 (2025), merchantable proportions for LandRCBM.
  <https://github.com/PredictiveEcology/CBMutils/pull/66>
* Eisenhart, C. (1939). The interpretation of certain regression methods and their use in
  biological and industrial research. *Annals of Mathematical Statistics* 10(2): 162–186.
  <https://doi.org/10.1214/aoms/1177732214>
* Heffner, J., Steenberg, J.W.N., Leblon, B. (2021). Comparison between empirical models and the
  CBM-CFS3 carbon budget model to predict carbon stocks and yields in Nova Scotia forests.
  *Forests* 12(9): 1235. <https://doi.org/10.3390/f12091235>
* Krutchkoff, R.G. (1967). Classical and inverse regression methods of calibration.
  *Technometrics* 9(3): 425–439. <https://doi.org/10.1080/00401706.1967.10490486>
* Krutchkoff, R.G. (1969). Classical and inverse regression methods of calibration in
  extrapolation. *Technometrics* 11(3): 605–608. <https://doi.org/10.1080/00401706.1969.10490714>
* Lambert, M.-C., Ung, C.-H., Raulier, F. (2005). Canadian national tree aboveground biomass
  equations. *Canadian Journal of Forest Research* 35(8): 1996–2018.
  <https://doi.org/10.1139/x05-112>
* Lau, N., Sattler, D.F., Michaelian, M., Hararuk, O. (2026). Improving carbon modeling in
  aspen-dominated forests: lessons from CBM-CFS3 evaluation against long-term field data.
  *Ecological Applications* 36(6): e70307. <https://doi.org/10.1002/eap.70307>
* LandRCBM_split3pools (PredictiveEcology), SpaDES module.
  <https://github.com/PredictiveEcology/LandRCBM_split3pools>
* MRNF, Ministère des Ressources naturelles et des Forêts du Québec (2026). *Placettes-échantillons
  temporaires* (2nd to 5th inventories) [datasets], CC BY 4.0.
  <https://www.donneesquebec.ca/recherche/dataset/placettes-echantillons-temporaires-du-cinquieme-inventaire>
* National Forest Inventory (accessed 2026-12-08). *Biomass Calculator: model-based,
  volume-to-biomass conversion for forested and vegetated land in Canada* [parameter tables].
  <https://nfi.nfis.org/en/biomass_models>; *Biomass Calculator Help Page*,
  <https://nfi.nfis.org/en/biomass_help>. Internet Archive captures of the models page, 2022-01-21
  and 2024-03-11, not consulted by us directly:
  <https://web.archive.org/web/20220121111432/https://nfi.nfis.org/en/biomass_models>,
  <https://web.archive.org/web/20240311035624/https://nfi.nfis.org/en/biomass_models>.
* Penner, M., Power, K., Muhairwe, C., Tellier, R., Wang, Y. (1997). *Canada's forest biomass
  resources: deriving estimates from Canada's forest inventory.* Information Report BC-X-370.
  Canadian Forest Service, Pacific Forestry Centre.
  <https://ostrnrcan-dostrncan.canada.ca/handle/1845/232452>
* Pilli, R., Blujdea, V.N.B. (2017). *Volume and increment data derived by the CBM output*
  [technical note]. European Commission, Joint Research Centre.
  <https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/CBM/VOLUME%20INCREMENT%20data%20derived%20by%20the%20CBM%20Output.pdf>
* Roxburgh, S.H., Paul, K.I. (2025). Comprehensive propagation of errors for the prediction of
  woody biomass. *Methods in Ecology and Evolution* 16: 197–214.
  <https://doi.org/10.1111/2041-210X.14471>
* Shaw, C.H., Hilger, A.B., Metsaranta, J., Kurz, W.A., Russo, G., Eichel, F., Stinson, G.,
  Smyth, C., Filiatrault, M. (2014). Evaluation of simulated estimates of forest ecosystem carbon
  stocks using ground plot data from Canada's National Forest Inventory. *Ecological Modelling*
  272: 323–347. <https://doi.org/10.1016/j.ecolmodel.2013.10.005>
* Ung, C.-H., Bernier, P.Y., Guo, X.J., Lambert, M.-C. (2009). A simple growth and yield model for
  assessing changes in standing volume across Canada's forests. *The Forestry Chronicle* 85(1):
  57–64. <https://doi.org/10.5558/tfc85057-1>
* Ung, C.-H., Guo, X.J., Fortin, M. (2013). Canadian national taper models. *The Forestry
  Chronicle* 89(2): 211–224. <https://doi.org/10.5558/tfc2013-040>

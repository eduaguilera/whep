# Accessibility and conversion parameters for grazable grass availability.

Build the validated parameter list passed to
[`build_grass_availability_lpjml()`](https://eduaguilera.github.io/whep/reference/build_grass_availability_lpjml.md)
to convert whole-plant LPJmL grassland net primary production
(`pft_npp`, g C m-2 yr-1) into a grazable aboveground dry-matter forage
supply ceiling (t DM ha-1 yr-1).

## Usage

``` r
grass_access_shares(aboveground = 0.46, grazable = 1, w_c_dm = 0.45)
```

## Arguments

- aboveground:

  Fraction of total whole-plant grass NPP that is above ground, strictly
  in `(0, 1]`. Default `0.46` (assumed, unverified global constant; see
  Details).

- grazable:

  Fraction of aboveground forage counted as grazable supply, in
  `[0, 1]`. Default `1` (assumed, unverified gross aboveground ceiling;
  set below `1` to impose a sustainable-offtake share).

- w_c_dm:

  Carbon-to-dry-matter mass fraction, strictly in `(0, 1]`. Default
  `0.45` (assumed, unverified midpoint; see Details).

## Value

A named list with numeric scalars `aboveground`, `grazable`, and
`w_c_dm`.

## Details

The conversion in `.lpjml_grass_to_dm()` computes
`grass_npp_gc_m2 * aboveground * grazable * 0.01 / w_c_dm`. Direct
inspection of LPJmL 6.1.1 (`src/landuse/daily_grassland.c` and
`src/grass/npp_grass.c`) confirms that `pft_npp` is whole-plant net
primary production (`assim - mresp - gresp`), later partitioned between
aboveground leaf (`src/grass/agb_grass.c`) and belowground root pools
(`src/grass/allocation_grass.c`).

All three defaults remain **assumed, unverified** global constants
retained for continuity while a domain decision on eduaguilera/whep#1636
is open:

- `aboveground = 0.46`: assumed, unverified single global constant
  introduced without a citation in commit `43b10c37`. It matches the
  global mean aboveground NPP fraction implied by Sun et al. (2021;
  `f_BNPP = 0.54 +/- 0.02`, 1,467 field measurements; global totals
  `6.84 / 15.46 = 0.442`), but field syntheses span `0.14` to `0.60`
  across biomes (Hui and Jackson 2006; Fetzel et al. 2017 apply `0.60`).
  Inside LPJmL 6.1.1 (`par/pft.cjson`, `src/grass/allocation_grass.c`),
  target standing leaf-to-root ratios yield aboveground biomass shares
  of `0.23` to `0.38` (Tropical C4 and Polar C3 grass) and `0.29` to
  `0.44` (Temperate C3 grass). Because LPJmL root turnover (`2.0 yr-1`)
  exceeds leaf turnover (`1.0` to `1.2 yr-1`), ungrazed steady-state
  aboveground NPP flux shares are `0.13` to `0.32`, rising under grazing
  because defoliation kills half the proportional root fraction
  (`rootreduction = 0.5` in `par/lpjparam.cjson`). Note that IPCC (2006,
  Vol. 4 Ch. 6 Table 6.1) and Mokany et al. (2006) report
  standing-biomass root-to-shoot stock ratios (`1.6`, `2.8`, `4.0`), not
  NPP flux ratios.

- `grazable = 1`: assumed, unverified upper-bound modeling convention
  representing the gross aboveground forage supply ceiling (100 percent
  of estimated ANPP), with no deduction for unpalatable species,
  trampling, senescence, terrain inaccessibility, or residual cover.
  Rangeland syntheses place sustainable utilization well below `1`:
  Holechek et al. (1999) report `0.30` to `0.35` (conservative), `0.40`
  to `0.45` (moderate), and `>= 0.50` (heavy) on semiarid rangelands,
  and Fetzel et al. (2017) estimate global realized consumption around
  `0.15` of ANPP (range `0.06` to `0.30`). Note that
  `.potential_npp_lpjml()` in `R/crop_npp.R` calls
  `grass_access_shares()` expecting `grazable = 1` for gross aboveground
  NPP.

- `w_c_dm = 0.45`: assumed, unverified round biogeochemical midpoint for
  forage carbon mass fraction (kg C per kg DM). LPJmL 6.1.1's grazing
  module (`src/landuse/harvest_stand.c`, Heinke et al. 2023 Eq. 23) uses
  `0.424` (SD `0.01`), IPCC (2006, Vol. 4 Ch. 6 Sec. 6.3.1.2) uses
  `0.47` for herbaceous grassland biomass, LPJmL4 leaf dry matter uses
  `0.4763` (Schaphoff et al. 2018), and Fetzel et al. (2017) use `0.50`.

This constant-share conversion of whole-plant LPJmL NPP is a forage
supply proxy. It does not reproduce the grazing-intensity-optimized
maximum biomass yield method of Heinke et al. (2020).

## References

Fetzel, T., Havlik, P., Herrero, M., Kaplan, J. O., Kastner, T.,
Kroisleitner, C., Rolinski, S., Searchinger, T., Van Bodegom, P. M.,
Wirsenius, S., and Erb, K.-H. (2017). Quantification of uncertainties in
global grazing systems assessment. *Global Biogeochemical Cycles*, 31,
1089-1102.
[doi:10.1002/2016GB005601](https://doi.org/10.1002/2016GB005601)

Heinke, J., Lannerstad, M., Gerten, D., Havlik, P., Herrero, M.,
Notenbaert, A. M. O., Hoff, H., and Mueller, C. (2020). Water use in
global livestock production: opportunities and constraints for
increasing water productivity. *Water Resources Research*, 56(12),
e2019WR026995.
[doi:10.1029/2019WR026995](https://doi.org/10.1029/2019WR026995)

Heinke, J., Rolinski, S., and Mueller, C. (2023). Modelling the role of
livestock grazing in C and N cycling in grasslands with
LPJmL5.0-grazing. *Geoscientific Model Development*, 16, 2455-2475.
[doi:10.5194/gmd-16-2455-2023](https://doi.org/10.5194/gmd-16-2455-2023)

Holechek, J. L., Gomez, H., Molinar, F., and Galt, D. (1999). Grazing
studies: what we've learned. *Rangelands*, 21(2), 12-16.

Hui, D., and Jackson, R. B. (2006). Geographical and interannual
variability in biomass partitioning in grassland ecosystems: a synthesis
of field data. *New Phytologist*, 169(1), 85-93.
[doi:10.1111/j.1469-8137.2005.01569.x](https://doi.org/10.1111/j.1469-8137.2005.01569.x)

IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas
Inventories*, Volume 4: Agriculture, Forestry and Other Land Use,
Chapter 6: Grassland (Table 6.1 and Section 6.3.1.2). IGES, Japan.

Mokany, K., Raison, R. J., and Prokushkin, A. S. (2006). Critical
analysis of root:shoot ratios in terrestrial biomes. *Global Change
Biology*, 12(1), 84-96.
[doi:10.1111/j.1365-2486.2005.001043.x](https://doi.org/10.1111/j.1365-2486.2005.001043.x)

Rolinski, S., Mueller, C., Heinke, J., Weindl, I., Biewald, A.,
Bodirsky, B. L., Bondeau, A., Boons-Prins, E. R., Bouwman, A. F.,
Leffelaar, P. A., te Roller, J. A., Schaphoff, S., and Thonicke, K.
(2018). Modeling vegetation and carbon dynamics of managed grasslands at
the global scale with LPJmL 3.6. *Geoscientific Model Development*, 11,
429-451.
[doi:10.5194/gmd-11-429-2018](https://doi.org/10.5194/gmd-11-429-2018)

Schaphoff, S., von Bloh, W., Rammig, A., Thonicke, K., Biemans, H.,
Forkel, M., Gerten, D., Heinke, J., Jaegermeyr, J., Knauer, J.,
Langerwisch, F., Lucht, W., Mueller, C., Rolinski, S., and Waha, K.
(2018). LPJmL4: a dynamic global vegetation model with managed land,
Part 1: model description. *Geoscientific Model Development*, 11,
1343-1375.
[doi:10.5194/gmd-11-1343-2018](https://doi.org/10.5194/gmd-11-1343-2018)

Sun, Y., Feng, Y., Wang, Y., Zhao, X., Yang, Y., Tang, Z., Wang, S., Su,
H., Zhu, J., Chang, J., and Fang, J. (2021). Field-based estimation of
net primary productivity and its above- and belowground partitioning in
global grasslands. *Journal of Geophysical Research: Biogeosciences*,
126, e2021JG006472.
[doi:10.1029/2021JG006472](https://doi.org/10.1029/2021JG006472)

## Examples

``` r
grass_access_shares(grazable = 0.6)
#> $aboveground
#> [1] 0.46
#> 
#> $grazable
#> [1] 0.6
#> 
#> $w_c_dm
#> [1] 0.45
#> 
```

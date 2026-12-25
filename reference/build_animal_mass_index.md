# Build a time-varying animal-mass index from carcass-weight series

Derives a dimensionless `(polity_code, species, year)` live-weight index
from slaughtered-animal carcass-weight series (such as FAOSTAT QCL
Yield/Carcass Weight or meat production divided by slaughtered heads)
anchored to a reference window `ref_years`. Under a constant species
dressing percentage, the carcass-weight ratio `CW_t / CW_ref` equals the
live-weight ratio `LW_t / LW_ref` and is invariant to any multiplicative
rescaling of carcass weights.

## Usage

``` r
build_animal_mass_index(
  slaughter_data,
  ref_years = 2015:2019,
  min_obs = 3L,
  bounds = c(0.3, 2),
  smooth_window = 3L,
  anchor_fallback = c("none", "region_median")
)
```

## Arguments

- slaughter_data:

  A data frame with `year`, a territorial key (`polity_code`,
  `reporting_polity_code`, or `area_code` resolved year-aware onto
  `polity_code`), a species key (`species`, `item_cbs_code`, or FAOSTAT
  meat `item_prod_code`), and either `carcass_weight_kg` or both
  `meat_production_t` and `slaughtered_heads`. An optional `region`
  column overrides region lookup when
  `anchor_fallback = "region_median"`.

- ref_years:

  Integer or numeric vector of calendar years defining the reference
  window where `mean(mass_index) == 1.0`. Default `2015:2019`.

- min_obs:

  Positive integer giving the minimum valid observations inside
  `ref_years` required to form a polity-level anchor. Default `3L`.

- bounds:

  Length-2 numeric vector `c(lower, upper)` clamping extreme index
  values, with `0 < lower <= 1 <= upper`. Default `c(0.3, 2.0)`.

- smooth_window:

  Single odd positive integer width for centered rolling median
  smoothing within contiguous calendar-year runs, or `NULL` / `1L` for
  no smoothing. Default `3L`.

- anchor_fallback:

  Strategy for `(polity_code, species)` series with fewer than `min_obs`
  observations in `ref_years`: `"none"` (default; leave unanchored with
  `anchor_scope = "missing_ref"`) or `"region_median"` (use the median
  `ref_carcass_weight_kg` across anchored polities in the same region
  and species).

## Value

An ungrouped tibble sorted by `polity_code`, `species`, and `year` with
columns `polity_code`, `species`, `year`, `carcass_weight_kg`,
`ref_carcass_weight_kg`, `mass_index`, `mass_index_clamped`,
`anchor_scope`, and `method_animal_mass` (`"carcass_index"` where an
index was derived, `"constant_tam"` otherwise).

## Details

For each `(polity_code, species)` series:

1.  Raw `carcass_weight_kg` is read directly or derived as
    `meat_production_t * 1000 / slaughtered_heads`. Non-positive or
    non-finite inputs trigger a warning (`whep_warn_invalid_slaughter`)
    and become `NA_real_` so invalid slaughter counts never generate
    `Inf`, `NaN`, or negative weights. Observed `carcass_weight_kg`
    values are returned unmodified.

2.  Optional centered rolling median smoothing (`smooth_window`) runs
    within each contiguous run of valid calendar years
    (`diff(year) == 1L` and finite positive weight). Smoothing
    suppresses single-year reporting spikes without leaking across
    missing years or pre-1961 gaps and without imputing `NA` rows.

3.  Each series with at least `min_obs` valid observations in
    `ref_years` anchors on its own reference-window mean smoothed
    carcass weight (`anchor_scope = "polity"`), so unclamped series
    satisfy `mean(mass_index[year %in% ref_years]) == 1.0` to
    floating-point precision. Series with fewer than `min_obs` reference
    observations stay unanchored (`anchor_scope = "missing_ref"`,
    `mass_index = NA_real_`, `method_animal_mass = "constant_tam"`)
    unless `anchor_fallback = "region_median"` explicitly requests the
    regional median reference carcass weight across anchored polities of
    the same species (`anchor_scope = "region_median"`).

4.  Ratios outside `bounds` are clamped to `[bounds[1], bounds[2]]` and
    flagged with `mass_index_clamped = TRUE`.

Carcass weights describe slaughtered animals rather than the standing
herd, and shifts in age at slaughter confound carcass weight with mature
body mass. Dairy and breeding cohorts require separate treatment rather
than silently inheriting beef or market-swine carcass indices
(whep#1938). Time-varying dressing percentages are tracked separately
(whep#1937).

## Examples

``` r
slaughter <- tibble::tribble(
  ~polity_code,     ~species, ~year, ~carcass_weight_kg,
  "ESP-1800-2025",  "Cattle", 1961L, 180,
  "ESP-1800-2025",  "Cattle", 1962L, 185,
  "ESP-1800-2025",  "Cattle", 2015L, 260,
  "ESP-1800-2025",  "Cattle", 2016L, 265,
  "ESP-1800-2025",  "Cattle", 2017L, 270,
  "ESP-1800-2025",  "Cattle", 2018L, 275,
  "ESP-1800-2025",  "Cattle", 2019L, 280
)
build_animal_mass_index(slaughter)
#> # A tibble: 7 × 9
#>   polity_code   species  year carcass_weight_kg ref_carcass_weight_kg mass_index
#>   <chr>         <chr>   <int>             <dbl>                 <dbl>      <dbl>
#> 1 ESP-1800-2025 Cattle   1961               180                   270      0.676
#> 2 ESP-1800-2025 Cattle   1962               185                   270      0.676
#> 3 ESP-1800-2025 Cattle   2015               260                   270      0.972
#> 4 ESP-1800-2025 Cattle   2016               265                   270      0.981
#> 5 ESP-1800-2025 Cattle   2017               270                   270      1    
#> 6 ESP-1800-2025 Cattle   2018               275                   270      1.02 
#> 7 ESP-1800-2025 Cattle   2019               280                   270      1.03 
#> # ℹ 3 more variables: mass_index_clamped <lgl>, anchor_scope <chr>,
#> #   method_animal_mass <chr>
```

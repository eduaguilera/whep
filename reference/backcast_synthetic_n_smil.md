# Backcast pre-1961 national synthetic nitrogen using Smil (2001)

Extends national agricultural synthetic-nitrogen use (tonnes N) before
the 1961 start of FAOSTAT `faostat-fertilizer-nutrients` by scaling the
linearly interpolated Smil (2001) global Haber-Bosch series
([smil_2001_synthetic_n_global](https://eduaguilera.github.io/whep/reference/smil_2001_synthetic_n_global.md),
spanning 1913-2000) by each polity's mean share over `anchor_years`
(default `1961:1965`). Years before the first Smil anchor (1913, first
commercial Haber-Bosch synthesis at BASF Oppau) receive zero synthetic
nitrogen (`"zero_pre_haber_bosch"`), years from 1913 through
`min(anchor_years) - 1` receive the Smil backcast
(`"smil_2001_backcast"`), and years at or after `min(anchor_years)` keep
the observed FAOSTAT values unchanged (`"faostat"`).

Two share divisors are selectable via `share_divisor` (whep#1303):

- `"smil_window"` (default): divides each polity's `anchor_years` mean
  FAOSTAT N by the mean of `smil_global` linearly interpolated across
  its full anchor span (`1913:2000`), so the 1960 anchor (10,500 kt N)
  enters the `1961:1965` interpolation (mean 15.6 Mt N, not the 1965
  anchor of 19.0 Mt N). This matches
  [`build_regime_yield_ratio()`](https://eduaguilera.github.io/whep/reference/build_regime_yield_ratio.md)
  and `prepare_nitrogen_inputs()` (whep#1303, \#1361). Whenever the
  anchor polities' `anchor_years` means sum to the Smil `anchor_years`
  mean, each backcast year sums identically to the Smil global series;
  on full FAOSTAT agricultural use (~95% of Smil total industrial
  synthesis) it preserves that agricultural share.

- `"faostat_window"`: divides each polity's `anchor_years` mean by the
  sum of all anchor polities' means so polity shares sum to exactly `1`
  and `sum(synthetic_n_t)` equals the interpolated Smil global total in
  every backcast year regardless of industrial-use differences.

## Usage

``` r
backcast_synthetic_n_smil(
  faostat_synth = NULL,
  years = NULL,
  smil_global = NULL,
  anchor_years = 1961L:1965L,
  share_divisor = c("smil_window", "faostat_window"),
  example = FALSE
)
```

## Source

Smil, V. (2001) *Enriching the Earth: Fritz Haber, Carl Bosch, and the
Transformation of World Food Production*, MIT Press, Tables 5.2 and 5.3.
FAOSTAT Fertilizers by Nutrient (`faostat-fertilizer-nutrients`).

## Arguments

- faostat_synth:

  Optional FAOSTAT synthetic-nitrogen table: either the raw
  `faostat-fertilizer-nutrients` pin (`Year`, `Area Code`, `Element`,
  `Item`, `Value`), a native `polity_code`-keyed tibble (`year`,
  `polity_code`, `synthetic_n_t` or `Value`), or a legacy
  `area_code`-keyed tibble (`year`, `area_code`, `synthetic_n_t`). When
  `NULL` (default), reads
  `whep_read_file("faostat-fertilizer-nutrients")`.

- years:

  Optional integer vector of calendar years to return. When `NULL`
  (default), returns the full `1913:1960` Smil backcast plus every
  observed year at or after `min(anchor_years)` present in
  `faostat_synth`.

- smil_global:

  Optional global synthetic-N anchor table carrying `year` and
  `global_kt_n` (kilotonnes N) or `global_t` (tonnes N). Defaults to
  [smil_2001_synthetic_n_global](https://eduaguilera.github.io/whep/reference/smil_2001_synthetic_n_global.md).

- anchor_years:

  Integer vector of FAOSTAT years whose per-polity mean sets each
  polity's share. Defaults to `1961L:1965L`.

- share_divisor:

  Denominator for each polity's `anchor_years` share: `"smil_window"`
  (default, interpolated Smil global mean over `anchor_years`,
  preserving whep#1303) or `"faostat_window"` (sum of polity means over
  `anchor_years`, enforcing exact Smil global closure).

- example:

  If `TRUE`, return a small self-contained fixture without reading pins.
  Defaults to `FALSE`.

## Value

A tibble sorted by `year` and `polity_code` with columns:

- `year`: integer calendar year.

- `polity_code`: WHEP polity identifier.

- `synthetic_n_t`: national synthetic nitrogen use in tonnes N.

- `method_synthetic_n`: provenance label (`"faostat"`,
  `"smil_2001_backcast"`, or `"zero_pre_haber_bosch"`).

Plus the reporting polity metadata columns below.

## Polity columns

Every area-keyed output carries the polity its `area_code` resolves to
in that row's year:

- `polity_area_code`: The numeric key rows are AGGREGATED on, for the
  matrix workflows. It is a bucket, not an identity: use
  `reporting_polity_code` to say which territory a row belongs to.

- `reporting_polity_code`: The polity itself, e.g. `ESP-1846-1914`. It
  is year-aware, so the same `area_code` resolves to different polities
  in different years, which is the point of the crosswalk.

- `reporting_polity_name`: Its name. It can differ from the area's own
  name where the area folds into an aggregate.

- `reporting_polity_has_geometry`: Whether the polity has a polygon in
  the WHEP polity database, for callers that need to map or intersect
  it. `FALSE` is a documented gap upstream, not an error.

Rows whose `area_code` resolves to no polity keep the columns with `NA`
rather than being dropped, so a gap is visible instead of silent.

Rows before the back-cast anchor year resolve to the polity live in that
anchor year rather than to the polity live in the row's own year,
because WHEP's pre-anchor series are back-cast onto the anchor-year
territory. See
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
for the reasoning. Where that polity is not live in the row's own year –
41.5% of the pre-1961 `(area, year)` cells –
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
says so as `mapping_status == "backcast_anchor"`, and
[`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md)
reports it as `gap_kind == "backcast_anchor"`. These columns do not say
so either way.

A row whose year no mapped period covers is resolved to the NEAREST
period of the same area instead, so `reporting_polity_code` can name a
polity that did not exist in that row's year – FAOSTAT bucket 206 "Sudan
(former)" keeps reporting after `SUD-1956-2011` ends, and its post-2011
rows carry that code. These columns do not say so:
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
reports such a row as `mapping_status == "out_of_span"`, and that column
is dropped here so that adding it does not change the schema of every
area-keyed output at once.
[`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md)
reports the stand-in rows of a built table, and
`options(whep.polity_mapping_status = "flag")` (or `"status"`) carries
the signal on the outputs themselves. Both are opt-in; the default is no
extra column.

## Examples

``` r
backcast_synthetic_n_smil(example = TRUE)
#> # A tibble: 6 × 7
#>    year polity_code   reporting_polity_code reporting_polity_name
#>   <int> <chr>         <chr>                 <chr>                
#> 1  1910 ESP-1800-2025 ESP-1800-2025         Spain                
#> 2  1950 ESP-1800-2025 ESP-1800-2025         Spain                
#> 3  1961 ESP-1800-2025 ESP-1800-2025         Spain                
#> 4  1910 FRA-1919-2025 FRA-1919-2025         France               
#> 5  1950 FRA-1919-2025 FRA-1919-2025         France               
#> 6  1961 FRA-1919-2025 FRA-1919-2025         France               
#> # ℹ 3 more variables: reporting_polity_has_geometry <lgl>, synthetic_n_t <dbl>,
#> #   method_synthetic_n <chr>
```

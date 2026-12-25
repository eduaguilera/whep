# Map irrigated-to-rainfed CFT ratios onto crop items

Resolves CFT-level irrigated-to-rainfed yield and nitrogen-rate ratios
onto `item_prod_code` rows from
[cft_mapping](https://eduaguilera.github.io/whep/reference/cft_mapping.md).
Two explicit mapping policies are supported (`whep#1917`):

- `"legacy"` (default): inner-joins `cft_mapping$cft_name` against
  `irrig_rf_ratios$cft_name`. Items whose granular `cft_name` is absent
  from `irrig_rf_ratios` are dropped, matching the pre-existing
  spatialization scripts bit-for-bit (54 of 159 crops matched and 105
  dropped under
  [cft_mapping](https://eduaguilera.github.io/whep/reference/cft_mapping.md)
  and
  [`default_irrig_rf_ratios()`](https://eduaguilera.github.io/whep/reference/default_irrig_rf_ratios.md)).

- `"cft_lpjml"`: validates `cft_lpjml` against the 13 canonical LPJmL
  CFT classes, resolves direct `cft_name` matches first, then
  `cft_lpjml` parent matches, and splits `cft_lpjml == "others"` via
  `luh2_type` (`"c3ann"`, `"c4ann"`, `"c3nfx"` to `"others_annual"`;
  `"c3per"` to `"others_perennial"`) when `irrig_rf_ratios` uses the
  annual/perennial split instead of a single `"others"` row. Aborts with
  class `whep_irrig_rf_unmapped_cft` if any item cannot be mapped.

## Usage

``` r
map_irrig_rf_ratios(
  cft_mapping = whep::cft_mapping,
  irrig_rf_ratios = default_irrig_rf_ratios(),
  method = c("legacy", "cft_lpjml")
)
```

## Arguments

- cft_mapping:

  Data frame mapping FAOSTAT `item_prod_code` to `cft_name` (and
  `cft_lpjml` plus `luh2_type` when `method = "cft_lpjml"`). Defaults to
  [cft_mapping](https://eduaguilera.github.io/whep/reference/cft_mapping.md).

- irrig_rf_ratios:

  Data frame with columns `cft_name`, `yield_ratio`, and `n_rate_ratio`.
  Defaults to
  [`default_irrig_rf_ratios()`](https://eduaguilera.github.io/whep/reference/default_irrig_rf_ratios.md).

- method:

  Character scalar selecting the mapping policy: `"legacy"` (default) or
  `"cft_lpjml"`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with columns `item_prod_code`, `cft_name`, `ratio_cft`, `yield_ratio`,
`n_rate_ratio`, and `method_irrig_rf_map`.

## Examples

``` r
legacy_ratios <- map_irrig_rf_ratios(method = "legacy")
nrow(legacy_ratios)
#> [1] 54

full_ratios <- map_irrig_rf_ratios(method = "cft_lpjml")
nrow(full_ratios)
#> [1] 159
```

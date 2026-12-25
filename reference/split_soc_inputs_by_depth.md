# Partition soil carbon inputs across depth horizons.

Split total soil carbon inputs across arbitrary user-specified soil
depth horizons (for example `"0-30 cm"`, `"30-100 cm"`, `"100-300 cm"`)
using explicit depth shares that sum to 1 within `tol`. Supports both a
single uniform depth profile applied to every row and
land-class-specific profiles keyed by `land_use_col`. Original columns
are preserved intact alongside the partitioned horizon inputs so exact
mass conservation (`sum(horizon_c_input) == input_col` per input row) is
directly verifiable.

All depth shares are explicit user-supplied sensitivity parameters; this
function imposes no hardcoded vertical routing default.

## Usage

``` r
split_soc_inputs_by_depth(
  c_input_tbl,
  depth_shares,
  input_col = "c_input_t_ha",
  land_use_col = "land_use",
  tol = 1e-12
)
```

## Source

Vertical soil-carbon distribution and layer routing motivation: Jobbagy,
E. G. & Jackson, R. B. (2000). The vertical distribution of soil organic
carbon and its relation to climate and vegetation. *Ecological
Applications*, 10(2), 423-436.
[doi:10.1890/1051-0761(2000)010\[0423:TVDOSO\]2.0.CO;2](https://doi.org/10.1890/1051-0761%282000%29010%5B0423%3ATVDOSO%5D2.0.CO%3B2)
; Schaphoff, S., von Bloh, W., Rammig, A., Thonicke, K., Biemans, H.,
Forkel, M., ... Waha, K. (2018). LPJmL4 - a dynamic global vegetation
model with managed land - Part 1: Model description. *Geoscientific
Model Development*, 11, 1343-1375.
[doi:10.5194/gmd-11-1343-2018](https://doi.org/10.5194/gmd-11-1343-2018)
, Sect. 2.5 and Eqs. 98-100.

## Arguments

- c_input_tbl:

  A data frame or tibble containing soil carbon inputs (for example
  output from
  [`build_carbon_inputs`](https://eduaguilera.github.io/whep/reference/build_carbon_inputs.md)
  or
  [`build_carbon_balance`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)).

- depth_shares:

  Explicit horizon weights summing to 1 within `tol`: either a named
  numeric vector of non-negative shares in `[0, 1]` applied uniformly to
  all rows (for example
  `c("0-30 cm" = 0.42, "30-100 cm" = 0.33, "100-300 cm" = 0.25)`), or a
  named list of such named numeric vectors keyed by land-use class in
  `land_use_col` (for example `cropland`, `grassland`, `natural`). Every
  class present in `c_input_tbl` must appear in `names(depth_shares)`;
  unmatched classes abort loudly.

- input_col:

  Unquoted column name or single string naming the non-negative numeric
  carbon-input column in `c_input_tbl`. Defaults to `"c_input_t_ha"`
  (pass `c_input_mgc_ha_yr` for
  [`build_carbon_inputs`](https://eduaguilera.github.io/whep/reference/build_carbon_inputs.md)
  output or `c_input_mgc_ha` for
  [`build_carbon_balance`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
  output; Mg C per ha equals t C per ha).

- land_use_col:

  Unquoted column name or single string naming the land-use class column
  in `c_input_tbl`. Used only when `depth_shares` is a
  land-class-specific named list. Defaults to `"land_use"`.

- tol:

  Non-negative numeric tolerance for checking that each horizon share
  profile sums to 1. Defaults to `1e-12`.

## Value

A tibble expanding each row of `c_input_tbl` across its depth horizons,
preserving all input columns and adding:

- `depth_horizon`: character horizon label from `names(depth_shares)`.

- `depth_share`: numeric fraction in `[0, 1]` assigned to that horizon.

- `horizon_c_input`: numeric carbon input routed to that horizon
  (`input_col * depth_share`), in the same units as `input_col`.

- `method_depth_split`: provenance stamp, either
  `"uniform_depth_shares"` or `"class_depth_shares"`.

## Examples

``` r
inputs <- tibble::tribble(
  ~land_use,   ~c_input_t_ha,
  "cropland",  2.5,
  "grassland", 4.0,
  "natural",   7.3
)
shares <- c("0-30 cm" = 0.42, "30-100 cm" = 0.33, "100-300 cm" = 0.25)
split_soc_inputs_by_depth(inputs, depth_shares = shares)
#> # A tibble: 9 × 6
#>   land_use  c_input_t_ha depth_horizon depth_share horizon_c_input
#>   <chr>            <dbl> <chr>               <dbl>           <dbl>
#> 1 cropland           2.5 0-30 cm              0.42           1.05 
#> 2 cropland           2.5 30-100 cm            0.33           0.825
#> 3 cropland           2.5 100-300 cm           0.25           0.625
#> 4 grassland          4   0-30 cm              0.42           1.68 
#> 5 grassland          4   30-100 cm            0.33           1.32 
#> 6 grassland          4   100-300 cm           0.25           1    
#> 7 natural            7.3 0-30 cm              0.42           3.07 
#> 8 natural            7.3 30-100 cm            0.33           2.41 
#> 9 natural            7.3 100-300 cm           0.25           1.82 
#> # ℹ 1 more variable: method_depth_split <chr>
```

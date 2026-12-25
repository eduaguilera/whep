# Detect crop nitrogen inputs whose polity-year has zero land support.

Guard against silent zero-area crops in the spirit of
[`check_inputs_supplied()`](https://eduaguilera.github.io/whep/reference/check_inputs_supplied.md).
A stale local surface override or an incomplete crop allocation can
leave a crop with zero cropland hectares across an entire polity-year
while physical cropland totals still reconcile (whep#1539). Any such
crop carrying positive nitrogen in `n_inputs` receives `NA` per-hectare
rates and boundary exceedance downstream.

Sums crop nitrogen in `n_inputs` and cropland hectares in
`ag_land_support` per `(polity_code, item, year)`, excluding grassland
items (`3000`, `3002`, `3003`, or `land_use == "grassland"`) and
non-item (`NA`) rows. Every crop key carrying more than `tol` tonnes of
nitrogen while holding `<= 0` hectares (either absent or zero) across
its entire polity-year triggers a warning (or abort when
`action = "abort"`) with class `whep_crop_area_zero_with_n` naming the
affected crop codes, polity count, and total Tg N.

## Usage

``` r
check_crop_area_coverage(
  n_inputs,
  ag_land_support,
  tol = 0,
  action = c("warn", "abort")
)
```

## Arguments

- n_inputs:

  Tibble of nitrogen inputs carrying a territorial key (`polity_code`,
  `reporting_polity_code`, or legacy `area_code`), `year`, an item key
  (`item_cbs_code` or `item_prod_code`), and nitrogen mass in tonnes
  (`n_input_t`, or `n_t`).

- ag_land_support:

  Agricultural land-support tibble from
  [`build_ag_land_support()`](https://eduaguilera.github.io/whep/reference/build_ag_land_support.md)
  carrying a territorial key, `year`, an item key (`item_cbs_code` or
  `item_prod_code`), and `area_ha` (optionally `land_use`).

- tol:

  Non-negative numeric threshold in tonnes N. Only polity-crop-year
  totals strictly greater than `tol` are checked. Defaults to `0`.

- action:

  `"warn"` (default) to emit a `whep_crop_area_zero_with_n` warning and
  return the diagnostic tibble, or `"abort"` to raise an error of the
  same class.

## Value

Invisibly, a tidy diagnostic tibble of uncovered crop keys with columns
`polity_code`, `item_cbs_code` (or `item_prod_code`), `year`,
`n_input_t`, `n_input_tg`, and `area_ha`. Zero rows when every crop with
positive nitrogen has positive cropland support.

## Examples

``` r
n_in <- tibble::tribble(
  ~polity_code,    ~item_cbs_code, ~year, ~n_input_t,
  "AUS-1901-2025", 2511L,          2010L, 100,
  "AUS-1901-2025", 2513L,          2010L, 25
)
land <- tibble::tribble(
  ~polity_code,    ~item_cbs_code, ~year, ~land_use,  ~area_ha,
  "AUS-1901-2025", 2511L,          2010L, "cropland", 750,
  "AUS-1901-2025", 2513L,          2010L, "cropland", 250
)
check_crop_area_coverage(n_in, land)
```

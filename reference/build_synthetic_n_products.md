# Build a reconciled product-level synthetic nitrogen fertiliser table.

Converts product-level synthetic fertiliser statistics (FAOSTAT
*Fertilizers by Product*, domain RFB) into tonnes of elemental nitrogen
(`t N`) per polity, year, and fertiliser product, reconciled exactly to
national synthetic-N totals (`total_n`) so existing
[`build_n_inputs()`](https://eduaguilera.github.io/whep/reference/build_n_inputs.md)
totals remain unchanged. Each output row carries `manner_product` in the
synthetic vocabulary of
[`calculate_manner_nh3()`](https://eduaguilera.github.io/whep/reference/calculate_manner_nh3.md)
(`"Urea"`, `"AN"`, `"CAN"`, `"AS"`).

## Usage

``` r
build_synthetic_n_products(
  product_data,
  total_n,
  crosswalk = NULL,
  spike_k = 1.5,
  allow_intermediate_balance = FALSE
)
```

## Arguments

- product_data:

  Data frame of product-level fertiliser records in raw FAOSTAT RFB
  column layout (`Area Code`, optional `Area Code (M49)`, `Item Code`,
  `Element`, `Year`, optional `Unit`, `Value`) or tidy snake_case
  columns (`polity_code` or `area_code`, optional `area_code_m49`,
  `product_code` or `item_code`, `element`, `year`, optional `unit`,
  `value`). Quantity elements `"Agricultural Use"`, `"Production"`,
  `"Import quantity"`, and `"Export quantity"` (or their snake_case
  equivalents) are recognised; monetary value elements
  (`"Import value"`, `"Export value"`) are ignored.

- total_n:

  Data frame of national synthetic-N totals in tonnes N per polity and
  year, either tidy (`polity_code` or `area_code`, `year`, and
  `total_n_t`, `synthetic_n_t`, `n_t`, `n_input_t`, `value`, or `Value`)
  or raw FAOSTAT RFN layout (`Area Code`, `Element`, `Item`, `Year`,
  `Value`).

- crosswalk:

  Optional data frame overriding
  `whep_coef_table("fertiliser_product_n_content")`. Must contain
  columns `product_code`, `product_name`, `manner_product`,
  `n_content_fraction`, and `is_intermediate_feedstock`.

- spike_k:

  Positive numeric multiplier for the dual-criterion spike filter.
  Defaults to `1.5`.

- allow_intermediate_balance:

  Logical flag. When `FALSE` (default), apparent consumption
  (`production + imports - exports`) is never derived for products with
  `is_intermediate_feedstock = TRUE`. Set `TRUE` only for sensitivity
  checks.

## Value

A tibble keyed by `polity_code`, `year`, and `product_code` with columns
`polity_code`, `year`, `product_code`, `product_name`, `manner_product`,
`n_t`, `product_share`, `n_unscaled_t`, `n_original_t`, `scale_factor`,
`use_source`, `spike_flagged`, and `reconciliation_status`. Carries an
`audit_log` attribute (`attr(out, "audit_log")`), a tibble logging every
filtered, flagged, derived, scaled, or residual record with its original
value and unit.

## Details

Four safeguards run in sequence before output:

1.  **Aggregates guard.** FAOSTAT regional, global, and
    intra-trade-excluded aggregate codes (`area_code >= 5000`, rollups
    `351` and `420`, FABIO/RoW buckets `901:906` and `999`, non-integer
    `area_code`, and any `Area Code (M49)` carrying a decimal such as
    `'540.03` for Melanesia excluding intra-trade, which truncates to
    New Caledonia `540`) are dropped and logged *before* polity
    resolution via
    [`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md).

2.  **Intermediates guard.** Products marked
    `is_intermediate_feedstock = TRUE` in the crosswalk (anhydrous
    ammonia, FAOSTAT item `4007`) are kept only when `Agricultural Use`
    is directly reported. By default
    (`allow_intermediate_balance = FALSE`), apparent consumption
    (`production + imports - exports`) is never derived for intermediate
    feedstocks, preventing industrial transformation into urea or
    compound fertilisers (for example ~1.1 Mt N in Trinidad and Tobago)
    from being booked as soil application. Finished nitrogen fertilisers
    (`is_intermediate_feedstock = FALSE`) fall back to
    `max(0, production + imports - exports)` only when
    `Agricultural Use` is absent and supply elements exist.

3.  **Dual-criterion spike filter.** A directly reported
    `Agricultural Use` value is flagged as a data error only when it
    exceeds *both* `spike_k * (production + imports)` (when at least one
    of production or imports is reported for that polity, product, and
    year) *and* `spike_k * median(other_years)` across the other
    reported `Agricultural Use` years of the same polity and product
    (default `spike_k = 1.5`). Flagged values are logged with their
    original tonnage and replaced by the median of the remaining
    unflagged reported years of that polity and product. Requiring both
    criteria catches extreme single- year reporting errors (such as
    Panama's 2020 urea `14,729,439 t` against `25,815 t` in 2021 and
    `36,975 t` of imports) while preserving stable series in countries
    that report little or no domestic production.

4.  **Mass-conserving reconciliation.** Product tonnes are multiplied by
    `n_content_fraction` from `crosswalk` (default
    `whep_coef_table("fertiliser_product_n_content")`, sourced verbatim
    from FAO 2025, *FAOSTAT Domain Fertilizers by Nutrient:
    Methodological note, release July 2025*, p. 4). Within each
    `(polity_code, year)` in `total_n`, valid product N rows are scaled
    proportionally by `scale_factor = total_n_t / sum(n_unscaled_t)` so
    product shares stay unchanged and `sum(n_t) == total_n_t` within
    `1e-9`. When `total_n_t > 0` has no valid product detail, the full
    `total_n_t` is booked as a single `"other_synthetic"` row mapped to
    `manner_product = "AN"` (the `"AN and other N"` default of
    Misselbrook et al. 2004, p. 367).

Every dropped aggregate, unmapped area, unknown product, skipped
intermediate balance, derived apparent balance, flagged spike, scaled
row, dropped out-of-scope product-year, and `"other_synthetic"` residual
is recorded in the tibble attached as `attr(result, "audit_log")`.

## Examples

``` r
product_data <- tibble::tribble(
  ~polity_code,    ~year, ~product_code, ~element,           ~value,
  "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 100000,
  "ESP-1800-2025", 2020L, 4003L,         "Agricultural Use",  50000
)
total_n <- tibble::tribble(
  ~polity_code,    ~year, ~total_n_t,
  "ESP-1800-2025", 2020L,      70000
)
build_synthetic_n_products(product_data, total_n)
#> # A tibble: 2 × 13
#>   polity_code    year product_code product_name          manner_product    n_t
#>   <chr>         <int>        <int> <chr>                 <chr>           <dbl>
#> 1 ESP-1800-2025  2020         4001 Urea                  Urea           51315.
#> 2 ESP-1800-2025  2020         4003 Ammonium nitrate (AN) AN             18685.
#> # ℹ 7 more variables: product_share <dbl>, n_unscaled_t <dbl>,
#> #   n_original_t <dbl>, scale_factor <dbl>, use_source <chr>,
#> #   spike_flagged <lgl>, reconciliation_status <chr>
```

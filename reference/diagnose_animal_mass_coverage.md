# Diagnose typical animal mass coverage and borrowing on a livestock herd table

Pure offline Policy-18 diagnostic (`eduaguilera/whep#1935`) that joins
any livestock herd table against
[`animal_mass_table()`](https://eduaguilera.github.io/whep/reference/animal_mass_table.md)
and flags every missing typical animal mass (`Geese`, `Rodents, other`,
`Animals live nes`, `Bees`, `Game`, and North America/Oceania `Buffalo`)
and every borrowed mass (`"Camelids, other"` taking `"Camels"` at `217`
kg versus the primary-sourced IPCC (2019) Table 10.10
`"Llamas and Alpacas"` liveweight of `65` kg).

Computes live-weight biomass under the requested `camelid_policy`
alongside the primary-sourced baseline (`sourced_tam_kg`), reporting the
exact per-row and aggregate biomass inflation
(`borrow_biomass_delta_kg`, `borrow_biomass_delta_kt`,
`borrow_mass_ratio`) and uncovered head shares. Restricted-board
provenance (`whep_restricted_tbl`) is preserved on every returned tibble
via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md).

## Usage

``` r
diagnose_animal_mass_coverage(
  herds,
  camelid_policy = c("legacy_camel_borrow", "sourced_llama_alpaca", "missing"),
  warn_on_issues = TRUE
)
```

## Arguments

- herds:

  Data frame or tibble of livestock head counts. Must supply:

  - a count column: either `heads` (single animals) or `value` plus
    `unit` (`"An"`, `"Head"`, `"1000 An"`, `"1000 Head"`, or `"No"`);

  - an item key: `item_cbs_code` (preferred unique integer key from
    [animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)`$item_cbs_code`),
    `item_code` + `item_cbs`, unambiguous `item_code`, or `item_cbs` /
    `species`;

  - a region or territory key: `ipcc_region`, `region`, `polity_code`,
    `reporting_polity_code`, `iso3`, or `area_code` (with optional
    `year`).

- camelid_policy:

  Character scalar passed to
  [`animal_mass_table()`](https://eduaguilera.github.io/whep/reference/animal_mass_table.md):
  `"legacy_camel_borrow"` (default), `"sourced_llama_alpaca"`, or
  `"missing"`.

- warn_on_issues:

  Logical scalar. If `TRUE` (default), emits typed warnings
  (`whep_warning_tam_borrowed` and `whep_warning_tam_missing`) when
  positive-head rows carry borrowed or missing masses. Set to `FALSE`
  for silent inspection.

## Value

A named list of three tibbles (each preserving restricted access via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md)):

- `by_row`:

  Row-level diagnostic with `ipcc_region`, `item_cbs_code`, `item_cbs`,
  `heads`, `tam_kg`, `tam_status`, `borrowed_from`, `method_tam`,
  `biomass_kg`, `sourced_tam_kg`, `sourced_biomass_kg`,
  `borrow_biomass_delta_kg`, `borrow_mass_ratio`, `is_missing_tam`,
  `is_borrowed_tam`, `source`, `source_table`, `page`, and `table_row`
  (plus `polity_code` and `year` when present in `herds`).

- `by_item`:

  Aggregated counts, head shares, and live-weight biomass (kt) per item
  and `tam_status` (grouped by `year` when present).

- `summary`:

  Overall (or per-year) head counts, coverage shares, live-weight
  biomass totals (kt), borrow inflation (kt), and lists of flagged
  items.

## Examples

``` r
herds <- tibble::tribble(
  ~polity_code,    ~year, ~item_cbs_code, ~heads,
  "PER-1942-2025", 2020L, 1157L,          5535972,
  "PER-1942-2025", 2020L, 1150L,          18512000,
  "CHN-1950-2025", 2020L, 1072L,          324000000,
  "CHN-1950-2025", 2020L, 1140L,          109000000
)
diag <- diagnose_animal_mass_coverage(herds, warn_on_issues = FALSE)
diag$summary
#> # A tibble: 1 × 19
#>    year camelid_policy     n_rows n_missing_rows n_borrowed_rows n_unmapped_rows
#>   <int> <chr>               <int>          <int>           <int>           <int>
#> 1  2020 legacy_camel_borr…      4              2               1               0
#> # ℹ 13 more variables: total_heads <dbl>, sourced_heads <dbl>,
#> #   borrowed_heads <dbl>, missing_heads <dbl>, unmapped_heads <dbl>,
#> #   share_sourced_heads <dbl>, share_borrowed_heads <dbl>,
#> #   share_missing_heads <dbl>, biomass_kt <dbl>, sourced_biomass_kt <dbl>,
#> #   borrow_biomass_delta_kt <dbl>, missing_items <chr>, borrowed_items <chr>
diag$by_item
#> # A tibble: 4 × 12
#>    year item_cbs_code item_cbs          tam_status borrowed_from n_rows    heads
#>   <int>         <int> <chr>             <chr>      <chr>          <int>    <dbl>
#> 1  2020          1072 Geese             missing    NA                 1   3.24e8
#> 2  2020          1140 Rabbits and hares sourced    NA                 1   1.09e8
#> 3  2020          1150 Rodents, other    missing    NA                 1   1.85e7
#> 4  2020          1157 Camelids, other   borrowed   Camels             1   5.54e6
#> # ℹ 5 more variables: share_of_total_heads <dbl>, biomass_kt <dbl>,
#> #   sourced_biomass_kt <dbl>, borrow_biomass_delta_kt <dbl>,
#> #   borrow_mass_ratio <dbl>
```

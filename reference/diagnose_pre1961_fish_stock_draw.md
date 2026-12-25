# Diagnose pre-1961 unbacked fish supply and candidate CBS treatments

Quantifies pre-1961 fish and aquatic-product (CBS items `2761` through
`2782`) supply that has back-cast uses (`food`, `feed`, `other_uses`)
but no backing production or trade (`whep#1543`), optionally paired with
CBS-mapped FAO FishStat live-weight production from
[`map_fishstat_to_cbs()`](https://eduaguilera.github.io/whep/reference/map_fishstat_to_cbs.md).

Handles both WHEP commodity balance accounting contracts without
mutating any published balance-sheet value (Policy 18):

- `method_cbs_account = "source"` (current default): unbacked pre-1961
  fish supply carries `stock_variation = NA`
  (`source = "unobserved_stock"`) and sits in negative
  `balance_discrepancy`.

- `method_cbs_account = "balance_residual"` (legacy): unbacked pre-1961
  fish supply sits directly in negative `stock_variation` (or positive
  `stock_withdrawal` in wide format).

Compares three Policy-18 candidate treatments with exact row-level and
global mass-conservation checks:

- `"legacy_stock_draw"` (default): reproduces the supplied CBS balance
  unchanged, leaving all unbacked pre-1961 fish use in the closing stock
  or discrepancy term.

- `"fishstat_production_fill"`: fills missing pre-anchor fish production
  on CBS keys from `fishstat_cbs` (linking pre-1961 historical polities
  via
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)
  succession and active
  [polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md)
  edges when enabled) and decomposes the remaining balance into local
  stock draw closed, remaining unbacked deficit (net imports, processed
  fish oils `2781`/`2782`, and proxy over-backcast uses), implied
  net-export surplus, off-CBS adopted FishStat tonnage, and unresolved
  FishStat tonnage.

- `"zero_stock_balance"`: fills missing pre-anchor production to match
  unbacked domestic supply (`stock_variation = 0` or
  `balance_discrepancy = 0`), quantifying the implied closed-economy
  production lift needed to eliminate the accounting plug without trade.

## Usage

``` r
diagnose_pre1961_fish_stock_draw(
  cbs,
  fishstat_cbs = NULL,
  years = NULL,
  treatment = c("legacy_stock_draw", "fishstat_production_fill", "zero_stock_balance"),
  options = list()
)
```

## Arguments

- cbs:

  Data frame or tibble in either long CBS format (columns `year`,
  `item_cbs_code`, `element`, `value`, plus `polity_code`,
  `reporting_polity_code`, or `area_code`, and optional `source`,
  `unit`, `method_cbs_account`) or wide CBS format (columns `year`,
  `item_cbs_code`, `domestic_supply`, plus a territorial key and
  optional `production`, `import`, `export`, `stock_variation`,
  `stock_addition`, `stock_withdrawal`, `balance_discrepancy`,
  `residuals`, `food`, `feed`, `other_uses`, `processing`,
  `processing_primary`, `seed`, `unit`).

- fishstat_cbs:

  Optional data frame or tibble of CBS-mapped FishStat live-weight
  production (from
  [`map_fishstat_to_cbs()`](https://eduaguilera.github.io/whep/reference/map_fishstat_to_cbs.md))
  carrying `year`, `polity_code`, `item_cbs_code`, and `value` (or
  `production`), plus optional `coverage_status` and `mapping_status`.
  Required when `treatment` is `"fishstat_production_fill"`. Default
  `NULL`.

- years:

  Optional integer vector of calendar years to diagnose. When `NULL`
  (default), selects all pre-anchor years (`year < anchor_year`) present
  in `cbs` fish rows. Post-anchor rows (`year >= anchor_year`), when
  included in `years`, remain untouched under every treatment so the
  pre-1961 to 1961 seam stays directly visible.

- treatment:

  Character scalar selecting the active treatment populated in `rows`,
  `by_year`, `by_item`, `by_polity`, and `summary`: one of
  `"legacy_stock_draw"` (default), `"fishstat_production_fill"`, or
  `"zero_stock_balance"`.

- options:

  Optional named list overriding diagnostic settings:

  - `anchor_year`: Integer scalar first FAOSTAT CBS year. Default
    `1961L`.

  - `fish_codes`: Integer vector of CBS fish item codes to inspect.
    Defaults to all 11 CBS fish and aquatic items (`2761L` through
    `2767L`, `2769L`, `2775L`, `2781L`, and `2782L`).

  - `stock_convention`: Sign convention of `stock_variation` in `cbs`:
    `"addition_positive"` (default, WHEP standard) or
    `"withdrawal_positive"` (raw FAOSTAT old balances).

  - `link_lineage`: Logical scalar; if `TRUE` (default), walks
    deterministic
    [polities](https://eduaguilera.github.io/whep/reference/polities.md)
    succession edges to align pre-1961 FishStat polities (such as
    `USA-1867-1959` and `JPN-1945-1952`) onto CBS anchor polities.

  - `link_containment`: Logical scalar; if `TRUE` (default), links an
    adopted FishStat polity absent from `cbs` to its unique active
    year-valid container in
    [polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md)
    when that container is present in `cbs` (such as `BEL-1831-2025`
    inside `BLX-1850-1999`).

  - `top_n`: Positive number (`Inf` allowed, default `Inf`) capping the
    rows returned in `by_polity`.

  - `tol`: Positive numeric scalar tolerance for mass-conservation
    checks. Default `1e-6`.

## Value

Named list of seven tibbles, each preserving restricted-input provenance
via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md):

- `summary`: One-row global rollup of CBS fish supply, unbacked gap,
  FishStat coverage, active-treatment residual, and conservation flags.

- `by_year`: Annual totals across diagnosed years.

- `by_item`: Per-CBS-item rollup distinguishing the 9 primary fish
  groups from processed fish oils (`2781`, `2782`).

- `by_polity`: Per-polity rollup ranked by unbacked supply and FishStat
  tonnage (optionally truncated to `options$top_n`).

- `treatment_comparison`: Three-row table comparing
  `"legacy_stock_draw"`, `"fishstat_production_fill"`, and
  `"zero_stock_balance"` with exact conservation checks.

- `fishstat_reconciliation`: Provenance partition of FishStat tonnage
  into `"direct"`, `"lineage"`, `"containment"`, `"off_cbs_item"`,
  `"off_cbs_polity"`, and `"unresolved"` (empty when `fishstat_cbs` is
  `NULL`).

- `rows`: Key-level `(year, polity_code, item_cbs_code)` table carrying
  legacy and active-treatment balance terms and `method_fish_balance`.

## See also

[`diagnose_pre1961_fish_production()`](https://eduaguilera.github.io/whep/reference/diagnose_pre1961_fish_production.md),
[`diagnose_zero_stock_effect()`](https://eduaguilera.github.io/whep/reference/diagnose_zero_stock_effect.md),
[`map_fishstat_to_cbs()`](https://eduaguilera.github.io/whep/reference/map_fishstat_to_cbs.md),
[`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md)

## Examples

``` r
cbs_demo <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~production,
  ~import, ~export, ~stock_variation, ~balance_discrepancy, ~food, ~feed,
  1955L, "JPN-1952-2025", 2763L,          2400,             0,
  0,       0,       NA_real_,         -2400,                1800,  600,
  1955L, "NOR-1800-2025", 2763L,          300,              0,
  0,       0,       NA_real_,         -300,                 200,   100,
  1955L, "JPN-1952-2025", 2781L,          100,              0,
  0,       0,       NA_real_,         -100,                 20,    80
)
fs_demo <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~value, ~coverage_status,
  1955L, "JPN-1952-2025", 2763L,          2000,   "adopted",
  1955L, "NOR-1800-2025", 2763L,          900,    "adopted"
)
diag <- diagnose_pre1961_fish_stock_draw(
  cbs_demo,
  fishstat_cbs = fs_demo,
  years = 1955L
)
diag$treatment_comparison[, c(
  "treatment",
  "production_t",
  "local_draw_closed_t",
  "remaining_deficit_t",
  "implied_surplus_t",
  "identity_conserved"
)]
#> # A tibble: 3 × 6
#>   treatment                production_t local_draw_closed_t remaining_deficit_t
#>   <chr>                           <dbl>               <dbl>               <dbl>
#> 1 legacy_stock_draw                   0                   0                2800
#> 2 fishstat_production_fill         2900                2300                 500
#> 3 zero_stock_balance               2800                2800                   0
#> # ℹ 2 more variables: implied_surplus_t <dbl>, identity_conserved <lgl>
```

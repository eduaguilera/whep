# Build multi-regional input-output model.

Construct a multi-regional input-output (MRIO) model from supply-use
tables, bilateral trade, and commodity balance sheets. Uses the industry
technology assumption to derive symmetric product-by-product tables.

The resulting matrices follow the FABIO methodology (Bruckner et al.,
2019). Rows and columns of `Z` represent (country, item) pairs. Each
entry `Z[i,j]` gives the intermediate flow from sector `i` to sector
`j`.

## Usage

``` r
build_io_model(
  supply_use = NULL,
  bilateral_trade = NULL,
  cbs = NULL,
  years = NULL,
  endogenize_losses = FALSE,
  method = c("mass", "value"),
  prices = NULL,
  trade_recovery = .cbs_trade_recovery_choices(),
  stock_coverage = c("known_flows", "abort"),
  gap_reconciliation = c("none", "fabio", "processing_cap")
)
```

## Arguments

- supply_use:

  Tibble from
  [`build_supply_use()`](https://eduaguilera.github.io/whep/reference/build_supply_use.md).
  By default, this function calls
  [`build_supply_use()`](https://eduaguilera.github.io/whep/reference/build_supply_use.md)
  internally. Must have columns: `year`, `polity_code`, `proc_group`,
  `proc_cbs_code`, `item_cbs_code`, `type`, `value`.

- bilateral_trade:

  Tibble from
  [`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md).
  By default, this function calls
  [`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md)
  internally. Must have columns: `year`, `item_cbs_code`,
  `bilateral_trade` (list-column of matrices) or long-format `year`,
  `polity_code`, `partner_polity_code`, `item_cbs_code`, `value`.

- cbs:

  Tibble from
  [`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md).
  By default, this function calls
  [`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md)
  internally. Must have columns: `year`, `polity_code`, `item_cbs_code`,
  `production`, `export`, `stock_withdrawal`, `stock_addition`, plus
  final demand columns (`food`, `other_uses`). `import` is read when
  `bilateral_trade` is `NULL` (by
  [`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md),
  which balances the trade matrices against it) or when
  `gap_reconciliation` is not `"none"`. `year`, `polity_code` and
  `item_cbs_code` must hold no `NA`, here and in `supply_use`: a row
  with a missing code cannot be placed in the model.

- years:

  Numeric vector of years to compute, or NULL. If NULL, computes all
  years in the intersection of available data across inputs. If
  specified, must be a subset of available years.

- endogenize_losses:

  Logical. Losses and tourist consumption are final demand categories
  whenever `cbs` carries them, as in FABIO's final demand labels; the
  statistical `residuals` and `balance_discrepancy` never are. If
  `TRUE`, losses are moved from final demand to the diagonal of `Z`
  (self-use), following the FABIO convention, and the `losses` column is
  removed from Y and `fd_labels`. A `cbs` with no `losses` column warns
  and builds the same model as `FALSE`. Defaults to `FALSE`.

- method:

  Co-product allocation method. `"mass"` (default) splits a multi-output
  process's inputs across its products by physical mass; `"value"`
  splits them by economic value (mass times export price), so high-value
  co-products (e.g. oil over cake, meat over hides) carry a larger share
  of upstream pressures. A process whose co-products lack usable prices
  falls back to mass.

- prices:

  Optional tibble of item prices as from
  [`build_cbs_prices()`](https://eduaguilera.github.io/whep/reference/build_cbs_prices.md)
  (`year`, `element`, `item_cbs_code`, `price`). Used only when
  `method = "value"`; built automatically when `NULL`.

- trade_recovery:

  One of `"byproduct_residual"` (default), `"pass_through"`,
  `"net_import"` or `"none"`, selecting the CBS every internally built
  input is derived from — the wide CBS, the processing coefficients, the
  supply-use tables, the bilateral trade matrices and the prices. See
  [`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md)
  for what each method does. It has no effect on an input supplied
  directly, so a `cbs` built with one method and the rest left to build
  under another is the caller's to avoid; pass the same value
  everywhere.

- stock_coverage:

  What to do with CBS rows whose stock change is unobserved (`NA`
  `stock_addition`/`stock_withdrawal`), which is every key FAOSTAT does
  not report one for. `"known_flows"` (default) books no inventory for
  them and warns, as FABIO does; `"abort"` refuses. The choice is
  returned in the `method_stock_coverage` column and the rows in the
  `unknown_stock_accounts` attribute.

- gap_reconciliation:

  How to handle negative physical supply-use gaps in `cbs` (keys where
  total domestic physical uses exceed available physical supply
  `production + import + stock_withdrawal - export`, leaving uses with
  no physical origin; see `whep#1625`). One of:

  - `"none"` (default): keep source uses unmodified, preserving
    bit-for-bit parity with the unreconciled IO model.

  - `"fabio"`: absorb negative physical gaps sequentially following
    FABIO (`fineprint-global/fabio@66a9298`,
    `R/03_1b_balance_cbs.R:384-468`) without turning any use
    negative: (1) `stock_addition`, (2) `other_uses`, (3) `processing`,
    then (4) remaining positive domestic uses (`food`, `feed`, `seed`,
    `losses`, `tourist_consumption`, `processing_primary`)
    proportionally. Reductions in `processing`, `seed` and `feed` are
    propagated proportionally into the matching `supply_use` `use` rows.

  - `"processing_cap"`: trim only `processing` overrun by
    `min(deficit, processing)` (and scale matching `supply_use`
    processing `use` rows), leaving all other uses untouched.

  Non-deficit keys are untouched, and unobserved (`NA`) stock accounts
  remain `NA`. Recorded in the `method_gap_reconciliation` column.

## Value

A tibble with one row per year and list-columns:

- `Z`: Inter-industry flow matrix (product-by-product).

- `Y`: Final demand matrix.

- `X`: Total output vector.

- `method_stock_coverage`: the `stock_coverage` choice.

- `method_gap_reconciliation`: the `gap_reconciliation` choice.

- `labels`: Tibble mapping row/column indices to `polity_code`,
  `item_cbs_code`, and reporting polity metadata.

- `fd_labels`: Tibble mapping each Y column to its `polity_code`
  (consuming polity), `fd_col` (demand category, e.g. `"food"`), and
  reporting polity metadata. Pass to
  [`compute_footprint()`](https://eduaguilera.github.io/whep/reference/compute_footprint.md)
  as `fd_labels` to get a `target_fd` column in the footprint output.

## Examples

``` r
su <- build_supply_use(example = TRUE)
btd <- get_bilateral_trade(example = TRUE)
cbs <- get_wide_cbs(example = TRUE)
build_io_model(su, btd, cbs)
#> Warning: no non-missing arguments to min; returning Inf
#> Warning: no non-missing arguments to max; returning -Inf
#> ℹ Building IO model for 0 years.
#>   Year range: Inf--Inf.
#>   Final demand columns: food, other_uses, and stock_addition.
#> ✔ IO model complete.
#> # A tibble: 0 × 8
#> # ℹ 8 variables: year <int>, Z <list>, Y <list>, X <list>, labels <list>,
#> #   fd_labels <list>, method_stock_coverage <chr>,
#> #   method_gap_reconciliation <chr>
```

# Diagnose stock-vintage footprint non-conservation

Quantifies how charging stored biomass at storage-year technology and
crediting withdrawals at withdrawal-year technology causes multi-year
footprint non-conservation across storable commodities, and audits the
incidence of negative stock final-demand entries and negative footprints
(`whep#1094`).

In the current input-output convention (`.merge_stock_into_fd()` in
[`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md)),
domestic `stock_withdrawal` is subtracted from the `stock_addition`
final-demand column in the withdrawal year, giving a net stock footprint
of `current_net_stock_fp = (stock_addition - stock_withdrawal) *`
`unit_intensity`. When technology or yield changes between storage and
withdrawal, the storage charge and withdrawal credit do not cancel.

Under vintaged stock accounting (`method = "fifo"` or `"weighted_avg"`),
each storage addition enters a per-`(polity_code, item_cbs_code)`
inventory pool carrying its storage-year `unit_intensity`, and
withdrawals release the embodied intensity carried by that pool. For
every series, the accounting identity
`sum(vintaged_net_stock_fp) == closing_stock_fp - sum(opening_deficit_fp)`
holds to machine precision; for any closed storage-withdrawal cycle with
zero ending inventory and no pre-window opening deficit, cumulative
`vintaged_net_stock_fp` equals zero exactly whereas
`current_net_stock_fp` leaks
`sum(stock_withdrawal * (vintage_withdrawal_intensity - unit_intensity))`.

When `other_fd` or `total_footprint_current` is supplied, the diagnostic
also reports the current-convention total footprint (`total_fp_current`,
production-year attribution including net stock final demand) alongside
the vintaged consumption-year footprint
`total_fp_vintaged = total_fp_current - vintaged_net_stock_fp`
(deferring stored biomass out of storage years and charging withdrawals
to consumption years at their storage-year intensity).

## Usage

``` r
diagnose_stock_vintage_footprint(
  stock_panel,
  method = c("fifo", "weighted_avg"),
  initial_intensity = c("first_year", "withdrawal_year")
)
```

## Arguments

- stock_panel:

  Data frame or tibble containing one row per
  `(polity_code, item_cbs_code, year)` with required columns:

  - `polity_code`: Character polity key (no `NA` or blank values).

  - `item_cbs_code`: Integer commodity code (no `NA`).

  - `year`: Integer calendar year (no `NA`).

  - `stock_addition`: Non-negative numeric stock addition quantity.

  - `stock_withdrawal`: Non-negative numeric stock withdrawal quantity.

  - `unit_intensity`: Non-negative numeric upstream environmental
    intensity per unit mass in `year` (for example harvested hectares
    per tonne).

  Optional columns:

  - `other_fd`: Non-negative numeric non-stock final demand quantity
    (for example `food + other_uses`). When provided without
    `total_footprint_current`, sets `total_fp_current` to
    `(other_fd + stock_addition - stock_withdrawal) * unit_intensity`.

  - `total_footprint_current`: Finite numeric pre-computed
    current-convention total footprint (including current net stock
    final demand). Takes precedence over `other_fd` for
    `total_fp_current` when both are present.

- method:

  Vintage pool valuation rule. `"fifo"` (default) maintains an explicit
  first-in, first-out queue of `(quantity, unit_intensity)` lots from
  adding years. `"weighted_avg"` maintains a single moving
  weighted-average pool whose embodied intensity updates on each
  addition and releases at the current pool average on withdrawal.

- initial_intensity:

  Intensity assigned to opening-stock withdrawals that exceed tracked
  in-window additions (withdrawals drawn from stocks accumulated before
  the first observed year of a series). `"first_year"` (default) values
  them at the series' earliest observed `unit_intensity`.
  `"withdrawal_year"` values them at the withdrawal year's own
  `unit_intensity`, giving zero technology drift on pre-window stock so
  non-conservation isolates strictly observed intra-window cycles.

## Value

A named list of four tibbles:

- `series`: Per-`(polity_code, item_cbs_code, year)` accounting ledger
  sorted by `(polity_code, item_cbs_code, year)`, including current and
  vintaged net stock footprints, `stock_non_conservation`, tracked and
  opening-deficit withdrawals, closing stock quantity and embodied
  footprint, optional total footprints, and negative-FD indicators.

- `by_item`: Per-`item_cbs_code` cumulative flows, non-conservation,
  exact `conservation_residual`, closing pool state, and negative-FD
  incidence.

- `summary`: One-row overall summary with cumulative and peak annual
  non-conservation, `conservation_residual`, `is_closed_cycle`, and
  negative-FD counts.

- `negative_fd`: Per-`year` census of rows, polities, items, quantities,
  and footprints where `stock_withdrawal > stock_addition`, where
  `other_fd + stock_addition - stock_withdrawal < 0`, and where
  `total_fp_current < 0`.

## Examples

``` r
panel <- tibble::tribble(
  ~polity_code,    ~item_cbs_code, ~year,
  ~stock_addition, ~stock_withdrawal, ~unit_intensity, ~other_fd,
  "ESP-1800-2025", 2511L,          2015L,
  10,              0,                 0.50,            90,
  "ESP-1800-2025", 2511L,          2016L,
  0,               10,                0.25,            110
)
diag_fifo <- diagnose_stock_vintage_footprint(panel, method = "fifo")
diag_fifo$summary[, c(
  "cum_current_net_stock_fp",
  "cum_vintaged_net_stock_fp",
  "cum_stock_non_conservation",
  "n_negative_stock_fd"
)]
#> # A tibble: 1 × 4
#>   cum_current_net_stock_fp cum_vintaged_net_stock_fp cum_stock_non_conservation
#>                      <dbl>                     <dbl>                      <dbl>
#> 1                      2.5                         0                        2.5
#> # ℹ 1 more variable: n_negative_stock_fd <int>
```

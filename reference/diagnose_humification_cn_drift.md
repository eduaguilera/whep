# Diagnose SOC sensitivity to humification C:N drift

Sweeps explicit user-supplied humification sensitivity values over a
tidy soil-organic-carbon (SOC) panel to compare constant-`h`
(`sensitivity = 0`) trajectories against C:N-responsive humification
across multi-decadal or centennial horizons (whep#903).

Each series evolves a first-order humified carbon pool
`dS / dt = h(t) * c_input_t_ha(t) - k_rate(t) * S` using exact
exponential step integration over each interval `dt_yr`:
`S_end = S_start * exp(-k * dt) + (H / k) * (1 - exp(-k * dt))` for
`k > 0`, and `S_end = S_start + H * dt` for `k == 0`, where
`H = h_adjusted * c_input` and `dt_yr = 1` for the opening year and
`diff(year)` for later rows. Every step conserves carbon mass exactly:
`S_end - S_start == humified_c_t_ha * dt_yr - mineralized_c_t_ha`.

This diagnostic is strictly offline and additive; it does not alter
[`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
defaults or any published output (Policy 18). The default
`sensitivities = c(-1, -0.5, 0, 0.5)` is an exploratory bracket spanning
negative, neutral, and positive responses rather than an empirical
parameterisation.

## Usage

``` r
diagnose_humification_cn_drift(
  soc_panel,
  cn_ref = NULL,
  sensitivities = c(-1, -0.5, 0, 0.5),
  response = c("power", "linear"),
  bounds = c(0, 1),
  init_soc = c("equilibrium", "shared_baseline")
)
```

## Arguments

- soc_panel:

  Data frame or tibble containing `year`, `land_use`, `c_input_t_ha`
  (annual total carbon input in t C per ha per yr, equal to Mg C per ha
  per yr), `h_base` (baseline humification fraction in `[0, 1]`),
  `k_rate` (effective annual mineralization rate in `yr^-1`,
  non-negative), and `cn_ratio` (strictly positive litter C:N mass
  ratio). Optional spatial key columns (`polity_code`, `cell_id`,
  `cell`, `lon`, `lat`) are preserved as series keys when present. An
  optional non-negative `soc_init_t_ha` column overrides `init_soc` with
  each series' first-year opening stock.

- cn_ref:

  Optional single strictly positive reference litter C:N ratio applied
  to all series. Defaults to `NULL`, which uses each series' earliest
  year `cn_ratio` as its reference.

- sensitivities:

  Non-empty finite numeric vector of sensitivity values to evaluate via
  [`adjust_humification_for_cn()`](https://eduaguilera.github.io/whep/reference/adjust_humification_for_cn.md).
  Defaults to `c(-1, -0.5, 0, 0.5)` as an illustrative exploratory
  bracket. The constant-`h` (`sensitivity = 0`) trajectory is always
  computed internally as the baseline comparator even when `0` is
  omitted from `sensitivities`.

- response:

  Functional form passed to
  [`adjust_humification_for_cn()`](https://eduaguilera.github.io/whep/reference/adjust_humification_for_cn.md):
  `"power"` (default) or `"linear"`.

- bounds:

  Numeric vector of length 2 passed to
  [`adjust_humification_for_cn()`](https://eduaguilera.github.io/whep/reference/adjust_humification_for_cn.md).
  Defaults to `c(0, 1)`.

- init_soc:

  Opening SOC stock rule when `soc_init_t_ha` is absent from
  `soc_panel`: `"equilibrium"` (default) opens each
  `(series, sensitivity)` at its own opening-year steady state
  `h_adjusted[1] * c_input[1] / k[1]` (matching
  `build_carbon_balance(init = "own_equilibrium")`, and identical across
  sensitivities whenever `cn_ref = NULL` or `cn_ratio[1] == cn_ref`);
  `"shared_baseline"` opens every sensitivity at the constant-`h`
  opening steady state `h_base[1] * c_input[1] / k[1]`.

## Value

A named list of three tibbles:

- `series`: One row per `(spatial_keys..., land_use, sensitivity)` with
  `start_year`, `end_year`, `n_years`, `cn_ref`, `cn_start`, `cn_end`,
  `cn_rel_change_end`, `h_base_end`, `h_adj_end`, `n_clamped`,
  `soc_init_t_ha`, `baseline_final_soc_t_ha`, `final_soc_t_ha`,
  `final_soc_diff_t_ha`, `final_soc_diff_pct`,
  `baseline_cum_humified_c_t_ha`, `cum_humified_c_t_ha`,
  `cum_humified_c_diff_t_ha`, `cum_humified_c_diff_pct`,
  `baseline_steady_state_t_ha`, `steady_state_t_ha`, and
  `steady_state_ratio`.

- `summary`: One row per `(land_use, sensitivity)` aggregating
  series-level final SOC shifts, cumulative humified C differences,
  steady-state shift ratios, and clamped row counts.

- `trajectories`: Annual panel per
  `(spatial_keys..., land_use, year, sensitivity)` with `dt_yr`,
  `c_input_t_ha`, `cn_ratio`, `cn_rel_change`, `h_base`, `h_adjusted`,
  `clamped`, `humified_c_t_ha`, `mineralized_c_t_ha`, `soc_t_ha`,
  `soc_eq_t_ha`, `soc_diff_t_ha`, and `soc_diff_pct`.

## Examples

``` r
years <- 1901L:2000L
panel <- tibble::tibble(
  polity_code = "GLOBAL",
  year = years,
  land_use = "natural",
  c_input_t_ha = 5.3,
  h_base = 0.325,
  k_rate = 0.02,
  cn_ratio = seq(66.97, 71.44, length.out = length(years))
)
diag_res <- diagnose_humification_cn_drift(panel)
diag_res$summary[, c(
  "land_use",
  "sensitivity",
  "mean_final_soc_diff_pct",
  "mean_steady_state_ratio"
)]
#> # A tibble: 4 × 4
#>   land_use sensitivity mean_final_soc_diff_pct mean_steady_state_ratio
#>   <chr>          <dbl>                   <dbl>                   <dbl>
#> 1 natural         -1                     -3.61                   0.937
#> 2 natural         -0.5                   -1.83                   0.968
#> 3 natural          0                      0                      1    
#> 4 natural          0.5                    1.88                   1.03 
```

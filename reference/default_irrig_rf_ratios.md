# Default irrigated-to-rainfed crop ratio table

Returns the legacy 15-class CFT table of irrigated-to-rainfed yield
ratios (`yield_ratio`) and nitrogen application rate ratios
(`n_rate_ratio`) used by the spatialization pipeline
(`inst/scripts/prepare_spatialize_all.R` and
`inst/scripts/run_spatialize.R`).

Values are ported verbatim from the two spatialization scripts and kept
unchanged pending expert review under `whep#1917`. Literature sources
cited by those scripts: Siebert & Döll (2010), Mueller et al. (2012),
Lassaletta et al. (2014), AQUASTAT yield tables, and Zhang et al.
(2015).

## Usage

``` r
default_irrig_rf_ratios()
```

## Value

A 15-row
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with columns `cft_name` (character), `yield_ratio` (double), and
`n_rate_ratio` (double).

## Examples

``` r
default_irrig_rf_ratios()
#> # A tibble: 15 × 3
#>    cft_name            yield_ratio n_rate_ratio
#>    <chr>                     <dbl>        <dbl>
#>  1 temperate_cereals           1.3          1.3
#>  2 rice                        1.6          1.4
#>  3 maize                       1.5          1.4
#>  4 tropical_cereals            1.3          1.3
#>  5 pulses                      1.3          1.2
#>  6 oil_crops_soybean           1.3          1.2
#>  7 oil_crops_groundnut         1.3          1.3
#>  8 oil_crops_sunflower         1.3          1.3
#>  9 oil_crops_rapeseed          1.3          1.3
#> 10 oil_crops_other             1.3          1.3
#> 11 sugarcane                   1.2          1.3
#> 12 temperate_roots             1.3          1.3
#> 13 tropical_roots              1.2          1.2
#> 14 others_annual               1.3          1.3
#> 15 others_perennial            1.2          1.2
```

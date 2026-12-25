# Diagnose divergence between legacy `ipcc_2019_*` datasets and 2019 Refinement

Pure offline comparison of the four legacy `ipcc_2019_*` package
datasets audited in `eduaguilera/whep#601`
([ipcc_2019_enteric_ef_cattle](https://eduaguilera.github.io/whep/reference/ipcc_2019_enteric_ef_cattle.md),
[ipcc_2019_enteric_ef_other](https://eduaguilera.github.io/whep/reference/ipcc_2019_enteric_ef_other.md),
[ipcc_2019_n2o_ef_direct](https://eduaguilera.github.io/whep/reference/ipcc_2019_n2o_ef_direct.md),
and
[ipcc_2019_n_excretion](https://eduaguilera.github.io/whep/reference/ipcc_2019_n_excretion.md))
against the primary-source-verified IPCC (2019) Refinement tables
returned by
[`get_ipcc_2019_refinement_coefs()`](https://eduaguilera.github.io/whep/reference/get_ipcc_2019_refinement_coefs.md).

Where a single legacy row spans multiple 2019 Refinement rows (for
example, legacy `Sheep`, `Goats`, and `Swine` against High/Low
productivity systems in Table 10.10, legacy `Buffalo` against regional
Table 10.11 rows, legacy `Pasture/Range/Paddock` against Ch. 11
`cattle_poultry_pigs` and `sheep_other`, or legacy `"Global"` non-cattle
N excretion against all nine regional rows), every comparison pair is
emitted with its `context` and `region` tagged so no divergence is
hidden.

## Usage

``` r
diagnose_ipcc_2019_divergence(only_divergent = FALSE)
```

## Arguments

- only_divergent:

  Logical scalar. If `FALSE` (default), returns every audited cell
  including exact matches; if `TRUE`, keeps only rows where `differs` is
  `TRUE`.

## Value

A tibble with one row per audited cell containing `legacy_dataset`,
`region`, `category`, `context`, `unit`, `stored_value`,
`verified_value`, `diff_abs`, `pct_change`, `differs`, `status`
(`"exact_match"`, `"diverges"`, `"no_ipcc_counterpart"`, or
`"unpublished_in_2019"`), `stored_edition_provenance`, and
`verified_source`.

## Examples

``` r
div <- diagnose_ipcc_2019_divergence()
dplyr::count(div, legacy_dataset, status)
#> # A tibble: 13 × 3
#>    legacy_dataset              status                  n
#>    <chr>                       <chr>               <int>
#>  1 ipcc_2019_enteric_ef_cattle diverges               16
#>  2 ipcc_2019_enteric_ef_cattle exact_match             2
#>  3 ipcc_2019_enteric_ef_cattle no_ipcc_counterpart     2
#>  4 ipcc_2019_enteric_ef_other  diverges               12
#>  5 ipcc_2019_enteric_ef_other  exact_match             6
#>  6 ipcc_2019_enteric_ef_other  unpublished_in_2019     3
#>  7 ipcc_2019_n2o_ef_direct     diverges               11
#>  8 ipcc_2019_n2o_ef_direct     exact_match             4
#>  9 ipcc_2019_n2o_ef_direct     no_ipcc_counterpart     3
#> 10 ipcc_2019_n2o_ef_direct     unpublished_in_2019     1
#> 11 ipcc_2019_n_excretion       diverges              106
#> 12 ipcc_2019_n_excretion       no_ipcc_counterpart     2
#> 13 ipcc_2019_n_excretion       unpublished_in_2019     2
```

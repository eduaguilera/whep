# Validate cross-registry integrity of the WHEP imputation registries

Checks schema, vocabulary, uniqueness, and cross-registry referential
integrity across `imputation_methods.csv`, `imputation_catalogue.csv`,
`flag_reliability.csv`, and `structural_zeros.csv`:

- Every label in `inst/extdata/source_flags.csv` appears in
  `imputation_methods.csv`.

- Every `reliability_class` in `imputation_methods.csv` matches a tier
  in `flag_reliability.csv`.

- Every row in `flag_reliability.csv` matches
  [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)
  with strictly increasing tier SD priors from `"official"` to
  `"qc_weak"`.

- Every `method_id` and `default_priority` in `imputation_catalogue.csv`
  is unique with valid method families and gap regimes.

- Every non-wildcard `polity_code` and `item_code` in
  `structural_zeros.csv` resolves against
  [polities](https://eduaguilera.github.io/whep/reference/polities.md),
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md),
  or
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
  with valid year spans and non-empty provenance notes.

## Usage

``` r
validate_imputation_registries(
  methods = NULL,
  catalogue = NULL,
  reliability = NULL,
  structural_zeros = NULL,
  strict = TRUE
)
```

## Arguments

- methods:

  Optional data frame overriding
  [`read_imputation_methods()`](https://eduaguilera.github.io/whep/reference/read_imputation_methods.md).

- catalogue:

  Optional data frame overriding
  [`read_imputation_catalogue()`](https://eduaguilera.github.io/whep/reference/read_imputation_catalogue.md).

- reliability:

  Optional data frame overriding
  [`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md).

- structural_zeros:

  Optional data frame overriding
  [`read_structural_zeros()`](https://eduaguilera.github.io/whep/reference/read_structural_zeros.md).

- strict:

  Logical scalar; if `TRUE` (default), aborts with condition class
  `"whep_registry_validation_error"` when any check fails. If `FALSE`,
  returns the full check report tibble without aborting.

## Value

A tibble with one row per invariant check and columns `registry`,
`check`, `status` (`"pass"` or `"fail"`), and `detail`.

## Examples

``` r
validate_imputation_registries()
#> # A tibble: 10 × 4
#>    registry             check                       status detail               
#>    <chr>                <chr>                       <chr>  <chr>                
#>  1 imputation_methods   source_flags_coverage       pass   All 27 source_flags.…
#>  2 imputation_methods   methods_unique_keys         pass   27 unique non-empty …
#>  3 imputation_methods   methods_vocab_consistency   pass   All method_class, es…
#>  4 imputation_methods   methods_reliability_fk      pass   All reliability_clas…
#>  5 imputation_catalogue catalogue_unique_keys       pass   12 unique catalogued…
#>  6 imputation_catalogue catalogue_vocab_valid       pass   All catalogue famili…
#>  7 flag_reliability     reliability_matches_default pass   All 16 rows match de…
#>  8 flag_reliability     reliability_sd_monotonic    pass   Tier SD priors stric…
#>  9 structural_zeros     structural_zeros_unique     pass   54 unique documented…
#> 10 structural_zeros     structural_zeros_refs       pass   All polity_code and …
```

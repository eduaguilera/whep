# Return IPCC default coefficients for domesticated reindeer

Loads and validates the curated IPCC default coefficient table for
domesticated reindeer (`inst/extdata/coefs/reindeer_ipcc_coefs.csv`),
verified directly from the official IPCC (2019) Refinement and IPCC
(2006) Guidelines Volume 4 Chapter 10 and Chapter 11 PDFs. Existing
[animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)
and
[items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
tables remain unchanged under standing methodological Policy 18 until
reindeer head-count series and live integration pass expert review.

Under IPCC (2019) Refinement Vol. 4 Ch. 10, reindeer has a published
typical animal mass (`tam_kg = 120` kg, Annex 10A.2 Table 10A.5, p.
10.118), daily nitrogen excretion rate (`n_rate = 0.23` kg N per 1000 kg
animal mass per day, Table 10.19, p. 10.84), Equation 10.30 annual
nitrogen excretion
(`nex_kg_n_head_yr = 0.23 * 120 / 1000 * 365 = 10.074` kg N per head per
year, p. 10.80), manure management CH4 emission factor (`0.36` kg CH4
per head per year), per-head daily volatile solids excretion (`0.39` kg
VS per head per day), and maximum CH4 producing capacity (`0.19` m3 CH4
per kg VS) in Table 10.15 (p. 10.63), 100 percent pasture/range/paddock
manure deposition (`awms_prp_fraction = 1`, Table 10A.9 footnote 1, p.
10.126), and Ch. 11 Table 11.1 `EF3PRP, SO = 0.003` kg N2O-N per kg N
(p. 11.13).

Two source caveats are preserved explicitly in the table rather than
hidden by silent adjustments. First, neither IPCC (2019) nor IPCC (2006)
Table 10.10 publishes a Tier 1 enteric CH4 emission factor for reindeer,
so `enteric_ch4_ef` is kept `NA` rather than silently borrowing Deer
(`20` kg CH4 per head per year at `120` kg). Second, IPCC (2019) Table
10.19 footnote 9 (p. 10.84) cites `120` kg liveweight and `5.75` kg N
per head per year while printing `n_rate = 0.23`, whose Equation 10.30
product at `120` kg is `10.074` kg N per head per year (`5.75` at `120`
kg corresponds to `0.1313` kg N per 1000 kg per day). The table retains
the published rate and exact Equation 10.30 closure and records the
footnote discrepancy in `notes`.

## Usage

``` r
get_reindeer_ipcc_coefs(edition = NULL, include_missing = TRUE)
```

## Arguments

- edition:

  Optional character vector of IPCC editions to filter to, choosing from
  `"ipcc_2019"` and `"ipcc_2006"`. When `NULL` (default), returns both
  editions.

- include_missing:

  Logical scalar. If `TRUE` (default), retains rows where the IPCC
  source omits reindeer or prints `NR` (`value` is `NA`); if `FALSE`,
  returns only verified and Equation 10.30 derived numeric rows.

## Value

A tibble with one row per `(edition, parameter)` containing `edition`,
`species`, `parameter`, `value`, `unit`, `status`, `source`,
`source_table`, `source_page`, `source_row`, `source_pdf_md5`, and
`notes`.

## Examples

``` r
get_reindeer_ipcc_coefs(edition = "ipcc_2019")
#> # A tibble: 10 × 12
#>    edition   species  parameter           value unit  status source source_table
#>    <chr>     <chr>    <chr>               <dbl> <chr> <chr>  <chr>  <chr>       
#>  1 ipcc_2019 Reindeer tam_kg            120     kg    verif… IPCC … Annex 10A.2…
#>  2 ipcc_2019 Reindeer n_rate              0.23  kg N… verif… IPCC … Table 10.19…
#>  3 ipcc_2019 Reindeer nex_kg_n_head_yr   10.1   kg N… deriv… IPCC … Equation 10…
#>  4 ipcc_2019 Reindeer enteric_ch4_ef     NA     kg C… absen… IPCC … Table 10.10…
#>  5 ipcc_2019 Reindeer manure_ch4_ef       0.36  kg C… verif… IPCC … Table 10.15…
#>  6 ipcc_2019 Reindeer vs_excretion_dai…   0.39  kg V… verif… IPCC … Table 10.15…
#>  7 ipcc_2019 Reindeer methane_potential   0.19  m3 C… verif… IPCC … Table 10.15…
#>  8 ipcc_2019 Reindeer manure_mcf         NA     frac… not_t… IPCC … Table 10.15…
#>  9 ipcc_2019 Reindeer awms_prp_fraction   1     frac… verif… IPCC … Annex 10A.2…
#> 10 ipcc_2019 Reindeer ef3_prp             0.003 kg N… verif… IPCC … Table 11.1 …
#> # ℹ 4 more variables: source_page <chr>, source_row <chr>,
#> #   source_pdf_md5 <chr>, notes <chr>
get_reindeer_ipcc_coefs(edition = "ipcc_2019", include_missing = FALSE)
#> # A tibble: 8 × 12
#>   edition species parameter   value unit  status source source_table source_page
#>   <chr>   <chr>   <chr>       <dbl> <chr> <chr>  <chr>  <chr>        <chr>      
#> 1 ipcc_2… Reinde… tam_kg    120     kg    verif… IPCC … Annex 10A.2… 10.118     
#> 2 ipcc_2… Reinde… n_rate      0.23  kg N… verif… IPCC … Table 10.19… 10.84      
#> 3 ipcc_2… Reinde… nex_kg_n…  10.1   kg N… deriv… IPCC … Equation 10… 10.80      
#> 4 ipcc_2… Reinde… manure_c…   0.36  kg C… verif… IPCC … Table 10.15… 10.63      
#> 5 ipcc_2… Reinde… vs_excre…   0.39  kg V… verif… IPCC … Table 10.15… 10.63      
#> 6 ipcc_2… Reinde… methane_…   0.19  m3 C… verif… IPCC … Table 10.15… 10.63      
#> 7 ipcc_2… Reinde… awms_prp…   1     frac… verif… IPCC … Annex 10A.2… 10.126     
#> 8 ipcc_2… Reinde… ef3_prp     0.003 kg N… verif… IPCC … Table 11.1 … 11.13      
#> # ℹ 3 more variables: source_row <chr>, source_pdf_md5 <chr>, notes <chr>
```

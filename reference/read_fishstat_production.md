# Read FAO FishStat Global Production (1950-present) in tonnes live weight

Reads a locally extracted FAO FishStat Global Production archive
(`GlobalProduction_2026.1.0.zip`, covering capture and aquaculture
production from 1950 onward) from `dir` or `WHEP_FISHSTAT_PROD_DIR`.
Filters explicitly to live-weight mass rows (`MEASURE == "Q_tlw"`,
`"Tonnes - live weight"` in `FSJ_UNIT.csv`), excluding non-mass count
rows (`MEASURE == "Q_no_1"`, `"Number"`, reported by FAO for whales,
seals, and crocodiles) and recording the excluded counts on the
`non_mass_excluded` and `provenance` attributes.

Resolves source reporters to year-aware canonical WHEP `polity_code`
values at Boundary 1 using `CL_FI_COUNTRY_GROUPS.csv`,
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
(`backcast_anchor = -Inf`), and
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
(`source = "fishstat"`, `back_cast = FALSE`) for non-FAOSTAT territories
and observations outside FAOSTAT's live crosswalk spans. Unresolved
reporter-years stay visibly labelled with `polity_code = NA` and
`coverage_status` (`"polity_not_live"` or `"area_unresolved"`) unless
`include_unresolved = FALSE`.

Obtain the archive reproducibly via
`inst/scripts/download/download_fishstat_production.R`.

## Usage

``` r
read_fishstat_production(
  dir = Sys.getenv("WHEP_FISHSTAT_PROD_DIR"),
  years = NULL,
  sources = c("capture", "aquaculture"),
  include_unresolved = TRUE,
  example = FALSE
)
```

## Source

FAO (2026). *Fishery and Aquaculture Statistics. Global production by
production source 1950-2024* (FishStatJ,
`GlobalProduction_2026.1.0.zip`). Food and Agriculture Organization of
the United Nations, Rome.
<https://www.fao.org/fishery/static/Data/GlobalProduction_2026.1.0.zip>

## Arguments

- dir:

  Character scalar. Path to the extracted FishStat Global Production
  directory containing `Global_production_quantity.csv`,
  `CL_FI_SPECIES_GROUPS.csv`, and `CL_FI_COUNTRY_GROUPS.csv`. Defaults
  to `Sys.getenv("WHEP_FISHSTAT_PROD_DIR")`.

- years:

  Optional integer vector of calendar years to keep. `NULL` retains
  every year present in the archive.

- sources:

  Character vector selecting production sources to keep: any non-empty
  subset of `c("capture", "aquaculture")`. Defaults to both.

- include_unresolved:

  Logical scalar. If `TRUE` (default), retains rows that do not resolve
  to a live WHEP polity with `polity_code = NA` and `coverage_status`
  set to `"polity_not_live"` or `"area_unresolved"`. If `FALSE`, drops
  unresolved rows with a `whep_fishstat_unadopted` warning.

- example:

  Logical scalar. If `TRUE`, returns a small built-in fixture without
  reading disk. Defaults to `FALSE`.

## Value

A tibble of live-weight production observations with columns `year`,
`polity_code`, `coverage_status`, `polity_source`, `reporter_code`,
`reporter_name`, `species_code`, `species_name`, `isscaap_group_name`,
`fishing_area_code`, `production_source`, `production_source_detail`,
`value`, `unit`, `source_measure`, `source_flag`, `source`, and
`method_fish_prod`. Carries attributes `provenance`,
`non_mass_excluded`, and `containment_overlaps`.

## Examples

``` r
read_fishstat_production(example = TRUE)
#> # A tibble: 10 × 18
#>     year polity_code   coverage_status polity_source reporter_code reporter_name
#>    <int> <chr>         <chr>           <chr>         <chr>         <chr>        
#>  1  1950 JPN-1945-1952 adopted         polity_label  392           Japan        
#>  2  1955 JPN-1952-2025 adopted         area_crosswa… 392           Japan        
#>  3  1960 JPN-1952-2025 adopted         area_crosswa… 392           Japan        
#>  4  1961 JPN-1952-2025 adopted         area_crosswa… 392           Japan        
#>  5  1950 PER-1942-2025 adopted         area_crosswa… 604           Peru         
#>  6  1955 PER-1942-2025 adopted         area_crosswa… 604           Peru         
#>  7  1960 PER-1942-2025 adopted         area_crosswa… 604           Peru         
#>  8  1961 PER-1942-2025 adopted         area_crosswa… 604           Peru         
#>  9  1955 USA-1867-1959 adopted         polity_label  840           United State…
#> 10  1961 USA-1959-2025 adopted         area_crosswa… 840           United State…
#> # ℹ 12 more variables: species_code <chr>, species_name <chr>,
#> #   isscaap_group_name <chr>, fishing_area_code <chr>, production_source <chr>,
#> #   production_source_detail <chr>, value <dbl>, unit <chr>,
#> #   source_measure <chr>, source_flag <chr>, source <chr>,
#> #   method_fish_prod <chr>
```

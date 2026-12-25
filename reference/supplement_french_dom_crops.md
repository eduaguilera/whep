# Fold external French overseas departments crop supplement into France

Optionally folds external crop production or harvested-area rows for the
four French overseas departments (`GUF-1946-2025`, `GLP-1816-2025`,
`MTQ-1816-2025`, `REU-1946-2025`, or pre-aggregated `FRA-1919-2025` DOM
totals from Agreste, DAAF, or Eurostat) into France's active polity
(`FRA-1919-2025`) (`whep#1596`).

Default `method = "none"` returns `production` unchanged (Policy 18).
Opt-in `method = "fold_into_france"` aggregates positive external rows
per `(year, item_prod_code, element)` into `FRA-1919-2025`, stamps
provenance in `method_french_dom`, enforces `overlap_policy` so cells
where France (or a separate DOM row) already has positive output are
never double-counted (for example bananas in `2018-2023`), and verifies
exact mass conservation
(`abs((after - before) - added) <= 1e-12 * max(1, added)`).

## Usage

``` r
supplement_french_dom_crops(
  production,
  dom_supplement = NULL,
  method = c("none", "fold_into_france"),
  overlap_policy = c("keep_france", "abort")
)
```

## Arguments

- production:

  Data frame, tibble, or `data.table` of primary production rows
  carrying `year`, `item_prod_code`, `value`, a territorial key
  (`polity_code`, `reporting_polity_code`, or `area_code`), and at least
  one of `element` or `unit`.

- dom_supplement:

  Data frame, tibble, or `data.table` of external DOM crop rows to fold
  into `FRA-1919-2025`. Required when `method = "fold_into_france"`;
  ignored when `method = "none"`. Every row must resolve to one of the
  four DOM polities (`GUF-1946-2025`, `GLP-1816-2025`, `MTQ-1816-2025`,
  `REU-1946-2025`) or `FRA-1919-2025`, carry non-negative finite
  `value`, and use crop total elements/units compatible with
  `production`.

- method:

  Character string selecting the handling mode:

  - `"none"` (default): returns `production` unchanged.

  - `"fold_into_france"`: aggregates non-overlapping positive
    `dom_supplement` rows into `FRA-1919-2025` and records provenance in
    `method_french_dom`.

- overlap_policy:

  Character string controlling behaviour when a positive
  `dom_supplement` `(year, item_prod_code, element)` cell overlaps an
  existing positive row in France (`FRA-1919-2025`) or in any DOM
  polity:

  - `"keep_france"` (default): skips overlapping supplement cells
    without altering existing rows and records skipped counts in the
    `"french_dom_summary"` attribute.

  - `"abort"`: raises a classed error (`whep_error_french_dom_overlap`).

## Value

When `method = "none"`, returns `production` unchanged. When
`method = "fold_into_france"`, returns a tibble preserving the columns
of `production` (adding `polity_code` if absent on legacy input) plus
`method_french_dom` (`"none"` for untouched rows, `"fold_into_france"`
for folded rows), with audit metadata attached in the
`"french_dom_summary"` attribute.

## Examples

``` r
prod_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
  2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1882261,
  2018L, "FRA-1919-2025", 486L,            "production", "tonnes",  190750
)
supp_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
  2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1850000,
  2007L, "GLP-1816-2025", 156L,            "production", "tonnes",  760000,
  2018L, "GLP-1816-2025", 486L,            "production", "tonnes",   65000
)
folded <- supplement_french_dom_crops(
  prod_ex,
  supp_ex,
  method = "fold_into_france",
  overlap_policy = "keep_france"
)
folded[folded$polity_code == "FRA-1919-2025", ]
#> # A tibble: 2 × 7
#>    year polity_code   item_prod_code element    unit     value method_french_dom
#>   <int> <chr>                  <int> <chr>      <chr>    <dbl> <chr>            
#> 1  2018 FRA-1919-2025            486 production tonnes  190750 none             
#> 2  2007 FRA-1919-2025            156 production tonnes 2610000 fold_into_france 
```

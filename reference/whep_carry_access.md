# Carry restricted-input provenance onto a derived object

Propagates restricted provenance from `data` and any upstream inputs in
`...` onto `data`. If none of the objects carries restricted provenance,
`data` is returned completely unchanged.

Use this at multi-input or non-generic boundaries where R's
single-argument S3 dispatch cannot inspect a right-hand-side restricted
table whose `data_access` column was already dropped (for example
`dplyr::left_join(public, restricted_summary) |> whep_carry_access(public, restricted_summary)`
or
`dplyr::bind_rows(public, restricted_summary) |> whep_carry_access(public, restricted_summary)`),
or to upgrade a manually marked tibble so downstream aggregations
preserve its provenance.

## Usage

``` r
whep_carry_access(data, ...)
```

## Arguments

- data:

  The derived object to return.

- ...:

  Optional upstream objects that contributed to `data`.

## Value

`data`, marked as restricted (class `whep_restricted_tbl` /
`whep_restricted_dt` and attribute `whep_access = "restricted"`, without
adding columns) if `data` or any object in `...` is restricted;
otherwise `data` unchanged.

## Examples

``` r
public <- tibble::tibble(year = 2001:2002, k = c(10, 20))
restricted <- whep_carry_access(
  tibble::tibble(year = 2001:2002, value = c(1, 2), data_access = "restricted")
)
agg <- dplyr::summarise(restricted, value = sum(value), .by = year)
joined <- dplyr::left_join(public, agg, by = "year") |>
  whep_carry_access(public, agg)
whep_data_access(joined)
#> [1] "restricted"
```

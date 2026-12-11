# Polity code renames

Published map of `whep-polities` codes renamed without any territorial
change (`old_code` -\> `new_code`). Apply this table to translate
datasets or fixtures keyed on codes from an earlier `whep-polities`
snapshot to the current code vocabulary.

## Usage

``` r
polity_code_renames
```

## Format

A tibble with one row per rename. Columns:

- `old_code`: Previous WHEP `polity_code`.

- `new_code`: Replacement WHEP `polity_code`.

- `renamed_on`: ISO date (`YYYY-MM-DD`) when the rename was applied.

- `change_ref`: Upstream branch or issue reference for the rename.

- `rule_applied`: Standardisation rule applied upstream (e.g. `"ISO"`).

- `iso3166_2`: Matching ISO 3166-2 subdivision code where applicable.

- `reason`: Short explanation of why the code was renamed.

## Source

`~/whep-polities/data/final/polity_code_renames.csv`.

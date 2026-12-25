# Diagnose value provenance across subnational admin-shares tables

Audit the `treatment_value` provenance channel on any subnational
admin-shares table (such as
[`read_admin_shares()`](https://eduaguilera.github.io/whep/reference/read_admin_shares.md)\$shares
or
[`resolve_admin_shares()`](https://eduaguilera.github.io/whep/reference/resolve_admin_shares.md)\$winners)
without mutating any data or published defaults (`whep#1341`, Policy
18).

The diagnostic separates two distinct views of every row and checks
exact row-conservation identities across both:

1.  **Stamped provenance**: inspects the existing `treatment_value`
    column to detect whether the channel is absent (`"missing_column"`),
    empty (`"empty"`), wholly unpopulated (`"all_na"`), partially
    populated (`"partial_na"`), or completely populated (`"populated"`),
    while counting any out-of-vocabulary strings (`n_stamped_invalid`)
    without dropping them.

2.  **Rule-classified provenance**: applies an explicit, inspectable,
    user-overridable source-to-treatment rule table classifying rows
    into `"observed"`, `"reconstructed"`, or `"unknown"` without
    inventing unverified labels.

Built-in default rules mirror the verified panel audit in
`inst/scripts/prepare_admin_shares_pin.R` and
`.admin_source_registry()`:

- Observational-lane tier-2 families (`"admin-stats-japan"`,
  `"admin-stats-spain-provinces"`, `"admin-stats-australia"`,
  `"admin-stats-france-livestock"`) and official tier-1 agency feeds
  (`"USDA_NASS"`, `"IBGE_PAM"`, `"IBGE_PPM"`, `"Eurostat_apro_cpshr"`,
  `"Eurostat_apro_cpnhr_h"`, `"Eurostat_apro_mt_ls_r"`,
  `"Eurostat_ef_lsk_poultry"`, `"JRC_subnational_crops"`) default to
  `"observed"`.

- When `use_value_flags = TRUE`, Eurostat rows carrying `value_flag`
  observation codes `"e"` or `"f"` (estimated or forecast per Eurostat
  `CL_OBS_STATUS`) and JRC rows carrying `calculated_value`,
  `calculated_region`, or `calculated_crop` flags refine `"observed"`
  baseline rows to `"reconstructed"`.

- `"admin-stats-latam"` crop rows default to `"reconstructed"` because
  all in-scope upstream Latin American crop rows come from
  `lane == "legacy_balanced"`. `"admin-stats-latam"` livestock rows
  default to `"unknown"` when no `lane` column is present, because the
  upstream panel mixes observational and `legacy_balanced` head counts
  while the family pin drops `lane`. Supplying a `lane` column or an
  explicit `rules` override resolves them directly.

- Any source absent from `rules` and carrying no `lane` is classified as
  `"unknown"` and surfaced in `unclassified_sources`; it is never
  defaulted to `"observed"`.

Classification priority per row is: missing or empty `source`
(`"unknown"`), then exact `(source, domain)` and `(source, "all")` user
overrides in `rules`, then row-level `lane` when present and non-missing
(`"observational"` -\> `"observed"`; `"legacy_balanced"`, `"balanced"`,
`"interpolated"`, `"reconstructed"` -\> `"reconstructed"`; any other
lane -\> `"unknown"`), then built-in default rules, and finally
`"unknown"` (`"not_in_rules"`).

## Usage

``` r
diagnose_admin_treatment(admin_shares, rules = NULL, use_value_flags = TRUE)
```

## Arguments

- admin_shares:

  Data frame, tibble, or `data.table` of subnational administrative rows
  carrying at least `source` (character) and `year` (numeric or
  integer). Optional columns used when present include
  `treatment_value`, `polity_code`, `reporting_polity_code`,
  `area_code`, `level_polity_code`, `source_native_id`,
  `source_native_unit_id`, `species_group`, `indicator_used`,
  `quantity`, `value`, `share`, `value_flag`, `tier`, `lane`,
  `calculated_value`, `calculated_region`, and `calculated_crop`. Caller
  `data.table` inputs are never modified in place.

- rules:

  Optional data frame overriding or extending the built-in source
  classification table. Must carry non-missing character `source` and
  `treatment_class` in `c("observed", "reconstructed", "unknown")`. May
  also carry `domain` in `c("all", "crop", "livestock")` (defaults to
  `"all"`) and `rule_basis` (character description, defaults to
  `"user_override"`). Duplicate `(source, domain)` pairs (matched case-
  and whitespace-insensitively on `source`) abort. Defaults to `NULL`.

- use_value_flags:

  Logical scalar; if `TRUE` (default), Eurostat `"e"`/`"f"` flags and
  JRC `calculated_*` flags refine `"observed"` baseline rows to
  `"reconstructed"`. Set to `FALSE` to inspect pure source-level
  classification without flag refinement.

## Value

A named list of five tibbles, each preserving restricted-input
provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md):

- `overall`: One-row summary of total rows, sources, polities, units,
  year span, polity-years, stamped `treatment_value` status and counts,
  rule-classified counts and shares, stamp-versus-rule reconciliation
  buckets, shares-only row count, active `polity_key_col`, and logical
  `rows_conserved` verifying all row-conservation identities.

- `by_source`: Per-source summary with row counts, crop versus livestock
  counts, polity/unit counts, year span, stamped status, rule-classified
  counts and shares, and stamp-versus-rule agreement buckets.

- `by_polity`: Per-polity summary keyed on `polity_key` (preferring
  `polity_code`, then `reporting_polity_code`, then `area_code`, then
  `level_polity_code`, preserving `NA` visibly so row totals always
  conserve).

- `unclassified_sources`: Per-`(source, domain, unclassified_reason)`
  breakdown of all rows classified as `"unknown"`, conserving
  `sum(n_rows) == overall$n_classified_unknown`.

- `rules`: The effective classification rule table (`source`, `domain`,
  `treatment_class`, `rule_origin`, `rule_basis`) applied in this run.

## See also

[`read_admin_shares()`](https://eduaguilera.github.io/whep/reference/read_admin_shares.md),
[`admin_shares_schema()`](https://eduaguilera.github.io/whep/reference/admin_shares_schema.md),
[`resolve_admin_shares()`](https://eduaguilera.github.io/whep/reference/resolve_admin_shares.md),
[`diagnose_admin_livestock_drops()`](https://eduaguilera.github.io/whep/reference/diagnose_admin_livestock_drops.md)

## Examples

``` r
shares <- tibble::tribble(
  ~area_code, ~year, ~source,                       ~species_group,
  ~indicator_used,   ~value,  ~share, ~treatment_value, ~value_flag,
  110L,       2000L, "admin-stats-japan",           NA_character_,
  "area_harvested",  134900,  NA,     NA_character_,    NA_character_,
  19L,        2023L, "admin-stats-latam",           NA_character_,
  "area_harvested",  NA,      0.79,   NA_character_,    NA_character_,
  19L,        2020L, "admin-stats-latam",           "cattle_dairy",
  "head_count",      NA,      0.41,   NA_character_,    NA_character_,
  68L,        2020L, "Eurostat_apro_cpshr",         NA_character_,
  "area_harvested",  5200,    NA,     NA_character_,    "e"
)
diag <- diagnose_admin_treatment(shares)
diag$overall[, c(
  "n_rows",
  "treatment_status",
  "n_classified_observed",
  "n_classified_reconstructed",
  "n_classified_unknown",
  "rows_conserved"
)]
#> # A tibble: 1 × 6
#>   n_rows treatment_status n_classified_observed n_classified_reconstructed
#>    <int> <chr>                            <int>                      <int>
#> 1      4 all_na                               1                          2
#> # ℹ 2 more variables: n_classified_unknown <int>, rows_conserved <lgl>
diag$unclassified_sources[, c("source", "domain", "unclassified_reason")]
#> # A tibble: 1 × 3
#>   source            domain    unclassified_reason
#>   <chr>             <chr>     <chr>              
#> 1 admin-stats-latam livestock rule_marked_unknown
```

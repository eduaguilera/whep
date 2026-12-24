# External inputs

The information needed for accessing external datasets used as inputs in
our modeling.

## Usage

``` r
whep_inputs
```

## Format

A tibble where each row corresponds to one external input dataset. It
contains the following columns:

- `alias`: An internal name used to refer to this dataset, which is the
  expected name when trying to get the dataset with
  [`whep_read_file()`](https://eduaguilera.github.io/whep/reference/whep_read_file.md).

- `board_url`: The public static URL where the data is found, following
  the concept of a *board* from the
  [`pins`](https://pins.rstudio.com/index.html) package, which is what
  we use for storing these input datasets. For a restricted row it is a
  path relative to the restricted board,
  `restricted:<folder>/_pins.yaml`, so no personal address enters the
  registry.

- `version`: The specific version of the dataset, as defined by the
  `pins` package. The version is a string similar to
  `"20250714T123343Z-114b5"`. This version is the one used by default if
  no `version` is specified when calling
  [`whep_read_file()`](https://eduaguilera.github.io/whep/reference/whep_read_file.md).
  If you want to use a different one, you can find the available
  versions of a file by using
  [`whep_list_file_versions()`](https://eduaguilera.github.io/whep/reference/whep_list_file_versions.md).

- `access`: `"public"`, or `"restricted"` for licensed or confidential
  data read from a private board with per-user credentials. See
  [`whep_data_access_status()`](https://eduaguilera.github.io/whep/reference/whep_data_access_status.md).

- `public_alternative`: for a restricted row, the public alias suggested
  instead when restricted access is unavailable, or `NA`. It is advice
  in error messages only; nothing is ever read in its place.

## Source

Created by the package authors.

## Historical trade pins

`historical-trade-exports` (`20260325T121518Z-d548c`, 105,688 rows,
1746–1961) and `historical-trade-imports` (`20260325T121523Z-72a63`,
145,517 rows, 1816–1961; 251,205 rows combined) are the sole pre-1961
trade inputs read by
[`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md).
They were uploaded on 2026-03-25 from `total_exports.csv` and
`total_imports.csv` (resorted by `year` into CSV and Parquet without a
pin `description`; whep#1329).

A forensic reconciliation against local project archives (whep#1329)
traces them to a multi-source pre-FAO compilation combined with a 1961
FAOSTAT layer:

- **1961 layer (54,417 rows):** 54,209 rows (99.62%) match the cached
  `faostat-trade` pin (`Unit == "t"`) to `< 1e-6` with zero
  discrepancies (including `BEL`, `CZH` and `RUS` mapped to FAO areas
  15, 51 and 228). The remaining 208 rows are all `item_code == 631`
  ("Ice and snow"), absent from the current `faostat-trade` pin.

- **Pre-1961 layer (196,788 rows):** 99.84% of rows reconcile to six
  upstream families in the sister `data-agriculture_historical` archive
  and IIA extraction snapshots:

  1.  *Europe Historical Trade* (`dataset_europe_juan.xlsx`;
      Infante-Amate, Gonzalez de Molina, Aguilera and Vila): 83,105
      value matches plus 1,535 key-only rows (43.01%), truncated via
      `floor(tonnes / 1000)`. Carries the exact 2,741 `BEL-LUX` rows,
      the unresolved placeholder reporter rows, and all 108 `2790`
      ("Meal, fish") rows.

  2.  *LatAm Historical Trade* (`FAOLatinoamerica.xlsx`; Infante-Amate,
      Urrego-Mesa, Badia-Miro and Aguilera; also includes USA and CAN
      1900–1960): 42,048 value matches plus 854 key-only rows (21.80%),
      mostly `floor(tonnes / 1000)`.

  3.  *IIA Yearbooks* (`iia_1909_21`, `iia_1925_26`, `iia_1933_34`):
      22,018 value matches, 3,104 key-only rows, and 19,891 additional
      rows inside the 1909–1925 and 1930–1933 IIA windows (22.87%),
      including fertilizer/pesticide codes `3001`–`3032` (all stopping
      in 1933) and `1000 Heads` live-animal rows. The `iia_1929_30`
      (1926–1929) and `iia_1938_39` (1934–1938) yearbooks are absent.

  4.  *USA Direct Trade*
      (`USA_DIRECT_TRADE_{EXPORTS,IMPORTS}_1850_1960`, comprising
      `ASCN1850`–`1869`, `1878`/`1887`/`1892`/`1902` Statistical
      Abstracts, `HSCT_1910`, and a 1900–1960 `"FAOdataset"` table): all
      7,793 non-empty 1900–1960 rows match pin keys, plus 12,035
      remaining USA rows (6.12%).

  5.  *UK `GBR` 1840–1938* (8,646 remaining rows, 4.39%): item start and
      end years follow the 14-year *UK Statistical Abstract* volume
      boundaries (1840, 1854, 1868, 1882, 1896, 1910, 1924, 1938) and
      exclusively carry custom SITC-like codes `>= 6000` plus unmapped
      fish codes `2764` and `2782`.

  6.  *Mitchell IHS* (3,230 waterfall value matches, 1.64%; 6,236 total
      key hits across all items), covering Caribbean and tropical sugar
      exports under `item_code == 164` (`GLP`, `MTQ`, `BRA`, `GUY`
      1826–1960, `JAM`, `BRB`, `TTO`, `PER`, `CUB`, `DOM`, `IDN`, `MUS`)
      plus cotton, coffee, butter and cacao series.

Three upstream compilation defects are verified in these pins:

- **Spanish decimal-comma stripping (whep#1117):** 4,316 of 6,744
  comma-decimal rows in the USA `"FAOdataset"` block (1900–1960) and 748
  Mitchell IHS rows had their decimal separator stripped as a thousands
  separator, inflating one-decimal values by x10 while integer rows and
  1,935 floored `FAOLatinoamerica.xlsx` USA rows stayed at 1x.

- **USA item 831 ("Tobacco products nes", whep#1085):** stacks an
  upstream unit/quantity error already present in `"Tobacco."`
  (`11513,6` under `"1000 MT"` for 1951) with decimal-comma stripping
  (`115136`).

- **Pre-1900 USA double-counting:** where `ASCN`/`statab` and
  `HSCT_1910` overlap in `USA_DIRECT_TRADE_EXPORTS`, both series were
  summed into one row (x2 on verified 1868 cotton/tobacco and 1875
  wheat/tobacco rows).

**Unverified external lineage (whep#1329):** no producer script
generating `total_exports.csv` or `total_imports.csv` exists in `whep`,
`whep_inputs`, `Global`, or `data-agriculture_historical`. Exact raw
file bytes for `GBR` 1840–1938, the `GUY` 1746–1804 sugar prefix (36
rows), `CAN`/`USA` forest products in `"1000 tons"` /
`"1000 million feet"` (152 rows), the true upstream unit of USA
`"Tobacco."`, 193 residual pre-1961 rows (0.10%), and 208 1961
`Ice and snow` rows remain unverified. Rebuilding these pins from an
audited producer script is tracked in whep#1329.

## Frozen predecessor-pipeline references

Four aliases in `whep_inputs` are not outputs of this package:
`primary_prod`, `commodity_balance_sheet`, `processing_coefs` and
`feed_intake`. They are the 2025-07-14 snapshot of the predecessor
R-script pipeline this package replaced, kept frozen so
`inst/scripts/compare_global_whep.R` can benchmark `whep` against it. No
package function reads them, their schema is the old one (CamelCase,
name-keyed, no polity columns) and they stop in 2021, so reading one
warns.

Their numbers are not what current code produces, so they are
references, not substitutes. `primary_prod` (2,443,516 rows, 1961–2021)
against a fresh
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
over the same 2015–2021 window:

- The pin has no `slaughtered_heads` row in any of its years; the build
  emits 12,195 over 2015–2021. Three `item_prod` codes are pin-only
  (378, 773, 1163; 1,332 rows) and three appear in no pin year at all
  (1051, and the modelled grassland items 3001 and 3002).

- 317,587 rows against the build's 328,242 for the window, a 3.2%
  shortfall.

- Its 2020–2021 fodder harvested area is carried forward from 2019 —
  85.93 Mha in each year, 468 country-item series over 96 areas, equal
  to 2019 to the last digit — where the build emits no fodder row at all
  after 2019, because `eu-agridb-fodder` stops in 2019,
  `faostat-production-old` in 2013, and `faostat-production` carries
  none of the 16 fodder items.

- Even in a year both cover they disagree: 2019 fodder harvested area is
  85.93 Mha in the pin against 90.42 Mha from the build.

Build the current series with the matching `build_*()` or `get_*()`
function instead.

## The batch pin on the build path

Two further aliases were published in that same 2025-07-14 batch —
`crop_residues` and `bilateral_trade`, alongside the four above, between
12:33:43Z and 12:33:50Z. Unlike the four, these two are read on the
default build path, which is why no warning is attached to them: every
commodity balance build reads them, so a warning at the read is noise
rather than information. `bilateral_trade` has since been regenerated by
this package (#1122), so `crop_residues` is the only one still
registered at its 2025-07-14 version.

They did **not** share a provenance despite sharing a timestamp. Each
was established separately (#1054), because the timestamp alone
establishes nothing.

### `crop_residues` is predecessor output

Read by
[`get_primary_residues()`](https://eduaguilera.github.io/whep/reference/get_primary_residues.md),
and from there by
[`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md).
All 475,688 of its `Product` rows equal the `primary_prod` pin's
`tonnes` values exactly — no key unmatched on either side, no value
differing at a relative tolerance of 1e-6 — so it is a downstream
artifact of the same predecessor run, carrying that run's production
series into the commodity balance.

Its residue quantities are those production numbers times a
residue-to-product ratio that varies by year, and times a **recovery
rate**: the pin holds the residue the predecessor recovered from the
field, not the residue produced (#1195). The predecessor's code
(`Global/R/crop_npp.r`, then `afsetools::residue_use()`) writes each row
as

`product * kg_residue_kg_product_FM * HI_changes(region, year) * residue_dm_product_dm(region, category) / residue_dm_product_dm("West Europe", category) * recovery_rates(region, category)`,

with region and category keyed as in `residue_recovery.csv`. Rebuilt
from the predecessor's own coefficient tables, that formula reproduces
all 425,934 pin rows whose region it can key, at a relative tolerance of
1e-6. The year variation is `HI_changes` alone: a harvest-index change
factor per region, given at eight anchor years from 1910 to 2000, linear
in between and flat after 2000 (East Europe 1.10 in 1962 to 1.00 in
2000), which the predecessor attributes to Krausmann et al. (2013),
*PNAS* 110:10324, Table M2 (assumed, unverified). It is a regional
historical adjustment, not a yield response, and after 2000 the ratio of
every region and category is constant. That is why
`biomass_coefs$kg_residue_kg_product_FM` alone reproduces only 3,189 of
the 472,790 comparable keys. Of the 33,411 keys that carry a residue of
exactly 0, 30,620 are cells whose recovery rate is 0 (fodder crops in
seven of the eight regions; roots and tubers, cassava, sugar beet and
dry beans in West Europe and in North America and Oceania) and 1,919 are
crops whose `biomass_coefs` ratio is 0.

WHEP ships the recovery rate and the regional ratio the predecessor used
(both equal in all 160 cells), but not the `HI_changes` table. So
[`get_primary_residues()`](https://eduaguilera.github.io/whep/reference/get_primary_residues.md)
undoes the recovery exactly, dividing by the same rate, but cannot
recompute the predecessor's residue from production. It then re-keys the
regional ratio on Wirsenius's own region membership, and estimates
cereal residue (#1448), and that of the non-cereal crops with their own
IPCC Table 11.2 line (#1518), from the pin's production and harvested
area instead of reading it.

It is not a small input. The pin holds 7.63 Gt of recovered residue for
2010 (Straw 3.60 Gt, Other crop residues 2.49 Gt, Firewood 1.54 Gt) and
327.7 Gt over 1961–2021, which
[`get_primary_residues()`](https://eduaguilera.github.io/whep/reference/get_primary_residues.md)
turns into 7.64 Gt (Straw 3.92 Gt, Other crop residues 2.82 Gt, Firewood
0.90 Gt) and 366 Gt of residue produced. 3,998 of its 249,095 output
rows carry `NA` polity columns because the pin is name-keyed.

Driving the same residue model off a fresh
[`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
would move those numbers. Measured for 2010 at (`area_code`,
`item_prod`): 1.958 Gt of current production sits on 6,425 keys the pin
never sees (809 Mt of it primary crops, including the modelled
temporary-grassland item), 64.8 Mt on 296 keys is pin-only, and of the
8,010 shared keys 538 disagree, putting 1.102 Gt — 11.01% of the pin's
shared-key mass — more than 1% apart. The largest class is rice, 673.9
Mt in the pin against 463.3 Mt fresh, a ratio of 0.6876: current code
puts rice on a milled-equivalent basis while the pin's is paddy, which
is a basis difference rather than an error, since straw scales with the
field crop. The second is fodder, where the current build is close to
twice the pin on every forage and silage item, the pin predating that
work. Replacing the pin therefore means choosing a residue model, which
is a science decision and not a refresh. For cereals that model is
chosen by `get_primary_residues(cereal_residue = )`, and for the
non-cereals with an IPCC line by `non_cereal_residue =`; both still run
on the pin's production.

### `bilateral_trade` is built by [`build_detailed_trade()`](https://eduaguilera.github.io/whep/reference/build_detailed_trade.md)

Read by
[`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md)
and by the live-animal branch of
[`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md).
The registered version, `20261001T135651Z-ca7b3`, is
[`build_detailed_trade()`](https://eduaguilera.github.io/whep/reference/build_detailed_trade.md)'s
output verbatim, with its defaults and `extend_time = FALSE`, run on the
`faostat-trade-bilateral` pin `20260407T095142Z-b3f81` (#1122):
10,038,220 rows over 1986–2021, polity-keyed, carrying 64,450,133,319
tonnes and 87,840,869,640 head.

The 2025-07-14 version it replaces, `20250714T123347Z-2c392`, held the
same FAOSTAT Detailed Trade Matrix values in the predecessor pipeline's
name-keyed schema — against the raw pin over 2010, all 296,642 shared
`tonnes` keys and all 5,102 shared `Head` keys agree exactly — but
without FAOSTAT's `1000 Head` rows: 76,141,882 thousand head of live
broiler chicken, turkey, duck, rabbit and goose trade over 1986–2021,
which PR \#1113 recovered in the producer. The regenerated pin carries
7.50x its 11,707,083,640 head and 22.5% less than its 83,147,095,412
tonnes, all of that tonnage difference in CBS items 5001-5003, which no
commodity balance carries: item 1293's unbacked tonnage, screened by
`method_unbacked_quantity` (#1023), and three CBS names with no
`item_cbs_code`. On the tonnes that do reach a trade matrix the two
versions differ by 0.056%.

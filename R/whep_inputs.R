#' External inputs
#'
#' The information needed for accessing external datasets used as inputs
#' in our modeling.
#'
#' @format
#' A tibble where each row corresponds to one external input dataset.
#' It contains the following columns:
#' - `alias`: An internal name used to refer to this dataset, which is the
#'   expected name when trying to get the dataset with `whep_read_file()`.
#' - `board_url`: The public static URL where the data is found, following
#'   the concept of a _board_ from the
#'   [`pins`](https://pins.rstudio.com/index.html) package, which is what we
#'   use for storing these input datasets. For a restricted row it is a path
#'   relative to the restricted board, `restricted:<folder>/_pins.yaml`, so
#'   no personal address enters the registry.
#' - `version`: The specific version of the dataset, as defined by the `pins`
#'   package. The version is a string similar to `"20250714T123343Z-114b5"`.
#'   This version is the one used by default if no `version` is specified when
#'   calling `whep_read_file()`. If you want to use a different one, you can
#'   find the available versions of a file by using `whep_list_file_versions()`.
#' - `access`: `"public"`, or `"restricted"` for licensed or confidential
#'   data read from a private board with per-user credentials. See
#'   [whep_data_access_status()].
#' - `public_alternative`: for a restricted row, the public alias suggested
#'   instead when restricted access is unavailable, or `NA`. It is advice in
#'   error messages only; nothing is ever read in its place.
#'
#' @inheritSection whep_read_file Frozen predecessor-pipeline references
#' @inheritSection whep_read_file The batch pin on the build path
#'
#' @section Historical trade pins:
#' `historical-trade-exports` (`20260325T121518Z-d548c`, 105,688 rows,
#' 1746--1961) and `historical-trade-imports` (`20260325T121523Z-72a63`,
#' 145,517 rows, 1816--1961; 251,205 rows combined) are the sole pre-1961
#' trade inputs read by [build_commodity_balances()]. They were uploaded on
#' 2026-03-25 from `total_exports.csv` and `total_imports.csv` (resorted by
#' `year` into CSV and Parquet without a pin `description`; whep#1329).
#'
#' A forensic reconciliation against local project archives (whep#1329) traces
#' them to a multi-source pre-FAO compilation combined with a 1961 FAOSTAT
#' layer:
#'
#' - **1961 layer (54,417 rows):** 54,209 rows (99.62%) match the cached
#'   `faostat-trade` pin (`Unit == "t"`) to `< 1e-6` with zero discrepancies
#'   (including `BEL`, `CZH` and `RUS` mapped to FAO areas 15, 51 and 228).
#'   The remaining 208 rows are all `item_code == 631` ("Ice and snow"),
#'   absent from the current `faostat-trade` pin.
#' - **Pre-1961 layer (196,788 rows):** 99.84% of rows reconcile to six
#'   upstream families in the sister `data-agriculture_historical` archive and
#'   IIA extraction snapshots:
#'   1. *Europe Historical Trade* (`dataset_europe_juan.xlsx`; Infante-Amate,
#'      Gonzalez de Molina, Aguilera and Vila): 83,105 value matches plus
#'      1,535 key-only rows (43.01%), truncated via `floor(tonnes / 1000)`.
#'      Carries the exact 2,741 `BEL-LUX` rows, the unresolved placeholder
#'      reporter rows, and all 108 `2790` ("Meal, fish") rows.
#'   2. *LatAm Historical Trade* (`FAOLatinoamerica.xlsx`; Infante-Amate,
#'      Urrego-Mesa, Badia-Miro and Aguilera; also includes USA and CAN
#'      1900--1960): 42,048 value matches plus 854 key-only rows (21.80%),
#'      mostly `floor(tonnes / 1000)`.
#'   3. *IIA Yearbooks* (`iia_1909_21`, `iia_1925_26`, `iia_1933_34`): 22,018
#'      value matches, 3,104 key-only rows, and 19,891 additional rows inside
#'      the 1909--1925 and 1930--1933 IIA windows (22.87%), including
#'      fertilizer/pesticide codes `3001`--`3032` (all stopping in 1933) and
#'      `1000 Heads` live-animal rows. The `iia_1929_30` (1926--1929) and
#'      `iia_1938_39` (1934--1938) yearbooks are absent.
#'   4. *USA Direct Trade* (`USA_DIRECT_TRADE_{EXPORTS,IMPORTS}_1850_1960`,
#'      comprising `ASCN1850`--`1869`, `1878`/`1887`/`1892`/`1902` Statistical
#'      Abstracts, `HSCT_1910`, and a 1900--1960 `"FAOdataset"` table): all
#'      7,793 non-empty 1900--1960 rows match pin keys, plus 12,035 remaining
#'      USA rows (6.12%).
#'   5. *UK `GBR` 1840--1938* (8,646 remaining rows, 4.39%): item start and
#'      end years follow the 14-year *UK Statistical Abstract* volume
#'      boundaries (1840, 1854, 1868, 1882, 1896, 1910, 1924, 1938) and
#'      exclusively carry custom SITC-like codes `>= 6000` plus unmapped fish
#'      codes `2764` and `2782`.
#'   6. *Mitchell IHS* (3,230 waterfall value matches, 1.64%; 6,236 total key
#'      hits across all items), covering Caribbean and tropical sugar exports
#'      under `item_code == 164` (`GLP`, `MTQ`, `BRA`, `GUY` 1826--1960,
#'      `JAM`, `BRB`, `TTO`, `PER`, `CUB`, `DOM`, `IDN`, `MUS`) plus cotton,
#'      coffee, butter and cacao series.
#'
#' Three upstream compilation defects are verified in these pins:
#'
#' - **Spanish decimal-comma stripping (whep#1117):** 4,316 of 6,744
#'   comma-decimal rows in the USA `"FAOdataset"` block (1900--1960) and 748
#'   Mitchell IHS rows had their decimal separator stripped as a thousands
#'   separator, inflating one-decimal values by x10 while integer rows and
#'   1,935 floored `FAOLatinoamerica.xlsx` USA rows stayed at 1x.
#' - **USA item 831 ("Tobacco products nes", whep#1085):** stacks an upstream
#'   unit/quantity error already present in `"Tobacco."` (`11513,6` under
#'   `"1000 MT"` for 1951) with decimal-comma stripping (`115136`).
#' - **Pre-1900 USA double-counting:** where `ASCN`/`statab` and `HSCT_1910`
#'   overlap in `USA_DIRECT_TRADE_EXPORTS`, both series were summed into one
#'   row (x2 on verified 1868 cotton/tobacco and 1875 wheat/tobacco rows).
#'
#' **Unverified external lineage (whep#1329):** no producer script generating
#' `total_exports.csv` or `total_imports.csv` exists in `whep`, `whep_inputs`,
#' `Global`, or `data-agriculture_historical`. Exact raw file bytes for `GBR`
#' 1840--1938, the `GUY` 1746--1804 sugar prefix (36 rows), `CAN`/`USA` forest
#' products in `"1000 tons"` / `"1000 million feet"` (152 rows), the true
#' upstream unit of USA `"Tobacco."`, 193 residual pre-1961 rows (0.10%), and
#' 208 1961 `Ice and snow` rows remain unverified. Rebuilding these pins from
#' an audited producer script is tracked in whep#1329.
#'
#' @source Created by the package authors.
"whep_inputs"

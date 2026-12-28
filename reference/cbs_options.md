# Configure commodity balance sheet policy options

Groups the policy and methodology switches for
[`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md)
into a validated options object so callers pass one structured argument
instead of 21 individual flags.

## Usage

``` r
cbs_options(
  trade_recovery = .cbs_trade_recovery_choices(),
  trade_zero = .cbs_trade_zero_choices(),
  share_overflow = .cbs_share_overflow_choices(),
  negative_supply = .cbs_negative_supply_choices(),
  hist_trade_scale = .hist_trade_scale_choices(),
  export_share_overflow = .cbs_export_overflow_choices(),
  export_share_basis = .cbs_export_basis_choices(),
  seed_backcast = .cbs_seed_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices(),
  unmatched_processing = .cbs_unmatched_proc_choices(),
  silk_basis = .silk_basis_choices(),
  silk_duplicate_use = .silk_duplicate_use_choices(),
  tobacco_leaf_use = .tobacco_leaf_use_choices(),
  fbs_trade_basis = .fbs_trade_basis_choices(),
  residue_backcast = .cbs_residue_backcast_choices(),
  method_cbs_account = c("source", "balance_residual"),
  method_balance = .cbs_method_balance_choices(),
  backcast_method = .cbs_backcast_method_choices(),
  combine_mode = .cbs_combine_mode_choices(),
  reconcile_mirror = FALSE,
  include_uncertainty = FALSE
)
```

## Arguments

- trade_recovery:

  One of `"byproduct_residual"` (default), `"pass_through"`,
  `"net_import"` or `"none"`, selecting what happens to a traded item
  the CBS has no row for. The trade record is joined onto the CBS, so it
  can only fill a row that already exists; `"none"` keeps that, the
  behaviour before whep#762, and an area whose balance sheet omits an
  item it imports loses that supply outright. The others first create
  the missing rows from the trade record, restricted to
  tonnes-denominated items (live-animal trade is in heads and arrives
  through
  [`get_livestock_cbs()`](https://eduaguilera.github.io/whep/reference/get_livestock_cbs.md))
  and to areas the CBS already covers in that year. A created row has no
  production and no stock change, so its domestic supply is its net
  import, split over the destinies by the item's world-average shares –
  the fallback every CBS key with no destiny of its own takes. They
  differ only on a net exporter, whose export exceeds its import and so
  has nothing to come from: `"pass_through"` creates the row with the
  export capped at the import (the rule FABIO applies to the rows it
  creates from trade), and `"net_import"` does not create it.
  `"byproduct_residual"` is `"pass_through"` except for Meat Meal
  (2112), a rendering by-product WHEP has no production source for once
  FAOSTAT's balance for it ends in 2013: its full export is kept,
  export-only keys included, and the balance imputes production as
  export minus import, the residual rule FAOSTAT-era Meat Meal rows
  already get (whep#1450). Measured on a 2011-2015 build, that adds 2.29
  Mt of Meat Meal production and export at 2014 (43 areas) and 2.51 Mt
  at 2015 against `"pass_through"`, and moves no other key. **Recovery
  moves published values.** Measured on a 2005-2015 build at 2010,
  `"net_import"` adds 1,038 keys and raises world imports by 8.72 Mt
  (0.57%), exports by 1.83 Mt and food by 3.07 Mt (0.07%). Protein
  supply rises from 28 to 63 g/cap/day in Singapore, 31 to 72 in Bahrain
  and 69 to 116 in Qatar, the first two leaving the "Under" nourishment
  class and Qatar moving to "Over"; FAOSTAT's own balance sheets, which
  cover Bahrain and Qatar only from 2019, give 105-112 and 111-114.
  Spain and the USA do not move. `"pass_through"` adds the net exporters
  on top: 68 more keys at 2010, raising world imports and exports by a
  further 1.04 Mt each, while the 2.16 Mt the record exports beyond
  those imports (1.76 Mt of it Meat Meal, whep#1450) is dropped. It
  moves no food supply: the largest change in protein supply against
  `"net_import"` is 0.0003 g/cap/day.
  [`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md),
  [`get_processing_coefs()`](https://eduaguilera.github.io/whep/reference/get_processing_coefs.md)
  and
  [`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md)
  take the same argument and pass it into the shared build chain, each
  method under its own cache slot, so a downstream build can be run
  either way. A created row names the trade dataset that supplied it in
  `source` (`"FAOSTAT_trade"` or `"FishStat_trade"`) with that record's
  `fao_flag`, `NA` where the record has none; an export capped at its
  import is no longer the record's number, so its `source` carries a
  `"_capped_at_import"` suffix and its `fao_flag` is `NA`.

- trade_zero:

  One of `"prefer_record"` (default) or `"keep"`, selecting what happens
  when the CBS carries a **zero** import or export and the trade record
  for the same `(year, area_code, item_cbs_code)` carries a positive
  quantity. The trade record is filled in with
  [`dplyr::coalesce()`](https://dplyr.tidyverse.org/reference/coalesce.html),
  which replaces only a missing value, so the zero used to stand and the
  trade was discarded. `"prefer_record"` takes the positive trade
  quantity instead, because such a zero is not an observation: measured
  at 2010, every one of them carries FAO flag `"I"` (imputed) or the
  legacy `"S"` (standardized), and neither food-balance vintage carries
  a single official `"A"` on a trade row. A non-zero CBS value is never
  overwritten and a zero trade record never overwrites anything, so the
  fill can only add trade. `"keep"` restores the pre-whep#866 behaviour.
  **The default moves published values** — at 2010 it raises 4,493
  import keys by 9.70 Mt and 3,771 export keys by 10.27 Mt, moving
  26,538 published rows over 180 areas; see `NEWS.md`. The conflict
  count is reported by every build under either setting.

- share_overflow:

  One of `"report"` (default), `"clamp"`, `"drop"` or `"abort"`,
  selecting what happens when a pre-1962 destiny share exceeds 1 – a
  destiny larger than the `domestic_supply` it is apportioned from
  (whep#980). Measured on a real 1950–1965 build (`c1ba4fd0`, 211,236
  wide rows), 107 shares exceed 1: 89 at the 1961 FAOSTAT anchor
  (`other_uses` 70, `food` 15, `feed` 4, `processing` 0; total excess
  648.0 kt) and 18 structural `processing_primary` hops rows over
  1950–1960 (excess 57.0 kt). The cause is not this arithmetic: all 89
  non-structural rows match raw 1961 FAOSTAT balances not closing
  (chiefly non-food Commodity Balances items – tobacco, hides and skins,
  silk, wool and fibres – which no better-ranked source overwrites), and
  the 18 hops rows copy whole production into `processing_primary` in
  net-exporting years – a trade ratio rather than an apportionment, so
  `"clamp"` and `"drop"` skip structural rows, `"abort"` aborts only
  when non-structural rows exist, and the warning names that subset
  separately. `"report"` keeps every value as measured and only warns,
  so it **moves no published value**; it names the count, the split by
  destiny and the three largest. `"clamp"` caps non-structural shares at
  1, `"drop"` sets them to `NA` and masks violating anchors from
  `.fill_with_proxies()` before restoring the observed anchor values,
  and `"abort"` refuses to build. Because Step 7 (`.cbs_impute_trade()`)
  runs before Step 8 (`.cbs_fill_destinies()`) and lifts
  `domestic_supply` (or adjusts `stock_variation` / trade) to match
  `sum(destinies)`, an inflated share does not simply cancel during
  normalisation. Under the current defaults
  (`negative_supply = "floor"`, `hist_trade_scale = "correct"`), no
  published row carries a destiny above its supply or a negative use
  under any setting, and every difference between settings sits at
  1950–1960. Against `"report"`, `"clamp"` moves 1,422 published rows
  (`domestic_supply` -1.992 Mt, `other_uses` -1.049 Mt, `food` -0.943
  Mt, `stock_variation` +1.064 Mt, `import` -0.717 Mt, `export` +0.211
  Mt) against 1950–1960 totals of 20,834 Mt `other_uses` and 15,250 Mt
  `food` (\<= 0.006%), and `"drop"` moves 9,630 published rows
  (`domestic_supply` -7.20 Mt, `other_uses` -4.25 Mt, `food` -5.58 Mt,
  `feed` +2.64 Mt, `stock_variation` +6.17 Mt) because zeroing pre-1961
  destinies shifts Step 7 trade imputation across all 89 keys before
  Step 8 refills normalised shares. The reporting default is the one
  that invents nothing.

- negative_supply:

  One of `"floor"` (default), `"report"` or `"abort"`, selecting what
  happens when a pre-1962 row has no observed `domestic_supply` and the
  `production + import - export` reconstruction that replaces it comes
  out below zero (whep#1065). Every destiny of such a row is apportioned
  from that supply, so a negative one makes every destiny negative –
  including `other_uses`, which is not a quantity that can be negative.

  Measured on a real 1950–1965 build, 151 rows reconstruct a negative
  supply totalling -1,015.70 Mt, all in 1950–1960. The cause is
  upstream: US tobacco 1951 carries a 117,504,000 t export against
  728,949 t of production, 115,136,000 t of it
  `historical-trade-exports` item 831 (whep#1085). With
  `hist_trade_scale = "drop"` the count falls to 83 rows worth -6.87 Mt,
  some of which a stock draw can describe.

  `"floor"` clamps the reconstruction at zero, the treatment an observed
  negative supply already receives, and so books the exported mass the
  supply cannot source as a stock withdrawal: `stock_variation` is
  recomputed downstream as
  `production + import - export - domestic_supply`. It leaves no
  negative mass anywhere in the published balance. `"report"` keeps the
  negative supply and its destinies as computed, which is what every
  build before this default did; against `"floor"` it moves 3,911 rows,
  all in 1950–1960, and the published balance then carries 1,155
  negative masses worth -1,164.2 Mt, 147 of them `other_uses` worth
  -883.94 Mt (-3.9% of the 1950–1965 net `other_uses` total of 22,749
  Mt), with `stock_variation` 916 Mt smaller in magnitude. `"abort"`
  refuses to build any range starting before 1961.

  Neither `"floor"` nor `"report"` makes a 97× export physical;
  `"floor"` is the default because it keeps every published use
  non-negative and puts the imbalance in the balancing item. Both stay
  visible: the build warns with the count, the total and the largest
  rows; the values WHEP estimated for such a key carry the `source`
  `"historical_fill_floored_supply"` (or
  `"historical_fill_negative_supply"` under `"report"`); and any
  negative mass that reaches the published balance, from this or any
  other cause, is reported by a separate warning of class
  `whep_negative_cbs_value`.

- hist_trade_scale:

  One of `"correct"` (default), `"report"`, `"drop"` or `"abort"`,
  selecting what happens when a pre-1961 row of the `historical-trade-*`
  pins carries a quantity no mass unit can express (whep#1085). The
  screen bounds a single reporter's flow by the largest **world** flow
  FAOSTAT records for the same trade item, summed over reporters, over
  the FAOSTAT years the build already reads — a measured bound, not a
  chosen cap, because world trade in these commodities grew through the
  twentieth century. Re-measured on the real pins at 1850–2023 for
  whep#1117, 1,693 rows exceed it, carrying 3,874.4 Mt, 21.0% of the
  pins' whole 18,455.4 Mt; a further 10,243 rows have no FAOSTAT
  reference and go unchecked. **97.2% of the flagged mass is the USA**,
  whose block over roughly 1900–1960 is inflated by a factor of ten,
  interleaved with correct values in the same series (cotton lint 767
  and raw sugar imports 162 alternate correct and ten-fold values year
  to year; whep#1117), and by far more on item 831, "Tobacco products
  nes", published at 115.1 Mt for 1951 — 159x the largest world flow of
  that item FAOSTAT has ever recorded and 32x the entire 1961 world
  tobacco crop. `"report"` keeps every value and only warns, so it
  **moves no published value** (verified: the screened read is
  [`identical()`](https://rdrr.io/r/base/identical.html) to the
  unscreened one); it names the count, the mass, the reporters and the
  three largest. `"drop"` removes the flagged rows, taking 3,874.2 Mt
  out of the historical trade input and with it the impossible pre-1962
  exports behind whep#1065's negative `domestic_supply`. `"abort"`
  refuses to build. There is deliberately no clamp: the defect is in the
  pin's producer and no conversion factor recovers the true value, so a
  clamped tonnage would be a fabricated one.

  `"correct"`, the default (a maintainer decision), judges each flagged
  row on its own evidence from the two pins and repairs only a proven
  ten-fold slip (whep#1117): a row is divided by 10 when that brings it
  within the world bound, when as published it exceeds the whole partner
  side of the pins (the opposite flow of every other reporter, same item
  and year) but divided by 10 does not, and when it sits one power of
  ten above the clean neighbours of its own series within 5 years (the
  window is assumed, unverified). A row no partner books, or still above
  the partner side after dividing by 10, is dropped as not a mass (item
  831's signature); every other flagged row is dropped as unexplained.
  No factor other than 10 is ever applied. Re-measured on current `main`
  against FAOSTAT 1961–2023 (the bound a 1850–2023 build uses), 1,659
  rows carrying 3,958.8 Mt are flagged: 175 rows (1,002.0 Mt as
  published, 100.2 Mt used) are divided by 10, 1,126 (2,662.3 Mt) are
  dropped as not a mass and 358 (294.5 Mt) as unexplained; 99.9% of the
  corrected mass is the USA. On a real 1950–1960 build it leaves the
  same 83 negative reconstructed supplies (-6.87 Mt) as `"drop"`,
  against 151 (-1,015.70 Mt) under `"report"`, while keeping 103.4 Mt of
  repaired trade that `"drop"` discards. The output of every setting
  that builds carries a `hist_trade_scale_log` attribute (absent with
  `.fixed_data`): one row per flagged pin row, with the published and
  the used value, the evidence (`world_max`, `mirror`, `neighbour`), the
  class and the action.

  The warning also carries a second, informational class: rows larger
  than any flow FAOSTAT records for the **same reporter**, item and
  element. That bound is far tighter — 19,375 pre-1961 rows carrying
  9,154.0 Mt, against the world bound's 1,693 — and it is what makes
  whep#1117's ten-fold block visible at all. USA raw sugar imports
  (item 162) are the clearest case: 37 rows, 35–43 Mt over 1955–1959
  against the pins' own 4.7 Mt at 1960 and FAOSTAT's 3.7 Mt at 1961, and
  **not one of them is above the world bound**, so today nothing reports
  them. It is **never dropped and never aborts**, under any setting,
  because it provably mixes two populations that no offline anchor
  separates: the pins' 1961 layer is FAOSTAT verbatim (all 18,531
  overlapping rows agree to machine precision), FAOSTAT itself starts in
  1961, so no pre-1961 row has a per-row anchor, and nineteenth-century
  Britain genuinely imported more flax fibre, cotton lint, linseed and
  cheese than modern Britain does. A ÷10 repair is a change to the pin's
  producer, not to this reader.

  **Verified upstream lineage and defects (whep#1329):** a forensic
  audit of the frozen `20260325` pins (`whep_inputs`, section
  *Historical trade pins*) traces 99.84% of pre-1961 rows to six
  upstream families (Europe Historical Trade, LatAm Historical Trade,
  IIA yearbooks `1909_21`/`1925_26`/`1933_34`, USA Direct Trade, UK
  1840–1938 Statistical Abstracts and Mitchell IHS) plus a 1961 FAOSTAT
  layer. It verifies that whep#1117's interleaved x10 USA block comes
  from stripping Spanish decimal commas on 4,316 of 6,744 comma-decimal
  rows in `USA_DIRECT_TRADE_{EXPORTS,IMPORTS}` (`"FAOdataset"`), while
  whep#1085's item 831 stacks an upstream unit error (`"Tobacco."` =
  `11513,6` in 1951; true upstream unit unverified) with the same comma
  stripping (`115136`). The original assembly script that built
  `total_exports.csv` and `total_imports.csv` remains unverified
  external lineage (see
  [whep_inputs](https://eduaguilera.github.io/whep/reference/whep_inputs.md)
  and whep#1329).

- export_share_overflow:

  One of `"report"` (default), `"drop"` or `"abort"`, selecting what
  happens when the global export share the second processed-products
  round apportions a new product with exceeds 1 (whep#1086). The share
  is world `export / (production + import)` for the `(year, item_cbs)`
  key, multiplied by a country's newly created processed production, so
  a share above 1 books more export than that country produced. Measured
  on a real 1950–1965 build, 77 of 2,012 keys exceed 1 and the largest
  is 443 (Soyabean Cake 1956) — but **none of them is applied**: every
  one is pre-1961 and the round emits rows from 1961 on only, so
  `"report"` and `"drop"` give identical output on that range. **That
  does not hold after 2013** (whep#1177). On a real 2011–2023 build, 60
  keys above 1 are applied, every one of them in 2014–2023 (oilseed
  cakes and molasses, up to 15.7 for Sesameseed Cake 2016): the round
  books 2,297 rows with a negative `domestic_supply`, -18.33 Mt in
  total, and the finished balance under `"report"` carries 2.4–4.4 Mt
  more `export` a year than under `"drop"`, 33.6 Mt over 2014–2023,
  which `"drop"` books mostly as `feed`. Of the 77, 50 have no world
  production in the denominator at all (the oils and cakes, whose
  production is what this round is about to create) and the other 27 are
  the `historical-trade-exports` defect of whep#1085. `"report"` keeps
  every share as measured and names the count, the largest, and how many
  are actually applied. `"drop"` sets a violating share to `NA`, which
  is booked as no export at all. `"abort"` refuses to build. There is
  deliberately no clamp, unlike `share_overflow`: a destiny cannot
  exceed the supply it is apportioned from, so 1 is a true bound there,
  while here the denominator is incomplete and capping at 1 would book a
  country's whole processed output as export. Those figures are for the
  step-4 denominator, `export_share_basis = "snapshot"`; on a 2014–2023
  build the default `"current"` leaves 2 shares above 1 (Abaca 2021,
  Fish, Liver Oil 2017) and applies neither.

- export_share_basis:

  One of `"current"` (default), `"processed"` or `"snapshot"`, selecting
  which world balance the second processed-products round reads its
  export share `export / (production + import)` off (whep#1143). The
  share is multiplied by a country's newly created processed production,
  so its denominator must contain that kind of production. `"current"`
  reads the balance the round runs on and adds its rows to: processed
  production from the first round, trade after imputation. It is also
  the self-consistent choice, since a share `E / S` leaves the world
  share unchanged once the round's own production and export are added.
  `"processed"` reads the same production with trade as read, before
  imputation. `"snapshot"` reads the balance before any processed
  production exists, which is what every build before whep#1143 did:
  wherever FAOSTAT reports no production of a processed product — all of
  them before 1961, and the new food balance sheets' oilseed cakes and
  molasses from 2014 — its denominator is world import alone.

  **The default moves published values**, at 2014–2023 almost entirely.
  Measured on real 2014–2023 and 1961–1965 builds of main after
  whep#1242 against `"snapshot"`: at 2014–2023, 16,526 rows change,
  world `export` falls 36.1 Mt summed over the ten years (42.8 Mt gross)
  and `domestic_supply` rises by the same, landing 29.3 Mt on `feed`;
  applied shares above 1 fall from 60 to 0 (largest 15.7, Sesameseed
  Cake 2016). World Sesameseed Cake export at 2020 goes from 466 kt to
  1.6 kt against 0.4 kt of world import, Oilseed Cakes, Other from 3.17
  Mt to 2.13 Mt against 1.85 Mt. The step-4 sheet carries no cake or
  molasses production there at all. At 1961–1965 the change is 13 kt
  gross. `"processed"` moves the same cakes (export -39.3 Mt at
  2014–2023) and differs from `"current"` only on items whose trade step
  7 alone supplies: DDGS (+2.37 Mt of export under `"current"`) and
  Sugarbeet pulp (+0.60 Mt), for which `"processed"` books no export at
  all. Production is identical under all three.

- seed_backcast:

  One of `"area_rate"` (default) or `"production_share"`, selecting what
  the pre-1962 seed back-cast reads its rate off and spends it on
  (whep#699). The fill carries a rate along the year axis: a rate is
  read from the years that report `seed`, interpolated and extrapolated
  into the years that do not, and multiplied back out. It yields tonnes
  only if the quantity it is spent on is the quantity it was divided by.

  `"area_rate"` is tonnes of seed per hectare harvested,
  `seed / area_ha` spent as `area_ha * seed_rate`, and is the default: a
  seeding rate is an agronomic quantity that holds while yields change,
  so it is the ratio worth carrying across decades. `"production_share"`
  is tonnes of seed per tonne of output, `seed / production` spent as
  `production * seed_rate`; it moves with yield, but reaches keys the
  production build gives no harvested area.

  **The default moves published values**, because the legacy code
  multiplied a per-hectare rate by production to yield `t x t/ha`.
  Before whep#699, that formula produced 38.62 Gt of pre-1962 `seed`,
  680.3 Mt in 1960, and 582
  [`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md)
  hits over 1950-1970 with 295 at the 1960-1961 seam. Re-measured on a
  full 1850-2023 build (commit `67341de7`, whep#1177) after Policy 10
  dissolved-federation LUH2 bridging and `ssm_proxy` backcasting
  restored pre-1961 coverage, `"area_rate"` gives 11.17 Gt of pre-1962
  `seed` across 134,390 positive keys. World seed is 123.6 Mt in 1960
  against 126.2 Mt in 1961, and
  [`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md)
  reports 182 hits over 1950-1970 with 7 at the 1960-1961 seam. Under
  `"production_share"`, pre-1962 `seed` is 7.72 Gt across 152,439 keys,
  world seed in 1960 is 123.4 Mt, and
  [`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md)
  reports 333 hits over 1950-1970 with 17 at the 1960-1961 seam. Zero
  post-1961 values differ between the two options.

- aggregate_proxy:

  One of `"member_sum"` (default) or `"none"`, selecting what Rest of
  World (area code 999) grows on in the pre-1962 back-cast (whep#724).
  Every other area grows its `food`, `other_uses` and `processing` on
  its own population and its `feed` on its own agricultural land. No
  ISO3 code names Rest of World, so no proxy reaches it directly. Its
  rows are crop residues from the `crop_residues` pin, which books all
  of FABIO's Rest-of-World members on one label.

  `"member_sum"` grows it on the summed population and agricultural land
  of those members, the territory its rows describe, and grows its
  residue along the summed crops of those members (see
  `residue_backcast`). `"none"` gives it no proxy, so its series starts
  in 1961.

  **The default moves published values**, for area 999 before 1961 only.
  Measured on a real 1955-1965 build with the default
  `residue_backcast`, 73 rows differ from `"none"` and no other value
  changes: 75.0 Mt of residue `production` and `domestic_supply` over
  1955-1960 (11.7 Mt in 1955, 13.3 Mt in 1960, then 21.2 Mt in 1961), of
  which 44.1 Mt is `other_uses` and 31.0 Mt `feed`. That raises world
  residue use by 0.44-0.46% in those years. The step at 1961 is the
  members' crops: six of the eleven report no production before 1961.
  Under `"none"` area 999 carries no rows before 1961.

- unmatched_processing:

  One of `"other_uses"` (default), `"processing"` or `"redistribute"`,
  selecting where a `processing` destiny goes when its item has no
  pathway in
  [cb_processing](https://eduaguilera.github.io/whep/reference/cb_processing.md),
  so no processed product exists for the mass to become (whep#781).
  Measured on a real 2010 build this is 15.92 Mt over 25 items, 10.10 Mt
  of it raw sugar.

  `"other_uses"` books it on `other_uses`, the destiny the processing
  shortfall of an item that *has* a pathway already goes to, and leaves
  `food`, `feed` and `export` as FAOSTAT reported them. `"processing"`
  keeps FAOSTAT's row as a terminal destiny; the balance still closes,
  but
  [`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md)
  folds processing that no product consumes into `food`.
  `"redistribute"` is the behaviour before whep#781: the mass is split
  pro rata over `food`, `feed`, `other_uses` and `export`.

  **The default moves published values.** Against `"redistribute"` at
  2010, world `food` falls 10.82 Mt, `feed` 0.56 Mt and `export` 3.05
  Mt, while `other_uses` rises 14.43 Mt and `domestic_supply` 3.05 Mt,
  because the export share had moved domestic processing out of the
  country. Food then sits within 0.6% of FAOSTAT's for every affected
  item but coconut oil, against 6.0% for raw sugar, 14.4% for cottonseed
  oil and 40.9% for ricebran oil before. Which destiny is right is open
  — see whep#781 — and a sourced pathway per item would supersede all
  three.

- silk_basis:

  One of `"cocoon"` (default), `"raw_silk"` or `"mixed"`, selecting the
  mass basis of the Silk balance from 2014 on (whep#1251). Silk is a
  FAOSTAT chain – reelable cocoons (1185) reeled into raw silk (1186),
  plus silk waste (1187) – that the non-food Commodity Balances report
  link by link, each in its own mass, and that WHEP maps onto one item.
  Summed unconverted, with the cocoons sent to reeling dropped as a
  chain transfer, the reeled cocoons were left as stock build-up: 267 kt
  of `stock_variation` against 536 kt of production at 2020, 391 kt
  against 517 kt at 2021, measured on a real 2019-2021 build.

  `"cocoon"` counts production once, as cocoons, books the cocoons
  reeled at FAO's own cocoon mass, and converts only the raw silk that
  crossed a border or a stock, dividing by a raw-silk extraction rate of
  0.16 – the midpoint of the 12-20% of fresh cocoon weight in Lee
  (1999), *Silk reeling and testing manual*, FAO Agricultural Services
  Bulletin 136; FAO's Technical Conversion Factors carry no silk entry.
  `"raw_silk"` is the same balance multiplied by that rate, so every
  Silk quantity depends on it. `"mixed"` keeps each link's own mass and
  books the reeled cocoons as `other_uses`, the convention of FAO's
  pre-2014 aggregate item 2747: the balance closes but raw silk is
  counted twice, once as the cocoons it was reeled from. Silk waste
  keeps its own mass under every setting.

  Measured at 2020 on that build, production is 443 / 71 / 536 kt
  (cocoon / raw_silk / mixed) and `stock_variation` -170 / -32 / -164
  kt, of which -157 kt was one FAOSTAT record under every setting: China
  mainland's 2020 cocoons are booked both as `Processed` and as
  `Other uses` (FAOSTAT's own `Residuals` is -156,938 t). Under every
  setting a cocoon `Other uses` that equals the row's `Processed`, where
  FAOSTAT's `Residuals` is minus that amount, is now dropped as a second
  booking (whep#1281); world Silk `stock_variation` at 2020 moves from
  -170 kt to -13 kt under `"cocoon"`. No non-Silk row moves. Years
  before 2014 come from the aggregated old Commodity Balances, which
  carry no link breakdown, and are unchanged, so under `"cocoon"` the
  2013-2014 seam steps by roughly the raw silk production.

- silk_duplicate_use:

  One of `"residual"` (default) or `"equal_only"`, selecting which silk
  cocoon uses from 2014 on are read as a second booking of the same
  cocoons (whep#1456). FAOSTAT's own balance of a cocoon record ends in
  a `Residuals` element; where it is minus one of the two uses,
  `Processed` or `Other uses`, FAOSTAT's balance closes on the other use
  alone. `"residual"` drops the use the residual cancels and keeps the
  one that closes the balance. `"equal_only"` drops it only when the two
  uses are equal (whep#1281) and otherwise leaves the record as
  published, so the cancelled use stays in Silk `other_uses` and the
  balance closes through a Silk stock withdrawal.

  In the pinned `faostat-cbs-new` the two differ for Viet Nam 2014-2015,
  whose 45,073 and 43,620 t processed exceed its 6,761 and 6,543 t of
  production, Indonesia 2015-2018 and Italy 2019 (also more processed
  than supplied), Afghanistan 2015-2018 (`Processed` dropped) and China
  mainland 2022-2023 (18,721 t of `Other uses` dropped on top of
  processing that already equals supply). Only Silk rows of those
  country-years move.

- tobacco_leaf_use:

  One of `"as_published"` (default) or `"one_to_one"`, selecting how the
  Tobacco balance from 2014 on treats leaf manufactured into products
  (whep#1390). The non-food Commodity Balances book the leaf (826) that
  goes into a factory as leaf `other_uses`, and the cigarettes, cigars
  and other manufactured tobacco (828, 829, 831) made from it are used
  or exported again. Their production is not booked as supply
  (whep#1276), so the summed uses exceed supply by about the
  manufactured output, and the balance closes through a stock withdrawal
  with no stock behind it – about 54 kt a year for the Netherlands and
  Ukraine over 2019-2021.

  `"as_published"` keeps FAOSTAT's leaf `other_uses`, phantom withdrawal
  included. `"one_to_one"` subtracts the products' production from the
  leaf `other_uses`, floored at zero, assuming one tonne of leaf per
  tonne of product – assumed, unverified: no sourced leaf content per
  tonne of product was found, and a cigarette also holds paper and
  filter. Where the products outweigh the leaf use (Ukraine 2019: 56 kt
  against 29.7 kt) the remainder stays as stock change. Only Tobacco
  rows from 2014 on move.

- fbs_trade_basis:

  One of `"rebased"` (default), `"rebased_with_milk"`, `"nuts_only"` or
  `"as_published"`, selecting how the trade of the FBS items whose
  import side FAOSTAT's new food balance sheets put on a different mass
  basis than the export side is taken, 2010 on (whep#1495, whep#1550).
  Regressions on product-level trade suggest different
  primary-equivalent factors on the import and export sides (preserved
  olives 3.15 vs 0.98, canned pineapples 3.1 vs about 0, peeled tomatoes
  5.9 vs 1.3, cheese 31.0 vs 7.7, dry whey 30.6 vs 2.3), so one flow
  lands on two bases and world imports exceed world exports at 2010:
  nuts (2551) 1.76x, pineapples (2618) 1.75x, olives (2563) 2.53x,
  tomatoes (2601) 1.29x, lemons and limes (2612) 1.25x, milk excluding
  butter (2848) 1.93x. The old vintage converts both sides alike and
  closes (0.87x to 1.07x), as does product-level trade (2010 world
  cheese imports 4.73 Mt against 4.96 Mt of exports, dry whey 1.86
  against 2.04 Mt).

  `"rebased"` multiplies each area's import and export of nuts,
  pineapples, olives, tomatoes and lemons by its median old/new ratio
  over 2010-2013 – the old vintage's level with the new one's change
  over time, as the palm-kernel fix already joins them – and takes the
  net trade removed out of domestic supply and food. The ratio is
  clamped to `[0.2, 1]`, bounds that are methodological assumptions, not
  sourced values. A row whose net cut is not positive, or is not smaller
  than its food, is left as published. The old vintage is scaled to the
  published new one and the same correction is then applied to the
  scaled years, so 1961-2009 follows the corrected level. At this
  selected-row rebase stage, each row keeps its incoming supply gap;
  production, stock change and other destinations are not directly
  changed. Later processing and gapfilling can change final outputs, as
  quantified below. Moved rows use `"FAOSTAT_FBS_New_rebased"` or
  `"FAOSTAT_FBS_Old_rebased"`, and the ratios are read from the pins
  whatever years are built.

  This nonmilk default is a provisional model, not an observed
  allocation or proof of the old vintage's level. National accounts
  support its direction but also show counter-evidence. US pineapple
  food in the frozen 2010 build changes from 6.710 to 2.034006 Mt; USDA
  ERS's Fruit and Tree Nuts Supply and Availability workbook (tables
  G-43 and G-45, retrieved 2026-11-03) implies 1.793194 Mt fresh-weight
  availability. ERS discontinues domestic production in these tables.
  Adding all 0.170 Mt of WHEP domestic production gives 1.963194 Mt: an
  analyst's generous sensitivity, not an observation or confidence
  bound. German tomato food changes from 3.282 to 1.564497 Mt in
  calendar 2011, against BLE table 4040500-0000's 2.049547 Mt for April
  2011-March 2012 (fresh and processed products in fresh weight). The
  correction moves toward that benchmark but undershoots it; the
  different annual periods prevent an exact matched-year error claim.
  These are compiled food availability accounts, not intake
  measurements, and can share national production/customs inputs with
  FAO. They do not establish country-level conversion factors, the old
  anchor or the bounds as measured truth. Sources: USDA ERS, *Fruit and
  Tree Nuts Yearbook Tables*, Supply and Availability, G-43 row 33 and
  G-45 C33:
  <https://www.ers.usda.gov/data-products/fruit-and-tree-nuts-data>.
  BLE/BZL, *Verbrauch von Gemüse nach Arten*, data status 2026-07-27,
  table 4040500-0000, C25 and Vorbemerkung A10:
  <https://www.bmel-statistik.de/fileadmin/daten/4040500-0000.xlsx>.

  Milk stays as published unless `"rebased_with_milk"` is asked for
  (whep#1583). Converting each country's product trade with one factor
  per product on both sides closes the world, but puts 2010 imports
  anywhere from 61 to 128 Mt depending on the milk-equivalent basis
  (published 188.6 Mt, old vintage 94.3 Mt). Where the excess went is
  not observed: a cross-country regression associates about 30 Mt with
  imported whey entering feed, and nothing locates the rest.
  `"rebased_with_milk"` adds milk, taking its cut out of feed first,
  down to the area's old-vintage feed level, then out of food. That
  order is provisional. `"nuts_only"` rebases item 2551 alone;
  `"as_published"` keeps FAOSTAT's figures for every item, the behaviour
  before whep#1495.

  **The default moves published values**, in the four fruit and
  vegetable items and, before 2010, in nuts. Measured on a real
  2009-2011 build at 2010, against `"nuts_only"`: imports/exports 2.54x
  to 1.06x for olives, 1.77x to 0.94x for pineapples, 1.32x to 0.89x for
  tomatoes, 1.27x to 1.04x for lemons; their food falls from 4.26 to
  2.71, 27.57 to 18.64, 142.58 to 133.79 and 13.26 to 12.53 Mt. All-item
  food falls from 4,686.80 to 4,666.80 Mt (-0.43%) at 2010 and from
  4,532.36 to 4,513.39 Mt (-0.42%) at 2009. Milk rows do not change in
  this frozen comparison. Final feed increases by about 0.000215 Mt in
  2010 and 0.000719 Mt over 2009-2011 (0.000717 Mt is tomato feed).
  Olive-oil production increases by 2.743 kt over those years (2.557 kt
  in area 299), with processing and other-use spillovers too. Thus final
  production/feed invariance is not claimed. The repaired `"nuts_only"`
  is not the previous main ordering: rebasing after the vintage scaling
  also moves 2009 nuts against the rebase it replaces: food 13.72 to
  13.29 Mt, and production and stock change back to their unrebased
  values in that comparison. FBS protein is derived from related
  standardized quantities, not an independent validation of the
  allocation. Its value over the rebased food moves to the old vintage's
  density (pineapples 1.9 to 2.8 g/kg, old 2.7). `"rebased_with_milk"`
  further takes 2010 milk imports from 191.36 to 100.13 Mt (exports
  97.76 to 86.64 Mt), milk food from 520.32 to 477.95 Mt and milk feed
  from 79.68 to 41.85 Mt.

- residue_backcast:

  One of `"own_method"` (default), `"production_ratio"` or
  `"area_rate"`, selecting what crop residue (Straw, Other crop
  residues, Firewood) grows back along before the first year of the
  `crop_residues` pin, 1961 (whep#1508). Each (area, crop, residue item)
  keeps the ratio of its 1961 gross residue to a basis taken from the
  crop's primary production, and is then recovered and split into
  `production`, `feed` and `other_uses` as every 1961+ row is, so
  production equals feed plus other uses in every year. Rows carry the
  source `"historical_residue_<method>"`.

  `"own_method"` grows each row along the basis its 1961 value was built
  on: residue computed from yield (cereals, and the non-cereals with an
  IPCC Table 11.2 line, whep#1561) along
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
  applied to the year's production and harvested area, the estimator
  that computes it from 1961 on, and every other row along its crop's
  production, since the pin's remaining residue is a residue:product
  ratio. `"production_ratio"` grows every row along production, holding
  residue per tonne of crop; it puts 1955-1960 residue computed from
  yield 1.5-5.7% below the estimator. `"area_rate"` grows every row
  along harvested area, holding residue per hectare; it puts it 0.3-2.6%
  above.

  **The default moves published values**, for residue items before 1961
  only. Before it, the extension grew residue uses along population and
  agricultural land and gave the residue no production, so the whole use
  was booked as a stock draw. Measured on a real 1955-1965 build, world
  residue production in 1955 / 1960 goes from none to 2,301 / 2,486 Mt
  (`"production_ratio"` 2,209 / 2,454, `"area_rate"` 2,392 / 2,506),
  against 3,038 Mt in 1961, and residue `stock_variation` from -2,681 /
  -2,906 Mt to -375 / -407 Mt under all three. What remains is the
  Soviet Union, Yugoslavia, Czechoslovakia and Belgium-Luxembourg, whose
  crop production does not reach before 1961 either (whep#102): their
  residue keeps the population and land fill, like their crops. World
  `stock_variation` over all items moves from -3,057 / -3,222 Mt to -751
  / -723 Mt. No 1961-or-later value and no other item moves.

- method_cbs_account:

  How the published balance books FAOSTAT's stock change, losses,
  residuals and tourist consumption. The calibration never sees the last
  three; they are parked before source selection and restored
  afterwards.

  - `"source"` (default) publishes each as the source reported it, keyed
    on the dated reporting polity: a supplied stock change, zero
    included, is kept; one no source reports is `NA`
    (`source = "unobserved_stock"`), never a zero. `domestic_supply` is
    total physical domestic use: the calibrated destinies plus `losses`
    and `tourist_consumption`. FAOSTAT's `residuals` are statistical,
    not a use. The rest of the gap is `balance_discrepancy`, so on every
    key
    `production + import - export - stock_variation = domestic_supply + residuals + balance_discrepancy`,
    an `NA` stock counting as none. FABIO's balance formula also leaves
    `residuals` out of `domestic_use` (`fineprint-global/fabio` commit
    66a9298, `R/03_1a_build_cbs.R`), but its later rebalancing
    (`R/03_1b_balance_cbs.R`) folds residuals into its `balancing` term
    and reallocates a negative one into stock, other uses, processing
    and food. That shifts a statistical quantity into the uses, so it is
    not done here; the residual stays visible instead.

  - `"balance_residual"` is the earlier contract: `stock_variation` is
    whatever closes the calibrated balance, so losses, residuals and any
    statistical gap read as inventory change, and none of the three is
    published.

  Measured on 2015-2020 (all areas, all years summed): `"source"`
  publishes 3,570 Mt of `losses`, 33.6 Mt of `tourist_consumption`, -181
  Mt of `residuals` (1,188 Mt in absolute value) and -233 Mt of
  `balance_discrepancy` (1,728 Mt). Net `stock_variation` falls from
  3,764 Mt to 543 Mt, and 56,903 of 133,957 keys carry an unobserved
  one. `domestic_supply` rises from 130,312 Mt to 133,913 Mt (+2.8%),
  the losses and tourist use it now includes. Spain's olives at 2015
  publish FAOSTAT's zero stock change and its -3,113 kt residual where
  the old contract booked a -2,709 kt stock draw.

  Independently of this choice, the older FAOSTAT balances (the FBS
  before 2014 and both old commodity balances) sign stock change as a
  withdrawal (FAO 2001, *Food Balance Sheets: A Handbook*, ch. II,
  "Changes in Stocks"), the current ones as an addition. Measured on the
  pins, the balance closes under those conventions on 99.8% to 100% of
  the old rows with a nonzero stock and 99.7% of the current FBS ones.
  Old stocks are now negated on read. The production imputed for a row
  that reports none therefore adds the stock change instead of
  subtracting it. That moves 2,945 production keys at 2015-2020 (49.4 Mt
  in absolute value, net -35 Mt of 132,479 Mt). For example, Indonesia's
  2015 wheat goes from 1,984 kt to none, and Malaysia's 2020 palm kernel
  oil from 760 kt to 2,178 kt.

- method_balance:

  Final supply-use balancing method. One of `"legacy"` (default),
  `"stone_byron_discrepancy"`, or `"stone_byron_exact"`.

  - `"legacy"` keeps the existing sequential balancing in
    `.cbs_final_balance()` (`0.00e+00` change to default outputs).

  - `"stone_byron_discrepancy"` reconciles each `(year, polity, item)`
    row with
    [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
    (`closure = "discrepancy"`), weighting adjustments by observation
    reliability (flag/source provenance and any propagated
    `value_sd_log`) and recording an explicit signed
    `balance_discrepancy` element alongside `method_balance`.

  - `"stone_byron_exact"` runs the same bounded variance-weighted GLS
    reconciliation with `closure = "exact"`
    (`balance_discrepancy == 0`).

  Measured on a real 2010-2013 build (80,617 keys,
  `method_cbs_account = "source"`): `abs(balance_discrepancy)` falls
  from 998.12 Mt (`"legacy"`) to 133.96 Mt (`"stone_byron_discrepancy"`,
  -86.6%) and 0.00 Mt (`"stone_byron_exact"`), with 100% accounting
  closure under all three; official `"A"` cells move by a median 0.004%
  (12.82 Mt total under `"stone_byron_discrepancy"`, 25.19 Mt under
  `"stone_byron_exact"`).

- backcast_method:

  Pre-1961 historical destiny backcasting method passed to
  `.cbs_extend_historical()`. One of `"legacy"` (default) or
  `"ssm_proxy"` (state-space proxy backcasting with income-adjusted
  population drivers and robust 1961-1965 anchoring). Measured on a real
  1955-1965 build, `"ssm_proxy"` adds 17,828 pre-1961 rows (2,805 keys)
  and leaves 1961-1965 totals unchanged.

- combine_mode:

  Multi-source consolidation mode passed to `.cbs_combine_sources()`.
  One of `"priority"` (default, vintage hierarchy with `0.00e+00`
  change) or `"precision"` (inverse-variance log-scale pooling with
  `method_consolidation` and `conflict_flag`).

- reconcile_mirror:

  Logical scalar. If `FALSE` (default), trade imputation uses unilateral
  reporter totals (`faostat-trade-totals` plus `fishstat-trade`). If
  `TRUE`, reconciles bilateral trade mirrors through
  [`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md)
  (`.cbs_reconcile_bilateral_trade()`) before trade recovery and
  imputation, attaching `trade_mirror_summary` and
  `trade_mirror_residuals` attributes.

- include_uncertainty:

  Logical scalar. If `FALSE` (default), returns the lean standard CBS
  schema. If `TRUE`, propagates opt-in per-row uncertainty columns
  (`imputation_status`, `value_sd_log`, `value_lower`, and
  `value_upper`, 90% log-normal intervals) from source consolidation,
  historical backcasting, and flag/source provenance.

## Value

A validated list of class `"whep_cbs_options"`.

## Examples

``` r
cbs_options()
#> $trade_recovery
#> [1] "byproduct_residual"
#> 
#> $trade_zero
#> [1] "prefer_record"
#> 
#> $share_overflow
#> [1] "report"
#> 
#> $negative_supply
#> [1] "floor"
#> 
#> $hist_trade_scale
#> [1] "correct"
#> 
#> $export_share_overflow
#> [1] "report"
#> 
#> $export_share_basis
#> [1] "current"
#> 
#> $seed_backcast
#> [1] "area_rate"
#> 
#> $aggregate_proxy
#> [1] "member_sum"
#> 
#> $unmatched_processing
#> [1] "other_uses"
#> 
#> $silk_basis
#> [1] "cocoon"
#> 
#> $silk_duplicate_use
#> [1] "residual"
#> 
#> $tobacco_leaf_use
#> [1] "as_published"
#> 
#> $fbs_trade_basis
#> [1] "rebased"
#> 
#> $residue_backcast
#> [1] "own_method"
#> 
#> $method_cbs_account
#> [1] "source"
#> 
#> $method_balance
#> [1] "legacy"
#> 
#> $backcast_method
#> [1] "legacy"
#> 
#> $combine_mode
#> [1] "priority"
#> 
#> $reconcile_mirror
#> [1] FALSE
#> 
#> $include_uncertainty
#> [1] FALSE
#> 
#> attr(,"class")
#> [1] "whep_cbs_options"
```

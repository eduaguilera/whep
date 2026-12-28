#' Configure commodity balance sheet policy options
#'
#' @description
#' Groups the policy and methodology switches for [build_commodity_balances()]
#' into a validated options object so callers pass one structured argument
#' instead of 21 individual flags.
#'
#' @param trade_recovery One of `"byproduct_residual"` (default),
#'   `"pass_through"`, `"net_import"` or `"none"`, selecting what happens to a
#'   traded item the CBS has no row for. The trade record is joined onto the
#'   CBS, so it can only fill a row that already exists; `"none"` keeps that,
#'   the behaviour before whep#762, and an area whose balance sheet omits an
#'   item it imports loses that supply outright. The others first create the
#'   missing rows from the
#'   trade record, restricted to tonnes-denominated items (live-animal trade
#'   is in heads and arrives through [get_livestock_cbs()]) and to areas the
#'   CBS already covers in that year. A created row has no production and no
#'   stock change, so its domestic supply is its net import, split over the
#'   destinies by the item's world-average shares -- the fallback every CBS
#'   key with no destiny of its own takes. They differ only on a net
#'   exporter, whose export exceeds its import and so has nothing to come
#'   from: `"pass_through"` creates the row with the export capped at the
#'   import (the rule FABIO applies to the rows it creates from trade), and
#'   `"net_import"` does not create it. `"byproduct_residual"` is
#'   `"pass_through"` except for Meat Meal (2112), a rendering by-product
#'   WHEP has no production source for once FAOSTAT's balance for it ends in
#'   2013: its full export is kept, export-only keys included, and the
#'   balance imputes production as export minus import, the residual rule
#'   FAOSTAT-era Meat Meal rows already get (whep#1450). Measured on a
#'   2011-2015 build, that adds 2.29 Mt of Meat Meal production and export at
#'   2014 (43 areas) and 2.51 Mt at 2015 against `"pass_through"`, and moves no
#'   other key. **Recovery moves published values.**
#'   Measured on a 2005-2015 build at 2010, `"net_import"` adds 1,038 keys and
#'   raises world imports by 8.72 Mt (0.57%), exports by 1.83 Mt and food by
#'   3.07 Mt (0.07%). Protein supply rises from 28 to 63 g/cap/day in
#'   Singapore, 31 to 72 in Bahrain and 69 to 116 in Qatar, the first two
#'   leaving the "Under" nourishment class and Qatar moving to "Over";
#'   FAOSTAT's own balance sheets, which cover Bahrain and Qatar only from
#'   2019, give 105-112 and 111-114. Spain and the USA do not move.
#'   `"pass_through"` adds the net exporters on top: 68 more keys at 2010,
#'   raising world imports and exports by a further 1.04 Mt each, while the
#'   2.16 Mt the record exports beyond those imports (1.76 Mt of it Meat
#'   Meal, whep#1450) is dropped. It moves no food supply: the largest change
#'   in protein supply against `"net_import"` is 0.0003 g/cap/day.
#'   [get_wide_cbs()], [get_processing_coefs()] and [build_io_model()] take the
#'   same argument and pass it into the shared build chain, each method under
#'   its own cache slot, so a downstream build can be run either way.
#'   A created row names the trade dataset that supplied it in `source`
#'   (`"FAOSTAT_trade"` or `"FishStat_trade"`) with that record's `fao_flag`,
#'   `NA` where the record has none; an export capped at its import is no
#'   longer the record's number, so its `source` carries a
#'   `"_capped_at_import"` suffix and its `fao_flag` is `NA`.
#' @param trade_zero One of `"prefer_record"` (default) or `"keep"`,
#'   selecting what happens when the CBS carries a **zero** import or export
#'   and the trade record for the same `(year, area_code, item_cbs_code)`
#'   carries a positive quantity. The trade record is filled in with
#'   [dplyr::coalesce()], which replaces only a missing value, so the zero
#'   used to stand and the trade was discarded. `"prefer_record"` takes the
#'   positive trade quantity instead, because such a zero is not an
#'   observation: measured at 2010, every one of them carries FAO flag `"I"`
#'   (imputed) or the legacy `"S"` (standardized), and neither food-balance
#'   vintage carries a single official `"A"` on a trade row. A non-zero CBS
#'   value is never overwritten and a zero trade record never overwrites
#'   anything, so the fill can only add trade. `"keep"` restores the
#'   pre-whep#866 behaviour. **The default moves published values** — at 2010
#'   it raises 4,493 import keys by 9.70 Mt and 3,771 export keys by
#'   10.27 Mt, moving 26,538 published rows over 180 areas; see `NEWS.md`.
#'   The conflict count is reported by every build under either setting.
#' @param share_overflow One of `"report"` (default), `"clamp"`, `"drop"` or
#'   `"abort"`, selecting what happens when a pre-1962 destiny share exceeds 1
#'   -- a destiny larger than the `domestic_supply` it is apportioned from
#'   (whep#980). Measured on a real 1950--1965 build (`c1ba4fd0`, 211,236 wide
#'   rows), 107 shares exceed 1: 89 at the 1961 FAOSTAT anchor (`other_uses`
#'   70, `food` 15, `feed` 4, `processing` 0; total excess 648.0 kt) and 18
#'   structural `processing_primary` hops rows over 1950--1960 (excess
#'   57.0 kt). The cause is not this arithmetic: all 89 non-structural rows
#'   match raw 1961 FAOSTAT balances not closing (chiefly non-food Commodity
#'   Balances items -- tobacco, hides and skins, silk, wool and fibres --
#'   which no better-ranked source overwrites), and the 18 hops rows copy
#'   whole production into `processing_primary` in net-exporting years -- a
#'   trade ratio rather than an apportionment, so `"clamp"` and `"drop"` skip
#'   structural rows, `"abort"` aborts only when non-structural rows exist,
#'   and the warning names that subset separately. `"report"` keeps every
#'   value as measured and only warns, so it **moves no published value**; it
#'   names the count, the split by destiny and the three largest. `"clamp"`
#'   caps non-structural shares at 1, `"drop"` sets them to `NA` and masks
#'   violating anchors from `.fill_with_proxies()` before restoring the
#'   observed anchor values, and `"abort"` refuses to build. Because Step 7
#'   (`.cbs_impute_trade()`) runs before Step 8 (`.cbs_fill_destinies()`) and
#'   lifts `domestic_supply` (or adjusts `stock_variation` / trade) to match
#'   `sum(destinies)`, an inflated share does not simply cancel during
#'   normalisation. Under the current defaults (`negative_supply = "floor"`,
#'   `hist_trade_scale = "correct"`), no published row carries a destiny above
#'   its supply or a negative use under any setting, and every difference
#'   between settings sits at 1950--1960. Against `"report"`, `"clamp"` moves
#'   1,422 published rows (`domestic_supply` -1.992 Mt, `other_uses`
#'   -1.049 Mt, `food` -0.943 Mt, `stock_variation` +1.064 Mt, `import`
#'   -0.717 Mt, `export` +0.211 Mt) against 1950--1960 totals of 20,834 Mt
#'   `other_uses` and 15,250 Mt `food` (<= 0.006%), and `"drop"` moves 9,630
#'   published rows (`domestic_supply` -7.20 Mt, `other_uses` -4.25 Mt,
#'   `food` -5.58 Mt, `feed` +2.64 Mt, `stock_variation` +6.17 Mt) because
#'   zeroing pre-1961 destinies shifts Step 7 trade imputation across all 89
#'   keys before Step 8 refills normalised shares. The reporting default is
#'   the one that invents nothing.
#' @param negative_supply One of `"floor"` (default), `"report"` or
#'   `"abort"`, selecting what happens when a pre-1962 row has no observed
#'   `domestic_supply` and the `production + import - export` reconstruction
#'   that replaces it comes out below zero (whep#1065). Every destiny of such
#'   a row is apportioned from that supply, so a negative one makes every
#'   destiny negative -- including `other_uses`, which is not a quantity that
#'   can be negative.
#'
#'   Measured on a real 1950–1965 build, 151 rows reconstruct a negative
#'   supply totalling -1,015.70 Mt, all in 1950–1960. The cause is upstream:
#'   US tobacco 1951 carries a 117,504,000 t export against 728,949 t of
#'   production, 115,136,000 t of it `historical-trade-exports` item 831
#'   (whep#1085). With `hist_trade_scale = "drop"` the count falls to 83 rows
#'   worth -6.87 Mt, some of which a stock draw can describe.
#'
#'   `"floor"` clamps the reconstruction at zero, the treatment an observed
#'   negative supply already receives, and so books the exported mass the
#'   supply cannot source as a stock withdrawal: `stock_variation` is
#'   recomputed downstream as `production + import - export -
#'   domestic_supply`. It leaves no negative mass anywhere in the published
#'   balance. `"report"` keeps the negative supply and its destinies as
#'   computed, which is what every build before this default did; against
#'   `"floor"` it moves 3,911 rows, all in 1950–1960, and the published
#'   balance then carries 1,155 negative masses worth -1,164.2 Mt, 147 of
#'   them `other_uses` worth -883.94 Mt (-3.9% of the 1950–1965 net
#'   `other_uses` total of 22,749 Mt), with `stock_variation` 916 Mt
#'   smaller in magnitude. `"abort"` refuses to build any range starting
#'   before 1961.
#'
#'   Neither `"floor"` nor `"report"` makes a 97× export physical; `"floor"`
#'   is the default because it keeps every published use non-negative and
#'   puts the imbalance in the balancing item. Both stay visible: the build
#'   warns with the count, the total and the largest rows; the values WHEP
#'   estimated for such a key carry the `source`
#'   `"historical_fill_floored_supply"` (or
#'   `"historical_fill_negative_supply"` under `"report"`); and any negative
#'   mass that reaches the published balance, from this or any other cause,
#'   is reported by a separate warning of class `whep_negative_cbs_value`.
#' @param hist_trade_scale One of `"correct"` (default), `"report"`,
#'   `"drop"` or `"abort"`, selecting what happens when a pre-1961 row of the
#'   `historical-trade-*` pins carries a quantity no mass unit can express
#'   (whep#1085). The screen bounds a single reporter's flow by the largest
#'   **world** flow FAOSTAT records for the same trade item, summed over
#'   reporters, over the FAOSTAT years the build already reads — a measured
#'   bound, not a chosen cap, because world trade in these commodities grew
#'   through the twentieth century. Re-measured on the real pins at
#'   1850–2023 for whep#1117, 1,693 rows exceed it, carrying 3,874.4 Mt,
#'   21.0% of the pins' whole 18,455.4 Mt; a further 10,243 rows have no
#'   FAOSTAT reference and go unchecked. **97.2% of the flagged mass is the
#'   USA**, whose block over roughly 1900–1960 is inflated by a factor of
#'   ten, interleaved with correct values in the same series (cotton lint 767
#'   and raw sugar imports 162 alternate correct and ten-fold values year to
#'   year; whep#1117), and by far more on
#'   item 831, "Tobacco products nes", published at 115.1 Mt for 1951 — 159x
#'   the largest world flow of that item FAOSTAT has ever recorded and 32x
#'   the entire 1961 world tobacco crop. `"report"` keeps every value and
#'   only warns, so it **moves no published value** (verified: the screened
#'   read is `identical()` to the unscreened one); it names the count, the
#'   mass, the reporters and the three largest. `"drop"` removes the flagged
#'   rows, taking 3,874.2 Mt out of the historical trade input and with it
#'   the impossible pre-1962 exports behind whep#1065's negative
#'   `domestic_supply`. `"abort"` refuses to build. There is deliberately no
#'   clamp: the defect is in the pin's producer and no conversion factor
#'   recovers the true value, so a clamped tonnage would be a fabricated one.
#'
#'   `"correct"`, the default (a maintainer decision), judges each flagged
#'   row on its own evidence from the two
#'   pins and repairs only a proven ten-fold slip (whep#1117): a row is
#'   divided by 10 when that brings it within the world bound, when as
#'   published it exceeds the whole partner side of the pins (the opposite
#'   flow of every other reporter, same item and year) but divided by 10 does
#'   not, and when it sits one power of ten above the clean neighbours of its
#'   own series within 5 years (the window is assumed, unverified). A row no
#'   partner books, or still above the partner side after dividing by 10, is
#'   dropped as not a mass (item 831's signature); every other flagged row is
#'   dropped as unexplained. No factor other than 10 is ever applied.
#'   Re-measured on current `main` against FAOSTAT 1961–2023 (the bound a
#'   1850–2023 build uses), 1,659 rows carrying 3,958.8 Mt are flagged: 175
#'   rows (1,002.0 Mt as published, 100.2 Mt used) are divided by 10, 1,126
#'   (2,662.3 Mt) are dropped as not a mass and 358 (294.5 Mt) as
#'   unexplained; 99.9% of the corrected mass is the USA. On a real
#'   1950–1960 build it leaves the same 83 negative reconstructed supplies
#'   (-6.87 Mt) as `"drop"`, against 151 (-1,015.70 Mt) under `"report"`,
#'   while keeping 103.4 Mt of repaired trade that `"drop"` discards. The
#'   output of every setting that builds carries a `hist_trade_scale_log`
#'   attribute (absent with `.fixed_data`): one
#'   row per flagged pin row, with the published and the used value, the
#'   evidence (`world_max`, `mirror`, `neighbour`), the class and the action.
#'
#'   The warning also carries a second, informational class: rows larger than
#'   any flow FAOSTAT records for the **same reporter**, item and element.
#'   That bound is far tighter — 19,375 pre-1961 rows carrying 9,154.0 Mt,
#'   against the world bound's 1,693 — and it is what makes whep#1117's
#'   ten-fold block visible at all. USA raw sugar imports (item 162) are the
#'   clearest case: 37 rows, 35–43 Mt over 1955–1959 against the pins' own
#'   4.7 Mt at 1960 and FAOSTAT's 3.7 Mt at 1961, and **not one of them is
#'   above the world bound**, so today nothing reports them. It is **never
#'   dropped and never aborts**, under any setting, because it provably mixes
#'   two populations that no offline anchor separates: the pins' 1961 layer is
#'   FAOSTAT verbatim (all 18,531 overlapping rows agree to machine
#'   precision), FAOSTAT itself starts in 1961, so no pre-1961 row has a
#'   per-row anchor, and nineteenth-century Britain genuinely imported more
#'   flax fibre, cotton lint, linseed and cheese than modern Britain does. A
#'   ÷10 repair is a change to the pin's producer, not to this reader.
#'
#'   **Verified upstream lineage and defects (whep#1329):** a forensic audit
#'   of the frozen `20260325` pins (`whep_inputs`, section
#'   *Historical trade pins*) traces 99.84% of pre-1961 rows to six upstream
#'   families (Europe Historical Trade, LatAm Historical Trade, IIA yearbooks
#'   `1909_21`/`1925_26`/`1933_34`, USA Direct Trade, UK 1840--1938
#'   Statistical Abstracts and Mitchell IHS) plus a 1961 FAOSTAT layer. It
#'   verifies that whep#1117's interleaved x10 USA block comes from stripping
#'   Spanish decimal commas on 4,316 of 6,744 comma-decimal rows in
#'   `USA_DIRECT_TRADE_{EXPORTS,IMPORTS}` (`"FAOdataset"`), while whep#1085's
#'   item 831 stacks an upstream unit error (`"Tobacco."` = `11513,6` in 1951;
#'   true upstream unit unverified) with the same comma stripping (`115136`).
#'   The original assembly script that built `total_exports.csv` and
#'   `total_imports.csv` remains unverified external lineage (see
#'   [whep_inputs] and whep#1329).
#' @param export_share_overflow One of `"report"` (default), `"drop"` or
#'   `"abort"`, selecting what happens when the global export share the
#'   second processed-products round apportions a new product with exceeds 1
#'   (whep#1086). The share is world `export / (production + import)` for the
#'   `(year, item_cbs)` key, multiplied by a country's newly created
#'   processed production, so a share above 1 books more export than that
#'   country produced. Measured on a real 1950–1965 build, 77 of 2,012 keys
#'   exceed 1 and the largest is 443 (Soyabean Cake 1956) — but **none of
#'   them is applied**: every one is pre-1961 and the round emits rows from
#'   1961 on only, so `"report"` and `"drop"` give identical output on that
#'   range. **That does not hold after 2013** (whep#1177). On a real
#'   2011–2023 build, 60 keys above 1 are applied, every one of them in
#'   2014–2023 (oilseed cakes and molasses, up to 15.7 for Sesameseed Cake
#'   2016): the round books 2,297 rows with a negative `domestic_supply`,
#'   -18.33 Mt in total, and the finished balance under `"report"` carries
#'   2.4–4.4 Mt more `export` a year than under `"drop"`, 33.6 Mt over
#'   2014–2023, which `"drop"` books mostly as `feed`. Of the 77, 50 have no
#'   world production in the denominator at all (the oils and cakes, whose
#'   production is what this round is about to create) and the other 27 are
#'   the `historical-trade-exports` defect of whep#1085. `"report"` keeps every
#'   share as measured and names the count, the largest, and how many are
#'   actually applied. `"drop"` sets a violating share to `NA`, which is
#'   booked as no export at all. `"abort"` refuses to build. There is
#'   deliberately no clamp, unlike `share_overflow`: a destiny cannot exceed
#'   the supply it is apportioned from, so 1 is a true bound there, while
#'   here the denominator is incomplete and capping at 1 would book a
#'   country's whole processed output as export. Those figures are for the
#'   step-4 denominator, `export_share_basis = "snapshot"`; on a 2014–2023
#'   build the default `"current"` leaves 2 shares above 1 (Abaca 2021,
#'   Fish, Liver Oil 2017) and applies neither.
#' @param export_share_basis One of `"current"` (default), `"processed"` or
#'   `"snapshot"`, selecting which world balance the second processed-products
#'   round reads its export share `export / (production + import)` off
#'   (whep#1143). The share is multiplied by a country's newly created
#'   processed production, so its denominator must contain that kind of
#'   production. `"current"` reads the balance the round runs on and adds its
#'   rows to: processed production from the first round, trade after
#'   imputation. It is also the self-consistent choice, since a share `E / S`
#'   leaves the world share unchanged once the round's own production and
#'   export are added. `"processed"` reads the same production with trade as
#'   read, before imputation. `"snapshot"` reads the balance before any
#'   processed production exists, which is what every build before whep#1143
#'   did: wherever FAOSTAT reports no production of a processed product — all
#'   of them before 1961, and the new food balance sheets' oilseed cakes and
#'   molasses from 2014 — its denominator is world import alone.
#'
#'   **The default moves published values**, at 2014–2023 almost entirely.
#'   Measured on real 2014–2023 and 1961–1965 builds of main after whep#1242
#'   against `"snapshot"`: at 2014–2023, 16,526 rows change, world `export`
#'   falls 36.1 Mt summed over the ten years (42.8 Mt gross) and
#'   `domestic_supply` rises by the same, landing 29.3 Mt on `feed`; applied
#'   shares above 1 fall from 60 to 0 (largest 15.7, Sesameseed Cake 2016).
#'   World Sesameseed Cake export at 2020 goes from 466 kt to 1.6 kt against
#'   0.4 kt of world import, Oilseed Cakes, Other from 3.17 Mt to 2.13 Mt
#'   against 1.85 Mt. The step-4 sheet carries no cake or molasses production
#'   there at all. At 1961–1965 the change is 13 kt gross. `"processed"`
#'   moves the same cakes (export -39.3 Mt at 2014–2023) and differs from
#'   `"current"` only on items whose trade step 7 alone supplies: DDGS
#'   (+2.37 Mt of export under `"current"`) and Sugarbeet pulp (+0.60 Mt),
#'   for which `"processed"` books no export at all. Production is identical
#'   under all three.
#' @param seed_backcast One of `"area_rate"` (default) or
#'   `"production_share"`, selecting what the pre-1962 seed back-cast reads
#'   its rate off and spends it on (whep#699). The fill carries a rate along
#'   the year axis: a rate is read from the years that report `seed`,
#'   interpolated and extrapolated into the years that do not, and multiplied
#'   back out. It yields tonnes only if the quantity it is spent on is the
#'   quantity it was divided by.
#'
#'   `"area_rate"` is tonnes of seed per hectare harvested,
#'   `seed / area_ha` spent as `area_ha * seed_rate`, and is the default: a
#'   seeding rate is an agronomic quantity that holds while yields change, so
#'   it is the ratio worth carrying across decades. `"production_share"` is
#'   tonnes of seed per tonne of output, `seed / production` spent as
#'   `production * seed_rate`; it moves with yield, but reaches keys the
#'   production build gives no harvested area.
#'
#'   **The default moves published values**, because the legacy code multiplied
#'   a per-hectare rate by production to yield `t x t/ha`. Before whep#699, that
#'   formula produced 38.62 Gt of pre-1962 `seed`, 680.3 Mt in 1960, and 582
#'   [check_series_jumps()] hits over 1950-1970 with 295 at the 1960-1961 seam.
#'   Re-measured on a full 1850-2023 build (commit `67341de7`, whep#1177) after
#'   Policy 10 dissolved-federation LUH2 bridging and `ssm_proxy` backcasting
#'   restored pre-1961 coverage, `"area_rate"` gives 11.17 Gt of pre-1962 `seed`
#'   across 134,390 positive keys. World seed is 123.6 Mt in 1960 against
#'   126.2 Mt in 1961, and [check_series_jumps()] reports 182 hits over
#'   1950-1970 with 7 at the 1960-1961 seam. Under `"production_share"`,
#'   pre-1962 `seed` is 7.72 Gt across 152,439 keys, world seed in 1960 is
#'   123.4 Mt, and [check_series_jumps()] reports 333 hits over 1950-1970 with
#'   17 at the 1960-1961 seam. Zero post-1961 values differ between the two
#'   options.
#' @param aggregate_proxy One of `"member_sum"` (default) or `"none"`,
#'   selecting what Rest of World (area code 999) grows on in the pre-1962
#'   back-cast (whep#724). Every other area grows its `food`, `other_uses`
#'   and `processing` on its own population and its `feed` on its own
#'   agricultural land. No ISO3 code names Rest of World, so no proxy reaches
#'   it directly. Its rows are crop residues from the `crop_residues` pin,
#'   which books all of FABIO's Rest-of-World members on one label.
#'
#'   `"member_sum"` grows it on the summed population and agricultural land
#'   of those members, the territory its rows describe, and grows its residue
#'   along the summed crops of those members (see `residue_backcast`). `"none"`
#'   gives it no proxy, so its series starts in 1961.
#'
#'   **The default moves published values**, for area 999 before 1961 only.
#'   Measured on a real 1955-1965 build with the default `residue_backcast`,
#'   73 rows differ from `"none"` and no other value changes: 75.0 Mt of
#'   residue `production` and `domestic_supply` over 1955-1960 (11.7 Mt in
#'   1955, 13.3 Mt in 1960, then 21.2 Mt in 1961), of which 44.1 Mt is
#'   `other_uses` and 31.0 Mt `feed`. That raises world residue use by
#'   0.44-0.46% in those years. The step at 1961 is the members' crops: six
#'   of the eleven report no production before 1961. Under `"none"` area 999
#'   carries no rows before 1961.
#' @param unmatched_processing One of `"other_uses"` (default),
#'   `"processing"` or `"redistribute"`, selecting where a `processing`
#'   destiny goes when its item has no pathway in [cb_processing], so no
#'   processed product exists for the mass to become (whep#781). Measured on
#'   a real 2010 build this is 15.92 Mt over 25 items, 10.10 Mt of it raw
#'   sugar.
#'
#'   `"other_uses"` books it on `other_uses`, the destiny the processing
#'   shortfall of an item that *has* a pathway already goes to, and leaves
#'   `food`, `feed` and `export` as FAOSTAT reported them. `"processing"`
#'   keeps FAOSTAT's row as a terminal destiny; the balance still closes, but
#'   [build_io_model()] folds processing that no product consumes into
#'   `food`. `"redistribute"` is the behaviour before whep#781: the mass is
#'   split pro rata over `food`, `feed`, `other_uses` and `export`.
#'
#'   **The default moves published values.** Against `"redistribute"` at
#'   2010, world `food` falls 10.82 Mt, `feed` 0.56 Mt and `export` 3.05 Mt,
#'   while `other_uses` rises 14.43 Mt and `domestic_supply` 3.05 Mt, because
#'   the export share had moved domestic processing out of the country.
#'   Food then sits within 0.6% of FAOSTAT's for every affected item but
#'   coconut oil, against 6.0% for raw sugar, 14.4% for cottonseed oil and
#'   40.9% for ricebran oil before. Which destiny is right is open — see
#'   whep#781 — and a sourced pathway per item would supersede all three.
#' @param silk_basis One of `"cocoon"` (default), `"raw_silk"` or `"mixed"`,
#'   selecting the mass basis of the Silk balance from 2014 on (whep#1251).
#'   Silk is a FAOSTAT chain -- reelable cocoons (1185) reeled into raw silk
#'   (1186), plus silk waste (1187) -- that the non-food Commodity Balances
#'   report link by link, each in its own mass, and that WHEP maps onto one
#'   item. Summed unconverted, with the cocoons sent to reeling dropped as a
#'   chain transfer, the reeled cocoons were left as stock build-up: 267 kt of
#'   `stock_variation` against 536 kt of production at 2020, 391 kt against
#'   517 kt at 2021, measured on a real 2019-2021 build.
#'
#'   `"cocoon"` counts production once, as cocoons, books the cocoons reeled
#'   at FAO's own cocoon mass, and converts only the raw silk that crossed a
#'   border or a stock, dividing by a raw-silk extraction rate of 0.16 -- the
#'   midpoint of the 12-20% of fresh cocoon weight in Lee (1999), *Silk
#'   reeling and testing manual*, FAO Agricultural Services Bulletin 136; FAO's
#'   Technical Conversion Factors carry no silk entry. `"raw_silk"` is the
#'   same balance multiplied by that rate, so every Silk quantity depends on
#'   it. `"mixed"` keeps each link's own mass and books the reeled cocoons as
#'   `other_uses`, the convention of FAO's pre-2014 aggregate item 2747: the
#'   balance closes but raw silk is counted twice, once as the cocoons it was
#'   reeled from. Silk waste keeps its own mass under every setting.
#'
#'   Measured at 2020 on that build, production is 443 / 71 / 536 kt
#'   (cocoon / raw_silk / mixed) and `stock_variation` -170 / -32 / -164 kt,
#'   of which -157 kt was one FAOSTAT record under every setting: China
#'   mainland's 2020 cocoons are booked both as `Processed` and as
#'   `Other uses` (FAOSTAT's own `Residuals` is -156,938 t). Under every
#'   setting a cocoon `Other uses` that equals the row's `Processed`, where
#'   FAOSTAT's `Residuals` is minus that amount, is now dropped as a second
#'   booking (whep#1281); world Silk `stock_variation` at 2020 moves from
#'   -170 kt to -13 kt under `"cocoon"`. No non-Silk row moves. Years before 2014 come from the aggregated old Commodity Balances,
#'   which carry no link breakdown, and are unchanged, so under `"cocoon"` the
#'   2013-2014 seam steps by roughly the raw silk production.
#' @param silk_duplicate_use One of `"residual"` (default) or `"equal_only"`,
#'   selecting which silk cocoon uses from 2014 on are read as a second
#'   booking of the same cocoons (whep#1456). FAOSTAT's own balance of a
#'   cocoon record ends in a `Residuals` element; where it is minus one of
#'   the two uses, `Processed` or `Other uses`, FAOSTAT's balance closes on
#'   the other use alone. `"residual"` drops the use the residual cancels and
#'   keeps the one that closes the balance. `"equal_only"` drops it only when
#'   the two uses are equal (whep#1281) and otherwise leaves the record as
#'   published, so the cancelled use stays in Silk `other_uses` and the
#'   balance closes through a Silk stock withdrawal.
#'
#'   In the pinned `faostat-cbs-new` the two differ for Viet Nam 2014-2015,
#'   whose 45,073 and 43,620 t processed exceed its 6,761 and 6,543 t of
#'   production, Indonesia 2015-2018 and Italy 2019 (also more processed than
#'   supplied), Afghanistan 2015-2018 (`Processed` dropped) and China
#'   mainland 2022-2023 (18,721 t of `Other uses` dropped on top of
#'   processing that already equals supply). Only Silk rows of those
#'   country-years move.
#' @param tobacco_leaf_use One of `"as_published"` (default) or
#'   `"one_to_one"`, selecting how the Tobacco balance from 2014 on treats
#'   leaf manufactured into products (whep#1390). The non-food Commodity
#'   Balances book the leaf (826) that goes into a factory as leaf
#'   `other_uses`, and the cigarettes, cigars and other manufactured tobacco
#'   (828, 829, 831) made from it are used or exported again. Their production
#'   is not booked as supply (whep#1276), so the summed uses exceed supply by
#'   about the manufactured output, and the balance closes through a stock
#'   withdrawal with no stock behind it -- about 54 kt a year for the
#'   Netherlands and Ukraine over 2019-2021.
#'
#'   `"as_published"` keeps FAOSTAT's leaf `other_uses`, phantom withdrawal
#'   included. `"one_to_one"` subtracts the products' production from the
#'   leaf `other_uses`, floored at zero, assuming one tonne of leaf per tonne
#'   of product -- assumed, unverified: no sourced leaf content per tonne of
#'   product was found, and a cigarette also holds paper and filter. Where the
#'   products outweigh the leaf use (Ukraine 2019: 56 kt against 29.7 kt) the
#'   remainder stays as stock change. Only Tobacco rows from 2014 on move.
#' @param fbs_trade_basis One of `"rebased"` (default), `"rebased_with_milk"`,
#'   `"nuts_only"` or `"as_published"`, selecting how the trade of the FBS
#'   items whose import side FAOSTAT's new food balance sheets put on a
#'   different mass basis than the export side is taken, 2010 on (whep#1495,
#'   whep#1550). Regressions on product-level trade suggest different
#'   primary-equivalent factors on the import and export sides
#'   (preserved olives 3.15 vs 0.98, canned pineapples 3.1 vs about 0, peeled
#'   tomatoes 5.9 vs 1.3, cheese 31.0 vs 7.7, dry whey 30.6 vs 2.3), so one
#'   flow lands on two bases and world imports exceed world exports at 2010:
#'   nuts (2551) 1.76x, pineapples (2618) 1.75x, olives (2563) 2.53x,
#'   tomatoes (2601) 1.29x, lemons and limes (2612) 1.25x, milk excluding
#'   butter (2848) 1.93x. The old vintage converts both sides alike and
#'   closes (0.87x to 1.07x), as does product-level trade (2010 world cheese
#'   imports 4.73 Mt against 4.96 Mt of exports, dry whey 1.86 against 2.04
#'   Mt).
#'
#'   `"rebased"` multiplies each area's import and export of nuts,
#'   pineapples, olives, tomatoes and lemons by its median old/new ratio over
#'   2010-2013 -- the old vintage's level with the new one's change over
#'   time, as the palm-kernel fix already joins them -- and takes the net
#'   trade removed out of domestic supply and food. The ratio is clamped to
#'   `[0.2, 1]`, bounds that are methodological assumptions, not sourced
#'   values. A row whose net cut is not positive, or is not smaller than its
#'   food, is left as published. The old vintage is scaled to the published
#'   new one and the same correction is then applied to the scaled years, so
#'   1961-2009 follows the corrected level. At this selected-row rebase
#'   stage, each row keeps its incoming supply gap; production, stock change
#'   and other destinations are not directly changed. Later processing and
#'   gapfilling can change final outputs, as quantified below. Moved rows use
#'   `"FAOSTAT_FBS_New_rebased"` or `"FAOSTAT_FBS_Old_rebased"`, and the
#'   ratios are read from the pins whatever years are built.
#'
#'   This nonmilk default is a provisional model, not an observed allocation
#'   or proof of the old vintage's level. National accounts support its
#'   direction but also show counter-evidence. US pineapple food in the
#'   frozen 2010 build changes from 6.710 to 2.034006 Mt; USDA ERS's Fruit
#'   and Tree Nuts Supply and Availability workbook (tables G-43 and G-45,
#'   retrieved 2026-11-03) implies 1.793194 Mt fresh-weight availability.
#'   ERS discontinues domestic production in these tables. Adding all
#'   0.170 Mt of WHEP domestic production gives 1.963194 Mt: an analyst's
#'   generous sensitivity, not an observation or confidence bound.
#'   German tomato food changes from 3.282 to 1.564497 Mt in calendar 2011,
#'   against BLE table 4040500-0000's 2.049547 Mt for April 2011-March 2012
#'   (fresh and processed products in fresh weight). The correction moves
#'   toward that benchmark but undershoots it; the different annual periods
#'   prevent an exact matched-year error claim. These are compiled food
#'   availability accounts, not intake measurements, and can share national
#'   production/customs inputs with FAO. They do not establish country-level
#'   conversion factors, the old anchor or the bounds as measured truth.
#'   Sources: USDA ERS, *Fruit and Tree Nuts Yearbook Tables*, Supply and
#'   Availability, G-43 row 33 and G-45 C33:
#'   <https://www.ers.usda.gov/data-products/fruit-and-tree-nuts-data>.
#'   BLE/BZL, *Verbrauch von Gemüse nach Arten*, data status 2026-07-27,
#'   table 4040500-0000, C25 and
#'   Vorbemerkung A10:
#'   <https://www.bmel-statistik.de/fileadmin/daten/4040500-0000.xlsx>.
#'
#'   Milk stays as published unless `"rebased_with_milk"` is asked for
#'   (whep#1583). Converting each country's product trade with one factor
#'   per product on both sides closes the world, but puts 2010 imports
#'   anywhere from 61 to 128 Mt depending on the milk-equivalent basis
#'   (published 188.6 Mt, old vintage 94.3 Mt). Where the excess went is not
#'   observed: a cross-country regression associates about 30 Mt with
#'   imported whey entering feed, and nothing locates the rest.
#'   `"rebased_with_milk"` adds milk, taking its cut out of feed first, down
#'   to the area's old-vintage feed level, then out of food. That order is
#'   provisional. `"nuts_only"` rebases item 2551 alone; `"as_published"`
#'   keeps FAOSTAT's figures for every item, the behaviour before whep#1495.
#'
#'   **The default moves published values**, in the four fruit and vegetable
#'   items and, before 2010, in nuts. Measured on a real 2009-2011 build at
#'   2010, against `"nuts_only"`: imports/exports 2.54x to 1.06x for olives,
#'   1.77x to 0.94x for pineapples, 1.32x to 0.89x for tomatoes, 1.27x to
#'   1.04x for lemons; their food falls from 4.26 to 2.71, 27.57 to 18.64,
#'   142.58 to 133.79 and 13.26 to 12.53 Mt. All-item food falls from
#'   4,686.80 to 4,666.80 Mt (-0.43%) at 2010 and from 4,532.36 to 4,513.39
#'   Mt (-0.42%) at 2009. Milk rows do not change in this frozen comparison.
#'   Final feed increases by about 0.000215 Mt in 2010 and 0.000719 Mt over
#'   2009-2011 (0.000717 Mt is tomato feed). Olive-oil production
#'   increases by 2.743 kt over those years
#'   (2.557 kt in area 299), with processing and other-use spillovers too.
#'   Thus final production/feed invariance is not claimed. The repaired
#'   `"nuts_only"` is not the previous main ordering: rebasing after the
#'   vintage scaling also moves 2009 nuts against the rebase it replaces:
#'   food 13.72 to 13.29 Mt, and production and stock
#'   change back to their unrebased values in that comparison. FBS protein
#'   is derived from related standardized quantities, not an independent
#'   validation of the allocation. Its value over the rebased food moves
#'   to the old vintage's density (pineapples 1.9 to 2.8
#'   g/kg, old 2.7). `"rebased_with_milk"` further takes 2010 milk imports
#'   from 191.36 to 100.13 Mt (exports 97.76 to 86.64 Mt), milk food from
#'   520.32 to 477.95 Mt and milk feed from 79.68 to 41.85 Mt.
#' @param residue_backcast One of `"own_method"` (default),
#'   `"production_ratio"` or `"area_rate"`, selecting what crop residue
#'   (Straw, Other crop residues, Firewood) grows back along before the first
#'   year of the `crop_residues` pin, 1961 (whep#1508). Each (area, crop,
#'   residue item) keeps the ratio of its 1961 gross residue to a basis taken
#'   from the crop's primary production, and is then recovered and split into
#'   `production`, `feed` and `other_uses` as every 1961+ row is, so
#'   production equals feed plus other uses in every year. Rows carry the
#'   source `"historical_residue_<method>"`.
#'
#'   `"own_method"` grows each row along the basis its 1961 value was built
#'   on: residue computed from yield (cereals, and the non-cereals with an
#'   IPCC Table 11.2 line, whep#1561) along [calculate_crop_residues()]
#'   applied to the year's production and harvested area, the estimator that
#'   computes it from 1961 on, and every other row along its crop's
#'   production, since the pin's remaining residue is a residue:product
#'   ratio. `"production_ratio"` grows
#'   every row along production, holding residue per tonne of crop; it puts
#'   1955-1960 residue computed from yield 1.5-5.7% below the estimator.
#'   `"area_rate"` grows every row along harvested area, holding residue per
#'   hectare; it puts it 0.3-2.6% above.
#'
#'   **The default moves published values**, for residue items before 1961
#'   only. Before it, the extension grew residue uses along population and
#'   agricultural land and gave the residue no production, so the whole use
#'   was booked as a stock draw. Measured on a real 1955-1965 build, world
#'   residue production in 1955 / 1960 goes from none to 2,301 / 2,486 Mt
#'   (`"production_ratio"` 2,209 / 2,454, `"area_rate"` 2,392 / 2,506),
#'   against 3,038 Mt in 1961, and residue `stock_variation` from
#'   -2,681 / -2,906 Mt to -375 / -407 Mt under all three. What remains is
#'   the Soviet Union, Yugoslavia, Czechoslovakia and Belgium-Luxembourg,
#'   whose crop production does not reach before 1961 either (whep#102):
#'   their residue keeps the population and land fill, like their crops.
#'   World `stock_variation` over all items moves from -3,057 / -3,222 Mt to
#'   -751 / -723 Mt. No 1961-or-later value and no other item moves.
#' @param method_cbs_account How the published balance books FAOSTAT's
#'   stock change, losses, residuals and tourist consumption. The
#'   calibration never sees the last three; they are parked before source
#'   selection and restored afterwards.
#'   - `"source"` (default) publishes each as the source reported it, keyed
#'   on the dated reporting polity: a supplied stock change, zero included,
#'   is kept; one no source reports is `NA` (`source = "unobserved_stock"`),
#'   never a zero. `domestic_supply` is total physical domestic use: the
#'   calibrated destinies plus `losses` and `tourist_consumption`.
#'   FAOSTAT's `residuals` are statistical, not a use. The rest of the gap is
#'   `balance_discrepancy`, so on every key
#'   `production + import - export - stock_variation = domestic_supply +
#'   residuals + balance_discrepancy`, an `NA` stock counting as none.
#'   FABIO's balance formula also leaves `residuals` out of `domestic_use`
#'   (`fineprint-global/fabio` commit 66a9298, `R/03_1a_build_cbs.R`), but
#'   its later rebalancing (`R/03_1b_balance_cbs.R`) folds residuals into its
#'   `balancing` term and reallocates a negative one into stock, other uses,
#'   processing and food. That shifts a statistical quantity into the uses,
#'   so it is not done here; the residual stays visible instead.
#'   - `"balance_residual"` is the earlier contract: `stock_variation` is
#'   whatever closes the calibrated balance, so losses, residuals and any
#'   statistical gap read as inventory change, and none of the three is
#'   published.
#'
#'   Measured on 2015-2020 (all areas, all years summed): `"source"`
#'   publishes 3,570 Mt of `losses`, 33.6 Mt of `tourist_consumption`,
#'   -181 Mt of `residuals` (1,188 Mt in absolute value) and -233 Mt of
#'   `balance_discrepancy` (1,728 Mt). Net `stock_variation` falls from
#'   3,764 Mt to 543 Mt, and 56,903 of 133,957 keys carry an unobserved one.
#'   `domestic_supply` rises from 130,312 Mt to 133,913 Mt (+2.8%), the
#'   losses and tourist use it now includes. Spain's olives at 2015 publish
#'   FAOSTAT's zero stock change and its -3,113 kt residual where the old
#'   contract booked a -2,709 kt stock draw.
#'
#'   Independently of this choice, the older FAOSTAT balances (the FBS before
#'   2014 and both old commodity balances) sign stock change as a withdrawal
#'   (FAO 2001, *Food Balance Sheets: A Handbook*, ch. II, "Changes in
#'   Stocks"), the current ones as an addition. Measured on the pins, the
#'   balance closes under those conventions on 99.8% to 100% of the old
#'   rows with a nonzero stock and 99.7% of the current FBS ones. Old stocks
#'   are now negated on read. The production imputed for a row that reports
#'   none therefore adds the stock change instead of subtracting it. That
#'   moves 2,945 production keys at 2015-2020 (49.4 Mt in absolute value, net
#'   -35 Mt of 132,479 Mt). For example, Indonesia's 2015 wheat goes from
#'   1,984 kt to none, and Malaysia's 2020 palm kernel oil from 760 kt to
#'   2,178 kt.
#'
#' @param method_balance Final supply-use balancing method. One of `"legacy"`
#'   (default), `"stone_byron_discrepancy"`, or `"stone_byron_exact"`.
#'   - `"legacy"` keeps the existing sequential balancing in
#'     `.cbs_final_balance()` (`0.00e+00` change to default outputs).
#'   - `"stone_byron_discrepancy"` reconciles each `(year, polity, item)` row
#'     with [reconcile_cbs_balances()] (`closure = "discrepancy"`), weighting
#'     adjustments by observation reliability (flag/source provenance and any
#'     propagated `value_sd_log`) and recording an explicit signed
#'     `balance_discrepancy` element alongside `method_balance`.
#'   - `"stone_byron_exact"` runs the same bounded variance-weighted GLS
#'     reconciliation with `closure = "exact"` (`balance_discrepancy == 0`).
#'
#'   Measured on a real 2010-2013 build (80,617 keys, `method_cbs_account =
#'   "source"`): `abs(balance_discrepancy)` falls from 998.12 Mt (`"legacy"`)
#'   to 133.96 Mt (`"stone_byron_discrepancy"`, -86.6%) and 0.00 Mt
#'   (`"stone_byron_exact"`), with 100% accounting closure under all three;
#'   official `"A"` cells move by a median 0.004% (12.82 Mt total under
#'   `"stone_byron_discrepancy"`, 25.19 Mt under `"stone_byron_exact"`).
#' @param backcast_method Pre-1961 historical destiny backcasting method passed
#'   to `.cbs_extend_historical()`. One of `"legacy"` (default) or
#'   `"ssm_proxy"` (state-space proxy backcasting with income-adjusted
#'   population drivers and robust 1961-1965 anchoring). Measured on a real
#'   1955-1965 build, `"ssm_proxy"` adds 17,828 pre-1961 rows (2,805 keys) and
#'   leaves 1961-1965 totals unchanged.
#' @param combine_mode Multi-source consolidation mode passed to
#'   `.cbs_combine_sources()`. One of `"priority"` (default, vintage hierarchy
#'   with `0.00e+00` change) or `"precision"` (inverse-variance log-scale
#'   pooling with `method_consolidation` and `conflict_flag`).
#' @param reconcile_mirror Logical scalar. If `FALSE` (default), trade
#'   imputation uses unilateral reporter totals (`faostat-trade-totals` plus
#'   `fishstat-trade`). If `TRUE`, reconciles bilateral trade mirrors through
#'   [reconcile_trade_matrix()] (`.cbs_reconcile_bilateral_trade()`) before
#'   trade recovery and imputation, attaching `trade_mirror_summary` and
#'   `trade_mirror_residuals` attributes.
#' @param include_uncertainty Logical scalar. If `FALSE` (default), returns the
#'   lean standard CBS schema. If `TRUE`, propagates opt-in per-row uncertainty
#'   columns (`imputation_status`, `value_sd_log`, `value_lower`, and
#'   `value_upper`, 90% log-normal intervals) from source consolidation,
#'   historical backcasting, and flag/source provenance.
#'
#' @returns A validated list of class `"whep_cbs_options"`.
#' @export
#' @examples
#' cbs_options()
cbs_options <- function(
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
) {
  if (!rlang::is_bool(reconcile_mirror)) {
    cli::cli_abort(
      "{.arg reconcile_mirror} must be {.code TRUE} or {.code FALSE}."
    )
  }
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  structure(
    list(
      trade_recovery = rlang::arg_match(trade_recovery),
      trade_zero = rlang::arg_match(trade_zero),
      share_overflow = rlang::arg_match(share_overflow),
      negative_supply = rlang::arg_match(negative_supply),
      hist_trade_scale = rlang::arg_match(hist_trade_scale),
      export_share_overflow = rlang::arg_match(export_share_overflow),
      export_share_basis = rlang::arg_match(export_share_basis),
      seed_backcast = rlang::arg_match(seed_backcast),
      aggregate_proxy = rlang::arg_match(aggregate_proxy),
      unmatched_processing = rlang::arg_match(unmatched_processing),
      silk_basis = rlang::arg_match(silk_basis),
      silk_duplicate_use = rlang::arg_match(silk_duplicate_use),
      tobacco_leaf_use = rlang::arg_match(tobacco_leaf_use),
      fbs_trade_basis = rlang::arg_match(fbs_trade_basis),
      residue_backcast = rlang::arg_match(residue_backcast),
      method_cbs_account = rlang::arg_match(method_cbs_account),
      method_balance = rlang::arg_match(method_balance),
      backcast_method = rlang::arg_match(backcast_method),
      combine_mode = rlang::arg_match(combine_mode),
      reconcile_mirror = reconcile_mirror,
      include_uncertainty = include_uncertainty
    ),
    class = "whep_cbs_options"
  )
}

#' Build commodity balance sheets
#'
#' @description
#' Construct commodity balance sheets (CBS) from raw FAOSTAT data.
#' This is a convenience wrapper that chains the three pipeline steps:
#'
#' 1. `.read_cbs()` — read & reformat FAOSTAT CBS data.
#' 2. `.fix_cbs()` — processing calibration, trade imputation,
#'    destiny filling, and final balancing.
#' 3. `.qc_cbs()` — flag data-quality anomalies.
#'
#' @param primary_all A tibble of primary production, as returned by
#'   [build_primary_production()].
#' @param start_year Integer. First year to include. Default `1850`.
#' @param end_year Integer. Last year to include. Default `2023`.
#' @param smooth_carry_forward Logical. If `TRUE`, carry-forward tails
#'   are replaced with a linear trend. Default `FALSE`.
#' @param example Logical. If `TRUE`, return a small hardcoded example
#'   tibble instead of reading remote data. Default `FALSE`.
#' @param historical_data Optional harmonized historical CBS or production rows
#'   to add before the CBS historical extension. May be a data frame or a path
#'   to a parquet/csv file. CBS-shaped rows should provide `year`, `value`,
#'   one of `area_code` or `polity_area_code`, one of `item_cbs_code` or
#'   `item_prod_code`, and preferably `element`. Production-shaped rows without
#'   `element` are accepted as `production` when their unit is tonnes.
#'   **Rice supplied here is assumed to be on a paddy (rough-rice)
#'   basis** and is multiplied by the paddy-to-milled extraction rate,
#'   matching [build_primary_production()]; pre-divide by that rate if the
#'   series is already milled. Default `NULL`.
#' @param format One of `"long"` (default) or `"wide"`. `"long"` returns one row
#'   per element. `"wide"` pivots the elements into columns, adds the live-animal
#'   rows that the FAO sheet omits, and checks the supply-use identity. Both are
#'   the same dataset; `"wide"` is what the IO model and the extensions consume.
#' @param options Policy and methodology options created by [cbs_options()].
#' @param .fixed_data Optional tibble with the same structure as the
#'   output of the internal `.read_cbs() |> .fix_cbs()` steps. When
#'   supplied, `primary_all` is ignored and the pipeline skips directly
#'   to `.qc_cbs()`. Its `source_accounts` attribute, or else its own
#'   `stock_variation`, `losses`, `residuals` and `tourist_consumption` rows,
#'   are the account observations `method_cbs_account` restores. Default
#'   `NULL`.
#'
#' @returns For `format = "long"`, a tibble with columns: `year`, legacy numeric
#'   `area_code`, numeric `polity_area_code`, `reporting_polity_code`,
#'   `reporting_polity_name`, `reporting_polity_has_geometry`,
#'   `item_cbs_code`, `element` (e.g. `"production"`, `"import"`, `"food"`),
#'   `value`, `source`, `fao_flag` and `method_cbs_account`. The elements
#'   include `losses`, `residuals`, `tourist_consumption` and
#'   `balance_discrepancy` under `method_cbs_account = "source"`; see that
#'   argument for the identity they close. For `format = "wide"`, the elements
#'   become one column each, `stock_variation` is split into the non-negative
#'   `stock_addition` and `stock_withdrawal` (both `NA` where the stock change
#'   is unobserved), and `domestic_supply` is total physical use excluding
#'   `export`. The `source_accounts` attribute holds the selected account
#'   observations; `input_accounts` the raw ones, in each source's own code,
#'   unit, sign and pin version; and `unmatched_source_accounts` any
#'   observation on a key the balance does not carry. A `unit` column says each row's denomination:
#'   `"tonnes"`, or `"heads"` for the live-animal rows (see [get_wide_cbs()]).
#'
#'   The `palm_kernel_support` attribute records the queried old-vintage
#'   history and annual new-vintage oil proxy support, including supplied
#'   empty inputs, row counts and partial-member exclusions. Reading that
#'   support does not expand the requested output years.
#'
#'   `fao_flag` is FAOSTAT's own observation-status code for the value, taken
#'   from the source that `source` names (`"A"` official, `"E"` estimated,
#'   `"I"` imputed, `"S"` standardized, `"SD"`, `"X"`). It is `NA` wherever
#'   the number is not one FAOSTAT published under a flag: a WHEP-derived row
#'   (the processing pathway, the destiny gap-fills, the pre-1961 historical
#'   extension), a row whose source carries no flag, and a row summed or
#'   averaged from parts whose flags disagree. The flag is a claim about the
#'   value, so it is dropped rather than guessed when the parts do not agree.
#'   Trade filled from a standalone record carries that record's source and
#'   flag, including an unknown flag for the legacy FishStat input. A mixed
#'   or partly unflagged trade sum has no single observation flag. Trade
#'   derived from the balance is labelled `"trade_balance_residual"`;
#'   an unsupported working zero is labelled `"trade_default_zero"`.
#'   Rows sourced from `"FAOSTAT_prod"` are `NA` today because
#'   [build_primary_production()] does not carry the flag out of the
#'   production pin.
#'
#'   Both formats retain a `residue_feed_kgdm` attribute with the crop-mix
#'   dry-matter content behind their residue feed, including the selected
#'   historical back-cast. The feed allocator uses this provenance; formats
#'   such as CSV that discard attributes cannot preserve it. Custom balances
#'   without it retain the residue reader and warn on uncovered feed rows.
#'
#' @export
#'
#' @examples
#' build_commodity_balances(example = TRUE)
build_commodity_balances <- function(
  primary_all,
  start_year = 1850,
  end_year = 2023,
  smooth_carry_forward = FALSE,
  example = FALSE,
  historical_data = NULL,
  format = c("long", "wide"),
  options = cbs_options(),
  .fixed_data = NULL
) {
  format <- rlang::arg_match(format)
  options <- .validate_cbs_options(options)
  if (example) {
    return(
      if (format == "wide") {
        .example_get_wide_cbs()
      } else {
        .example_build_commodity_bal()
      }
    )
  }
  if (format == "wide" && missing(primary_all)) {
    cli::cli_abort(c(
      "{.arg primary_all} is required when {.arg format} is {.val wide}.",
      "i" = "The live-animal rows are derived from primary production."
    ))
  }
  scale_log <- NULL
  unc_lookup <- NULL
  sb_unc_lookup <- NULL
  mirror_summary <- NULL
  mirror_residuals <- NULL
  bilat_reconciled <- NULL
  bal_reconcile <- NULL
  residue_kgdm <- attr(.fixed_data, "residue_feed_kgdm")
  # Supplied balances carry their ledger as an attribute; without one, their
  # own account rows are the observations.
  source_accounts <- attr(.fixed_data, "source_accounts") %||%
    .cbs_account_rows(.fixed_data)
  input_accounts <- attr(.fixed_data, "input_accounts")
  palm_support <- attr(.fixed_data, "palm_kernel_support")
  if (is.null(.fixed_data)) {
    # Hand `primary_all` to `.read_cbs()` through a one-shot box and clear the
    # local reference (or strip `.cb_extracts` when `format == "wide"`) before
    # piping into `.fix_cbs()`, so neither `raw` nor the ~1.5 GB `.cb_extracts`
    # stays pinned across `.cbs_extend_historical()` and `.fix_cbs()` (whep#777).
    raw_env <- new.env(parent = emptyenv())
    if (!missing(primary_all)) {
      raw_env$primary_all <- primary_all
      if (format == "long") {
        primary_all <- NULL
      } else if (!is.null(attr(primary_all, ".cb_extracts"))) {
        attr(primary_all, ".cb_extracts") <- NULL
      }
    }
    fixed <- .read_cbs(
      .cbs_pop_primary(raw_env),
      start_year,
      end_year,
      historical_data,
      share_overflow = options$share_overflow,
      negative_supply = options$negative_supply,
      hist_trade_scale = options$hist_trade_scale,
      seed_backcast = options$seed_backcast,
      aggregate_proxy = options$aggregate_proxy,
      silk_basis = options$silk_basis,
      silk_duplicate_use = options$silk_duplicate_use,
      tobacco_leaf_use = options$tobacco_leaf_use,
      fbs_trade_basis = options$fbs_trade_basis,
      residue_backcast = options$residue_backcast,
      combine_mode = options$combine_mode,
      backcast_method = options$backcast_method,
      reconcile_mirror = options$reconcile_mirror,
      method_balance = options$method_balance,
      include_uncertainty = options$include_uncertainty
    ) |>
      .fix_cbs(
        trade_recovery = options$trade_recovery,
        trade_zero = options$trade_zero,
        export_share_overflow = options$export_share_overflow,
        unmatched_processing = options$unmatched_processing,
        export_share_basis = options$export_share_basis,
        method_balance = options$method_balance,
        defer_balance = !identical(options$method_balance, "legacy"),
        reconcile_mirror = options$reconcile_mirror,
        include_uncertainty = options$include_uncertainty
      )
    scale_log <- attr(fixed, ".hist_trade_scale_log")
    unc_lookup <- attr(fixed, ".cbs_unc_lookup")
    sb_unc_lookup <- attr(fixed, ".cbs_sb_unc_lookup")
    mirror_summary <- attr(fixed, "trade_mirror_summary")
    mirror_residuals <- attr(fixed, "trade_mirror_residuals")
    bilat_reconciled <- attr(fixed, "bilateral_reconciled")
    residue_kgdm <- attr(fixed, "residue_feed_kgdm")
    source_accounts <- attr(fixed, "source_accounts")
    input_accounts <- attr(fixed, "input_accounts")
    palm_support <- attr(fixed, "palm_kernel_support")
    for (a in c(
      ".hist_trade_scale_log",
      ".cbs_unc_lookup",
      ".cbs_sb_unc_lookup",
      ".years",
      ".fao_trade",
      "trade_mirror_summary",
      "trade_mirror_residuals",
      "bilateral_reconciled",
      "residue_feed_kgdm",
      "source_accounts",
      "input_accounts",
      "palm_kernel_support"
    )) {
      if (!is.null(attr(fixed, a))) {
        attr(fixed, a) <- NULL
      }
    }
  } else {
    if (!is.null(historical_data)) {
      cli::cli_warn(
        "{.arg historical_data} is ignored when {.arg .fixed_data} is supplied."
      )
    }
    defaults <- cbs_options()
    live_fixed <- c(
      "method_cbs_account",
      "method_balance",
      "include_uncertainty"
    )
    ignored_opts <- setdiff(names(defaults), live_fixed)
    for (opt_name in ignored_opts) {
      if (!identical(options[[opt_name]], defaults[[opt_name]])) {
        cli::cli_warn(
          "{.arg {opt_name}} is ignored when {.arg .fixed_data} is supplied."
        )
      }
    }
    fixed <- data.table::copy(.fixed_data)
  }
  fixed <- dplyr::mutate(fixed, value = .round_reproducible(.data$value))
  fixed <- .qc_cbs(fixed, smooth = smooth_carry_forward)
  fixed <- .format_cbs_output(fixed)
  long <- .report_negative_cbs_values(
    fixed,
    negative_supply = if (is.null(.fixed_data)) options$negative_supply
  )
  rm(fixed)
  .maybe_gc(nrow(long))
  source_accounts <- .cbs_account_ledger(source_accounts)
  long <- .cbs_restore_accounts(
    long,
    source_accounts,
    options$method_cbs_account
  )
  unmatched_accounts <- attr(long, "unmatched_source_accounts")
  if (!identical(options$method_balance, "legacy")) {
    long <- .cbs_reconcile_stone_byron(
      long,
      method_balance = options$method_balance,
      unc_lookup = sb_unc_lookup
    )
    bal_reconcile <- attr(long, "balance_reconciliation")
  }
  if (is.null(.fixed_data) && identical(options$combine_mode, "precision")) {
    long <- .cbs_attach_consolidation(long, unc_lookup)
  }
  if (isTRUE(options$include_uncertainty)) {
    long <- .finalise_cbs_uncertainty(long, unc_lookup = unc_lookup)
  }
  if (!is.null(unmatched_accounts)) {
    attr(long, "unmatched_source_accounts") <- unmatched_accounts
  }
  attr(long, "hist_trade_scale_log") <- scale_log
  # Keep the exact crop mix behind the feed rows, including the backcast
  # method selected above, for the downstream feed allocator (whep#1556).
  attr(long, "residue_feed_kgdm") <- residue_kgdm
  attr(long, "source_accounts") <- source_accounts
  attr(long, "input_accounts") <- input_accounts
  attr(long, "palm_kernel_support") <- palm_support
  if (!is.null(bal_reconcile)) {
    attr(long, "balance_reconciliation") <- bal_reconcile
  }
  if (!is.null(mirror_summary)) {
    attr(long, "trade_mirror_summary") <- mirror_summary
    attr(long, "trade_mirror_residuals") <- mirror_residuals
  }
  if (!is.null(bilat_reconciled)) {
    attr(long, "bilateral_reconciled") <- bilat_reconciled
  }

  if (format == "long") {
    return(long)
  }
  wide <- .cbs_long_to_wide(long, primary_all, start_year:end_year)
  attr(wide, "hist_trade_scale_log") <- scale_log
  attr(wide, "palm_kernel_support") <- palm_support
  if (!is.null(bal_reconcile)) {
    attr(wide, "balance_reconciliation") <- bal_reconcile
  }
  if (!is.null(mirror_summary)) {
    attr(wide, "trade_mirror_summary") <- mirror_summary
    attr(wide, "trade_mirror_residuals") <- mirror_residuals
  }
  if (!is.null(bilat_reconciled)) {
    attr(wide, "bilateral_reconciled") <- bilat_reconciled
  }
  wide
}

.cbs_pop_primary <- function(box) {
  val <- box$primary_all
  box$primary_all <- NULL
  val
}

.validate_cbs_options <- function(options) {
  if (!inherits(options, "whep_cbs_options")) {
    cli::cli_abort(
      "{.arg options} must be created with {.fn cbs_options}.",
      class = "whep_cbs_invalid_options"
    )
  }
  do.call(cbs_options, unclass(options))
}

#' Step 1: Read and reformat FAOSTAT CBS data
#'
#' @description
#' Read raw FAOSTAT food balance sheets, commodity balances, trade data,
#' crop residues and primary production, combine sources (selecting the
#' best value among FBS-new, FBS-old, CBS-crops, CBS-animals), and
#' extend the series back to 1850 using historical trade data.
#'
#' No processing calibration or balancing is applied at this stage.
#' For the fully processed CBS, pipe into `.fix_cbs()`.
#'
#' The returned tibble carries `years` as an attribute so that
#' `.fix_cbs()` can reuse it without reloading.
#'
#' @param primary_all A tibble of primary production, as returned by
#'   [build_primary_production()].
#' @param start_year Integer. First year to include. Default `1850`.
#' @param end_year Integer. Last year to include. Default `2023`.
#'
#' @returns A tibble in long format with columns:
#'   `year`, `area`, `area_code`, `item_cbs`, `item_cbs_code`,
#'   `element`, `source`, `value`.
#'
#'   The `source` column indicates data provenance:
#'   * `"Primary"` — direct FAOSTAT production data.
#'   * `"FBS_New"`, `"FBS_Old"`, `"mean"` — food balance sheet selection.
#'   * `"historical_fill"` — pre-1961 historical extension.
#'   * `"historical_fill_negative_supply"`, `"historical_fill_floored_supply"`
#'     — the same, for a key whose reconstructed supply was negative
#'     (whep#1065), under `negative_supply = "report"` or `"floor"`.
#'
#' @keywords internal
#' @noRd
.read_cbs <- function(
  primary_all,
  start_year = 1850,
  end_year = 2023,
  historical_data = NULL,
  share_overflow = .cbs_share_overflow_choices(),
  negative_supply = .cbs_negative_supply_choices(),
  hist_trade_scale = .hist_trade_scale_choices(),
  seed_backcast = .cbs_seed_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices(),
  silk_basis = .silk_basis_choices(),
  silk_duplicate_use = .silk_duplicate_use_choices(),
  tobacco_leaf_use = .tobacco_leaf_use_choices(),
  fbs_trade_basis = .fbs_trade_basis_choices(),
  residue_backcast = .cbs_residue_backcast_choices(),
  combine_mode = .cbs_combine_mode_choices(),
  backcast_method = .cbs_backcast_method_choices(),
  reconcile_mirror = FALSE,
  method_balance = .cbs_method_balance_choices(),
  include_uncertainty = FALSE
) {
  combine_mode <- rlang::arg_match(combine_mode, .cbs_combine_mode_choices())
  backcast_method <- rlang::arg_match(
    backcast_method,
    .cbs_backcast_method_choices()
  )
  method_balance <- rlang::arg_match(
    method_balance,
    .cbs_method_balance_choices()
  )
  if (!rlang::is_bool(reconcile_mirror)) {
    cli::cli_abort(
      "{.arg reconcile_mirror} must be {.code TRUE} or {.code FALSE}."
    )
  }
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  output_years <- start_year:end_year

  # FAOSTAT CBS data begins at 1961. When historical extension is needed,
  # we must also read the FAOSTAT anchor years for destiny-share estimation.
  # The output is trimmed to output_years at the end.
  needs_historical <- start_year < 1962L
  years <- if (needs_historical) {
    start_year:max(end_year, 1965L)
  } else {
    output_years
  }

  # 1. Read inputs
  cli::cli_progress_step("Reading CBS inputs")
  inputs <- .cbs_read_inputs(
    primary_all,
    years,
    hist_trade_scale = hist_trade_scale,
    silk_basis = silk_basis,
    silk_duplicate_use = silk_duplicate_use,
    tobacco_leaf_use = tobacco_leaf_use,
    fbs_trade_basis = fbs_trade_basis,
    residue_backcast = residue_backcast,
    aggregate_proxy = aggregate_proxy
  )
  rm(primary_all)

  # 2. Build first raw CBS (combine sources, select best)
  cli::cli_progress_step("Combining CBS sources")
  use_sb <- !identical(method_balance, "legacy")
  need_src_unc <- isTRUE(include_uncertainty) ||
    (use_sb && identical(combine_mode, "precision"))
  need_hist_unc <- isTRUE(include_uncertainty) ||
    (use_sb && identical(backcast_method, "ssm_proxy") && start_year < 1961L)
  track_src_meta <- identical(combine_mode, "precision") || need_src_unc
  cbs_raw0 <- if (track_src_meta) {
    .cbs_combine_sources(
      inputs,
      combine_mode = combine_mode,
      include_uncertainty = need_src_unc
    )
  } else {
    .cbs_combine_sources(inputs)
  }
  source_accounts <- data.table::copy(attr(cbs_raw0, "source_accounts"))
  palm_support <- attr(cbs_raw0, "palm_kernel_support")
  input_accounts <- dplyr::bind_rows(
    lapply(inputs, attr, which = "source_accounts")
  )
  residue_feed_kgdm <- inputs$residue_feed_kgdm
  hist_trade_scale_log <- attr(inputs$trade_hist, "hist_trade_scale_log")
  # Release raw CBS inputs no longer needed after source combination (whep#777).
  for (nm in c(
    "fbs_new",
    "fbs_old",
    "palm_support",
    "cbs_crops",
    "cbs_animals",
    "cbs_new",
    "trade_hist",
    "primary_cbs",
    "crop_residues",
    "residue_feed_kgdm",
    "fbs_rebase"
  )) {
    inputs[[nm]] <- NULL
  }
  src_meta <- NULL
  if (track_src_meta) {
    parked_src <- .cbs_park_unc_lookup(cbs_raw0)
    cbs_raw0 <- parked_src$data
    src_meta <- parked_src$lookup
    rm(parked_src)
  }
  historical_rows <- .prepare_historical_cbs(
    historical_data,
    years = output_years
  )
  if (nrow(historical_rows) > 0L) {
    cli::cli_alert_info(
      "Adding {nrow(historical_rows)} harmonized historical CBS row{?s}"
    )
    # Historical account rows join the ledger and, like the FAOSTAT ones,
    # stay out of the calibration.
    source_accounts <- dplyr::bind_rows(
      source_accounts,
      dplyr::filter(historical_rows, element %in% .cbs_account_elements())
    )
    cbs_raw0 <- dplyr::bind_rows(cbs_raw0, historical_rows) |>
      .collapse_cbs_observations() |>
      dplyr::filter(!element %in% .cbs_account_only_elements())
  }
  rm(historical_rows)
  .maybe_gc(nrow(cbs_raw0))

  # 3. Historical extension
  cli::cli_progress_step("Extending CBS historical series")
  cbs_raw <- if (identical(backcast_method, "legacy") && !need_hist_unc) {
    .cbs_extend_historical(
      cbs_raw0,
      inputs,
      years,
      share_overflow = share_overflow,
      negative_supply = negative_supply,
      seed_backcast = seed_backcast,
      aggregate_proxy = aggregate_proxy
    )
  } else {
    .cbs_extend_historical(
      cbs_raw0,
      inputs,
      years,
      share_overflow = share_overflow,
      negative_supply = negative_supply,
      seed_backcast = seed_backcast,
      aggregate_proxy = aggregate_proxy,
      backcast_method = backcast_method,
      include_uncertainty = need_hist_unc
    )
  }
  rm(cbs_raw0)
  for (nm in c(
    "primary_cbs_area",
    "gdp_pop",
    "land_areas_wide",
    "residue_backcast"
  )) {
    inputs[[nm]] <- NULL
  }
  .maybe_gc(nrow(cbs_raw))

  # Trim to requested years and attach context for downstream
  cbs_raw <- .filter_years(cbs_raw, output_years)
  unc_lookup <- NULL
  sb_unc_lookup <- NULL
  if (track_src_meta || need_hist_unc) {
    parked_hist <- .cbs_park_unc_lookup(cbs_raw)
    cbs_raw <- parked_hist$data
    unc_lookup <- .cbs_merge_unc_lookups(parked_hist$lookup, src_meta)
    if (use_sb) {
      sb_unc_lookup <- .cbs_build_sb_unc_lookup(
        hist_lk = parked_hist$lookup,
        src_lk = src_meta,
        combine_mode = combine_mode,
        backcast_method = backcast_method
      )
    }
    rm(parked_hist)
  }
  rm(src_meta)
  attr(cbs_raw, "source_accounts") <- source_accounts
  attr(cbs_raw, "input_accounts") <- input_accounts
  attr(cbs_raw, "palm_kernel_support") <- palm_support
  attr(cbs_raw, ".years") <- output_years
  attr(cbs_raw, "residue_feed_kgdm") <- residue_feed_kgdm
  attr(cbs_raw, ".hist_trade_scale_log") <- hist_trade_scale_log
  if (!is.null(unc_lookup)) {
    attr(cbs_raw, ".cbs_unc_lookup") <- unc_lookup
  }
  if (use_sb) {
    attr(cbs_raw, ".cbs_sb_unc_lookup") <- sb_unc_lookup %||%
      data.table::data.table()
  }

  # Aggregate FAOSTAT + FishStat trade to CBS item level for imputation
  # Both aggregates are reduced to their mass rows first: this attribute is the
  # tonnes-denominated trade the imputation reads, and the FAOSTAT record also
  # carries live-animal head counts (whep#865).
  uni_trade <- .cbs_all_trade(
    inputs$fao_trade,
    inputs$fishstat_trade
  )
  rm(inputs)
  if (isTRUE(reconcile_mirror)) {
    mirror_closure <- if (identical(method_balance, "stone_byron_exact")) {
      "exact"
    } else {
      "discrepancy"
    }
    bilat_raw <- .cbs_read_bilateral_trade(
      years = output_years,
      silk_basis = silk_basis
    )
    mirrored <- .cbs_prepare_mirror_trade(
      bilat_trade = bilat_raw,
      uni_trade = uni_trade,
      closure = mirror_closure,
      include_uncertainty = include_uncertainty
    )
    attr(cbs_raw, ".fao_trade") <- mirrored$trade
    attr(cbs_raw, "trade_mirror_summary") <- mirrored$summary
    attr(cbs_raw, "trade_mirror_residuals") <- mirrored$residuals
    attr(cbs_raw, "bilateral_reconciled") <- mirrored$bilateral_reconciled
  } else {
    attr(cbs_raw, ".fao_trade") <- uni_trade
  }
  cbs_raw
}

#' Step 2: Apply processing calibration and balancing to CBS
#'
#' @description
#' Applies the data corrections and balancing steps that were originally
#' in `Global/R/commodity_balances.r`.
#'
#' **Steps applied:**
#' * Processing coefficient calibration (global).
#' * Re-estimate processed products.
#' * Redistribute non-processed items.
#' * Trade and domestic supply imputation.
#' * Destiny gap-filling (food, feed, processing, other_uses).
#' * Second round of processed products.
#' * Reclassify processing → other_uses.
#' * Final balance (clamp DS ≥ 0, fix exports, default destiny).
#'
#' @param df A tibble from `.read_cbs()`. Expects `.years`
#'   attribute (set automatically by `.read_cbs()`).
#' @param trade_zero One of `"prefer_record"` (default) or `"keep"`. See
#'   [build_commodity_balances()].
#' @param trade_recovery One of `"byproduct_residual"` (default),
#'   `"pass_through"`, `"net_import"` or `"none"`. See
#'   [build_commodity_balances()].
#' @param export_share_overflow One of `"report"` (default), `"drop"` or
#'   `"abort"`. See [build_commodity_balances()].
#' @param unmatched_processing One of `"other_uses"` (default),
#'   `"processing"` or `"redistribute"`. See [build_commodity_balances()].
#' @param export_share_basis One of `"current"` (default), `"processed"` or
#'   `"snapshot"`. See [build_commodity_balances()].
#'
#' @returns The same tibble with calibrated, imputed, and balanced values.
#'
#' @keywords internal
#' @noRd
.fix_cbs <- function(
  df,
  trade_recovery = .cbs_trade_recovery_choices()[[1]],
  trade_zero = "prefer_record",
  export_share_overflow = .cbs_export_overflow_choices(),
  unmatched_processing = .cbs_unmatched_proc_choices(),
  export_share_basis = .cbs_export_basis_choices(),
  method_balance = .cbs_method_balance_choices(),
  defer_balance = FALSE,
  reconcile_mirror = FALSE,
  include_uncertainty = FALSE
) {
  method_balance <- rlang::arg_match(
    method_balance,
    .cbs_method_balance_choices()
  )
  if (!rlang::is_bool(reconcile_mirror)) {
    cli::cli_abort(
      "{.arg reconcile_mirror} must be {.code TRUE} or {.code FALSE}."
    )
  }
  years <- attr(df, ".years") %||% 1850:2023
  fao_trade_cbs <- attr(df, ".fao_trade")
  unc_lookup <- attr(df, ".cbs_unc_lookup")
  sb_unc_lookup <- attr(df, ".cbs_sb_unc_lookup")
  carry_names <- c(
    ".hist_trade_scale_log",
    ".cbs_unc_lookup",
    ".cbs_sb_unc_lookup",
    "trade_mirror_summary",
    "trade_mirror_residuals",
    "bilateral_reconciled",
    "residue_feed_kgdm",
    "source_accounts",
    "input_accounts",
    "palm_kernel_support"
  )
  carry_attrs <- stats::setNames(
    lapply(carry_names, function(nm) attr(df, nm)),
    carry_names
  )
  cbs <- df
  rm(df)

  # Strip attributes so no intermediate step carries large ledgers downstream,
  # and overwrite one `cbs` binding per stage so prior 10M-row copies release
  # immediately rather than accumulating ~14.6 GB live in this frame (whep#777).
  for (nm in c(".years", ".fao_trade", carry_names)) {
    if (!is.null(attr(cbs, nm))) {
      attr(cbs, nm) <- NULL
    }
  }

  # 4. Processing coefficients (global calibration)
  cli::cli_progress_step("Calibrating processing coefficients")
  proc_result <- .cbs_calibrate_processing(cbs)

  # 5. Re-estimate processed products
  cli::cli_progress_step("Adding processed products")
  cbs <- .cbs_add_processed(
    cbs,
    proc_result,
    years
  )
  # The `"processed"` export-share basis of step 9 (whep#1143).
  proc_result$cbs_glob_processed <- .cbs_world_trade_supply(cbs)

  # Extract source provenance once for all remaining steps.
  # Each step re-joins the same lookup at its end.
  src_lookup <- .extract_source_lookup(cbs)
  .maybe_gc(nrow(cbs))

  # 6. Redistribute non-processed items
  cli::cli_progress_step("Redistributing non-processed items")
  cbs <- .cbs_redistribute_notprocessed(
    cbs,
    proc_result$processd_raw,
    src_lookup = src_lookup,
    unmatched_processing = unmatched_processing
  )
  proc_result$processd_raw <- NULL
  .maybe_gc(nrow(cbs))

  mirror_summary <- carry_attrs[["trade_mirror_summary"]]
  mirror_residuals <- carry_attrs[["trade_mirror_residuals"]]
  bilat_reconciled <- carry_attrs[["bilateral_reconciled"]]
  if (
    isTRUE(reconcile_mirror) &&
      is.null(mirror_summary) &&
      !is.null(fao_trade_cbs) &&
      nrow(fao_trade_cbs) > 0L
  ) {
    mirror_closure <- if (identical(method_balance, "stone_byron_exact")) {
      "exact"
    } else {
      "discrepancy"
    }
    rec_tr <- .cbs_reconcile_mirror_input(
      fao_trade_cbs,
      closure = mirror_closure,
      include_uncertainty = include_uncertainty
    )
    fao_trade_cbs <- rec_tr$trade
    mirror_summary <- rec_tr$summary
    mirror_residuals <- rec_tr$residuals
    bilat_reconciled <- rec_tr$bilateral_reconciled
  }

  # 6b. Recover trade the CBS row set cannot see. Default is
  # "byproduct_residual" (whep#762, whep#1450).
  if (trade_recovery != "none") {
    cli::cli_progress_step("Recovering trade-only rows")
    recovered <- .cbs_trade_recovery_rows(
      cbs,
      fao_trade_cbs,
      years,
      method = trade_recovery
    )
    cbs <- .cbs_bind_recovered(cbs, recovered)
    src_lookup <- .add_recovered_sources(src_lookup, recovered)
    rm(recovered)
  }

  # 7. Impute trade and domestic supply
  cli::cli_progress_step("Imputing trade and domestic supply")
  cbs <- .cbs_impute_trade(
    cbs,
    fao_trade_cbs,
    src_lookup = src_lookup,
    trade_zero = trade_zero
  )
  rm(fao_trade_cbs)
  # Step 7 may replace a CBS observation with a standalone trade record.
  # Later pivot cycles must retain the winning source, not restore the old one.
  src_lookup <- .extract_source_lookup(cbs)
  .maybe_gc(nrow(cbs))

  # 8. Fill destiny gaps
  cli::cli_progress_step("Filling destiny gaps")
  cbs <- .cbs_fill_destinies(cbs)
  .maybe_gc(nrow(cbs))

  # 9. Second round of processed products
  cli::cli_progress_step("Second round of processed products")
  cbs <- .cbs_second_processed_round(
    cbs,
    proc_result,
    export_share_overflow = export_share_overflow,
    export_share_basis = export_share_basis
  )

  # 10. Reclassify processing
  cli::cli_progress_step("Reclassifying processing")
  cbs <- .cbs_reclassify_processing(
    cbs,
    proc_result$cb_processing_glo,
    src_lookup = src_lookup
  )
  rm(proc_result)
  .maybe_gc(nrow(cbs))

  # 11. Final balancing
  cli::cli_progress_step("Final balancing")
  out <- .cbs_final_balance(
    cbs,
    years,
    src_lookup = src_lookup,
    method_balance = method_balance,
    defer_balance = defer_balance,
    unc_lookup = sb_unc_lookup %||% unc_lookup
  )
  rm(cbs, src_lookup)
  for (nm in setdiff(
    carry_names,
    c(
      "trade_mirror_summary",
      "trade_mirror_residuals",
      "bilateral_reconciled"
    )
  )) {
    if (!is.null(carry_attrs[[nm]])) {
      attr(out, nm) <- carry_attrs[[nm]]
    }
  }
  if (!is.null(mirror_summary)) {
    attr(out, "trade_mirror_summary") <- mirror_summary
    attr(out, "trade_mirror_residuals") <- mirror_residuals
    attr(out, "bilateral_reconciled") <- bilat_reconciled
  }
  out
}

.cbs_combine_mode_choices <- function() {
  c("priority", "precision")
}

.cbs_park_unc_lookup <- function(df) {
  meta_cols <- c(
    "imputation_status",
    "value_sd_log",
    "value_lower",
    "value_upper",
    "method_consolidation",
    "conflict_flag"
  )
  present <- intersect(meta_cols, names(df))
  if (length(present) == 0L) {
    return(list(data = df, lookup = NULL))
  }
  geo_cols <- intersect(
    c("polity_code", "reporting_polity_code", "area_code"),
    names(df)
  )
  key_cols <- c("year", geo_cols, "item_cbs_code", "element")
  keep_lk <- intersect(c(key_cols, present), names(df))
  lk_view <- data.table::setDT(as.list(df)[keep_lk])
  if (length(geo_cols) > 0L) {
    dedup_k <- c("year", geo_cols[[1L]], "item_cbs_code", "element")
    lookup <- unique(lk_view, by = dedup_k)
  } else {
    lookup <- data.table::copy(lk_view)
  }
  core_cols <- setdiff(names(df), present)
  clean <- if (data.table::is.data.table(df)) {
    df[, core_cols, with = FALSE]
  } else if (tibble::is_tibble(df)) {
    df[, core_cols, drop = FALSE]
  } else {
    tibble::as_tibble(df)[, core_cols, drop = FALSE]
  }
  list(data = clean, lookup = lookup)
}

.cbs_merge_unc_lookups <- function(hist_lk, src_lk) {
  if (is.null(hist_lk) || nrow(hist_lk) == 0L) {
    return(src_lk)
  }
  if (is.null(src_lk) || nrow(src_lk) == 0L) {
    return(hist_lk)
  }
  h_dt <- data.table::copy(data.table::as.data.table(hist_lk))
  geo_cand <- intersect(
    c("polity_code", "reporting_polity_code", "area_code"),
    intersect(names(h_dt), names(src_lk))
  )
  if (length(geo_cand) == 0L) {
    return(h_dt)
  }
  join_k <- c("year", geo_cand[[1L]], "item_cbs_code", "element")
  hit <- .cbs_match_key_rows(src_lk, h_dt, join_k)
  ok <- !is.na(hit)
  if (any(ok)) {
    hit_ok <- hit[ok]
    if ("value_sd_log" %in% names(src_lk)) {
      s_sd <- as.double(src_lk[["value_sd_log"]][hit_ok])
      h_sd <- if ("value_sd_log" %in% names(h_dt)) {
        as.double(h_dt[["value_sd_log"]])
      } else {
        rep(NA_real_, nrow(h_dt))
      }
      is_post <- h_dt[["year"]][ok] > 1960L
      use_src <- is_post & is.finite(s_sd) & s_sd >= 0
      if (any(use_src)) {
        h_sd[which(ok)[use_src]] <- s_sd[use_src]
      }
      data.table::set(h_dt, j = "value_sd_log", value = h_sd)
    }
    for (col in intersect(
      c("method_consolidation", "conflict_flag"),
      names(src_lk)
    )) {
      if (!col %in% names(h_dt)) {
        na_val <- if (is.logical(src_lk[[col]])) {
          rep(NA, nrow(h_dt))
        } else {
          rep(NA_character_, nrow(h_dt))
        }
        data.table::set(h_dt, j = col, value = na_val)
      }
      cur <- h_dt[[col]]
      cur[ok] <- src_lk[[col]][hit_ok]
      data.table::set(h_dt, j = col, value = cur)
    }
  }
  h_dt
}

.cbs_build_sb_unc_lookup <- function(
  hist_lk,
  src_lk,
  combine_mode,
  backcast_method
) {
  use_src <- identical(combine_mode, "precision") &&
    !is.null(src_lk) &&
    nrow(src_lk) > 0L
  use_hist <- identical(backcast_method, "ssm_proxy") &&
    !is.null(hist_lk) &&
    nrow(hist_lk) > 0L
  if (!use_src && !use_hist) {
    return(NULL)
  }

  hist_pre <- NULL
  if (use_hist) {
    h_dt <- if (data.table::is.data.table(hist_lk)) {
      hist_lk
    } else {
      data.table::setDT(as.list(hist_lk))
    }
    keep <- h_dt[["year"]] < 1961L
    if ("imputation_status" %in% names(h_dt)) {
      keep <- keep & h_dt[["imputation_status"]] == "imputed"
    }
    if (any(keep, na.rm = TRUE)) {
      hist_pre <- h_dt[which(keep)]
    }
  }

  if (!use_src) {
    return(hist_pre)
  }
  if (is.null(hist_pre) || nrow(hist_pre) == 0L) {
    return(data.table::as.data.table(src_lk))
  }

  s_dt <- if (data.table::is.data.table(src_lk)) {
    src_lk
  } else {
    data.table::setDT(as.list(src_lk))
  }
  geo_cand <- intersect(
    c("polity_code", "reporting_polity_code", "area_code"),
    intersect(names(hist_pre), names(s_dt))
  )
  if (length(geo_cand) == 0L) {
    return(data.table::copy(s_dt))
  }
  common_cols <- intersect(
    c("year", geo_cand[[1L]], "item_cbs_code", "element", "value_sd_log"),
    intersect(names(hist_pre), names(s_dt))
  )
  if (!"value_sd_log" %in% common_cols) {
    return(data.table::copy(s_dt))
  }
  join_k <- c("year", geo_cand[[1L]], "item_cbs_code", "element")
  out <- data.table::rbindlist(
    list(
      hist_pre[, common_cols, with = FALSE],
      s_dt[, common_cols, with = FALSE]
    ),
    use.names = TRUE
  )
  unique(out, by = join_k)
}

.cbs_read_bilateral_trade <- function(years, silk_basis) {
  raw <- .read_input(
    "faostat-trade-bilateral",
    years = years,
    year_col = "Year"
  )
  if (is.null(raw) || nrow(raw) == 0L) {
    return(data.table::data.table())
  }
  dt <- data.table::as.data.table(raw)
  nm <- names(dt)
  ren_from <- c(
    "Reporter Country Code",
    "Partner Country Code",
    "Item Code",
    "Element",
    "Year",
    "Unit",
    "Value",
    "Flag"
  )
  ren_to <- c(
    "area_code",
    "area_code_partner",
    "item_code_trade",
    "element",
    "year",
    "unit",
    "value",
    "fao_flag"
  )
  hit <- ren_from %in% nm
  if (any(hit)) {
    data.table::setnames(dt, ren_from[hit], ren_to[hit])
  }
  el_chr <- as.character(dt[["element"]])
  el_norm <- data.table::fifelse(
    el_chr %in% c("Import Quantity", "import"),
    "import",
    data.table::fifelse(
      el_chr %in% c("Export Quantity", "export"),
      "export",
      NA_character_
    )
  )
  data.table::set(dt, j = "element", value = el_norm)
  u_chr <- tolower(trimws(as.character(dt[["unit"]])))
  is_kt <- u_chr %in% c("1000 tonnes", "1000 t")
  is_mass <- u_chr %in% c("t", "tonnes", "1000 tonnes", "1000 t")
  keep <- !is.na(el_norm) & is_mass & !is.na(dt[["value"]])
  if (all(c("area_code", "area_code_partner") %in% names(dt))) {
    keep <- keep &
      !is.na(dt[["area_code"]]) &
      !is.na(dt[["area_code_partner"]]) &
      dt[["area_code"]] != dt[["area_code_partner"]]
  }
  dt <- dt[keep]
  if (nrow(dt) == 0L) {
    return(dt)
  }
  if (any(is_kt[keep])) {
    vals <- as.double(dt[["value"]])
    kt_sub <- is_kt[keep]
    vals[kt_sub] <- vals[kt_sub] * 1000
    data.table::set(dt, j = "value", value = vals)
  }
  data.table::set(dt, j = "unit", value = rep("tonnes", nrow(dt)))
  keep_cols <- intersect(
    c(
      "year",
      "area_code",
      "area_code_partner",
      "polity_code",
      "partner_polity_code",
      "item_code_trade",
      "item_cbs_code",
      "element",
      "unit",
      "value",
      "fao_flag"
    ),
    names(dt)
  )
  dt <- dt[, keep_cols, with = FALSE]
  if ("item_code_trade" %in% names(dt)) {
    dt <- .trade_silk_mass_basis(dt, silk_basis)
  }
  dt
}

.cbs_reconcile_mirror_input <- function(
  bilat_trade,
  closure = c("discrepancy", "exact"),
  include_uncertainty = FALSE
) {
  rec <- .cbs_reconcile_bilateral_trade(
    bilateral_trade = bilat_trade,
    closure = closure,
    include_uncertainty = include_uncertainty
  )
  summary_tbl <- attr(rec, "trade_mirror_summary")
  bilat_rec <- attr(rec, "bilateral_reconciled")
  residuals_tbl <- rec[rec[["element"]] == "reconcile_residual", , drop = FALSE]
  flows <- rec[rec[["element"]] %in% c("import", "export"), , drop = FALSE]
  if ("unit" %in% names(flows)) {
    flows <- .mass_only_trade(flows, "faostat-trade-bilateral")
  } else {
    flows <- data.table::as.data.table(flows)
  }
  list(
    trade = flows,
    summary = summary_tbl,
    residuals = residuals_tbl,
    bilateral_reconciled = bilat_rec
  )
}

.cbs_prepare_mirror_trade <- function(
  bilat_trade,
  uni_trade,
  closure = c("discrepancy", "exact"),
  include_uncertainty = FALSE
) {
  if (is.null(bilat_trade) || nrow(bilat_trade) == 0L) {
    cli::cli_inform(
      "No bilateral trade rows cover the requested years; retaining unilateral trade totals."
    )
    return(list(
      trade = uni_trade,
      summary = tibble::tibble(),
      residuals = tibble::tibble(),
      bilateral_reconciled = NULL
    ))
  }
  rec_tr <- .cbs_reconcile_mirror_input(
    bilat_trade,
    closure = closure,
    include_uncertainty = include_uncertainty
  )
  flows <- rec_tr$trade
  if (!is.null(uni_trade) && nrow(uni_trade) > 0L) {
    uni_dt <- data.table::as.data.table(.ensure_polity_key(uni_trade))
    covered_years <- unique(flows[["year"]])
    keep_uni <- !(uni_dt[["year"]] %in% covered_years) |
      (!is.na(uni_dt[["source"]]) & uni_dt[["source"]] == "FishStat_trade")
    uni_extra <- uni_dt[keep_uni]
    if (nrow(uni_extra) > 0L) {
      key4 <- c("year", "polity_code", "item_cbs_code", "element")
      uni_extra <- uni_extra[!flows[, key4, with = FALSE], on = key4]
      if (nrow(uni_extra) > 0L) {
        keep_c <- intersect(
          c(key4, "value", "source", "fao_flag"),
          names(flows)
        )
        flows <- data.table::rbindlist(
          list(
            flows[, keep_c, with = FALSE],
            uni_extra[, intersect(keep_c, names(uni_extra)), with = FALSE]
          ),
          use.names = TRUE,
          fill = TRUE
        )
      }
    }
  }
  rec_tr$trade <- flows
  rec_tr
}

.cbs_has_non_na_col <- function(df, col) {
  col %in% names(df) && !all(is.na(df[[col]]))
}

.cbs_match_unc_rows <- function(long, unc_lookup) {
  if (is.null(unc_lookup) || nrow(unc_lookup) == 0L || nrow(long) == 0L) {
    return(NULL)
  }
  ul_nms <- names(unc_lookup)
  l_nms <- names(long)
  l_geo <- if (.cbs_has_non_na_col(long, "reporting_polity_code")) {
    "reporting_polity_code"
  } else if (.cbs_has_non_na_col(long, "polity_code")) {
    "polity_code"
  } else if (.cbs_has_non_na_col(long, "area_code")) {
    "area_code"
  } else {
    NULL
  }
  if (is.null(l_geo)) {
    return(NULL)
  }
  u_geo <- if (.cbs_has_non_na_col(unc_lookup, l_geo)) {
    l_geo
  } else if (
    l_geo == "reporting_polity_code" &&
      .cbs_has_non_na_col(unc_lookup, "polity_code")
  ) {
    "polity_code"
  } else if (
    l_geo == "polity_code" &&
      .cbs_has_non_na_col(unc_lookup, "reporting_polity_code")
  ) {
    "reporting_polity_code"
  } else if (
    .cbs_has_non_na_col(unc_lookup, "area_code") &&
      .cbs_has_non_na_col(long, "area_code")
  ) {
    l_geo <- "area_code"
    "area_code"
  } else {
    NULL
  }
  if (is.null(u_geo)) {
    return(NULL)
  }
  join_k <- c("year", l_geo, "item_cbs_code", "element")
  u_src_k <- c("year", u_geo, "item_cbs_code", "element")
  if (!all(u_src_k %in% ul_nms) || !all(join_k %in% l_nms)) {
    return(NULL)
  }
  # Match on a lightweight 4-column key view (`mult = "first"` mirrors
  # `unique(..., by = join_k)`) without deep-copying the full lookup table.
  u_keys <- data.table::setDT(stats::setNames(
    as.list(unc_lookup)[u_src_k],
    join_k
  ))
  l_keys <- data.table::setDT(as.list(long)[join_k])
  hit <- .cbs_match_key_rows(u_keys, l_keys, join_k)
  na_geo <- is.na(long[[l_geo]])
  if (any(na_geo)) {
    hit[na_geo] <- NA_integer_
  }
  list(ul = unc_lookup, hit = hit)
}

.cbs_attach_consolidation <- function(long, unc_lookup = NULL) {
  out <- if (data.table::is.data.table(long)) {
    tibble::as_tibble(data.table::copy(long))
  } else if (tibble::is_tibble(long)) {
    long
  } else {
    tibble::as_tibble(long)
  }
  n <- nrow(out)
  cf <- rep(FALSE, n)
  m <- .cbs_match_unc_rows(out, unc_lookup)
  if (!is.null(m) && "conflict_flag" %in% names(m$ul)) {
    ok <- !is.na(m$hit)
    if (any(ok)) {
      matched <- m$ul[["conflict_flag"]][m$hit[ok]]
      cf[ok] <- data.table::fcoalesce(as.logical(matched), FALSE)
    }
  }
  out[["method_consolidation"]] <- rep("precision", n)
  out[["conflict_flag"]] <- cf
  whep_carry_access(out, long)
}

.finalise_cbs_uncertainty <- function(long, unc_lookup = NULL, level = 0.90) {
  out <- if (data.table::is.data.table(long)) {
    tibble::as_tibble(data.table::copy(long))
  } else if (tibble::is_tibble(long)) {
    long
  } else {
    tibble::as_tibble(long)
  }
  n <- nrow(out)
  if (n == 0L) {
    out[["imputation_status"]] <- character(0)
    out[["value_sd_log"]] <- numeric(0)
    out[["value_lower"]] <- numeric(0)
    out[["value_upper"]] <- numeric(0)
    return(whep_carry_access(out, long))
  }

  val <- as.double(out[["value"]])
  src <- as.character(out[["source"]])
  flg <- if ("fao_flag" %in% names(out)) {
    as.character(out[["fao_flag"]])
  } else {
    rep(NA_character_, n)
  }
  elem <- as.character(out[["element"]])

  is_missing <- is.na(val)
  is_zero <- !is_missing & is.finite(val) & val == 0
  src_ok <- !is.na(src)
  is_derived <- .chr_in(elem, c("domestic_supply", "balance_discrepancy")) |
    (src_ok &
      .chr_in(
        src,
        c(
          "Processed",
          "Processed_round2",
          "WHEP_account_reconciliation",
          "WHEP_stone_byron"
        )
      ))
  is_imputed <- src_ok &
    (startsWith(src, "historical_fill") |
      startsWith(src, "historical_residue_") |
      .chr_in(
        src,
        c(
          "trade_balance_residual",
          "trade_default_zero",
          "WHEP_default_destiny",
          "mean"
        )
      ))
  is_obs <- !is_missing & !is_derived & !is_imputed

  imp_status <- data.table::fifelse(
    is_missing,
    "missing",
    data.table::fifelse(
      is_imputed,
      "imputed",
      data.table::fifelse(
        is_derived,
        "derived",
        data.table::fifelse(is_zero, "published_zero", "observed")
      )
    )
  )

  rel <- default_flag_reliability()
  flg_sd <- as.numeric(rel[["obs_sd_log"]][data.table::chmatch(
    flg,
    as.character(rel[["flag"]])
  )])
  flg_sd[!is.finite(flg_sd) | flg_sd <= 0] <- NA_real_

  lk_sd <- rep(NA_real_, n)
  m <- .cbs_match_unc_rows(out, unc_lookup)
  if (!is.null(m)) {
    ok <- !is.na(m$hit)
    if (any(ok)) {
      ok_idx <- which(ok)
      hit_ok <- m$hit[ok_idx]
      if ("value_sd_log" %in% names(m$ul)) {
        matched_sd <- as.double(m$ul[["value_sd_log"]][hit_ok])
        good <- is.finite(matched_sd) & matched_sd >= 0
        if (any(good)) {
          lk_sd[ok_idx[good]] <- matched_sd[good]
        }
      }
      if ("imputation_status" %in% names(m$ul)) {
        matched_st <- as.character(m$ul[["imputation_status"]][hit_ok])
        use_st <- !is.na(matched_st) &
          .chr_in(
            matched_st,
            c("imputed", "structural_zero", "published_zero")
          ) &
          !is_missing[ok_idx] &
          !is_derived[ok_idx]
        if (any(use_st)) {
          imp_status[ok_idx[use_st]] <- matched_st[use_st]
        }
      }
      if (
        !"conflict_flag" %in% names(out) && "conflict_flag" %in% names(m$ul)
      ) {
        cf <- rep(FALSE, n)
        cf[ok_idx] <- data.table::fcoalesce(
          as.logical(m$ul[["conflict_flag"]][hit_ok]),
          FALSE
        )
        out[["conflict_flag"]] <- cf
      }
    } else if (
      !"conflict_flag" %in% names(out) && "conflict_flag" %in% names(m$ul)
    ) {
      out[["conflict_flag"]] <- rep(FALSE, n)
    }
  }

  sd_log <- data.table::fcoalesce(lk_sd, flg_sd)
  sd_log[is.na(sd_log) & is_obs] <- 0.15
  sd_log[is.na(sd_log) & (is_imputed | is_derived)] <- 0.25
  sd_log[
    is_missing | .chr_in(elem, c("residuals", "balance_discrepancy"))
  ] <- NA_real_

  z <- stats::qnorm(0.5 + level / 2)
  has_pos <- is.finite(val) & val > 0 & is.finite(sd_log) & sd_log >= 0
  lower <- rep(NA_real_, n)
  upper <- rep(NA_real_, n)
  if (any(has_pos)) {
    hp <- which(has_pos)
    val_hp <- val[hp]
    zsd <- z * sd_log[hp]
    lower[hp] <- val_hp * exp(-zsd)
    upper[hp] <- val_hp * exp(zsd)
  }
  lower[is_zero] <- 0
  upper[is_zero] <- 0
  sd_log[is_zero] <- 0

  out[["imputation_status"]] <- imp_status
  out[["value_sd_log"]] <- sd_log
  out[["value_lower"]] <- lower
  out[["value_upper"]] <- upper
  whep_carry_access(out, long)
}

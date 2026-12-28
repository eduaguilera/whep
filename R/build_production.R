#' Build primary production dataset
#'
#' @description
#' Construct the full primary production dataset from raw FAOSTAT inputs.
#' This is a convenience wrapper that chains the pipeline steps:
#'
#' 1. `.read_production()` — read & reformat FAOSTAT data.
#' 2. `.fix_production()` — apply Global-ported corrections.
#' 3. `.dedup_production()` — keep one value per key across sources.
#' 4. `.qc_production()` — flag data-quality anomalies on the
#'   surviving (deduplicated) values.
#'
#' @param start_year Integer. First year to include. Default `1850`.
#' @param end_year Integer. Last year to include. Default `2023`.
#' @param smooth_carry_forward Logical. If `TRUE`, carry-forward tails
#'   are replaced with a linear trend. Default `FALSE`.
#' @param example Logical. If `TRUE`, return a small hardcoded example
#'   tibble instead of reading remote data. Default `FALSE`.
#' @param show_duplicates Logical. If `TRUE`, return only the rows that
#'   have competing sources in wide format (one column per source) for
#'   diagnostic comparison. Default `FALSE`.
#' @param historical_data Optional harmonized historical production rows to add
#'   before the LUH2 historical extension. May be a data frame or a path to a
#'   parquet/csv file. Required semantic columns are `year`,
#'   `item_prod_code`, `unit`, `value`, and one of `area_code` or
#'   `polity_area_code`. Names such as `item_prod_name`, `item_cbs_name`, and
#'   `source` are used when present; WHEP item and area tables fill canonical
#'   names where possible. If supplied, `reporting_polity_code` or `polity_code`
#'   each nonblank identity must agree with the canonical consumer identity
#'   for the area and year. Missing or blank identity cells are ignored.
#'   A mismatch aborts rather than relabelling a whole territory as a component.
#'   Agreement checks routing, not equivalence of reconstructed source borders.
#'   Observed historical rows are retained, and LUH2 proxy
#'   filling can use them as anchors. **Rice supplied here is assumed to be
#'   on a paddy (rough-rice) basis** and is multiplied by the paddy-to-milled
#'   extraction rate, because WHEP's rice item is milled equivalent throughout;
#'   pre-divide by that rate if the series is already milled. Default `NULL`.
#' @param federation_land Character. How the pre-1962 LUH2 back-cast reaches an
#'   area whose territory is a dissolved federation. LUH2 land use is keyed on
#'   present-day ISO3, so 15 Belgium-Luxembourg, 51 Czechoslovakia, 228 USSR and
#'   248 Yugoslav SFR have no land record of their own.
#'   * `"auto"` (default) resolves to `"successor_union"` under
#'     `backcast_method = "ssm_proxy"` (automatically rescuing dissolved
#'     federations alongside native `BLX`/`CSK`/`SUN`/`YUG` rows in
#'     `gdp-population`) and `"none"` under `backcast_method = "legacy"`
#'     (preserving legacy pre-1962 totals bitwise).
#'   * `"successor_union"` rebuilds each federation's land series as the sum of
#'     its successor states' LUH2 land, resolved from the `successor` relation
#'     published in [polities]. This back-casts 14.3% more of the 1961-62
#'     production tonnage and therefore moves published pre-1962 values.
#'     Under `land_method = "historical_polity"` it reaches only the
#'     federations the historical table has no polygon for, and their rows
#'     keep the `LUH2_*` source label, not `LUH2_polity_*`.
#'   * `"none"` leaves them unmatched by LUH2 land; under `"legacy"` their
#'     pre-1962 production is not back-cast at all and the build warns.
#' @param land_method Character. Which borders the pre-1962 `ha` half of
#'   `tonnes = ha * t_ha` is measured on. The yield half is historical either
#'   way and is untouched by this argument.
#'   * `"present_day"` (default, current published behaviour) reads the
#'     `luh2-areas` pin, which is LUH2 land pre-aggregated to present-day ISO3,
#'     so a row labelled with the 1961 entity is measured on the borders that
#'     entity has today.
#'   * `"historical_polity"` measures it with [build_historical_land_areas()]:
#'     gridded LUH2 summed inside the polygon of the polity `area_code`
#'     resolved to in that year. It moves published pre-1962 values, needs
#'     `sf` and `terra`, and reads gridded LUH2 for every back-cast year, so it
#'     is minutes of extra work.
#' @param fodder_split Character. How an EU AgriDB fodder area is divided
#'   among the FAOSTAT items that share its Eurostat label (seven items share
#'   "Other plants harvested green from arable land", four "Other root crops
#'   n.e.c."). Either way the items together get exactly the reported area;
#'   until whep#654 each item could get all of it.
#'   * `"fao_mix"` (default) splits it in proportion to FAOSTAT's own item
#'     areas in that year, or in the nearest years that report them. A label
#'     FAOSTAT never gives an item area for in that country is split evenly.
#'   * `"equal"` gives every item sharing the label the same share.
#' @param meat_nes_backcast Character. What the pre-1962 back-cast does with
#'   item 1166, "Meat nes". FAO defines it as "including frog legs, marine
#'   mammals, etc." (FAO 1994, *Definition and Classification of
#'   Commodities*, chapter 17, p. 92), so in whaling countries its 1961 anchor
#'   is mostly whale meat: FAOSTAT has 193 kt for Japan in 1963, against
#'   186,501 t of whale meat in Japan's own 1963 statistics (Shapiro 1965,
#'   *The Fisheries of Japan*, US Fish and Wildlife Service Circular 233,
#'   Table 8, p. 13; whep#1538). WHEP has no whaling series to split the item
#'   on. Use [diagnose_meat_nes_backcast()] to quantify pre-1961 proxy
#'   exposure and post-1986 moratorium collapse signals per polity.
#'   * `"agriland"` (default, current published behaviour) extends the
#'     pre-1962 series with the standard herdless-livestock proxy:
#'     `"LUH2_SSM_agriland_pop"` (or `"LUH2_SSM_agriland"` / `"SSM_pop"`, and
#'     `"LUH2_polity_SSM_*"` under `land_method = "historical_polity"`) when
#'     `backcast_method = "ssm_proxy"`, or `"LUH2_agriland"` /
#'     `"LUH2_polity_agriland"` when `backcast_method = "legacy"`. Whatever
#'     marine-mammal meat the anchor holds is carried back in proportion to
#'     farmland and population covariates unrelated to historical whaling:
#'     under `"legacy"`, Japan's 1950-1960 back-cast is 1.89 Mt of the world's
#'     6.46 Mt.
#'   * `"none"` omits proxy back-cast years of 1166 before 1962 in every
#'     polity under both `backcast_method = "ssm_proxy"` and `"legacy"`.
#'     Observed `FAOSTAT_prod` rows and values supplied through
#'     `historical_data` are kept unchanged. This also drops the terrestrial
#'     "other meat" the item holds elsewhere (France, India, Ethiopia),
#'     because the two cannot be told apart.
#' @param backcast_method Character. Method used for pre-1962 historical
#'   back-casting.
#'   * `"ssm_proxy"` (default) uses the 1D log-space local-level state-space
#'     proxy model ([impute_whep_panel()]) with domain-grounded covariates
#'     verified on 20- and 40-year FAOSTAT holdouts and pre-1961 historical
#'     `international-yields`: LUH2 `Cropland` for crops (population fallback),
#'     population for granivore livestock (pigs and poultry),
#'     `sqrt(agriland * pop)` for grazers, damped `GDPpc^0.25` (or `pop^0.25`)
#'     for livestock yields, and `international-yields` (with `pop^0.50`
#'     fallback) for crop yields, while conserving `tonnes = heads * t_head`
#'     and `tonnes = ha * t_ha`. Pre-1961 anchors use flag-weighted reliability
#'     and de-trended 1961-1965 single-year shock down-weighting so isolated
#'     1961 anomalies (e.g., 1961 China famine or 1961 Spain drought) do not
#'     distort 1850-1960 while all observed values remain untouched.
#'   * `"legacy"` uses deterministic 1:1 LUH2 `Cropland`/`agriland` scaling
#'     (`fill_proxy_growth()`), flat livestock yields (`fill_linear()`), and
#'     deterministic `international-yields` scaling.
#' @param gapfill_method Character. Method used for post-1961 gap-filling of
#'   green fodder area (`ha`), livestock stocks (`heads`/`LU`), and national
#'   crop/livestock yields (`yield_c`). Observed values are never overwritten
#'   under any method (Policy 8).
#'   * `"legacy"` (default) uses per-series linear interpolation and flat
#'     end-value carry-forward (`fill_linear()`). Kept as the default per Policy
#'     7 because empirical staggered 5-fold country holdouts on real WHEP pins
#'     show mixed regime trade-offs across surfaces (below).
#'   * `"ssm_peer"` uses the 1D log-space state-space model with
#'     region-by-item peer trajectories (`impute_whep_panel(method =
#'     "ssm_peer")`). On real-data staggered 5-fold country holdouts, relative
#'     to `"legacy"`, `"ssm_peer"` reduces RMSE by 7.6% on fodder 5-year
#'     interior gaps (0.4610 vs 0.4989; n = 1,524), 0.6% on fodder 10-year
#'     forward tails (0.6617 vs 0.6659; n = 3,314), 7.4% on livestock stock
#'     5-year interior gaps (0.1598 vs 0.1725; bias -73%; n = 9,438), and 0.9%
#'     on crop yield 5-year forward tails (0.2847 vs 0.2874; n = 4,172), while
#'     slightly trailing `"legacy"` on livestock 5-year forward tails (0.2057
#'     vs 0.2026; n = 9,263) and crop yield 5-year interior gaps (0.2151 vs
#'     0.2141; n = 4,191), and delivers calibrated 90% intervals (78-87%
#'     empirical coverage when `include_uncertainty = TRUE`).
#'   * `"ssm_proxy"` adds national harvested cropland area (`dm_yield$ha`) with
#'     empirical-Bayes shrinkage alongside region-by-item peers for fodder area
#'     (reducing fodder 10-year forward RMSE by 1.8%, 0.6538 vs 0.6659, and
#'     5-year interior RMSE by 4.3%, 0.4776 vs 0.4989), falling back cleanly to
#'     `"ssm_peer"` for livestock stocks and yields where no external post-1961
#'     proxy column is attached.
#'   * `"ssm_local"` uses the per-series local-level log-space state-space
#'     smoother without cross-country pooling, providing calibrated uncertainty
#'     intervals on isolated series.
#' @param include_uncertainty Logical. If `FALSE` (default), return the
#'   standard column schema. If `TRUE`, append `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper` (90% log-normal
#'   intervals from FAOSTAT flag reliability on observed rows and calibrated
#'   state-space variance on `"ssm_proxy"` back-cast and non-`"legacy"`
#'   post-1961 gap-filled rows).
#' @param .raw_data Optional tibble with the same structure as the output
#'   of the internal `.read_production()` step. When supplied, the
#'   remote-data read is skipped entirely and the pipeline starts from
#'   `.fix_production()`. Columns required: `year`, `area`, `area_code`,
#'   `item_prod`, `item_prod_code`, `item_cbs`, `item_cbs_code`,
#'   `live_anim`, `live_anim_code`, `unit`, `value`, `source`. `fao_flag` is
#'   used when present and completed as `NA` when it is not.
#'   Default `NULL`.
#'
#' @returns A tibble with the columns of [get_primary_production()] plus
#'   `polity_code` and `fao_flag`: `year`, canonical `polity_code`, legacy
#'   numeric `area_code`, numeric `polity_area_code`, `reporting_polity_code`,
#'   `reporting_polity_name`, `reporting_polity_has_geometry`,
#'   `item_prod_code`, `item_cbs_code`, `live_anim_code`, `unit`, `value`,
#'   `source`, and `fao_flag`.
#'   Item names can be recovered via [add_item_prod_name()] and related helpers.
#'   When `show_duplicates = TRUE`, returns a wide tibble with one
#'   column per source showing the competing values.
#'
#'   `fao_flag` is FAOSTAT's own observation-status code for the value (`"A"`
#'   official, `"E"` estimated, `"I"` imputed, `"M"`, `"X"`), and it describes
#'   the number in `value` rather than the row's item or area. It is `NA`
#'   wherever the number is not one FAOSTAT published under a flag, which is
#'   most rows that are not `unit == "tonnes"` or `unit == "ha"`:
#'   * WHEP's own yields (`t_ha`, `t_LU`, `t_head`) are ratios it computes, so
#'     FAOSTAT's separate Yield flag is not a statement about them;
#'   * `LU` and `heads` are livestock-unit conversions summed over an animal's
#'     products, and `slaughtered_heads` is one FAOSTAT count split across CBS
#'     items by shares;
#'   * a gap-filled, back-cast, imputed or reconstructed value (`fill_linear`,
#'     `imputed_yield`, `LUH2_*`, `EuropeAgriDB`, `DM_yield_estimate`,
#'     `Estimated`) is WHEP's estimate, not a reported figure -- and a
#'     `FAOSTAT_prod` row can still be one of these, because `source` is
#'     resolved per key while the flag is resolved per quantity;
#'   * a value summed or averaged from parts whose flags disagree is dropped
#'     rather than credited to one of them (whep#581).
#'
#'   Measured on a real 2010-2013 build: 45.5% of rows carry a flag, 91.7% of
#'   `tonnes` rows and 88.2% of `ha` rows.
#'
#'   Green fodder area is reconstructed, and `source` says how. FAOSTAT
#'   reports fodder tonnage only (`faostat-production-old`, to 2012); EU
#'   AgriDB reports area and yield (to 2019), and its rows read
#'   `"EuropeAgriDB"`. A fodder area held flat past its series' last
#'   observation reads `"DM_yield_estimate_carried_forward"`, one held flat
#'   before its first `"DM_yield_estimate_carried_backward"`, and one
#'   interpolated between two observations `"DM_yield_estimate"`. From 2013
#'   every non-EU fodder area is its 2012 value carried forward: measured on
#'   the real inputs, 75.0 of the 100.0 Mha of green fodder area in 2013,
#'   against 2.2 of 99.5 Mha in 2012. A fodder series therefore changes what
#'   it is made of at 2012/2013 with no change in level (whep#1027). That is
#'   why [check_series_jumps()] finds nothing at 2013 in fodder area per
#'   country (no area of 100 is flagged), and why it finds the break at once
#'   in the yearly share of fodder area whose `source` is a carried one (0.022
#'   to 0.750, a ratio of 33.5).
#'
#'   Pre-1961 crop yields back-cast from `international-yields` are guarded
#'   against isolated upward spikes above 5x their own series' centred 11-year
#'   median (`whep#1652`). Where the guard replaces a spiked proxy yield with
#'   that median, the resulting back-cast `t_ha` and `tonnes` rows append
#'   `":yield_spike_replaced"` to `source` (for example
#'   `"LUH2_cropland:yield_spike_replaced"` or
#'   `"LUH2_SSM_cropland:yield_spike_replaced"`), while `ha` and unreplaced
#'   rows keep their base `source` label (`whep#1669`).
#'
#' @export
#'
#' @examples
#' build_primary_production(example = TRUE)
build_primary_production <- function(
  start_year = 1850,
  end_year = 2023,
  smooth_carry_forward = FALSE,
  example = FALSE,
  show_duplicates = FALSE,
  historical_data = NULL,
  federation_land = c("auto", "successor_union", "none"),
  land_method = c("present_day", "historical_polity"),
  fodder_split = c("fao_mix", "equal"),
  meat_nes_backcast = c("agriland", "none"),
  backcast_method = c("ssm_proxy", "legacy"),
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local"),
  include_uncertainty = FALSE,
  .raw_data = NULL
) {
  backcast_method <- rlang::arg_match(backcast_method)
  gapfill_method <- rlang::arg_match(gapfill_method)
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort("{.arg include_uncertainty} must be `TRUE` or `FALSE`.")
  }
  if (example) {
    ex <- .example_build_primary_prod()
    if (include_uncertainty) {
      return(.finalise_prod_uncertainty(ex))
    }
    return(ex)
  }
  federation_land <- rlang::arg_match(federation_land)
  resolved_fed_land <- if (identical(federation_land, "auto")) {
    if (identical(backcast_method, "ssm_proxy")) {
      "successor_union"
    } else {
      "none"
    }
  } else {
    federation_land
  }
  land_method <- rlang::arg_match(land_method)
  fodder_split <- rlang::arg_match(fodder_split)
  meat_nes_backcast <- rlang::arg_match(meat_nes_backcast)
  cli::cli_h1("Building primary production")
  if (is.null(.raw_data)) {
    raw <- .with_prod_uncertainty(
      include_uncertainty,
      if (identical(gapfill_method, "legacy")) {
        .read_production(
          start_year,
          end_year,
          historical_data,
          federation_land = resolved_fed_land,
          land_method = land_method,
          fodder_split = fodder_split,
          meat_nes_backcast = meat_nes_backcast,
          backcast_method = backcast_method
        )
      } else {
        .read_production(
          start_year,
          end_year,
          historical_data,
          federation_land = resolved_fed_land,
          land_method = land_method,
          fodder_split = fodder_split,
          meat_nes_backcast = meat_nes_backcast,
          backcast_method = backcast_method,
          gapfill_method = gapfill_method
        )
      }
    )
  } else {
    if (!is.null(historical_data)) {
      cli::cli_warn(
        "{.arg historical_data} is ignored when {.arg .raw_data} is supplied."
      )
    }
    raw <- .raw_data
  }
  cb_extracts <- attr(raw, ".cb_extracts")
  if (!is.null(cb_extracts)) {
    attr(raw, ".cb_extracts") <- NULL
  }

  clean <- raw |>
    .ensure_fao_flag() |>
    .fix_production()
  if (data.table::is.data.table(clean)) {
    if (!is.null(.raw_data) && identical(clean, .raw_data)) {
      clean <- data.table::copy(clean)
    } else {
      clean <- data.table::setDT(as.list(clean))
    }
    data.table::set(
      clean,
      j = "value",
      value = .round_reproducible(clean[["value"]])
    )
    data.table::setDF(clean)
    attr(clean, ".internal.selfref") <- NULL
    clean <- whep_carry_access(tibble::as_tibble(clean), raw)
  } else {
    clean <- tibble::as_tibble(clean)
    clean[["value"]] <- .round_reproducible(clean[["value"]])
    clean <- whep_carry_access(clean, raw)
  }
  rm(raw)

  if (show_duplicates) {
    return(.show_prod_duplicates(clean))
  }

  # QC flags are computed after deduplication so anomaly detection compares
  # surviving values within a single source. Running it before dedup compared
  # values across competing sources (later discarded), yielding spurious
  # spike and carry-forward flags when sources disagreed.
  clean <- .dedup_production(clean)
  clean <- .qc_production(clean, smooth = smooth_carry_forward)
  clean <- .prod_ensure_polity(clean, .copy = FALSE)
  clean <- .prod_attach_legacy_col(clean)
  clean_in <- clean
  if (data.table::is.data.table(clean)) {
    clean <- data.table::setDT(as.list(clean))
    data.table::setDF(clean)
    attr(clean, ".internal.selfref") <- NULL
    clean <- tibble::as_tibble(clean)
  } else if (!tibble::is_tibble(clean)) {
    clean <- tibble::as_tibble(clean)
  }
  if (!"fao_flag" %in% names(clean)) {
    cli::cli_abort("Column {.field fao_flag} does not exist.")
  }
  clean[["item_prod_code"]] <- as.numeric(clean[["item_prod_code"]])
  clean[["live_anim_code"]] <- as.numeric(clean[["live_anim_code"]])
  keep_cols <- c(
    "year",
    "polity_code",
    "area_code",
    "item_prod_code",
    "item_cbs_code",
    "live_anim_code",
    "unit",
    "value",
    "source",
    "fao_flag",
    intersect(.reporting_polity_cols(), names(clean)),
    if (include_uncertainty && ".backcast_sd_log" %in% names(clean)) {
      ".backcast_sd_log"
    }
  )
  result <- whep_carry_access(clean[, keep_cols, drop = FALSE], clean_in) |>
    .add_reporting_polity_columns()
  rm(clean, clean_in)

  if (include_uncertainty) {
    result <- .finalise_prod_uncertainty(result)
  }

  attr(result, ".cb_extracts") <- cb_extracts
  result
}


#' Step 1: Read and reformat FAOSTAT production data
#'
#' @description
#' Read raw FAOSTAT inputs (crops, livestock, fodder, emission-based
#' stocks), gap-fill yields, handle double products, extend back to 1850
#' using LUH2 land-use areas, and add grassland.
#'
#' No data corrections are applied at this stage. The output preserves
#' FAOSTAT values as-is (including known issues such as un-corrected tea
#' tonnages). For the corrected version, pipe into `.fix_production()`.
#'
#' @param start_year Integer. First year to include. Default `1850`.
#' @param end_year Integer. Last year to include. Default `2023`.
#'
#' @returns A tibble in long format with columns:
#'   `year`, `area`, `area_code`, `item_prod`, `item_prod_code`,
#'   `item_cbs`, `item_cbs_code`, `live_anim`, `live_anim_code`,
#'   `unit`, `value`, `source`, `fao_flag`.
#'
#'   The `source` column indicates data provenance:
#'   `"FAOSTAT_prod"` (original FAOSTAT production), `"EuropeAgriDB"` (European AgriDB fodder),
#'   `"DM_yield_estimate"` (dry-matter yield imputation),
#'   `"DM_yield_estimate_carried_forward"` /
#'   `"DM_yield_estimate_carried_backward"` (fodder area held flat),
#'   `"fill_linear"` (interpolation), `"imputed_yield"` (yield × area),
#'   `"imputed_cbs_ratio"` (CBS ratio imputation),
#'   `"LUH2_cropland"` / `"LUH2_agriland"` (LUH2 proxy),
#'   `"fill_linear_historical"` (pre-1962 linear extrapolation),
#'   `"LUH2"` (grassland), `"Estimated"` (double-product estimation).
#'
#' @keywords internal
#' @noRd
# Years read either side of a requested window so the year-axis interpolation in
# .fill_yields() has anchors to work from. Swept at 2010 against the full-range
# build, warm cache, measuring the whole scoped build:
#
#   margin 0   31.3 s   t_ha off by 2.954e-04
#   margin 1   35.7 s   t_ha exact
#   margin 2   40.1 s   t_ha exact
#   margin 3   39.5 s   t_ha exact      <- chosen
#   margin 5   44.7 s   t_ha exact, no better than 3
#
# 1 is enough at this year, but that is one year's anchor spacing and leaves no
# headroom, so 3 is used: it is the smallest margin that also reaches the floor
# on the other units, and 5 buys nothing for a further 5 s. The margin only
# widens the read -- the output is trimmed back to the requested years, and a
# full-range request takes the historical branch and is unaffected.
.yield_year_margin <- 3L

# The span the yield chain (steps 1-7 of `.read_production()`) reads: the
# full-range build's own span, whatever window was requested.
#
# The raw inputs cannot be truncated to a fixed finite margin and stay exact
# (whep#834, #1082):
# - Three `fill_linear()` calls in `.fill_yields()` (`yield_c`, `yield_glo`,
#   `prod_cbs_ratio`) and the fodder/stock fills have unbounded look-back
#   reach across decades (e.g. Singapore duck meat 1091).
# - `.combine_livestock()` branches on `n > 40`, a full-span observation count
#   over all reporting years, and `.dt_complete_years()` builds the `(polity,
#   item)` universe over every year in the series (which also enters
#   `.add_global_yields()`'s `sum(fu)`).
#
# Instead of truncating inputs, scoped builds recover speed with exact parity
# by pushing column/element filters into Arrow on the full-span reads and
# scoping `.compute_yields()` to `years` via exact off-window bounding anchors
# (`.bounding_anchors_dt()`). `max()`/`min()` keep a request outside the
# default span reading at least what it asks for.
.yield_chain_years <- function(start_year, end_year) {
  min(start_year, 1850L):max(end_year, 2023L)
}

# Trim a yield-chain table back to the window the rest of the build reads. A
# full-range build reads the same span in both places and gets its input back
# untouched, so its output cannot move.
.trim_yield_chain <- function(df, chain_years, years) {
  if (identical(chain_years, years)) {
    return(df)
  }
  out <- .filter_years(df, years)
  if (tibble::is_tibble(df)) tibble::as_tibble(out) else out
}

# Back-casting steps backward year by year from the 1961 FAOSTAT anchor, so any
# pre-1962 request must carry a contiguous bridge through 1961 into
# `.extend_historical()` and `.add_historical_yields()` before
# `.read_production()` trims back to `output_years` (whep#1655).
.historical_bridge_years <- function(years) {
  y <- as.integer(years)
  pre <- y[!is.na(y) & y < 1962L]
  if (length(pre) == 0L) {
    return(years)
  }
  bridge <- seq.int(min(pre), 1961L)
  if (all(bridge %in% y)) {
    return(years)
  }
  sort(unique(c(y, bridge)))
}

# -- Policy 11 Boundary-1 / Boundary-2 polity helpers --------------------------

.prod_polity_legacy_map <- local({
  cache <- NULL

  function() {
    if (is.null(cache)) {
      cw <- whep::polity_area_crosswalk
      ok <- !is.na(cw[["polity_code"]]) & !is.na(cw[["area_code"]])
      sub <- cw[ok, c("polity_code", "area_code"), drop = FALSE]
      sub <- sub[!duplicated(sub[["polity_code"]]), , drop = FALSE]
      cache <<- stats::setNames(
        as.integer(sub[["area_code"]]),
        as.character(sub[["polity_code"]])
      )
    }
    cache
  }
})

.prod_polity_to_legacy <- function(polity_codes, map = NULL) {
  codes <- as.character(polity_codes)
  out <- rep(NA_integer_, length(codes))
  if (!is.null(map) && length(map) > 0L) {
    out <- unname(as.integer(map[codes]))
  }
  miss <- is.na(out) & !is.na(codes)
  if (any(miss)) {
    cw_map <- .prod_polity_legacy_map()
    out[miss] <- unname(as.integer(cw_map[codes[miss]]))
  }
  out
}

.prod_polity_display_name <- function(polity_codes) {
  codes <- as.character(polity_codes)
  pr <- whep::polity_regions
  p <- whep::polities
  idx_pr <- match(codes, as.character(pr[["polity_code"]]))
  idx_p <- match(codes, as.character(p[["polity_code"]]))
  dplyr::coalesce(
    as.character(pr[["polity_name"]])[idx_pr],
    as.character(p[["polity_name"]])[idx_p],
    codes
  )
}

.prod_resolve_polity_vec <- function(codes, years, fallback_retired = FALSE) {
  n <- length(codes)
  if (n == 0L) {
    return(character(0L))
  }
  ac <- suppressWarnings(as.integer(codes))
  yr <- suppressWarnings(as.integer(years))
  valid <- !is.na(ac) & !is.na(yr)
  out <- rep(NA_character_, n)
  if (!any(valid)) {
    return(out)
  }
  ac_v <- ac[valid]
  yr_v <- yr[valid]
  key <- .pack_area_year(ac_v, yr_v) %||% paste(ac_v, yr_v, sep = "_")
  keep <- !duplicated(key)
  u_keys <- data.table::data.table(year = yr_v[keep], area_code = ac_v[keep])
  res <- .add_polity_columns_dt(
    u_keys,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = TRUE,
    backcast_anchor = 1961L
  )
  resolved <- as.character(res[["polity_code"]])
  if (isTRUE(fallback_retired) && anyNA(resolved)) {
    cw <- whep::polity_area_crosswalk
    cw_ok <- !is.na(cw[["area_code"]]) & !is.na(cw[["polity_code"]])
    cw_sub <- cw[cw_ok, , drop = FALSE]
    ord <- order(
      as.integer(cw_sub[["area_code"]]),
      -as.integer(cw_sub[["polity_end_year"]])
    )
    cw_sub <- cw_sub[ord, , drop = FALSE]
    cw_sub <- cw_sub[!duplicated(cw_sub[["area_code"]]), , drop = FALSE]
    miss_u <- is.na(resolved)
    idx <- match(ac_v[keep][miss_u], as.integer(cw_sub[["area_code"]]))
    resolved[miss_u] <- as.character(cw_sub[["polity_code"]][idx])
  }
  out[valid] <- resolved[match(key, key[keep])]
  out
}

.any_blank_chr <- function(x) {
  if (length(x) == 0L) {
    return(FALSE)
  }
  u <- unique(x)
  any(is.na(u) | !nzchar(trimws(u)))
}

.is_blank_chr <- function(x) {
  n <- length(x)
  if (n == 0L) {
    return(logical(0L))
  }
  u <- unique(x)
  bad <- u[is.na(u) | !nzchar(trimws(u))]
  if (length(bad) == 0L) {
    return(logical(n))
  }
  bad_chr <- bad[!is.na(bad)]
  if (length(bad_chr) == 0L) {
    return(is.na(x))
  }
  is.na(x) | data.table::chmatch(x, bad_chr, nomatch = 0L) > 0L
}

# Scoped build flags so `build_primary_production()` and `.build_cache` can
# skip computing unused `.backcast_sd_log` lookups and unused scoped
# `.cb_extracts` without changing `.read_production()`'s signature (whep#777).
.prod_build_opts <- new.env(parent = emptyenv())
.prod_build_opts$uncertainty <- TRUE
.prod_build_opts$extracts <- TRUE

.with_prod_uncertainty <- function(needed, expr) {
  prev <- .prod_build_opts$uncertainty
  .prod_build_opts$uncertainty <- isTRUE(needed)
  on.exit(.prod_build_opts$uncertainty <- prev, add = TRUE)
  force(expr)
}

.with_prod_extracts <- function(needed, expr) {
  prev <- .prod_build_opts$extracts
  .prod_build_opts$extracts <- isTRUE(needed)
  on.exit(.prod_build_opts$extracts <- prev, add = TRUE)
  force(expr)
}

# Reclaim large dead vectors between multi-million-row pipeline stages so
# uncollected mmap blocks return to the OS and freed arena chunks are reused
# before the next stage allocates (whep#777). Gated on row count so small
# fixtures and unit tests pay zero GC overhead.
.maybe_gc <- function(n_rows, min_rows = 500000L) {
  if (is.numeric(n_rows) && length(n_rows) == 1L && n_rows >= min_rows) {
    gc(verbose = FALSE)
  }
  invisible(NULL)
}

.prod_ensure_polity <- function(df, fallback_retired = FALSE, .copy = TRUE) {
  was_dt <- data.table::is.data.table(df)
  if (
    "polity_code" %in%
      names(df) &&
      is.character(df[["polity_code"]]) &&
      !.any_blank_chr(df[["polity_code"]])
  ) {
    if (was_dt) {
      return(
        if (isTRUE(.copy)) {
          data.table::copy(df)
        } else {
          data.table::setDT(as.list(df))
        }
      )
    }
    return(if (tibble::is_tibble(df)) df else tibble::as_tibble(df))
  }

  out <- if (was_dt) {
    if (isTRUE(.copy)) {
      data.table::copy(df)
    } else {
      data.table::setDT(as.list(df))
    }
  } else {
    data.table::setDT(as.list(df))
  }
  has_legacy <- "area_code" %in% names(out) && "year" %in% names(out)
  has_rep <- "reporting_polity_code" %in% names(out)
  if (!"polity_code" %in% names(out)) {
    if (has_rep) {
      data.table::set(
        out,
        j = "polity_code",
        value = as.character(out[["reporting_polity_code"]])
      )
    } else {
      data.table::set(
        out,
        j = "polity_code",
        value = rep(NA_character_, nrow(out))
      )
    }
  } else if (!is.character(out[["polity_code"]])) {
    data.table::set(
      out,
      j = "polity_code",
      value = as.character(out[["polity_code"]])
    )
  }
  if (.any_blank_chr(out[["polity_code"]]) && (has_rep || has_legacy)) {
    need <- .is_blank_chr(out[["polity_code"]])
    if (!isTRUE(.copy)) {
      data.table::set(
        out,
        j = "polity_code",
        value = data.table::copy(out[["polity_code"]])
      )
    }
    if (has_rep) {
      rep_v <- as.character(out[["reporting_polity_code"]])
      fill_rep <- need & !.is_blank_chr(rep_v)
      if (any(fill_rep)) {
        data.table::set(
          out,
          i = which(fill_rep),
          j = "polity_code",
          value = rep_v[fill_rep]
        )
        need <- .is_blank_chr(out[["polity_code"]])
      }
    }
    if (any(need) && has_legacy) {
      resolved <- .prod_resolve_polity_vec(
        out[["area_code"]][need],
        out[["year"]][need],
        fallback_retired = fallback_retired
      )
      data.table::set(out, i = which(need), j = "polity_code", value = resolved)
    }
  }
  if (was_dt) {
    return(whep_carry_access(out, df))
  }
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(out), df)
}

.prod_enter_polity <- function(
  df,
  drop_legacy = TRUE,
  fallback_retired = FALSE,
  .copy = TRUE
) {
  was_dt <- data.table::is.data.table(df)
  has_legacy <- "area_code" %in% names(df)
  had_polity <- "polity_code" %in% names(df)
  dt_in <- if (was_dt) {
    df
  } else {
    whep_carry_access(data.table::setDT(as.list(df)), df)
  }
  dt <- .prod_ensure_polity(
    dt_in,
    fallback_retired = fallback_retired,
    .copy = .copy
  )
  leg_map <- NULL
  if (has_legacy && nrow(dt) > 0L) {
    pc_raw <- dt[["polity_code"]]
    lc_raw <- dt[["area_code"]]
    if (!anyNA(pc_raw) && !anyNA(lc_raw)) {
      keep <- !duplicated(pc_raw)
      leg_map <- stats::setNames(
        as.integer(lc_raw[keep]),
        as.character(pc_raw[keep])
      )
    } else {
      ok <- !is.na(pc_raw) & !is.na(lc_raw)
      if (any(ok)) {
        pc <- as.character(pc_raw[ok])
        lc <- as.integer(lc_raw[ok])
        keep <- !duplicated(pc)
        leg_map <- stats::setNames(lc[keep], pc[keep])
      }
    }
  }
  if (isTRUE(drop_legacy) && has_legacy) {
    data.table::set(dt, j = "area_code", value = NULL)
  }
  list(
    dt = dt,
    was_dt = was_dt,
    has_legacy = has_legacy,
    had_polity = had_polity,
    orig_names = names(df),
    map = leg_map
  )
}

.prod_attach_legacy_col <- function(df, map = NULL) {
  if ("area_code" %in% names(df) || !"polity_code" %in% names(df)) {
    return(df)
  }
  vals <- .prod_polity_to_legacy(df[["polity_code"]], map = map)
  if (data.table::is.data.table(df)) {
    out <- data.table::setDT(as.list(df))
    data.table::set(out, j = "area_code", value = vals)
    return(whep_carry_access(out, df))
  }
  out <- tibble::as_tibble(df)
  out[["area_code"]] <- vals
  whep_carry_access(out, df)
}

.prod_exit_polity <- function(df, ctx, keep_polity = FALSE, .copy = TRUE) {
  is_dt <- data.table::is.data.table(df)
  out <- if (is_dt) {
    if (isTRUE(.copy)) {
      data.table::copy(df)
    } else {
      data.table::setDT(as.list(df))
    }
  } else {
    tibble::as_tibble(df)
  }
  if (isTRUE(ctx$has_legacy) && !("area_code" %in% names(out))) {
    vals <- .prod_polity_to_legacy(out[["polity_code"]], map = ctx$map)
    if (is_dt) {
      data.table::set(out, j = "area_code", value = vals)
    } else {
      out[["area_code"]] <- vals
    }
  }
  if (
    !isTRUE(keep_polity) &&
      !isTRUE(ctx$had_polity) &&
      "polity_code" %in% names(out)
  ) {
    if (is_dt) {
      data.table::set(out, j = "polity_code", value = NULL)
    } else {
      out[["polity_code"]] <- NULL
    }
  }
  if (!is.null(ctx$orig_names) && setequal(names(out), ctx$orig_names)) {
    if (is_dt) {
      data.table::setcolorder(out, ctx$orig_names)
    } else {
      out <- out[, ctx$orig_names, drop = FALSE]
    }
  }
  if (isTRUE(ctx$was_dt) && !is_dt) {
    return(whep_carry_access(data.table::as.data.table(out), df))
  }
  if (!isTRUE(ctx$was_dt) && is_dt) {
    data.table::setDF(out)
    attr(out, ".internal.selfref") <- NULL
    return(whep_carry_access(tibble::as_tibble(out), df))
  }
  whep_carry_access(out, df)
}

# Valid `[valid_start, valid_end)` bounds for polities belonging to a
# multi-polity reporting area so year-axis completions never fabricate phantom
# out-of-span rows across polity transitions (e.g., DEU-1949-1990 vs
# DEU-1990-2025, EGY-1925-1967 vs EGY-1967-1979 vs EGY-1979-2025).
.prod_multi_polity_spans <- local({
  cache <- NULL

  function() {
    if (!is.null(cache)) {
      return(cache)
    }
    cw <- whep::polity_area_crosswalk
    ok <- !is.na(cw[["area_code"]]) &
      !is.na(cw[["polity_code"]]) &
      !is.na(cw[["polity_start_year"]]) &
      !is.na(cw[["polity_end_year"]])
    sub <- unique(
      data.table::data.table(
        .leg = as.integer(cw[["area_code"]][ok]),
        polity_code = as.character(cw[["polity_code"]][ok]),
        .p_start = as.integer(cw[["polity_start_year"]][ok]),
        .p_end = as.integer(cw[["polity_end_year"]][ok])
      ),
      by = c(".leg", "polity_code")
    )
    counts <- table(sub[[".leg"]])
    multi_legs <- as.integer(names(counts)[counts > 1L])
    if (length(multi_legs) == 0L) {
      cache <<- data.table::data.table(
        polity_code = character(),
        valid_start = numeric(),
        valid_end = numeric()
      )
      return(cache)
    }
    sub_m <- sub[sub[[".leg"]] %in% multi_legs]
    data.table::setorderv(sub_m, c(".leg", ".p_start", ".p_end"))
    legs <- sub_m[[".leg"]]
    starts <- as.numeric(sub_m[[".p_start"]])
    ends <- as.numeric(sub_m[[".p_end"]])
    n <- nrow(sub_m)
    is_first <- c(TRUE, legs[-1L] != legs[-n])
    is_last <- c(legs[-n] != legs[-1L], TRUE)
    next_start <- c(starts[-1L], NA_real_)
    next_start[is_last] <- NA_real_
    v_start <- ifelse(is_first, -Inf, starts)
    v_end <- ifelse(is_last, Inf, pmin(ends, next_start, na.rm = TRUE))
    res <- data.table::data.table(
      polity_code = sub_m[["polity_code"]],
      valid_start = v_start,
      valid_end = v_end
    )
    cache <<- unique(res, by = "polity_code")
    cache
  }
})

.prod_trim_polity_skeleton <- function(grid, polity_col = "polity_code") {
  if (
    !polity_col %in% names(grid) || !"year" %in% names(grid) || nrow(grid) == 0L
  ) {
    return(grid)
  }
  spans <- .prod_multi_polity_spans()
  if (nrow(spans) == 0L) {
    return(grid)
  }
  idx <- match(as.character(grid[[polity_col]]), spans[["polity_code"]])
  hit <- !is.na(idx)
  if (!any(hit)) {
    return(grid)
  }
  yr <- as.numeric(grid[["year"]])
  keep <- !hit |
    (yr >= spans[["valid_start"]][idx] & yr < spans[["valid_end"]][idx])
  grid[keep]
}

.iso3_year_polity_bridge <- function(
  years = NULL,
  include_unmapped = FALSE,
  collapse_pre_split = TRUE
) {
  br <- data.table::as.data.table(.iso3_year_area_bridge(
    years = years,
    code_col = "polity_area_code",
    include_unmapped = include_unmapped,
    collapse_pre_split = collapse_pre_split
  ))
  if (nrow(br) == 0L) {
    br[, polity_code := character(0L)]
    return(br)
  }
  yr_vec <- if ("year" %in% names(br)) {
    as.integer(br[["year"]])
  } else {
    rep(2020L, nrow(br))
  }
  br[, polity_code := .prod_resolve_polity_vec(br[["area_code"]], yr_vec)]
  br
}

# The `area` label of every polity-year a labelled frame carries (whep#981).
#
# `area` is the display name of the polity in that year. As a key of a
# year-axis fill or completion it made each label its own series, cut at the
# change and carried flat over the other label's years as a second row for the
# same territory. The yield chain therefore keys on `polity_code` alone and
# puts the label back from this lookup at its end.
#
# That is sound only while each polity-year has ONE label (whep#563): two would
# mean two territories share a key, and the code-keyed chain would sum them.
# So two labels stop the build rather than one being picked.
.area_label_lookup <- function(df) {
  dt <- .prod_ensure_polity(
    if (data.table::is.data.table(df)) df else data.table::setDT(as.list(df)),
    .copy = FALSE
  )
  labels <- dt[
    !is.na(polity_code) & !is.na(area) & !is.na(year),
    .(polity_code = as.character(polity_code), year = as.numeric(year), area)
  ]
  labels <- unique(labels)
  twice <- labels[duplicated(labels, by = c("polity_code", "year"))]
  if (nrow(twice) > 0L) {
    shown <- utils::head(paste(twice$polity_code, "in", twice$year), 5L)
    cli::cli_abort(
      c(
        "{cli::qty(nrow(twice))}{nrow(twice)} bucket-year{?s}
         carr{?ies/y} more than one {.field area} label.",
        "x" = "The production yield chain keys on {.field polity_code} alone,
               so it would sum the territories that share the code.",
        "i" = "First: {.val {shown}}."
      ),
      class = "whep_error_bucket_two_labels"
    )
  }
  data.table::setkeyv(labels, c("polity_code", "year"))
  labels[]
}

# Put the territory display label back on each row: its own polity-year's, or
# for a year no source labelled (one the chain completed into), the polity's
# nearest labelled year's.
.attach_area_label <- function(df, labels) {
  was_dt <- data.table::is.data.table(df)
  has_complete_pol <- "polity_code" %in%
    names(df) &&
    is.character(df[["polity_code"]]) &&
    !.any_blank_chr(df[["polity_code"]])
  if (has_complete_pol) {
    query <- data.table::data.table(
      polity_code = df[["polity_code"]],
      year = as.numeric(df[["year"]])
    )
    hit <- labels[
      query,
      on = c("polity_code", "year"),
      roll = "nearest",
      which = TRUE
    ]
    area_vals <- labels[["area"]][hit]
    if (was_dt) {
      out <- data.table::copy(df)
      data.table::set(out, j = "area", value = area_vals)
      return(whep_carry_access(out, df))
    }
    out <- tibble::as_tibble(df)
    out[["area"]] <- area_vals
    return(whep_carry_access(out, df))
  }
  ctx <- .prod_enter_polity(df, drop_legacy = FALSE, .copy = was_dt)
  dt <- ctx$dt
  query <- data.table::data.table(
    polity_code = as.character(dt[["polity_code"]]),
    year = as.numeric(dt[["year"]])
  )
  hit <- labels[
    query,
    on = c("polity_code", "year"),
    roll = "nearest",
    which = TRUE
  ]
  data.table::set(dt, j = "area", value = labels[["area"]][hit])
  .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity, .copy = FALSE)
}

.read_production <- function(
  start_year = 1850,
  end_year = 2023,
  historical_data = NULL,
  federation_land = "none",
  land_method = "present_day",
  fodder_split = "fao_mix",
  meat_nes_backcast = "agriland",
  backcast_method = "legacy",
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  output_years <- start_year:end_year
  backcast_years <- .historical_bridge_years(output_years)
  years_df <- tibble::tibble(year = backcast_years)

  # FAOSTAT data begins at 1961. When historical extension is needed,
  # we must also read the FAOSTAT anchor years to extrapolate from.
  # All reads use `years` (which may extend beyond output_years);
  # the output is trimmed to `output_years` at the end.
  #
  # A requested window is also widened by a margin either side (#666). The
  # yield chain no longer reads `years` at all (see `.yield_chain_years()`), so
  # the margin now only widens the land-area and historical-yield reads. A
  # full-range request takes the historical branch and is therefore unaffected.
  needs_historical <- start_year < 1962L
  anchor_ceiling <- if (identical(backcast_method, "ssm_proxy")) {
    1975L
  } else {
    1965L
  }
  years <- if (needs_historical) {
    start_year:max(end_year, anchor_ceiling)
  } else {
    max(start_year - .yield_year_margin, 1850L):(end_year + .yield_year_margin)
  }

  # 1-7 are the yield chain. It reads its own span, not `years`: see
  # `.yield_chain_years()`. Only the yield table leaves it, trimmed to `years`.
  chain_years <- .yield_chain_years(start_year, end_year)
  need_extracts <- isTRUE(.prod_build_opts$extracts)
  need_unc <- isTRUE(.prod_build_opts$uncertainty)

  # 1. Read commodity balances (for gap-filling). The CBS build reuses the
  # extracts, so they stay on the window; the chain reads only `production`
  # over its own span, which costs a tenth of the full extraction. When
  # extracts are not needed (scoped `.build_cache` calls), skip the extra
  # full-element read (whep#777).
  if (need_extracts || identical(chain_years, years)) {
    cbs_prod_raw <- .read_cbs_production(years = years)
    cb_extracts <- if (need_extracts) {
      attr(cbs_prod_raw, ".cb_extracts")
    } else {
      NULL
    }
    attr(cbs_prod_raw, ".cb_extracts") <- NULL
    if (!identical(chain_years, years)) {
      cbs_prod_raw <- .with_prod_extracts(
        FALSE,
        .read_cbs_production(chain_years, elements = "production")
      )
      attr(cbs_prod_raw, ".cb_extracts") <- NULL
    }
  } else {
    cb_extracts <- NULL
    cbs_prod_raw <- .read_cbs_production(chain_years, elements = "production")
    attr(cbs_prod_raw, ".cb_extracts") <- NULL
  }

  # 2. Read and process FAOSTAT crop/livestock production
  fao_crop_liv <- .read_fao_crop_liv(years = chain_years)

  # 3. Fodder crops (year 2013 excluded — known bad data in old source)
  fodder <- if (identical(gapfill_method, "legacy")) {
    .build_fodder(
      fao_crop_liv,
      years = chain_years,
      fodder_split = fodder_split
    )
  } else {
    .build_fodder(
      fao_crop_liv,
      years = chain_years,
      fodder_split = fodder_split,
      gapfill_method = gapfill_method
    )
  }

  # 4. Combine FAO + fodder (no tea correction — see .fix_production)
  fao_combined <- dplyr::bind_rows(fao_crop_liv, fodder) |>
    .prod_ensure_polity(.copy = FALSE)
  rm(fao_crop_liv, fodder)
  # Steps 5-7 key on `polity_code` alone and the label goes back on at the end
  # of the chain, one per polity-year (whep#981, Policy 11).
  area_labels <- .area_label_lookup(fao_combined)

  # 5. Livestock stocks (carries `.fao_stocks` attribute so slaughter shares
  # below reuse the 6.65M-row emissions-livestock read instead of re-reading)
  fao_liv_all <- if (identical(gapfill_method, "legacy")) {
    .build_livestock_stocks(
      fao_combined,
      years = chain_years
    )
  } else {
    .build_livestock_stocks(
      fao_combined,
      years = chain_years,
      gapfill_method = gapfill_method
    )
  }
  fao_stocks_cache <- attr(fao_liv_all, ".fao_stocks")
  attr(fao_liv_all, ".fao_stocks") <- NULL

  # 5b. Livestock slaughter counts (read counts, no year-axis fill: scoped)
  fao_slaughter <- if (is.null(fao_stocks_cache)) {
    .build_livestock_slaughter(
      .trim_yield_chain(fao_combined, chain_years, years)
    )
  } else {
    .build_livestock_slaughter(
      .trim_yield_chain(fao_combined, chain_years, years),
      fao_stocks = fao_stocks_cache
    )
  }
  rm(fao_stocks_cache)

  # 6. Primary dataset (crops + livestock + the synthetic Game herd)
  primary_raw <- .combine_primary_raw(fao_combined, fao_liv_all)
  rm(fao_combined, fao_liv_all)

  # 7. Yield calculation + gap-filling. When a narrower window is requested
  # under `"legacy"` gap-filling, `.compute_yields()` restricts the heavy
  # completion, collapse, CBS ratio and imputation passes to `years` while
  # pulling exact off-window bounding anchors for `yield_c`, `yield_glo` and
  # `prod_cbs_ratio` (whep#1082). Full-range builds pass `target_years = NULL`
  # and take the untouched unscoped path.
  yield_target <- if (!identical(chain_years, years)) years else NULL
  yield_all <- (if (identical(gapfill_method, "legacy")) {
    if (is.null(yield_target)) {
      .compute_yields(primary_raw, cbs_prod_raw)
    } else {
      .compute_yields(
        primary_raw,
        cbs_prod_raw,
        target_years = yield_target
      )
    }
  } else {
    .compute_yields(
      primary_raw,
      cbs_prod_raw,
      gapfill_method = gapfill_method
    )
  }) |>
    .trim_yield_chain(chain_years, years) |>
    .attach_area_label(area_labels)
  rm(cbs_prod_raw)

  # 8. Assemble to final format (no dissolved-country filter — see .fix_production)
  primary_raw_win <- .trim_yield_chain(primary_raw, chain_years, years)
  rm(primary_raw)
  primary_raw2 <- .assemble_production_raw(
    yield_all,
    primary_raw_win |>
      .attach_area_label(area_labels)
  )
  rm(area_labels)
  keep_post1961_unc <- need_unc && !identical(gapfill_method, "legacy")
  if (!keep_post1961_unc) {
    rm(yield_all, primary_raw_win)
  }

  historical_rows <- .prepare_historical_production(
    historical_data,
    years = backcast_years
  )
  if (nrow(historical_rows) > 0L) {
    cli::cli_alert_info(
      "Adding {nrow(historical_rows)} harmonized historical production row{?s}"
    )
    primary_raw2 <- dplyr::bind_rows(primary_raw2, historical_rows)
  }
  rm(historical_rows)

  # 9. Historical extension
  land_areas <- .read_land_areas(years = years)
  int_yields <- .read_int_yields(years = years)
  pop_wide <- if (needs_historical && identical(backcast_method, "ssm_proxy")) {
    .read_backcast_covariates(
      years = years,
      land_areas = land_areas,
      federation_land = federation_land
    )
  } else {
    NULL
  }

  primary_ext <- .extend_historical(
    primary_raw2,
    years_df,
    land_areas,
    federation_land = federation_land,
    land_wide = .historical_land_wide(land_method, years),
    meat_nes_backcast = meat_nes_backcast,
    backcast_method = backcast_method,
    pop_wide = pop_wide
  )
  rm(primary_raw2)
  .maybe_gc(nrow(primary_ext))

  # 10. Add grassland + historical yields
  grassland <- .build_grassland(land_areas)
  rm(land_areas)

  prod_long <- primary_ext |>
    dplyr::bind_rows(grassland)
  rm(primary_ext, grassland)
  if (keep_post1961_unc) {
    prod_long <- .merge_post1961_uncertainty(
      prod_long,
      primary_raw_win,
      yield_all
    )
    rm(primary_raw_win, yield_all)
  }
  fao_flags <- .production_flag_lookup(prod_long)

  wide_with_yields <- if (identical(backcast_method, "ssm_proxy")) {
    .add_historical_yields(
      prod_long,
      int_yields,
      backcast_method = backcast_method,
      pop_wide = pop_wide
    )
  } else {
    .add_historical_yields(prod_long, int_yields)
  }
  rm(int_yields, pop_wide)
  unc_lookup <- if (
    need_unc &&
      (identical(backcast_method, "ssm_proxy") ||
        !identical(gapfill_method, "legacy"))
  ) {
    .production_uncertainty_lookup(prod_long, wide_with_yields)
  } else {
    NULL
  }
  rm(prod_long)
  .maybe_gc(nrow(wide_with_yields))

  result <- .finalise_primary(wide_with_yields)
  rm(wide_with_yields)
  .maybe_gc(nrow(result))
  result <- .attach_production_flags(result, fao_flags)
  rm(fao_flags)
  if (!is.null(unc_lookup)) {
    result <- .attach_production_uncertainty(result, unc_lookup)
    rm(unc_lookup)
  }
  result <- result |>
    dplyr::bind_rows(fao_slaughter) |>
    .filter_years(output_years) |>
    .prod_attach_legacy_col()
  rm(fao_slaughter)

  attr(result, ".cb_extracts") <- cb_extracts
  result
}


#' Step 2: Apply Global-ported corrections to production data
#'
#' @description
#' Applies the data corrections that were originally in
#' `Global/R/crop_liv_prod.r`. These modify values but do not add
#' QC metadata. Each correction is documented inline.
#'
#' **Corrections applied:**
#' * **Tea ÷ 4.37** — FAOSTAT reports tea in fresh-leaf weight;
#'   this converts to made-tea weight for years after 1990. Affects
#'   both `tonnes` and yield units (`t_ha`, `t_head`, `t_LU`).
#' * **Rice × 0.67** — FAOSTAT reports rice production as paddy;
#'   this converts paddy rice tonnes and yields to milled equivalent.
#' * **Dissolved countries** — removes overlapping country/year
#'   observations (e.g. Czechoslovakia after 1992).
#'
#' @param df A tibble from `.read_production()`.
#'
#' @returns The same tibble with corrected values.
#'
#' @keywords internal
#' @noRd
.fix_production <- function(df) {
  df |>
    .correct_tea_final() |>
    .fix_rice_milled_equiv() |>
    .filter_dissolved_countries()
}


#' Step 3: Flag production data-quality anomalies
#'
#' @description
#' Detects and optionally smooths data-quality issues in the production
#' dataset. Adds a `qc_flag` character column.
#'
#' **Flags applied:**
#' * `carry_forward` — constant-value tail (≥ `min_run` identical final
#'   years). Likely FAOSTAT carry-forward imputation.
#' * `spike` — year-on-year change exceeding `spike_ratio`.
#' * `fodder_break` — the 1984/1985 EU fodder reporting discontinuity.
#'
#' @param df A tibble from `.fix_production()` (or `.read_production()`).
#' @param smooth Logical. Replace carry-forward tails with a linear
#'   trend? Default `FALSE`.
#' @param anchor_years Integer. Years for trend anchor. Default `5`.
#' @param spike_ratio Numeric. Threshold. Default `10`.
#' @param spike_min Numeric. Minimum value. Default `1000`.
#' @param min_run Integer. Minimum carry-forward run. Default `3`.
#'
#' @returns The input tibble plus a `qc_flag` column.
#'
#' @keywords internal
#' @noRd
.qc_production <- function(
  df,
  smooth = FALSE,
  anchor_years = 5L,
  spike_ratio = 10,
  spike_min = 1000,
  min_run = 3L
) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE)
  dt <- ctx$dt
  by_cols <- c(
    "area",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "unit"
  )

  dt <- dt |>
    .flag_cf_and_spikes(
      by = by_cols,
      min_run = min_run,
      spike_ratio = spike_ratio,
      spike_min = spike_min
    ) |>
    .flag_fodder_break(item_col = "item_prod")

  if (smooth) {
    dt <- .smooth_carry_forward(
      dt,
      by = by_cols,
      anchor_years = anchor_years
    )
    # The smoothed value is a linear trend WHEP fitted over the anchor years,
    # not the figure FAOSTAT published, so the flag goes with the number it
    # replaced (whep#1044).
    if ("fao_flag" %in% names(dt)) {
      dt[,
        fao_flag := data.table::fifelse(
          !is.na(qc_carry_forward) & qc_carry_forward,
          NA_character_,
          fao_flag
        )
      ]
    }
  }

  dt <- .collapse_qc_flags(dt)
  .qc_summary(dt, "Primary Production")
  .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity)
}

# -- Input reading helpers -----------------------------------------------------

.cb_extract_prod_rows <- function(df) {
  el <- df[["element"]]
  keep <- which(!is.na(el) & el == "production")
  cols <- intersect(
    c(
      "area",
      "area_code",
      "polity_code",
      "reporting_polity_code",
      "year",
      "item_cbs",
      "item_cbs_code",
      "element",
      "value"
    ),
    names(df)
  )
  out <- if (data.table::is.data.table(df)) {
    df[keep, cols, with = FALSE]
  } else {
    data.table::setDT(lapply(as.list(df)[cols], `[`, keep))
  }
  whep_carry_access(out, df)
}

.read_cbs_production <- function(years = NULL, elements = NULL) {
  cli::cli_progress_step("Reading CBS production")
  keep_extracts <- isTRUE(.prod_build_opts$extracts)
  fbs_new <- .extract_cb("faostat-fbs-new", years, elements)
  p_fbs_new <- .cb_extract_prod_rows(fbs_new)
  if (!keep_extracts) {
    rm(fbs_new)
  }
  fbs_old <- .extract_cb("faostat-fbs-old", years, elements)
  p_fbs_old <- .cb_extract_prod_rows(fbs_old)
  if (!keep_extracts) {
    rm(fbs_old)
  }
  cbs_anim <- .extract_cb("faostat-cbs-old-animal", years, elements)
  p_cbs_anim <- .cb_extract_prod_rows(cbs_anim)
  if (!keep_extracts) {
    rm(cbs_anim)
  }
  cbs_crops <- .extract_cb("faostat-cbs-old-crops", years, elements)
  p_cbs_crops <- .cb_extract_prod_rows(cbs_crops)
  if (!keep_extracts) {
    rm(cbs_crops)
  }

  acc <- whep_carry_access(
    tibble::tibble(),
    p_fbs_new,
    p_fbs_old,
    p_cbs_anim,
    p_cbs_crops
  )
  dt <- data.table::rbindlist(
    list(p_fbs_new, p_fbs_old, p_cbs_anim, p_cbs_crops),
    use.names = TRUE,
    fill = TRUE
  )
  rm(p_fbs_new, p_fbs_old, p_cbs_anim, p_cbs_crops)
  dt <- .prod_ensure_polity(dt, .copy = FALSE)
  dt <- dt[,
    .(t_cbs = mean(value, na.rm = TRUE)),
    by = c(
      "area",
      "polity_code",
      "year",
      "item_cbs",
      "item_cbs_code",
      "element"
    )
  ]
  dt[is.nan(t_cbs), t_cbs := NA_real_]
  dt <- whep_carry_access(
    dt[, .(year, polity_code, item_cbs_code, item_cbs, t_cbs)],
    acc
  )

  # Attach CB extracts so CBS build can reuse them when retained
  if (keep_extracts) {
    attr(dt, ".cb_extracts") <- list(
      fbs_new = fbs_new,
      fbs_old = fbs_old,
      cbs_crops = cbs_crops,
      cbs_animals = cbs_anim
    )
  }
  dt
}

.read_fao_crop_liv <- function(years = NULL) {
  cli::cli_progress_step("Reading FAO crops/livestock")
  # Push column projection and element/unit membership into Arrow: downstream
  # stages only consume `ha`/`t` rows (crops, fodder DM yields, livestock
  # product tonnes), `Stocks` (livestock herds) and `Producing
  # Animals/Slaughtered` (slaughter counts). Skipping unused FAOSTAT `Yield`,
  # `Milk Animals`, `Laying` and `1000 No` rows drops ~30% of the pin before
  # materialising it in R while preserving every `(area_code, year)` label.
  dt <- .with_read_pushdown(
    .read_input("faostat-production", years = years, year_col = "Year"),
    col_select = c(
      "Item Code",
      "Item",
      "Area Code",
      "Unit",
      "Element",
      "Year",
      "Value",
      "Flag"
    ),
    row_filter = list(list(
      Unit = c("ha", "t"),
      Element = c("Stocks", "Producing Animals/Slaughtered")
    ))
  )
  acc <- whep_carry_access(tibble::tibble(), dt)
  data.table::setnames(
    dt,
    c("Item Code", "Item", "Area Code", "Unit", "Element", "Year", "Value"),
    c(
      "item_prod_code",
      "item_prod",
      "area_code",
      "unit",
      "element",
      "year",
      "value"
    )
  )
  # Rename FAOSTAT flag so .aggregate_to_polities carries it through.
  #
  # Absence is reported rather than tolerated. Every one of the 4,209,110 rows
  # of the pin carries a flag, so a missing column means the pin was rebuilt
  # without it -- and everything downstream would then complete the column with
  # NA and pass every shape check, which is how whep#1044 stayed invisible.
  # A guard that only asserts the column EXISTS cannot see that.
  if ("Flag" %in% names(dt)) {
    data.table::setnames(dt, "Flag", "fao_flag")
  } else {
    cli::cli_warn(
      c(
        "{.field faostat-production} carries no {.field Flag} column.",
        "!" = "Every production row's {.field fao_flag} will be {.val NA},
               so the CBS cannot tell an official measurement from FAO's own
               estimate.",
        "i" = "The pin is expected to keep FAOSTAT's observation-status codes;
               regenerate it from a download that includes them (whep#1044)."
      ),
      class = "whep_warn_missing_prod_flag"
    )
  }
  dt <- .flax_to_fibre_basis(dt)
  acc <- whep_carry_access(acc, dt)
  dt[, item_prod_code := as.character(item_prod_code)]
  dt <- .aggregate_to_polities(
    dt,
    item_prod_code,
    item_prod,
    source_label = "faostat-production"
  )
  dt <- .prod_ensure_polity(dt, .copy = FALSE)
  data.table::setorderv(
    dt,
    c(
      "year",
      "area",
      "polity_code",
      "item_prod_code",
      "item_prod",
      "element",
      "unit"
    )
  )
  whep_carry_access(dt, acc)
}

# `dependency_land` decides what happens to LUH2 land reported for a crown
# dependency or overseas territory whose sovereign the crosswalk names but
# which has no FAOSTAT `area_code` of its own: JEY, GGY, IMN, ALA, BLM, SXM.
# "drop" is what the pipeline has always done, though only as a side effect of
# the bridge being keyed by a numeric bucket; "sovereign" folds the land into
# the sovereign polity's bucket instead. That is a change in what `GBR` and
# `NLD` mean in a land series (18.8 Mha-years over 1850-2022, 0.0008% of LUH2
# land), so it is a decision rather than a default: to take it, swap the two
# strings below.
.read_land_areas <- function(
  years = NULL,
  dependency_land = c("drop", "sovereign"),
  beyond_horizon = c("warn", "error", "hold_last")
) {
  dependency_land <- match.arg(dependency_land)
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  cli::cli_progress_step("Reading land areas")
  dt <- .read_input("luh2-areas", years = years, year_col = "Year")
  horizon <- .luh2_areas_apply_horizon(
    dt,
    years = years,
    beyond_horizon = beyond_horizon,
    read_all = function() {
      .read_input("luh2-areas", years = NULL, year_col = "Year")
    }
  )
  acc <- whep_carry_access(tibble::tibble(), dt, horizon$dt)
  dt <- horizon$dt
  held_years <- horizon$held_years
  data.table::setnames(dt, c("ISO3", "Year"), c("iso3c", "year"))
  area_bridge <- .land_bridge_by_year(years = unique(dt$year))
  area_bridge <- .add_land_bucket_label(area_bridge)
  if (dependency_land == "sovereign") {
    dt <- .attribute_dependency_land(dt, area_bridge$iso3c)
  }
  dt <- merge(
    dt,
    area_bridge,
    by = c("iso3c", "year"),
    all.x = TRUE,
    sort = FALSE
  )
  # Say WHICH KIND of unmatched. The old single message reported two unrelated
  # facts as one, and the proportions make that misleading. Measured over the
  # whole pin, 1850-2022:
  #
  #   -99, LUH2's own unassigned marker   8,620 Mha   0.358% of all LUH2 area
  #   the six real territories                19 Mha   0.0008%
  #
  # The sentinel is 459x the territories, so almost everything the old warning
  # appeared to be losing is land LUH2 itself attributes to no country -- a
  # property of the source, not a gap in this project's coverage.
  #
  # The six are Jersey, Guernsey, Isle of Man, Saint-Barthelemy, Aland and Sint
  # Maarten. Each IS in the crosswalk, carrying its sovereign's polity, but its
  # row has no FAOSTAT area code and `include_unmapped = FALSE` above drops
  # exactly those. So "not found in polity_area_crosswalk" was wrong about them:
  # the mapping exists, the area code does not. Attributing their land to the
  # sovereign is a modelling decision rather than a lookup -- LUH2 reports GBR
  # separately, so folding Jersey in changes what GBR means -- so it is whep#407
  # and the drop behaviour here is deliberately unchanged.
  unmatched <- unique(dt[is.na(area), iso3c])
  if (length(unmatched) > 0) {
    sentinels <- unmatched[!grepl("^[A-Z]{3}$", unmatched)]
    territories <- setdiff(unmatched, sentinels)
    if (length(sentinels) > 0) {
      cli::cli_inform(
        "LUH2 rows with no country assignment in the source, dropping:
         {sentinels}. Not a coverage gap -- the source attributes this land to
         no territory."
      )
    }
    if (length(territories) > 0) {
      cli::cli_warn(
        "LUH2 territories with no FAOSTAT area code, dropping: {territories}.
         Each has a polity upstream but no area code to aggregate through; see
         whep#407."
      )
    }
  }
  dt <- dt[!is.na(area)]
  dt <- dt[year > 1849]
  out <- whep_carry_access(.fix_luh2_crop_collapse(dt), acc)
  attr(out, "held_years") <- held_years
  out
}

# One `area_code` per `(iso3c, year)` via the unified year-aware ISO3 bridge
# `.iso3_year_area_bridge()`. Under `whep.unfold_predecessor_bucket = "all"`,
# maps `SDN` to `206` (<=2011) and `276` (>=2012) and collapses pre-split `SSD`
# (<=2011) onto `206` so `SUD-1956-2011` grassland area is conserved (#680,
# #1414).
.land_bridge_by_year <- function(area_bridge = NULL, years) {
  .iso3_year_polity_bridge(
    years = years,
    include_unmapped = FALSE,
    collapse_pre_split = TRUE
  )
}

# The `area` label a LUH2 aggregation bucket carries, one per bucket code.
#
# `.current_area_lookup()` pairs each reporting area's OWN name with the
# `polity_area_code` of the bucket it is summed into, so labelling a bucket
# from a member gives one `area_code` several `area` values -- exactly the
# defect whep#563 fixed in `.aggregate_to_polities()`, on the land path.
# Bucket 206 then reaches `.build_grassland()` as two rows, "Sudan (former)"
# and "South Sudan", sharing `area_code` 206, and its group key contains both
# columns so the two are never summed. `.dedup_production()` keys on
# (year, area_code, item_prod_code, unit), sees them as competing sources and
# keeps ONE, discarding the other's pasture instead of adding it.
#
# The label therefore has to be a property of the bucket: the bucket code's
# own reporting-area name, falling back to the lowest-coded member for a
# bucket that is not itself a reporting area. Deterministic either way, so it
# cannot depend on row order or on which member happens to report.
.add_land_bucket_label <- function(area_bridge) {
  lookup <- .current_area_lookup(include_unmapped = FALSE)[
    !is.na(area_code),
    .(area_code = as.integer(area_code), bucket_area = area_name)
  ]
  lookup <- unique(lookup, by = "area_code")
  out <- merge(area_bridge, lookup, by = "area_code", all.x = TRUE)
  fallback <- .current_area_lookup(include_unmapped = FALSE)[
    !is.na(polity_area_code) & !is.na(area_name),
    .(
      area_code = as.integer(polity_area_code),
      member_code = as.integer(area_code),
      area_name
    )
  ]
  data.table::setorderv(fallback, c("area_code", "member_code"))
  fallback <- unique(fallback, by = "area_code")
  fallback[, member_code := NULL]
  out <- merge(out, fallback, by = "area_code", all.x = TRUE)
  out[, area := data.table::fcoalesce(bucket_area, area_name)]
  out[, c("bucket_area", "area_name") := NULL]
  out
}

# Relabel a dependency's LUH2 rows with its sovereign's ISO3, so the ordinary
# area bridge assigns them the sovereign's bucket and label, and sum where both
# report the same land use in the same year. The rows have to be summed rather
# than stacked: `.fix_luh2_crop_collapse()` writes an interpolated value into
# every row matching an (area_code, year, Land_Use) key, so leaving two rows
# under one bucket would repair a collapsed year to twice the intended area.
# `known_iso3` guards against relabelling to a sovereign the bridge itself
# cannot resolve, which would move the loss rather than remove it.
.attribute_dependency_land <- function(land_areas, known_iso3) {
  dt <- data.table::as.data.table(land_areas)
  map <- .dependency_sovereign_iso3()
  map <- map[sovereign_iso3c %in% known_iso3 & iso3c %in% dt$iso3c]
  if (nrow(map) == 0L) {
    return(dt)
  }

  cli::cli_alert_info(
    "Attributing LUH2 land to the sovereign polity for: {map$iso3c}"
  )
  sovereign <- stats::setNames(map$sovereign_iso3c, map$iso3c)
  dt[iso3c %in% names(sovereign), iso3c := as.character(sovereign[iso3c])]

  value_cols <- intersect(c("Area_Mha", "C_stock_Tg"), names(dt))
  key_cols <- setdiff(names(dt), value_cols)
  touched <- unique(unname(sovereign))
  data.table::rbindlist(
    list(
      dt[!iso3c %in% touched],
      dt[
        iso3c %in% touched,
        lapply(.SD, sum, na.rm = TRUE),
        by = key_cols,
        .SDcols = value_cols
      ]
    ),
    use.names = TRUE
  )
}

.fix_luh2_crop_collapse <- function(
  land_areas,
  collapse_ratio = 0.02,
  min_neighbor_mha = 0.001
) {
  crop_vars <- c("c3ann", "c3per", "c4ann", "c4per", "c3nfx")
  has_geo <- any(c("polity_code", "area_code") %in% names(land_areas))
  if (
    !has_geo ||
      !all(c("area", "year", "Land_Use", "Area_Mha") %in% names(land_areas))
  ) {
    return(land_areas)
  }

  ctx <- .prod_enter_polity(land_areas, drop_legacy = FALSE)
  dt <- ctx$dt
  crop_totals <- dt[
    Land_Use %in% crop_vars,
    .(cropland_mha = sum(Area_Mha, na.rm = TRUE)),
    by = c("polity_code", "area", "year")
  ]
  data.table::setorderv(crop_totals, c("polity_code", "year"))
  pol_by <- "polity_code"
  crop_totals[,
    `:=`(
      prev_mha = data.table::shift(cropland_mha, 1L),
      next_mha = data.table::shift(cropland_mha, 1L, type = "lead")
    ),
    by = pol_by
  ]
  prev_yr <- crop_totals[,
    list(data.table::shift(year, 1L)),
    by = pol_by
  ][[2L]]
  next_yr <- crop_totals[,
    list(data.table::shift(year, 1L, type = "lead")),
    by = pol_by
  ][[2L]]
  crop_totals[, neighbor_mha := (prev_mha + next_mha) / 2]

  is_bad <- !is.na(crop_totals[["prev_mha"]]) &
    !is.na(crop_totals[["next_mha"]]) &
    !is.na(prev_yr) &
    !is.na(next_yr) &
    prev_yr == crop_totals[["year"]] - 1L &
    next_yr == crop_totals[["year"]] + 1L &
    crop_totals[["prev_mha"]] > min_neighbor_mha &
    crop_totals[["next_mha"]] > min_neighbor_mha &
    crop_totals[["cropland_mha"]] <
      crop_totals[["neighbor_mha"]] * collapse_ratio
  bad <- crop_totals[is_bad, .(polity_code, area, year)]
  if (nrow(bad) == 0L) {
    return(whep_carry_access(
      .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity),
      land_areas
    ))
  }

  repaired <- 0L
  for (i in seq_len(nrow(bad))) {
    pc <- bad$polity_code[i]
    yr <- bad$year[i]
    yr_repaired <- FALSE
    for (lu in crop_vars) {
      prev_val <- dt[
        polity_code == pc & year == yr - 1L & Land_Use == lu,
        Area_Mha
      ]
      next_val <- dt[
        polity_code == pc & year == yr + 1L & Land_Use == lu,
        Area_Mha
      ]
      if (length(prev_val) > 0L && length(next_val) > 0L) {
        vals <- c(prev_val[1L], next_val[1L])
        if (any(!is.na(vals))) {
          hit_i <- which(
            dt[["polity_code"]] == pc &
              dt[["year"]] == yr &
              dt[["Land_Use"]] == lu
          )
          if (length(hit_i) > 0L) {
            data.table::set(
              dt,
              i = hit_i,
              j = "Area_Mha",
              value = mean(vals, na.rm = TRUE)
            )
            yr_repaired <- TRUE
          }
        }
      }
    }
    if (yr_repaired) {
      repaired <- repaired + 1L
    }
  }

  if (repaired > 0L) {
    cli::cli_alert_warning(
      "Repaired {repaired} isolated LUH2 cropland collapse{?s} by adjacent-year interpolation"
    )
  }
  whep_carry_access(
    .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity),
    land_areas
  )
}

.read_int_yields <- function(years = NULL) {
  y_num <- NULL
  if (!is.null(years)) {
    y_num <- as.numeric(years)
    y_num <- y_num[!is.na(y_num)]
    if (length(y_num) == 0L || min(y_num) >= 1962) {
      return(data.table::data.table(
        year = numeric(0L),
        polity_code = character(0L),
        item_prod_code = character(0L),
        yield = numeric(0L),
        yield_spike_replaced = logical(0L),
        area_code = integer(0L)
      ))
    }
  }
  cli::cli_progress_step("Reading international yields")
  # The raw pin carries legacy numeric codes; convert to `polity_code` at
  # Boundary 1 using the reporting-era backcast anchor (Policy 1 & Policy 11).
  #
  # The spike guard below judges each yield against the years around it, so
  # a scoped read is widened by that window and trimmed back afterwards: a
  # 1940 build must see 1935-1945 to damp 1940 exactly as a full build does.
  read_years <- if (is.null(years)) {
    NULL
  } else {
    (min(y_num) - .int_yield_half_window):(max(y_num) +
      .int_yield_half_window)
  }
  dt <- .read_input(
    "international-yields",
    years = read_years,
    year_col = "year"
  )
  acc <- whep_carry_access(tibble::tibble(), dt)
  dt[, item_prod_code := as.character(item_code)]
  dt[, area_code := as.integer(area_code)]
  dt[, item_code := NULL]
  dt <- .prod_ensure_polity(dt)

  dt <- dt[!is.na(yield) & yield != 0 & yield < 100 & !is.na(polity_code)]
  dt <- dt[,
    .(yield = mean(yield, na.rm = TRUE)),
    by = c("year", "polity_code", "item_prod_code")
  ]
  dt <- dt[!is.nan(yield)]
  keep <- dt$year < 1962
  if (!is.null(years)) {
    keep <- keep & dt$year >= min(y_num) & dt$year <= max(y_num)
  }
  out <- .damp_int_yield_spikes(dt, which(keep))[keep]
  whep_carry_access(.prod_attach_legacy_col(out), acc)
}

# -- Yield spikes in the international-yields pin (whep#1652, whep#1669) ------

# The pin holds isolated yields 5-40x the rest of their own series: Turkiye
# wheat 1940 is 30.38 t/ha among ~0.78, India wheat 1905-1909 runs 6.2-12.1
# t/ha among ~1.0 while its harvested area moves 1%. `.add_historical_yields()`
# turns the yield's growth into the back-cast's growth, so each one became a
# one-year tonnage spike: 177 Mt of Turkish wheat in 1940 against ~4.5 Mt.
#
# Any pre-1962 yield above `.int_yield_spike_ratio` times the median of its own
# (polity, item) series over the centred window of +/- `.int_yield_half_window`
# years is replaced by that median. This is a one-sided ratio-to-local-median
# rule rather than a MAD-scaled Hampel filter: it checks `yield > k * median`
# directly instead of scaling deviations by the MAD. Replacing rather than
# dropping matters: a missing proxy year breaks `fill_proxy_growth()`'s chain,
# which would lose every earlier year of the series instead of one.
#
# Replaced rows are marked with `yield_spike_replaced = TRUE` here, carried
# through `.add_historical_yields()` onto back-cast rows that actually consume
# that proxy yield, and stamped with `.int_yield_spike_tag` on the resulting
# `t_ha` and `tonnes` rows' `source` label in `.finalise_primary()` (`ha` and
# unreplaced rows keep their base label; whep#1669).
#
# A run of up to `.int_yield_half_window` spiked years is caught (India's is
# five); a longer one moves the median itself. Nor can the guard see a whole
# stretch on the wrong scale, and where the one right value sits inside such a
# stretch it damps that value to the stretch's level: Canada maize 1952 (4.29
# t/ha among 1840-1959 values near 0.004) and New Zealand barley 1869 (1.81
# among 1850-1874 values near 0.15). Those stretches need rescaling at the
# source (whep#1657), after which the guard leaves the values alone.
#
# Only upward spikes are damped. A national yield cannot reach several times
# its decade median and fall back the next year, but it can collapse in a
# failed harvest or a war, so a low value is not evidence of an error on its
# own.
#
# The ratio is a derived threshold, not a published one ("assumed, unverified"
# as a literature value): k = 5 matches the 99.99th percentile of the same
# ratio over the pin's 1962-2021 rows (4.9968 over 523,487 yields on pin
# 20260325T112220Z-b6167). The percentile choice is the real assumption: the
# 99.9th percentile gives 2.55 and would flag 30 pre-1962 rows. Measured on
# pin 20260325T112220Z-b6167, k = 5 replaces 13 pre-1962 yields in 9 series
# and leaves the 3-5x band untouched (5 rows: Finland barley 1942-1943 and
# 1945 at 4.1-6.1 t/ha, Canada tobacco 1921 at 5.25 t/ha, and Germany tobacco
# 1924 at 4.28 t/ha), which look erroneous too and are tracked with the
# source-scale defects in whep#1657.
.int_yield_spike_ratio <- 5
.int_yield_half_window <- 5L
.int_yield_spike_tag <- ":yield_spike_replaced"

.strip_int_yield_spike_tag <- function(source) {
  if (length(source) == 0L) {
    return(source)
  }
  u <- unique(source)
  tag <- .int_yield_spike_tag
  u_chr <- as.character(u)
  hit <- !is.na(u_chr) & endsWith(u_chr, tag)
  if (!any(hit)) {
    return(source)
  }
  u_chr[hit] <- substr(u_chr[hit], 1L, nchar(u_chr[hit]) - nchar(tag))
  idx <- if (is.character(source)) {
    data.table::chmatch(source, u)
  } else {
    match(source, u)
  }
  u_chr[idx]
}

# Damp the spikes among `rows` of `dt`, judging each against every row of its
# series in `dt`: the window reaches past the rows the caller keeps.
.damp_int_yield_spikes <- function(dt, rows = seq_len(nrow(dt))) {
  dt <- data.table::copy(data.table::as.data.table(dt))
  data.table::set(
    dt,
    j = "yield_spike_replaced",
    value = rep(FALSE, nrow(dt))
  )
  if (nrow(dt) == 0L || length(rows) == 0L) {
    return(dt)
  }
  window_median <- .int_yield_window_median(dt, rows)
  spike <- !is.na(window_median) &
    dt$yield[rows] > .int_yield_spike_ratio * window_median
  if (any(spike)) {
    n_spikes <- sum(spike)
    ratio <- .int_yield_spike_ratio
    width <- 2L * .int_yield_half_window + 1L
    cli::cli_alert_warning(
      "Replaced {n_spikes} international yield{?s} by the {width}-year
       median of {cli::qty(n_spikes)}{?its/their} own series: each was more
       than {ratio}x that median (whep#1652)."
    )
    hit <- rows[spike]
    data.table::set(dt, hit, "yield", window_median[spike])
    data.table::set(dt, hit, "yield_spike_replaced", TRUE)
  }
  dt
}

.aggregate_int_yields <- function(iy_dt) {
  if (nrow(iy_dt) == 0L) {
    out <- iy_dt[,
      c("year", "polity_code", "item_prod_code", "yield"),
      with = FALSE
    ]
    data.table::set(out, j = "yield_spike_replaced", value = logical(0L))
    return(out)
  }
  has_spike <- "yield_spike_replaced" %in% names(iy_dt)
  sp_rows <- if (has_spike) iy_dt[["yield_spike_replaced"]] %in% TRUE else NULL
  out <- iy_dt[,
    .(yield = mean(yield, na.rm = TRUE)),
    by = c("year", "polity_code", "item_prod_code")
  ]
  data.table::set(
    out,
    j = "yield_spike_replaced",
    value = rep(FALSE, nrow(out))
  )
  if (has_spike && any(sp_rows)) {
    sp_keys <- unique(iy_dt[
      sp_rows,
      c("year", "polity_code", "item_prod_code"),
      with = FALSE
    ])
    data.table::set(sp_keys, j = ".sp_hit", value = TRUE)
    out <- merge(
      out,
      sp_keys,
      by = c("year", "polity_code", "item_prod_code"),
      all.x = TRUE,
      sort = FALSE
    )
    data.table::set(
      out,
      j = "yield_spike_replaced",
      value = out[[".sp_hit"]] %in% TRUE
    )
    data.table::set(out, j = ".sp_hit", value = NULL)
  }
  out
}

.used_int_yield_spike <- function(wide, backcast_method) {
  n <- nrow(wide)
  if (n == 0L || !("yield_spike_replaced" %in% names(wide))) {
    return(rep(FALSE, n))
  }
  flagged <- wide[["yield_spike_replaced"]] %in% TRUE
  if (!any(flagged)) {
    return(rep(FALSE, n))
  }
  filled <- flagged &
    wide[["year"]] < 1961L &
    !(wide[[".preserve_historical_tonnes"]] %in% TRUE) &
    !is.na(wide[["ha"]]) &
    wide[["ha"]] > 0 &
    !is.na(wide[["t_ha"]])
  if (!any(filled)) {
    return(filled)
  }
  if (identical(backcast_method, "ssm_proxy")) {
    # Check anchoring only for the handful of series that actually have a
    # flagged spike row instead of pasting keys across the full table.
    fill_i <- which(filled)
    cand_pol <- unique(wide[["polity_code"]][fill_i])
    cand_ipc <- unique(wide[["item_prod_code"]][fill_i])
    anc_i <- which(
      wide[["year"]] >= 1961L &
        is.finite(wide[["yield"]]) &
        wide[["yield"]] > 0 &
        wide[["polity_code"]] %in% cand_pol &
        wide[["item_prod_code"]] %in% cand_ipc
    )
    if (length(anc_i) == 0L) {
      return(logical(n))
    }
    anc_keys <- unique(paste(
      wide[["polity_code"]][anc_i],
      wide[["item_prod_code"]][anc_i],
      sep = "\r"
    ))
    fill_keys <- paste(
      wide[["polity_code"]][fill_i],
      wide[["item_prod_code"]][fill_i],
      sep = "\r"
    )
    out <- logical(n)
    out[fill_i] <- fill_keys %in% anc_keys
    return(out)
  }
  if ("source_t_ha" %in% names(wide)) {
    return(filled & !(wide[["source_t_ha"]] %in% "Linear interpolation"))
  }
  filled
}

.stamp_yield_spike_source <- function(long) {
  if (!("yield_spike_replaced" %in% names(long))) {
    return(long)
  }
  idx <- which(
    (long[["yield_spike_replaced"]] %in% TRUE) &
      (as.character(long[["unit"]]) %in% c("t_ha", "tonnes"))
  )
  if (length(idx) == 0L) {
    return(long)
  }
  src <- as.character(long[["source"]])
  base <- dplyr::coalesce(src[idx], "LUH2_cropland")
  already <- stringr::str_ends(base, stringr::fixed(.int_yield_spike_tag))
  if (any(!already)) {
    src[idx[!already]] <- paste0(base[!already], .int_yield_spike_tag)
    data.table::set(long, j = "source", value = src)
  }
  long
}

# Exact Batcher odd-even merge comparator list (top-level, no nested helpers).
.oem_merge_pairs <- function(lo, len, r) {
  step <- r * 2L
  if (step < len) {
    i_seq <- seq.int(lo + r, lo + len - r - 1L, by = step)
    tail_pairs <- lapply(i_seq, function(i) c(i, i + r))
    c(
      .oem_merge_pairs(lo, len, step),
      .oem_merge_pairs(lo + r, len, step),
      tail_pairs
    )
  } else {
    list(c(lo, lo + r))
  }
}

.oem_sort_pairs_rec <- function(lo, len) {
  if (len <= 1L) {
    return(list())
  }
  m <- len %/% 2L
  c(
    .oem_sort_pairs_rec(lo, m),
    .oem_sort_pairs_rec(lo + m, m),
    .oem_merge_pairs(lo, len, 1L)
  )
}

.oem_sort_pairs <- local({
  cache <- list()

  function(n) {
    key <- as.character(n)
    if (!is.null(cache[[key]])) {
      return(cache[[key]])
    }
    p2 <- 1L
    while (p2 < n) {
      p2 <- p2 * 2L
    }
    pairs <- .oem_sort_pairs_rec(1L, p2)
    keep <- vapply(pairs, function(p) p[1L] <= n && p[2L] <= n, logical(1L))
    res <- pairs[keep]
    cache[[key]] <<- res
    res
  }
})

# The median yield of each of `rows`' own (area, item) series over the years
# within `.int_yield_half_window` of it, in the order of `rows`.
.int_yield_window_median <- function(dt, rows = seq_len(nrow(dt))) {
  dt <- .prod_ensure_polity(
    if (data.table::is.data.table(dt)) dt else data.table::setDT(as.list(dt)),
    .copy = FALSE
  )
  nr <- length(rows)
  if (nr == 0L || nrow(dt) == 0L) {
    return(rep(NA_real_, nr))
  }
  offsets <- seq(-.int_yield_half_window, .int_yield_half_window)
  each <- length(offsets)

  yr_all <- as.double(dt[["year"]])
  y_all <- as.double(dt[["yield"]])
  can_fast <- all(!is.na(yr_all)) &&
    all(is.finite(yr_all)) &&
    all(yr_all == floor(yr_all)) &&
    all(is.finite(y_all[!is.na(y_all)]))

  if (can_fast) {
    gid <- .bc_group_id(dt, c("polity_code", "item_prod_code"))
    y_min <- min(yr_all)
    y_max <- max(yr_all)
    span <- (y_max - y_min) + 2 * .int_yield_half_window + 3
    if (max(gid) * span < 4.5e15) {
      pk <- as.double(gid) * span + (yr_all - y_min)
      if (anyDuplicated(pk) == 0L) {
        base_pk <- pk[rows]
        cols <- vector("list", each)
        cnt <- integer(nr)
        has_na <- logical(nr)
        for (k in seq_len(each)) {
          idx <- match(base_pk + offsets[[k]], pk)
          v <- y_all[idx]
          found <- !is.na(idx)
          has_na <- has_na | (found & is.na(v))
          ok_v <- found & !is.na(v)
          cnt <- cnt + as.integer(ok_v)
          v[!ok_v] <- Inf
          cols[[k]] <- v
        }
        for (p in .oem_sort_pairs(each)) {
          i <- p[1L]
          j <- p[2L]
          a <- pmin(cols[[i]], cols[[j]])
          b <- pmax(cols[[i]], cols[[j]])
          cols[[i]] <- a
          cols[[j]] <- b
        }
        out <- rep(NA_real_, nr)
        has_any <- cnt > 0L & !has_na
        if (any(has_any)) {
          mat <- do.call(cbind, cols)
          hi_rows <- which(has_any)
          c_hi <- cnt[hi_rows]
          lo_c <- (c_hi + 1L) %/% 2L
          hi_c <- (c_hi + 2L) %/% 2L
          v_lo <- mat[cbind(hi_rows, lo_c)]
          v_hi <- mat[cbind(hi_rows, hi_c)]
          out[hi_rows] <- ifelse(lo_c == hi_c, v_lo, (v_lo + v_hi) / 2)
        }
        return(out)
      }
    }
  }

  windows <- data.table::data.table(
    .row = rep(seq_along(rows), each = each),
    polity_code = rep(dt[["polity_code"]][rows], each = each),
    item_prod_code = rep(dt[["item_prod_code"]][rows], each = each),
    year = rep(dt[["year"]][rows], each = each) + offsets
  )
  series <- dt[,
    c("polity_code", "item_prod_code", "year", "yield"),
    with = FALSE
  ]
  neighbours <- merge(
    windows,
    series,
    by = c("polity_code", "item_prod_code", "year"),
    sort = FALSE
  )
  medians <- neighbours[,
    list(.median = stats::median(yield)),
    by = ".row"
  ]
  out <- rep(NA_real_, nr)
  out[medians$.row] <- medians$.median
  out
}

# -- Flax fibre basis (whep#1351) ---------------------------------------------

# FAOSTAT's current QCL books flax fibre as 771 "Flax, raw or retted". For most
# country-years that is the former 773 "Flax fibre and tow" series under a new
# code: 1,052 of the 1,177 country-years both pins report agree within 1%. The
# spans below do not. There 771 is 3.4-7.8x the 773 fibre tonnes FAOSTAT
# itself published for the same country-year: a straw basis, not fibre (France
# 2010: 372,100 t of 771 on 55,164 ha, 6.7 t/ha, against 66,970 t of 773).
#
# Inside a span, the fibre figure is FAO's own 773 tonnage wherever the old pin
# has one (to 2013). Past it, the 771 straw is scaled by the country's median
# 773/771 ratio over the span's overlap -- France 0.180, with 2009-2013 at
# 0.180 to within 0.2%, so FAO's own late-overlap 773 is 771 x 0.18. That
# ratio is FAO's, not a literature extraction rate; the industry figure it can
# be checked against (Alliance for European Flax-Linen & Hemp, 2024 harvest:
# 6.6 t straw and 1.3 t long fibre per ha, 0.197) agrees. The decision is
# recorded on whep#1351.
#
# Romania is straw-basis in 1991-1995 and 2004-2005 and on fibre in between;
# the span is 1991-2011 as decided on the issue, which is harmless where the two
# agree. From 2012 Romania's 771 matches 773 again, so its span is closed.
.flax_straw_spans <- function() {
  tibble::tribble(
    ~area_code, ~year_from, ~year_to,
    68,         1991,       Inf,
    183,        1991,       2011
  )
}

.flax_to_fibre_basis <- function(dt) {
  in_span <- .flax_straw_rows(dt)
  if (!any(in_span)) {
    return(dt)
  }
  straw <- dt[in_span, .(area_code, year, value)]
  fibre_old <- .read_flax_fibre_old()
  fibre <- .flax_fibre_values(straw, fibre_old)
  old_val <- dt$value[in_span]
  changed <- !is.na(fibre) & (is.na(old_val) | fibre != old_val)
  cli::cli_inform(
    "Putting {sum(changed)} straw-basis flax 771 row{?s} on a fibre basis
     (whep#1351)."
  )
  dt[in_span, value := fibre]
  if ("fao_flag" %in% names(dt)) {
    # The fibre figure is not what FAOSTAT publishes under 771 (whep#1044).
    dt[which(in_span)[changed], fao_flag := NA_character_]
  }
  whep_carry_access(dt, fibre_old)
}

.flax_straw_rows <- function(dt) {
  spans <- .flax_straw_spans()
  span <- match(dt$area_code, spans$area_code)
  ok <- !is.na(dt$item_prod_code) &
    dt$item_prod_code == 771 &
    !is.na(dt$element) &
    dt$element == "Production" &
    !is.na(span) &
    !is.na(dt$year)
  out <- logical(length(ok))
  if (any(ok)) {
    idx <- which(ok)
    yr <- dt$year[idx]
    sp <- span[idx]
    out[idx] <- yr >= spans$year_from[sp] & yr <= spans$year_to[sp]
  }
  out
}

# The fibre tonnes for each straw row, in `straw`'s row order: FAO's own 773
# figure where the old pin has it, otherwise the straw scaled by the country's
# overlap ratio. A row with neither aborts -- passing it through would book
# stems as fibre, which is the defect itself.
.flax_fibre_values <- function(straw, fibre_old) {
  fibre_old <- data.table::as.data.table(fibre_old)
  out <- merge(
    data.table::copy(straw)[, row_id := .I],
    fibre_old,
    by = c("area_code", "year"),
    all.x = TRUE,
    sort = FALSE
  )
  # Each country's own overlap ratio: a reduction over the year axis by design.
  out[,
    fibre_ratio := .flax_overlap_ratio(fibre_t, value),
    by = "area_code"
  ]
  out[,
    fibre_t := data.table::fifelse(
      is.na(fibre_t),
      value * fibre_ratio,
      fibre_t
    )
  ]
  .abort_flax_without_ratio(out)
  out[order(row_id), fibre_t]
}

# Median fibre/straw over the years both are reported and positive. A year
# with no 773 figure is not part of the overlap.
.flax_overlap_ratio <- function(fibre, straw) {
  overlap <- which(straw > 0 & fibre > 0)
  stats::median(fibre[overlap] / straw[overlap])
}

.abort_flax_without_ratio <- function(out) {
  codes <- as.character(unique(out[is.na(fibre_t), area_code]))
  if (length(codes) == 0L) {
    return(invisible(out))
  }
  cli::cli_abort(
    c(
      "Flax 771 straw tonnes have no fibre ratio to convert them with.",
      "x" = "Area code{?s} {.val {codes}} report{?s/}
             no {.field 773} fibre in {.field faostat-production-old} for the
             straw-basis years.",
      "i" = "See {.fn .flax_straw_spans} and whep#1351."
    ),
    class = "whep_absent_input"
  )
}

# FAO's former 773 "Flax fibre and tow" production, tonnes, for the countries
# whose 771 is on a straw basis. Read over the whole pin: the overlap ratio is
# needed for years outside a scoped build's window.
.read_flax_fibre_old <- function() {
  spans <- .flax_straw_spans()
  dt <- .with_read_pushdown(
    .read_input("faostat-production-old"),
    col_select = c("AreaCode", "Year", "Value", "ItemCode", "ElementCode"),
    row_filter = list(
      list(ItemCode = 773L),
      list(ElementCode = 5510L),
      list(AreaCode = as.integer(spans$area_code))
    )
  )
  dt[
    ItemCode == 773 & ElementCode == 5510 & AreaCode %in% spans$area_code,
    .(area_code = AreaCode, year = Year, fibre_t = Value)
  ]
}

# -- Fodder --------------------------------------------------------------------

# Fodder rows are not read per year. `.fill_fodder_gaps()` takes the union of
# (area, item) groups over every year and then interpolates along the year axis,
# so a window narrower than the fodder sources both starts from a smaller group
# universe and has no anchors to interpolate from -- which silently drops every
# forage item (#623). Run the whole chain over the full span and trim at the end.
.build_fodder <- function(
  fao_crop_liv,
  years = NULL,
  fodder_split = "fao_mix",
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  cli::cli_progress_step("Building fodder dataset")
  items_prod <- whep::items_prod_full
  items <- whep::items_full
  crops_eu <- whep::crops_eurostat
  biomass <- whep::biomass_coefs

  # Old FAO fodder data
  i_fodder <- .read_fodder_old(years = NULL)

  # EU AgriDB fodder
  fodder_euadb <- .read_fodder_euadb(years = NULL)

  # DM yields for imputing fodder areas
  dm_yield <- .compute_dm_yield(
    .fodder_crop_liv(fao_crop_liv, i_fodder),
    items_prod,
    biomass
  )

  # Build complete fodder dataset
  .combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass,
    fodder_split = fodder_split,
    gapfill_method = gapfill_method
  ) |>
    .filter_years(years)
}

# `dm_yield` supplies the `yield_dm` that turns fodder tonnage into area, so the
# interpolation in `.fill_fodder_gaps()` needs it at every year the fodder
# sources cover, not only the requested ones. Reuse the caller's table whenever
# it already spans them -- a full-range build always does, so that path pays
# nothing extra and its output is unchanged.
.fodder_crop_liv <- function(fao_crop_liv, i_fodder) {
  fod_yrs <- i_fodder$year[!is.na(i_fodder$year)]
  if (length(fod_yrs) == 0L) {
    return(fao_crop_liv)
  }
  have_yrs <- fao_crop_liv$year[!is.na(fao_crop_liv$year)]
  if (length(have_yrs) == 0L) {
    return(.read_fao_crop_liv(years = NULL))
  }
  if (min(have_yrs) <= min(fod_yrs) && max(have_yrs) >= max(fod_yrs)) {
    return(fao_crop_liv)
  }
  .read_fao_crop_liv(years = NULL)
}

.read_fodder_old <- function(years = NULL) {
  items_prod <- data.table::as.data.table(whep::items_prod_full)
  items <- data.table::as.data.table(whep::items_full)
  fodder_cbs <- unique(items[Cat_1 == "Fodder_green", item_cbs])
  raw_codes <- unique(items_prod[item_cbs %in% fodder_cbs, item_prod_code])
  int_codes <- suppressWarnings(as.integer(raw_codes))
  can_push <- length(raw_codes) > 0L &&
    !anyNA(int_codes) &&
    all(as.character(int_codes) == as.character(raw_codes))
  fodder_filter <- if (can_push) {
    list(list(ItemCode = int_codes))
  } else {
    NULL
  }

  dt <- .with_read_pushdown(
    .read_input("faostat-production-old", years = years, year_col = "Year"),
    col_select = c("AreaCode", "ItemCode", "ItemName", "Year", "Value"),
    row_filter = fodder_filter
  )
  acc <- whep_carry_access(tibble::tibble(), dt)
  data.table::setnames(
    dt,
    c("AreaCode", "ItemCode", "ItemName", "Year", "Value"),
    c("area_code", "item_prod_code", "item_prod", "year", "value")
  )
  dt[, `:=`(
    element = "production",
    unit = "t",
    item_prod_code = as.character(item_prod_code)
  )]
  dt <- .aggregate_to_polities(
    dt,
    item_prod_code,
    item_prod,
    source_label = "faostat-production-old"
  )
  dt <- .prod_ensure_polity(dt, .copy = FALSE)
  dt <- merge(
    dt,
    items_prod[, .(item_prod_code, item_cbs)],
    by = "item_prod_code",
    all.x = TRUE,
    sort = FALSE
  )
  dt <- merge(
    dt,
    unique(items[, .(item_cbs, Cat_1)]),
    by = "item_cbs",
    all.x = TRUE,
    sort = FALSE
  )
  whep_carry_access(dt[Cat_1 == "Fodder_green"], acc)
}

# Bridge EU AgriDB region codes (`adb_region`) to WHEP `area_code` and `area`
# via `whep::polity_regions` (`adb_region` + `iso3c`) and
# `.current_area_lookup(include_unmapped = FALSE)`.
.adb_region_area_lookup <- function() {
  pr <- whep::polity_regions
  adb <- pr[!is.na(pr$adb_region) & !is.na(pr$iso3c), , drop = FALSE]
  adb <- unique(tibble::tibble(
    adb_region = as.character(adb$adb_region),
    iso3c = as.character(adb$iso3c)
  ))

  iso_bridge <- .iso3_year_area_bridge(
    years = NULL,
    code_col = "polity_area_code",
    include_unmapped = FALSE
  )
  area_codes <- iso_bridge$area_code[match(adb$iso3c, iso_bridge$iso3c)]
  names_lut <- tibble::as_tibble(.current_area_lookup(include_unmapped = FALSE))
  area_names <- as.character(
    names_lut$area_name[match(area_codes, as.integer(names_lut$area_code))]
  )
  tibble::tibble(
    adb_region = adb$adb_region,
    area = area_names,
    area_code = as.integer(area_codes)
  )
}

.read_fodder_euadb <- function(years = NULL) {
  crops_eu <- whep::crops_eurostat
  adb_lookup <- .adb_region_area_lookup()

  .read_input("eu-agridb-fodder", years = years, year_col = "Year") |>
    dplyr::rename(year = Year) |>
    dplyr::left_join(crops_eu, by = "Crop") |>
    dplyr::rename(adb_region = Region) |>
    dplyr::left_join(adb_lookup, by = "adb_region") |>
    .prod_ensure_polity() |>
    .drop_superseded_adb_aggs(adb_lookup = adb_lookup) |>
    .warn_unmapped_adb_regions(adb_lookup = adb_lookup) |>
    dplyr::select(
      year,
      polity_code,
      area,
      area_code,
      Name_Eurostat,
      Label,
      Unit,
      value = Value
    )
}

# Aggregate -> member EU AgriDB region pairs derived from
# `.predecessor_successor_areas()` (e.g. BE_LU -> BE + LU after 1999;
# CZ_SK -> CZ + SK after 1992).
.adb_aggregate_members <- function(adb_lookup = .adb_region_area_lookup()) {
  empty <- tibble::tibble(
    adb_region = character(0),
    member_region = character(0),
    pred_last = integer(0)
  )
  splits <- .predecessor_successor_areas()
  if (nrow(splits) == 0L || nrow(adb_lookup) == 0L) {
    return(empty)
  }
  ac_to_adb <- stats::setNames(
    as.character(adb_lookup[["adb_region"]]),
    as.character(adb_lookup[["area_code"]])
  )
  agg <- unname(ac_to_adb[as.character(splits[["pred_area"]])])
  mem <- unname(ac_to_adb[as.character(splits[["succ_area"]])])
  keep <- !is.na(agg) & !is.na(mem) & agg != mem
  if (!any(keep)) {
    return(empty)
  }
  tibble::tibble(
    adb_region = agg[keep],
    member_region = mem[keep],
    pred_last = as.integer(splits[["pred_last"]][keep])
  ) |>
    dplyr::distinct()
}

# Drop aggregate EU AgriDB rows (e.g. BE_LU in 2000-2019, CZ_SK in 1993-2019)
# in years after the aggregate polity ended when all member states already
# report in the table, avoiding both double-counting and spurious unmapped
# warnings (#1830).
.drop_superseded_adb_aggs <- function(
  euadb,
  adb_lookup = .adb_region_area_lookup()
) {
  if (nrow(euadb) == 0L || !all(c("adb_region", "year") %in% names(euadb))) {
    return(euadb)
  }
  agg_map <- .adb_aggregate_members(adb_lookup)
  if (nrow(agg_map) == 0L) {
    return(euadb)
  }
  reg_vec <- as.character(euadb[["adb_region"]])
  present_aggs <- intersect(
    unique(reg_vec),
    unique(agg_map[["adb_region"]])
  )
  if (length(present_aggs) == 0L) {
    return(euadb)
  }
  yr_vec <- as.integer(euadb[["year"]])
  superseded <- purrr::map(present_aggs, function(agg) {
    sub <- agg_map[agg_map[["adb_region"]] == agg, , drop = FALSE]
    members <- unique(sub[["member_region"]])
    cutoff <- max(sub[["pred_last"]])
    member_yrs <- Reduce(
      intersect,
      lapply(members, function(m) unique(yr_vec[reg_vec == m & !is.na(yr_vec)]))
    )
    covered <- member_yrs[member_yrs > cutoff]
    if (length(covered) == 0L) {
      return(character(0))
    }
    paste(agg, covered, sep = "\r")
  }) |>
    unlist(use.names = FALSE)
  if (length(superseded) == 0L) {
    return(euadb)
  }
  row_key <- paste(reg_vec, yr_vec, sep = "\r")
  euadb[!(row_key %in% superseded), , drop = FALSE]
}

.format_adb_region_years <- function(df) {
  regions <- sort(unique(as.character(df[["adb_region"]])))
  has_year <- "year" %in% names(df)
  vapply(
    regions,
    function(reg) {
      if (!has_year) {
        return(reg)
      }
      yrs <- sort(unique(as.integer(
        df[["year"]][as.character(df[["adb_region"]]) == reg]
      )))
      yrs <- yrs[!is.na(yrs)]
      if (length(yrs) == 0L) {
        return(reg)
      }
      if (length(yrs) == 1L) {
        return(paste0(reg, " (", yrs, ")"))
      }
      if (all(diff(yrs) == 1L)) {
        return(paste0(reg, " (", yrs[[1L]], "-", yrs[[length(yrs)]], ")"))
      }
      paste0(reg, " (", paste(yrs, collapse = ", "), ")")
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# EU AgriDB rows that resolve to no WHEP area are dropped without trace by
# `.fill_fodder_gaps()`'s `dt[!is.na(polity_code)]`, and the affected country
# then gets its fodder estimated from dry-matter yields while its peers use the
# source -- with nothing in the output saying so. That is how Austria and the
# United Kingdom lost 2030 rows, 8.8% of the input (#585). Name the gap, and
# distinguish genuinely unmapped keys from mapped keys whose polity does not
# cover those years (#1830).
.warn_unmapped_adb_regions <- function(euadb, adb_lookup = NULL) {
  key_col <- if ("polity_code" %in% names(euadb)) "polity_code" else "area_code"
  unresolved <- euadb[is.na(euadb[[key_col]]), , drop = FALSE]
  if (nrow(unresolved) == 0L) {
    return(euadb)
  }
  known_regions <- if (!is.null(adb_lookup)) {
    unique(stats::na.omit(as.character(adb_lookup[["adb_region"]])))
  } else {
    unique(stats::na.omit(as.character(whep::polity_regions[["adb_region"]])))
  }
  is_known <- as.character(unresolved[["adb_region"]]) %in% known_regions
  unmapped <- unresolved[!is_known, , drop = FALSE]
  out_of_span <- unresolved[is_known, , drop = FALSE]

  if (nrow(unmapped) > 0L) {
    regions <- sort(unique(as.character(unmapped[["adb_region"]])))
    dropped <- nrow(unmapped)
    cli::cli_warn(
      c(
        "!" = "{length(regions)} EU AgriDB region{?s} resolve{?s/} to no WHEP
          area, so {dropped} fodder row{?s} will be dropped.",
        "*" = "Unmapped {.field adb_region}: {.val {regions}}.",
        "i" = "Add the key in {.code whep::polity_regions} via
          {.file data-raw/table_mappings.R}."
      ),
      class = "whep_warn_unmapped_adb_region"
    )
  }

  if (nrow(out_of_span) > 0L) {
    labels <- .format_adb_region_years(out_of_span)
    dropped <- nrow(out_of_span)
    cli::cli_warn(
      c(
        "!" = "{length(labels)} mapped EU AgriDB region{?s} ha{?s/ve} no
          active WHEP polity in those years, so {dropped} fodder row{?s} will
          be dropped.",
        "*" = "Out-of-span {.field adb_region}: {.val {labels}}.",
        "i" = "The key already exists in {.code whep::polity_regions}, but its
          mapped polity does not cover those years."
      ),
      class = "whep_warn_out_of_span_adb_region"
    )
  }

  euadb
}

.compute_dm_yield <- function(fao_crop_liv, items_prod, biomass) {
  ip_dt <- data.table::setDT(as.list(items_prod))[,
    c("item_prod_code", "Name_biomass"),
    with = FALSE
  ]
  bio_dt <- data.table::setDT(as.list(biomass))[,
    c("Name_biomass", "Product_kgDM_kgFM"),
    with = FALSE
  ]
  if (anyDuplicated(bio_dt[["Name_biomass"]]) == 0L) {
    dm_val <- bio_dt[["Product_kgDM_kgFM"]][data.table::chmatch(
      as.character(ip_dt[["Name_biomass"]]),
      as.character(bio_dt[["Name_biomass"]])
    )]
    crops_dm <- data.table::data.table(
      item_prod_code = ip_dt[["item_prod_code"]],
      Product_kgDM_kgFM = dm_val
    )[!is.na(Product_kgDM_kgFM)]
  } else {
    crops_dm <- merge(
      ip_dt,
      bio_dt,
      by = "Name_biomass",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )[
      !is.na(Product_kgDM_kgFM),
      c("item_prod_code", "Product_kgDM_kgFM"),
      with = FALSE
    ]
  }

  ctx <- .prod_enter_polity(fao_crop_liv, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  u_v <- dt[["unit"]]
  keep_i <- which(u_v %in% c("ha", "t"))
  if (length(keep_i) == 0L) {
    out <- tibble::tibble(
      year = dt[["year"]][0L],
      polity_code = character(0L),
      ha = numeric(0L),
      dm = numeric(0L),
      yield_dm = numeric(0L)
    )
    return(.prod_exit_polity(
      whep_carry_access(out, fao_crop_liv),
      ctx,
      keep_polity = TRUE
    ))
  }

  sub <- data.table::data.table(
    year = dt[["year"]][keep_i],
    polity_code = dt[["polity_code"]][keep_i],
    item_prod_code = dt[["item_prod_code"]][keep_i],
    unit = u_v[keep_i],
    value = as.double(dt[["value"]][keep_i])
  )
  if (anyDuplicated(crops_dm[["item_prod_code"]]) == 0L) {
    ipc <- sub[["item_prod_code"]]
    cdm_ipc <- crops_dm[["item_prod_code"]]
    idx_c <- if (is.character(ipc) && is.character(cdm_ipc)) {
      data.table::chmatch(ipc, cdm_ipc)
    } else {
      match(ipc, cdm_ipc)
    }
    coef_v <- as.double(crops_dm[["Product_kgDM_kgFM"]][idx_c])
  } else {
    sub <- merge(
      sub,
      crops_dm,
      by = "item_prod_code",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
    coef_v <- as.double(sub[["Product_kgDM_kgFM"]])
  }
  val_v <- sub[["value"]]
  is_ha <- sub[["unit"]] == "ha"
  dm_raw <- val_v * coef_v
  gid <- .bc_group_id(sub, c("year", "polity_code"))
  fi <- which(!duplicated(gid))
  s_ha <- rlang::sym(".ha_v")
  s_dm <- rlang::sym(".dm_v")
  sums <- tibble::tibble(
    .gid = gid,
    .ha_v = data.table::fifelse(is_ha & !is.na(val_v), val_v, 0),
    .dm_v = data.table::fifelse(!is_ha & !is.na(dm_raw), dm_raw, 0)
  ) |>
    dplyr::summarise(
      ha = sum(!!s_ha),
      dm = sum(!!s_dm),
      .by = ".gid"
    )
  agg <- tibble::tibble(
    year = sub[["year"]][fi],
    polity_code = sub[["polity_code"]][fi],
    ha = sums[["ha"]],
    dm = sums[["dm"]],
    yield_dm = sums[["dm"]] * 4 / sums[["ha"]]
  )
  out <- whep_carry_access(agg, fao_crop_liv)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

.combine_fodder <- function(
  i_fodder,
  fodder_euadb,
  dm_yield,
  items_prod,
  biomass,
  fodder_split = c("fao_mix", "equal"),
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  fodder_split <- rlang::arg_match(fodder_split)
  gapfill_method <- rlang::arg_match(gapfill_method)
  ip_dt <- data.table::setDT(as.list(items_prod))[,
    c("item_prod_code", "Name_biomass"),
    with = FALSE
  ]
  bio_dt <- data.table::setDT(as.list(biomass))[,
    c("Name_biomass", "Product_kgDM_kgFM"),
    with = FALSE
  ]
  crops_dm <- merge(
    ip_dt,
    bio_dt,
    by = "Name_biomass",
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )[
    !is.na(Product_kgDM_kgFM),
    c("item_prod_code", "Product_kgDM_kgFM"),
    with = FALSE
  ]

  ctx_i <- .prod_enter_polity(i_fodder, drop_legacy = TRUE, .copy = FALSE)
  ctx_e <- .prod_enter_polity(fodder_euadb, drop_legacy = TRUE, .copy = FALSE)
  ctx_d <- .prod_enter_polity(dm_yield, drop_legacy = TRUE, .copy = FALSE)
  i_fod <- ctx_i$dt
  eu_fod <- ctx_e$dt
  dm_y <- ctx_d$dt

  # The area label is a property of `(year, polity_code)`, never a join or
  # grouping key: keying on it split one country's series into one series per
  # historical label, so Egypt got three copies of every fodder item in 1961
  # (#655). Everything below is keyed on `polity_code`; the label is attached
  # once, at the end.
  source_labels <- .fodder_source_labels(i_fod, eu_fod)

  fod_filt <- i_fod[i_fod[["year"]] != 2013]
  v_f <- as.double(fod_filt[["value"]])
  v_f[v_f == 0] <- NA_real_
  data.table::set(fod_filt, j = "value", value = v_f)
  fodder_inherited <- .inherit_predecessor_fodder(fod_filt, dm_y)

  fi_dt <- if (data.table::is.data.table(fodder_inherited)) {
    data.table::setDT(as.list(fodder_inherited))
  } else {
    data.table::setDT(as.list(fodder_inherited))
  }
  pred_mask <- !is.na(fi_dt[["source"]]) &
    fi_dt[["source"]] == "DM_yield_estimate_predecessor_split"
  pred_split_keys <- if (any(pred_mask)) {
    unique(
      fi_dt[
        pred_mask,
        c("year", "polity_code", "item_prod_code"),
        with = FALSE
      ]
    )
  } else {
    fi_dt[0L, c("year", "polity_code", "item_prod_code"), with = FALSE]
  }

  drop_fi <- intersect(c("area", "source"), names(fi_dt))
  if (length(drop_fi) > 0L) {
    data.table::set(fi_dt, j = drop_fi, value = NULL)
  }
  dm_y_sub <- dm_y[, c("year", "polity_code", "yield_dm"), with = FALSE]
  fod_in <- merge(
    fi_dt,
    dm_y_sub,
    by = c("year", "polity_code"),
    sort = FALSE,
    allow.cartesian = TRUE
  )
  fod_in <- merge(
    fod_in,
    crops_dm,
    by = "item_prod_code",
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  data.table::setnames(fod_in, "value", "t")
  t_dm_v <- fod_in[["t"]] * fod_in[["Product_kgDM_kgFM"]]
  data.table::set(fod_in, j = "t_dm", value = t_dm_v)
  data.table::set(fod_in, j = "ha", value = t_dm_v / fod_in[["yield_dm"]])

  fodder_all <- fod_in |>
    .merge_euadb_fodder(eu_fod, items_prod) |>
    .fill_fodder_gaps(
      dm_y,
      items_prod,
      biomass,
      fodder_split,
      gapfill_method = gapfill_method
    )

  fa_dt <- if (data.table::is.data.table(fodder_all)) {
    data.table::setDT(as.list(fodder_all))
  } else {
    data.table::setDT(as.list(fodder_all))
  }
  if (nrow(pred_split_keys) > 0L && nrow(fa_dt) > 0L) {
    hit_sp <- .bc_typed_match(
      fa_dt,
      pred_split_keys,
      c("year", "polity_code", "item_prod_code")
    )
    sp_i <- which(!is.na(hit_sp))
    if (length(sp_i) > 0L) {
      src_v <- as.character(fa_dt[["source"]])
      src_v[sp_i] <- "DM_yield_estimate_predecessor_split"
      data.table::set(fa_dt, j = "source", value = src_v)
    }
  }

  fa_dt <- .attach_fodder_area(fa_dt, source_labels)
  if (!data.table::is.data.table(fa_dt)) {
    fa_dt <- data.table::setDT(as.list(fa_dt))
  }
  id_out_cols <- c(
    "year",
    "polity_code",
    "area",
    "item_prod",
    "item_prod_code",
    "source",
    if (".backcast_sd_log" %in% names(fa_dt)) ".backcast_sd_log"
  )
  n_f <- nrow(fa_dt)
  idx2 <- rep(seq_len(n_f), each = 2L)
  out_dt <- data.table::setDT(lapply(as.list(fa_dt)[id_out_cols], `[`, idx2))
  data.table::set(out_dt, j = "unit", value = rep(c("t", "ha"), times = n_f))
  data.table::set(
    out_dt,
    j = "value",
    value = as.double(rbind(fa_dt[["t_2"]], fa_dt[["ha"]]))
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(
    tibble::as_tibble(out_dt),
    i_fodder,
    fodder_euadb,
    dm_yield
  )

  ctx_out <- list(
    was_dt = FALSE,
    has_legacy = ctx_i$has_legacy || ctx_e$has_legacy || ctx_d$has_legacy,
    had_polity = ctx_i$had_polity || ctx_e$had_polity || ctx_d$had_polity,
    map = c(ctx_i$map, ctx_e$map, ctx_d$map)
  )
  .prod_exit_polity(out, ctx_out, keep_polity = TRUE)
}

# Predecessor -> successor polity splits derived from
# `.predecessor_successor_areas()`, resolved to `polity_code` once at Boundary 1.
.fodder_polity_splits <- function() {
  splits <- .predecessor_successor_areas()
  n_sp <- nrow(splits)
  if (n_sp == 0L) {
    return(tibble::tibble(
      pred_polity = character(0),
      pred_last = integer(0),
      succ_polity = character(0)
    ))
  }
  all_pol <- .prod_resolve_polity_vec(
    c(splits$pred_area, splits$succ_area),
    c(splits$pred_last, splits$succ_first)
  )
  pred_pol <- all_pol[seq_len(n_sp)]
  succ_pol <- all_pol[seq.int(n_sp + 1L, 2L * n_sp)]
  ok <- !is.na(pred_pol) & !is.na(succ_pol)
  tibble::tibble(
    pred_polity = pred_pol[ok],
    pred_last = as.integer(splits$pred_last[ok]),
    succ_polity = succ_pol[ok]
  ) |>
    dplyr::distinct()
}

# Allocate a retired predecessor's fodder tonnage across its live successors in
# `dm_yield` so country splits (SUD-1956-2011 -> SDN-2011-2025 + SSD-2011-2025;
# ETH-1952-1993 -> ETH-1993-2025 + ERI-1993-2025) conserve 100% of fodder
# tonnage and harvested area (whep#680).
.inherit_predecessor_fodder <- function(i_fodder, dm_yield) {
  ctx_f <- .prod_enter_polity(i_fodder, drop_legacy = TRUE)
  ctx_d <- .prod_enter_polity(dm_yield, drop_legacy = TRUE)
  fodder <- tibble::as_tibble(ctx_f$dt)
  if (!"source" %in% names(fodder)) {
    fodder$source <- NA_character_
  }
  dm <- tibble::as_tibble(ctx_d$dt)
  if (nrow(fodder) == 0L || nrow(dm) == 0L) {
    return(.prod_exit_polity(fodder, ctx_f, keep_polity = ctx_f$had_polity))
  }
  splits <- .fodder_polity_splits()
  if (nrow(splits) == 0L) {
    return(.prod_exit_polity(fodder, ctx_f, keep_polity = ctx_f$had_polity))
  }
  preds <- intersect(
    unique(as.character(fodder$polity_code)),
    unique(splits$pred_polity)
  )
  if (length(preds) == 0L) {
    return(.prod_exit_polity(fodder, ctx_f, keep_polity = ctx_f$had_polity))
  }
  added <- lapply(preds, function(pred) {
    sub_sp <- splits[splits$pred_polity == pred, , drop = FALSE]
    .fodder_inherit_one_pred(
      fodder,
      dm,
      pred_polity = pred,
      pred_last = sub_sp$pred_last[[1L]],
      succ_polities = unique(sub_sp$succ_polity)
    )
  })
  added <- added[!vapply(added, is.null, logical(1))]
  out <- if (length(added) == 0L) {
    fodder
  } else {
    dplyr::bind_rows(fodder, dplyr::bind_rows(added))
  }
  .prod_exit_polity(out, ctx_f, keep_polity = ctx_f$had_polity)
}

.fodder_inherit_one_pred <- function(
  fodder,
  dm,
  pred_polity,
  pred_last,
  succ_polities
) {
  pred_dm_years <- unique(as.integer(dm$year[
    as.character(dm$polity_code) == pred_polity
  ]))
  dm_succ <- dm[
    as.character(dm$polity_code) %in%
      succ_polities &
      as.integer(dm$year) > pred_last &
      !as.integer(dm$year) %in% pred_dm_years,
    ,
    drop = FALSE
  ]
  if (nrow(dm_succ) == 0L) {
    return(NULL)
  }
  pred_rows <- fodder[
    as.character(fodder$polity_code) == pred_polity & !is.na(fodder$value),
    ,
    drop = FALSE
  ]
  if (nrow(pred_rows) == 0L) {
    return(NULL)
  }
  items <- split(pred_rows, pred_rows$item_prod_code)
  out <- lapply(items, function(item_rows) {
    post <- .fodder_pred_split_rows(fodder, dm_succ, item_rows)
    if (!is.null(post)) {
      return(post)
    }
    .fodder_split_carry_rows(
      fodder,
      dm,
      dm_succ,
      item_rows,
      pred_polity,
      pred_last
    )
  })
  out <- out[!vapply(out, is.null, logical(1))]
  if (length(out) == 0L) {
    return(NULL)
  }
  dplyr::bind_rows(out)
}

.alloc_fodder_weights <- function(live) {
  n <- nrow(live)
  if ("ha" %in% names(live)) {
    ha <- as.numeric(live$ha)
    ok <- is.finite(ha) & ha > 0
    if (any(ok)) {
      ha[!ok] <- 0
      return(ha / sum(ha))
    }
  }
  rep(1 / n, n)
}

.fodder_pred_split_rows <- function(fodder, dm_succ, item_rows) {
  succ_years <- unique(as.integer(dm_succ$year))
  post_rows <- item_rows[
    as.integer(item_rows$year) %in% succ_years,
    ,
    drop = FALSE
  ]
  if (nrow(post_rows) == 0L) {
    return(NULL)
  }
  item_code <- post_rows$item_prod_code[[1L]]
  by_yr <- split(post_rows, as.integer(post_rows$year))
  built <- lapply(by_yr, function(yr_rows) {
    yr <- as.integer(yr_rows$year[[1L]])
    val <- sum(yr_rows$value, na.rm = TRUE)
    live <- dm_succ[as.integer(dm_succ$year) == yr, , drop = FALSE]
    w <- .alloc_fodder_weights(live)
    ydm <- as.numeric(live$yield_dm)
    t_alloc <- if (all(is.finite(ydm) & ydm > 0)) {
      val * (w * ydm) / sum(w * ydm)
    } else {
      val * w
    }
    has_own <- unique(as.character(fodder$polity_code[
      !is.na(fodder$value) &
        fodder$item_prod_code == item_code &
        as.integer(fodder$year) == yr
    ]))
    emit <- !as.character(live$polity_code) %in% has_own
    if (!any(emit)) {
      return(NULL)
    }
    res <- yr_rows[rep(1L, sum(emit)), , drop = FALSE]
    res$year <- yr
    res$polity_code <- as.character(live$polity_code[emit])
    res$value <- t_alloc[emit]
    res$source <- "DM_yield_estimate_predecessor_split"
    if ("area" %in% names(res)) {
      res$area <- NA_character_
    }
    res
  })
  built <- built[!vapply(built, is.null, logical(1))]
  if (length(built) == 0L) {
    return(NULL)
  }
  dplyr::bind_rows(built)
}

.fodder_split_carry_rows <- function(
  fodder,
  dm,
  dm_succ,
  item_rows,
  pred_polity,
  pred_last
) {
  pre_rows <- item_rows[
    as.integer(item_rows$year) <= pred_last,
    ,
    drop = FALSE
  ]
  if (nrow(pre_rows) == 0L) {
    return(NULL)
  }
  y_last <- max(as.integer(pre_rows$year))
  last_rows <- pre_rows[as.integer(pre_rows$year) == y_last, , drop = FALSE]
  val_last <- sum(last_rows$value, na.rm = TRUE)
  item_code <- last_rows$item_prod_code[[1L]]
  y_first <- min(as.integer(dm_succ$year))
  live <- dm_succ[as.integer(dm_succ$year) == y_first, , drop = FALSE]
  has_own <- unique(as.character(fodder$polity_code[
    !is.na(fodder$value) &
      fodder$item_prod_code == item_code &
      as.integer(fodder$year) >= y_first
  ]))
  emit <- !as.character(live$polity_code) %in% has_own
  if (!any(emit)) {
    return(NULL)
  }
  w <- .alloc_fodder_weights(live)
  ydm_live <- as.numeric(live$yield_dm)
  ydm_pred <- as.numeric(dm$yield_dm[
    as.character(dm$polity_code) == pred_polity & as.integer(dm$year) == y_last
  ])
  t_alloc <- if (
    length(ydm_pred) > 0L &&
      is.finite(ydm_pred[[1L]]) &&
      ydm_pred[[1L]] > 0 &&
      all(is.finite(ydm_live) & ydm_live > 0)
  ) {
    val_last * w * (ydm_live / ydm_pred[[1L]])
  } else {
    val_last * w
  }
  res <- last_rows[rep(1L, sum(emit)), , drop = FALSE]
  res$year <- y_first
  res$polity_code <- as.character(live$polity_code[emit])
  res$value <- t_alloc[emit]
  res$source <- "DM_yield_estimate_predecessor_split"
  if ("area" %in% names(res)) {
    res$area <- NA_character_
  }
  res
}

# The label each source gave the territory, one row per `(year, polity_code)` so
# it cannot fan a row out.
.fodder_source_labels <- function(i_fodder, fodder_euadb) {
  d1 <- .prod_ensure_polity(
    if (data.table::is.data.table(i_fodder)) {
      i_fodder
    } else {
      data.table::setDT(as.list(i_fodder))
    },
    .copy = FALSE
  )
  d2 <- .prod_ensure_polity(
    if (data.table::is.data.table(fodder_euadb)) {
      fodder_euadb
    } else {
      data.table::setDT(as.list(fodder_euadb))
    },
    .copy = FALSE
  )
  cols <- c("year", "polity_code", "area")
  sub1 <- d1[, cols, with = FALSE]
  sub2 <- d2[, cols, with = FALSE]
  dt <- data.table::rbindlist(list(sub1, sub2), use.names = TRUE)
  dt <- dt[!is.na(dt[["area"]]) & !is.na(dt[["polity_code"]])]
  dt <- dt[!duplicated(dt, by = c("year", "polity_code"))]
  data.table::setnames(dt, "area", "source_area")
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::as_tibble(dt)
}

# Attach the display area label at the end from `(year, polity_code)` via
# `whep::polity_regions` / `whep::polities`, falling back to source labels.
.attach_fodder_area <- function(fodder, source_labels) {
  was_dt <- data.table::is.data.table(fodder)
  pol_names <- .prod_polity_display_name(fodder[["polity_code"]])
  if (anyNA(pol_names) && nrow(source_labels) > 0L) {
    sl <- data.table::setDT(as.list(source_labels))
    f_dt <- if (was_dt) {
      fodder
    } else {
      data.table::setDT(as.list(fodder))
    }
    hit <- .bc_typed_match(f_dt, sl, c("year", "polity_code"))
    pol_names <- dplyr::coalesce(pol_names, sl[["source_area"]][hit])
  }
  if (was_dt) {
    out <- data.table::setDT(as.list(fodder))
    data.table::set(out, j = "area", value = pol_names)
    return(whep_carry_access(out, fodder))
  }
  out <- tibble::as_tibble(fodder)
  out[["area"]] <- pol_names
  whep_carry_access(out, fodder)
}

.merge_euadb_fodder <- function(
  fodder,
  fodder_euadb,
  items_prod
) {
  ctx_f <- .prod_enter_polity(fodder, drop_legacy = TRUE, .copy = FALSE)
  ctx_e <- .prod_enter_polity(fodder_euadb, drop_legacy = TRUE, .copy = FALSE)
  fod_dt <- ctx_f$dt
  eu_dt <- ctx_e$dt

  ip_sub <- data.table::setDT(as.list(items_prod))[,
    c("item_prod", "item_prod_code", "Name_Eurostat"),
    with = FALSE
  ]
  eu_a_idx <- which(eu_dt[["Unit"]] == "Mha")
  euadb_area <- data.table::data.table(
    year = eu_dt[["year"]][eu_a_idx],
    polity_code = eu_dt[["polity_code"]][eu_a_idx],
    Name_Eurostat = eu_dt[["Name_Eurostat"]][eu_a_idx],
    ha_euadb = eu_dt[["value"]][eu_a_idx] * 1e6
  )
  euadb_area <- merge(
    euadb_area,
    ip_sub,
    by = "Name_Eurostat",
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )

  eu_y_idx <- which(eu_dt[["Label"]] == "Yield")
  euadb_yield <- data.table::data.table(
    year = eu_dt[["year"]][eu_y_idx],
    polity_code = eu_dt[["polity_code"]][eu_y_idx],
    Name_Eurostat = eu_dt[["Name_Eurostat"]][eu_y_idx],
    kgnha_euadb = eu_dt[["value"]][eu_y_idx]
  )

  out_dt <- merge(
    fod_dt,
    euadb_area,
    by = c("year", "polity_code", "item_prod", "item_prod_code"),
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  if (
    anyDuplicated(
      euadb_yield,
      by = c("year", "polity_code", "Name_Eurostat")
    ) ==
      0L
  ) {
    hit_y <- .bc_typed_match(
      out_dt,
      euadb_yield,
      c("year", "polity_code", "Name_Eurostat")
    )
    data.table::set(
      out_dt,
      j = "kgnha_euadb",
      value = euadb_yield[["kgnha_euadb"]][hit_y]
    )
  } else {
    out_dt <- merge(
      out_dt,
      euadb_yield,
      by = c("year", "polity_code", "Name_Eurostat"),
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }

  if (nrow(out_dt) > 0L) {
    ha_v <- as.double(out_dt[["ha"]])
    s_v <- rlang::sym(".v")
    gid_t <- .bc_group_id(out_dt, c("year", "polity_code"))
    tot_s <- tibble::tibble(.gid = gid_t, .v = ha_v) |>
      dplyr::summarise(.s = sum(!!s_v, na.rm = TRUE), .by = ".gid")
    ha_tot_v <- tot_s[[".s"]][gid_t]

    gid_s <- .bc_group_id(out_dt, c("year", "polity_code", "Name_Eurostat"))
    sub_s <- tibble::tibble(.gid = gid_s, .v = ha_v) |>
      dplyr::summarise(.s = sum(!!s_v, na.rm = TRUE), .by = ".gid")
    sum_ha_v <- sub_s[[".s"]][gid_s]
  } else {
    ha_tot_v <- numeric(0L)
    sum_ha_v <- numeric(0L)
  }

  data.table::set(out_dt, j = "ha_tot", value = ha_tot_v)
  data.table::set(out_dt, j = "sum_ha", value = sum_ha_v)
  data.table::set(
    out_dt,
    j = "ha_share",
    value = data.table::fifelse(
      ha_tot_v == 0 | sum_ha_v == 0,
      NA_real_,
      out_dt[["ha"]] / sum_ha_v
    )
  )

  ctx_out <- list(
    was_dt = ctx_f$was_dt,
    has_legacy = ctx_f$has_legacy || ctx_e$has_legacy,
    had_polity = ctx_f$had_polity || ctx_e$had_polity,
    map = c(ctx_f$map, ctx_e$map)
  )
  out_dt <- whep_carry_access(out_dt, fodder, fodder_euadb)
  .prod_exit_polity(
    out_dt,
    ctx_out,
    keep_polity = ctx_out$had_polity,
    .copy = FALSE
  )
}

.fill_fodder_gaps <- function(
  fodder,
  dm_yield,
  items_prod,
  biomass,
  fodder_split = "fao_mix",
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  ctx_f <- .prod_enter_polity(fodder, drop_legacy = TRUE, .copy = FALSE)
  ctx_d <- .prod_enter_polity(dm_yield, drop_legacy = TRUE, .copy = FALSE)
  grp_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "Name_Eurostat"
  )

  dt <- ctx_f$dt
  # EU AgriDB rows that resolve to no WHEP territory
  # (`.warn_unmapped_adb_regions()` names them) have nothing to be keyed on, so
  # they are dropped here.
  if (anyNA(dt[["polity_code"]])) {
    dt <- dt[!is.na(polity_code)]
  }
  data.table::set(dt, j = ".t_ok", value = as.integer(!is.na(dt[["t"]])))
  data.table::set(dt, j = ".tdm_ok", value = as.integer(!is.na(dt[["t_dm"]])))
  data.table::set(dt, j = ".ha_ok", value = as.integer(!is.na(dt[["ha"]])))
  data.table::set(
    dt,
    j = ".heu_ok",
    value = as.integer(!is.na(dt[["ha_euadb"]]))
  )
  j_agg <- call(
    "list",
    t = call("sum", as.name("t"), na.rm = TRUE),
    .t_n = call("sum", as.name(".t_ok")),
    t_dm = call("sum", as.name("t_dm"), na.rm = TRUE),
    .tdm_n = call("sum", as.name(".tdm_ok")),
    ha = call("sum", as.name("ha"), na.rm = TRUE),
    .ha_n = call("sum", as.name(".ha_ok")),
    ha_euadb = call("sum", as.name("ha_euadb"), na.rm = TRUE),
    .heu_n = call("sum", as.name(".heu_ok")),
    ha_share = call("mean", as.name("ha_share"), na.rm = TRUE),
    kgnha_euadb = call("mean", as.name("kgnha_euadb"), na.rm = TRUE)
  )
  dt <- dt[, eval(j_agg), by = c("year", grp_cols)]
  t_v <- dt[["t"]]
  t_v[dt[[".t_n"]] == 0L] <- NA_real_
  data.table::set(dt, j = "t", value = t_v)
  tdm_v <- dt[["t_dm"]]
  tdm_v[dt[[".tdm_n"]] == 0L] <- NA_real_
  data.table::set(dt, j = "t_dm", value = tdm_v)
  ha_v <- dt[["ha"]]
  ha_v[dt[[".ha_n"]] == 0L] <- NA_real_
  data.table::set(dt, j = "ha", value = ha_v)
  heu_v <- dt[["ha_euadb"]]
  heu_v[dt[[".heu_n"]] == 0L] <- NA_real_
  data.table::set(dt, j = "ha_euadb", value = heu_v)
  hs_v <- dt[["ha_share"]]
  hs_v[is.nan(hs_v)] <- NA_real_
  data.table::set(dt, j = "ha_share", value = hs_v)
  kg_v <- dt[["kgnha_euadb"]]
  kg_v[is.nan(kg_v)] <- NA_real_
  data.table::set(dt, j = "kgnha_euadb", value = kg_v)
  data.table::set(
    dt,
    j = c(".t_n", ".tdm_n", ".ha_n", ".heu_n"),
    value = NULL
  )

  # tidyr::complete equivalent: cross join all years x all group combos,
  # trimmed to valid spans for multi-polity reporting areas so polity
  # transitions never fabricate phantom out-of-span rows.
  u_yr <- unique(dt[["year"]])
  u_grp <- unique(dt[, grp_cols, with = FALSE])
  n_y <- length(u_yr)
  n_g <- nrow(u_grp)
  skel <- if (n_y > 0L && n_g > 0L) {
    s <- u_grp[rep.int(seq_len(n_g), n_y)]
    data.table::set(s, j = "year", value = rep(u_yr, each = n_g))
    .prod_trim_polity_skeleton(s)
  } else {
    dt[0L, c("year", grp_cols), with = FALSE]
  }
  dt <- merge(
    skel,
    dt,
    by = c("year", grp_cols),
    all.x = TRUE,
    sort = FALSE
  )

  # Three .fill_linear_dt calls sharing one sort — first call sets key,
  # subsequent calls see key already set and skip setkeyv.
  dt <- .fill_linear_dt(
    dt,
    ha_share,
    time_col = year,
    .by = grp_cols,
    .copy = FALSE
  )
  dt <- .fill_linear_dt(
    dt,
    kgnha_euadb,
    time_col = year,
    .by = grp_cols,
    .copy = FALSE
  )
  dt <- .split_euadb_area(dt, fodder_split)
  data.table::set(
    dt,
    j = "ha",
    value = data.table::fifelse(
      is.na(dt[["ha_euadb"]]),
      dt[["ha"]],
      dt[["ha_euadb"]] * dt[["ha_share"]]
    )
  )
  if (identical(gapfill_method, "legacy")) {
    dt <- .fill_linear_dt(
      dt,
      ha,
      time_col = year,
      .by = grp_cols,
      .copy = FALSE
    )
  } else {
    has_crop_proxy <- identical(gapfill_method, "ssm_proxy") &&
      "ha" %in% names(ctx_d$dt)
    if (has_crop_proxy) {
      crop_ha_dt <- ctx_d$dt[, c("year", "polity_code", "ha"), with = FALSE]
      data.table::setnames(crop_ha_dt, "ha", "..gf_crop_ha")
      dt <- merge(
        dt,
        crop_ha_dt,
        by = c("year", "polity_code"),
        all.x = TRUE,
        sort = FALSE
      )
    }
    dt <- .prod_gapfill_panel_dt(
      dt,
      value_col = "ha",
      by_cols = grp_cols,
      item_col = "item_prod_code",
      gapfill_method = gapfill_method,
      proxy_col = if (has_crop_proxy) "..gf_crop_ha" else NULL
    )
    if ("..gf_crop_ha" %in% names(dt)) {
      data.table::set(dt, j = "..gf_crop_ha", value = NULL)
    }
  }

  keep_cols <- c(
    "year",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "t",
    "t_dm",
    "ha_share",
    "ha",
    "source_ha",
    "kgnha_euadb",
    if (".backcast_sd_log" %in% names(dt)) ".backcast_sd_log"
  )
  dt <- dt[, keep_cols, with = FALSE]

  dm_dt <- ctx_d$dt[, c("year", "polity_code", "yield_dm"), with = FALSE]
  items_dt <- data.table::setDT(as.list(items_prod))[,
    c("item_prod_code", "Name_biomass"),
    with = FALSE
  ]
  data.table::set(
    items_dt,
    j = "item_prod_code",
    value = as.character(items_dt[["item_prod_code"]])
  )
  items_ok <- items_dt[!is.na(items_dt[["item_prod_code"]])]
  bio_dt <- data.table::setDT(as.list(biomass))[,
    c("Name_biomass", "Product_kgDM_kgFM", "Product_kgN_kgDM"),
    with = FALSE
  ]

  if (anyDuplicated(dm_dt, by = c("year", "polity_code")) == 0L) {
    hit_dm <- .bc_typed_match(dt, dm_dt, c("year", "polity_code"))
    data.table::set(dt, j = "yield_dm", value = dm_dt[["yield_dm"]][hit_dm])
  } else {
    dt <- merge(
      dt,
      dm_dt,
      by = c("year", "polity_code"),
      all.x = TRUE,
      sort = FALSE
    )
  }
  if (anyDuplicated(items_ok[["item_prod_code"]]) == 0L) {
    idx_ip <- data.table::chmatch(
      as.character(dt[["item_prod_code"]]),
      items_ok[["item_prod_code"]]
    )
    data.table::set(
      dt,
      j = "Name_biomass",
      value = items_ok[["Name_biomass"]][idx_ip]
    )
  } else {
    dt <- merge(
      dt,
      items_ok,
      by = "item_prod_code",
      all.x = TRUE,
      sort = FALSE
    )
  }
  if (anyDuplicated(bio_dt[["Name_biomass"]]) == 0L) {
    idx_b <- data.table::chmatch(
      as.character(dt[["Name_biomass"]]),
      as.character(bio_dt[["Name_biomass"]])
    )
    data.table::set(
      dt,
      j = "Product_kgDM_kgFM",
      value = bio_dt[["Product_kgDM_kgFM"]][idx_b]
    )
    data.table::set(
      dt,
      j = "Product_kgN_kgDM",
      value = bio_dt[["Product_kgN_kgDM"]][idx_b]
    )
  } else {
    dt <- merge(dt, bio_dt, by = "Name_biomass", all.x = TRUE, sort = FALSE)
  }

  t_eu_v <- dt[["ha"]] *
    dt[["kgnha_euadb"]] /
    (dt[["Product_kgN_kgDM"]] * dt[["Product_kgDM_kgFM"]] * 1000)
  t_dm_v <- dt[["ha"]] * dt[["yield_dm"]] / dt[["Product_kgDM_kgFM"]]
  t_2_v <- data.table::fifelse(!is.na(t_eu_v), t_eu_v, t_dm_v)
  data.table::set(dt, j = "t_euadb", value = t_eu_v)
  data.table::set(dt, j = "t_dmbased", value = t_dm_v)
  data.table::set(dt, j = "t_2", value = t_2_v)
  data.table::set(
    dt,
    j = "source",
    value = .fodder_row_source(dt[["t"]], t_eu_v, dt[["source_ha"]])
  )
  data.table::set(dt, j = "source_ha", value = NULL)

  # A zero share is an item FAOSTAT never reports under that label: it has no
  # area to carry, so it is left out rather than written as a zero row.
  keep_out <- !is.na(dt[["item_prod"]]) &
    !is.na(dt[["t_2"]]) &
    !(dt[["ha_share"]] %in% 0)
  out_dt <- dt[keep_out]
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(out_dt), fodder, dm_yield)
  ctx_out <- list(
    was_dt = FALSE,
    has_legacy = ctx_f$has_legacy || ctx_d$has_legacy,
    had_polity = ctx_f$had_polity || ctx_d$had_polity,
    map = c(ctx_f$map, ctx_d$map)
  )
  .prod_exit_polity(out, ctx_out, keep_polity = ctx_out$had_polity)
}

# EU AgriDB reports one area per Eurostat label, and up to seven FAOSTAT items
# share a label, so the area is divided among them: the item shares of each
# `(year, polity_code, Name_Eurostat)` that reports an area are made to sum to
# one. Interpolated shares need it too -- each item's share is carried along
# the year axis on its own, from whichever year last reported that item, so
# they did not sum to one either (#654).
#
# * `"fao_mix"`: FAOSTAT's own item mix, from the same year or carried from the
#   nearest years that report one. A label FAOSTAT never gives an item area for
#   has no mix to use and is split evenly.
# * `"equal"`: every item sharing the label gets the same share.
.split_euadb_area <- function(dt, fodder_split) {
  eu_idx <- which(!is.na(dt[["ha_euadb"]]))
  if (length(eu_idx) == 0L) {
    return(dt)
  }
  by <- c("year", "polity_code", "Name_Eurostat")
  sub <- data.table::setDT(lapply(
    as.list(dt)[c(by, "ha_share")],
    `[`,
    eu_idx
  ))
  if (identical(fodder_split, "equal")) {
    agg <- sub[, list(.n_g = .N), by = by]
    hit <- .bc_typed_match(sub, agg, by)
    data.table::set(
      dt,
      i = eu_idx,
      j = "ha_share",
      value = 1 / agg[[".n_g"]][hit]
    )
    return(dt)
  }
  gid <- .bc_group_id(sub, by)
  s_sh <- rlang::sym(".sh")
  agg_s <- tibble::tibble(.gid = gid, .sh = as.double(sub[["ha_share"]])) |>
    dplyr::summarise(
      .tot = sum(!!s_sh, na.rm = TRUE),
      .n_g = dplyr::n(),
      .by = ".gid"
    )
  tot_v <- agg_s[[".tot"]][gid]
  ng_v <- agg_s[[".n_g"]][gid]
  sh_v <- sub[["ha_share"]]
  norm_v <- data.table::fifelse(
    tot_v > 0,
    data.table::fcoalesce(sh_v, 0) / tot_v,
    1 / ng_v
  )
  data.table::set(dt, i = eu_idx, j = "ha_share", value = norm_v)
  dt
}

# Provenance of a fodder row's numbers (#1027). An area `fill_linear()` held
# flat past a series' last anchor, or before its first, is a carried value and
# says so: FAOSTAT's fodder tonnage ends in 2012 while EU AgriDB runs to 2019,
# so from 2013 every non-EU fodder area is its 2012 value held flat, and under
# the one label an interpolated area also gets that switch was invisible.
# Carried comes first because the area is what was carried; the tonnage is that
# area times a dry-matter or EU AgriDB yield. EU AgriDB comes before FAOSTAT
# because where it exists it supplies both the hectares and the tonnage (`t_2`);
# keying on the FAOSTAT tonnage relabelled every EU row the year that series
# ended, with no number changing.
.fodder_row_source <- function(t, t_euadb, source_ha) {
  data.table::fcase(
    source_ha == "Last value carried forward"    ,
    "DM_yield_estimate_carried_forward"          ,
    source_ha == "First value carried backwards" ,
    "DM_yield_estimate_carried_backward"         ,
    source_ha == "SSM_peer"                      ,
    "DM_yield_estimate_ssm_peer"                 ,
    source_ha == "SSM_proxy"                     ,
    "DM_yield_estimate_ssm_proxy"                ,
    source_ha == "SSM_local"                     ,
    "DM_yield_estimate_ssm_local"                ,
    !is.na(t_euadb)                              ,
    "EuropeAgriDB"                               ,
    !is.na(t)                                    ,
    "FAOSTAT_prod"                               ,
    default = "DM_yield_estimate"
  )
}

# -- Livestock stocks ----------------------------------------------------------

.build_livestock_stocks <- function(
  fao_combined,
  years = NULL,
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  cli::cli_progress_step("Building livestock stocks")
  animals <- whep::animals_codes
  liv_lu <- whep::liv_lu_coefs

  # Read the stock series over its full span, not the caller's window, for the
  # same reason as `.compute_stock_shares()`: `.combine_livestock()` completes
  # the year axis against the (area, item) combinations the read produced, so a
  # combination absent from the window is absent from the completion too. Those
  # completed rows are what give a livestock-product row its `unit` downstream in
  # `.calculate_raw_yields()`, and without a unit the row is dropped. Measured at
  # 2010, Italy, Kazakhstan and Latvia have no duck stock row of their own that
  # year, so a scoped read never formed the combination at all.
  #
  # This alone did not recover #666's duck-product rows: the rest of the yield
  # chain still ran on the window. Since whep#834 the whole chain reads the full
  # span (see `.yield_chain_years()`), and those rows match the full build.
  #
  # Trimmed back below, so only the read widens: full-range output is unchanged.
  fao_stocks <- .read_livestock_stocks(years = NULL)

  # The completion inside `.combine_livestock()` is what invents the rows the
  # drop removes, so the drop sits right after it (whep#1404, whep#1562).
  fao_liv_raw <- (if (identical(gapfill_method, "legacy")) {
    .combine_livestock(fao_combined, fao_stocks, animals)
  } else {
    .combine_livestock(
      fao_combined,
      fao_stocks,
      animals,
      gapfill_method = gapfill_method
    )
  }) |>
    .drop_unreported_stock_tail()

  out <- .finalise_livestock(fao_liv_raw, animals, liv_lu) |>
    .filter_years(years)
  attr(out, ".fao_stocks") <- fao_stocks
  out
}

.read_livestock_stocks <- function(years = NULL) {
  dt <- .with_read_pushdown(
    .read_input(
      "faostat-emissions-livestock",
      years = years,
      year_col = "Year"
    ),
    col_select = c(
      "Item Code",
      "Item",
      "Area Code",
      "Unit",
      "Element",
      "Year",
      "Value",
      "Source"
    ),
    row_filter = list(
      list(Element = "Stocks"),
      list(Source = "FAO TIER 1")
    )
  )
  acc <- whep_carry_access(tibble::tibble(), dt)
  data.table::setnames(
    dt,
    c("Item Code", "Item", "Area Code", "Unit", "Element", "Year", "Value"),
    c(
      "item_cbs_code",
      "item_cbs",
      "area_code",
      "unit",
      "element",
      "year",
      "value"
    )
  )
  dt <- dt[element == "Stocks"]
  if ("Source" %in% names(dt)) {
    dt <- dt[Source == "FAO TIER 1"]
  }
  out <- .aggregate_to_polities(
    dt,
    item_cbs_code,
    item_cbs,
    source_label = "faostat-emissions-livestock"
  ) |>
    .prod_ensure_polity(.copy = FALSE)
  whep_carry_access(out, acc)
}

.combine_livestock <- function(
  fao_combined,
  fao_stocks,
  animals,
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  ctx_c <- .prod_enter_polity(fao_combined, drop_legacy = TRUE)
  ctx_s <- .prod_enter_polity(fao_stocks, drop_legacy = TRUE)
  fc_dt <- ctx_c$dt[
    element == "Stocks",
    .(
      year,
      polity_code,
      item_prod_code,
      value = data.table::fifelse(unit == "1000 An", value * 1000, value)
    )
  ]
  an_dt <- data.table::setDT(as.list(animals))[, .(
    item_cbs_code,
    item_cbs,
    item_prod_code = as.character(Item_Code),
    Livestock_name
  )]
  dt <- merge(
    fc_dt,
    an_dt,
    by = "item_prod_code",
    sort = FALSE,
    allow.cartesian = TRUE
  )
  st_dt <- ctx_s$dt[, .(
    year,
    polity_code,
    item_cbs_code,
    item_st = item_cbs,
    value_st = as.numeric(value)
  )]
  join_cols <- c("year", "polity_code", "item_cbs_code")
  for (col in join_cols) {
    if (
      is.numeric(dt[[col]]) &&
        is.numeric(st_dt[[col]]) &&
        typeof(dt[[col]]) != typeof(st_dt[[col]])
    ) {
      dt[, (col) := as.numeric(dt[[col]])]
      st_dt[, (col) := as.numeric(st_dt[[col]])]
    }
  }
  dt <- merge(
    dt,
    st_dt,
    by = join_cols,
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  # Carry value_st forward (and back) in time per (polity, item_cbs_code)
  # so years that fall outside the faostat-emissions-livestock pin's
  # coverage (typically the last 1-2 years; FAO emissions data lags
  # QCL) inherit the latest known sub-item stock. Without this,
  # fill_linear() cannot interpolate those years and .split_stock_share()
  # below would treat them the same as an entirely-missing sub-item
  # series (see its own comment for how that case is handled without
  # double-counting).
  dt <- .fill_linear_dt(
    dt,
    value_st,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    .copy = FALSE
  )
  dt <- .split_stock_share(dt)
  dt <- dt[!is.na(polity_code)]
  if ("polity_code" %in% names(dt)) {
    cnt_by <- c("polity_code", "item_cbs", "item_cbs_code")
    dt[, n := as.numeric(.N), by = cnt_by]
  } else {
    dt[, n := as.numeric(.N), by = c("area_code", "item_cbs", "item_cbs_code")]
  }
  nest_cols <- c("polity_code", "item_cbs", "item_cbs_code", "Livestock_name")
  dt <- .dt_complete_years(dt, nest_cols)
  dt <- .fill_linear_dt(
    dt,
    n,
    time_col = year,
    .by = nest_cols,
    .copy = FALSE
  )
  dt[,
    value := data.table::fifelse(
      !is.na(value_comb),
      value_comb,
      data.table::fifelse(n > 40, NA_real_, 0)
    )
  ]
  if (identical(gapfill_method, "legacy")) {
    dt <- .fill_linear_dt(
      dt,
      value,
      time_col = year,
      .by = nest_cols,
      .copy = FALSE
    )
  } else {
    dt <- .prod_gapfill_panel_dt(
      dt,
      value_col = "value",
      by_cols = nest_cols,
      item_col = "item_cbs_code",
      gapfill_method = gapfill_method
    )
  }
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  ctx_out <- list(
    was_dt = FALSE,
    has_legacy = ctx_c$has_legacy || ctx_s$has_legacy,
    had_polity = ctx_c$had_polity || ctx_s$had_polity,
    map = c(ctx_c$map, ctx_s$map)
  )
  out <- whep_carry_access(tibble::as_tibble(dt), fao_combined, fao_stocks)
  .prod_exit_polity(out, ctx_out, keep_polity = TRUE)
}

# Drop the stock rows of a polity after the last year its reporting series is
# active (whep#1404, whep#1562).
.drop_unreported_stock_tail <- function(df) {
  years <- sort(unique(as.integer(df$year)))
  if (length(years) == 0L) {
    return(df)
  }
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, fallback_retired = TRUE)
  dt <- ctx$dt
  # Over the vocabulary's whole span, not the frame's, so a polity whose last
  # report predates the frame's first year is still recognised as retired.
  windows <- .area_reporting_windows()
  span <- min(c(windows$window_start, years)):max(c(windows$window_end, years))
  reported <- .reported_bucket_years(span) |>
    .prod_ensure_polity(fallback_retired = TRUE)
  pol_by <- "polity_code"
  last_year <- reported[
    !is.na(polity_code),
    .(last_year = max(year)),
    by = pol_by
  ]
  last <- last_year$last_year[match(dt$polity_code, last_year$polity_code)]
  # The stock pin can run past the last year the area vocabulary knows. Nothing
  # is reported then, and that horizon is not a retirement: only a polity whose
  # last report falls before it has a tail.
  horizon <- max(reported$year, -Inf)
  tail <- !is.na(last) & last < horizon & dt$year > last
  # Named only where a herd went: the completion fills the tail of a series
  # reported for 40 years or less with zeros, and dropping those moves nothing.
  named <- tail & !is.na(dt$value) & dt$value != 0
  if (any(named)) {
    .inform_stock_tail(dt[named, ], last[named])
  }
  .prod_exit_polity(dt[!tail, ], ctx, keep_polity = ctx$had_polity)
}

.inform_stock_tail <- function(dropped, last) {
  pols <- tibble::tibble(
    polity_code = as.character(dropped$polity_code),
    last_year = last
  ) |>
    dplyr::distinct()
  disp <- .prod_polity_display_name(pols$polity_code)
  labels <- paste0(
    dplyr::coalesce(disp, pols$polity_code),
    " (after ",
    pols$last_year,
    ")"
  )
  cli::cli_inform(c(
    "i" = "Dropped livestock stocks of {nrow(pols)} area{?s} after the \\
      last year FAOSTAT reports them: {labels}.",
    " " = "No later observation anchors a fill (whep#1562)."
  ))
}

.split_stock_share <- function(data) {
  ctx <- .prod_enter_polity(data, drop_legacy = TRUE)
  dt <- ctx$dt
  if (nrow(dt) == 0L) {
    dt[, value_comb := numeric()]
    return(.prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity))
  }
  by_cols <- c("year", "polity_code", "item_prod_code")
  agg <- dt[,
    .(
      .bp_sv = sum(value_st, na.rm = TRUE),
      .bp_n = .N
    ),
    by = by_cols
  ]
  dt[agg, `:=`(.bp_sv = i..bp_sv, .bp_n = i..bp_n), on = by_cols]
  dt[,
    value_comb := value *
      data.table::fifelse(
        .bp_sv > 0,
        data.table::fcoalesce(as.numeric(value_st), 0) / .bp_sv,
        1 / .bp_n
      )
  ]
  dt[, c(".bp_sv", ".bp_n") := NULL]
  .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity)
}

.finalise_livestock <- function(fao_liv_raw, animals, liv_lu) {
  ctx <- .prod_enter_polity(fao_liv_raw, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  has_sd <- ".backcast_sd_log" %in% names(dt)
  keep_in <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    "item_cbs",
    "value",
    "source_value",
    if (has_sd) ".backcast_sd_log"
  )
  work <- data.table::setDT(as.list(dt)[keep_in])
  an_dt <- data.table::setDT(as.list(animals))[,
    c("item_cbs", "Animal_class"),
    with = FALSE
  ]
  lu_dt <- data.table::setDT(as.list(liv_lu))
  if (anyDuplicated(an_dt[["item_cbs"]]) == 0L) {
    idx_a <- data.table::chmatch(
      as.character(work[["item_cbs"]]),
      as.character(an_dt[["item_cbs"]])
    )
    data.table::set(
      work,
      j = "Animal_class",
      value = an_dt[["Animal_class"]][idx_a]
    )
  } else {
    work <- merge(
      work,
      an_dt,
      by = "item_cbs",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  if (anyDuplicated(lu_dt[["Animal_class"]]) == 0L) {
    idx_l <- data.table::chmatch(
      as.character(work[["Animal_class"]]),
      as.character(lu_dt[["Animal_class"]])
    )
    lu_head_v <- lu_dt[["LU_head"]][idx_l]
  } else {
    work <- merge(
      work,
      lu_dt,
      by = "Animal_class",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
    lu_head_v <- work[["LU_head"]]
  }

  sv <- as.character(work[["source_value"]])
  u_sv <- unique(sv)
  u_na <- is.na(u_sv)
  u_src <- rep("fill_linear", length(u_sv))
  u_src[!u_na & u_sv == "Original"] <- "FAOSTAT_prod"
  ssm_hit <- !u_na & startsWith(u_sv, "SSM_")
  if (any(ssm_hit)) {
    u_src[ssm_hit] <- paste0(u_sv[ssm_hit], "_stock")
  }
  src_v <- u_src[data.table::chmatch(sv, u_sv)]

  n_w <- nrow(work)
  ipc_chr <- as.character(work[["item_cbs_code"]])
  val_h <- work[["value"]]
  val_lu <- val_h * lu_head_v

  out_cols <- list(
    year = c(work[["year"]], work[["year"]]),
    polity_code = c(work[["polity_code"]], work[["polity_code"]]),
    item_prod_code = c(ipc_chr, ipc_chr),
    item_prod = c(work[["item_cbs"]], work[["item_cbs"]]),
    unit = c(rep("LU", n_w), rep("heads", n_w)),
    value = c(val_lu, val_h),
    source = c(src_v, src_v)
  )
  if (has_sd) {
    sd_v <- work[[".backcast_sd_log"]]
    out_cols[[".backcast_sd_log"]] <- c(sd_v, sd_v)
  }
  out_dt <- data.table::setDT(out_cols)
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(out_dt), fao_liv_raw)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

# -- Livestock slaughter -------------------------------------------------------

.build_slaughter_map <- function() {
  ac <- whep::animals_codes
  from_ac <- ac |>
    dplyr::filter(
      !is.na(Item_Code_product),
      Liv_prod_cat %in%
        c(
          "Cattle meat",
          "Chicken meat",
          "Pig meat",
          "Sheep and goat meat",
          "Other animal meat"
        )
    ) |>
    dplyr::select(
      meat_prod_code = Item_Code_product,
      item_cbs_code
    )
  supplement <- tibble::tribble(
    ~meat_prod_code, ~item_cbs_code,
    947, 946,
    1069, 1068,
    1073, 1072,
    1080, 1079,
    1141, 1140,
    1151, 1150,
    1097, 1096,
    1108, 1107,
    1111, 1110,
    1127, 1126,
    1158, 1157,
    1163, 1190
  )
  dplyr::bind_rows(from_ac, supplement) |>
    dplyr::distinct()
}

.read_slaughter_raw <- function(fao_combined, smap) {
  ctx <- .prod_enter_polity(fao_combined, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  sl_idx <- which(dt[["element"]] == "Producing Animals/Slaughtered")
  if (length(sl_idx) == 0L) {
    out <- tibble::tibble(
      year = dt[["year"]][0L],
      area = character(0L),
      polity_code = character(0L),
      item_cbs_code = as.numeric(smap[["item_cbs_code"]])[0L],
      value = numeric(0L)
    )
    return(.prod_exit_polity(
      whep_carry_access(out, fao_combined),
      ctx,
      keep_polity = TRUE
    ))
  }
  sub <- data.table::data.table(
    year = dt[["year"]][sl_idx],
    area = dt[["area"]][sl_idx],
    polity_code = dt[["polity_code"]][sl_idx],
    item_prod_code = as.numeric(dt[["item_prod_code"]][sl_idx]),
    value = data.table::fifelse(
      dt[["unit"]][sl_idx] == "1000 An",
      as.double(dt[["value"]][sl_idx]) * 1000,
      as.double(dt[["value"]][sl_idx])
    )
  )
  smap_dt <- data.table::setDT(list(
    item_prod_code = as.numeric(smap[["meat_prod_code"]]),
    item_cbs_code = smap[["item_cbs_code"]]
  ))
  joined <- merge(
    sub,
    smap_dt,
    by = "item_prod_code",
    sort = FALSE,
    allow.cartesian = TRUE
  )
  agg <- joined[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "area", "polity_code", "item_cbs_code")
  ]
  agg <- agg[agg[["value"]] > 0]
  data.table::setDF(agg)
  attr(agg, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(agg), fao_combined)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

.split_slaughter_by_shares <- function(slaughter_raw, fao_stocks = NULL) {
  ctx <- .prod_enter_polity(slaughter_raw, drop_legacy = TRUE, .copy = FALSE)
  sr_dt <- ctx$dt
  ac <- whep::animals_codes
  ic_tab <- table(ac[["Item_Code"]])
  split_parents <- as.numeric(names(ic_tab)[ic_tab > 1L])
  sc_idx <- which(ac[["Item_Code"]] %in% split_parents)
  split_cbs <- data.table::data.table(
    Item_Code = ac[["Item_Code"]][sc_idx],
    item_cbs_code = ac[["item_cbs_code"]][sc_idx]
  )

  in_split <- sr_dt[["item_cbs_code"]] %in% split_cbs[["item_cbs_code"]]
  no_split <- sr_dt[!in_split]
  if (!any(in_split)) {
    data.table::setDF(no_split)
    attr(no_split, ".internal.selfref") <- NULL
    out <- whep_carry_access(tibble::as_tibble(no_split), slaughter_raw)
    return(.prod_exit_polity(out, ctx, keep_polity = TRUE))
  }
  needs_split <- merge(
    sr_dt[in_split],
    split_cbs,
    by = "item_cbs_code",
    sort = FALSE,
    allow.cartesian = TRUE
  )
  # Stock shares come from the faostat-emissions-livestock pin, which lags
  # QCL slaughter by 1-2 years. Carry the latest known share forward (and
  # interpolate/back-fill) so split species keep their slaughter counts in
  # QCL's most recent years, mirroring the value_st fill in
  # .combine_livestock(). Without this the inner_join drops those years and
  # cattle/swine/chicken slaughtered_heads silently vanish.
  shares <- .compute_stock_shares(fao_stocks = fao_stocks) |>
    .carry_forward_shares(sort(unique(needs_split[["year"]]))) |>
    .prod_ensure_polity(.copy = FALSE)
  sh_dt <- if (data.table::is.data.table(shares)) {
    shares
  } else {
    data.table::setDT(as.list(shares))
  }
  data.table::set(needs_split, j = "item_cbs_code", value = NULL)
  needs_split <- unique(needs_split)
  split_res <- merge(
    needs_split,
    sh_dt,
    by = c("year", "polity_code", "Item_Code"),
    sort = FALSE,
    allow.cartesian = TRUE
  )
  data.table::set(
    split_res,
    j = "value",
    value = split_res[["value"]] * split_res[["share"]]
  )
  out_cols <- c("year", "area", "polity_code", "item_cbs_code", "value")
  out_dt <- data.table::rbindlist(
    list(
      no_split[, out_cols, with = FALSE],
      split_res[, out_cols, with = FALSE]
    ),
    use.names = TRUE
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(out_dt), slaughter_raw, fao_stocks)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

.carry_forward_shares <- function(shares, target_years) {
  ctx <- .prod_enter_polity(shares, drop_legacy = TRUE, .copy = FALSE)
  cols <- c("year", "polity_code", "Item_Code", "item_cbs_code", "share")
  dt <- data.table::setDT(as.list(ctx$dt)[cols])
  nest_cols <- c("polity_code", "Item_Code", "item_cbs_code")
  u_nest <- unique(dt[, nest_cols, with = FALSE])
  all_years <- sort(unique(c(dt[["year"]], target_years)))
  n_y <- length(all_years)
  n_k <- nrow(u_nest)
  if (n_y == 0L || n_k == 0L) {
    out <- dt[0L]
  } else {
    grid <- u_nest[rep.int(seq_len(n_k), n_y)]
    data.table::set(grid, j = "year", value = rep(all_years, each = n_k))
    by_cols <- c("year", nest_cols)
    comp <- dt[grid, on = by_cols, allow.cartesian = TRUE]
    comp <- .fill_linear_dt(
      comp,
      share,
      time_col = year,
      .by = nest_cols,
      .copy = FALSE
    )
    out <- comp[!is.na(comp[["share"]]), cols, with = FALSE]
    if (nrow(out) > 0L) {
      grp_cols <- c("year", "polity_code", "Item_Code")
      tot <- out[, list(tot_val = sum(share)), by = grp_cols]
      hit <- .bc_typed_match(out, tot, grp_cols)
      ts <- tot[["tot_val"]][hit]
      rescale <- is.finite(ts) & ts > 0 & abs(ts - 1) > 1e-12
      if (any(rescale)) {
        sh_v <- out[["share"]]
        sh_v[rescale] <- sh_v[rescale] / ts[rescale]
        data.table::set(out, j = "share", value = sh_v)
      }
    }
  }
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  out_tb <- whep_carry_access(tibble::as_tibble(out), shares)
  .prod_exit_polity(out_tb, ctx, keep_polity = ctx$had_polity)
}

.compute_stock_shares <- function(fao_stocks = NULL) {
  # Read the stock series over its full span rather than the caller's window.
  # `.carry_forward_shares()` fills these shares along the year axis precisely
  # because the pin lags QCL slaughter, so it needs the years either side of the
  # requested window to fill from; a scoped read leaves it nothing to carry and
  # the inner_join in `.split_slaughter_by_shares()` then drops the row (#665).
  # This is safe because a share is a within-year ratio: extra years add rows
  # without changing any existing year's value, and that join restricts the
  # result to the requested years anyway.
  if (is.null(fao_stocks)) {
    fao_stocks <- .read_livestock_stocks(years = NULL)
  }
  ctx <- .prod_enter_polity(fao_stocks, drop_legacy = TRUE, .copy = FALSE)
  ac <- whep::animals_codes
  ic_tab <- table(ac[["Item_Code"]])
  split_parents <- as.numeric(names(ic_tab)[ic_tab > 1L])
  sc_idx <- which(ac[["Item_Code"]] %in% split_parents)
  split_cbs <- data.table::data.table(
    Item_Code = ac[["Item_Code"]][sc_idx],
    item_cbs_code = ac[["item_cbs_code"]][sc_idx]
  )

  # Keyed on `polity_code` without the display name `area`.
  dt <- ctx$dt
  keep_i <- which(dt[["item_cbs_code"]] %in% split_cbs[["item_cbs_code"]])
  if (length(keep_i) == 0L) {
    out <- tibble::tibble(
      year = dt[["year"]][0L],
      polity_code = character(0L),
      Item_Code = split_cbs[["Item_Code"]][0L],
      item_cbs_code = dt[["item_cbs_code"]][0L],
      share = numeric(0L)
    )
    return(.prod_exit_polity(
      whep_carry_access(out, fao_stocks),
      ctx,
      keep_polity = TRUE
    ))
  }
  sub <- data.table::setDT(lapply(
    as.list(dt)[c("year", "polity_code", "item_cbs_code", "value")],
    `[`,
    keep_i
  ))
  joined <- merge(
    sub,
    split_cbs,
    by = "item_cbs_code",
    sort = FALSE,
    allow.cartesian = TRUE
  )
  agg <- joined[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "Item_Code", "item_cbs_code")
  ]
  tot <- agg[,
    .(tot_val = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "Item_Code")
  ]
  hit <- .bc_typed_match(agg, tot, c("year", "polity_code", "Item_Code"))
  sh <- agg[["value"]] / tot[["tot_val"]][hit]
  data.table::set(agg, j = "share", value = sh)
  agg <- agg[
    is.finite(agg[["share"]]),
    c("year", "polity_code", "Item_Code", "item_cbs_code", "share"),
    with = FALSE
  ]
  data.table::setDF(agg)
  attr(agg, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(agg), fao_stocks)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

.build_livestock_slaughter <- function(fao_combined, fao_stocks = NULL) {
  cli::cli_progress_step("Building livestock slaughter counts")
  ctx <- .prod_enter_polity(fao_combined, drop_legacy = TRUE, .copy = FALSE)
  items <- .slaughter_item_names()
  smap <- .build_slaughter_map()
  raw <- .read_slaughter_raw(ctx$dt, smap)
  result <- .split_slaughter_by_shares(raw, fao_stocks = fao_stocks)

  res_dt <- data.table::setDT(as.list(result))
  it_dt <- data.table::setDT(as.list(items))
  if (anyDuplicated(it_dt[["item_cbs_code"]]) == 0L) {
    idx_it <- match(res_dt[["item_cbs_code"]], it_dt[["item_cbs_code"]])
    it_nm <- it_dt[["item_cbs_name"]][idx_it]
  } else {
    res_dt <- merge(
      res_dt,
      it_dt,
      by = "item_cbs_code",
      all.x = TRUE,
      sort = FALSE
    )
    it_nm <- res_dt[["item_cbs_name"]]
  }
  n_r <- nrow(res_dt)
  out_dt <- data.table::data.table(
    year = res_dt[["year"]],
    polity_code = res_dt[["polity_code"]],
    area = res_dt[["area"]],
    item_prod = it_nm,
    item_prod_code = as.character(res_dt[["item_cbs_code"]]),
    item_cbs = it_nm,
    item_cbs_code = res_dt[["item_cbs_code"]],
    live_anim = rep(NA_character_, n_r),
    live_anim_code = rep(NA_character_, n_r),
    unit = rep("slaughtered_heads", n_r),
    value = res_dt[["value"]],
    source = rep("FAOSTAT_prod", n_r)
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(out_dt), fao_combined, fao_stocks)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

# Names for the slaughter rows. `items_cbs` is authoritative, but it has no row
# for stock sub-items that are not supply-use sectors (1051 "Hogs", breeding
# swine; whep#1149), so those take the name `animals_codes` gives them. Adding
# them to `items_cbs` instead would create a new husbandry sector in
# `build_supply_use()`.
.slaughter_item_names <- function() {
  named <- whep::items_cbs |>
    dplyr::select(item_cbs_code, item_cbs_name)
  whep::animals_codes |>
    dplyr::distinct(item_cbs_code, item_cbs_name = item_cbs) |>
    dplyr::filter(!item_cbs_code %in% named$item_cbs_code) |>
    dplyr::bind_rows(named)
}

# -- Primary combination & yields ---------------------------------------------

.combine_primary_raw <- function(fao_combined, fao_liv_all) {
  cli::cli_progress_step("Combining primary raw dataset")
  ctx_c <- .prod_enter_polity(fao_combined, drop_legacy = TRUE, .copy = FALSE)
  ctx_l <- .prod_enter_polity(fao_liv_all, drop_legacy = TRUE, .copy = FALSE)
  fc <- ctx_c$dt[unit %in% c("ha", "t")]
  if (!"source" %in% names(fc)) {
    data.table::set(fc, j = "source", value = rep("FAOSTAT_prod", nrow(fc)))
  } else {
    src_fc <- as.character(fc[["source"]])
    na_s <- is.na(src_fc)
    if (any(na_s)) {
      src_fc[na_s] <- "FAOSTAT_prod"
    }
    data.table::set(fc, j = "source", value = src_fc)
  }
  fl <- ctx_l$dt
  bound <- data.table::rbindlist(list(fc, fl), use.names = TRUE, fill = TRUE)
  rm(fc)
  by_cols <- c(
    "year",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "unit"
  )
  if (!"source" %in% names(bound)) {
    data.table::set(
      bound,
      j = "source",
      value = rep(NA_character_, nrow(bound))
    )
  }
  has_flag <- "fao_flag" %in% names(bound)
  vocab <- if (has_flag) {
    u_fl <- unique(bound[["fao_flag"]])
    as.character(u_fl[!is.na(u_fl)])
  } else {
    character()
  }
  if (length(vocab) == 0L) {
    out <- bound[,
      .(value = sum(value), source = data.table::first(source)),
      by = by_cols
    ]
    data.table::set(out, j = "fao_flag", value = rep(NA_character_, nrow(out)))
  } else {
    fl_v <- bound[["fao_flag"]]
    f_id <- if (is.character(fl_v)) {
      data.table::chmatch(fl_v, vocab, nomatch = 0L)
    } else {
      m <- match(fl_v, vocab)
      m[is.na(m)] <- 0L
      m
    }
    data.table::set(bound, j = ".bp_fid", value = f_id)
    out <- bound[,
      .(
        value = sum(value),
        source = data.table::first(source),
        .bp_flo = min(.bp_fid),
        .bp_fhi = max(.bp_fid)
      ),
      by = by_cols
    ]
    idx <- data.table::fifelse(
      out[[".bp_flo"]] == out[[".bp_fhi"]] & out[[".bp_flo"]] > 0L,
      out[[".bp_flo"]],
      NA_integer_
    )
    data.table::set(out, j = "fao_flag", value = vocab[idx])
    data.table::set(out, j = c(".bp_flo", ".bp_fhi"), value = NULL)
  }
  if (".backcast_sd_log" %in% names(bound)) {
    sd_b <- as.numeric(bound[[".backcast_sd_log"]])
    if (any(is.finite(sd_b))) {
      j_sd <- call(
        "list",
        .backcast_sd_log = call(
          "mean",
          as.name(".backcast_sd_log"),
          na.rm = TRUE
        )
      )
      sd_agg <- bound[is.finite(sd_b), eval(j_sd), by = by_cols]
      hit_sd <- .bc_typed_match(out, sd_agg, by_cols)
      data.table::set(
        out,
        j = ".backcast_sd_log",
        value = sd_agg[[".backcast_sd_log"]][hit_sd]
      )
    } else {
      data.table::set(
        out,
        j = ".backcast_sd_log",
        value = rep(NA_real_, nrow(out))
      )
    }
  }
  rm(bound)
  out <- .add_game_meat(out)
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  res <- whep_carry_access(tibble::as_tibble(out), fao_combined, fao_liv_all)
  ctx_out <- list(
    was_dt = FALSE,
    has_legacy = ctx_c$has_legacy || ctx_l$has_legacy,
    had_polity = ctx_c$had_polity || ctx_l$had_polity,
    map = c(ctx_c$map, ctx_l$map)
  )
  .prod_exit_polity(res, ctx_out, keep_polity = TRUE)
}

# Synthetic Game herd (1190) for game meat (1163), which FAOSTAT reports with no
# stock. A meat tonnage reaches the output only through a yield on its animal's
# herd (`.calculate_raw_yields()`), so the herd has to exist before the yield
# step: built after assembly, as it was from the read/fix split until whep#1487,
# it found no game tonnes left and the output carried neither. Global built it
# here too (`Global/R/Crop_liv_prod.R`, `Primary_all_raw`).
#
# The factors are Global's: 3 LU per tonne and 10 LU per head, which its own
# comments call arbitrary and "should be revised". Assumed, unverified. The
# tonnage they carry is unaffected by them -- the yield is t / (3 t), so the
# tonnes come back exactly -- only the reported Game LU and heads depend on
# them. No `fao_flag`: FAOSTAT publishes no Game stock (whep#1044).
.add_game_meat <- function(df) {
  was_dt <- data.table::is.data.table(df)
  dt <- if (was_dt) df else data.table::setDT(as.list(df))
  g_idx <- which(dt[["item_prod_code"]] == "1163" & dt[["unit"]] == "t")
  if (length(g_idx) == 0L) {
    return(df)
  }
  game <- dt[g_idx]
  n_g <- nrow(game)
  data.table::set(game, j = "value", value = game[["value"]] * 3)
  data.table::set(game, j = "unit", value = rep("LU", n_g))
  data.table::set(game, j = "item_prod", value = rep("Game", n_g))
  data.table::set(game, j = "item_prod_code", value = rep("1190", n_g))
  data.table::set(game, j = "fao_flag", value = rep(NA_character_, n_g))
  if (".backcast_sd_log" %in% names(game)) {
    data.table::set(game, j = ".backcast_sd_log", value = rep(NA_real_, n_g))
  }
  game_heads <- data.table::copy(game)
  data.table::set(game_heads, j = "value", value = game_heads[["value"]] / 10)
  data.table::set(game_heads, j = "unit", value = rep("heads", n_g))

  out <- data.table::rbindlist(
    list(dt, game, game_heads),
    use.names = TRUE,
    fill = TRUE
  )
  if (was_dt) {
    return(whep_carry_access(out, df))
  }
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(out), df)
}

.compute_yields <- function(
  primary_raw,
  cbs_prod_raw,
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local"),
  target_years = NULL
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  cli::cli_progress_step("Computing yields")
  items_prod <- whep::items_prod_full

  if (
    !is.null(target_years) &&
      identical(gapfill_method, "legacy") &&
      .is_contiguous_years(target_years)
  ) {
    return(whep_carry_access(
      .compute_yields_scoped(
        primary_raw,
        cbs_prod_raw,
        items_prod,
        as.integer(target_years)
      ),
      primary_raw,
      cbs_prod_raw
    ))
  }

  yield_raw <- .calculate_raw_yields(primary_raw, items_prod)
  yield_double <- .handle_double_products(
    yield_raw,
    whep::primary_double
  )

  # `yield_double` carries no flag columns and therefore binds as NA. That is
  # the right answer rather than an omission: a double-product row's tonnage
  # and area are `.build_double_combined()`'s reconstruction from two reported
  # series, not a figure FAOSTAT published under a flag (whep#1044).
  out <- dplyr::bind_rows(
    yield_raw |>
      dplyr::filter(
        !item_prod %in% whep::primary_double$item_prod
      ),
    yield_double
  ) |>
    .fill_yields(items_prod, cbs_prod_raw, gapfill_method = gapfill_method)
  whep_carry_access(out, primary_raw, cbs_prod_raw)
}

.is_contiguous_years <- function(years) {
  u <- unique(as.integer(years))
  u <- u[!is.na(u)]
  length(u) > 0L && length(u) == (max(u) - min(u) + 1L)
}

.dt_complete_years_on <- function(dt, nest_cols, target_u_years) {
  if (nrow(dt) == 0L || length(target_u_years) == 0L) {
    return(dt[0L])
  }
  .dt_complete_years_on_idx(dt, seq_len(nrow(dt)), nest_cols, target_u_years)
}

.dt_complete_years_on_idx <- function(dt, idx, nest_cols, target_u_years) {
  if (length(idx) == 0L || length(target_u_years) == 0L) {
    return(dt[0L])
  }
  u_nest <- unique(dt[idx, nest_cols, with = FALSE])
  n_y <- length(target_u_years)
  n_k <- nrow(u_nest)
  if (n_k == 0L) {
    return(dt[0L])
  }
  grid <- u_nest[rep.int(seq_len(n_k), n_y)]
  data.table::set(grid, j = "year", value = rep(target_u_years, each = n_k))
  if ("polity_code" %in% nest_cols) {
    grid <- .prod_trim_polity_skeleton(grid)
  }
  by_cols <- c("year", nest_cols)
  win_idx <- idx[dt[["year"]][idx] %in% target_u_years]
  sub <- dt[win_idx]
  out <- sub[grid, on = by_cols, allow.cartesian = TRUE]
  rest <- setdiff(names(dt), by_cols)
  data.table::setcolorder(out, c(by_cols, rest))
  out
}

.dt_complete_years <- function(dt, nest_cols) {
  if (nrow(dt) == 0L) {
    return(dt)
  }
  u_years <- sort(unique(dt$year), na.last = TRUE)
  if (length(u_years) == 0L) {
    return(dt)
  }
  .dt_complete_years_on(dt, nest_cols, u_years)
}

.calculate_raw_yields_base <- function(
  primary_raw,
  items_prod,
  target_years = NULL
) {
  primary_raw <- .ensure_fao_flag(primary_raw)
  ctx <- .prod_enter_polity(primary_raw, drop_legacy = TRUE, .copy = FALSE)
  pr_dt <- ctx$dt
  crop_dt <- pr_dt[unit %in% c("ha", "t")]
  crop_key <- c("year", "polity_code", "item_prod", "item_prod_code")
  crop_key_u <- c(crop_key, "unit")
  crop_val_dt <- if (
    nrow(crop_dt) > 0L && anyDuplicated(crop_dt, by = crop_key_u) > 0L
  ) {
    work_c <- data.table::setDT(as.list(crop_dt))
    data.table::set(
      work_c,
      j = ".t_ok",
      value = as.double(!is.na(work_c[["value"]]))
    )
    col_c <- .bp_gforce_collapse(
      work_c,
      by_cols = crop_key_u,
      num_exprs = list(
        value = quote(sum(value, na.rm = TRUE)),
        .t_n = quote(sum(.t_ok))
      ),
      flag_cols = "fao_flag"
    )
    v_col <- col_c[["value"]]
    v_col[col_c[[".t_n"]] == 0] <- NA_real_
    data.table::set(col_c, j = "value", value = v_col)
    data.table::set(col_c, j = ".t_n", value = NULL)
    col_c
  } else {
    crop_dt
  }
  crop_yield <- data.table::dcast(
    crop_val_dt,
    year + polity_code + item_prod + item_prod_code ~ unit,
    value.var = "value"
  )
  if (!"ha" %in% names(crop_yield)) {
    crop_yield[, ha := NA_real_]
  }
  if (!"t" %in% names(crop_yield)) {
    crop_yield[, t := NA_real_]
  }
  crop_yield[, `:=`(yield_c = t / ha, unit = "t_ha")]
  data.table::setnames(crop_yield, "ha", "fu")
  # Carry resolved provenance instead of guessing it downstream (whep#937).
  # Off-window crop rows only contribute numeric `t`, `fu` and `yield_c`
  # anchors, so source arbitration and flag dcast can stay on `target_years`.
  n_cy <- nrow(crop_yield)
  if (is.null(target_years)) {
    best_src <- .best_source_by_key(crop_dt)
    src_v <- if (nrow(best_src) > 0L && n_cy > 0L) {
      best_src[["source"]][.bc_typed_match(crop_yield, best_src, crop_key)]
    } else {
      rep(NA_character_, n_cy)
    }
    data.table::set(crop_yield, j = "source", value = src_v)
    crop_yield <- .add_crop_yield_flags(crop_yield, crop_val_dt)
  } else {
    src_v <- rep(NA_character_, n_cy)
    flag_fu_v <- rep(NA_character_, n_cy)
    flag_t_v <- rep(NA_character_, n_cy)
    win_i <- which(crop_yield[["year"]] %in% target_years)
    if (length(win_i) > 0L) {
      crop_meta_dt <- crop_dt[year %in% target_years]
      crop_flag_dt <- crop_val_dt[year %in% target_years]
      cy_win <- crop_yield[win_i, crop_key, with = FALSE]
      best_src <- .best_source_by_key(crop_meta_dt)
      if (nrow(best_src) > 0L) {
        hit_s <- .bc_typed_match(cy_win, best_src, crop_key)
        src_v[win_i] <- best_src[["source"]][hit_s]
      }
      cy_win <- .add_crop_yield_flags(cy_win, crop_flag_dt)
      flag_fu_v[win_i] <- cy_win[["flag_fu"]]
      flag_t_v[win_i] <- cy_win[["flag_t"]]
    }
    data.table::set(crop_yield, j = "source", value = src_v)
    data.table::set(crop_yield, j = "flag_fu", value = flag_fu_v)
    data.table::set(crop_yield, j = "flag_t", value = flag_t_v)
  }

  la_map <- data.table::setDT(as.list(items_prod))[
    !is.na(live_anim),
    .(
      live_anim,
      live_anim_code = as.character(live_anim_code),
      item_prod_code
    )
  ]
  liv_t <- pr_dt[unit == "t"]
  liv_t[, unit := NULL]
  data.table::setnames(liv_t, c("fao_flag", "value"), c("flag_t", "t"))
  liv_t[, flag_fu := NA_character_]
  liv_yield <- liv_t[
    la_map,
    on = "item_prod_code",
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  liv_yield <- .dt_complete_years(
    liv_yield,
    c(
      "polity_code",
      "item_prod",
      "item_prod_code",
      "live_anim",
      "live_anim_code"
    )
  )
  stocks_agg <- pr_dt[
    unit %in% c("LU", "heads"),
    .(fu = sum(value, na.rm = TRUE)),
    by = .(year, polity_code, live_anim_code = item_prod_code, unit)
  ]
  liv_yield <- merge(
    liv_yield,
    stocks_agg,
    by = c("year", "polity_code", "live_anim_code"),
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  liv_yield[, `:=`(
    yield_c = t / fu,
    unit = data.table::fifelse(unit == "LU", "t_LU", "t_head")
  )]

  all_dt <- data.table::rbindlist(
    list(crop_yield, liv_yield),
    use.names = TRUE,
    fill = TRUE
  )
  all_dt[, `:=`(
    t = data.table::fifelse(t == 0, NA_real_, as.double(t)),
    fu = data.table::fifelse(fu == 0, NA_real_, as.double(fu)),
    yield_c = data.table::fifelse(
      yield_c == 0 | is.infinite(yield_c) | is.nan(yield_c),
      NA_real_,
      as.double(yield_c)
    )
  )]
  # A flag describes the number it arrived with, so it goes wherever that
  # number goes -- including to NA (whep#1044).
  all_dt[is.na(t), flag_t := NA_character_]
  all_dt[is.na(fu), flag_fu := NA_character_]
  list(all_dt = whep_carry_access(all_dt, primary_raw), ctx = ctx)
}

.calculate_raw_yields <- function(primary_raw, items_prod) {
  base <- .calculate_raw_yields_base(primary_raw, items_prod)
  all_dt <- .dt_complete_years(
    base$all_dt,
    c(
      "polity_code",
      "item_prod",
      "item_prod_code",
      "live_anim",
      "live_anim_code",
      "unit"
    )
  )
  data.table::setDF(all_dt)
  attr(all_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(all_dt), primary_raw)
  .prod_exit_polity(out, base$ctx, keep_polity = TRUE)
}

# Exact bounding-anchor extraction for `fill_linear()` over a contiguous window
# `[y_lo, y_hi]`. For every group, at most two off-window rows can influence any
# filled value inside `[y_lo, y_hi]`: the latest non-NA observation strictly
# before `y_lo` (LOCF/interpolation left bound) and the earliest non-NA
# observation strictly after `y_hi` (NOCB/interpolation right bound).
.bounding_anchors_dt <- function(dt, val_col, by_cols, y_lo, y_hi) {
  keep_cols <- c(by_cols, "year", val_col)
  if (nrow(dt) == 0L) {
    return(dt[0L, keep_cols, with = FALSE])
  }
  ok <- !is.na(dt[[val_col]])
  if (!any(ok)) {
    return(dt[0L, keep_cols, with = FALSE])
  }
  sub <- dt[ok, keep_cols, with = FALSE]
  prev <- sub[year < y_lo]
  if (nrow(prev) > 0L) {
    data.table::setorderv(prev, c(by_cols, "year"))
    prev <- prev[!duplicated(prev, by = by_cols, fromLast = TRUE)]
  }
  nxt <- sub[year > y_hi]
  if (nrow(nxt) > 0L) {
    data.table::setorderv(nxt, c(by_cols, "year"))
    nxt <- nxt[!duplicated(nxt, by = by_cols)]
  }
  data.table::rbindlist(list(prev, nxt), use.names = TRUE)
}

.off_window_cbs_ratio_anchors <- function(
  off_raw,
  cbs_dt,
  ip_dt,
  need_ratio,
  yield_by,
  ratio_by,
  target_years,
  y_lo,
  y_hi
) {
  empty <- need_ratio[0L]
  data.table::set(empty, j = "year", value = integer(0L))
  data.table::set(empty, j = "prod_cbs_ratio", value = numeric(0L))

  need_valid <- need_ratio[!is.na(item_cbs_code)]
  if (nrow(need_valid) == 0L || nrow(off_raw) == 0L || nrow(cbs_dt) == 0L) {
    return(empty)
  }
  need_ykeys <- unique(need_valid[, yield_by, with = FALSE])
  off_t <- off_raw[!is.na(t)][need_ykeys, on = yield_by, nomatch = NULL]
  if (nrow(off_t) == 0L) {
    return(empty)
  }
  off_t <- .bp_gforce_collapse(
    off_t,
    by_cols = c(yield_by, "year"),
    num_exprs = list(t = quote(sum(t, na.rm = TRUE))),
    char_cols = "live_anim"
  )
  off_t[
    ip_dt,
    `:=`(item_cbs_code = i.item_cbs_code, group = i.group),
    on = "item_prod_code"
  ]
  cbs_off <- cbs_dt[!is.na(t_cbs) & !(year %in% target_years)]
  if (nrow(cbs_off) == 0L) {
    return(empty)
  }
  off_cbs <- merge(
    off_t,
    cbs_off,
    by = c("year", "polity_code", "item_cbs_code"),
    sort = FALSE,
    allow.cartesian = TRUE
  )
  if (nrow(off_cbs) == 0L) {
    return(empty)
  }
  off_cbs[, prod_cbs_ratio := t / t_cbs]
  off_cbs[!is.finite(prod_cbs_ratio), prod_cbs_ratio := NA_real_]
  off_cbs <- off_cbs[!is.na(prod_cbs_ratio)]
  if (nrow(off_cbs) == 0L) {
    return(empty)
  }
  off_cbs <- off_cbs[,
    .(prod_cbs_ratio = mean(prod_cbs_ratio, na.rm = TRUE)),
    by = c(ratio_by, "year")
  ]
  anchors <- .bounding_anchors_dt(
    off_cbs,
    "prod_cbs_ratio",
    ratio_by,
    y_lo,
    y_hi
  )
  if (nrow(anchors) == 0L) {
    return(empty)
  }
  anchors[need_valid, on = ratio_by, nomatch = NULL]
}

.compute_yields_scoped <- function(
  primary_raw,
  cbs_prod_raw,
  items_prod,
  target_years
) {
  acc <- whep_carry_access(tibble::tibble(), primary_raw, cbs_prod_raw)
  base <- .calculate_raw_yields_base(
    primary_raw,
    items_prod,
    target_years = target_years
  )
  all_dt <- base$all_dt
  ctx_y <- base$ctx
  ctx_c <- .prod_enter_polity(cbs_prod_raw, drop_legacy = TRUE)
  cbs_dt <- ctx_c$dt

  if (nrow(all_dt) == 0L) {
    if (!"Multi_type" %in% names(all_dt)) {
      data.table::set(all_dt, j = "Multi_type", value = character(0L))
    }
    empty_y <- .prod_exit_polity(
      whep_carry_access(tibble::as_tibble(all_dt), acc),
      ctx_y,
      keep_polity = TRUE
    )
    return(whep_carry_access(
      .fill_yields(
        empty_y,
        items_prod,
        cbs_prod_raw,
        gapfill_method = "legacy"
      ),
      acc
    ))
  }

  nest_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "live_anim",
    "live_anim_code",
    "unit"
  )
  u_years <- sort(unique(all_dt$year), na.last = TRUE)
  double_items <- whep::primary_double$item_prod
  is_dbl <- all_dt[["item_prod"]] %in% double_items

  dbl_raw <- if (any(is_dbl)) {
    dbl_comp <- .dt_complete_years_on(all_dt[is_dbl], nest_cols, u_years)
    data.table::setDT(as.list(.handle_double_products(
      dbl_comp,
      whep::primary_double
    )))
  } else {
    empty_dbl <- all_dt[0L]
    if (!"Multi_type" %in% names(empty_dbl)) {
      data.table::set(empty_dbl, j = "Multi_type", value = character(0L))
    }
    empty_dbl
  }

  nd_idx <- which(!is_dbl)
  win_years <- u_years[u_years %in% target_years]
  nd_win <- if (length(win_years) > 0L && length(nd_idx) > 0L) {
    .dt_complete_years_on_idx(all_dt, nd_idx, nest_cols, win_years)
  } else {
    all_dt[0L]
  }

  win_raw <- data.table::rbindlist(
    list(nd_win, dbl_raw[year %in% target_years]),
    use.names = TRUE,
    fill = TRUE
  )
  rm(nd_win)
  off_cols <- c(
    "year",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "live_anim",
    "live_anim_code",
    "unit",
    "t",
    "fu",
    "yield_c"
  )
  off_nd_i <- which(
    !is_dbl &
      !(all_dt[["year"]] %in% target_years) &
      (!is.na(all_dt[["t"]]) |
        !is.na(all_dt[["fu"]]) |
        !is.na(all_dt[["yield_c"]]))
  )
  off_nd <- all_dt[off_nd_i, off_cols, with = FALSE]
  rm(all_dt)
  dbl_off_i <- which(
    !(dbl_raw[["year"]] %in% target_years) &
      (!is.na(dbl_raw[["t"]]) |
        !is.na(dbl_raw[["fu"]]) |
        !is.na(dbl_raw[["yield_c"]]))
  )
  dbl_off_cols <- intersect(off_cols, names(dbl_raw))
  off_dbl <- dbl_raw[dbl_off_i, dbl_off_cols, with = FALSE]
  rm(dbl_raw)
  off_raw <- data.table::rbindlist(
    list(off_nd, off_dbl),
    use.names = TRUE,
    fill = TRUE
  )
  rm(off_nd, off_dbl)

  out <- .fill_yields_scoped(
    win_raw = win_raw,
    off_raw = off_raw,
    items_prod = items_prod,
    cbs_dt = cbs_dt,
    target_years = target_years,
    ctx_y = ctx_y,
    ctx_c = ctx_c
  )
  whep_carry_access(out, acc)
}

.fill_yields_scoped <- function(
  win_raw,
  off_raw,
  items_prod,
  cbs_dt,
  target_years,
  ctx_y,
  ctx_c
) {
  acc <- whep_carry_access(tibble::tibble(), win_raw, off_raw, cbs_dt)
  y_lo <- min(target_years)
  y_hi <- max(target_years)
  yield_by <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "live_anim_code",
    "unit"
  )

  win_dt <- .collapse_yield_rows(win_raw)
  need_yc <- unique(win_dt[is.na(yield_c), yield_by, with = FALSE])
  yc_anchors <- if (nrow(need_yc) > 0L && nrow(off_raw) > 0L) {
    off_yc_sub <- off_raw[!is.na(yield_c)][
      need_yc,
      on = yield_by,
      nomatch = NULL
    ]
    off_yc <- off_yc_sub[,
      .(yield_c = mean(yield_c, na.rm = TRUE)),
      by = c(yield_by, "year")
    ]
    .bounding_anchors_dt(off_yc, "yield_c", yield_by, y_lo, y_hi)
  } else {
    win_dt[0L, c(yield_by, "year", "yield_c"), with = FALSE]
  }

  if (nrow(yc_anchors) > 0L) {
    data.table::set(win_dt, j = ".in_win", value = TRUE)
    data.table::set(yc_anchors, j = ".in_win", value = FALSE)
    dt_yc <- data.table::rbindlist(
      list(win_dt, yc_anchors),
      use.names = TRUE,
      fill = TRUE
    )
    dt_yc <- .fill_linear_dt(
      dt_yc,
      yield_c,
      time_col = year,
      .by = yield_by,
      .copy = FALSE
    )
    win_dt <- dt_yc[dt_yc[[".in_win"]]]
    data.table::set(win_dt, j = ".in_win", value = NULL)
  } else {
    win_dt <- .fill_linear_dt(
      win_dt,
      yield_c,
      time_col = year,
      .by = yield_by,
      .copy = FALSE
    )
  }

  glob_by <- c("year", "item_prod_code", "live_anim_code", "unit")
  global_win <- win_dt[,
    .(t = sum(t, na.rm = TRUE), fu = sum(fu, na.rm = TRUE)),
    by = glob_by
  ]
  global_off <- off_raw[
    !is.na(t) | !is.na(fu),
    .(t = sum(t, na.rm = TRUE), fu = sum(fu, na.rm = TRUE)),
    by = glob_by
  ]
  global <- data.table::rbindlist(
    list(global_win, global_off),
    use.names = TRUE
  )
  global[, yield_glo := t / fu]
  global[
    yield_glo == 0 | is.infinite(yield_glo) | is.nan(yield_glo),
    yield_glo := NA_real_
  ]
  global <- .fill_linear_dt(
    global,
    yield_glo,
    time_col = year,
    .by = c("item_prod_code", "live_anim_code", "unit"),
    .copy = FALSE
  )
  if (!data.table::is.data.table(global)) {
    data.table::setDT(global)
  }
  global <- global[
    year %in% target_years,
    .(year, item_prod_code, live_anim_code, unit, yield_glo)
  ]
  hit_g <- .bc_typed_match(win_dt, global, glob_by)
  data.table::set(win_dt, j = "yield_glo", value = global[["yield_glo"]][hit_g])

  ip_dt <- unique(
    data.table::setDT(as.list(items_prod))[,
      .(item_prod_code, item_cbs_code, group)
    ],
    by = "item_prod_code"
  )
  idx_ip <- data.table::chmatch(
    as.character(win_dt[["item_prod_code"]]),
    as.character(ip_dt[["item_prod_code"]])
  )
  data.table::set(
    win_dt,
    j = "item_cbs_code",
    value = ip_dt[["item_cbs_code"]][idx_ip]
  )
  data.table::set(win_dt, j = "group", value = ip_dt[["group"]][idx_ip])
  cbs_win <- cbs_dt[year %in% target_years]
  cbs_join_cols <- c("year", "polity_code", "item_cbs_code")
  cbs_extra <- setdiff(names(cbs_win), cbs_join_cols)
  if (
    anyDuplicated(cbs_win, by = cbs_join_cols) == 0L &&
      !any(cbs_extra %in% names(win_dt))
  ) {
    hit_c <- .bc_typed_match(win_dt, cbs_win, cbs_join_cols)
    for (col in cbs_extra) {
      data.table::set(win_dt, j = col, value = cbs_win[[col]][hit_c])
    }
  } else {
    win_dt <- merge(
      win_dt,
      cbs_win,
      by = cbs_join_cols,
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }

  data.table::setalloccol(win_dt)
  win_dt[, prod_cbs_ratio := t / t_cbs]
  win_dt[!is.finite(prod_cbs_ratio), prod_cbs_ratio := NA_real_]
  by_cbs <- c("year", "polity_code", "item_cbs_code")
  agg <- win_dt[,
    .(
      prod_cbs_count = .N,
      .bp_sum_t = sum(t, na.rm = TRUE),
      .bp_tcbs1 = data.table::first(t_cbs)
    ),
    by = by_cbs
  ]
  agg[, sumprod_cbs_ratio := .bp_sum_t / .bp_tcbs1]
  win_dt[
    agg,
    `:=`(
      prod_cbs_count = i.prod_cbs_count,
      sumprod_cbs_ratio = i.sumprod_cbs_ratio
    ),
    on = by_cbs
  ]
  win_dt <- .collapse_cbs_ratio_rows(win_dt)

  ratio_by <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "live_anim",
    "live_anim_code",
    "unit",
    "group"
  )
  need_ratio <- unique(win_dt[is.na(prod_cbs_ratio), ratio_by, with = FALSE])
  ratio_anchors <- .off_window_cbs_ratio_anchors(
    off_raw = off_raw,
    cbs_dt = cbs_dt,
    ip_dt = ip_dt,
    need_ratio = need_ratio,
    yield_by = yield_by,
    ratio_by = ratio_by,
    target_years = target_years,
    y_lo = y_lo,
    y_hi = y_hi
  )
  if (nrow(ratio_anchors) > 0L) {
    data.table::set(win_dt, j = ".in_win", value = TRUE)
    data.table::set(ratio_anchors, j = ".in_win", value = FALSE)
    dt_r <- data.table::rbindlist(
      list(win_dt, ratio_anchors),
      use.names = TRUE,
      fill = TRUE
    )
    dt_r <- .fill_linear_dt(
      dt_r,
      prod_cbs_ratio,
      time_col = year,
      .by = ratio_by,
      .copy = FALSE
    )
    win_dt <- dt_r[dt_r[[".in_win"]]]
    data.table::set(win_dt, j = ".in_win", value = NULL)
  } else {
    win_dt <- .fill_linear_dt(
      win_dt,
      prod_cbs_ratio,
      time_col = year,
      .by = ratio_by,
      .copy = FALSE
    )
  }

  out <- .impute_missing_values(win_dt)
  ctx_out <- list(
    was_dt = FALSE,
    has_legacy = ctx_y$has_legacy || ctx_c$has_legacy,
    had_polity = ctx_y$had_polity || ctx_c$had_polity,
    map = c(ctx_y$map, ctx_c$map)
  )
  whep_carry_access(.prod_exit_polity(out, ctx_out, keep_polity = TRUE), acc)
}

# Best-ranked source per production key, for the rows the yield dcast folds into
# columns. One key's `t` and `ha` can come from different sources -- a fodder row
# takes its hectares from EU AgriDB and its tonnage from the dry-matter estimate
# -- so they are arbitrated with `.prod_source_rank()`, the same ranking
# `.dedup_production()` and `.add_historical_yields()` use.
.best_source_by_key <- function(crop_dt) {
  ctx <- .prod_enter_polity(crop_dt, drop_legacy = TRUE, .copy = FALSE)
  key <- c("year", "polity_code", "item_prod", "item_prod_code")
  src <- ctx$dt[!is.na(source), c(key, "source"), with = FALSE]
  if (nrow(src) == 0L) {
    return(.prod_exit_polity(
      src,
      ctx,
      keep_polity = ctx$had_polity,
      .copy = FALSE
    ))
  }
  data.table::set(
    src,
    j = ".src_rank",
    value = .prod_source_rank(src[["source"]])
  )
  data.table::setorderv(src, c(key, ".src_rank", "source"))
  src <- src[!duplicated(src, by = key)]
  data.table::set(src, j = ".src_rank", value = NULL)
  .prod_exit_polity(src[], ctx, keep_polity = ctx$had_polity, .copy = FALSE)
}

.add_crop_yield_flags <- function(crop_yield, crop_dt) {
  key <- c("year", "polity_code", "item_prod", "item_prod_code")
  key_u <- c(key, "unit")
  crop_yield[, `:=`(flag_fu = NA_character_, flag_t = NA_character_)]
  flag_dt <- if (
    nrow(crop_dt) > 0L && anyDuplicated(crop_dt, by = key_u) > 0L
  ) {
    col_f <- .bp_gforce_collapse(
      crop_dt,
      by_cols = key_u,
      num_exprs = list(.t_n = quote(.N)),
      flag_cols = "fao_flag"
    )
    data.table::set(col_f, j = ".t_n", value = NULL)
    col_f
  } else {
    crop_dt
  }
  flags <- data.table::dcast(
    flag_dt,
    year + polity_code + item_prod + item_prod_code ~ unit,
    value.var = "fao_flag"
  )
  # A frame carrying only one of the two units still has to come out with both
  # flag columns, so the caller's shape does not depend on its input.
  for (unit_col in setdiff(c("ha", "t"), names(flags))) {
    flags[, (unit_col) := NA_character_]
  }
  data.table::setnames(flags, c("ha", "t"), c("flag_fu", "flag_t"))
  crop_yield[
    flags,
    `:=`(flag_fu = i.flag_fu, flag_t = i.flag_t),
    on = key
  ]
  crop_yield
}

.handle_double_products <- function(yield_raw, primary_double) {
  ctx <- .prod_enter_polity(yield_raw, drop_legacy = TRUE, .copy = FALSE)
  pd_dt <- data.table::setDT(as.list(primary_double))
  dbl_dt <- ctx$dt[item_prod %in% pd_dt[["item_prod"]]]
  pd_mt <- pd_dt[, c("item_prod", "Multi_type"), with = FALSE]
  dbl_dt <- merge(
    dbl_dt,
    pd_mt,
    by = "item_prod",
    all.y = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  yield_double_all <- dbl_dt |>
    .suppress_empty_series() |>
    .build_double_combined(primary_double) |>
    .deduplicate_doubles()

  out_cols <- c(
    "year",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "Multi_type",
    "unit",
    "yield_c",
    "fu",
    "t"
  )
  res_dt <- if (data.table::is.data.table(yield_double_all)) {
    yield_double_all[, out_cols, with = FALSE]
  } else {
    data.table::setDT(as.list(yield_double_all)[out_cols])
  }
  data.table::setDF(res_dt)
  attr(res_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(res_dt), yield_raw)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

.suppress_empty_series <- function(df) {
  if (rlang::has_name(df, "polity_code")) {
    was_dt <- data.table::is.data.table(df)
    dt <- data.table::setDT(as.list(df))
    if (nrow(dt) == 0L) {
      return(df)
    }
    grp_cols <- c("polity_code", "item_prod", "item_prod_code")
    j_chk <- call(
      "list",
      check_t = call("sum", as.name("t"), na.rm = TRUE),
      check_fu = call("sum", as.name("fu"), na.rm = TRUE)
    )
    agg <- dt[, eval(j_chk), by = grp_cols]
    hit <- .bc_typed_match(dt, agg, grp_cols)
    ct <- agg[["check_t"]][hit]
    cf <- agg[["check_fu"]][hit]
    ck <- ct + cf
    data.table::set(dt, j = "check_t", value = ct)
    data.table::set(dt, j = "check_fu", value = cf)
    data.table::set(dt, j = "check", value = ck)
    out <- dt[ck != 0]
    if (was_dt) {
      return(whep_carry_access(out, df))
    }
    data.table::setDF(out)
    attr(out, ".internal.selfref") <- NULL
    return(whep_carry_access(tibble::as_tibble(out), df))
  }
  df |>
    dplyr::mutate(
      check_t = sum(t, na.rm = TRUE),
      check_fu = sum(fu, na.rm = TRUE),
      check = check_t + check_fu,
      .by = c(area_code, item_prod, item_prod_code)
    ) |>
    dplyr::filter(check != 0)
}

.build_double_combined <- function(df, primary_double) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  is_multi <- !is.na(dt[["Multi_type"]]) & dt[["Multi_type"]] == "Multi"

  multi_stripped <- data.table::copy(dt)
  if (any(is_multi)) {
    m_i <- which(is_multi)
    fu_m <- multi_stripped[["fu"]]
    fu_m[m_i] <- NA_real_
    yc_m <- multi_stripped[["yield_c"]]
    yc_m[m_i] <- NA_real_
    data.table::set(multi_stripped, j = "fu", value = fu_m)
    data.table::set(multi_stripped, j = "yield_c", value = yc_m)
  }
  data.table::set(
    multi_stripped,
    j = ".double_combined",
    value = logical(nrow(multi_stripped))
  )

  mp_idx <- which(dt[["Multi_type"]] %in% c("Multi", "Primary"))
  if (length(mp_idx) == 0L) {
    out <- whep_carry_access(multi_stripped, df)
    return(.prod_exit_polity(out, ctx, keep_polity = TRUE, .copy = FALSE))
  }
  comb_in <- dt[mp_idx]
  data.table::set(comb_in, j = c("Multi_type", "item_prod_code"), value = NULL)

  pd_dt <- data.table::setDT(as.list(primary_double))
  pd_left <- pd_dt[, c("item_prod", "Item_area"), with = FALSE]
  pd_right <- data.table::data.table(
    Item_area = pd_dt[["item_prod"]],
    item_prod_code = as.character(pd_dt[["item_prod_code"]]),
    Multi_type = pd_dt[["Multi_type"]]
  )
  pd_map <- merge(
    pd_left,
    pd_right,
    by = "Item_area",
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  comb_in <- merge(
    comb_in,
    pd_map,
    by = "item_prod",
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  data.table::set(comb_in, j = "item_prod", value = comb_in[["Item_area"]])

  fu_v <- as.double(comb_in[["fu"]])
  na_fu <- is.na(fu_v)
  data.table::set(comb_in, j = ".fu_na", value = as.integer(na_fu))
  data.table::set(
    comb_in,
    j = ".fu_lo",
    value = data.table::fifelse(na_fu, Inf, fu_v)
  )
  data.table::set(
    comb_in,
    j = ".fu_hi",
    value = data.table::fifelse(na_fu, -Inf, fu_v)
  )
  data.table::set(
    comb_in,
    j = ".t_ok",
    value = as.integer(!is.na(comb_in[["t"]]))
  )
  comb_by <- c(
    "year",
    "item_prod",
    "item_prod_code",
    "polity_code",
    "unit",
    "Multi_type"
  )
  j_comb <- call(
    "list",
    t = call("sum", as.name("t"), na.rm = TRUE),
    .t_n = call("sum", as.name(".t_ok")),
    fu_sum = call("sum", as.name("fu"), na.rm = TRUE),
    fu_mean = call("mean", as.name("fu"), na.rm = TRUE),
    .n_na = call("sum", as.name(".fu_na")),
    .n_g = quote(.N),
    .lo = call("min", as.name(".fu_lo")),
    .hi = call("max", as.name(".fu_hi"))
  )
  combined <- comb_in[, eval(j_comb), by = comb_by]
  t_out <- combined[["t"]]
  t_out[combined[[".t_n"]] == 0L] <- NA_real_
  data.table::set(combined, j = "t", value = t_out)
  dist_is_1 <- (combined[[".n_na"]] == combined[[".n_g"]]) |
    (combined[[".lo"]] == combined[[".hi"]])
  fu_out <- data.table::fifelse(
    dist_is_1,
    combined[["fu_mean"]],
    combined[["fu_sum"]]
  )
  fu_out[is.nan(fu_out)] <- NA_real_
  data.table::set(combined, j = "fu", value = fu_out)
  data.table::set(combined, j = "yield_c", value = combined[["t"]] / fu_out)
  data.table::set(
    combined,
    j = "source",
    value = rep("Estimated", nrow(combined))
  )
  data.table::set(combined, j = "distinct", value = ifelse(dist_is_1, 1L, 2L))
  data.table::set(
    combined,
    j = ".double_combined",
    value = rep(TRUE, nrow(combined))
  )
  data.table::set(
    combined,
    j = c(".t_n", ".n_na", ".n_g", ".lo", ".hi"),
    value = NULL
  )

  # `.deduplicate_doubles()` has to tell the two copies of a key apart, and used
  # to do it by asking whether `source` was `NA` -- which only worked while the
  # yield table carried no source at all. Say which copy is which instead.
  out <- data.table::rbindlist(
    list(multi_stripped, combined),
    use.names = TRUE,
    fill = TRUE
  )
  out <- whep_carry_access(out, df)
  .prod_exit_polity(out, ctx, keep_polity = TRUE, .copy = FALSE)
}

.deduplicate_doubles <- function(df) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt[!is.na(ctx$dt[["t"]])]
  if (nrow(dt) > 0L) {
    by_d <- c("year", "polity_code", "item_prod", "item_prod_code", "unit")
    cnt <- dt[, list(.n_d = .N), by = by_d]
    hit <- .bc_typed_match(dt, cnt, by_d)
    n_v <- cnt[[".n_d"]][hit]
    data.table::set(dt, j = "n", value = n_v)
    keep <- (n_v == 1L) | (n_v == 2L & !(dt[[".double_combined"]] %in% TRUE))
    dt <- dt[keep]
  } else {
    data.table::set(dt, j = "n", value = integer(0L))
  }
  out <- whep_carry_access(dt, df)
  .prod_exit_polity(out, ctx, keep_polity = TRUE, .copy = FALSE)
}

.fill_yields <- function(
  yield_all,
  items_prod,
  cbs_prod_raw,
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local")
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  acc <- whep_carry_access(tibble::tibble(), yield_all, cbs_prod_raw)
  ctx_y <- .prod_enter_polity(yield_all, drop_legacy = TRUE, .copy = FALSE)
  ctx_c <- .prod_enter_polity(cbs_prod_raw, drop_legacy = TRUE, .copy = FALSE)
  dt <- .collapse_yield_rows(ctx_y$dt)
  ctx_y$dt <- NULL
  yield_by <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "live_anim_code",
    "unit"
  )
  if (identical(gapfill_method, "legacy")) {
    dt <- .fill_linear_dt(
      dt,
      yield_c,
      time_col = year,
      .by = yield_by,
      .copy = FALSE
    )
  } else {
    dt <- .prod_gapfill_panel_dt(
      dt,
      value_col = "yield_c",
      by_cols = yield_by,
      item_col = "item_prod_code",
      gapfill_method = gapfill_method
    )
  }
  dt <- .add_global_yields(dt)
  ip_dt <- unique(
    data.table::setDT(as.list(items_prod))[,
      .(item_prod_code, item_cbs_code, group)
    ],
    by = "item_prod_code"
  )
  idx_ip <- data.table::chmatch(
    as.character(dt[["item_prod_code"]]),
    as.character(ip_dt[["item_prod_code"]])
  )
  data.table::set(
    dt,
    j = "item_cbs_code",
    value = ip_dt[["item_cbs_code"]][idx_ip]
  )
  data.table::set(dt, j = "group", value = ip_dt[["group"]][idx_ip])
  cbs_dt <- ctx_c$dt
  ctx_c$dt <- NULL
  cbs_join_cols <- c("year", "polity_code", "item_cbs_code")
  cbs_extra <- setdiff(names(cbs_dt), cbs_join_cols)
  if (
    anyDuplicated(cbs_dt, by = cbs_join_cols) == 0L &&
      !any(cbs_extra %in% names(dt))
  ) {
    hit_c <- .bc_typed_match(dt, cbs_dt, cbs_join_cols)
    for (col in cbs_extra) {
      data.table::set(dt, j = col, value = cbs_dt[[col]][hit_c])
    }
  } else {
    dt <- merge(
      dt,
      cbs_dt,
      by = cbs_join_cols,
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  rm(cbs_dt, ip_dt)
  dt <- .compute_cbs_ratios(dt, .copy = FALSE)
  out <- .impute_missing_values(dt, .copy = FALSE)
  rm(dt)
  ctx_out <- list(
    was_dt = FALSE,
    has_legacy = ctx_y$has_legacy || ctx_c$has_legacy,
    had_polity = ctx_y$had_polity || ctx_c$had_polity,
    map = c(ctx_y$map, ctx_c$map)
  )
  whep_carry_access(
    .prod_exit_polity(out, ctx_out, keep_polity = TRUE, .copy = FALSE),
    acc
  )
}

.collapse_yield_rows <- function(df) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  dt[, `:=`(.t_ok = as.double(!is.na(t)), .fu_ok = as.double(!is.na(fu)))]

  # Key with `year` last so the immediate `.fill_linear_dt()` reuses the sort.
  by_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "live_anim_code",
    "unit",
    "year"
  )

  out <- .bp_gforce_collapse(
    dt,
    by_cols = by_cols,
    num_exprs = list(
      t = quote(sum(t, na.rm = TRUE)),
      .t_n = quote(sum(.t_ok)),
      fu = quote(sum(fu, na.rm = TRUE)),
      .fu_n = quote(sum(.fu_ok)),
      yield_c = quote(mean(yield_c, na.rm = TRUE))
    ),
    char_cols = c("source", "Multi_type", "live_anim"),
    flag_cols = c("flag_t", "flag_fu")
  )

  out[.t_n == 0, t := NA_real_]
  out[.fu_n == 0, fu := NA_real_]
  out[is.nan(yield_c), yield_c := NA_real_]
  out[, c(".t_n", ".fu_n") := NULL]
  if (isTRUE(ctx$has_legacy)) {
    out <- .prod_attach_legacy_col(out, map = ctx$map)
  }
  whep_carry_access(out, df)
}

.add_global_yields <- function(df) {
  dt <- data.table::setDT(as.list(df))

  global <- dt[,
    .(
      t = sum(t, na.rm = TRUE),
      fu = sum(fu, na.rm = TRUE)
    ),
    by = c("year", "item_prod_code", "live_anim_code", "unit")
  ]

  global[, yield_glo := t / fu]
  global[
    yield_glo == 0 | is.infinite(yield_glo) | is.nan(yield_glo),
    yield_glo := NA_real_
  ]

  global <- .fill_linear_dt(
    global,
    yield_glo,
    time_col = year,
    .by = c("item_prod_code", "live_anim_code", "unit"),
    .copy = FALSE
  )
  if (!data.table::is.data.table(global)) {
    data.table::setDT(global)
  }
  glob_by <- c("year", "item_prod_code", "live_anim_code", "unit")
  hit_g <- .bc_typed_match(dt, global, glob_by)
  data.table::set(dt, j = "yield_glo", value = global[["yield_glo"]][hit_g])
  dt
}

.compute_cbs_ratios <- function(df, .copy = TRUE) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = .copy)
  dt_in <- ctx$dt
  data.table::setalloccol(dt_in)
  dt_in[, prod_cbs_ratio := t / t_cbs]
  dt_in[!is.finite(prod_cbs_ratio), prod_cbs_ratio := NA_real_]
  by_cbs <- c("year", "polity_code", "item_cbs_code")
  agg <- dt_in[,
    .(
      prod_cbs_count = .N,
      .bp_sum_t = sum(t, na.rm = TRUE),
      .bp_tcbs1 = data.table::first(t_cbs)
    ),
    by = by_cbs
  ]
  agg[, sumprod_cbs_ratio := .bp_sum_t / .bp_tcbs1]
  dt_in[
    agg,
    `:=`(
      prod_cbs_count = i.prod_cbs_count,
      sumprod_cbs_ratio = i.sumprod_cbs_ratio
    ),
    on = by_cbs
  ]
  rm(agg)

  dt <- .collapse_cbs_ratio_rows(dt_in)
  rm(dt_in)
  out <- .fill_linear_dt(
    dt,
    prod_cbs_ratio,
    time_col = year,
    .by = c(
      "polity_code",
      "item_prod",
      "item_prod_code",
      "item_cbs",
      "item_cbs_code",
      "live_anim",
      "live_anim_code",
      "unit",
      "group"
    ),
    .copy = FALSE
  )
  if (isTRUE(ctx$has_legacy)) {
    out <- .prod_attach_legacy_col(out, map = ctx$map)
  }
  whep_carry_access(out, df)
}

.collapse_cbs_ratio_rows <- function(df) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt

  # `t` and `fu` keep a missing value missing, as in `.collapse_yield_rows()`:
  # `.impute_missing_values()` keys every imputation on `is.na(t)` and
  # `is.na(fu)`, so a bare `sum(na.rm = TRUE)` turning an all-NA group into 0
  # disabled it and dropped the row as `t2 == 0` (whep#1436).
  dt[, `:=`(
    .t_ok = as.double(!is.na(t)),
    .fu_ok = as.double(!is.na(fu)),
    .tcbs_ok = as.double(!is.na(t_cbs))
  )]

  # Key with `year` last so the immediate `.fill_linear_dt()` reuses the sort.
  by_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "live_anim",
    "live_anim_code",
    "unit",
    "group",
    "year"
  )

  out <- .bp_gforce_collapse(
    dt,
    by_cols = by_cols,
    num_exprs = list(
      t = quote(sum(t, na.rm = TRUE)),
      .t_n = quote(sum(.t_ok)),
      fu = quote(sum(fu, na.rm = TRUE)),
      .fu_n = quote(sum(.fu_ok)),
      yield_c = quote(mean(yield_c, na.rm = TRUE)),
      yield_glo = quote(mean(yield_glo, na.rm = TRUE)),
      t_cbs = quote(sum(t_cbs, na.rm = TRUE)),
      .tcbs_n = quote(sum(.tcbs_ok)),
      prod_cbs_ratio = quote(mean(prod_cbs_ratio, na.rm = TRUE)),
      prod_cbs_count = quote(mean(prod_cbs_count, na.rm = TRUE)),
      sumprod_cbs_ratio = quote(mean(sumprod_cbs_ratio, na.rm = TRUE))
    ),
    char_cols = c("source", "Multi_type", "source_yield_c"),
    flag_cols = c("flag_t", "flag_fu")
  )

  out[.t_n == 0, t := NA_real_]
  out[.fu_n == 0, fu := NA_real_]
  out[.tcbs_n == 0, t_cbs := NA_real_]
  out[is.nan(yield_c), yield_c := NA_real_]
  out[is.nan(yield_glo), yield_glo := NA_real_]
  out[is.nan(prod_cbs_ratio), prod_cbs_ratio := NA_real_]
  out[is.nan(sumprod_cbs_ratio), sumprod_cbs_ratio := NA_real_]
  out[, c(".t_n", ".fu_n", ".tcbs_n") := NULL]
  if (".backcast_sd_log" %in% names(dt)) {
    sd_v <- as.numeric(dt[[".backcast_sd_log"]])
    if (any(is.finite(sd_v))) {
      j_sd <- call(
        "list",
        .backcast_sd_log = call(
          "mean",
          as.name(".backcast_sd_log"),
          na.rm = TRUE
        )
      )
      sd_agg <- dt[is.finite(sd_v), eval(j_sd), by = by_cols]
      hit_sd <- .bc_typed_match(out, sd_agg, by_cols)
      data.table::set(
        out,
        j = ".backcast_sd_log",
        value = sd_agg[[".backcast_sd_log"]][hit_sd]
      )
    } else {
      data.table::set(
        out,
        j = ".backcast_sd_log",
        value = rep(NA_real_, nrow(out))
      )
    }
  }
  if (isTRUE(ctx$has_legacy)) {
    out <- .prod_attach_legacy_col(out, map = ctx$map)
  }
  whep_carry_access(out, df)
}

.impute_missing_values <- function(df, .copy = TRUE) {
  dt <- if (data.table::is.data.table(df)) {
    if (isTRUE(.copy)) {
      data.table::copy(df)
    } else {
      data.table::setDT(as.list(df))
    }
  } else {
    data.table::setDT(as.list(df))
  }
  if (!"flag_t" %in% names(dt)) {
    dt[, flag_t := NA_character_]
  } else if (!isTRUE(.copy)) {
    data.table::set(dt, j = "flag_t", value = data.table::copy(dt[["flag_t"]]))
  }
  if (!"flag_fu" %in% names(dt)) {
    dt[, flag_fu := NA_character_]
  } else if (!isTRUE(.copy)) {
    data.table::set(
      dt,
      j = "flag_fu",
      value = data.table::copy(dt[["flag_fu"]])
    )
  }
  yc <- as.numeric(dt$yield_c)
  yg <- as.numeric(dt$yield_glo)
  t_val <- as.numeric(dt$t)
  fu_val <- as.numeric(dt$fu)
  tcbs_val <- as.numeric(dt$t_cbs)
  ratio_val <- as.numeric(dt$prod_cbs_ratio)
  sum_ratio <- as.numeric(dt$sumprod_cbs_ratio)
  yield_val <- data.table::fifelse(!is.na(yc), yc, yg)
  dt[, yield := yield_val]
  fu_y <- fu_val * yield_val
  no_mt <- if ("Multi_type" %in% names(dt)) {
    is.na(dt[["Multi_type"]])
  } else {
    rep(TRUE, nrow(dt))
  }
  use_cbs <- is.na(fu_y) &
    !is.na(sum_ratio) &
    sum_ratio < 0.9 &
    no_mt
  t2_val <- data.table::fifelse(
    is.na(t_val),
    data.table::fifelse(use_cbs, tcbs_val * ratio_val, fu_y),
    t_val
  )
  dt[, `:=`(
    t2 = t2_val,
    fu2 = data.table::fifelse(is.na(fu_val), t2_val / yield_val, fu_val)
  )]
  # Keep FAOSTAT_prod only when tonnage was observed (whep#1436).
  src_yc <- dt$source_yield_c
  dt[,
    source := data.table::fcase(
      !is.na(source) & (!is.na(t_val) | source != "FAOSTAT_prod") ,
      as.character(source)                                        ,
      !is.na(t_val)                                               ,
      "FAOSTAT_prod"                                              ,
      !is.na(fu_y) & !is.na(src_yc) & src_yc != "Original"        ,
      paste0("imputed_yield:", src_yc)                            ,
      !is.na(fu_y)                                                ,
      "imputed_yield"                                             ,
      !is.na(sum_ratio) & sum_ratio < 0.9 & no_mt                 ,
      "imputed_cbs_ratio"                                         ,
      default = "imputed_yield"
    )
  ]
  dt[is.na(t_val), flag_t := NA_character_]
  dt[is.na(fu_val), flag_fu := NA_character_]
  keep <- !(is.na(dt$group) |
    dt$group == "Crop products" |
    (dt$group == "Livestock products" & !is.na(dt$unit) & dt$unit == "t_ha") |
    !is.finite(dt$t2) |
    dt$t2 == 0)
  dt <- dt[keep]
  dt[, remove := NA_character_]
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(dt), df)
}

# -- Assembly ------------------------------------------------------------------

# `items` is an argument only so a test can build the "live animal with no
# `items_full` row" case by hand: since whep#1107 no curated live animal is in
# that class, and a `whep::` data read cannot be mocked.
.assemble_production_raw <- function(
  yield_all,
  stocks = NULL,
  items = whep::items_full
) {
  cli::cli_progress_step("Assembling production")

  yield_all <- yield_all |>
    .ensure_fao_flag("flag_t") |>
    .ensure_fao_flag("flag_fu")
  if (!rlang::has_name(yield_all, "t")) {
    cli::cli_abort(
      "{.arg yield_all} must carry the reported tonnage column {.field t}."
    )
  }

  ctx <- .prod_enter_polity(yield_all, drop_legacy = TRUE, .copy = FALSE)
  ya <- ctx$dt
  ha_dt <- ya[
    unit == "t_ha",
    .(
      year,
      area,
      polity_code,
      item_prod,
      item_prod_code,
      live_anim,
      live_anim_code,
      unit = "ha",
      source,
      value = fu2,
      fao_flag = flag_fu
    )
  ]
  tonnes_dt <- ya[
    unit %in% c("t_ha", "t_head"),
    .(
      year,
      area,
      polity_code,
      item_prod,
      item_prod_code,
      live_anim,
      live_anim_code,
      unit = "t",
      source,
      value = t2,
      fao_flag = flag_t
    )
  ]
  herdless_dt <- data.table::setDT(as.list(.herdless_tonnes(ya)))
  yield_dt <- ya[, .(
    year,
    area,
    polity_code,
    item_prod,
    item_prod_code,
    live_anim,
    live_anim_code,
    unit,
    source,
    value = yield,
    fao_flag = NA_character_
  )]

  live_anim_dt <- ya[
    unit %in% c("t_LU", "t_head") & !is.na(t),
    .(
      value = mean(fu2, na.rm = TRUE),
      source = data.table::first(source)
    ),
    by = c("year", "area", "polity_code", "live_anim_code", "unit")
  ]
  live_anim_dt <- live_anim_dt[is.finite(value) & value != 0]
  live_anim_dt[, `:=`(
    fao_flag = NA_character_,
    unit = data.table::fifelse(unit == "t_LU", "LU", "heads")
  )]
  data.table::setnames(live_anim_dt, "live_anim_code", "item_prod_code")
  data.table::setDF(live_anim_dt)
  attr(live_anim_dt, ".internal.selfref") <- NULL
  stocks_pol <- if (!is.null(stocks) && nrow(stocks) > 0L) {
    .prod_enter_polity(stocks, drop_legacy = TRUE, .copy = FALSE)$dt
  } else {
    stocks
  }
  live_anim_df <- tibble::as_tibble(live_anim_dt) |>
    .name_live_anim(items) |>
    .restore_unproduced_stocks(stocks_pol, items)

  main_dt <- data.table::rbindlist(
    list(ha_dt, tonnes_dt, herdless_dt, yield_dt),
    use.names = TRUE,
    fill = TRUE
  )
  rm(ha_dt, tonnes_dt, herdless_dt, yield_dt)
  ip_dt <- data.table::setDT(as.list(whep::items_prim))[,
    .(item_prod, item_prod_code, item_cbs, item_cbs_code)
  ]
  ip_ok <- ip_dt[!is.na(ip_dt[["item_prod_code"]])]
  if (
    !anyNA(main_dt[["item_prod_code"]]) &&
      anyDuplicated(ip_ok[["item_prod_code"]]) == 0L
  ) {
    idx_ip <- data.table::chmatch(
      as.character(main_dt[["item_prod_code"]]),
      as.character(ip_ok[["item_prod_code"]])
    )
    data.table::set(
      main_dt,
      j = "item_prod",
      value = ip_ok[["item_prod"]][idx_ip]
    )
    data.table::set(
      main_dt,
      j = "item_cbs",
      value = ip_ok[["item_cbs"]][idx_ip]
    )
    data.table::set(
      main_dt,
      j = "item_cbs_code",
      value = ip_ok[["item_cbs_code"]][idx_ip]
    )
    data.table::setcolorder(
      main_dt,
      c(
        "item_prod_code",
        setdiff(
          names(main_dt),
          c("item_prod_code", "item_prod", "item_cbs", "item_cbs_code")
        ),
        "item_prod",
        "item_cbs",
        "item_cbs_code"
      )
    )
  } else {
    main_dt[, item_prod := NULL]
    main_dt <- merge(
      main_dt,
      ip_dt,
      by = "item_prod_code",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  main_dt <- main_dt[is.finite(value) & value != 0]

  out <- data.table::rbindlist(
    list(main_dt, data.table::setDT(as.list(live_anim_df))),
    use.names = TRUE,
    fill = TRUE
  )
  rm(main_dt, live_anim_df)
  out[,
    unit := data.table::fifelse(unit == "t", "tonnes", as.character(unit))
  ]
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  res <- whep_carry_access(tibble::as_tibble(out), yield_all, stocks)
  .prod_exit_polity(res, ctx, keep_polity = TRUE)
}

.herdless_tonnes <- function(yield_all) {
  ctx <- .prod_enter_polity(yield_all, drop_legacy = TRUE, .copy = FALSE)
  ya <- ctx$dt
  cand_i <- which(
    is.na(ya[["unit"]]) & !is.na(ya[["live_anim_code"]]) & !is.na(ya[["t"]])
  )
  if (length(cand_i) == 0L) {
    out <- tibble::tibble(
      year = ya[["year"]][0L],
      area = character(0L),
      polity_code = character(0L),
      item_prod = character(0L),
      item_prod_code = as.character(ya[["item_prod_code"]])[0L],
      live_anim = character(0L),
      live_anim_code = as.character(ya[["live_anim_code"]])[0L],
      unit = character(0L),
      source = character(0L),
      value = numeric(0L),
      fao_flag = character(0L)
    )
    return(.prod_exit_polity(
      whep_carry_access(out, yield_all),
      ctx,
      keep_polity = TRUE
    ))
  }
  cand <- ya[cand_i]
  car_i <- which(ya[["unit"]] %in% c("t_LU", "t_head"))
  if (length(car_i) > 0L) {
    key3 <- c("year", "polity_code", "item_prod_code")
    carried <- data.table::setDT(lapply(as.list(ya)[key3], `[`, car_i))
    hit_c <- .bc_typed_match(cand, carried, key3)
    cand <- cand[is.na(hit_c)]
  }
  n_c <- nrow(cand)
  out_dt <- data.table::data.table(
    year = cand[["year"]],
    area = cand[["area"]],
    polity_code = cand[["polity_code"]],
    item_prod = cand[["item_prod"]],
    item_prod_code = cand[["item_prod_code"]],
    live_anim = cand[["live_anim"]],
    live_anim_code = cand[["live_anim_code"]],
    unit = rep("t", n_c),
    source = cand[["source"]],
    value = cand[["t"]],
    fao_flag = cand[["flag_t"]]
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(out_dt), yield_all)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

# Give a live-animal count row its CBS identity. `items_full` keys on the CBS
# item, and a live animal's `item_prod_code` is that same code as a string.
.name_live_anim <- function(df, items) {
  df |>
    dplyr::left_join(
      items |>
        dplyr::select(item_cbs, item_cbs_code) |>
        dplyr::mutate(item_prod_code = as.character(item_cbs_code)),
      by = "item_prod_code"
    ) |>
    dplyr::mutate(item_prod = item_cbs)
}

.restore_unproduced_stocks <- function(live_anim_df, stocks, items) {
  if (is.null(stocks) || nrow(stocks) == 0L) {
    return(live_anim_df)
  }
  ctx_l <- .prod_enter_polity(live_anim_df, drop_legacy = TRUE, .copy = FALSE)
  la_dt <- ctx_l$dt
  eligible <- .eligible_stock_rows(stocks)
  named <- .report_unnamed_live_anim(eligible, items)
  n_dt <- data.table::setDT(as.list(named))
  if (nrow(n_dt) > 0L && nrow(la_dt) > 0L) {
    hit <- .bc_typed_match(
      n_dt,
      la_dt,
      c("year", "polity_code", "item_prod_code", "unit")
    )
    n_dt <- n_dt[is.na(hit)]
  }
  out_dt <- data.table::rbindlist(
    list(la_dt, n_dt),
    use.names = TRUE,
    fill = TRUE
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(out_dt), live_anim_df, stocks)
  .prod_exit_polity(out, ctx_l, keep_polity = TRUE)
}

.eligible_stock_rows <- function(stocks) {
  live_codes <- as.character(whep::animals_codes[["item_cbs_code"]])
  ctx <- .prod_enter_polity(stocks, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  ipc_chr <- as.character(dt[["item_prod_code"]])
  val_v <- dt[["value"]]
  keep_i <- which(
    dt[["unit"]] %in%
      c("LU", "heads") &
      ipc_chr %in% live_codes &
      is.finite(val_v) &
      val_v != 0
  )
  if (length(keep_i) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = dt[["year"]][0L],
        polity_code = character(0L),
        item_prod_code = dt[["item_prod_code"]][0L],
        unit = character(0L),
        area = character(0L),
        value = numeric(0L),
        source = character(0L),
        fao_flag = character(0L)
      ),
      stocks
    ))
  }
  sub <- data.table::data.table(
    year = dt[["year"]][keep_i],
    polity_code = dt[["polity_code"]][keep_i],
    item_prod_code = dt[["item_prod_code"]][keep_i],
    unit = dt[["unit"]][keep_i],
    area = dt[["area"]][keep_i],
    value = as.double(val_v[keep_i]),
    source = dt[["source"]][keep_i]
  )
  agg <- sub[,
    .(
      area = area[1L],
      value = sum(value, na.rm = TRUE),
      source = source[1L]
    ),
    by = c("year", "polity_code", "item_prod_code", "unit")
  ]
  data.table::set(agg, j = "fao_flag", value = rep(NA_character_, nrow(agg)))
  data.table::setDF(agg)
  attr(agg, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(agg), stocks)
}

# A live animal with no `items_full` row has no CBS identity, so it cannot be
# emitted as a production row. Say which one and how much is lost rather than
# dropping it quietly -- a silent drop of exactly this shape is what hid
# whep#1050. FAOSTAT's breeding swine (code 1051, "Hogs") were in this class
# until whep#1107 gave them an `items_full` row; no curated live animal is
# today, so this warning is unreachable on a full build and fires only for a
# future animal added to `animals_codes` and not to `items_full`.
.report_unnamed_live_anim <- function(eligible, items) {
  named <- .name_live_anim(eligible, items)
  unnamed <- named |> dplyr::filter(is.na(.data$item_cbs))
  if (nrow(unnamed) > 0L) {
    codes <- sort(unique(unnamed$item_prod_code))
    heads <- round(sum(unnamed$value[unnamed$unit == "heads"], na.rm = TRUE))
    cli::cli_warn(
      c(
        "{cli::qty(length(codes))}Live-animal stock code{?s} {.val {codes}}
         {cli::qty(length(codes))}{?has/have} no {.field items_full} row.",
        i = "Its stock is not emitted: {.val {heads}} head at stake."
      ),
      class = "whep_warn_unnamed_live_anim"
    )
  }
  named |> dplyr::filter(!is.na(.data$item_cbs))
}

.prepare_historical_production <- function(historical_data, years) {
  if (is.null(historical_data)) {
    return(.empty_historical_production())
  }

  raw <- .read_historical_production(historical_data)
  acc <- whep_carry_access(tibble::tibble(), historical_data, raw)
  if (nrow(raw) == 0L) {
    return(whep_carry_access(.empty_historical_production(), acc))
  }

  required <- c("year", "item_prod_code", "unit", "value")
  missing <- setdiff(required, names(raw))
  has_polity <- any(c("polity_code", "reporting_polity_code") %in% names(raw))
  has_legacy <- any(c("area_code", "polity_area_code") %in% names(raw))
  if (length(missing) > 0L || (!has_polity && !has_legacy)) {
    cli::cli_abort(
      c(
        "{.arg historical_data} is missing required columns.",
        "x" = paste0(
          "Required columns: {.field {required}} and one of ",
          "{.field polity_code}, {.field reporting_polity_code}, ",
          "{.field area_code}, or {.field polity_area_code}."
        ),
        if (length(missing) > 0L) {
          c("x" = "Missing: {.field {missing}}.")
        }
      )
    )
  }

  raw <- tibble::as_tibble(raw)
  n_in <- nrow(raw)
  legacy_vals <- if (has_legacy) {
    .coalesce_historical_cols(raw, c("area_code", "polity_area_code"))
  } else {
    rep(NA_character_, nrow(raw))
  }
  if (has_legacy) {
    .check_historical_identity(raw, legacy_vals, years)
  }
  polity_vals <- .coalesce_historical_cols(
    raw,
    c("polity_code", "reporting_polity_code")
  )
  item_prod <- .coalesce_historical_cols(
    raw,
    c("item_prod", "item_prod_name")
  )
  item_cbs <- .coalesce_historical_cols(
    raw,
    c("item_cbs", "item_cbs_name")
  )
  source <- .coalesce_historical_cols(raw, c("source", "raw_source"))
  source <- dplyr::if_else(is.na(source) | source == "", "unknown", source)
  source <- dplyr::if_else(
    stringr::str_starts(source, "historical_"),
    source,
    paste0("historical_", source)
  )

  dt <- data.table::data.table(
    year = suppressWarnings(as.integer(raw$year)),
    polity_code = as.character(polity_vals),
    area = .coalesce_historical_cols(
      raw,
      c("area", "area_name", "reporting_polity_name", "raw_country")
    ),
    item_prod = item_prod,
    item_prod_code = .normalise_historical_code(raw$item_prod_code),
    item_cbs = item_cbs,
    item_cbs_code = if ("item_cbs_code" %in% names(raw)) {
      suppressWarnings(as.integer(as.numeric(raw$item_cbs_code)))
    } else {
      NA_integer_
    },
    live_anim = .coalesce_historical_cols(
      raw,
      c("live_anim", "live_anim_name")
    ),
    live_anim_code = if ("live_anim_code" %in% names(raw)) {
      .normalise_historical_code(raw$live_anim_code)
    } else {
      NA_character_
    },
    unit = as.character(raw$unit),
    value = suppressWarnings(as.numeric(raw$value)),
    source = source
  )
  if (has_legacy) {
    dt[, area_code := suppressWarnings(as.integer(as.numeric(legacy_vals)))]
    .report_historical_no_area(raw, dt[["area_code"]], dt$year, years)
  }
  dt <- dt[
    year %in%
      years &
      !is.na(item_prod_code) &
      item_prod_code != "" &
      !is.na(unit) &
      unit != "" &
      !is.na(value) &
      is.finite(value)
  ]
  if (has_legacy) {
    dt <- dt[!is.na(area_code)]
  } else {
    dt <- dt[!is.na(polity_code) & nzchar(trimws(polity_code))]
  }
  if (nrow(dt) == 0L) {
    return(whep_carry_access(
      .empty_historical_production(include_legacy = has_legacy),
      acc
    ))
  }

  if (has_legacy) {
    area_lookup <- .current_area_lookup(include_unmapped = TRUE)
    area_lookup <- unique(
      area_lookup[
        !is.na(area_code),
        .(
          area_code = as.integer(area_code),
          area_lookup = area_name
        )
      ],
      by = "area_code"
    )
    dt <- merge(dt, area_lookup, by = "area_code", all.x = TRUE, sort = FALSE)
    dt[, area := data.table::fcoalesce(area_lookup, area)]
    dt[, area_lookup := NULL]
    need_pol <- is.na(dt$polity_code) | !nzchar(trimws(dt$polity_code))
    if (any(need_pol)) {
      dt[
        need_pol,
        polity_code := .prod_resolve_polity_vec(
          area_code,
          year
        )
      ]
    }
  } else {
    need_lbl <- is.na(dt$area) | !nzchar(trimws(dt$area))
    if (any(need_lbl)) {
      dt[need_lbl, area := .prod_polity_display_name(polity_code)]
    }
  }

  item_lookup <- data.table::as.data.table(whep::items_prod_full)[,
    .(
      item_prod_code = as.character(item_prod_code),
      item_cbs_code = suppressWarnings(as.integer(as.numeric(item_cbs_code))),
      item_prod_lookup = item_prod,
      item_cbs_lookup = item_cbs,
      live_anim_lookup = live_anim,
      live_anim_code_lookup = .normalise_historical_code(live_anim_code)
    )
  ]
  item_lookup_both <- unique(
    item_lookup[!is.na(item_cbs_code)],
    by = c("item_prod_code", "item_cbs_code")
  )
  item_lookup_prod <- unique(
    item_lookup[,
      .(
        item_prod_code,
        item_prod_lookup_prod = item_prod_lookup,
        item_cbs_code_lookup_prod = item_cbs_code,
        item_cbs_lookup_prod = item_cbs_lookup,
        live_anim_lookup_prod = live_anim_lookup,
        live_anim_code_lookup_prod = live_anim_code_lookup
      )
    ],
    by = "item_prod_code"
  )
  dt <- merge(
    dt,
    item_lookup_both,
    by = c("item_prod_code", "item_cbs_code"),
    all.x = TRUE,
    sort = FALSE
  )
  dt <- merge(
    dt,
    item_lookup_prod,
    by = "item_prod_code",
    all.x = TRUE,
    sort = FALSE
  )
  dt[, `:=`(
    item_prod = data.table::fcoalesce(
      item_prod_lookup,
      item_prod_lookup_prod,
      item_prod
    ),
    item_cbs_code = data.table::fcoalesce(
      item_cbs_code,
      item_cbs_code_lookup_prod
    ),
    item_cbs = data.table::fcoalesce(
      item_cbs_lookup,
      item_cbs_lookup_prod,
      item_cbs
    ),
    live_anim = data.table::fcoalesce(
      live_anim_lookup,
      live_anim_lookup_prod,
      live_anim
    ),
    live_anim_code = data.table::fcoalesce(
      live_anim_code,
      live_anim_code_lookup,
      live_anim_code_lookup_prod
    )
  )]
  lookup_cols <- grep("_lookup", names(dt), value = TRUE)
  dt[, (lookup_cols) := NULL]
  dt <- dt[
    !is.na(polity_code) &
      !is.na(area) &
      !is.na(item_prod) &
      !is.na(item_cbs) &
      !is.na(item_cbs_code)
  ]
  if (nrow(dt) == 0L) {
    return(whep_carry_access(
      .empty_historical_production(include_legacy = has_legacy),
      acc
    ))
  }

  key_cols <- c(
    "year",
    "polity_code",
    "area",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "live_anim",
    "live_anim_code",
    "unit"
  )
  out <- dt[,
    .(
      value = mean(value, na.rm = TRUE),
      source = .best_prod_source(source)
    ),
    by = key_cols
  ]
  if (has_legacy) {
    leg_map <- unique(
      dt[, .(polity_code, area_code)],
      by = "polity_code"
    )
    out[,
      area_code := leg_map$area_code[match(
        polity_code,
        leg_map$polity_code
      )]
    ]
  }
  out <- out[!is.nan(value)]
  if (nrow(out) < n_in) {
    cli::cli_alert_info(
      "Kept {nrow(out)} of {n_in} harmonized historical production row{?s} after year/schema filtering and duplicate collapse"
    )
  }

  cols_out <- .historical_production_cols(include_legacy = has_legacy)
  res_dt <- out[, cols_out, with = FALSE]
  data.table::setDF(res_dt)
  attr(res_dt, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(res_dt), acc)
}

.read_historical_production <- function(historical_data) {
  if (inherits(historical_data, "data.frame")) {
    return(whep_carry_access(
      tibble::as_tibble(historical_data),
      historical_data
    ))
  }

  if (!is.character(historical_data) || length(historical_data) != 1L) {
    cli::cli_abort(
      "{.arg historical_data} must be {.code NULL}, a data frame, or a single file path."
    )
  }

  path <- path.expand(historical_data)
  if (!file.exists(path)) {
    cli::cli_abort("{.file {path}} does not exist.")
  }

  ext <- tolower(tools::file_ext(path))
  if (identical(ext, "parquet")) {
    return(tibble::as_tibble(nanoparquet::read_parquet(path)))
  }
  if (identical(ext, "csv")) {
    return(readr::read_csv(path, show_col_types = FALSE))
  }

  cli::cli_abort(
    "{.arg historical_data} path must be a {.file .parquet} or {.file .csv} file."
  )
}

# A source identity describes its reporting footprint. Numeric area keys must
# not silently replace it (whep#1645). This checks compatibility with the
# consumer's authority and backcast convention, not historical boundary truth.
# Rows without an area retain the separate reported-skip contract below.
.check_historical_identity <- function(raw, area_code, years) {
  keys <- .historical_identity_keys(raw, area_code) |>
    dplyr::filter(
      .data$year %in% years,
      !is.na(.data$area_code),
      !is.na(.data$source_polity),
      .data$source_polity != ""
    ) |>
    dplyr::distinct()
  if (nrow(keys) == 0L) {
    return(invisible(NULL))
  }
  resolved <- add_polity_code(keys)
  conflict <- is.na(resolved$polity_code) |
    resolved$source_polity != resolved$polity_code
  if (any(conflict)) {
    cli::cli_abort(
      c(
        "Historical source identity conflicts with the consumer polity.",
        "i" = "Check the reporting footprint and year; do not relabel a
          whole territory as one component."
      ),
      class = "whep_error_historical_identity",
      conflicts = resolved[conflict, ]
    )
  }
  invisible(NULL)
}

.historical_identity_keys <- function(raw, area_code) {
  columns <- intersect(c("reporting_polity_code", "polity_code"), names(raw))
  if (length(columns) == 0L) {
    return(tibble::tibble(
      year = integer(),
      area_code = integer(),
      identity_column = character(),
      source_polity = character()
    ))
  }
  raw |>
    dplyr::select(dplyr::all_of(columns)) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    dplyr::bind_cols(tibble::tibble(
      year = suppressWarnings(as.integer(raw$year)),
      area_code = suppressWarnings(as.integer(as.numeric(area_code)))
    )) |>
    tidyr::pivot_longer(
      dplyr::all_of(columns),
      names_to = "identity_column",
      values_to = "source_polity"
    ) |>
    dplyr::mutate(source_polity = stringr::str_trim(.data$source_polity))
}

.empty_historical_production <- function(include_legacy = TRUE) {
  out <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    area = character(),
    item_prod = character(),
    item_prod_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    live_anim = character(),
    live_anim_code = character(),
    unit = character(),
    value = double(),
    source = character()
  )
  if (isTRUE(include_legacy)) {
    out[["area_code"]] <- integer()
    out <- dplyr::relocate(out, "area_code", .after = "area")
  }
  out
}

.historical_production_cols <- function(include_legacy = TRUE) {
  legacy <- if (isTRUE(include_legacy)) "area_code" else character()
  c(
    "year",
    "polity_code",
    "area",
    legacy,
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "live_anim",
    "live_anim_code",
    "unit",
    "value",
    "source"
  )
}

# whep#1489: whep-polities publishes a polity with no FAOSTAT reporting area
# (a colonial federation, a predecessor state, a subnational unit: Tanganyika
# 1922-1964, French Equatorial Africa, Java and Madura) with `area_code` NA.
# Such rows are skipped, deliberately NOT routed to Rest-of-World bucket 999:
# each of those territories lies within one or more areas WHEP models in its
# own right (all 86 in the 2026-10-08 build do), so booking it in 999 too
# would count the land twice, and 999 is kept for territories that report
# nothing (see `.unfold_rest_of_world()`, issue 459). The skip is reported so
# the rows are not lost silently.
.report_historical_no_area <- function(raw, area_code, year, years) {
  no_area <- is.na(area_code) & year %in% years
  n <- sum(no_area)
  if (n == 0L) {
    return(invisible(NULL))
  }
  polities <- .coalesce_historical_cols(
    raw,
    c("polity_code", "reporting_polity_code", "area", "raw_country")
  )[no_area] |>
    unique() |>
    sort()
  cli::cli_inform(
    c(
      "i" = "Skipped {n} harmonized historical row{?s} with no
        {.field area_code}: {cli::qty(length(polities))}polit{?y/ies}
        {.val {polities}}.",
      " " = "Each lies within one or more areas WHEP models itself, so it is
        not booked to Rest of World (999)."
    ),
    class = "whep_inform_historical_no_area"
  )
  invisible(NULL)
}

.coalesce_historical_cols <- function(df, cols) {
  present <- intersect(cols, names(df))
  if (length(present) == 0L) {
    return(rep(NA_character_, nrow(df)))
  }
  vals <- lapply(present, \(col) as.character(df[[col]]))
  out <- vals[[1L]]
  if (length(vals) > 1L) {
    for (val in vals[-1L]) {
      out <- dplyr::coalesce(out, val)
    }
  }
  out
}

.normalise_historical_code <- function(x) {
  x_chr <- stringr::str_squish(as.character(x))
  x_num <- suppressWarnings(as.integer(as.numeric(x_chr)))
  dplyr::if_else(!is.na(x_num), as.character(x_num), x_chr)
}

.filter_dissolved_countries <- function(df) {
  force(df)
  cli::cli_progress_step("Filtering dissolved countries")
  dt <- .prod_ensure_polity(
    if (data.table::is.data.table(df)) df else data.table::setDT(as.list(df)),
    fallback_retired = TRUE,
    .copy = FALSE
  )
  pc <- dt[["polity_code"]]
  if (length(pc) == 0L) {
    return(df)
  }
  watch_pols <- c(
    "F51-1947-1993",
    "CZE-1993-2025",
    "SVK-1993-2025",
    "LTU-1991-2025",
    "LVA-1991-2025",
    "EST-1991-2025",
    "SVN-1992-2025",
    "HRV-1992-2025",
    "BLX-1850-1999",
    "BEL-1831-2025",
    "LUX-1839-2025"
  )
  u_pc <- unique(pc)
  if (!any(u_pc %in% watch_pols)) {
    return(df)
  }
  yr <- dt[["year"]]
  drop <- (!is.na(pc) & !is.na(yr)) &
    ((pc == "F51-1947-1993" & yr > 1992) |
      (pc %in% c("CZE-1993-2025", "SVK-1993-2025") & yr < 1993) |
      (pc %in%
        c(
          "LTU-1991-2025",
          "LVA-1991-2025",
          "EST-1991-2025",
          "SVN-1992-2025",
          "HRV-1992-2025"
        ) &
        yr < 1992) |
      (pc == "BLX-1850-1999" & yr > 1999) |
      (pc %in% c("BEL-1831-2025", "LUX-1839-2025") & yr < 2000))
  if (!any(drop)) {
    return(df)
  }
  keep <- !drop
  if (data.table::is.data.table(df)) {
    return(df[keep])
  }
  df[keep, , drop = FALSE]
}

# -- Post-processing corrections (used by .fix_production) --------------------

#' Correct tea fresh-leaf weight to made-tea weight (final format)
#' @details FAOSTAT reports tea in fresh-leaf weight. Made-tea weight is
#'   fresh / 4.37. Applied to `tonnes` and yield units for "Tea leaves"
#'   from 1991 onward.
#' @keywords internal
#' @noRd
.correct_tea_final <- function(df) {
  force(df)
  cli::cli_progress_step("Correcting tea weights")
  tea_units <- c("tonnes", "t_ha", "t_head", "t_LU")
  cond <- !is.na(df[["item_prod"]]) &
    df[["item_prod"]] == "Tea leaves" &
    df[["year"]] > 1990 &
    df[["unit"]] %in% tea_units
  hit <- which(cond)
  na_hit <- which(is.na(cond))
  if (length(hit) == 0L && length(na_hit) == 0L) {
    return(df)
  }
  vals <- df[["value"]]
  if (length(hit) > 0L) {
    vals[hit] <- vals[hit] / 4.37
  }
  if (length(na_hit) > 0L) {
    vals[na_hit] <- NA_real_
  }
  if (data.table::is.data.table(df)) {
    out <- data.table::setDT(as.list(df))
    data.table::set(out, j = "value", value = vals)
    return(out)
  }
  out <- df
  out[["value"]] <- vals
  out
}

#' Convert paddy rice production to milled-equivalent rice
#' @details FAOSTAT crop production reports rice as paddy rice. WHEP's CBS rice
#'   item is compared against FABIO's milled-equivalent rice, so paddy-based
#'   production tonnes and `t_ha` yields are multiplied by the extraction rate.
#'   Hectares are left unchanged. Rows imputed from CBS production are skipped
#'   because the CBS harmonizer already converts rice to milled equivalent.
#' @keywords internal
#' @noRd
.fix_rice_milled_equiv <- function(
  df,
  extraction_rate = .rice_milled_extraction_rate()
) {
  force(df)
  cli::cli_progress_step("Converting rice to milled equivalent")
  rice_units <- c("tonnes", "t_ha")
  ipc <- df[["item_prod_code"]]
  is_rice_prod <- !is.na(ipc) &
    (if (is.character(ipc)) ipc == "27" else ipc == 27)
  cand <- which(
    !is.na(df[["item_cbs_code"]]) &
      df[["item_cbs_code"]] == 2807L &
      is_rice_prod &
      df[["unit"]] %in% rice_units
  )
  if (length(cand) == 0L) {
    return(df)
  }
  # #778: one definition of "this source reports paddy", shared with the
  # CBS historical ingest so both pipelines cannot drift apart.
  is_paddy <- .rice_source_is_paddy(df[["source"]][cand])
  hit <- cand[is_paddy]
  if (length(hit) == 0L) {
    return(df)
  }
  vals <- df[["value"]]
  vals[hit] <- vals[hit] * extraction_rate
  if (data.table::is.data.table(df)) {
    out <- data.table::setDT(as.list(df))
    data.table::set(out, j = "value", value = vals)
    return(out)
  }
  out <- df
  out[["value"]] <- vals
  out
}

# -- Historical extension -----------------------------------------------------

.extend_historical <- function(
  primary_raw2,
  years_df,
  land_areas,
  federation_land = "none",
  land_wide = NULL,
  meat_nes_backcast = "agriland",
  backcast_method = "legacy",
  pop_wide = NULL
) {
  cli::cli_progress_step("Extending historical series")
  acc <- whep_carry_access(
    tibble::tibble(),
    primary_raw2,
    land_areas,
    land_wide,
    pop_wide
  )

  ctx_p <- .prod_enter_polity(primary_raw2, drop_legacy = TRUE)
  land_has_key <- any(c("polity_code", "area_code") %in% names(land_areas))
  area_key <- if (land_has_key) "polity_code" else "area"
  if (land_has_key) {
    land_areas <- .prod_ensure_polity(land_areas)
  }

  # The pipeline records which land method produced a back-cast row in `source`,
  # the column that already carries this series' provenance ("LUH2_cropland",
  # "LUH2_agriland"). A parallel `method_land` column would say the same thing
  # while changing the schema of the default, unchanged path.
  land_label <- if (is.null(land_wide)) "LUH2" else "LUH2_polity"
  if (!is.null(land_wide) && identical(area_key, "polity_code")) {
    land_wide <- tibble::as_tibble(
      .prod_enter_polity(land_wide, drop_legacy = TRUE)$dt
    )
  }
  land_wide <- if (is.null(land_wide)) {
    .land_wide_from_areas(
      .add_federation_land_rows(
        land_areas,
        area_key = area_key,
        federation_land = federation_land
      ),
      area_key = area_key
    )
  } else {
    .add_federation_land_wide(
      land_wide,
      land_areas,
      area_key = area_key,
      federation_land = federation_land
    )
  }

  bridge_years <- tibble::tibble(
    year = .historical_bridge_years(years_df$year)
  )
  pre_in <- tibble::as_tibble(ctx_p$dt) |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        unit %in% c("ha", "t_ha") | (unit == "tonnes" & is.na(live_anim_code)),
        "Cropland",
        "Agriland"
      )
    ) |>
    dplyr::full_join(bridge_years, by = "year")

  filled <- if (identical(backcast_method, "ssm_proxy")) {
    .fill_pre_faostat_ssm(
      pre_in,
      land_wide,
      pop_wide = pop_wide,
      join_keys = c("year", area_key),
      land_label = land_label
    )
  } else {
    .fill_pre_faostat(
      pre_in,
      land_wide,
      join_keys = c("year", area_key),
      land_label = land_label
    )
  }

  out <- filled |>
    dplyr::filter(
      !is.na(area),
      area != "",
      !is.na(unit)
    ) |>
    .drop_meat_nes_backcast(meat_nes_backcast)
  whep_carry_access(.prod_exit_polity(out, ctx_p, keep_polity = TRUE), acc)
}

# Item 1166 "Meat nes" holds marine-mammal meat by FAO's definition ("including
# frog legs, marine mammals, etc.", FAO 1994, Definition and Classification of
# Commodities, ch. 17, p. 92), and in whaling countries its 1961 anchor is
# mostly whale meat (whep#1538), which agricultural land cannot drive. Under
# `"none"` the proxy back-cast rows from both `"legacy"` and `"ssm_proxy"` are
# removed while observed rows keep their own source.
.drop_meat_nes_backcast <- function(
  df,
  meat_nes_backcast = c("agriland", "none")
) {
  meat_nes_backcast <- rlang::arg_match(meat_nes_backcast)
  if (identical(meat_nes_backcast, "agriland")) {
    return(df)
  }
  is_meat_proxy <- .is_meat_nes_proxy_source(df$source)
  df |>
    dplyr::filter(
      !(.data$item_prod_code %in%
        1166L &
        .data$year < 1962L &
        is_meat_proxy)
    )
}

# `NULL` for the default method, which leaves `.extend_historical()` reading the
# `luh2-areas` pin exactly as before; the historical table otherwise. Only the
# back-cast years are measured -- 1962 onward reports its own area and never
# reaches the proxy -- so the expensive gridded read is bounded by the pre-1962
# span the request actually covers.
# Read the published series rather than recomputing it. The table is STATIC --
# it depends only on the LUH2 vintage and the polities snapshot -- and building
# it reads gridded LUH2 once per back-cast year and rasterises ~440 polygons,
# which is tens of minutes. So the pin is the normal path and
# `build_historical_land_areas()` is the generator behind it
# (`data-raw/historical_land_areas.R`).
#
# A year the pin does not carry is NOT silently dropped: the pin covers
# 1850-1961, the whole back-cast span, so a gap means the pin is stale against
# the polities snapshot and the caller should regenerate rather than get a
# quietly shorter series.
#
# A year gap is not the only way the pin goes stale, and it is not the way that
# actually happens: a re-synced polities snapshot leaves the years and the
# buckets untouched and changes the TERRITORY each row was measured on.
# `.warn_stale_hist_land()` checks the pin's own record of that territory
# against the current snapshot, because no total over the pin can (whep#905).
.historical_land_wide <- function(land_method, years) {
  if (land_method != "historical_polity") {
    return(NULL)
  }
  back_cast <- years[years < 1962L]
  if (length(back_cast) == 0L) {
    return(NULL)
  }
  land <- .read_input(
    "historical-land-areas",
    years = back_cast,
    year_col = "year"
  ) |>
    tibble::as_tibble()
  missing <- setdiff(back_cast, unique(land$year))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "The {.val historical-land-areas} pin does not cover
       {length(missing)} requested year{?s}: {.val {utils::head(missing, 5)}}.",
      "i" = "Regenerate it with {.file data-raw/historical_land_areas.R} and
             re-upload; it is static per LUH2 vintage and polities snapshot."
    ))
  }
  .warn_stale_hist_land(land, back_cast)
  if ("area_code" %in% names(land)) {
    land$polity_code <- .prod_resolve_polity_vec(land[["area_code"]], land$year)
  } else if ("polity_code" %in% names(land)) {
    land$polity_code <- .reanchor_hist_land_polity(
      land[["polity_code"]],
      land[["year"]]
    )
  }
  land |>
    dplyr::select("year", "polity_code", "Cropland", "Pasture", "agriland")
}

.hist_land_prefix_area_map <- local({
  cache <- NULL

  function() {
    if (is.null(cache)) {
      cw <- whep::polity_area_crosswalk
      ok <- !is.na(cw[["polity_code"]]) & !is.na(cw[["area_code"]])
      sub <- cw[
        ok,
        c("polity_code", "area_code", "polity_start_year", "polity_end_year"),
        drop = FALSE
      ]
      pref <- sub(
        "-[0-9]{4}-[0-9]{4}$",
        "",
        as.character(sub[["polity_code"]])
      )
      pstart <- as.integer(sub[["polity_start_year"]])
      pend <- as.integer(sub[["polity_end_year"]])
      cov_1961 <- !is.na(pstart) &
        !is.na(pend) &
        pstart <= 1961L &
        pend > 1961L
      ord <- order(pref, -as.integer(cov_1961), pstart, na.last = TRUE)
      pref <- pref[ord]
      areas <- as.integer(sub[["area_code"]])[ord]
      keep <- !duplicated(pref)
      cache <<- stats::setNames(areas[keep], pref[keep])
    }
    cache
  }
})

# Re-anchor native historical polity codes from `historical-land-areas` onto
# the 1961 back-cast anchor polity when the pin carries `polity_code` without
# `area_code` (whep#748, whep#651). Direct crosswalk matches take precedence so
# a prefix-reanchored period (e.g. `PAK-1949-1971`) never collides with an
# already-present direct crosswalk row (e.g. `PAK-WP-1949-1971`) in the same
# year.
.reanchor_hist_land_polity <- function(polity_codes, years) {
  orig <- as.character(polity_codes)
  if (length(orig) == 0L) {
    return(character(0L))
  }
  cw_direct <- .prod_polity_legacy_map()
  cw_pref <- .hist_land_prefix_area_map()
  a_direct <- unname(cw_direct[orig])
  is_direct <- !is.na(a_direct)
  pref <- sub("-[0-9]{4}-[0-9]{4}$", "", orig)
  a_pref <- unname(cw_pref[pref])
  area_v <- ifelse(is_direct, a_direct, a_pref)

  has_a <- !is.na(area_v)
  if (!any(has_a)) {
    return(orig)
  }
  out <- orig
  res <- .prod_resolve_polity_vec(area_v[has_a], years[has_a])
  ok <- !is.na(res)
  if (!any(ok)) {
    return(out)
  }
  idx <- which(has_a)[ok]
  out[idx] <- res[ok]

  if (any(is_direct) && any(!is_direct)) {
    direct_keys <- paste(years[is_direct], out[is_direct], sep = "\r")
    cand_keys <- paste(years[!is_direct], out[!is_direct], sep = "\r")
    clash <- !is_direct
    clash[!is_direct] <- cand_keys %in% direct_keys
    if (any(clash)) {
      out[clash] <- orig[clash]
    }
  }
  out
}

.add_federation_land_wide <- function(
  land_wide,
  land_areas,
  area_key = "polity_code",
  federation_land = "none"
) {
  if (federation_land == "none") {
    return(land_wide)
  }
  covered <- unique(c(land_wide[[area_key]], land_areas[[area_key]]))
  bridged <- .add_federation_land_rows(
    land_areas,
    area_key = area_key,
    federation_land = federation_land
  ) |>
    .land_wide_from_areas(area_key = area_key) |>
    dplyr::filter(!(.data[[area_key]] %in% covered)) |>
    dplyr::mutate(.land_label = "LUH2")
  dplyr::bind_rows(
    dplyr::mutate(tibble::as_tibble(land_wide), .land_label = "LUH2_polity"),
    dplyr::select(bridged, dplyr::any_of(names(land_wide)), ".land_label")
  )
}

.land_wide_from_areas <- function(land_areas, area_key = "polity_code") {
  varnames_cropland <- c("c3ann", "c3per", "c4ann", "c4per", "c3nfx")
  varnames_pasture <- c("pastr", "range")
  dt <- if (data.table::is.data.table(land_areas)) {
    data.table::setDT(as.list(land_areas))
  } else {
    data.table::setDT(as.list(land_areas))
  }
  if (identical(area_key, "polity_code")) {
    dt <- .prod_ensure_polity(dt, .copy = FALSE)
  }
  lu_v <- dt[["Land_Use"]]
  is_crop <- lu_v %in% varnames_cropland
  is_past <- lu_v %in% varnames_pasture
  keep_i <- which((is_crop | is_past) & !is.na(dt[[area_key]]))
  if (length(keep_i) == 0L) {
    out <- tibble::tibble(
      year = dt[["year"]][0L],
      Cropland = numeric(0L),
      Pasture = numeric(0L),
      agriland = numeric(0L)
    )
    out[[area_key]] <- dt[[area_key]][0L]
    out <- out[, c("year", area_key, "Cropland", "Pasture", "agriland")]
    return(whep_carry_access(out, land_areas))
  }

  sub <- data.table::data.table(
    year = dt[["year"]][keep_i],
    .ak = dt[[area_key]][keep_i],
    land_use = ifelse(is_crop[keep_i], "Cropland", "Pasture"),
    Area_Mha = as.double(dt[["Area_Mha"]][keep_i])
  )
  gid <- .bc_group_id(sub, c("year", ".ak", "land_use"))
  fi <- which(!duplicated(gid))
  s_v <- rlang::sym(".v")
  sums <- tibble::tibble(.gid = gid, .v = sub[["Area_Mha"]]) |>
    dplyr::summarise(.s = sum(!!s_v, na.rm = TRUE), .by = ".gid")
  agg_dt <- data.table::data.table(
    year = sub[["year"]][fi],
    .ak = sub[[".ak"]][fi],
    land_use = sub[["land_use"]][fi],
    area_mha = sums[[".s"]]
  )
  data.table::setnames(agg_dt, ".ak", area_key)
  form <- stats::as.formula(paste0("year + ", area_key, " ~ land_use"))
  wide <- data.table::dcast(agg_dt, form, value.var = "area_mha")
  if (!"Cropland" %in% names(wide)) {
    data.table::set(wide, j = "Cropland", value = rep(0, nrow(wide)))
  }
  if (!"Pasture" %in% names(wide)) {
    data.table::set(wide, j = "Pasture", value = rep(0, nrow(wide)))
  }
  data.table::set(
    wide,
    j = "agriland",
    value = wide[["Cropland"]] + wide[["Pasture"]]
  )
  data.table::setDF(wide)
  attr(wide, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(wide), land_areas)
}

.add_federation_land_rows <- function(
  land_areas,
  area_key = "polity_code",
  federation_land = "none"
) {
  if (federation_land == "none") {
    return(land_areas)
  }
  has_geo <- any(c("polity_code", "area_code") %in% names(land_areas))
  needed <- c("iso3c", "area", "year", "Land_Use", "Area_Mha")
  if (
    !(area_key %in% c("polity_code", "area_code")) ||
      !has_geo ||
      !all(rlang::has_name(land_areas, needed))
  ) {
    cli::cli_warn(c(
      "!" = "{.arg federation_land} needs {.field iso3c} and a territorial key
        on the LUH2 land table; leaving the dissolved federations unmatched.",
      "i" = "Their pre-1962 production stays un-back-cast."
    ))
    return(land_areas)
  }

  dt <- data.table::copy(data.table::as.data.table(land_areas))
  dt <- .prod_ensure_polity(dt)
  bridge <- .federation_land_bridge(dt)
  if (nrow(bridge) == 0L) {
    return(land_areas)
  }
  extra <- merge(
    dt[, .(iso3c, year, Land_Use, Area_Mha)],
    bridge,
    by = "iso3c",
    allow.cartesian = TRUE
  )
  yr_pol <- .prod_resolve_polity_vec(
    extra[["area_code"]],
    extra[["year"]],
    fallback_retired = TRUE
  )
  extra[, polity_code := data.table::fcoalesce(yr_pol, polity_code)]
  extra <- extra[,
    .(Area_Mha = sum(Area_Mha, na.rm = TRUE), iso3c = NA_character_),
    by = c("polity_code", "area_code", "area", "year", "Land_Use")
  ]
  if (!("area_code" %in% names(land_areas))) {
    extra[, area_code := NULL]
  }
  if (!("polity_code" %in% names(land_areas))) {
    dt[, polity_code := NULL]
    extra[, polity_code := NULL]
  }
  cli::cli_alert_info(
    "Bridged {data.table::uniqueN(bridge$polity_code)} dissolved federation{?s}
     to their successors' LUH2 land: {.val {unique(bridge$area)}}."
  )
  whep_carry_access(
    data.table::rbindlist(list(dt, extra), use.names = TRUE, fill = TRUE),
    land_areas
  )
}

.federation_land_bridge <- function(land_areas_dt) {
  empty <- data.table::data.table(
    iso3c = character(0),
    area_code = integer(0),
    area = character(0),
    polity_code = character(0)
  )
  dt <- .prod_ensure_polity(data.table::as.data.table(land_areas_dt))
  available <- unique(dt$iso3c[!is.na(dt$iso3c)])
  reachable_pol <- unique(dt$polity_code[!is.na(dt$polity_code)])
  reachable_areas <- unique(stats::na.omit(c(
    if ("area_code" %in% names(dt)) {
      as.integer(dt[["area_code"]])
    } else {
      integer(0)
    },
    .prod_polity_to_legacy(reachable_pol)
  )))
  lookup <- .current_area_lookup(include_unmapped = FALSE)[
    !is.na(polity_code) &
      !(polity_code %in% reachable_pol) &
      !(polity_area_code %in% reachable_areas),
    .(area_code = polity_area_code, area = area_name, polity_code)
  ]
  lookup <- unique(lookup, by = "polity_code")
  if (nrow(lookup) == 0L) {
    return(empty)
  }
  iso3 <- .successor_iso3_map(lookup$polity_code, available)
  lookup[, n_successors := lengths(iso3[polity_code])]
  lookup <- lookup[n_successors > 0L]
  if (nrow(lookup) == 0L) {
    return(empty)
  }
  out <- lookup[,
    .(iso3c = iso3[[polity_code]], polity_code = polity_code[1L]),
    by = .(area_code, area)
  ]
  out
}

.fill_pre_faostat <- function(
  df,
  land_wide,
  join_keys = c("year", "area"),
  land_label = "LUH2"
) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  if ("area_code" %in% join_keys) {
    join_keys[join_keys == "area_code"] <- "polity_code"
  }
  if ("polity_code" %in% join_keys) {
    land_wide <- .prod_enter_polity(
      land_wide,
      drop_legacy = TRUE,
      .copy = FALSE
    )$dt
  }

  # `area` is not in the series key: it is a year-varying label, and a key cut
  # a territory's back-cast at its polity change (whep#981).
  id_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "land_use",
    "live_anim",
    "live_anim_code",
    "unit"
  )
  livestock_units <- c("t_head", "t_LU")
  fill_cols <- setdiff(id_cols, c("live_anim", "live_anim_code"))

  df_dt <- ctx$dt
  ctx$dt <- NULL
  yr_all <- df_dt[["year"]]
  pre_years <- sort(unique(yr_all[!is.na(yr_all) & yr_all < 1962]))

  pre_keep <- !is.na(yr_all) &
    yr_all < 1962 &
    !is.na(df_dt[["area"]]) &
    !is.na(df_dt[["polity_code"]]) &
    !is.na(df_dt[["item_prod"]]) &
    !is.na(df_dt[["item_prod_code"]]) &
    !is.na(df_dt[["unit"]])

  pre_base <- df_dt[pre_keep]
  data.table::set(
    pre_base,
    j = ".observed_value",
    value = !is.na(pre_base[["value"]])
  )
  data.table::set(
    pre_base,
    j = ".observed_source",
    value = pre_base[["source"]]
  )

  post <- df_dt[!is.na(yr_all) & yr_all > 1961]
  rm(df_dt, yr_all, pre_keep)

  pre <- .complete_year_nesting_dt(
    pre_base,
    id_cols = id_cols,
    years = pre_years
  ) |>
    .label_completed_rows(id_cols)
  rm(pre_base)

  lw_dt <- if (data.table::is.data.table(land_wide)) {
    land_wide
  } else {
    data.table::setDT(as.list(land_wide))
  }
  lw_val_cols <- setdiff(names(lw_dt), join_keys)
  if (
    length(lw_val_cols) > 0L &&
      anyDuplicated(lw_dt, by = join_keys) == 0L &&
      !any(lw_val_cols %in% names(pre))
  ) {
    hit_lw <- .bc_typed_match(pre, lw_dt, join_keys)
    for (col in lw_val_cols) {
      data.table::set(pre, j = col, value = lw_dt[[col]][hit_lw])
    }
    rm(hit_lw)
  } else {
    pre <- merge(
      pre,
      lw_dt,
      by = join_keys,
      all.x = TRUE,
      sort = FALSE
    )
  }
  .warn_unmatched_land(pre, land_wide, join_keys, livestock_units)

  val_pre <- pre[["value"]]
  data.table::set(pre, j = "value_cropland", value = val_pre)
  data.table::set(pre, j = "value_agriland", value = val_pre)
  data.table::set(pre, j = "value_livestockyield", value = val_pre)

  obs_src_v <- pre[[".observed_source"]]
  obs_idx <- which((pre[[".observed_value"]] %in% TRUE) & !is.na(obs_src_v))
  hist_hit <- obs_idx[startsWith(
    as.character(obs_src_v[obs_idx]),
    "historical_"
  )]
  if (length(hist_hit) > 0L) {
    id_key <- .bc_group_id(pre, id_cols)
    hist_lut <- logical(max(id_key))
    hist_lut[id_key[hist_hit]] <- TRUE
    data.table::set(pre, j = ".historical_anchor", value = hist_lut[id_key])
    rm(id_key, hist_lut)
  } else {
    data.table::set(
      pre,
      j = ".historical_anchor",
      value = logical(nrow(pre))
    )
  }

  is_liv <- pre[["unit"]] %in% livestock_units
  is_crop <- !is_liv &
    !is.na(pre[["land_use"]]) &
    pre[["land_use"]] == "Cropland"
  is_agri <- !is_liv & !is_crop

  pre_liv <- .fill_linear_dt(
    pre[is_liv],
    value_livestockyield,
    time_col = year,
    .by = fill_cols,
    .copy = FALSE
  )
  pre_crop <- fill_proxy_growth(
    pre[is_crop],
    value_col = value_cropland,
    proxy_col = "Cropland",
    time_col = year,
    .by = fill_cols,
    verbose = FALSE
  )
  pre_agri <- fill_proxy_growth(
    pre[is_agri],
    value_col = value_agriland,
    proxy_col = "agriland",
    time_col = year,
    .by = fill_cols,
    verbose = FALSE
  )
  rm(pre, is_liv, is_crop, is_agri)

  pre <- data.table::rbindlist(
    list(pre_liv, pre_crop, pre_agri),
    use.names = TRUE,
    fill = TRUE
  )
  rm(pre_liv, pre_crop, pre_agri)

  # A land table can mix two borders (`.add_federation_land_wide()`) and then
  # says per row which one it is; otherwise one label covers the whole table.
  has_ll <- ".land_label" %in% names(pre)
  row_label <- if (has_ll) {
    data.table::fcoalesce(as.character(pre[[".land_label"]]), land_label)
  } else {
    land_label
  }
  lu_v <- pre[["land_use"]]
  u_v <- pre[["unit"]]
  is_c_row <- !is.na(lu_v) & lu_v == "Cropland"
  is_l_row <- u_v %in% livestock_units
  obs_v <- pre[[".observed_value"]] %in% TRUE
  obs_s <- as.character(pre[[".observed_source"]])
  hist_a <- pre[[".historical_anchor"]] %in% TRUE

  val_out <- data.table::fifelse(
    is_c_row,
    pre[["value_cropland"]],
    data.table::fifelse(
      is_l_row,
      pre[["value_livestockyield"]],
      pre[["value_agriland"]]
    )
  )
  n_pre <- nrow(pre)
  src_out <- if (has_ll) {
    data.table::fcase(
      obs_v & !is.na(obs_s) , obs_s                                         ,
      hist_a & is_c_row     , paste0("historical_", row_label, "_cropland") ,
      hist_a & is_l_row     , "historical_fill_linear"                      ,
      hist_a                , paste0("historical_", row_label, "_agriland") ,
      is_c_row              , paste0(row_label, "_cropland")                ,
      is_l_row              , "fill_linear_historical"                      ,
      default = paste0(row_label, "_agriland")
    )
  } else {
    h_crop <- paste0("historical_", land_label, "_cropland")
    h_agri <- paste0("historical_", land_label, "_agriland")
    b_crop <- paste0(land_label, "_cropland")
    b_agri <- paste0(land_label, "_agriland")
    data.table::fcase(
      obs_v & !is.na(obs_s) , obs_s                                ,
      hist_a & is_c_row     , rep(h_crop, n_pre)                   ,
      hist_a & is_l_row     , rep("historical_fill_linear", n_pre) ,
      hist_a                , rep(h_agri, n_pre)                   ,
      is_c_row              , rep(b_crop, n_pre)                   ,
      is_l_row              , rep("fill_linear_historical", n_pre) ,
      default = b_agri
    )
  }
  data.table::set(pre, j = "value", value = val_out)
  data.table::set(pre, j = "source", value = src_out)
  drop_cols <- intersect(
    c(
      ".observed_value",
      ".observed_source",
      ".historical_anchor",
      ".land_label"
    ),
    names(pre)
  )
  if (length(drop_cols) > 0L) {
    data.table::set(pre, j = drop_cols, value = NULL)
  }

  out_dt <- data.table::rbindlist(
    list(pre, post),
    use.names = TRUE,
    fill = TRUE
  )
  rm(pre, post)
  out_dt <- whep_carry_access(out_dt, df)
  .prod_exit_polity(out_dt, ctx, keep_polity = TRUE, .copy = FALSE)
}

# Warn loudly when pre-1962 crop/agriland rows cannot be back-cast, so the
# silent loss of production becomes a visible, diagnosable signal instead of
# disappearing. Two causes, reported separately: no LUH2 land record at all
# (e.g. a country-name spelling mismatch, a dissolved federation) and a land
# record that is zero in every pre-1962 year.
.warn_unmatched_land <- function(pre, land_wide, join_keys, livestock_units) {
  area_col <- setdiff(join_keys, "year")
  if (length(area_col) != 1 || !area_col %in% names(land_wide)) {
    return(invisible(NULL))
  }
  ak_all <- pre[[area_col]]
  keep_idx <- which(!(pre[["unit"]] %in% livestock_units) & !is.na(ak_all))
  if (length(keep_idx) == 0L) {
    return(invisible(NULL))
  }
  ak_land <- ak_all[keep_idx]
  lw_u <- unique(land_wide[[area_col]])
  is_matched <- if (is.character(ak_land) && is.character(lw_u)) {
    !is.na(data.table::chmatch(ak_land, lw_u))
  } else {
    ak_land %in% lw_u
  }
  bad <- unique(pre[["area"]][keep_idx[!is_matched]])
  matched_idx <- keep_idx[is_matched]
  need_cols <- intersect(
    c(area_col, "area", "land_use", "Cropland", "agriland", "year"),
    names(pre)
  )
  matched_sub <- data.table::setDT(
    lapply(as.list(pre)[need_cols], `[`, matched_idx)
  )
  zero <- .zero_proxy_land_areas(matched_sub, area_col)
  if (length(bad) > 0) {
    cli::cli_warn(c(
      "!" = "Historical extension: {length(bad)} area{?s} {?has/have} no LUH2
        land match; their pre-1962 production is not back-cast.",
      "i" = "First unmatched: {.val {head(bad, 5)}}.",
      "i" = "Dissolved federations can be reached via
        {.code federation_land = \"successor_union\"}."
    ))
  }
  if (length(zero) > 0) {
    cli::cli_warn(c(
      "!" = "Historical extension: {length(zero)} area{?s} {?has/have} a LUH2
        land match that is zero in every pre-1962 year; their pre-1962
        production is not back-cast either.",
      "i" = "First zero-land: {.val {head(zero, 5)}}.",
      "i" = "LUH2 at 0.5 degrees carries no crop or pasture fraction for some
        small island states and city territories, so the series stops at 1961
        by data limitation."
    ))
  }
  invisible(NULL)
}

# An area that matches a LUH2 land row whose proxy is zero in every
# pre-1962 year fails exactly like an unmatched one: fill_proxy_growth()
# cannot grow a series from a zero proxy, so the back-cast is dropped just
# as silently (whep#548). Reported separately from the no-match bucket so
# the two causes stay distinguishable.
.zero_proxy_land_areas <- function(land_rows, area_col) {
  if (
    nrow(land_rows) == 0L ||
      !all(c("Cropland", "agriland") %in% names(land_rows))
  ) {
    return(character())
  }
  ar <- land_rows[["area"]]
  keep_i <- which(!is.na(ar))
  if (length(keep_i) == 0L) {
    return(character())
  }
  is_crop <- if ("land_use" %in% names(land_rows)) {
    lu_k <- land_rows[["land_use"]][keep_i]
    !is.na(lu_k) & lu_k == "Cropland"
  } else {
    rep(FALSE, length(keep_i))
  }
  proxy <- data.table::fifelse(
    is_crop,
    as.numeric(land_rows[["Cropland"]][keep_i]),
    as.numeric(land_rows[["agriland"]][keep_i])
  )
  # Deduplicate across items/units per year before the year-free diagnostic
  # summary so multi-million-row panels collapse to a few thousand year-area
  # states first.
  z_cols <- c("area_key", "area", "proxy_class", "zero_proxy")
  z_dt <- data.table::data.table(
    area_key = land_rows[[area_col]][keep_i],
    area = ar[keep_i],
    proxy_class = c("agriland", "cropland")[is_crop + 1L],
    zero_proxy = is.na(proxy) | proxy <= 0
  )
  if ("year" %in% names(land_rows)) {
    data.table::set(z_dt, j = "year", value = land_rows[["year"]][keep_i])
    z_dt <- unique(z_dt, by = c("year", z_cols))
    data.table::set(z_dt, j = "year", value = NULL)
  } else {
    z_dt <- unique(z_dt, by = z_cols)
  }
  data.table::setDF(z_dt)
  attr(z_dt, ".internal.selfref") <- NULL
  tibble::as_tibble(z_dt) |>
    dplyr::summarise(
      all_zero = all(zero_proxy),
      .by = c("area_key", "area", "proxy_class")
    ) |>
    dplyr::filter(all_zero) |>
    dplyr::pull(area) |>
    unique()
}

# A row `.complete_year_nesting_dt()` added carries no `area`, now that the
# label is not in the series key. It takes its series' label from the nearest
# year that has one, as it had while the label was part of that key.
.label_completed_rows <- function(pre, id_cols) {
  na_idx <- which(is.na(pre[["area"]]))
  if (length(na_idx) == 0L) {
    return(pre)
  }
  ok_idx <- which(!is.na(pre[["area"]]))
  if (length(ok_idx) == 0L) {
    return(pre)
  }
  # Fast path: when every polity carries a single display label across all
  # observed rows, rolling nearest by 10-column series key returns that same
  # label and reduces to one chmatch() on polity_code.
  if ("polity_code" %in% id_cols) {
    pol_lbl <- unique(data.table::data.table(
      polity_code = pre[["polity_code"]][ok_idx],
      area = pre[["area"]][ok_idx]
    ))
    if (anyDuplicated(pol_lbl[["polity_code"]]) == 0L) {
      idx_p <- data.table::chmatch(
        pre[["polity_code"]][na_idx],
        pol_lbl[["polity_code"]]
      )
      data.table::set(
        pre,
        i = na_idx,
        j = "area",
        value = pol_lbl[["area"]][idx_p]
      )
      return(pre[])
    }
  }
  key <- c(id_cols, "year")
  labelled <- data.table::setDT(lapply(
    as.list(pre)[c(key, "area")],
    `[`,
    ok_idx
  ))
  labelled <- unique(labelled, by = key)
  q <- data.table::setDT(lapply(as.list(pre)[key], `[`, na_idx))
  hit <- labelled[q, on = key, roll = "nearest", which = TRUE]
  data.table::set(pre, i = na_idx, j = "area", value = labelled[["area"]][hit])
  pre[]
}

.complete_year_nesting_dt <- function(df, id_cols, years = NULL) {
  dt <- if (data.table::is.data.table(df)) {
    data.table::setDT(as.list(df))
  } else {
    data.table::setDT(as.list(df))
  }
  complete_years <- if (is.null(years)) {
    sort(unique(dt[["year"]]))
  } else {
    sort(unique(years))
  }
  keys_dt <- unique(dt[, id_cols, with = FALSE])
  n_y <- length(complete_years)
  n_k <- nrow(keys_dt)
  if (n_y == 0L || n_k == 0L) {
    return(dt[0L])
  }
  skeleton <- keys_dt[rep.int(seq_len(n_k), n_y)]
  data.table::set(skeleton, j = "year", value = rep(complete_years, each = n_k))
  by_cols <- c("year", id_cols)
  out <- dt[skeleton, on = by_cols, allow.cartesian = TRUE]
  rest <- setdiff(names(dt), by_cols)
  data.table::setcolorder(out, c(by_cols, rest))
  out
}

.build_grassland <- function(land_areas) {
  cli::cli_progress_step("Building grassland")
  held_years <- as.integer(attr(land_areas, "held_years") %||% integer(0L))
  varnames_pasture <- c("pastr", "range")
  ctx <- .prod_enter_polity(land_areas, drop_legacy = TRUE, .copy = FALSE)
  folded <- .fold_federation_grassland(ctx$dt)
  if (!data.table::is.data.table(folded)) {
    folded <- data.table::setDT(as.list(folded))
  }
  p_idx <- which(folded[["Land_Use"]] %in% varnames_pasture)
  if (length(p_idx) == 0L) {
    out <- tibble::tibble(
      year = folded[["year"]][0L],
      area = character(0L),
      polity_code = character(0L),
      item_prod = character(0L),
      item_prod_code = character(0L),
      item_cbs = character(0L),
      item_cbs_code = integer(0L),
      value = numeric(0L),
      unit = character(0L),
      source = character(0L)
    )
    return(.prod_exit_polity(
      whep_carry_access(out, land_areas),
      ctx,
      keep_polity = TRUE
    ))
  }
  is_pastr <- folded[["Land_Use"]][p_idx] == "pastr"
  n_p <- length(p_idx)
  sub <- data.table::data.table(
    year = folded[["year"]][p_idx],
    area = folded[["area"]][p_idx],
    polity_code = folded[["polity_code"]][p_idx],
    item_prod = ifelse(is_pastr, "Pasture", "range"),
    item_prod_code = ifelse(is_pastr, "3001", "3002"),
    item_cbs = rep("Grassland", n_p),
    item_cbs_code = rep(3000L, n_p),
    Area_Mha = as.double(folded[["Area_Mha"]][p_idx])
  )
  agg <- sub[,
    .(value = sum(Area_Mha, na.rm = TRUE) * 1e6),
    by = c(
      "year",
      "area",
      "polity_code",
      "item_prod",
      "item_prod_code",
      "item_cbs",
      "item_cbs_code"
    )
  ]
  n_a <- nrow(agg)
  data.table::set(agg, j = "unit", value = rep("ha", n_a))
  src_g <- if (length(held_years) > 0L) {
    ifelse(
      agg[["year"]] %in% held_years,
      "LUH2_grassland_held",
      "LUH2_grassland"
    )
  } else {
    rep("LUH2_grassland", n_a)
  }
  data.table::set(agg, j = "source", value = src_g)
  data.table::setDF(agg)
  attr(agg, ".internal.selfref") <- NULL
  out <- whep_carry_access(tibble::as_tibble(agg), land_areas)
  .prod_exit_polity(out, ctx, keep_polity = TRUE)
}

# Re-key successor LUH2 grassland rows onto dissolved federations during the
# years each federation existed so `.build_grassland()` sums them under the
# active union polity and drops successor rows in union years (#1821). Reuses
# `.federation_land_bridge()`'s successor relation and leaves code-reuse splits
# (ETH, SDN) to `.land_bridge_by_year()`.
.fold_federation_grassland <- function(dt) {
  if (nrow(dt) == 0L || !all(c("year", "polity_code", "area") %in% names(dt))) {
    return(dt)
  }
  work <- data.table::copy(data.table::as.data.table(dt))
  added_iso3 <- !("iso3c" %in% names(work))
  iso_lut <- .polity_iso3_lookup()
  if (added_iso3) {
    data.table::set(
      work,
      j = "iso3c",
      value = unname(as.character(iso_lut[work[["polity_code"]]]))
    )
  } else {
    miss_iso <- is.na(work[["iso3c"]]) & !is.na(work[["polity_code"]])
    if (any(miss_iso)) {
      data.table::set(
        work,
        i = which(miss_iso),
        j = "iso3c",
        value = unname(as.character(iso_lut[work[["polity_code"]][miss_iso]]))
      )
    }
  }
  if (!any(!is.na(work[["iso3c"]]))) {
    if (added_iso3) {
      data.table::set(work, j = "iso3c", value = NULL)
    }
    return(work)
  }

  bridge <- .federation_land_bridge(work)
  rules <- .federation_grassland_rules(bridge)
  if (nrow(rules) == 0L) {
    if (added_iso3) {
      data.table::set(work, j = "iso3c", value = NULL)
    }
    return(work)
  }

  yrs <- sort(unique(as.integer(work[["year"]][!is.na(work[["year"]])])))
  if (length(yrs) == 0L) {
    if (added_iso3) {
      data.table::set(work, j = "iso3c", value = NULL)
    }
    return(work)
  }

  expanded <- lapply(seq_len(nrow(rules)), function(i) {
    yr_hit <- yrs[
      yrs >= rules[["active_start"]][[i]] & yrs <= rules[["active_end"]][[i]]
    ]
    if (length(yr_hit) == 0L) {
      return(NULL)
    }
    tibble::tibble(
      iso3c = rep(rules[["iso3c"]][[i]], length(yr_hit)),
      year = yr_hit,
      fed_area_code = rep(rules[["area_code"]][[i]], length(yr_hit)),
      fed_area = rep(rules[["area"]][[i]], length(yr_hit)),
      active_end = rep(rules[["active_end"]][[i]], length(yr_hit))
    )
  })
  expanded <- expanded[!vapply(expanded, is.null, logical(1))]
  if (length(expanded) == 0L) {
    if (added_iso3) {
      data.table::set(work, j = "iso3c", value = NULL)
    }
    return(work)
  }

  map_tbl <- data.table::rbindlist(expanded, use.names = TRUE)
  data.table::setorderv(
    map_tbl,
    c("iso3c", "year", "active_end", "fed_area_code")
  )
  map_tbl <- map_tbl[!duplicated(map_tbl, by = c("iso3c", "year"))]
  data.table::set(
    map_tbl,
    j = "fed_polity",
    value = .prod_resolve_polity_vec(
      map_tbl[["fed_area_code"]],
      map_tbl[["year"]],
      fallback_retired = TRUE
    )
  )

  q_dt <- data.table::data.table(
    iso3c = as.character(work[["iso3c"]]),
    year = as.integer(work[["year"]])
  )
  idx <- map_tbl[q_dt, on = c("iso3c", "year"), which = TRUE]
  hit <- !is.na(idx) & !is.na(map_tbl[["fed_polity"]][idx])
  if (any(hit)) {
    hit_i <- which(hit)
    data.table::set(
      work,
      i = hit_i,
      j = "polity_code",
      value = as.character(map_tbl[["fed_polity"]][idx[hit_i]])
    )
    data.table::set(
      work,
      i = hit_i,
      j = "area",
      value = as.character(map_tbl[["fed_area"]][idx[hit_i]])
    )
  }
  if (added_iso3) {
    data.table::set(work, j = "iso3c", value = NULL)
  }
  work
}

.federation_grassland_rules <- function(bridge) {
  empty <- tibble::tibble(
    iso3c = character(0),
    area_code = integer(0),
    area = character(0),
    active_start = numeric(0),
    active_end = numeric(0)
  )
  if (nrow(bridge) == 0L) {
    return(empty)
  }
  cw <- whep::polity_area_crosswalk
  ok <- !is.na(cw[["area_code"]]) &
    !is.na(cw[["map_year_start"]]) &
    !is.na(cw[["map_year_end"]])
  if (!any(ok)) {
    return(empty)
  }
  cw_ac <- as.integer(cw[["area_code"]][ok])
  cw_iso <- as.character(cw[["area_iso3c"]][ok])
  cw_start <- as.integer(cw[["map_year_start"]][ok])
  cw_end <- as.integer(cw[["map_year_end"]][ok])
  horizon <- max(cw_end)

  ac_chr <- as.character(cw_ac)
  fed_first_lut <- tapply(cw_start, ac_chr, min)
  fed_last_lut <- tapply(cw_end, ac_chr, max)
  first_idx <- !duplicated(cw_ac)
  fed_iso_lut <- stats::setNames(cw_iso[first_idx], ac_chr[first_idx])

  br_ac <- as.integer(bridge[["area_code"]])
  br_iso <- as.character(bridge[["iso3c"]])
  br_ac_chr <- as.character(br_ac)
  fed_first <- as.integer(fed_first_lut[br_ac_chr])
  fed_last <- as.integer(fed_last_lut[br_ac_chr])
  fed_iso <- unname(fed_iso_lut[br_ac_chr])

  keep <- !is.na(fed_last) &
    fed_last < horizon &
    (is.na(fed_iso) | fed_iso != br_iso)
  if (!any(keep)) {
    return(empty)
  }

  br_ac <- br_ac[keep]
  br_iso <- br_iso[keep]
  br_area <- as.character(bridge[["area"]][keep])
  fed_first <- fed_first[keep]
  fed_last <- fed_last[keep]

  succ_first <- vapply(
    seq_along(br_iso),
    function(i) {
      hit <- !is.na(cw_iso) & cw_iso == br_iso[[i]] & cw_ac != br_ac[[i]]
      if (any(hit)) min(cw_start[hit]) else NA_integer_
    },
    integer(1)
  )
  active_start <- ifelse(fed_first <= 1961L, -Inf, as.numeric(fed_first))
  active_end <- pmin(
    as.numeric(fed_last),
    as.numeric(succ_first - 1L),
    na.rm = TRUE
  )
  valid <- active_start <= active_end
  if (!any(valid)) {
    return(empty)
  }
  tibble::tibble(
    iso3c = br_iso[valid],
    area_code = br_ac[valid],
    area = br_area[valid],
    active_start = active_start[valid],
    active_end = active_end[valid]
  )
}

.add_historical_yields <- function(
  df,
  int_yields,
  backcast_method = "legacy",
  pop_wide = NULL
) {
  force(df)
  cli::cli_progress_step("Adding historical yields")
  acc <- whep_carry_access(tibble::tibble(), df, int_yields, pop_wide)
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  ctx$dt <- NULL
  yield_flags <- if (identical(backcast_method, "ssm_proxy")) {
    .yield_flag_lookup(dt)
  } else {
    NULL
  }

  source_key <- c("year", "polity_code", "item_prod", "item_prod_code")
  ranked <- dt[
    !is.na(source),
    c(source_key, "unit", "source"),
    with = FALSE
  ]
  sr_v <- .prod_source_rank(ranked[["source"]])
  sr_v[is.na(sr_v)] <- .Machine$integer.max
  data.table::set(ranked, j = ".src_rank", value = sr_v)
  data.table::setorderv(ranked, c(".src_rank", "source"))
  ranked_prod <- ranked[ranked[["unit"]] %in% c("tonnes", "t")]
  src_lookup_prod <- ranked_prod[
    !duplicated(ranked_prod, by = source_key),
    c(source_key, "source"),
    with = FALSE
  ]
  data.table::setnames(src_lookup_prod, "source", "source_prod")
  src_lookup_any <- ranked[
    !duplicated(ranked, by = source_key),
    c(source_key, "source"),
    with = FALSE
  ]
  data.table::setnames(src_lookup_any, "source", "source_any")
  rm(ranked, ranked_prod)

  agg <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c(
      "year",
      "area",
      "polity_code",
      "item_prod",
      "item_prod_code",
      "item_cbs",
      "item_cbs_code",
      "land_use",
      "unit",
      "live_anim",
      "live_anim_code"
    )
  ]
  rm(dt)

  wide <- data.table::dcast(
    agg,
    year +
      area +
      polity_code +
      item_prod +
      item_prod_code +
      item_cbs +
      item_cbs_code +
      land_use +
      live_anim +
      live_anim_code ~
      unit,
    value.var = "value"
  )
  rm(agg)

  hit_sp <- .bc_typed_match(wide, src_lookup_prod, source_key)
  sp_v <- src_lookup_prod[["source_prod"]][hit_sp]
  rm(src_lookup_prod, hit_sp)
  hit_sa <- .bc_typed_match(wide, src_lookup_any, source_key)
  sa_v <- src_lookup_any[["source_any"]][hit_sa]
  rm(src_lookup_any, hit_sa)

  pres_hist <- !is.na(sp_v) & startsWith(as.character(sp_v), "historical_")
  data.table::set(wide, j = ".preserve_historical_tonnes", value = pres_hist)
  data.table::set(wide, j = "source", value = data.table::fcoalesce(sp_v, sa_v))
  rm(sp_v, sa_v, pres_hist)

  iy_dt <- .prod_enter_polity(int_yields, drop_legacy = TRUE, .copy = FALSE)$dt
  iy_dt <- .aggregate_int_yields(iy_dt)
  hit_iy <- .bc_typed_match(
    wide,
    iy_dt,
    c("year", "polity_code", "item_prod_code")
  )
  data.table::set(wide, j = "yield", value = iy_dt[["yield"]][hit_iy])
  data.table::set(
    wide,
    j = "yield_spike_replaced",
    value = iy_dt[["yield_spike_replaced"]][hit_iy]
  )
  rm(iy_dt, hit_iy)

  if (!"tonnes" %in% names(wide)) {
    data.table::set(wide, j = "tonnes", value = rep(NA_real_, nrow(wide)))
  }
  if (!"ha" %in% names(wide)) {
    data.table::set(wide, j = "ha", value = rep(NA_real_, nrow(wide)))
  }
  wide[,
    t_ha_raw := data.table::fifelse(
      !is.na(ha) & ha != 0,
      tonnes / ha,
      NA_real_
    )
  ]
  wide[!is.finite(t_ha_raw), t_ha_raw := NA_real_]
  wide[,
    t_ha := data.table::fifelse(
      year < 1961 & !.preserve_historical_tonnes,
      NA_real_,
      t_ha_raw
    )
  ]

  if (identical(backcast_method, "ssm_proxy")) {
    wide <- .backcast_crop_yields_ssm(
      wide,
      pop_wide = pop_wide,
      flag_lookup = yield_flags,
      .copy = FALSE
    )
  } else {
    wide <- fill_proxy_growth(
      wide,
      value_col = t_ha,
      proxy_col = "yield",
      time_col = year,
      .by = c("polity_code", "item_prod_code"),
      verbose = FALSE
    )
  }
  rm(yield_flags)
  if (!data.table::is.data.table(wide)) {
    data.table::setDT(wide)
  }
  data.table::set(
    wide,
    j = "yield_spike_replaced",
    value = .used_int_yield_spike(wide, backcast_method)
  )
  wide[, t_ha := data.table::fifelse(!is.na(t_ha), t_ha, t_ha_raw)]
  wide[,
    tonnes := data.table::fifelse(
      !.preserve_historical_tonnes & !is.na(ha) & ha != 0 & is.finite(t_ha),
      ha * t_ha,
      tonnes
    )
  ]
  wide[, .preserve_historical_tonnes := NULL]
  if (isTRUE(ctx$has_legacy)) {
    wide <- .prod_attach_legacy_col(wide, map = ctx$map)
  }
  whep_carry_access(wide, acc)
}

.best_prod_source <- function(source) {
  source <- source[!is.na(source)]
  if (length(source) == 0L) {
    return(NA_character_)
  }
  source[order(.prod_source_rank(source), source)][[1L]]
}

# Single-pass C GForce collapse for numeric aggregates, first-non-NA character
# columns, and agreement-folded FAO flags (`unflagged = "ignore"`).
# Folding everything in one `keyby` pass avoids separate radix sorts and merges
# for each character column and flag column.
.bp_gforce_collapse <- function(
  dt,
  by_cols,
  num_exprs,
  char_cols = character(),
  flag_cols = character()
) {
  work <- data.table::setDT(as.list(dt))
  n <- nrow(work)
  j_exprs <- num_exprs

  present_chars <- intersect(char_cols, names(work))
  char_idx_cols <- character(length(present_chars))
  if (n > 0L && length(present_chars) > 0L) {
    rows <- seq_len(n)
    sentinel <- n + 1L
    for (k in seq_along(present_chars)) {
      col <- present_chars[[k]]
      ic <- paste0(".bp_ci", k)
      char_idx_cols[[k]] <- ic
      work[, (ic) := data.table::fifelse(is.na(work[[col]]), sentinel, rows)]
      j_exprs[[ic]] <- call("min", as.name(ic))
    }
  }

  flag_vocabs <- vector("list", length(flag_cols))
  for (k in seq_along(flag_cols)) {
    col <- flag_cols[[k]]
    if (col %in% names(work)) {
      v <- work[[col]]
      vocab <- as.character(unique(v[!is.na(v)]))
      if (length(vocab) > 0L) {
        flag_vocabs[[k]] <- vocab
        fid <- match(as.character(v), vocab)
        lo_col <- paste0(".bp_fl", k)
        hi_col <- paste0(".bp_fh", k)
        work[, (lo_col) := data.table::fcoalesce(fid, length(vocab) + 1L)]
        work[, (hi_col) := data.table::fcoalesce(fid, 0L)]
        j_exprs[[lo_col]] <- call("min", as.name(lo_col))
        j_exprs[[hi_col]] <- call("max", as.name(hi_col))
      }
    }
  }

  j_call <- as.call(c(quote(list), j_exprs))
  out <- work[, eval(j_call), keyby = by_cols]

  for (k in seq_along(present_chars)) {
    col <- present_chars[[k]]
    if (n == 0L) {
      out[, (col) := work[[col]][integer(0)]]
    } else {
      ic <- char_idx_cols[[k]]
      idx <- out[[ic]]
      idx[idx > n] <- NA_integer_
      out[, (col) := work[[col]][idx]]
      out[, (ic) := NULL]
    }
  }

  for (k in seq_along(flag_cols)) {
    col <- flag_cols[[k]]
    vocab <- flag_vocabs[[k]]
    if (is.null(vocab)) {
      out[, (col) := NA_character_]
    } else {
      lo_col <- paste0(".bp_fl", k)
      hi_col <- paste0(".bp_fh", k)
      lo <- out[[lo_col]]
      hi <- out[[hi_col]]
      out[, (col) := vocab[data.table::fifelse(lo == hi, lo, NA_integer_)]]
      out[, c(lo_col, hi_col) := NULL]
    }
  }

  if ("year" %in% names(out)) {
    data.table::setcolorder(out, "year")
  }
  out
}

.sum_if_any <- function(x) {
  if (anyNA(x) && all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

# Cross join two data.tables (cartesian product of all rows).
.cross_join <- function(x, y) {
  x_dt <- data.table::setDT(as.list(x))
  y_dt <- data.table::setDT(as.list(y))
  data.table::set(x_dt, j = ".cross", value = rep(1L, nrow(x_dt)))
  data.table::set(y_dt, j = ".cross", value = rep(1L, nrow(y_dt)))
  out <- merge(x_dt, y_dt, by = ".cross", allow.cartesian = TRUE, sort = FALSE)
  data.table::set(out, j = ".cross", value = NULL)
  whep_carry_access(out, x, y)
}

.finalise_primary <- function(df) {
  force(df)
  cli::cli_progress_step("Finalising primary production")
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  has_spike <- "yield_spike_replaced" %in% names(ctx$dt)
  key9 <- c(
    "year",
    "area",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "live_anim",
    "live_anim_code"
  )
  unit_cols <- c("ha", "LU", "heads", "tonnes", "t_ha", "t_LU", "t_head")
  present_units <- intersect(unit_cols, names(ctx$dt))
  if (length(present_units) == 0L) {
    out <- ctx$dt[0L, key9, with = FALSE]
    data.table::set(out, j = "unit", value = factor(character(0L)))
    data.table::set(out, j = "value", value = numeric(0L))
    data.table::set(out, j = "source", value = character(0L))
    if (isTRUE(ctx$has_legacy)) {
      out <- .prod_attach_legacy_col(out, map = ctx$map)
    }
    return(whep_carry_access(out, df))
  }
  keep_cols <- c(
    key9,
    "source",
    if (has_spike) "yield_spike_replaced",
    present_units
  )
  dt <- data.table::setDT(as.list(ctx$dt)[keep_cols])
  ctx$dt <- NULL

  # If wide rows are already unique on the 9 non-unit keys, melted rows are
  # guaranteed unique on (key9, unit), skipping a multi-million-row collapse.
  is_unique_keys <- anyDuplicated(dt, by = key9) == 0L

  long <- data.table::melt(
    dt,
    measure.vars = present_units,
    variable.name = "unit",
    value.name = "value",
    na.rm = TRUE
  )
  rm(dt)

  long <- long[value != 0]
  long <- .stamp_yield_spike_source(long)

  if (is_unique_keys) {
    if (has_spike) {
      data.table::set(long, j = "yield_spike_replaced", value = NULL)
    }
    data.table::setcolorder(long, c(key9, "unit", "value", "source"))
    out <- long
  } else {
    out <- long[,
      .(
        value = mean(value, na.rm = TRUE),
        source = data.table::first(source)
      ),
      by = c(key9, "unit")
    ]
    rm(long)
  }

  if (isTRUE(ctx$has_legacy)) {
    out <- .prod_attach_legacy_col(out, map = ctx$map)
  }
  whep_carry_access(out, df)
}

# The grain both ends of the wide detour below share: one row per production
# key and unit.
.production_flag_key <- function() {
  c(
    "year",
    "area",
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "live_anim",
    "live_anim_code",
    "unit"
  )
}

.production_flag_lookup <- function(df) {
  by_cols <- .production_flag_key()
  src <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)$dt
  if (!"fao_flag" %in% names(src)) {
    empty <- src[0L, by_cols, with = FALSE]
    empty[, unit := as.character(unit)]
    empty[, fao_flag_folded := character()]
    return(empty)
  }
  keep <- !is.na(src$fao_flag)
  if (!any(keep)) {
    empty <- src[0L, by_cols, with = FALSE]
    empty[, unit := as.character(unit)]
    empty[, fao_flag_folded := character()]
    return(empty)
  }
  sub <- src[keep, c(by_cols, "fao_flag"), with = FALSE]
  sub[, unit := as.character(unit)]
  vocab <- as.character(unique(sub$fao_flag))
  sub[, .bp_fid := match(as.character(fao_flag), vocab)]
  agg <- sub[,
    .(
      .bp_flo = min(.bp_fid),
      .bp_fhi = max(.bp_fid)
    ),
    by = by_cols
  ]
  agg <- agg[.bp_flo == .bp_fhi]
  agg[, fao_flag_folded := vocab[.bp_flo]]
  agg[, c(".bp_flo", ".bp_fhi") := NULL]
  agg
}

.attach_production_flags <- function(df, flags) {
  ctx <- .prod_enter_polity(
    df,
    drop_legacy = FALSE,
    .copy = data.table::is.data.table(df)
  )
  dt <- ctx$dt
  ctx$dt <- NULL
  n_dt <- nrow(dt)
  data.table::set(dt, j = "fao_flag", value = rep(NA_character_, n_dt))
  if (n_dt == 0L || nrow(flags) == 0L) {
    return(.prod_exit_polity(
      dt,
      ctx,
      keep_polity = ctx$had_polity,
      .copy = FALSE
    ))
  }
  flags <- .prod_ensure_polity(
    if (data.table::is.data.table(flags)) {
      flags
    } else {
      data.table::setDT(as.list(flags))
    },
    .copy = FALSE
  )
  # Pre-filter to candidate rows whose unit and year range can match `flags`
  # so pre-1961 back-cast rows and derived units skip the 10-column join.
  u_units <- unique(as.character(flags[["unit"]]))
  f_yr <- flags[["year"]]
  yr_dt <- dt[["year"]]
  u_dt <- dt[["unit"]]
  cand_i <- if (all(is.na(f_yr))) {
    integer(0L)
  } else {
    which(
      (as.character(u_dt) %in% u_units) &
        !is.na(yr_dt) &
        yr_dt >= min(f_yr, na.rm = TRUE) &
        yr_dt <= max(f_yr, na.rm = TRUE)
    )
  }
  if (length(cand_i) == 0L) {
    return(.prod_exit_polity(
      dt,
      ctx,
      keep_polity = ctx$had_polity,
      .copy = FALSE
    ))
  }
  join_cols <- .production_flag_key()
  q_dt <- if (length(cand_i) == n_dt) {
    data.table::setDT(as.list(dt)[join_cols])
  } else {
    data.table::setDT(lapply(as.list(dt)[join_cols], `[`, cand_i))
  }
  hit <- .bc_typed_match(q_dt, flags, join_cols)
  ok <- which(!is.na(hit))
  if (length(ok) > 0L) {
    fl_vec <- dt[["fao_flag"]]
    fl_vec[cand_i[ok]] <- flags[["fao_flag_folded"]][hit[ok]]
    data.table::set(dt, j = "fao_flag", value = fl_vec)
  }
  .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity, .copy = FALSE)
}

.prod_source_rank <- function(source) {
  n <- length(source)
  if (n == 0L) {
    return(integer(0L))
  }
  u <- unique(source)
  u_str <- .strip_int_yield_spike_tag(as.character(u))
  u_na <- is.na(u_str)
  u_chr <- ifelse(u_na, "", u_str)
  u_rank <- rep(13L, length(u_chr))
  u_rank[!u_na & u_chr == "Estimated"] <- 12L
  u_rank[!u_na & u_chr %in% c("LUH2_grassland", "LUH2_grassland_held")] <- 11L
  u_rank[
    !u_na &
      (u_chr %in%
        c("LUH2_agriland", "LUH2_polity_agriland") |
        startsWith(u_chr, "LUH2_SSM_agriland") |
        startsWith(u_chr, "LUH2_polity_SSM_agriland") |
        startsWith(u_chr, "SSM_"))
  ] <- 10L
  u_rank[
    !u_na &
      (u_chr %in%
        c("LUH2_cropland", "LUH2_polity_cropland") |
        startsWith(u_chr, "LUH2_SSM_cropland") |
        startsWith(u_chr, "LUH2_polity_SSM_cropland"))
  ] <- 9L
  u_rank[!u_na & u_chr == "fill_linear_historical"] <- 8L
  u_rank[
    !u_na &
      u_chr %in%
        c(
          "fill_linear",
          "SSM_peer_stock",
          "SSM_proxy_stock",
          "SSM_local_stock"
        )
  ] <- 7L
  u_rank[!u_na & startsWith(u_chr, "DM_yield_estimate")] <- 6L
  u_rank[!u_na & u_chr == "imputed_cbs_ratio"] <- 5L
  u_rank[!u_na & startsWith(u_chr, "imputed_yield")] <- 4L
  u_rank[!u_na & startsWith(u_chr, "historical_")] <- 3L
  u_rank[!u_na & u_chr == "EuropeAgriDB"] <- 2L
  u_rank[!u_na & u_chr == "FAOSTAT_prod"] <- 1L
  idx <- if (is.character(source)) {
    data.table::chmatch(source, u)
  } else {
    match(source, u)
  }
  u_rank[idx]
}

.dedup_production <- function(df) {
  ctx <- .prod_enter_polity(
    df,
    drop_legacy = FALSE,
    .copy = data.table::is.data.table(df)
  )
  dt <- ctx$dt
  by_cols <- c("year", "polity_code", "item_prod_code", "unit")
  key_dt <- data.table::setDT(as.list(dt)[by_cols])
  if (anyDuplicated(key_dt, by = by_cols) == 0L) {
    rm(key_dt)
    if (!isTRUE(ctx$had_polity) && "polity_code" %in% names(dt)) {
      data.table::set(dt, j = "polity_code", value = NULL)
    }
    data.table::setDF(dt)
    attr(dt, ".internal.selfref") <- NULL
    return(whep_carry_access(tibble::as_tibble(dt), df))
  }
  is_dup <- duplicated(key_dt, by = by_cols) |
    duplicated(key_dt, by = by_cols, fromLast = TRUE)
  rm(key_dt)
  dup_idx <- which(is_dup)
  rm(is_dup)
  dup_cols <- intersect(c(by_cols, "source", "value"), names(dt))
  dup <- dt[dup_idx, dup_cols, with = FALSE]
  data.table::set(
    dup,
    j = ".src_rank",
    value = .prod_source_rank(dup[["source"]])
  )
  data.table::set(dup, j = ".orig_row", value = dup_idx)
  data.table::setorderv(dup, c(by_cols, ".src_rank", ".orig_row"))
  .warn_same_source_dupes(dup, by_cols, .already_dup = TRUE)
  keep_mask <- !duplicated(dup, by = by_cols)
  drop_idx <- dup[[".orig_row"]][!keep_mask]
  out <- dt[-drop_idx]
  if (!isTRUE(ctx$had_polity) && "polity_code" %in% names(out)) {
    data.table::set(out, j = "polity_code", value = NULL)
  }
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(out), df)
}

# `.dedup_production()` exists to arbitrate between competing SOURCES: two
# datasets reporting the same quantity for one key, of which the better-ranked
# one wins. Two rows carrying the SAME `source` are not that case -- nothing
# competes -- so they are either an exact duplicate or, as in whep#633, two
# territories that should have been summed upstream. Keeping one then discards
# real mass, and the only way to notice was to diff a full build against the
# raw pin (whep#650). This reports it; the arbitration itself is unchanged,
# because summing here would double-count a FAOSTAT aggregate that legitimately
# arrives alongside its own components. Expects `dt` already ordered by
# `c(by_cols, ".src_rank")`, so the first row of each key is the survivor.
.warn_same_source_dupes <- function(dt, by_cols, .already_dup = FALSE) {
  if (!isTRUE(getOption("whep.warn_prod_dupes", TRUE))) {
    return(invisible(NULL))
  }
  collided <- .same_source_collisions(dt, by_cols, .already_dup = .already_dup)
  if (nrow(collided) == 0L) {
    return(invisible(collided))
  }
  by_unit <- collided[,
    .(dropped = sum(dropped, na.rm = TRUE)),
    by = "unit"
  ]
  data.table::setorderv(by_unit, "dropped", order = -1L)
  bullets <- stats::setNames(
    paste(scales::comma(by_unit$dropped), by_unit$unit, "discarded"),
    rep("*", nrow(by_unit))
  )
  examples <- utils::head(collided, 3L)
  cli::cli_warn(c(
    "!" = paste0(
      "{nrow(collided)} production key{?s} ",
      "carr{cli::qty(nrow(collided))}{?ies/y} more than one row ",
      "from the {.emph same} {.field source}; only one is kept."
    ),
    "i" = "Same-source rows are not competing measurements, so this is a
           duplicate or an addend that was not summed upstream (whep#633),
           not source arbitration.",
    bullets,
    "i" = "First example{?s}: {.val {examples$label}}.",
    "i" = "Silence with {.code options(whep.warn_prod_dupes = FALSE)}."
  ))
  invisible(collided)
}

# One row per key that keeps a source with duplicate rows, carrying the value
# that dedup drops (group total minus the surviving first row).
.same_source_collisions <- function(dt, by_cols, .already_dup = FALSE) {
  needed <- c(by_cols, "source", "value")
  if (!all(needed %in% names(dt)) || nrow(dt) == 0L) {
    return(data.table::data.table(unit = character(), dropped = numeric()))
  }
  # Subset to duplicated keys first. The build hands this 6.3M rows of which
  # normally none is duplicated, and grouping that whole table by key costs
  # more than the dedup it reports on.
  if (isTRUE(.already_dup)) {
    dup <- dt[, c(by_cols, "source", "value"), with = FALSE]
  } else {
    if (anyDuplicated(dt, by = by_cols) == 0L) {
      return(data.table::data.table(unit = character(), dropped = numeric()))
    }
    is_dup <- duplicated(dt, by = by_cols) |
      duplicated(dt, by = by_cols, fromLast = TRUE)
    dup <- dt[is_dup, c(by_cols, "source", "value"), with = FALSE]
  }
  first_src <- dup[
    !duplicated(dup, by = by_cols),
    c(by_cols, "source"),
    with = FALSE
  ]
  hit_fs <- .bc_typed_match(dup, first_src, by_cols)
  keep_src <- first_src[["source"]][hit_fs]
  same_mask <- !is.na(dup[["source"]]) &
    !is.na(keep_src) &
    dup[["source"]] == keep_src
  collided <- dup[
    same_mask,
    .(rows = .N, dropped = sum(value[-1L], na.rm = TRUE)),
    by = by_cols
  ][rows > 1L]
  if (nrow(collided) == 0L) {
    return(collided)
  }
  geo_col <- intersect(c("polity_code", "area_code"), by_cols)[[1L]]
  collided[,
    label := paste0(
      "year ",
      year,
      ", ",
      if (identical(geo_col, "polity_code")) "polity " else "area ",
      .SD[[1L]],
      ", item ",
      item_prod_code,
      " (",
      rows,
      " rows)"
    ),
    .SDcols = geo_col
  ]
  collided[]
}

.show_prod_duplicates <- function(df) {
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  dt <- ctx$dt
  key_cols <- c("year", "polity_code", "item_prod_code", "unit")
  key_dt <- data.table::setDT(as.list(dt)[key_cols])
  if (anyDuplicated(key_dt, by = key_cols) == 0L) {
    dupes_dt <- dt[0L, c(key_cols, "source", "value"), with = FALSE]
  } else {
    is_dup <- duplicated(key_dt, by = key_cols) |
      duplicated(key_dt, by = key_cols, fromLast = TRUE)
    dupes_dt <- dt[is_dup, c(key_cols, "source", "value"), with = FALSE]
  }
  rm(key_dt)

  n_keys <- if (nrow(dupes_dt) == 0L) {
    0L
  } else {
    sum(!duplicated(dupes_dt, by = key_cols))
  }
  cli::cli_alert_info(
    "{n_keys} key{?s} with competing sources found."
  )
  # A key repeating one source is not a competition (whep#650), and
  # `pivot_wider()` below then puts a list in that source's cell instead of a
  # number. Name it, so the shape is explained rather than merely warned about.
  same_src_n <- if (nrow(dupes_dt) == 0L) {
    0L
  } else {
    sc <- dupes_dt[, list(.n_s = .N), by = c(key_cols, "source")]
    sum(sc[[".n_s"]] > 1L)
  }
  if (same_src_n > 0L) {
    cli::cli_alert_warning(
      "{same_src_n} of them repeat a single {.field source}, so that
       cell holds a list of values rather than one number: same-source rows
       are duplicates or unsummed addends, not competitors."
    )
  }

  if (nrow(dupes_dt) > 0L) {
    data.table::set(
      dupes_dt,
      j = ".src_rank",
      value = .prod_source_rank(dupes_dt[["source"]])
    )
    data.table::setorderv(dupes_dt, c(key_cols, ".src_rank"))
    data.table::set(dupes_dt, j = ".src_rank", value = NULL)
  }
  data.table::setDF(dupes_dt)
  attr(dupes_dt, ".internal.selfref") <- NULL
  out <- tibble::as_tibble(dupes_dt) |>
    tidyr::pivot_wider(
      names_from = source,
      values_from = value
    ) |>
    whep_carry_access(df)
  .prod_exit_polity(out, ctx, keep_polity = ctx$had_polity)
}

# Round to significant figures to absorb last-bit floating-point noise from
# parallel reductions (data.table gforce and multithreaded BLAS), which makes
# the build non-reproducible run-to-run, occasionally flipping a downstream QC
# flag. The chosen precision is far above the real precision of the source
# data, so no information is lost, while the noise sits well below the rounding
# unit and is fully absorbed.
#
# `digits` is build-specific: the raw production values carry ~1e-16 (single
# ULP) noise, so 9 s.f. is ample; the CBS balancing cascade
# (additions/subtractions with cancellation) amplifies that noise to ~1e-8
# relative, so the final CBS value rounds to 7 s.f. (half the rounding unit is
# ~70x the worst observed noise, guaranteeing the difference is absorbed).
.round_reproducible <- function(x, digits = 9) {
  signif(x, digits)
}

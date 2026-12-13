# Aggregate fao_trade (which uses item_code_trade) to CBS item codes.
# Returns a data.table with: year, area_code, item_cbs_code, element, unit,
# value.
#
# `unit` is part of the key, not a passenger. The FAOSTAT trade record is not
# uniformly denominated in mass: live animals are reported in `An` / `1000 An`
# and bees in `No`, and `whep::cbs_trade_codes` maps those onto the 20
# live-animal CBS items whose quantities are head counts. Summing across `unit`
# put 135.3 M head and colonies of bees into the same tonnes-denominated
# `value` column as 2.85 Gt of mass at 2010 -- between 4.3% and 11.6% of that
# column's total in every year 1961-2023 (whep#865). Consumers that need
# tonnes call `.mass_only_trade()`; nothing may read `value` without reading
# `unit`.
#
# `1000 An` is rescaled to `An` here rather than in `.normalise_units()`, which
# handles `1000 tonnes` but not this label, so the blast radius stays inside
# this aggregation. Without it broiler, duck, turkey, rabbit and rodent trade
# is a thousandfold low in its own unit, and item 1150 -- reported as
# `1000 An` up to 2013 and `An` from 2014 -- carries a 1000x step mid-series.
.aggregate_fao_trade_to_cbs <- function(fao_trade) {
  cbs_tc <- data.table::as.data.table(whep::cbs_trade_codes)
  items <- data.table::as.data.table(whep::items_full)[,
    .(item_cbs, item_cbs_code)
  ]
  items <- unique(items, by = "item_cbs")

  trade_bridge <- merge(
    cbs_tc[, .(item_code_trade, item_cbs)],
    items,
    by = "item_cbs",
    all.x = TRUE,
    sort = FALSE
  )
  trade_bridge <- unique(
    trade_bridge[!is.na(item_cbs_code), .(item_code_trade, item_cbs_code)]
  )

  dt <- data.table::copy(fao_trade)
  dt <- merge(
    dt,
    trade_bridge,
    by = "item_code_trade",
    all.x = TRUE,
    sort = FALSE
  )
  dt <- dt[!is.na(item_cbs_code) & element %in% c("import", "export")]
  dt[,
    value := data.table::fifelse(unit == "1000 An", value * 1000, value)
  ]
  dt[, unit := data.table::fifelse(unit == "1000 An", "An", unit)]
  dt[, source := "FAOSTAT_trade"]
  .sum_trade_provenance(dt, c(.cbs_trade_keys(), "unit")) |>
    data.table::as.data.table()
}

# The unit labels that denominate mass in WHEP's trade inputs. FAOSTAT trade
# totals report `t`; FishStat arrives already normalised to `tonnes` by
# `.normalise_units()`. Both are the same quantity, so both are kept and
# collapsed onto one key below.
.mass_trade_units <- function() {
  c("t", "tonnes")
}

# Reduce a unit-keyed trade aggregate to its mass rows and drop `unit`, so the
# result is the tonnes-denominated `(year, area_code, item_cbs_code, element,
# value)` contract the CBS trade imputation consumes. Rows in any other unit
# are head counts or colony counts, not mass; they are dropped with a warning
# naming what went, because silently adding them to the tonnes column is
# whep#865 and silently discarding them without saying so is how the mixup
# stayed invisible for as long as it did.
#
# The re-aggregation is not cosmetic: `t` and `tonnes` can both be present, and
# dropping `unit` without collapsing would leave two rows on a key that
# `.abort_if_trade_key_duplicated()` requires to be unique.
.mass_only_trade <- function(trade, source_label) {
  out <- .drop_non_mass_rows(trade, source_label)
  .sum_trade_provenance(out) |>
    data.table::as.data.table()
}

# Keep only the mass rows of a unit-carrying frame, saying what went. `unit`
# survives, so the caller decides its own aggregation key -- the two CBS
# callers keep `item_cbs` and `area`, which `.mass_only_trade()`'s fixed
# `(year, area_code, item_cbs_code, element)` contract does not.
#
# Filtering rather than summing is the whep#865 remedy: adding head counts to
# a tonnes column is the bug, and dropping them without a word is why it went
# unnoticed for as long as it did. Nothing downstream can catch it either --
# `check_supply_use_balance()` is row-wise and carries no unit dimension.
.drop_non_mass_rows <- function(df, source_label) {
  dt <- data.table::as.data.table(df)
  if (!rlang::has_name(dt, "unit")) {
    cli::cli_abort(c(
      "The {.val {source_label}} record has no {.field unit} column.",
      "i" = "A frame summed on {.field value} must carry the unit of the \\
             quantity it sums."
    ))
  }
  non_mass <- dt[!unit %in% .mass_trade_units()]
  if (nrow(non_mass) > 0L) {
    units <- sort(unique(as.character(non_mass$unit)))
    items <- length(unique(non_mass$item_cbs_code))
    cli::cli_warn(c(
      "Dropped {nrow(non_mass)} {.val {source_label}} trade row{?s} \\
       not denominated in mass.",
      "i" = "Unit{cli::qty(length(units))}{?s}: {.val {units}}.",
      "i" = "{items} CBS item{cli::qty(items)}{?s}, totalling \\
             {round(sum(non_mass$value, na.rm = TRUE))}.",
      "i" = "Live-animal trade is in head counts; the CBS {.field value} \\
             column is tonnes."
    ))
  }
  dt[unit %in% .mass_trade_units()]
}

# Read FishStat trade data (pre-aggregated to CBS items) from pins.
# Returns a data.table: year, area_code, item_cbs_code, element, value.
# Returns NULL if the pin is not registered yet.
.read_fishstat_trade <- function(years = NULL) {
  # Check if fishstat-trade is registered in whep_inputs
  if (!"fishstat-trade" %in% whep::whep_inputs$alias) {
    cli::cli_alert_info("fishstat-trade pin not registered, skipping")
    return(NULL)
  }

  dt <- .read_input("fishstat-trade", years = years, year_col = "Year")
  dt <- .fishstat_adopted_rows(dt)
  data.table::setnames(
    dt,
    c("Area Code", "Item Code", "Element", "Year", "Value", "Unit"),
    c("area_code", "item_cbs_code", "element", "year", "value", "unit")
  )
  dt[,
    element := data.table::fifelse(
      element == "Import quantity",
      "import",
      "export"
    )
  ]
  dt <- dt[element %in% c("import", "export")]

  .aggregate_to_polities(dt, item_cbs_code, source_label = "fishstat-trade")
}

.read_fao_trade <- function(years = NULL) {
  dt <- .extract_fao("faostat-trade-totals", years = years)
  if (!data.table::is.data.table(dt)) {
    data.table::setDT(dt)
  }
  data.table::setnames(
    dt,
    c("item_cbs", "item_cbs_code"),
    c("item_trade", "item_code_trade")
  )
  dt
}

# Resolve an iso3c + year table from a genuine historical trade source to the
# polity active in its own reported year, adding `area`, `area_code` -- the
# polity aggregation bucket -- and `polity_code`.
#
# Two authoritative routes, with no fake pre-1961 stand-ins:
# 1. Reporting-era rows covered by `polity_area_crosswalk` (`matched`/`manual`)
#    resolve through `.add_polity_columns_dt(backcast_anchor = -Inf)` so
#    FAOSTAT reporting-year transitions (e.g. Sudan 2011 -> `SUD-1956-2011`,
#    Ethiopia 1961 -> `ETH-1952-1993`) follow the upstream FAOSTAT map.
# 2. Pre-reporting rows outside the FAOSTAT map's era resolve directly against
#    `whep::polities` by `(iso3_code, year)` inside each polity's real
#    `[start_year, join_end_year)` span. Rows whose `iso3c` is unknown or whose
#    year predates every real polity for that ISO3 (e.g. `ROW 1830`, `GLP 1700`,
#    `PAK 1920`) stay `NA` and are dropped by the caller.
.resolve_hist_trade_polities <- function(dt) {
  dt <- data.table::copy(data.table::as.data.table(dt))
  if (!is.integer(dt$year)) {
    dt[, year := as.integer(year)]
  }
  area_bridge <- .iso3_area_code_bridge(years = unique(dt$year))
  data.table::setnames(area_bridge, "area_code_fao", "area_code")

  out <- merge(
    dt,
    area_bridge,
    by = c("iso3c", "year"),
    all.x = TRUE,
    sort = FALSE
  )
  out <- .add_polity_columns_dt(
    out,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE,
    backcast_anchor = -Inf
  )
  in_span <- !is.na(out$polity_code) &
    out$mapping_status %in% c("matched", "manual")
  out[!in_span, `:=`(polity_code = NA_character_, polity_name = NA_character_)]

  need_hist <- which(!in_span & !is.na(out$iso3c) & !is.na(out$year))
  if (length(need_hist) > 0L) {
    hist_hits <- .resolve_polities_by_iso3_year(
      out$iso3c[need_hist],
      out$year[need_hist]
    )
    out[
      need_hist,
      `:=`(
        polity_code = hist_hits$polity_code,
        polity_name = hist_hits$polity_name
      )
    ]
  }

  out[, area := polity_name]
  out[,
    area_code := data.table::fifelse(
      is.na(polity_code),
      NA_integer_,
      as.integer(polity_area_code)
    )
  ]
  keep <- unique(c(names(dt), "area", "area_code", "polity_code"))
  out[, keep, with = FALSE]
}

.resolve_polities_by_iso3_year <- function(iso3c, year) {
  n <- length(iso3c)
  empty <- list(
    polity_code = rep(NA_character_, n),
    polity_name = rep(NA_character_, n)
  )
  if (n == 0L) {
    return(empty)
  }
  p <- whep::polities
  alive <- .polity_is_live(.subset2(p, "wiki_status"))
  codes <- as.character(.subset2(p, "polity_code"))[alive]
  iso <- toupper(trimws(as.character(.subset2(p, "iso3_code"))[alive]))
  keep_p <- !is.na(iso) & nzchar(iso)
  if (!any(keep_p)) {
    return(empty)
  }
  codes <- codes[keep_p]
  iso <- iso[keep_p]
  pnames <- as.character(.subset2(p, "polity_name"))[alive][keep_p]
  pstart <- as.numeric(.subset2(p, "start_year"))[alive][keep_p]
  pend <- as.numeric(.subset2(p, "end_year"))[alive][keep_p]
  ptype <- as.character(.subset2(p, "polity_type"))[alive][keep_p]
  jend <- .polity_join_end_year(
    pend,
    NA_integer_,
    codes %in% .open_polity_codes()
  )
  type_rank <- match(
    ptype,
    c("national", "colonial", "aggregate", "subnational")
  )
  type_rank[is.na(type_rank)] <- 5L
  exact_stem <- sub("-.*", "", codes) == iso

  ord <- order(type_rank, as.integer(!exact_stem), -pstart)
  codes <- codes[ord]
  iso <- iso[ord]
  pnames <- pnames[ord]
  pstart <- pstart[ord]
  jend <- jend[ord]
  by_iso <- split(seq_along(iso), iso)

  q_iso <- toupper(trimws(as.character(iso3c)))
  q_yr <- as.numeric(year)
  keys <- vctrs::data_frame(iso = q_iso, yr = q_yr)
  grp <- vctrs::vec_group_id(keys)
  u_loc <- vctrs::vec_unique_loc(keys)

  hit_idx <- vapply(
    u_loc,
    function(i) {
      cand <- by_iso[[q_iso[i]]]
      if (is.null(cand) || is.na(q_yr[i])) {
        return(NA_integer_)
      }
      ok <- cand[pstart[cand] <= q_yr[i] & jend[cand] > q_yr[i]]
      if (length(ok) == 0L) NA_integer_ else ok[1L]
    },
    integer(1)
  )[grp]

  list(
    polity_code = ifelse(is.na(hit_idx), NA_character_, codes[hit_idx]),
    polity_name = ifelse(is.na(hit_idx), NA_character_, pnames[hit_idx])
  )
}

.read_historical_trade <- function(
  years = NULL,
  reference = NULL,
  scale_screen = .hist_trade_scale_choices(),
  reporter_reference = NULL
) {
  scale_screen <- rlang::arg_match(
    scale_screen,
    .hist_trade_scale_choices()
  )
  items <- data.table::as.data.table(whep::items_full)[,
    .(item_cbs, item_cbs_code)
  ]
  cbs_trade <- data.table::as.data.table(whep::cbs_trade_codes)

  # The exports pin holds reporter exports and the imports pin holds reporter
  # imports, so label each directly. An earlier version mirrored the flows,
  # which reversed the direction. Verified against the 1961 FAOSTAT overlap:
  # on the exports pin USA wheat is ~19.2 Mt (a known 17-19 Mt exporter) vs
  # ~0.2 Mt on the imports pin, and Egypt (an importer) is ~0.4 vs ~661.
  # `"correct"` judges a row against its neighbours in the same series, so it
  # reads the pins a neighbour window wider than the build and trims back
  # after the screen; otherwise a row at the edge of a short build would lose
  # the neighbours a full build gives it.
  read_years <- .hist_trade_read_years(years, scale_screen)
  exports <- .read_input(
    "historical-trade-exports",
    years = read_years,
    year_col = "year"
  )
  exports[, element := "export"]

  imports <- .read_input(
    "historical-trade-imports",
    years = read_years,
    year_col = "year"
  )
  imports[, element := "import"]

  dt <- data.table::rbindlist(
    list(exports, imports),
    use.names = TRUE,
    fill = TRUE
  )
  dt <- dt[
    !is.na(iso3) & measurement %in% c("1000 MT", "1000 tons")
  ]
  dt <- dt[,
    .(value = sum(value, na.rm = TRUE) * 1000),
    by = c("year", "iso3", "item_code", "element")
  ]
  data.table::setnames(
    dt,
    c("iso3", "item_code"),
    c("iso3c", "item_code_trade")
  )

  scale_log <- NULL
  if (!is.null(reference)) {
    dt <- .screen_hist_trade_scale(
      dt,
      reference,
      scale_screen,
      reporter_reference = reporter_reference,
      keep_years = if (identical(read_years, years)) NULL else years
    )
    scale_log <- attr(dt, "hist_trade_scale_log")
  }
  if (!identical(read_years, years)) {
    dt <- dt[year %in% years]
  }

  dt <- .resolve_hist_trade_polities(dt)
  dt <- merge(dt, cbs_trade, by = "item_code_trade", all.x = TRUE, sort = FALSE)
  dt <- merge(dt, items, by = "item_cbs", all.x = TRUE, sort = FALSE)
  dt <- .drop_hist_live_animals(dt)

  dt <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c(
      "year",
      "area",
      "area_code",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element"
    )
  ]
  dt[, unit := "tonnes"]
  # Pin the row order, for the reason `.extract_fao()` does: the two pins are
  # read through arrow's multi-threaded scanner and the `by=` aggregation above
  # emits groups in order of first appearance, so this table came back in a
  # session-dependent order -- 2 distinct orders over 7 sessions on the real
  # pins at 1950-1965, same 45,871 rows and same values each time (whep#420).
  # The `by=` key is unique, so the order is total.
  data.table::setorderv(
    dt,
    c(
      "year",
      "area_code",
      "item_cbs_code",
      "item_cbs",
      "element",
      "polity_code"
    )
  )
  out <- dt[!is.na(polity_code)]
  data.table::setattr(out, "hist_trade_scale_log", scale_log)
  out
}

# The pins only label a measurement, so every row read as mass is stamped
# "tonnes". A live-animal item (denominated in head counts in the CBS) that a
# pin reports in a mass measurement would enter the mass-only long CBS as
# tonnes of live animals next to head counts for the same item from 1961 on
# (whep#1409, same mechanism as whep#865). Drop them, naming item and years.
.drop_hist_live_animals <- function(dt) {
  live <- !is.na(dt$item_cbs_code) &
    dt$item_cbs_code %in% .live_animal_cbs_codes()
  if (any(live)) {
    dropped <- dt[live]
    items <- sort(unique(dropped$item_cbs))
    yrs <- range(dropped$year)
    cli::cli_inform(c(
      "i" = "Dropped {nrow(dropped)} historical trade row{?s} of \\
             live-animal item{cli::qty(length(items))}{?s} {.val {items}}, \\
             years {yrs[1]}-{yrs[2]}.",
      "i" = "The pins report them in a mass measurement but the CBS holds \\
             them in head counts."
    ))
  }
  dt[!live]
}

# The years `.read_historical_trade()` reads the pins over: the build's own,
# widened by the neighbour window when `"correct"` needs the neighbours.
.hist_trade_read_years <- function(years, scale_screen) {
  if (is.null(years) || scale_screen != "correct") {
    return(years)
  }
  window <- .hist_trade_neighbour_years()
  seq(min(years) - window, max(years) + window)
}

# What happens to a pre-1961 historical trade flow that no mass unit can make
# physical. See `.screen_hist_trade_scale()` for the bound and whep#1085 for
# the measurement.
.hist_trade_scale_choices <- function() {
  c("correct", "report", "drop", "abort")
}

# The bound the historical trade screen measures against: for each
# `(item_code_trade, element)`, the largest WORLD flow FAOSTAT records in the
# years the build is already reading, summed over reporters.
#
# It is a measured bound, not a chosen cap. World trade in agricultural
# commodities grew through the twentieth century, so a single country's flow
# in 1850-1960 exceeding the largest world flow FAOSTAT has ever published for
# the same item is not a quantity any mass unit can express.
#
# Only the mass rows can bound a tonnage: FAOSTAT trade also carries live
# animals in `An` / `1000 An`, and a head count is not a mass (whep#865).
.hist_trade_world_reference <- function(fao_trade) {
  empty <- data.table::data.table(
    item_code_trade = integer(),
    element = character(),
    world_max = numeric()
  )
  if (is.null(fao_trade) || nrow(fao_trade) == 0L) {
    return(empty)
  }
  dt <- .hist_trade_mass_rows(fao_trade)
  if (nrow(dt) == 0L) {
    return(empty)
  }
  world <- dt[,
    .(world = sum(value, na.rm = TRUE)),
    by = c("item_code_trade", "element", "year")
  ]
  world[,
    .(world_max = max(world, na.rm = TRUE)),
    by = c("item_code_trade", "element")
  ]
}

# The second, tighter bound, added for whep#1117: for each
# `(iso3c, item_code_trade, element)`, the largest flow FAOSTAT records for
# that SAME reporter, item and element.
#
# The world bound above is deliberately loose -- one reporter against the whole
# world -- so it sees only the very largest corrupt rows. Measured on the real
# pins at 1850-2023 it flags 1,693 rows, while 19,375 pre-1961 rows are larger
# than anything FAOSTAT ever records for their own reporter. The ten-fold USA
# block whep#1117 describes is almost entirely in that gap: USA raw sugar
# imports (item 162) run at 35-43 Mt over 1955-1959 against the pin's own
# 4.7 Mt at 1960 and FAOSTAT's 3.7 Mt at 1961, and world raw sugar imports are
# larger still, so the world bound never sees them.
#
# This bound is REPORTED ONLY and never drops or aborts, because it provably
# mixes two populations it cannot separate. Nineteenth-century Britain imported
# more flax fibre, cotton lint, linseed and cheese than modern Britain does, so
# a pre-1961 flow above the reporter's modern maximum is as often genuine
# history as it is a scale error. See `.screen_hist_trade_scale()`.
.hist_trade_reporter_reference <- function(fao_trade) {
  empty <- data.table::data.table(
    iso3c = character(),
    item_code_trade = integer(),
    element = character(),
    reporter_max = numeric()
  )
  if (is.null(fao_trade) || nrow(fao_trade) == 0L) {
    return(empty)
  }
  dt <- .hist_trade_mass_rows(fao_trade, "area_code")
  if (nrow(dt) == 0L) {
    return(empty)
  }
  dt <- dt[, .(area_code, year, item_code_trade, element, value)]
  if (!is.integer(dt$year)) {
    dt[, year := as.integer(year)]
  }
  bridge <- data.table::as.data.table(.iso3_year_area_bridge(
    years = unique(dt$year),
    code_col = "polity_area_code",
    include_unmapped = FALSE
  ))
  # Folded polity buckets (e.g., 206 -> SDN + SSD) expand intentionally to each
  # member ISO3 code, so allow the many-to-many join on (area_code, year).
  dt <- merge(
    dt,
    bridge,
    by = c("area_code", "year"),
    sort = FALSE,
    allow.cartesian = TRUE
  )
  dt[,
    .(reporter_max = max(value, na.rm = TRUE)),
    by = c("iso3c", "item_code_trade", "element")
  ]
}

# The FAOSTAT trade rows either bound may use: import and export flows carried
# in a mass unit. A head count in `An` / `1000 An` is not a mass and cannot
# bound a tonnage (whep#865).
.hist_trade_mass_rows <- function(fao_trade, extra_cols = character()) {
  dt <- data.table::as.data.table(fao_trade)
  needed <- c("item_code_trade", "element", "unit", "value", "year", extra_cols)
  if (!all(needed %in% names(dt))) {
    cli::cli_abort(c(
      "{.arg fao_trade} is missing {.field {setdiff(needed, names(dt))}}.",
      "i" = "The historical trade screen bounds a tonnage with a tonnage."
    ))
  }
  dt[unit %in% .mass_trade_units() & element %in% c("import", "export")]
}

# Screen the pre-1961 historical trade rows against that bound.
#
# whep#1085: the `historical-trade-exports` pin publishes item 831 ("Tobacco
# products nes") for the USA at 115,136 under a `"1000 MT"` label at 1951 --
# 115.1 Mt of tobacco products from one country in one year, against the
# 3.57 Mt of world tobacco production FAOSTAT records at 1961, the earliest
# year it covers. Nine of the pin's ten largest values are that one
# reporter-item. Three independent checks say the number is not a mass:
#
#   * mirror trade -- no reporter anywhere in the companion imports pin books
#     item 831 after 1909, and over 1900-1909 world imports are 1-3 kt against
#     2.8-25 Mt of exports;
#   * the source contradicts itself -- the same pin puts USA item 826
#     (unmanufactured tobacco, the raw material for 831) at 43-460 kt before
#     1931, and its own 1961 row for 831 is 4.722 kt, matching FAOSTAT's
#     4,722 t exactly;
#   * the block breaks at both ends -- x415 between 1892 and 1900, and /2911
#     between 1960 and 1961.
#
# No conversion factor repairs it. The same USA block over 1903-1960 carries a
# second defect, whep#1117: a x10 inflation interleaved with correct values in
# the same series -- USA cotton lint (767) alternates 1,524 / 16,437 / 2,160 /
# 25,291 against FAOSTAT's 1,450 at 1961, and USA raw sugar imports (162) sit
# at 35-43 Mt over 1955-1959 against the pin's own 4.7 Mt at 1960.
#
# That second defect is NOT repaired here either, and whep#1117 measured why a
# repair cannot be anchored from inside WHEP:
#
#   * the pin's 1961 layer is FAOSTAT verbatim -- all 18,531 overlapping
#     reporter-item-element rows agree to machine precision -- so the "FAOSTAT
#     anchor" bounds the LEVEL at one year and confirms no pre-1961 row;
#   * FAOSTAT starts in 1961 and every affected row is earlier, so no per-row
#     anchor exists at all;
#   * the only FAOSTAT-derived per-series bound, the reporter's own modern
#     maximum, cannot separate a scale error from genuine history: applying it
#     with the alternation whep#1117 describes selects 6,921 rows carrying
#     5,117 Mt as published, and would take 4,606 Mt of it away -- a quarter
#     of the 18,640 Mt the two pins carry before polity resolution -- while
#     including nineteenth-century British flax, cotton, linseed and cheese
#     imports that are simply larger than modern Britain's.
#
# So the pin is wrong at the producer and has to be fixed there, against the
# source the byte-copied `total_exports.csv` came from. This screen only
# refuses to consume it silently, and now reports the reporter-level class
# as well so the ten-fold block is visible at all.
#
# `method` is a policy, not an estimate: `"report"` keeps every value and only
# warns, so it moves no published number; `"drop"` removes the flagged rows;
# `"abort"` refuses to build; `"correct"` divides a flagged row by 10 only where
# that row's own mirror and neighbours prove a ten-fold slip, and drops the
# rest (see R/hist_trade_scale.R for the per-row rule). That is narrower than
# the blanket rescale ruled out above: it never touches a row within the world
# bound, never applies a factor other than 10, and applies 10 only where the
# pins' partner side and the same series agree for that row. There is still no
# "clamp" -- a clamped tonnage would be a fabricated one. `method` governs the
# world bound only; the reporter bound is informational under every setting,
# for the reason `.hist_trade_reporter_reference()` records.
.screen_hist_trade_scale <- function(
  dt,
  reference,
  method,
  reporter_reference = NULL,
  keep_years = NULL
) {
  method <- rlang::arg_match(method, .hist_trade_scale_choices())
  out <- data.table::as.data.table(dt)
  ref <- data.table::as.data.table(reference)
  if (nrow(ref) == 0L) {
    cli::cli_warn(c(
      "!" = "The historical trade scale screen has no FAOSTAT world reference.",
      "*" = "{.val {nrow(out)}} pre-1961 trade rows went unchecked.",
      "i" = "The reference comes from the FAOSTAT trade years the build
             reads, so a build that reads none cannot run it (whep#1085)."
    ))
    return(out)
  }
  out[ref, world_max := i.world_max, on = c("item_code_trade", "element")]
  out <- .add_hist_trade_reporter_max(out, reporter_reference)
  # `"correct"` classifies on every row it was given -- the neighbours may lie
  # outside the build -- and only then keeps the build's own years.
  if (method == "correct") {
    out <- .classify_hist_trade_scale(out)
  }
  if (!is.null(keep_years)) {
    out <- out[year %in% keep_years]
  }
  # The reporter class is restricted to the rows the CBS actually consumes
  # from these pins. `.prepare_trade_hist_source()` keeps `year < 1961`, and
  # the pins' 1961 layer is FAOSTAT verbatim, so including it would only
  # report the 46 rows where one ISO3 aggregates reporters FAOSTAT splits
  # (the USSR, Belgium-Luxembourg) -- a bridge artefact, not a scale error.
  .report_hist_trade_scale(
    out[!is.na(world_max) & value > world_max],
    out[year < 1961L & !is.na(reporter_max) & value > reporter_max],
    out,
    method
  )
  log <- .hist_trade_scale_log(out, method)
  if (method == "correct") {
    out <- .correct_hist_trade_scale(out)
    .inform_hist_trade_correct(log)
  }
  if (method == "drop") {
    out <- out[is.na(world_max) | value <= world_max]
  }
  out[, c("world_max", "reporter_max") := NULL]
  out <- out[]
  data.table::setattr(out, "hist_trade_scale_log", log)
  out
}

# Attach the reporter bound, leaving it all-`NA` when no reporter reference was
# supplied so the screen behaves exactly as it did before whep#1117.
.add_hist_trade_reporter_max <- function(out, reporter_reference) {
  reporter_ref <- if (is.null(reporter_reference)) {
    NULL
  } else {
    data.table::as.data.table(reporter_reference)
  }
  if (is.null(reporter_ref) || nrow(reporter_ref) == 0L) {
    out[, reporter_max := NA_real_]
    return(out)
  }
  out[
    reporter_ref,
    reporter_max := i.reporter_max,
    on = c("iso3c", "item_code_trade", "element")
  ]
  out
}

# Say what the screen found in terms a maintainer can act on: how much mass,
# which reporter-items, and what the other settings would have done instead.
#
# Two classes, reported together but acted on differently: `flagged` breaks the
# world bound and `method` governs it, `reporter_flagged` breaks only the
# reporter bound and is informational under every setting (whep#1117).
.report_hist_trade_scale <- function(
  flagged,
  reporter_flagged,
  all_rows,
  method
) {
  # The reporter class first, so it is still on record when the world class
  # aborts the build.
  .warn_hist_trade_reporter(reporter_flagged)
  .signal_hist_trade_world(flagged, all_rows, method)
  invisible(flagged)
}

.signal_hist_trade_world <- function(flagged, all_rows, method) {
  if (nrow(flagged) == 0L) {
    return(invisible(flagged))
  }
  worst <- flagged[order(-value)][seq_len(min(3L, nrow(flagged)))]
  labels <- paste0(
    worst$iso3c,
    " item ",
    worst$item_code_trade,
    " ",
    worst$year,
    " = ",
    round(worst$value / 1e6, 1),
    " Mt vs ",
    round(worst$world_max / 1e6, 1),
    " Mt world"
  )
  bullets <- c(
    "!" = paste0(
      "{nrow(flagged)} pre-1961 trade row{?s} cannot be the tonnage the ",
      "{.val 1000 MT} label claims."
    ),
    "*" = paste0(
      "Each exceeds the largest world flow FAOSTAT records for its item; ",
      "{.val {paste0(round(sum(flagged$value) / 1e6, 1), ' Mt')}} over ",
      "{.val {sort(unique(flagged$iso3c))}}."
    ),
    "*" = "Largest: {.val {labels}}.",
    "*" = paste0(
      "{.val {paste0(sum(is.na(all_rows$world_max)), ' rows')}} had no ",
      "FAOSTAT reference and went unchecked."
    ),
    "i" = paste0(
      "{.arg hist_trade_scale} is {.val {method}}; ",
      "{.val {setdiff(.hist_trade_scale_choices(), method)}} also select",
      "able. The pin is wrong at the producer (whep#1085); only ",
      "{.val correct} repairs a row, and only a proven ten-fold slip."
    )
  )
  if (method == "abort") {
    cli::cli_abort(bullets, class = "whep_hist_trade_scale")
  }
  cli::cli_warn(bullets, class = "whep_hist_trade_scale")
  invisible(flagged)
}

# The reporter class is the one that makes whep#1117's ten-fold block visible.
# It is never dropped and never aborts: the same bound also catches pre-modern
# flows genuinely larger than the reporter's modern maximum, and nothing
# available offline separates the two.
.warn_hist_trade_reporter <- function(reporter_flagged) {
  if (nrow(reporter_flagged) == 0L) {
    return(invisible(reporter_flagged))
  }
  reporters <- sort(unique(reporter_flagged$iso3c))
  mass <- paste0(round(sum(reporter_flagged$value) / 1e6, 1), " Mt")
  cli::cli_warn(
    c(
      "!" = paste0(
        "{nrow(reporter_flagged)} pre-1961 trade row{?s} {?is/are} larger ",
        "than any flow FAOSTAT records for the same reporter, item and ",
        "element."
      ),
      "*" = paste0(
        "{.val {mass}} over {cli::qty(length(reporters))}",
        "{length(reporters)} reporter{?s}, {.val {utils::head(reporters, 5L)}}",
        " first."
      ),
      "i" = paste0(
        "Reported only, never dropped: this class mixes the ten-fold scale ",
        "corruption of whep#1117 with pre-modern flows that genuinely exceed ",
        "the reporter's modern maximum, and no offline anchor separates ",
        "them. The repair belongs at the pin's producer."
      )
    ),
    class = "whep_hist_trade_reporter_scale"
  )
  invisible(reporter_flagged)
}

# -- Recover trade the CBS row set cannot see ----------------------------------

# `.cbs_impute_trade()` LEFT-joins the crosswalked FAOSTAT/FishStat trade onto
# the pivoted CBS, so it can FILL an (area, item, year) the CBS already carries
# but never CREATE one. The row set is whatever the balance sheets and
# production already produced, so an area that imports an item its balance
# sheet omits loses that import outright -- Singapore's 2010 basket is 72
# tonnes-denominated items and 2.56 Mt of net imports short (whep#762).
#
# These helpers emit the missing `import`/`export` rows so the join has
# something to land on. They run under every `trade_recovery` but `"none"`,
# and are deliberately narrower than "every key the
# trade record carries". Each restriction below is what makes
# the created row balanceable rather than a fabrication:
#
# * **Live animals are excluded.** Their CBS quantities are head counts, not
#   tonnes (`items_cbs$item_type`). The unit mixing this used to guard against
#   is now handled upstream -- `.mass_only_trade()` drops every non-mass row
#   before this function sees the record (whep#865), and it is the wider guard
#   of the two, because it also catches CBS 1171 ("Animals live nes", reported
#   in `An` but typed `other`, so absent from `.live_animal_cbs_codes()`). The
#   item-type exclusion stays for the second, independent reason: the wide CBS
#   already gets its live-animal rows, in heads and from bilateral trade, via
#   `get_livestock_cbs()`, so creating them here would duplicate that key.
# * **No export beyond the import.** A created row has no production, so an
#   export larger than its import has nothing to come from: left alone, the
#   balancing cascade closes the identity by inventing production, and
#   `check_supply_use_balance()` then passes on fabricated tonnage. So a net
#   exporter is either passed through with its export capped at its import
#   (`"pass_through"`) or not created (`"net_import"`); see
#   `.cbs_recovery_net_exports()`. Measured on a 2005-2015 build at 2010,
#   there were 107 such pairs: 3.20 Mt of exports against 1.04 Mt of imports.
#   2.33 Mt of those exports was Meat Meal (2112) in 38 rendering countries,
#   before its FAOSTAT balance for 1961-2013 was restored (whep#1450); the
#   rest is mostly Singapore's re-exports of cocoa, maize, beer and coffee.
#   No food supply depends on the choice, because the domestic supply is zero
#   either way. The one exception is a by-product WHEP has no other source of
#   production for: `"byproduct_residual"`, the default, keeps its export and
#   lets the balance impute the production behind it.
# * **Only (year, area) buckets the CBS already covers**, so the `area` label
#   comes from the CBS rows themselves instead of a year-free lookup that
#   would relabel a merged bucket -- one `area_code`, one `area` (whep#563).
# * **Only area-years the area vocabulary reports.** FishStat keys Belgium 255
#   from 1976, while every FAOSTAT product keys that territory 15
#   (Belgium-Luxembourg) until 1999 and splits 255/256 only at 2000. Creating
#   the 255 row would put two overlapping reporting areas on one territory-year
#   rather than fill a gap, so those 459 rows / 6,948.4 kt stay uncreated
#   (whep#884). This restriction is stated here rather than left implicit in
#   the label join above, because the label join is exactly what a widening of
#   the "areas the CBS already covers" rule (whep#867) would replace.
.cbs_trade_recovery_rows <- function(
  cbs,
  fao_trade_cbs,
  years,
  method = .cbs_trade_recovery_choices()
) {
  method <- rlang::arg_match(method, .cbs_trade_recovery_choices())
  candidates <- .cbs_trade_only_candidates(cbs, fao_trade_cbs, years) |>
    .cbs_recovery_net_exports(method)

  candidates |>
    tidyr::pivot_longer(
      c("import", "export"),
      names_to = "element",
      values_to = "value"
    ) |>
    dplyr::filter(.data$value > 0) |>
    .cbs_recovery_provenance(fao_trade_cbs) |>
    dplyr::select(
      year,
      area_code,
      item_cbs_code,
      element,
      area,
      item_cbs,
      value,
      source,
      fao_flag
    )
}

# The provenance of a recovered row is the provenance of the trade record that
# supplied it (whep#1650). It used to be the literal `"FAOSTAT_trade"` with no
# flag, whatever the dataset, so FishStat rows were booked as FAOSTAT ones and
# an export the recovery had capped read as the record's own number.
#
# * A value equal to the record's carries the record's `source` and
#   `fao_flag`, as supplied. Absent metadata stays NA: an unlabelled record is
#   unknown, not FAOSTAT.
# * A value that differs from the record's -- only an export capped at its
#   import by `.cbs_recovery_net_exports()` -- is no longer the observation.
#   Its `source` keeps the lineage with a `_capped_at_import` suffix, the
#   suffix convention of the derived `FAOSTAT_FBS_Old_scaled` and
#   `FAOSTAT_FBS_New_rebased`, and it carries no observation flag.
#
# The join is on the numeric `area_code` bucket, the same transitional adapter
# the recovery itself keys on (whep#458); it adds no territorial matching of
# its own. Each candidate key is unique in the record, which
# `.abort_if_trade_key_duplicated()` has already enforced.
.cbs_recovery_provenance <- function(rows, fao_trade_cbs) {
  if (nrow(rows) == 0L) {
    return(dplyr::mutate(rows, source = character(), fao_flag = character()))
  }
  keys <- c("year", "area_code", "item_cbs_code", "element")
  record <- tibble::as_tibble(fao_trade_cbs) |>
    ensure_columns(
      tibble::tibble(source = character(), fao_flag = character())
    ) |>
    dplyr::semi_join(rows, by = keys) |>
    dplyr::select(
      dplyr::all_of(c(keys, "source", "fao_flag")),
      record_value = "value"
    )
  rows |>
    dplyr::left_join(record, by = keys, relationship = "one-to-one") |>
    dplyr::mutate(
      changed = .data$value != .data$record_value,
      source = dplyr::if_else(
        .data$changed,
        .capped_source_label(.data$source),
        .data$source
      ),
      fao_flag = dplyr::if_else(.data$changed, NA_character_, .data$fao_flag)
    ) |>
    dplyr::select(-"changed", -"record_value")
}

# `"FishStat_trade"` -> `"FishStat_trade_capped_at_import"`, per dataset when
# the record names several. An unlabelled record still yields a label that
# says the value is derived, without claiming a dataset for it.
.capped_source_label <- function(source) {
  suffix <- "_capped_at_import"
  dplyr::if_else(
    is.na(source),
    paste0("trade", suffix),
    paste0(
      stringr::str_replace_all(source, " \\+ ", paste0(suffix, " + ")),
      suffix
    )
  )
}

# The (year, area, item) keys the trade record carries and the CBS does not,
# restricted as documented above and labelled from the CBS itself.
.cbs_trade_only_candidates <- function(cbs, fao_trade_cbs, years) {
  empty <- tibble::tibble(
    year = numeric(),
    area_code = integer(),
    item_cbs_code = numeric(),
    area = character(),
    item_cbs = character(),
    import = numeric(),
    export = numeric()
  )
  if (is.null(fao_trade_cbs) || nrow(fao_trade_cbs) == 0L) {
    return(empty)
  }

  trade <- data.table::as.data.table(fao_trade_cbs)
  trade <- trade[
    year %in%
      years &
      element %in% c("import", "export") &
      !item_cbs_code %in% .live_animal_cbs_codes()
  ]
  covered <- unique(
    data.table::as.data.table(cbs)[, .(year, area_code, item_cbs_code)]
  )
  trade <- trade[!covered, on = c("year", "area_code", "item_cbs_code")]
  trade <- .drop_off_window_trade(trade)
  if (nrow(trade) == 0L) {
    return(empty)
  }

  .abort_if_trade_key_duplicated(trade)
  data.table::dcast(
    trade,
    year + area_code + item_cbs_code ~ element,
    value.var = "value",
    fill = 0
  ) |>
    tibble::as_tibble() |>
    ensure_columns(
      empty[, c("import", "export")],
      defaults = list(import = 0, export = 0)
    ) |>
    .label_recovered_rows(cbs)
}

# What a candidate whose export is not below its import becomes, by method.
# A key that only exports has no supply to create a row from, so it is dropped
# under every method -- except a residual by-product under
# `"byproduct_residual"`, below.
#
# * `"pass_through"` keeps the row and caps its export at its import, so the
#   row passes its imports straight on: domestic supply 0, nothing produced,
#   nothing drawn from stock. The export the record carries beyond that has no
#   supply in the balance, and is dropped with its tonnage reported. This is
#   the rule FABIO applies to the CBS rows it creates from trade (meat, hides,
#   wool, silk): "reduce exports where they exceed total supply", with supply
#   = production + imports (fineprint-global/fabio, branch
#   data-2010-current, `R/03_1a_build_cbs.R`, lines 498-500 at 66a9298d).
# * `"byproduct_residual"` is `"pass_through"`, except for the items in
#   `.cbs_residual_byproducts()`: their full export is kept, export-only keys
#   included, and production stays missing, so `.reestimate_domestic_supply()`
#   imputes it as export - import, the residual it already gives those items
#   wherever FAOSTAT's balance carries a row without a production (whep#1450).
# * `"net_import"` keeps only net importers (whep#864): the net exporter's
#   import and export are both dropped.
#
# A net importer is the same under all three.
.cbs_recovery_net_exports <- function(candidates, method) {
  if (method == "net_import") {
    return(dplyr::filter(candidates, .data$import > .data$export))
  }
  candidates <- candidates |>
    dplyr::mutate(
      residual = method == "byproduct_residual" &
        .data$item_cbs_code %in% .cbs_residual_byproducts()
    ) |>
    dplyr::filter(.data$import > 0 | .data$residual)
  excess <- pmax(candidates$export - candidates$import, 0)
  .report_recovery_excess(excess, candidates$residual)
  candidates |>
    dplyr::mutate(
      export = dplyr::if_else(
        .data$residual,
        .data$export,
        pmin(.data$export, .data$import)
      )
    ) |>
    dplyr::select(-"residual")
}

# Name the tonnage each branch of `.cbs_recovery_net_exports()` decided on:
# the export cut for want of supply, and the export kept as imputed production.
.report_recovery_excess <- function(excess, residual) {
  capped <- sum(excess > 0 & !residual)
  if (capped > 0L) {
    cli::cli_alert_info(
      "Capped {capped} recovered export{?s} at {cli::qty(capped)}{?its/their} \
       import, dropping {round(sum(excess[!residual]))} t of export with no \
       supply in the balance (whep#762)."
    )
  }
  kept <- sum(excess > 0 & residual)
  if (kept > 0L) {
    cli::cli_alert_info(
      "Kept {kept} by-product export{?s} beyond {cli::qty(kept)}{?its/their} \
       import, {round(sum(excess[residual]))} t the balance books as \
       production (whep#1450)."
    )
  }
  invisible(excess)
}

# Items whose production WHEP has no source for once FAOSTAT's balance for them
# ends, so the trade record is the only evidence of it. Meat Meal (2112) is a
# rendering by-product of slaughter: FAOSTAT's old commodity balances carry it
# for 1961-2013 (as 2749, remapped in `.fix_item_codes()`), the Food Balances
# from 2014 do not, and nothing in WHEP's processing produces it. An area that
# exports more of it than it imports must have rendered the difference.
.cbs_residual_byproducts <- function() {
  2112
}

# Trade rows whose `(area_code, year)` the area vocabulary does not report
# cannot become CBS rows: the territory already reports under another code in
# those years, so a created row duplicates it instead of filling a gap. Dropped
# with the tonnage named, because the alternative -- harmonising the source onto
# the vocabulary WHEP's CBS uses -- is a science decision (whep#884), not
# something this step may take silently.
.drop_off_window_trade <- function(trade) {
  keys <- .off_window_area_keys(trade)
  if (nrow(keys) == 0L) {
    return(trade)
  }
  keep <- trade[!keys[, .(area_code, year)], on = c("area_code", "year")]
  dropped <- nrow(trade) - nrow(keep)
  tonnes <- round(
    sum(trade$value, na.rm = TRUE) - sum(keep$value, na.rm = TRUE)
  )
  areas <- sort(unique(keys$area_code))
  area_list <- paste(areas, collapse = ", ")
  cli::cli_alert_info(
    "Not recovering {dropped} trade row{?s} ({tonnes} t) in \\
     area{?s} {area_list}: no reporting area lands on \\
     {cli::qty(length(areas))}{?it/them} in those years, so a created row \\
     would duplicate the territory that does (whep#884)."
  )
  keep
}

# One `(year, area_code, item_cbs_code, element)` per trade row, or the dcast
# below silently sums two records into one created row. The bridge in
# `.aggregate_fao_trade_to_cbs()` already aggregates on exactly this key, so a
# duplicate here means the key stopped being the key -- the shape of whep#164
# and whep#240, and the reason this is an abort and not a warning.
.abort_if_trade_key_duplicated <- function(trade) {
  key <- c("year", "area_code", "item_cbs_code", "element")
  duplicated_rows <- sum(duplicated(trade, by = key))
  if (duplicated_rows > 0L) {
    cli::cli_abort(c(
      "Crosswalked trade is not unique per {.val {key}}.",
      "x" = "{duplicated_rows} duplicate{?s} would be summed into one row.",
      "i" = "Aggregate the trade record before recovering CBS rows."
    ))
  }
  invisible(trade)
}

# The `area` label is a property of the (year, area_code) bucket, so it is read
# from the CBS rows of that same bucket -- an inner join, which also enforces
# the "areas the CBS already covers" restriction. The item label is year-free
# and comes from the canonical lookup, so an item the CBS names nowhere (Meat
# Meal, 2112, after 2013, when FAOSTAT's balance for it ends) still gets one.
.label_recovered_rows <- function(candidates, cbs) {
  areas <- data.table::as.data.table(cbs)[,
    .(year, area_code, area)
  ] |>
    unique() |>
    tibble::as_tibble()
  .abort_if_area_label_ambiguous(areas)

  candidates |>
    dplyr::inner_join(areas, by = c("year", "area_code")) |>
    add_item_cbs_name(name_column = "item_cbs")
}

# One `area_code` must carry one `area` label in a given year (whep#563).
.abort_if_area_label_ambiguous <- function(areas) {
  ambiguous <- areas |>
    dplyr::count(year, area_code) |>
    dplyr::filter(.data$n > 1L)
  if (nrow(ambiguous) > 0L) {
    cli::cli_abort(c(
      "{nrow(ambiguous)} (year, area_code) bucket{?s} carr{?ies/y} more than \\
       one {.field area} label.",
      "i" = "Recovered rows would split the bucket."
    ))
  }
  invisible(areas)
}

# CBS items denominated in head counts rather than tonnes.
.live_animal_cbs_codes <- function(items_cbs = whep::items_cbs) {
  items_cbs |>
    dplyr::filter(
      item_type %in% c("livestock", "livestock_meat", "livestock_draft")
    ) |>
    dplyr::pull(item_cbs_code) |>
    unique()
}

.cbs_bind_recovered <- function(cbs, recovered) {
  if (nrow(recovered) == 0L) {
    cli::cli_alert_info("No trade-only CBS rows to recover.")
    return(cbs)
  }
  # Last line of defence, and the reason it is an abort: a recovered row for an
  # area-year the vocabulary does not report is a duplicated territory in the
  # published CBS, which no downstream check would flag as one (whep#884).
  .abort_if_off_window_areas(recovered, what = "CBS row")
  areas <- length(unique(recovered$area_code))
  items <- length(unique(recovered$item_cbs_code))
  cli::cli_alert_info(
    "Recovered {nrow(recovered)} trade-only CBS row{?s} \\
     ({items} item{?s}, {areas} area{?s})."
  )
  absent <- setdiff(names(cbs), names(recovered))
  if (length(absent) > 0L) {
    cli::cli_alert_info(
      "Recovered rows carry no {.field {absent}}: the trade record does not \\
       supply {cli::qty(length(absent))}{?it/them}, so {?it is/they are} \\
       left missing."
    )
  }
  data.table::rbindlist(
    list(
      data.table::as.data.table(cbs),
      .cbs_recovered_to_schema(recovered, cbs)
    ),
    use.names = TRUE
  )
}

# A created row can only carry what the trade record gives it, so every other
# column of the frame it is bound onto has to be completed from that frame's
# own prototype: `rbindlist()` aborts on a column one side lacks. `fao_flag`
# was that column -- it arrived on the CBS and on the source lookup in
# whep#1037, after the recovery step of whep#864, and turned
# `trade_recovery = "net_import"` from working into an abort on the real frame
# while every fixture (all flagless) stayed green. The recovered rows now carry
# the flag their trade record supplied (whep#1650), so the reverse also holds:
# a column the frame does not have, such as `fao_flag` on a flagless CBS, is
# dropped rather than aborting the bind.
.cbs_recovered_to_schema <- function(recovered, frame) {
  recovered <- tibble::as_tibble(recovered)
  recovered <- recovered[, intersect(names(recovered), names(frame))]
  absent <- setdiff(names(frame), names(recovered))
  if (length(absent) == 0L) {
    return(recovered)
  }
  ensure_columns(recovered, tibble::as_tibble(frame)[0L, absent])
}

# The source lookup is frozen before the recovered rows exist, so their
# provenance has to be appended or every recovered element ships `source = NA`.
# Their keys are absent from the CBS by construction, so the lookup stays
# unique on its key.
.add_recovered_sources <- function(src_lookup, recovered) {
  if (nrow(recovered) == 0L) {
    return(src_lookup)
  }
  by_cols <- c("year", "area_code", "item_cbs_code", "element")
  # The lookup carries `fao_flag` whenever the CBS does (whep#1037), so the
  # recovered rows are completed to its schema for the same reason the bind
  # above completes them to the CBS's.
  rows <- .cbs_recovered_to_schema(recovered, src_lookup)
  cols <- intersect(names(src_lookup), c(by_cols, "source", "fao_flag"))
  data.table::rbindlist(
    list(
      src_lookup,
      data.table::as.data.table(rows)[, cols, with = FALSE]
    ),
    use.names = TRUE
  ) |>
    unique(by = by_cols)
}

# The answers to "an area trades an item its CBS has no row for", default
# first. `"byproduct_residual"` is `"pass_through"` that keeps a residual
# by-product's net export as production (whep#1450); `"pass_through"` creates
# the row, capping a net exporter's export at its import; `"net_import"`
# creates it for net importers only (whep#864); `"none"` drops the trade, the
# behaviour before whep#762, and stays selectable for sensitivity work and to
# reproduce an earlier build. One helper, so the default cannot drift between
# `build_commodity_balances()`, `get_wide_cbs()`, `get_processing_coefs()` and
# `build_io_model()`: a caller of one and a caller of another must get the
# same CBS unless they ask otherwise.
.cbs_trade_recovery_choices <- function() {
  c("byproduct_residual", "pass_through", "net_import", "none")
}

# -- Tier-1 trade fill: what a CBS zero does to a positive trade record --------

# The two answers to "the CBS says zero and the trade record says a positive
# number", most-trusted first. `"prefer_record"` is the default: a zero is
# often not an observation, and a measured positive flow outranks one that is
# not. `"keep"` is the pre-whep#866 behaviour and stays selectable.
.cbs_trade_zero_choices <- function() {
  c("prefer_record", "keep")
}

# Tier 1 of the trade imputation. `dplyr::coalesce()` replaces only `NA`, so a
# CBS row carrying `0` keeps the zero even when the crosswalked trade record
# for the same `(year, area_code, item_cbs_code)` carries a positive quantity
# (whep#866). `"prefer_record"`, the default, takes the record instead:
#
# * `"prefer_record"` -- a positive trade record outranks a CBS zero. A
#   non-zero CBS value is never overwritten, and a zero trade record never
#   overwrites anything, so this only ever adds trade.
# * `"keep"` -- the pre-whep#866 behaviour: the balance sheet outranks the
#   trade record, zero included. Kept selectable for sensitivity work and to
#   reproduce a build made before the default changed.
#
# What the flags say about those zeros, measured at 2010 on the real pins: not
# one of them is an official observation. 4,129 of the 4,493 import conflicts
# (9.42 of 9.70 Mt) come from `faostat-fbs-new` carrying FAO flag `"I"`
# (imputed), 328 from `faostat-fbs-old` carrying the legacy `"S"`
# (standardized), and 36 from WHEP's own mean of non-primary sources. The
# export side is the same shape: 3,771 conflicts, 10.27 Mt, all `"I"`/`"S"`.
# Neither food-balance vintage carries a single flag `"A"` on an import or
# export row in 2010, so the flag cannot separate "FAO looked and it was zero"
# from "FAO filled a hole with zero" -- the whole column is derived. What FAO
# does document is what its own imputed zero means:
#
#   "In case of a missing value replaced by FAO with a 0 because the phenomenon
#    is assumed negligible for the considered unit, the flag to use is 'I'
#    (imputed) and NOT 'N - not significant'."
#     -- FAO, Statistical Standard Series: Observation Status Code List,
#        Version 4, endorsed by DCG-T on 10 July 2025, guidance for flag "I".
#
# That is why the default trusts the measured flow. It is not free, and the
# cost is booked where the balance closes rather than hidden: 2,654 of the
# import conflicts (5.88 Mt) sit on a row with no production, and 1,885 export
# conflicts (5.85 Mt) do too, so the cascade covers those with imputed
# production and stock withdrawals -- at 2010, +1.54 Mt of production and
# -3.77 Mt of stock variation. `check_supply_use_balance()` still passes on
# every row, because the identity is what the cascade closes.
#
# The figures above were measured while `cbs_trade_codes` still mapped ten
# FAOSTAT group totals onto CBS items, and CBS 2657 "Beverages, Fermented" was
# 5.75 Mt of that import total. It was a double count, but not of the kind
# first suspected (FAO standardising the flow into a primary equivalent): the
# trade record's group 1895 "Beverages" -- beer, wine, spirits, soft drinks,
# waters -- was summed onto 2657 next to 2657's own members (26, 39, 66, 82,
# 86, 517). Those members give 0.64 Mt of world import at 2010, which is what
# the food balance sheet itself reports (0.63 Mt), so the balance sheet was
# right and the "recovered" tonnage was the group. The group rows are gone
# from the crosswalk (whep#960); with them, the conflicts over 2009-2011 fall
# from 24,362 keys / 66.7 Mt to 24,031 keys / 24.1 Mt.
.fill_tier1_trade <- function(cbs_value, trade_value, trade_zero) {
  filled <- dplyr::coalesce(cbs_value, trade_value)
  if (trade_zero == "keep") {
    return(filled)
  }
  dplyr::if_else(
    .is_trade_zero_conflict(filled, trade_value),
    trade_value,
    filled
  )
}

# A CBS value of exactly zero facing a positive trade record. `NA` on either
# side is not a conflict: a missing CBS value is what `coalesce()` fills, and a
# missing record has nothing to offer.
.is_trade_zero_conflict <- function(cbs_value, trade_value) {
  !is.na(cbs_value) &
    cbs_value == 0 &
    !is.na(trade_value) &
    trade_value > 0
}

# Say out loud how much trade the kept zeros discard, whichever branch is
# selected. Under `"keep"` this is the only trace the loss leaves: the rows do
# not go missing, they just stay at zero, so nothing downstream can tell them
# apart from a genuine absence of trade.
.report_trade_zero_conflicts <- function(wide) {
  conflicts <- .count_trade_zero_conflicts(wide)
  if (conflicts$pairs == 0L) {
    return(invisible(wide))
  }
  pairs <- conflicts$pairs
  tonnes <- round(conflicts$tonnes)
  cli::cli_alert_info(
    "CBS trade zeros against a positive trade record: \\
     {pairs} key{?s}, {tonnes} tonnes."
  )
  invisible(wide)
}

# One count over both elements. `NA` is not a conflict -- that is the case
# `coalesce()` already fills.
.count_trade_zero_conflicts <- function(wide) {
  hit_import <- .is_trade_zero_conflict(wide$import, wide$fao_trade_import)
  hit_export <- .is_trade_zero_conflict(wide$export, wide$fao_trade_export)
  list(
    pairs = sum(hit_import) + sum(hit_export),
    tonnes = sum(wide$fao_trade_import[hit_import]) +
      sum(wide$fao_trade_export[hit_export])
  )
}

# -- Impute trade + domestic supply --------------------------------------------

.cbs_impute_trade <- function(
  cbs_raw3,
  fao_trade_cbs = NULL,
  src_lookup = NULL,
  trade_zero = "prefer_record"
) {
  trade_zero <- rlang::arg_match(trade_zero, .cbs_trade_zero_choices())
  # Save source provenance before pivot cycle
  if (is.null(src_lookup)) {
    src_lookup <- .extract_source_lookup(cbs_raw3)
  }

  destiny_list <- c(
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )

  # --- Tier 1: FAOSTAT trade dataset (aggregated to CBS items) ---
  # Prepare import/export lookup from standalone FAOSTAT trade data.
  if (!is.null(fao_trade_cbs) && nrow(fao_trade_cbs) > 0L) {
    fao_imp <- fao_trade_cbs[fao_trade_cbs$element == "import", ]
    fao_exp <- fao_trade_cbs[fao_trade_cbs$element == "export", ]

    fao_imp_lookup <- fao_imp |>
      dplyr::select(
        year,
        area_code,
        item_cbs_code,
        fao_trade_import = value
      )
    fao_exp_lookup <- fao_exp |>
      dplyr::select(
        year,
        area_code,
        item_cbs_code,
        fao_trade_export = value
      )

    # Items that exist anywhere in FAOSTAT trade (for tier 2 eligibility)
    tradeable_items <- unique(fao_trade_cbs$item_cbs_code)
  } else {
    fao_imp_lookup <- NULL
    fao_exp_lookup <- NULL
    tradeable_items <- integer(0)
  }

  wide <- cbs_raw3 |>
    .drop_cbs_provenance() |>
    tidyr::pivot_wider(
      names_from = element,
      values_from = value,
      values_fill = NA
    )

  for (destiny in destiny_list) {
    if (!destiny %in% names(wide)) {
      wide[[destiny]] <- 0
    }
  }
  for (balance_col in c("production", "import", "export", "stock_variation")) {
    if (!balance_col %in% names(wide)) {
      wide[[balance_col]] <- NA_real_
    }
  }

  wide <- wide |>
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(destiny_list),
        ~ tidyr::replace_na(., 0)
      ),
      # Domestic supply from destiny sums
      domestic_supply = food +
        other_uses +
        feed +
        processing +
        processing_primary +
        seed
    )

  # Join FAOSTAT trade lookups
  if (!is.null(fao_imp_lookup)) {
    wide <- wide |>
      dplyr::left_join(
        fao_imp_lookup,
        by = c("year", "area_code", "item_cbs_code")
      ) |>
      dplyr::left_join(
        fao_exp_lookup,
        by = c("year", "area_code", "item_cbs_code")
      )
  } else {
    wide <- wide |>
      dplyr::mutate(
        fao_trade_import = NA_real_,
        fao_trade_export = NA_real_
      )
  }

  .report_trade_zero_conflicts(wide)

  wide <- wide |>
    dplyr::mutate(
      # Tier 1: use FAOSTAT trade when CBS has no value
      import = .fill_tier1_trade(import, fao_trade_import, trade_zero),
      export = .fill_tier1_trade(export, fao_trade_export, trade_zero),
      # Tier 2: DS-production residual, only for tradeable items
      # (items that appear somewhere in FAOSTAT trade)
      # Items eligible for tier 2 residual imputation: must appear in
      # FAOSTAT/FishStat trade, and must not be ethanol (2659, use
      # BACI/Comtrade instead) or raw sugar cane/beet (2536/2537, rarely
      # traded -- FAOSTAT trade only).
      is_tradeable = item_cbs_code %in%
        tradeable_items &
        !item_cbs_code %in% c(2659L, 2536L, 2537L),
      has_reliable_anchor = !is.na(production) &
        production > 0 &
        domestic_supply > 0,
      net_trade = domestic_supply -
        dplyr::coalesce(production, 0),
      import = dplyr::case_when(
        !is.na(import) ~ import,
        is_tradeable & has_reliable_anchor & net_trade > 0 ~ net_trade,
        TRUE ~ 0
      ),
      export = dplyr::case_when(
        !is.na(export) ~ export,
        is_tradeable & has_reliable_anchor & net_trade < 0 ~ -net_trade,
        TRUE ~ 0
      ),
      # NOTE: production is intentionally left as NA here so that
      # .reestimate_domestic_supply() can impute it from the
      # domestic-supply residual. Do not replace_na(production) before
      # that call or the imputation branch becomes dead code (#142).
      # A working zero for the calibration only: the source stock
      # observations are parked before this stage and restored by
      # .cbs_restore_accounts(), which publishes an unobserved one as NA.
      stock_variation = tidyr::replace_na(stock_variation, 0)
    ) |>
    dplyr::select(
      -fao_trade_import,
      -fao_trade_export,
      -is_tradeable,
      -has_reliable_anchor,
      -net_trade
    ) |>
    .reestimate_domestic_supply() |>
    dplyr::mutate(
      food = dplyr::if_else(
        item_cbs_code == 2635,
        domestic_supply,
        food
      )
    ) |>
    dplyr::select(
      year,
      area,
      area_code,
      item_cbs,
      item_cbs_code,
      domestic_supply,
      production,
      export,
      import,
      stock_variation,
      food,
      feed,
      seed,
      other_uses,
      processing,
      processing_primary
    ) |>
    tidyr::pivot_longer(
      domestic_supply:processing_primary,
      names_to = "element",
      values_to = "value"
    ) |>
    .cbs_trade_sources(cbs_raw3, fao_trade_cbs, src_lookup, trade_zero)
}

.reestimate_domestic_supply <- function(df) {
  df |>
    dplyr::mutate(
      ds2 = rowSums(
        dplyr::pick(
          food,
          feed,
          seed,
          other_uses,
          processing,
          processing_primary
        ),
        na.rm = TRUE
      ),
      # A missing production counts as zero here, not as unknown. These two
      # residuals are the last resort for a row that reports neither a
      # domestic supply nor a destiny, and `production` is deliberately still
      # NA at this point so the imputation below can derive it (#142). Reading
      # it raw made both residuals NA, and `dplyr::if_else(NA, ...)` is NA, so
      # `ds3` and `stock_variation` came out NA and the row was dropped
      # downstream by the `value != 0` filters instead of balancing (#762).
      net_bal1 = dplyr::coalesce(production, 0) + import - export,
      net_bal2 = dplyr::coalesce(production, 0) +
        import -
        export -
        stock_variation,
      ds3 = dplyr::if_else(
        !is.na(domestic_supply) & domestic_supply != 0,
        domestic_supply,
        dplyr::if_else(
          !is.na(ds2) & ds2 != 0,
          ds2,
          dplyr::if_else(
            net_bal1 > 0,
            net_bal1,
            dplyr::if_else(net_bal2 > 0, net_bal2, 0)
          )
        )
      ),
      # Stock variation is an addition here, in every source: the old FAO
      # domains are sign-normalised on read (.normalise_fao_stock_sign()).
      # So production + import - export - stock_variation = domestic_supply
      # gives production = domestic_supply - import + export +
      # stock_variation (whep#412).
      prod_calc = domestic_supply -
        import +
        export +
        stock_variation,
      production = dplyr::if_else(
        is.na(production),
        pmax(prod_calc, 0),
        production
      ),
      # The working balance closes on stock. A supplied stock change is not
      # lost to it: .cbs_restore_accounts() puts the source observation back
      # on the published balance (whep#412).
      stock_variation = production + import - export - ds3,
      domestic_supply = ds3
    ) |>
    dplyr::select(
      -ds2,
      -net_bal1,
      -net_bal2,
      -prod_calc,
      -ds3
    )
}

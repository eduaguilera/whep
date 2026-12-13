.prepare_historical_cbs <- function(historical_data, years) {
  if (is.null(historical_data)) {
    return(.empty_historical_cbs())
  }

  raw <- .read_historical_production(historical_data)
  if (nrow(raw) == 0L) {
    return(.empty_historical_cbs())
  }

  missing <- setdiff(c("year", "value"), names(raw))
  has_area_code <- "area_code" %in%
    names(raw) ||
    "polity_area_code" %in% names(raw)
  has_item_code <- "item_cbs_code" %in%
    names(raw) ||
    "item_prod_code" %in% names(raw)
  if (length(missing) > 0L || !has_area_code || !has_item_code) {
    cli::cli_abort(
      c(
        "{.arg historical_data} is missing required CBS columns.",
        "x" = "Required columns: {.field year}, {.field value}, one of {.field area_code} or {.field polity_area_code}, and one of {.field item_cbs_code} or {.field item_prod_code}.",
        if (length(missing) > 0L) {
          c("x" = "Missing: {.field {missing}}.")
        }
      )
    )
  }

  raw <- tibble::as_tibble(raw)
  n_in <- nrow(raw)
  unit <- .normalise_historical_unit(
    .coalesce_historical_cols(raw, c("unit", "Unit"))
  )
  element <- .coalesce_historical_cols(raw, c("element", "Element"))
  source <- .coalesce_historical_cols(raw, c("source", "raw_source"))
  source <- dplyr::if_else(is.na(source) | source == "", "unknown", source)
  source <- dplyr::if_else(
    stringr::str_starts(source, "historical_"),
    source,
    paste0("historical_", source)
  )

  area_code <- .coalesce_historical_cols(
    raw,
    c("area_code", "polity_area_code")
  )
  item_cbs_code <- if ("item_cbs_code" %in% names(raw)) {
    suppressWarnings(as.integer(as.numeric(raw$item_cbs_code)))
  } else {
    rep(NA_integer_, nrow(raw))
  }
  item_prod_code <- if ("item_prod_code" %in% names(raw)) {
    .normalise_historical_code(raw$item_prod_code)
  } else {
    rep(NA_character_, nrow(raw))
  }

  value_multiplier <- dplyr::case_when(
    unit %in% c("1000 tonnes", "1000 t") ~ 1000,
    TRUE ~ 1
  )
  unit <- dplyr::case_when(
    unit %in% c("t", "tonne", "tonnes", "1000 tonnes", "1000 t") ~ "tonnes",
    TRUE ~ unit
  )
  element <- dplyr::if_else(
    (is.na(element) | element == "") & unit == "tonnes",
    "production",
    element
  )

  dt <- data.table::data.table(
    year = suppressWarnings(as.integer(raw$year)),
    area = .coalesce_historical_cols(
      raw,
      c("area", "area_name", "reporting_polity_name", "raw_country")
    ),
    area_code = suppressWarnings(as.integer(as.numeric(area_code))),
    item_cbs = .coalesce_historical_cols(
      raw,
      c("item_cbs", "item_cbs_name")
    ),
    item_cbs_code = item_cbs_code,
    item_prod_code = item_prod_code,
    element = as.character(element),
    unit = unit,
    value = suppressWarnings(as.numeric(raw$value)) * value_multiplier,
    source = source
  )
  .report_historical_no_area(raw, dt$area_code, dt$year, years)
  dt <- .harmonize_element_names(dt)

  valid_elements <- c(
    "domestic_supply",
    "production",
    "import",
    "export",
    "stock_variation",
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )
  dt <- dt[
    year %in%
      years &
      !is.na(area_code) &
      element %in% valid_elements &
      (is.na(unit) | unit == "" | unit == "tonnes") &
      !is.na(value) &
      is.finite(value)
  ]
  if (nrow(dt) == 0L) {
    return(.empty_historical_cbs())
  }

  area_lookup <- .current_area_lookup(include_unmapped = TRUE)[
    !is.na(area_code),
    .(
      area_code = as.integer(area_code),
      area_lookup = area_name
    )
  ]
  area_lookup <- unique(area_lookup, by = "area_code")
  dt <- merge(dt, area_lookup, by = "area_code", all.x = TRUE, sort = FALSE)
  dt[, area := data.table::fcoalesce(area_lookup, area)]
  dt[, area_lookup := NULL]

  cbs_lookup <- data.table::as.data.table(whep::items_full)[
    !is.na(item_cbs_code),
    .(
      item_cbs_code = suppressWarnings(as.integer(as.numeric(item_cbs_code))),
      item_cbs_lookup = item_cbs
    )
  ]
  cbs_lookup <- unique(cbs_lookup, by = "item_cbs_code")
  prod_lookup <- data.table::as.data.table(whep::items_prod_full)[
    !is.na(item_prod_code) & !is.na(item_cbs_code),
    .(
      item_prod_code = as.character(item_prod_code),
      item_cbs_code_from_prod = suppressWarnings(
        as.integer(as.numeric(item_cbs_code))
      ),
      item_cbs_from_prod = item_cbs
    )
  ]
  prod_lookup <- unique(prod_lookup, by = "item_prod_code")

  dt <- merge(dt, cbs_lookup, by = "item_cbs_code", all.x = TRUE, sort = FALSE)
  dt <- merge(
    dt,
    prod_lookup,
    by = "item_prod_code",
    all.x = TRUE,
    sort = FALSE
  )
  dt[, `:=`(
    item_cbs_code = data.table::fcoalesce(
      item_cbs_code,
      item_cbs_code_from_prod
    ),
    item_cbs = data.table::fcoalesce(
      item_cbs_lookup,
      item_cbs_from_prod,
      item_cbs
    )
  )]
  dt[,
    c(
      "item_cbs_lookup",
      "item_cbs_code_from_prod",
      "item_cbs_from_prod"
    ) := NULL
  ]
  dt <- dt[!is.na(area) & !is.na(item_cbs) & !is.na(item_cbs_code)]
  if (nrow(dt) == 0L) {
    return(.empty_historical_cbs())
  }

  # #778: `items_full` above has just overwritten every 2807 label with the
  # canonical "Rice and products", so the item name can no longer say whether
  # the row is paddy or milled -- only the source can. Keyed on source, a
  # historical rice row lands on the same milled-equivalent tonnage here as the
  # same row does through `build_primary_production()`.
  dt <- .fix_item_codes(dt, paddy_by_source = TRUE)
  key_cols <- c(
    "year",
    "area",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  # Best source per group WITHOUT calling .best_cbs_source() per group (which
  # re-ran .cbs_source_rank()'s case_when for every group). Rank every row once,
  # then take the mean value and the lowest-ranked (then alphabetical) non-NA
  # source per group by ordering. Left join reproduces NA source for all-NA
  # groups, exactly as the per-group call returned.
  dt[, .src_rank := .cbs_source_rank(source, year)]
  dt[is.na(.src_rank), .src_rank := .Machine$integer.max]
  val <- dt[, .(value = mean(value, na.rm = TRUE)), by = key_cols]
  src <- dt[!is.na(source)]
  data.table::setorderv(src, c(key_cols, ".src_rank", "source"))
  src <- src[
    src[, .I[1L], by = key_cols]$V1,
    c(key_cols, "source"),
    with = FALSE
  ]
  out <- merge(val, src, by = key_cols, all.x = TRUE, sort = FALSE)
  out <- out[!is.nan(value)]
  if (nrow(out) < n_in) {
    cli::cli_alert_info(
      "Kept {nrow(out)} of {n_in} harmonized historical CBS row{?s} after year/schema filtering and duplicate collapse"
    )
  }

  tibble::as_tibble(out[, .historical_cbs_cols(), with = FALSE])
}

.empty_historical_cbs <- function() {
  tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    source = character(),
    value = double()
  )
}

.historical_cbs_cols <- function() {
  c(
    "year",
    "area",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element",
    "source",
    "value"
  )
}

.normalise_historical_unit <- function(unit) {
  unit <- stringr::str_squish(tolower(as.character(unit)))
  dplyr::case_when(
    unit %in% c("tons", "ton") ~ "tonnes",
    TRUE ~ unit
  )
}

# -- Historical extension for CBS ---------------------------------------------

.cbs_extend_historical <- function(
  cbs_raw0,
  inputs,
  years,
  share_overflow = .cbs_share_overflow_choices(),
  negative_supply = .cbs_negative_supply_choices(),
  seed_backcast = .cbs_seed_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  items <- whep::items_full

  # The back-cast crop residue enters as an observation, so the destiny fills
  # below leave it alone: its uses are derived from its production, as after
  # 1961, instead of being grown along population and land (whep#1508).
  if (NROW(inputs$residue_backcast) > 0L) {
    cbs_raw0 <- dplyr::bind_rows(cbs_raw0, inputs$residue_backcast)
  }

  cbs_hist <- cbs_raw0 |>
    dplyr::filter(
      year %in% years,
      year < 1962,
      !is.na(area),
      !is.na(area_code),
      !is.na(item_cbs),
      !is.na(item_cbs_code),
      !is.na(element)
    ) |>
    .collapse_cbs_observations()

  # Every key below is the CODE, never the `area` label. The label is one
  # display name per code (`.cbs_area_labels()`, whep#580) and it is detached
  # here and put back once the skeleton exists, because this is where a second
  # label for one code stops being cosmetic: the skeleton is CROSSED with the
  # year axis, so two labels give a code two full year skeletons, and the
  # observed-source join then matches only the half whose label agrees. That is
  # the whep#563 shape, and whep#382 measured a 702,166-row drop from it.
  # whep#709.
  area_lookup <- .cbs_area_labels(
    data.table::as.data.table(cbs_hist)[!is.na(area)]
  )

  # Vectorised equivalent of the per-group .best_cbs_source() call: rank once,
  # sort NA/unrecognised sources last, then take the first (best) source per
  # group. Keeps every !is.na(value) group so all-NA-source groups still yield
  # observed_source = NA, matching the per-group call.
  obs_keys <- c(
    "year",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  obs_dt <- data.table::as.data.table(cbs_hist)[!is.na(value)]
  obs_dt[, .src_rank := .cbs_source_rank(source, year)]
  obs_dt[is.na(.src_rank) | is.na(source), .src_rank := .Machine$integer.max]
  data.table::setorderv(
    obs_dt,
    c(obs_keys, ".src_rank", "source"),
    na.last = TRUE
  )
  observed_sources <- obs_dt[
    obs_dt[, .I[1L], by = obs_keys]$V1,
    c(obs_keys, "source"),
    with = FALSE
  ]
  data.table::setnames(observed_sources, "source", "observed_source")

  # `fao_flag` goes with `source` here, and unlike `source` it does not come
  # back. Below, the year skeleton and `.fill_historical_destinies()` replace
  # the value of most of these rows, and `observed_source` is coalesced to
  # `"historical_fill"` precisely because the result is WHEP's estimate rather
  # than a reported figure. A FAOSTAT flag carried across that would describe
  # a number FAOSTAT never published, so the pre-1961 extension keeps NA.
  cbs_hist <- cbs_hist |>
    dplyr::select(-dplyr::any_of(c("source", "area", "fao_flag")))

  cbs_hist <- .fill_historical_destinies(
    cbs_hist,
    inputs$primary_cbs_area,
    inputs$gdp_pop,
    inputs$land_areas_wide,
    items,
    share_overflow = share_overflow,
    negative_supply = negative_supply,
    seed_backcast = seed_backcast,
    aggregate_proxy = aggregate_proxy,
    complete_years = years[years < 1962],
    area_lookup = area_lookup
  )

  pre_dt <- data.table::setDT(as.list(cbs_hist))[year < 1961]
  pre_dt[, observed_source := NA_character_]
  if (nrow(observed_sources) > 0L) {
    pre_dt[
      observed_sources,
      observed_source := i.observed_source,
      on = obs_keys
    ]
  }
  sup_neg <- if ("supply_negative" %in% names(pre_dt)) {
    pre_dt$supply_negative
  } else {
    rep.int(FALSE, nrow(pre_dt))
  }
  pre_dt[,
    source := data.table::fcoalesce(
      observed_source,
      .historical_fill_source(sup_neg, negative_supply)
    )
  ]
  drop_pre <- intersect(c("observed_source", "supply_negative"), names(pre_dt))
  if (length(drop_pre) > 0L) {
    pre_dt[, (drop_pre) := NULL]
  }
  post_dt <- data.table::setDT(as.list(cbs_raw0))[year > 1960]
  out_dt <- data.table::rbindlist(
    list(pre_dt, post_dt),
    use.names = TRUE,
    fill = TRUE
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  tibble::as_tibble(out_dt)
}

.fill_historical_destinies <- function(
  df,
  primary_area,
  gdp_pop,
  land_wide,
  items,
  share_overflow = .cbs_share_overflow_choices(),
  negative_supply = .cbs_negative_supply_choices(),
  seed_backcast = .cbs_seed_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices(),
  complete_years = NULL,
  area_lookup = NULL
) {
  share_overflow <- rlang::arg_match(
    share_overflow,
    .cbs_share_overflow_choices()
  )
  negative_supply <- rlang::arg_match(
    negative_supply,
    .cbs_negative_supply_choices()
  )
  seed_backcast <- rlang::arg_match(
    seed_backcast,
    .cbs_seed_backcast_choices()
  )
  expected_elements <- c(
    "domestic_supply",
    "production",
    "import",
    "export",
    "food",
    "feed",
    "other_uses",
    "processing",
    "processing_primary",
    "seed",
    "stock_variation"
  )

  # Pivot observed rows wide BEFORE completing the year skeleton when
  # `complete_years` is supplied: avoids expanding a 10x larger long skeleton
  # just to collapse it back wide on the very next line.
  dt_in <- data.table::setDT(as.list(df))
  id_vars <- setdiff(names(dt_in), c("element", "value"))
  if (nrow(dt_in) > 0L) {
    lhs <- paste(id_vars, collapse = " + ")
    wide_dt <- data.table::dcast(
      dt_in,
      stats::as.formula(paste(lhs, "~ element")),
      value.var = "value"
    )
  } else {
    wide_dt <- dt_in[, id_vars, with = FALSE]
  }
  if (!is.null(complete_years)) {
    wide_dt <- .complete_year_nesting_dt(
      wide_dt,
      id_cols = c("area_code", "item_cbs", "item_cbs_code"),
      years = complete_years
    )
    if (!is.null(area_lookup)) {
      wide_dt <- .attach_cbs_area_label(wide_dt, area_lookup)
    }
  }
  for (col in setdiff(expected_elements, names(wide_dt))) {
    wide_dt[, (col) := NA_real_]
  }
  data.table::setDF(wide_dt)
  attr(wide_dt, ".internal.selfref") <- NULL

  tibble::as_tibble(wide_dt) |>
    .resolve_historical_supply(negative_supply) |>
    dplyr::mutate(
      food_share = .cbs_safe_ratio(food, domestic_supply),
      feed_share = .cbs_safe_ratio(feed, domestic_supply),
      other_uses_share = .cbs_safe_ratio(other_uses, domestic_supply),
      processing_share = .cbs_safe_ratio(processing, domestic_supply),
      processing_primary_share = .cbs_safe_ratio(
        processing_primary,
        domestic_supply
      )
    ) |>
    .apply_share_overflow(share_overflow) |>
    dplyr::left_join(
      # The label is dropped from the right-hand side as well as from the key:
      # it is present on both frames and carries no information the code does
      # not, so keeping it would only suffix the column the frame is finalised
      # on (whep#699).
      primary_area |> dplyr::select(-dplyr::any_of("area")),
      by = c("year", "area_code", "item_cbs", "item_cbs_code")
    ) |>
    .derive_seed_rate(seed_backcast) |>
    .fill_share_columns() |>
    .report_seed_backcast(seed_backcast) |>
    .apply_filled_shares(seed_backcast) |>
    .fill_with_proxies(gdp_pop, land_wide, aggregate_proxy) |>
    .finalise_historical(items)
}

# -- The pre-1962 seed back-cast ----------------------------------------------

# What the seed back-cast divides an observed seed by, and multiplies the
# recovered rate back by, most physically grounded first (whep#699).
#
# The fill is a rate carried along the year axis: `.derive_seed_rate()` reads a
# rate off the years that report seed, `.fill_share_columns()` interpolates and
# extrapolates it into the years that do not, and `.apply_filled_shares()`
# spends it again. That only yields tonnes if the quantity it is spent on is
# the quantity it was divided by, and until whep#699 it was not -- the rate was
# `seed / area_ha` (t/ha) and it was spent as `production * seed_rate`
# (t x t/ha), which is not a mass. Neither reading of that pair is a defensible
# method, so the shipped expression is not offered as one.
#
# `"area_rate"` is the default and the more rigorous of the two: a seeding rate
# is tonnes of seed per hectare sown, an agronomic quantity that holds while
# yields change, so `seed / area_ha` is the ratio that is stable enough to
# carry across decades. It needs the production build to report a harvested
# area for the key in the target year.
#
# `"production_share"` reads the same fill as a seed-to-output ratio,
# `seed / production` spent as `production * seed_rate`. It is what the shipped
# multiplication would have been the arithmetic for, and it reaches the keys
# `"area_rate"` cannot -- items with no harvested area at all, and crops whose
# area series does not reach that year -- at the cost of a ratio that moves
# with yield, so a low-yield back-cast year is credited with more seed per
# tonne than the observation it was read from.
.cbs_seed_backcast_choices <- function() {
  c("area_rate", "production_share")
}

# The basis of the seed rate: the column it is a rate *of*. Read off the frame
# rather than named in the calling expression so the ratio and the product that
# undoes it cannot drift apart.
.seed_backcast_basis <- function(df, seed_backcast) {
  if (seed_backcast == "area_rate") df[["area_ha"]] else df[["production"]]
}

.derive_seed_rate <- function(df, seed_backcast) {
  dplyr::mutate(
    df,
    seed_rate = .cbs_safe_ratio(
      seed,
      .seed_backcast_basis(df, seed_backcast)
    )
  )
}

# Name the method out loud, and separate the two ways a pre-1962 seed can come
# out as nothing. A key whose rate the fill never recovered is a gap; a key
# that HAS a rate and still books no seed, because the basis that rate is per
# unit of is missing in that year, is an absent input turning into a zero
# (`.finalise_historical()` replaces the NA with 0), and that is exactly what
# whep#699 was: the whole basis went missing on a label-keyed join and every
# pre-1962 seed the fill should have produced was booked as zero in silence.
.report_seed_backcast <- function(df, seed_backcast) {
  has_rate <- !is.na(df[["seed_rate"]]) & is.na(df[["seed"]])
  basis <- .seed_backcast_basis(df, seed_backcast)
  filled <- sum(has_rate & !is.na(basis))
  blocked <- sum(has_rate & is.na(basis))
  basis_name <- if (seed_backcast == "area_rate") "area_ha" else "production"
  # Counts are formatted to strings first: a bare numeric next to a `{?s}`
  # marker aborts inside cli's own message. Each `{}` substitution also RESETS
  # the pluralisation quantity, so `{cli::qty()}` goes immediately before the
  # marker it governs, never before the count it is the quantity of.
  filled_txt <- format(filled, big.mark = ",", trim = TRUE)
  blocked_txt <- format(blocked, big.mark = ",", trim = TRUE)
  bullets <- c(
    "i" = paste0(
      "{.arg seed_backcast} is {.val {seed_backcast}}: the pre-1962 seed ",
      "fill spends its rate on {.field {basis_name}} and reaches ",
      "{filled_txt} {cli::qty(filled)}row{?s}."
    )
  )
  if (blocked > 0L) {
    bullets <- c(
      bullets,
      "!" = paste0(
        "{blocked_txt} {cli::qty(blocked)}row{?s} recovered a rate but ",
        "{cli::qty(blocked)}{?has/have} no {.field {basis_name}} that year, ",
        "so {cli::qty(blocked)}{?its/their} seed is booked as zero."
      )
    )
  }
  cli::cli_inform(bullets, class = "whep_seed_backcast")
  df
}

# A zero (or NA) denominator turns num / denom into Inf or NaN, both of which
# are non-NA and survive is.na() filters downstream (whep#166). On a
# 1950-1965 build, whep#426 measured 926 NaN values, 6 Inf values, and 80
# destiny shares above one, all from exactly this division. Treat an
# undefined ratio as NA so it gets filled like any other gap instead of being
# carried forward as non-finite data.
.cbs_safe_ratio <- function(num, denom) {
  dplyr::if_else(is.na(denom) | denom == 0, NA_real_, num / denom)
}

# -- Destiny shares above one --------------------------------------------------

# The five destiny shares of `.fill_historical_destinies()`, each with the
# element it divides by `domestic_supply`. `seed_rate` is deliberately absent:
# it is seed per hectare, not a share of supply, so it has no reason to sit
# below one.
.destiny_share_map <- function() {
  c(
    food_share = "food",
    feed_share = "feed",
    other_uses_share = "other_uses",
    processing_share = "processing",
    processing_primary_share = "processing_primary"
  )
}

# What to do with a destiny that exceeds the domestic supply it is apportioned
# from (whep#980), most conservative first.
#
# `"report"` is the default and is the behaviour every published build has had:
# the share is kept exactly as measured, and is now named out loud instead of
# passing in silence. It is the default because the overflow is a property of
# the FAOSTAT source rather than of this arithmetic -- see
# `.apply_share_overflow()` -- so overriding it here would replace a reported
# number by an invented one.
#
# `"clamp"` caps the share at 1, which asserts that the destiny is at most the
# whole supply. `"drop"` sets it to `NA` so `.fill_share_columns()` fills the
# key from a neighbouring year instead of trusting the violating one; where the
# violating year is the only observation, the destiny stays missing and
# `.finalise_historical()` books it as 0. `"abort"` refuses to build.
.cbs_share_overflow_choices <- function() {
  c("report", "clamp", "drop", "abort")
}

# Every row whose destiny exceeds the `domestic_supply` it is divided by.
.destiny_shares_above_one <- function(df) {
  shares <- .destiny_share_map()
  purrr::map2(
    names(shares),
    unname(shares),
    \(share_col, element) .one_share_above_one(df, share_col, element)
  ) |>
    purrr::list_rbind()
}

.one_share_above_one <- function(df, share_col, element) {
  tibble::as_tibble(df) |>
    dplyr::filter(!is.na(.data[[share_col]]), .data[[share_col]] > 1) |>
    dplyr::transmute(
      destiny = element,
      year,
      area_code,
      item_cbs,
      item_cbs_code,
      value = .data[[element]],
      domestic_supply,
      share = .data[[share_col]],
      structural = element == "processing_primary" &
        item_cbs %in% .cbs_pp_items()
    )
}

# A destiny share above one says a single destiny exceeds the domestic supply
# it is apportioned from -- a balance violation, and one that propagates,
# because `.fill_share_columns()` carries the share to every other year of the
# same key and `.apply_filled_shares()` multiplies it back by that year's
# supply.
#
# Measured on a real 1950-1965 build of `main` (207,816 rows), 108 shares
# exceed one, every one of them at the 1961 FAOSTAT anchor except the
# `processing_primary` block: `other_uses` 70, `processing_primary` 19,
# `food` 15, `feed` 4, `processing` 0. Two mechanisms, neither of them in this
# arithmetic:
#
# * 89 of them are FAOSTAT's own 1961 balances not closing. Traced back to the
#   source extracts, `faostat-cbs-old-crops` has 46 keys with
#   `other_uses > domestic_supply`, `faostat-cbs-old-animal` 27 and
#   `faostat-fbs-old` 2 -- e.g. Kuwait hides and skins, 1,373 t of other uses
#   against 123 t of supply. `other_uses` dominates because it is the destiny
#   the *non-food* Commodity Balances carry (tobacco, hides and skins, silk,
#   wool, fibres), and those items exist in no better-ranked source, so
#   `.select_best_source()` cannot overwrite them the way `FAOSTAT_FBS_Old`
#   overwrites the food/feed rows of the same file.
# * The 19 `processing_primary` cases are structural rather than reported, and
#   are flagged as such in the `structural` column of the census.
#   `.assemble_cbs_sources()` copies the `.cbs_pp_items()` production row into
#   a `processing_primary` row, so the numerator is the whole production while
#   `domestic_supply` nets trade out of it; every one of the 19 is hops in a
#   net-exporting year, and the same construction is what puts seven
#   `processing_primary` shares below zero. On the same build every one of the
#   3,205 rows carrying a `processing_primary` is a `.cbs_pp_items()` row whose
#   destiny equals its production exactly, so that share is a trade ratio, not
#   an apportionment, and no setting can move it: not one
#   `processing_primary` value differs between `"report"`, `"clamp"` and
#   `"drop"`.
#
# The offending rows are 1.03% of the frame's 1961 `other_uses` mass, 0.32% of
# `processing_primary`, 0.17% of `food` and 0.001% of `feed`, so this is small
# -- but it was invisible, which is what this reports.
#
# What reaches the published output is smaller still, because these shares are
# an intermediate: `.cbs_fill_destinies()` re-derives every destiny as
# `domestic_supply * dest_share` with `dest_share` normalised to sum to one
# over the row's destinies, so an inflated share changes the split between
# destinies rather than lifting one above the supply. Re-measured on a real
# 1950-1965 build under `negative_supply = "floor"` and
# `hist_trade_scale = "correct"` (whep#980), the census above is unchanged,
# no published row has a destiny above its `domestic_supply` or a negative use
# under any setting, and every difference between the settings sits at 1960
# or earlier: against `"report"`, `"clamp"` moves 766 rows (`other_uses`
# -0.91 Mt, `food` -1.00 Mt, `domestic_supply` -1.90 Mt, `import` -0.71 Mt)
# and `"drop"` moves 557 (`other_uses` -3.15 Mt, `domestic_supply` -3.18 Mt,
# `stock_variation` +3.04 Mt). The 1950-1960 totals are 15,898 Mt of
# `other_uses` and 15,411 Mt of `food`, so neither moves either by more than
# 0.02%. The +23 Mt and +825 Mt `other_uses` once recorded here were measured
# under `negative_supply = "report"` and were whep#1065's negative supplies,
# not this.
#
# Renormalising the five shares to sum to one is not offered: 47 of the 70
# `other_uses` offenders are the only observed destiny of their row, so there
# is nothing to renormalise against.
.apply_share_overflow <- function(df, method) {
  over <- .destiny_shares_above_one(df)
  .report_share_overflow(over, method)
  if (nrow(over) == 0L || method == "report") {
    return(df)
  }
  replacement <- if (method == "clamp") 1 else NA_real_
  df |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(names(.destiny_share_map())),
      \(x) dplyr::if_else(!is.na(x) & x > 1, replacement, x)
    ))
}

.report_share_overflow <- function(over, method) {
  if (nrow(over) == 0L) {
    return(invisible(over))
  }
  per_destiny <- over |>
    dplyr::count(destiny, name = "n") |>
    dplyr::arrange(dplyr::desc(n))
  worst <- over |> dplyr::slice_max(share, n = 3L, with_ties = FALSE)
  n_structural <- as.integer(sum(over$structural))
  bullets <- c(
    "!" = paste0(
      "{nrow(over)} historical destiny share{?s} exceed{?s/} 1, so that ",
      "destiny is larger than the {.field domestic_supply} it is ",
      "apportioned from."
    ),
    "*" = paste0(
      "By destiny: {.val {paste0(per_destiny$destiny, ' = ', ",
      "per_destiny$n)}}."
    ),
    if (n_structural > 0L) {
      c(
        "*" = paste0(
          "{n_structural} of them come from the {.field processing_primary} ",
          "construction rather than from a reported value: for those items the ",
          "destiny is a copy of {.field production}, so the share is a trade ",
          "ratio that exceeds 1 in every net-exporting year, and no ",
          "{.arg share_overflow} setting moves {cli::qty(n_structural)}",
          "{?it/them}."
        )
      )
    },
    "*" = paste0(
      "Largest: {.val {paste0(worst$destiny, ' ', worst$year, ' area ', ",
      "worst$area_code, ' ', worst$item_cbs, ' = ', round(worst$share, 2), ",
      "'x supply')}}."
    ),
    "i" = paste0(
      "{.arg share_overflow} is {.val {method}}; ",
      "{.val {setdiff(.cbs_share_overflow_choices(), method)}} also select",
      "able."
    )
  )
  if (method == "abort") {
    cli::cli_abort(bullets, class = "whep_destiny_share_overflow")
  }
  cli::cli_warn(bullets, class = "whep_destiny_share_overflow")
  invisible(over)
}

# -- Negative computed domestic supply ----------------------------------------

# What to do with a pre-1962 row whose domestic supply is not observed and
# whose `production + import - export` reconstruction comes out below zero
# (whep#1065), default first.
#
# `"floor"` is the default. It clamps the reconstruction at zero, which is
# the treatment `.select_best_source()` already applies to an OBSERVED
# negative `domestic_supply`, so the two are no longer treated differently.
# It is also the stock-draw treatment, with nothing extra to wire through:
# `.reestimate_domestic_supply()` recomputes `stock_variation` as
# `production + import - export - domestic_supply` and `.pivot_cbs_wide()`
# splits a negative one into `stock_withdrawal`. So the exported mass the
# reconstruction cannot source is booked as a draw on stocks, the item that
# carries a balance's imbalance, instead of as a negative use.
#
# Why it is the default rather than `"report"`, measured on a real 1950-1965
# build of `main` (whep#1065):
#
# * Under `"report"` the published balance carries 1,155 negative masses
#   worth -1,164.2 Mt, 147 of them `other_uses` worth -883.94 Mt: -3.9% of
#   the 22,749 Mt of `other_uses` over 1950-1965, netted against real
#   positive mass by anyone who sums the column. Under `"floor"` it carries
#   none. (-3.9% is against the net 22,749 Mt `"report"` total.) That is
#   an invariant a reader can check; "keep what was computed"
#   is not one, because what was computed is a product of a defective
#   export and a share carried in from another year, not a measurement.
# * The cause is the `historical-trade-exports` pin (whep#1085, whep#1117):
#   with `hist_trade_scale = "drop"` the negative reconstructions fall from
#   151 rows / -1,015.70 Mt to 83 rows / -6.87 Mt. Neither treatment makes a
#   97x export physical. What remains once the pin is screened has a median
#   export/(production + import) of 1.68, and includes rows a stock draw can
#   describe -- Canada (area 33) wheat 1954 exports 1.14x its production
#   plus imports, a 0.81 Mt gap. For those `"floor"` is the right
#   treatment, where `"report"` books the draw as negative food and feed.
#
# Against it: the impossible mass is rebooked, not resolved. US tobacco 1951
# goes from -119.41 Mt of other uses to a 116.30 Mt stock withdrawal. It is
# kept visible three ways: the warning below still fires, with the count,
# the total and the largest rows; the rows WHEP estimated for the key carry
# the source
# `"historical_fill_floored_supply"`; and `stock_variation` states the
# rebooked mass outright.
#
# `"report"` keeps the value as computed and warns; it is the behaviour
# every build before this default had, and is what a sensitivity run against
# the old numbers selects. Against `"floor"` it moves 3,911 rows, all
# 1950-1960: `other_uses` -884 Mt, `production` -125, `feed` -77,
# `processing` -64, `food` -15, `stock_variation` +916.
#
# `"abort"` refuses to build the affected years, i.e. every build that starts
# before 1961.
.cbs_negative_supply_choices <- function() {
  c("floor", "report", "abort")
}

# Rows whose `domestic_supply` comes from the reconstruction and is negative.
# Only the reconstructed value can be: `.select_best_source()` clamps every
# observed `domestic_supply` at zero before this point.
.negative_computed_supply <- function(df, computed) {
  is_computed <- is.na(df$domestic_supply) & !is.na(computed)
  keep <- which(is_computed & computed < 0)
  tibble::as_tibble(df)[keep, ] |>
    dplyr::transmute(
      year,
      area_code,
      item_cbs,
      item_cbs_code,
      production,
      import,
      export,
      computed_supply = computed[keep]
    )
}

# A negative reconstructed supply says the row's exports exceed its
# production plus its imports, and the whole of it flows into the destinies,
# because `.apply_filled_shares()` multiplies this number by a share carried
# in from another year. Every destiny of such a row comes out negative, and a
# negative "other uses" is a physically impossible published quantity.
#
# Measured on a real 1950-1965 build of `main` in 2026-09 (whep#1065): 151
# rows reconstruct a negative supply, totalling -1,015.70 Mt, in 1950-1960
# only. Passed through (`"report"`), they reach the published output as 147
# negative `other_uses` rows worth -883.94 Mt, and every published negative
# mass together is 1,155 rows worth -1,164.2 Mt. There are none from 1962 on.
#
# **It is not a stock draw.** 83 of the 151 rows are area 231 (the United
# States), and they carry 99.77% of the negative mass; the export/(production
# + import) ratio has median 1.96 and maximum 107.98, sustained over eleven
# consecutive years. Traced to the source, US tobacco 1951 has production
# 728,949 t and an export of 117,504,000 t, of which 115,136,000 t is
# `historical-trade-exports` item 831 "Tobacco products nes" recorded as
# 115,136 "1000 MT" -- 46x the whole world's 1951 tobacco production and 473x
# the same country's observed 1961 export of 248,219 t. The reconstruction is
# faithful; its export input is not a tonnage. So neither treatment makes
# such a row physical; `"floor"` confines the impossible mass to the
# balancing item instead of the uses (see `.cbs_negative_supply_choices()`).
# The trade defect is upstream of this function and is not fixed here.
#
# Nothing detected it. `.select_best_source()` clamps a negative OBSERVED
# `domestic_supply` at zero but never sees this one;
# `.cbs_fix_final_balance()` clamps the final `domestic_supply` at zero but
# leaves the destinies negative; and `check_supply_use_balance()` reconciles
# these rows to a maximum of 44.1 t and a median of 0.002 t, indistinguishable
# from the whole output's rounding noise, because `stock_variation` absorbs the
# difference and the same negative sits on both sides. That is why this
# reports on the SIGN rather than relying on a balance check.
.resolve_historical_supply <- function(df, method) {
  computed <- dplyr::if_else(
    !is.na(df$production) & !is.na(df$import) & !is.na(df$export),
    df$production + df$import - df$export,
    NA_real_
  )
  negative <- .negative_computed_supply(df, computed)
  .report_negative_supply(negative, method)
  # Stamped on the row, not only warned about, so a published number carries
  # its own provenance: `.cbs_extend_historical()` turns it into the
  # `.negative_supply_source()` label of every value WHEP estimated for the
  # key.
  df$supply_negative <- is.na(df$domestic_supply) &
    !is.na(computed) &
    computed < 0
  if (method == "floor") {
    computed <- dplyr::if_else(!is.na(computed) & computed < 0, 0, computed)
  }
  df$domestic_supply <- dplyr::coalesce(df$domestic_supply, computed)
  df
}

# The `source` of a value the historical extension estimated. A key whose
# reconstructed supply was negative is labelled apart (whep#1065), so its
# destinies cannot be read as an ordinary back-cast. Under `"abort"` no such
# key survives to be labelled.
.historical_fill_source <- function(supply_negative, negative_supply) {
  negative_supply <- rlang::arg_match(
    negative_supply,
    .cbs_negative_supply_choices()
  )
  if (negative_supply == "abort") {
    return("historical_fill")
  }
  dplyr::if_else(
    dplyr::coalesce(supply_negative, FALSE),
    .negative_supply_source(negative_supply),
    "historical_fill"
  )
}

# The `source` of a value WHEP estimated for a key whose reconstructed supply
# was negative, naming the treatment it received. Both start with
# `"historical_"`, so `.cbs_source_rank()` would rank them with the other
# historical rows -- but it never sees them: every ranking runs before the
# historical extension assigns this label.
.negative_supply_source <- function(method) {
  c(
    report = "historical_fill_negative_supply",
    floor = "historical_fill_floored_supply"
  )[[method]]
}

.report_negative_supply <- function(negative, method) {
  if (nrow(negative) == 0L) {
    return(invisible(negative))
  }
  worst <- negative |>
    dplyr::slice_min(computed_supply, n = 3L, with_ties = FALSE)
  # Interpolated outside the cli strings: a `{}` expression starting with a
  # dot is read as a cli style, not as a call.
  total_txt <- .cbs_tonnes(sum(negative$computed_supply))
  worst_txt <- paste0(
    worst$item_cbs,
    " ",
    worst$year,
    " area ",
    worst$area_code,
    " = ",
    .cbs_tonnes(worst$computed_supply)
  )
  bullets <- c(
    "!" = paste0(
      "{nrow(negative)} pre-1962 row{?s} reconstruct{?s/} a negative ",
      "domestic supply from {.field production + import - export}, ",
      "totalling {total_txt}."
    ),
    "*" = "Largest: {.val {worst_txt}}.",
    "i" = .negative_supply_effect(nrow(negative), method),
    "i" = paste0(
      "{.arg negative_supply} is {.val {method}}; ",
      "{.val {setdiff(.cbs_negative_supply_choices(), method)}} also ",
      "selectable."
    )
  )
  if (method == "abort") {
    cli::cli_abort(bullets, class = "whep_negative_supply")
  }
  cli::cli_warn(bullets, class = "whep_negative_supply")
  invisible(negative)
}

# What the chosen treatment did to the reported rows, for the warning. The
# count is interpolated here so the cli pluralisation below has its quantity.
.negative_supply_effect <- function(n, method) {
  if (method == "floor") {
    return(paste0(
      "Floored at zero, so the exported mass ",
      cli::pluralize("{cli::qty(n)}th{?is/ese} row{?s} cannot source "),
      "is booked as a stock withdrawal (whep#1065)."
    ))
  }
  paste0(
    cli::pluralize("Every destiny of {cli::qty(n)}th{?is/ese} row{?s} "),
    "is apportioned from that negative supply, so every destiny comes out ",
    "negative too (whep#1065)."
  )
}

.fill_share_columns <- function(df) {
  cols <- c(
    "food_share",
    "feed_share",
    "other_uses_share",
    "processing_share",
    "processing_primary_share",
    "seed_rate"
  )
  # Grouped and ordered on the CODE alone: the label adds nothing to a key the
  # code already determines, and a second label would split the run-length
  # groups below without moving a value (whep#709).
  by_cols <- c("area_code", "item_cbs", "item_cbs_code")
  dt <- if (data.table::is.data.table(df)) {
    data.table::setalloccol(df)
    df
  } else {
    data.table::setDT(as.list(df))
  }
  if (nrow(dt) == 0L) {
    return(dt)
  }
  data.table::setorderv(dt, c(by_cols, "year"))
  grp <- data.table::rleidv(dt, cols = by_cols)
  tm <- as.numeric(dt$year)
  for (col in cols) {
    if (col %in% names(dt)) {
      dt[, (col) := .fill_linear_grouped_vec(as.numeric(dt[[col]]), tm, grp)]
    }
  }
  dt
}

# Shared grouped linear interpolation + LOCF/NOCB helper reusing precomputed
# `tm` and `grp` across multiple columns on the same sorted table.
.fill_linear_grouped_vec <- function(val, tm, grp) {
  nn <- length(val)
  is_na <- is.na(val)
  if (!any(is_na)) {
    return(val)
  }
  locf_raw <- data.table::nafill(val, "locf")
  nocb_raw <- data.table::nafill(val, "nocb")
  valid_idx <- data.table::fifelse(!is_na, seq_len(nn), NA_integer_)
  locf_idx <- data.table::nafill(valid_idx, "locf")
  nocb_idx <- data.table::nafill(valid_idx, "nocb")
  locf_ok <- !is.na(locf_idx) & grp[locf_idx] == grp
  nocb_ok <- !is.na(nocb_idx) & grp[nocb_idx] == grp
  locf <- data.table::fifelse(locf_ok, locf_raw, NA_real_)
  nocb <- data.table::fifelse(nocb_ok, nocb_raw, NA_real_)
  filled <- val

  time_valid <- data.table::fifelse(!is_na, tm, NA_real_)
  tl <- data.table::fifelse(
    locf_ok,
    data.table::nafill(time_valid, "locf"),
    NA_real_
  )
  tn <- data.table::fifelse(
    nocb_ok,
    data.table::nafill(time_valid, "nocb"),
    NA_real_
  )
  denom <- tn - tl
  frac <- data.table::fifelse(
    !is.na(denom) & denom != 0,
    (tm - tl) / denom,
    NA_real_
  )
  interp <- locf + (nocb - locf) * frac
  m_int <- is_na & !is.na(interp) & locf_ok & nocb_ok
  filled[m_int] <- interp[m_int]
  m_back <- is_na & !locf_ok & nocb_ok
  filled[m_back] <- nocb[m_back]
  m_fwd <- is_na & locf_ok & !nocb_ok
  filled[m_fwd] <- locf[m_fwd]
  filled
}

.apply_filled_shares <- function(
  df,
  seed_backcast = .cbs_seed_backcast_choices()
) {
  seed_backcast <- rlang::arg_match(
    seed_backcast,
    .cbs_seed_backcast_choices()
  )
  df |>
    dplyr::mutate(
      food = dplyr::coalesce(
        food,
        domestic_supply * food_share
      ),
      feed = dplyr::coalesce(
        feed,
        domestic_supply * feed_share
      ),
      other_uses = dplyr::coalesce(
        other_uses,
        domestic_supply * other_uses_share
      ),
      processing = dplyr::coalesce(
        processing,
        domestic_supply * processing_share
      ),
      processing_primary = dplyr::coalesce(
        processing_primary,
        domestic_supply * processing_primary_share
      ),
      # `seed_rate` is per unit of its own basis, so it is spent on that same
      # basis and nothing else. whep#699: this used to be
      # `production * seed_rate` against a rate defined per hectare.
      seed = dplyr::coalesce(
        seed,
        .seed_backcast_basis(df, seed_backcast) * seed_rate
      )
    )
}

# Put a proxy table keyed by ISO3 on the same bucket key. Rows whose ISO3 has no
# polity are dropped, and so are rows that would only reach an artificial
# aggregate by folding into it from somewhere else: a member that reports
# through a bucket is not the bucket, so its own proxy row is never relabelled
# as the bucket's. What Rest of World (999) grows on instead is the explicit
# member sum `.rest_of_world_proxy()` builds (whep#724).
#
# `area_code == polity_area_code` keeps the aggregates that report as themselves
# (the pin carries RAFR, RASI, REUR, RLAM, ROCE and BLX, which ARE "Africa
# Other" .. "Belgium-Luxembourg" rather than members of them). Nothing is being
# summed for those, so there is no choice to defer.
.proxy_polity_key <- function(df, iso3_col) {
  dt <- .proxy_area_key(df, iso3_col)
  dt <- .add_polity_columns_dt(
    dt,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE
  )
  aggregates <- .aggregate_polity_codes()
  dt[
    !is.na(polity_code) &
      (!polity_area_code %in% aggregates | area_code == polity_area_code)
  ]
}

# The ISO3-keyed proxy table on the FAOSTAT `area_code` each ISO3 resolves to,
# before any bucket is chosen.
.proxy_area_key <- function(df, iso3_col) {
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::as.data.table(df)
  }
  if (iso3_col != "area_code") {
    if ("area_code" %in% names(dt)) {
      dt[, area_code := NULL]
    }
    data.table::setnames(dt, iso3_col, "area_code")
  }
  .iso3_to_fao_area_code(dt)
}

# The same table on the key the frames being filled actually carry: their
# `area_code` is the reporting bucket, because `.aggregate_to_polities()`
# groups on `polity_area_code` and renames it. Overwriting `area_code` with the
# bucket is therefore the whole conversion for every bucket that reports as
# itself. Rest of World (999) is the one bucket no ISO3 names, so its rows are
# the member sum appended by `.rest_of_world_proxy()`; consumers sum per
# (year, bucket), which collapses them into one proxy value.
.proxy_bucket_key <- function(df, iso3_col) {
  dt <- .proxy_polity_key(df, iso3_col = iso3_col)
  dt[, area_code := as.integer(polity_area_code)]
  rbind(dt, .rest_of_world_proxy(df, iso3_col), fill = TRUE)
}

# Rest of World's growth proxy: the proxy rows of FABIO's Rest-of-World
# members, relabelled onto bucket 999 (whep#724, the decision whep#493 left
# open).
#
# The members are read off the crosswalk with the "all" predicate whatever fold
# mode is running, because what bucket 999 carries does not follow the mode.
# On main at c64c0041, a 1955-1965 build's only 999 rows are crop residues
# (Straw, Other crop residues, Firewood: 15.3 Mt of domestic supply in 1961),
# and they come from the predecessor-built `crop_residues` pin, which books
# every one of these members on a single "RoW" label and none of them under its
# own name. The member sum is therefore the territory those rows describe. It
# is only a growth index: the pre-1962 fill reads ratios of it, so a member
# that also keeps its own bucket's proxy is not counted twice in any quantity.
#
# Edu Aguilera chose this over leaving 999 unfilled (an empty pre-1961 series
# that steps up at 1961) and over world-total growth; `aggregate_proxy =
# "none"` keeps the unfilled alternative selectable.
.rest_of_world_proxy <- function(df, iso3_col) {
  members <- .rest_of_world_member_codes()
  dt <- .proxy_area_key(df, iso3_col)[area_code %in% members]
  dt[, area_code := .rest_of_world_code()]
  dt[, polity_area_code := .rest_of_world_code()]
  dt
}

.rest_of_world_code <- function() {
  999L
}

# The area codes of FABIO's Rest-of-World members, read with the "all"
# predicate whatever fold mode is running (see `.rest_of_world_proxy()`).
.rest_of_world_member_codes <- function() {
  crosswalk <- data.table::as.data.table(whep::polity_area_crosswalk)
  unique(crosswalk$area_code[.rest_of_world_members(crosswalk, "all")])
}

.cbs_aggregate_proxy_choices <- function() {
  c("member_sum", "none")
}

.fill_with_proxies <- function(
  df,
  gdp_pop,
  land_wide,
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  aggregate_proxy <- rlang::arg_match(
    aggregate_proxy,
    .cbs_aggregate_proxy_choices()
  )
  # The CODE, not the label: `fill_proxy_growth()` carries a value forward
  # within a group, so a second label for one code would break the series in
  # two and each half would be filled from its own end (whep#709).
  by_cols <- c("area_code", "item_cbs", "item_cbs_code")
  sort_cols <- c(by_cols, "year")

  # Both proxies used to be joined on `area`, and three name vocabularies meet
  # at that join: the frame carries polity_name, the gdp/population pin carries
  # its own labels and the LUH2 land table the crosswalk's static area_name.
  # Measured on the pin, 57 of its 196 names (8,263 rows, 27.8%) are names no
  # builder emits, and 96 LUH2 labels (41.7% of land rows) likewise -- all of
  # them resolving on the polity key.
  #
  # The key is the REPORTING BUCKET, `polity_area_code`, and the frame's own
  # `area_code` already is one: `.aggregate_to_polities()` groups on it and
  # renames it. So the frame side needs no resolution at all, which is what
  # whep#698 asked for -- it used to recover a polity_code by matching the
  # frame's (`area_code`, `area`) pair against the crosswalk's
  # (`polity_area_code`, `polity_name`), reading an identity out of a LABEL that
  # is one per code for the whole build while this side resolves per year.
  # Measured on a real 1955-1965 build (121,191 frame rows, 1,267
  # (`area_code`, `area`, `year`) keys): 35 keys resolved to a DIFFERENT polity
  # than the code, 70 to none at all, and four buckets whose label happened to
  # be "Rest of World" were joined onto a single `ROW-1850-2025` proxy row
  # holding the SUM of four promoted members' populations.
  #
  # Keying on the bucket removes that sum rather than deciding it: measured on
  # the pin, no two surviving proxy rows share a (year, `polity_area_code`),
  # while up to four shared a (year, `polity_code`). The one sum made here is
  # deliberate and confined to bucket 999, whose rows are FABIO's Rest-of-World
  # members (see `.rest_of_world_proxy()`, whep#724).
  dt <- data.table::as.data.table(df)
  dt[, area_code := as.integer(area_code)]
  pop_dt <- .proxy_bucket_key(gdp_pop, iso3_col = "area_code")
  # One row per bucket: this is what collapses Rest of World's members into
  # its single proxy value, and it keeps any other fold from fanning the frame
  # out on the merge below.
  pop_dt <- pop_dt[,
    .(pop = sum(pop, na.rm = TRUE)),
    by = .(year, area_code)
  ]
  land_dt <- data.table::as.data.table(land_wide)
  if (aggregate_proxy == "none") {
    pop_dt <- pop_dt[area_code != .rest_of_world_code()]
    land_dt <- land_dt[area_code != .rest_of_world_code()]
  }
  join_cols <- c("year", "area_code")
  dt <- merge(dt, pop_dt, by = join_cols, all.x = TRUE, sort = FALSE)
  dt <- merge(dt, land_dt, by = join_cols, all.x = TRUE, sort = FALSE)
  data.table::setorderv(dt, sort_cols)

  # Four consecutive fills sharing the sort established above.
  # .is_sorted_by detects sorted state; merge(sort=FALSE) preserves it.
  as.data.frame(dt) |>
    fill_proxy_growth(
      value_col = food,
      proxy_col = "pop",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = other_uses,
      proxy_col = "pop",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = feed,
      proxy_col = "agriland",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = processing,
      proxy_col = "pop",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    )
}

.finalise_historical <- function(df, items) {
  dt <- data.table::setDT(as.list(df))
  it_dt <- data.table::setDT(as.list(items))[, .(item_cbs, group)]
  dt <- merge(
    dt,
    it_dt,
    by = "item_cbs",
    all.x = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  dt[
    is.na(production) & !is.na(group) & group != "Crop products",
    production := 0
  ]
  zero_cols <- c(
    "food",
    "other_uses",
    "feed",
    "processing",
    "processing_primary",
    "seed"
  )
  for (col in zero_cols) {
    v <- dt[[col]]
    if (anyNA(v)) {
      v[is.na(v)] <- 0
      dt[, (col) := v]
    }
  }
  measure_cols <- c(
    "production",
    "domestic_supply",
    "import",
    "export",
    "food",
    "feed",
    "other_uses",
    "processing",
    "processing_primary",
    "seed"
  )
  id_cols <- c(
    "year",
    "area",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    intersect("supply_negative", names(dt))
  )
  long <- data.table::melt(
    dt[, c(id_cols, measure_cols), with = FALSE],
    id.vars = id_cols,
    measure.vars = measure_cols,
    variable.name = "element",
    value.name = "value",
    variable.factor = FALSE,
    na.rm = TRUE
  )
  data.table::setDF(long)
  attr(long, ".internal.selfref") <- NULL
  tibble::as_tibble(long)
}

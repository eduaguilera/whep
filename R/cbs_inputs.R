# -- Input reading for CBS -----------------------------------------------------

.cbs_read_inputs <- function(
  primary_all,
  years,
  hist_trade_scale = .hist_trade_scale_choices(),
  silk_basis = .silk_basis_choices(),
  silk_duplicate_use = .silk_duplicate_use_choices(),
  tobacco_leaf_use = .tobacco_leaf_use_choices(),
  fbs_trade_basis = .fbs_trade_basis_choices(),
  residue_backcast = .cbs_residue_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  hist_trade_scale <- rlang::arg_match(
    hist_trade_scale,
    .hist_trade_scale_choices()
  )
  silk_basis <- rlang::arg_match(silk_basis, .silk_basis_choices())
  fbs_trade_basis <- rlang::arg_match(
    fbs_trade_basis,
    .fbs_trade_basis_choices()
  )
  # Reuse CB extracts from production build if available
  cb <- attr(primary_all, ".cb_extracts")
  if (.cbs_reuse_extracts(cb)) {
    fbs_new <- cb$fbs_new
    fbs_old <- cb$fbs_old
    cbs_crops <- cb$cbs_crops
    cbs_animals <- cb$cbs_animals
  } else {
    fbs_new <- .extract_cb("faostat-fbs-new", years = years)
    fbs_old <- .extract_cb("faostat-fbs-old", years = years)
    cbs_crops <- .extract_cb("faostat-cbs-old-crops", years = years)
    cbs_animals <- .extract_cb("faostat-cbs-old-animal", years = years)
  }
  palm_support <- .cbs_palm_support(
    list(fbs_new = fbs_new, fbs_old = fbs_old),
    years
  )
  # Which vintage sets the trade level of the items FBS_New books on two
  # bases (whep#1495, whep#1550).
  fbs_rebase <- .fbs_rebase_factors(fbs_new, fbs_old, fbs_trade_basis)
  .warn_fbs_rebase_absent(fbs_new, fbs_rebase, fbs_trade_basis)
  # "Processed" and "Residuals" are read only for the silk chain and removed
  # again by `.cbs_silk_mass_basis()`, whatever the method (whep#1251,
  # whep#1281).
  cbs_new <- .extract_fao(
    "faostat-cbs-new",
    years = years,
    keep_elements = c("Processed", "Residuals")
  )
  cbs_new_accounts <- attr(cbs_new, "source_accounts")
  cbs_new <- cbs_new |>
    .cbs_silk_mass_basis(silk_basis, duplicate_use = silk_duplicate_use) |>
    .cbs_tobacco_leaf_use(tobacco_leaf_use)
  attr(cbs_new, "source_accounts") <- cbs_new_accounts

  # Trade
  fao_trade <- .read_fao_trade(years = years) |>
    .trade_silk_mass_basis(silk_basis)
  fishstat_trade <- .read_fishstat_trade(years = years)
  # The screen bounds a pre-1961 reporter flow by the largest world flow
  # FAOSTAT records for the same item, so it reads its reference from the
  # FAOSTAT trade this build has already loaded -- no extra pin read
  # (whep#1085).
  trade_hist <- .read_historical_trade(
    years = years,
    reference = .hist_trade_world_reference(fao_trade),
    scale_screen = hist_trade_scale,
    reporter_reference = .hist_trade_reporter_reference(fao_trade)
  )

  # GDP over population
  gdp_pop <- .read_gdp_pop(years = years)

  # Primary production as CBS
  primary_cbs <- .primary_to_cbs(primary_all)
  primary_cbs_area <- .primary_to_cbs_area(primary_all)

  # Crop residues, and the pre-1961 years the pin does not reach grown back
  # along the crops they come from (whep#1508).
  residues <- .filter_years(get_primary_residues(), years)
  crop_residues <- .read_crop_residues(residues = residues)
  residue_backcast <- .cbs_residue_backcast(
    residues,
    primary_all,
    years,
    method = residue_backcast,
    aggregate_proxy = aggregate_proxy
  )

  # Land areas
  land_areas_wide <- .read_land_areas_wide(years = years)

  list(
    fbs_new = fbs_new,
    fbs_old = fbs_old,
    palm_support = palm_support,
    cbs_crops = cbs_crops,
    cbs_animals = cbs_animals,
    cbs_new = cbs_new,
    fao_trade = fao_trade,
    fishstat_trade = fishstat_trade,
    trade_hist = trade_hist,
    gdp_pop = gdp_pop,
    primary_cbs = primary_cbs,
    primary_cbs_area = primary_cbs_area,
    crop_residues = crop_residues,
    residue_feed_kgdm = dplyr::bind_rows(
      .residue_feed_kgdm(residues),
      attr(residue_backcast, "residue_feed_kgdm")
    ),
    residue_backcast = residue_backcast,
    land_areas_wide = land_areas_wide,
    fbs_rebase = fbs_rebase
  )
}

# The pin's `area` label is carried through untouched, because nothing keys on
# it. `.fill_with_proxies()` is this input's only consumer, and it reduces the
# pin to `(year, area_code, pop)` on the reporting bucket resolved from the
# ISO3 in `area_code` -- so the label never reaches a join (whep#721). This
# reader used to relabel `area` into the `polity_name` vocabulary for a
# name-keyed proxy join; commit 2210d05d moved that join onto the polity, and
# the relabelling became inert with respect to every published number.
.read_gdp_pop <- function(years = NULL) {
  dt <- .read_input("gdp-population", years = years, year_col = "Year")
  if ("Year" %in% names(dt)) {
    data.table::setnames(dt, "Year", "year")
  }
  dt
}

# Enrich codes-only primary output with names needed by the CBS pipeline.
# build_primary_production() may already return item_cbs_name (a newer, richer
# output than the "codes-only" shape this function originally assumed);
# re-adding it via add_item_cbs_name() would collide with the existing column
# (dplyr suffixes both to .x/.y) and leave no plain item_cbs_name to rename.
# Skip the join when the name is already present.
.enrich_primary_with_names <- function(primary_all) {
  out <- primary_all |>
    add_area_name() |>
    dplyr::rename(area = area_name)
  if (!"item_cbs_name" %in% names(out)) {
    out <- add_item_cbs_name(out, code_column = "item_cbs_code")
  }
  dplyr::rename(out, item_cbs = item_cbs_name)
}

.primary_to_cbs <- function(primary_all) {
  fodder_codes <- c(2000L, 2001L, 2002L, 2003L, 3002L)

  dt <- .enrich_primary_with_names(primary_all)
  if (!data.table::is.data.table(dt)) {
    data.table::setDT(dt)
  }
  dt[, element := "production"]
  dt <- dt[!is.na(item_cbs_code)]
  by_cols <- c(
    "year",
    "area",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "unit",
    "element"
  )
  # The sum is over the production items that map to one CBS item, so the flag
  # of the CBS row is only defined when every one of them agrees -- a CBS
  # tonnage built from an official item and an imputed one is neither
  # (whep#581, whep#1044). Without this the flag would not survive
  # `.primary_to_cbs()` at all, and the FAOSTAT_prod rows of the CBS would stay
  # NA however faithfully `build_primary_production()` reported it. An
  # unflagged part is WHEP's own estimate, so it blocks the flag too.
  agg <- dt[, .(value = sum(value, na.rm = TRUE)), by = by_cols]
  dt <- .add_folded_fao_flags(agg, dt, by_cols, unflagged = "blocks")
  dt <- dt[!is.na(area)]

  feed_dt <- dt[item_cbs_code %in% fodder_codes]
  feed_dt <- data.table::copy(feed_dt)
  feed_dt[, element := "feed"]

  dt <- data.table::rbindlist(list(dt, feed_dt), use.names = TRUE)
  dt[unit == "tonnes"]
}

# The harvested area the pre-1962 seed back-cast recovers its rate from.
#
# Keyed on the CODE, never on the `area` label. This table is joined onto the
# pre-1962 CBS frame in `.fill_historical_destinies()`, and the two sides speak
# different dialects of one vocabulary. Both carry exactly one label per code,
# but they pick it by different rules: here `.enrich_primary_with_names()`
# takes the FAOSTAT-facing name of the code's LATEST polity via
# `add_area_name()` ("Poland", "Czechoslovakia", "Russian Federation"), while
# the CBS side carries what `.cbs_area_labels()` stamps -- best source, first
# year, alphabetical -- which is the periodized polity name ("Poland
# (1945-2025)", "Czechoslovakia (1947-1993)", "Russia (1991-2014)"). Measured
# on a real 1850-2023 build, 38 of the 186 codes both sides carry disagree,
# and joining on the label as well as the code dropped 101,578 of 423,836
# harvested-area keys, 24.0% of them (whep#699).
#
# Dropping `area` from the aggregation as well as from the join is what keeps
# that join one-to-one: a code that arrived under two labels would otherwise
# give one `(year, area_code, item_cbs_code)` two rows and duplicate the CBS
# row it matches.
.primary_to_cbs_area <- function(primary_all) {
  dt <- .enrich_primary_with_names(primary_all)
  if (!data.table::is.data.table(dt)) {
    data.table::setDT(dt)
  }
  dt[, element := "production"]
  dt <- dt[!is.na(item_cbs_code)]
  by_cols <- c(
    "year",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "unit",
    "element"
  )
  dt <- dt[, .(value = sum(value, na.rm = TRUE)), by = by_cols]
  dt <- dt[unit == "ha" & element == "production"]
  data.table::setnames(dt, "value", "area_ha")
  dt[, c("unit", "element") := NULL]
  dt
}

# The residue rows the CBS carries, and only those.
#
# This used to copy the whole residue PRODUCTION row and relabel the copy as a
# use: `feed` for Straw and Other crop residues, `other_uses` for Firewood. So
# 100% of residue production was booked as eaten or burned, with no recovery
# rate and no feed-use fraction -- 7.21 Pg of residue feed at 2020 (fresh
# matter, first reported as dry, whep#1330), against the ~1.3 Pg the
# package's own coefficients give, and 5.74 Pg of it reaching
# feed availability, where it displaced pasture: grass demand was met as grass
# only 37% of the time while residues ran at 202% of theirs.
#
# The balance now carries only the residue that LEAVES the field.
# `production` is the recovered residue, `feed` its feed-use share and
# `other_uses` the rest, so production = feed + other_uses exactly. What stays
# on the field is not a commodity and never enters the balance; it reaches the
# soil through `residue_soil_dm_t` on the crop-NPP path, which is what stops
# the two sides of WHEP disagreeing about the same straw.
#
# Firewood is recovered like the others but is fuel, never feed, so its whole
# recovered mass is `other_uses`. Keyed on the residue item CODE rather than
# its name, unlike the name test this replaces.
.residue_cbs_elements <- function(
  res,
  bedding = "wirsenius",
  bedding_fraction = 0
) {
  feed_items <- c(2105L, 2106L) # Straw, Other crop residues
  split <- .residue_recovered_split(
    res,
    bedding = bedding,
    bedding_fraction = bedding_fraction
  )
  base <- dplyr::select(split, -"value", -"recovered", -"feed_dm_t")
  is_feed_item <- as.integer(split$item_cbs_code_residue) %in% feed_items
  dplyr::bind_rows(
    dplyr::mutate(base, element = "production", value = split$recovered),
    dplyr::mutate(
      base,
      element = "feed",
      value = dplyr::if_else(is_feed_item, split$feed_dm_t, 0)
    ),
    dplyr::mutate(
      base,
      element = "other_uses",
      value = dplyr::if_else(
        is_feed_item,
        split$recovered - split$feed_dm_t,
        split$recovered
      )
    )
  ) |>
    dplyr::filter(.data$value > 0)
}

# Recovered residue and its feed share, per row of `get_primary_residues()`.
#
# `calculate_residue_destinies()` keys on `item_prod_code` (for the Krausmann
# recovery category) while the pinned residue table is keyed on the CBS crop
# item, so each row is bridged to the category (or categories) its CBS code
# covers. The bridge is 1:1 for 72 of the 73 CBS codes that carry a category;
# only 2570 spans two (Castor Beans and Rapeseed), and its mass is split
# evenly between them rather than being assigned to whichever came first.
# The representative `item_prod_code` per category is exact, not an
# approximation: the destiny function reads nothing else from it.
#
# Units: `value` is FRESH matter (whep#1215), and so is everything derived from
# it here, `residue_dm_t` and `feed_dm_t` included -- the names are the destiny
# function's column contract, and its rates are unitless. The feed allocator
# converts to dry matter with `.residue_feed_kgdm()`.
.residue_recovered_split <- function(
  res,
  warn = TRUE,
  method_destiny = "recovery_regional",
  bedding = "wirsenius",
  bedding_fraction = 0
) {
  res <- tibble::as_tibble(res)
  res$item_cbs_code_crop <- as.integer(res$item_cbs_code_crop)
  n_res <- nrow(res)
  res$.residue_row <- seq_len(n_res)
  bridge <- .residue_krausmann_bridge()
  if (nrow(bridge) > 0L) {
    w <- as.numeric(bridge$category_weight)
    w_sum <- stats::ave(w, bridge$item_cbs_code_crop, FUN = sum)
    bridge$category_share <- w / w_sum
  } else {
    bridge$category_share <- double()
  }
  dest <- dplyr::left_join(
    res,
    bridge,
    by = "item_cbs_code_crop",
    relationship = "many-to-many"
  )
  dest <- if (rlang::has_name(dest, "area_code")) {
    dplyr::left_join(dest, .residue_destiny_regions(), by = "area_code")
  } else {
    .attach_polity_residue_regions(dest)
  }
  # Split a multi-category CBS crop by how many PRODUCTION ITEMS each of its
  # categories covers, not evenly. Only item 2570 ("Oilcrops, Other") spans
  # two, and its twelve production items are not one-and-eleven: an even
  # split silently gives the minority category half the mass, which is an
  # unweighted mean of two recovery rates rather than the crop's own.
  dest$residue_dm_t <- as.numeric(dest$value) * dest$category_share
  dest <- calculate_residue_destinies(
    dest,
    method = method_destiny,
    bedding = bedding,
    bedding_fraction = bedding_fraction
  )
  collapsed <- .collapse_residue_destiny(dest, n_res)
  out <- res
  out$.residue_row <- NULL
  out$recovered <- collapsed$recovered
  out$feed_dm_t <- collapsed$feed_dm_t
  out$method_residue_destiny <- collapsed$method_residue_destiny
  out$method_residue_recovery <- collapsed$method_residue_recovery
  if (isTRUE(warn)) {
    .warn_unrecovered_residue(out)
  }
  out
}

# Collapse calculate_residue_destinies() back to one row per input residue row.
# Fast-paths the ~99% of rows with a unique .residue_row and runs C GForce sum()
# only over duplicated multi-category rows (e.g. CBS item 2570).
#
# EVERY removed destiny enters `recovered` (feed + bedding + burn). Bedding is
# carved out of burn by calculate_residue_destinies(), so summing all three
# keeps `production = feed + other_uses` closed.
.collapse_residue_destiny <- function(dest, n_res) {
  if (n_res == 0L || nrow(dest) == 0L) {
    return(list(
      recovered = rep(NA_real_, n_res),
      feed_dm_t = rep(NA_real_, n_res),
      method_residue_destiny = rep(NA_character_, n_res),
      method_residue_recovery = rep(NA_character_, n_res)
    ))
  }
  row_id <- dest$.residue_row
  rec <- as.numeric(
    dest$residue_feed_dm_t +
      dest$residue_bedding_dm_t +
      dest$residue_burn_dm_t
  )
  feed <- as.numeric(dest$residue_feed_dm_t)
  md <- as.character(dest$method_residue_destiny)
  mr <- as.character(dest$method_residue_recovery)

  if (!anyDuplicated(row_id) && length(row_id) == n_res) {
    rec[is.na(rec)] <- 0
    feed[is.na(feed)] <- 0
    if (identical(row_id, seq_len(n_res))) {
      return(list(
        recovered = rec,
        feed_dm_t = feed,
        method_residue_destiny = md,
        method_residue_recovery = mr
      ))
    }
    ord <- order(row_id)
    return(list(
      recovered = rec[ord],
      feed_dm_t = feed[ord],
      method_residue_destiny = md[ord],
      method_residue_recovery = mr[ord]
    ))
  }

  out_rec <- rep(NA_real_, n_res)
  out_feed <- rep(NA_real_, n_res)
  out_md <- rep(NA_character_, n_res)
  out_mr <- rep(NA_character_, n_res)

  dup_ids <- unique(row_id[duplicated(row_id)])
  is_dup <- row_id %in% dup_ids
  if (any(!is_dup)) {
    u_id <- row_id[!is_dup]
    rec_u <- rec[!is_dup]
    rec_u[is.na(rec_u)] <- 0
    feed_u <- feed[!is_dup]
    feed_u[is.na(feed_u)] <- 0
    out_rec[u_id] <- rec_u
    out_feed[u_id] <- feed_u
    out_md[u_id] <- md[!is_dup]
    out_mr[u_id] <- mr[!is_dup]
  }
  if (length(dup_ids) > 0L) {
    dt_dup <- data.table::data.table(
      .residue_row = row_id[is_dup],
      .rc_rec = rec[is_dup],
      .rc_feed = feed[is_dup]
    )
    agg <- dt_dup[,
      .(
        recovered = sum(.rc_rec, na.rm = TRUE),
        feed_dm_t = sum(.rc_feed, na.rm = TRUE)
      ),
      by = .residue_row
    ]
    d_id <- agg$.residue_row
    first_idx <- match(d_id, row_id)
    out_rec[d_id] <- agg$recovered
    out_feed[d_id] <- agg$feed_dm_t
    out_md[d_id] <- md[first_idx]
    out_mr[d_id] <- mr[first_idx]
  }
  list(
    recovered = out_rec,
    feed_dm_t = out_feed,
    method_residue_destiny = out_md,
    method_residue_recovery = out_mr
  )
}

# CBS crop item -> a representative production item for each Krausmann
# recovery category it covers, WITH the number of production items that
# category covers for this CBS code, so a crop spanning two categories can be
# split by how much of it each really is.
.residue_krausmann_bridge <- function(items = whep::items_prod_full) {
  keyed <- items |>
    dplyr::filter(!is.na(.data$Cat_Krausmann)) |>
    dplyr::mutate(item_cbs_code_crop = as.integer(.data$item_cbs_code))
  weights <- keyed |>
    dplyr::summarise(
      category_weight = dplyr::n(),
      .by = c("item_cbs_code_crop", "Cat_Krausmann")
    )
  keyed |>
    dplyr::distinct(
      .data$item_cbs_code_crop,
      .data$Cat_Krausmann,
      .keep_all = TRUE
    ) |>
    dplyr::transmute(
      item_cbs_code_crop = .data$item_cbs_code_crop,
      Cat_Krausmann = .data$Cat_Krausmann,
      item_prod_code = as.character(.data$item_prod_code)
    ) |>
    dplyr::left_join(weights, by = c("item_cbs_code_crop", "Cat_Krausmann")) |>
    dplyr::select(-"Cat_Krausmann")
}

# The two regional vocabularies the destiny split needs, per area_code:
# region_krausmann for the recovery rate, UN M49 sub-region for the feed-use
# fraction. They are different vocabularies on purpose (see
# .residue_destiny_recovery): region_UN_sub -> region_HANPP is not 1:1.
.residue_destiny_regions <- function() {
  .area_region_attributes(c("region_krausmann", "region_un_sub"))
}

# Attach `region_krausmann` and `region_un_sub` directly from
# `whep::polity_regions` via `match()` when a residue table is keyed on
# `polity_code` (or `reporting_polity_code`) with no `area_code`.
.attach_polity_residue_regions <- function(df) {
  pol_col <- if (rlang::has_name(df, "polity_code")) {
    "polity_code"
  } else if (rlang::has_name(df, "reporting_polity_code")) {
    "reporting_polity_code"
  } else {
    NULL
  }
  if (is.null(pol_col)) {
    return(df)
  }
  pr <- whep::polity_regions
  idx <- match(as.character(df[[pol_col]]), pr$polity_code)
  if (!rlang::has_name(df, "region_krausmann")) {
    df$region_krausmann <- pr$region_krausmann[idx]
  }
  if (!rlang::has_name(df, "region_un_sub")) {
    df$region_un_sub <- pr$region_un_sub[idx]
  }
  df
}

# Residue that recovers nothing leaves the balance entirely: all of it stays on
# the field, so no CBS row is written for it. That is the right default --
# inventing a recovery rate would be worse -- but it is mass leaving the CBS,
# so it is said out loud rather than simply not appearing.
#
# THREE DIFFERENT THINGS PRODUCE A ZERO HERE and this warning cannot tell them
# apart, which is why it names none of them: the recovery table really gives
# zero (18 of its 160 rows), the crop reaches no `Cat_Krausmann` category, or
# the row's region label reaches no recovery region (whep#1175).
# `calculate_residue_destinies()` separates the last two from the first, and
# warns about them itself, through `residue_recovery_matched`.
.warn_unrecovered_residue <- function(out) {
  gone <- out[!is.na(out$recovered) & out$recovered == 0 & out$value > 0, ]
  if (nrow(gone) == 0) {
    return(invisible(NULL))
  }
  items <- sort(unique(gone$item_cbs_code_crop))
  cli::cli_warn(c(
    "{nrow(gone)} crop-residue row{?s} recover nothing, so they carry no CBS
     production: {round(sum(gone$value, na.rm = TRUE) / 1e6)} Mt over
     {length(items)} crop item{?s}.",
    i = "Their recovery rate is zero -- given as zero, or missing and read as
         zero -- so the whole residue is left on the field and reaches the soil
         rather than the balance. {.field residue_recovery_matched} says
         which."
  ))
  invisible(NULL)
}

.read_crop_residues <- function(years = NULL, residues = NULL) {
  items_prod <- whep::items_prod_full

  if (is.null(residues)) {
    residues <- get_primary_residues()
  }
  res <- residues |>
    .filter_years(years) |>
    .residue_cbs_elements()

  # Map back to item_cbs names for CBS integration
  res <- add_item_cbs_name(res, code_column = "item_cbs_code_residue") |>
    dplyr::rename(item_cbs = item_cbs_name)

  dt <- data.table::as.data.table(res)
  dt <- dt[!is.na(item_cbs)]

  items_bridge <- data.table::as.data.table(items_prod)[,
    .(item_cbs, item_cbs_code)
  ]
  items_bridge <- unique(items_bridge, by = c("item_cbs", "item_cbs_code"))
  dt <- merge(dt, items_bridge, by = "item_cbs", all.x = TRUE, sort = FALSE)

  dt <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "area_code", "item_cbs", "item_cbs_code", "element")
  ]

  dt <- .add_polity_columns_dt(
    dt,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE
  )
  # Say what is dropped. Of the places this pipeline discards rows with no
  # polity, the trade ones already announce it and this one did not, so the
  # residue rows that `get_primary_residues()` could not attribute to an area
  # disappeared here without a word: 3,937 of 246,471 at full range.
  #
  # Today it always reports the single code `NA`, because every non-NA area code
  # reaching here came out of the crosswalk in the first place. That is the point
  # of it -- it stays as the tripwire for a code that is real but unmapped, and
  # `.warn_residues_no_area()` names the labels and years upstream where the
  # attribution actually fails.
  .warn_unmapped_codes(dt, "polity_code", "area_code", "crop residues")
  dt <- dt[!is.na(polity_code)]

  # Because every reporting area is unfolded (`polity_area_code == area_code`),
  # `(area_code, year)` uniquely determines `(polity_code, polity_name,
  # has_geometry)`. Carry them through directly.
  out <- dt[,
    .(
      area = polity_name[1L],
      value = sum(value, na.rm = TRUE),
      reporting_polity_code = polity_code[1L],
      reporting_polity_name = polity_name[1L],
      reporting_polity_has_geometry = has_geometry[1L],
      polity_area_code = polity_area_code[1L]
    ),
    by = c(
      "year",
      "area_code",
      "item_cbs",
      "item_cbs_code",
      "element"
    )
  ]
  data.table::setcolorder(out, c("year", "area_code", "area"))
  out
}

# Verify cached CB extracts from a production build still carry the current
# account ledger and stock-sign convention before reusing them.
.cbs_reuse_extracts <- function(extracts) {
  sources <- c("fbs_new", "fbs_old", "cbs_crops", "cbs_animals")
  !is.null(extracts) &&
    all(rlang::has_name(extracts, sources)) &&
    purrr::every(extracts[sources], \(data) {
      !is.null(attr(data, "source_accounts")) &&
        identical(attr(data, "stock_convention"), "addition_positive")
    })
}

# -- The pre-1961 crop-residue back-cast (whep#1508) ---------------------------
#
# The `crop_residues` pin starts in 1961, so before it the balance had residue
# USES and no residue PRODUCTION. The generic back-cast grew Straw, Other crop
# residues and Firewood `feed` and `other_uses` along population and
# agricultural land, nothing grew their production, and the balance closed
# through `stock_variation`: measured on a real 1955-1965 build, 2.68 Gt of
# residue in 1955 and 2.91 Gt in 1960 booked as a draw on stocks that never
# existed.
#
# The crop the residue comes from is produced before 1961, so the residue is
# grown back along it, per area, crop and residue item, and then split into
# recovered production, feed and other uses by `.residue_cbs_elements()`, the
# same split every 1961+ row gets. Production therefore equals feed plus other
# uses in every back-cast year, as it does after 1961.
#
# What it grows along is the choice of `build_commodity_balances()`'s
# `residue_backcast`, which documents what each moves:
#
# - `"own_method"` grows each row along the basis its first-year value was
#   built on. Cereal residue, and since whep#1561 the residue of every
#   non-cereal IPCC Table 11.2 gives a line for, is recomputed with
#   `calculate_crop_residues()` from production and harvested area
#   (`.residue_ratio_corrected()`), so it grows along that estimator applied
#   to the earlier year's crops, yield response included. Every other row is
#   the predecessor's product-times-ratio model or a per-product anchor, so
#   it grows along crop production; an oil
#   palm row anchored per hectare grows along harvested area. The pin's
#   harvest-index change factor is not shipped (`get_primary_residues()`), so
#   for those rows it is held at its 1961 value -- assumed, unverified: older
#   varieties had lower harvest indices, which would put more residue on each
#   tonne of crop.
# - `"production_ratio"` grows every row along its crop's production.
# - `"area_rate"` grows every row along its crop's harvested area.
.cbs_residue_backcast_choices <- function() {
  c("own_method", "production_ratio", "area_rate")
}

# The back-cast residue as CBS rows on the reporting bucket, with the source
# label that marks them as WHEP's estimate rather than a reported figure.
.cbs_residue_backcast <- function(
  residues,
  primary_all,
  years,
  method = .cbs_residue_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  method <- rlang::arg_match(method, .cbs_residue_backcast_choices())
  rows <- .backcast_crop_residues(
    residues,
    primary_all,
    years,
    method = method,
    aggregate_proxy = aggregate_proxy
  )
  if (nrow(rows) == 0L) {
    return(.empty_historical_cbs())
  }
  out <- .read_crop_residues(residues = rows) |>
    tibble::as_tibble() |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area = .data$area,
      area_code = as.integer(.data$area_code),
      item_cbs = .data$item_cbs,
      item_cbs_code = as.integer(.data$item_cbs_code),
      element = .data$element,
      source = .residue_backcast_source(method),
      value = .data$value
    )
  attr(out, "residue_feed_kgdm") <- .residue_feed_kgdm(rows)
  out
}

# Pre-1962 back-cast values outrank every other source in
# `.cbs_source_rank()` because the label starts with `"historical_"`.
.residue_backcast_source <- function(method) {
  paste0("historical_residue_", method)
}

# Gross residue rows (the `get_primary_residues()` schema) for every year of
# `years` before the first year `residues` reports. Each (area, crop, residue
# item) keeps the ratio of its residue to its basis in that first year, spent
# on the basis of the earlier year. A year in which production reports no such
# crop gets no residue: there is nothing for it to be the residue of.
.backcast_crop_residues <- function(
  residues,
  primary_all,
  years,
  method = .cbs_residue_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  method <- rlang::arg_match(method, .cbs_residue_backcast_choices())
  residues <- tibble::as_tibble(residues)
  if (nrow(residues) == 0L) {
    return(.empty_residue_backcast())
  }
  anchor_year <- min(residues$year)
  target <- as.integer(years[years < anchor_year])
  if (length(target) == 0L) {
    return(.empty_residue_backcast())
  }
  first <- .residue_backcast_rows(residues, anchor_year, method)
  proxy <- .residue_backcast_proxy(
    primary_all,
    c(target, anchor_year),
    dplyr::distinct(first, .data$basis, .data$item_cbs_code_crop),
    aggregate_proxy
  )
  anchor <- .residue_backcast_anchor(first, proxy)
  .report_residue_backcast(anchor)
  keys <- c("year", "proxy_area_code", "item_cbs_code_crop", "basis")
  anchor |>
    dplyr::filter(.data$proxy > 0) |>
    dplyr::transmute(
      area_code = .data$area_code,
      proxy_area_code = .data$proxy_area_code,
      item_cbs_code_crop = .data$item_cbs_code_crop,
      item_cbs_code_residue = .data$item_cbs_code_residue,
      basis = .data$basis,
      method_residue = .data$method_residue,
      per_proxy = .data$value / .data$proxy,
      dm_per_proxy = .data$value_dm / .data$proxy
    ) |>
    tidyr::expand_grid(year = target) |>
    dplyr::inner_join(proxy, by = keys) |>
    dplyr::transmute(
      year = .data$year,
      area_code = .data$area_code,
      item_cbs_code_crop = .data$item_cbs_code_crop,
      item_cbs_code_residue = .data$item_cbs_code_residue,
      value = .data$per_proxy * .data$proxy,
      value_dm = .data$dm_per_proxy * .data$proxy,
      method_residue = .data$method_residue
    ) |>
    dplyr::filter(.data$value > 0)
}

.empty_residue_backcast <- function() {
  tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = double(),
    value_dm = double(),
    method_residue = character()
  )
}

# The first-year residue rows, each stamped with the basis it grows along.
.residue_backcast_rows <- function(residues, anchor_year, method) {
  residues |>
    dplyr::filter(.data$year == anchor_year, !is.na(.data$area_code)) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = as.integer(.data$area_code),
      polity_area_code = as.integer(.data$polity_area_code),
      item_cbs_code_crop = as.integer(.data$item_cbs_code_crop),
      item_cbs_code_residue = as.integer(.data$item_cbs_code_residue),
      value = .data$value,
      value_dm = .data$value_dm,
      method_residue = .data$method_residue,
      basis = .residue_backcast_basis(.data$method_residue, method)
    )
}

# What a residue row grows along: `"production"`, `"area"`, or the name of the
# `calculate_crop_residues()` method its first-year value was computed with.
.residue_backcast_basis <- function(method_residue, method) {
  if (method == "production_ratio") {
    return(rep("production", length(method_residue)))
  }
  if (method == "area_rate") {
    return(rep("area", length(method_residue)))
  }
  estimators <- rlang::fn_fmls(calculate_crop_residues)$method |> eval()
  dplyr::case_when(
    method_residue %in% estimators ~ method_residue,
    method_residue == "malaysia_nbs_per_hectare" ~ "area",
    .default = "production"
  )
}

# The first-year rows with the value of their basis in that year, in the
# territory each is read against.
#
# The territory is the residue row's own `area_code`, with two exceptions the
# production build does not carry as a code. Rest of World (999) is the summed
# members `.residue_backcast_proxy()` appends under `aggregate_proxy =
# "member_sum"`, as in `.fill_with_proxies()` (whep#724). And a code production
# does not report at all is read through the bucket it resolves to in the
# first year: the pin books all of Sudan on the post-2011 code 276 from 1961,
# which resolves to the former Sudan, 206, the code production carries.
.residue_backcast_anchor <- function(first, proxy) {
  carried <- c(unique(proxy$proxy_area_code), .rest_of_world_code())
  first |>
    dplyr::mutate(
      proxy_area_code = dplyr::if_else(
        .data$area_code %in% carried,
        .data$area_code,
        .data$polity_area_code
      )
    ) |>
    dplyr::left_join(
      proxy,
      by = c("year", "proxy_area_code", "item_cbs_code_crop", "basis")
    )
}

# Each basis per year, area and CBS crop item, for the crops that need it.
.residue_backcast_proxy <- function(
  primary_all,
  years,
  needs,
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  aggregate_proxy <- rlang::arg_match(
    aggregate_proxy,
    .cbs_aggregate_proxy_choices()
  )
  crops <- .residue_backcast_crops(primary_all, years)
  proxy <- needs |>
    dplyr::summarise(
      crop_codes = list(.data$item_cbs_code_crop),
      .by = "basis"
    ) |>
    purrr::pmap(\(basis, crop_codes) {
      .residue_basis_values(
        dplyr::filter(crops, .data$item_cbs_code_crop %in% crop_codes),
        basis
      )
    }) |>
    dplyr::bind_rows(.residue_basis_values(crops[0, ], "production"))
  if (aggregate_proxy == "member_sum") {
    members <- .rest_of_world_member_codes()
    proxy <- dplyr::bind_rows(
      proxy,
      proxy |>
        dplyr::filter(.data$area_code %in% members) |>
        dplyr::mutate(area_code = .rest_of_world_code())
    )
  }
  dt <- data.table::as.data.table(proxy)
  dt[, proxy := as.numeric(proxy)]
  dt <- dt[,
    .(proxy = sum(proxy, na.rm = TRUE)),
    by = c("year", "area_code", "item_cbs_code_crop", "basis")
  ]
  data.table::setnames(dt, "area_code", "proxy_area_code")
  tibble::as_tibble(dt)
}

# Crop production (t) and harvested area (ha) per year, area and production
# item, with the CBS crop item each maps to.
.residue_backcast_crops <- function(primary_all, years) {
  dt <- data.table::as.data.table(primary_all)[
    unit %in%
      c("tonnes", "ha") &
      year %in% years &
      !is.na(item_cbs_code) &
      !is.na(value)
  ]
  dt <- dt[,
    .(value = sum(value)),
    by = .(
      year = as.integer(year),
      area_code = as.integer(area_code),
      item_cbs_code_crop = as.integer(item_cbs_code),
      item_prod_code = as.character(item_prod_code),
      unit
    )
  ]
  data.table::dcast(
    dt,
    year + area_code + item_cbs_code_crop + item_prod_code ~ unit,
    value.var = "value",
    fill = NA_real_
  ) |>
    tibble::as_tibble() |>
    ensure_columns(tibble::tibble(tonnes = double(), ha = double())) |>
    dplyr::rename(production_t = "tonnes", area_ha = "ha")
}

# One basis's values per production item. An estimator basis needs both a
# production and a harvested area, as it does in `.residue_cereal_production()`.
.residue_basis_values <- function(crops, basis) {
  keys <- c("year", "area_code", "item_cbs_code_crop")
  if (basis %in% c("production", "area")) {
    col <- if (basis == "production") "production_t" else "area_ha"
    return(
      crops |>
        dplyr::select(dplyr::all_of(keys), proxy = dplyr::all_of(col)) |>
        dplyr::mutate(basis = basis)
    )
  }
  crops |>
    dplyr::filter(.data$production_t > 0, .data$area_ha > 0) |>
    dplyr::left_join(
      dplyr::select(.residue_area_regions(), "area_code", "region_hanpp"),
      by = "area_code"
    ) |>
    calculate_crop_residues(method = basis) |>
    dplyr::select(dplyr::all_of(keys), proxy = "residue_dm_t") |>
    dplyr::mutate(basis = basis)
}

# Say how much first-year residue could not be grown back, because production
# reports no crop for it to grow along in that year. It is left out of every
# earlier year rather than given a residue with nothing behind it.
.report_residue_backcast <- function(anchor) {
  lost <- anchor[is.na(anchor$proxy) | anchor$proxy <= 0, ]
  if (nrow(lost) == 0L) {
    return(invisible(NULL))
  }
  n_rows <- nrow(lost)
  tonnes <- .cbs_tonnes(sum(lost$value))
  share <- round(100 * sum(lost$value) / sum(anchor$value), 2)
  first_year <- min(anchor$year)
  areas <- sort(unique(lost$area_code))
  cli::cli_inform(
    c(
      "i" = "{n_rows} first-year crop-residue row{?s} find{?s/} no crop
        production or area to grow back along, so
        {cli::qty(n_rows)}{?it is/they are} not back-cast before
        {first_year}: {tonnes}, {share}% of that year's residue.",
      " " = "Areas: {.val {areas}}."
    ),
    class = "whep_residue_backcast"
  )
  invisible(NULL)
}

.read_land_areas_wide <- function(years = NULL) {
  land_areas <- .read_land_areas(years = years)
  varnames_cropland <- c(
    "c3ann",
    "c3per",
    "c4ann",
    "c4per",
    "c3nfx"
  )
  varnames_pasture <- c("pastr", "range")

  # Keyed on the reporting bucket, not on the label .read_land_areas() attaches:
  # that label is the crosswalk's static area_name, while the frame this feeds
  # carries the periodized polity_name. `polity_area_code` rather than
  # `polity_code` because the frame is aggregated to buckets and its `area_code`
  # IS the bucket -- see .fill_with_proxies().
  land_wide <- land_areas |>
    .proxy_bucket_key(iso3_col = "iso3c") |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        Land_Use %in% varnames_cropland,
        "Cropland",
        dplyr::if_else(Land_Use %in% varnames_pasture, "Pasture", "Other")
      )
    ) |>
    dplyr::filter(land_use != "Other") |>
    dplyr::summarise(
      area_mha = sum(Area_Mha, na.rm = TRUE),
      .by = c(year, area_code, land_use)
    ) |>
    tidyr::pivot_wider(
      names_from = land_use,
      values_from = area_mha
    )

  if (!"Cropland" %in% names(land_wide)) {
    land_wide$Cropland <- 0
  }
  if (!"Pasture" %in% names(land_wide)) {
    land_wide$Pasture <- 0
  }
  land_wide |>
    dplyr::mutate(agriland = .data$Cropland + .data$Pasture)
}

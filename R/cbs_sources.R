# -- Source combination --------------------------------------------------------

.cbs_combine_sources <- function(
  inputs,
  bucket_coverage = .cbs_coverage_choices()
) {
  inputs <- .cbs_coverage_inputs(inputs, bucket_coverage)
  inputs <- .cbs_palm_coverage(inputs, bucket_coverage)
  items <- whep::items_full
  cbs_trade <- whep::cbs_trade_codes

  # Palm kernels fix
  palm_kernels <- .fix_palm_kernels(inputs)

  # Traded residues fix
  traded_residues <- .get_traded_residues(
    inputs$fao_trade,
    cbs_trade,
    items
  )

  # Fibre and tobacco from new CBS
  fiber_tobacco <- .get_fiber_tobacco(
    inputs$cbs_new,
    cbs_trade,
    items
  )

  # Combine all sources
  cbs_raw_all <- .assemble_cbs_sources(
    inputs,
    palm_kernels,
    traded_residues,
    fiber_tobacco,
    items
  )

  # Losses, residuals and tourist use are parked in the source ledger and
  # restored after calibration by .cbs_restore_accounts(); the calibration
  # itself never sees them, so admitting them moves no calibrated quantity.
  source_accounts <- .cbs_account_observations(cbs_raw_all)
  cbs_raw_all <- cbs_raw_all[!element %in% .cbs_account_only_elements()]

  # Select best value among sources, with FBS trade on the old vintage's
  # level (whep#1495, whep#1550)
  out <- .select_best_source(cbs_raw_all, rebase = inputs$fbs_rebase)
  attr(out, "coverage_log") <- attr(inputs, "coverage_log")
  attr(out, "source_accounts") <- source_accounts
  attr(out, "palm_kernel_support") <- attr(inputs, "palm_kernel_support")
  out
}

# Oil cakes, molasses, fibres, palm kernels and hides taken straight from the
# FAOSTAT trade record, which the commodity balances do not cover from 2014 on.
#
# `.mass_only_trade()`'s rule applies here too, for the same source: the
# summarise below drops `unit` from the key, and `.read_fao_trade()` emits
# `An`, `1000 An` and `No` alongside `t` (whep#865). None of them reaches this
# point today -- measured on the real pin at 2014+, all 85,635 rows of these 63
# trade codes are `t` and no output key draws from two units -- so the filter
# is a no-op on current data. It is the crosswalk edit or the FAOSTAT relabel
# it guards against, which would otherwise add head counts to a tonnes column
# with nothing downstream able to see it.
.get_traded_residues <- function(fao_trade, cbs_trade, items) {
  fao_trade |>
    dplyr::filter(year > 2013) |>
    dplyr::left_join(
      cbs_trade |>
        dplyr::select(item_code_trade, item_cbs),
      by = "item_code_trade"
    ) |>
    dplyr::left_join(
      items |>
        dplyr::select(item_cbs, item_cbs_code, comm_group),
      by = "item_cbs"
    ) |>
    dplyr::filter(
      comm_group == "Oil cakes" |
        item_cbs %in%
          c(
            "Molasses",
            "Jute",
            "Jute-Like Fibres",
            "Sisal",
            "Hard Fibres, Other",
            "Soft Fibres, Other",
            "Palm kernels",
            "Hides and skins"
          )
    ) |>
    .drop_non_mass_rows("faostat-trade-totals") |>
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .by = c(
        year,
        area,
        area_code,
        item_cbs,
        item_cbs_code,
        element
      )
    )
}

# Fibre and tobacco rows from the Commodity Balances (non-food) record, which
# the food balance sheets do not carry.
#
# The summarise below drops `unit` from the key, so a mixed-unit `cbs_new`
# would sum two denominations into one `value` -- the same shape as whep#865
# one source over. This cannot happen today, and not for a reassuring reason:
# the `faostat-cbs-new` pin ships `Unit` as a logical column holding a single
# `TRUE` for all 58,107 rows, which `.normalise_units()` stringifies to
# `"TRUE"` (whep#1025). One unit is one unit, so the assertion passes and no
# value moves -- and it is what will catch the mixture the moment that pin
# carries real unit labels again. A mass-only filter is deliberately NOT used
# here: against `"TRUE"` it would drop the entire record.
.get_fiber_tobacco <- function(cbs_new, cbs_trade, items) {
  .abort_if_units_mixed(cbs_new, "faostat-cbs-new")

  cbs_new |>
    dplyr::filter(
      !(element == "production" &
        item_cbs_code %in% .cb_chain_downstream_codes())
    ) |>
    dplyr::rename(
      item_trade = item_cbs,
      item_code_trade = item_cbs_code
    ) |>
    dplyr::left_join(
      cbs_trade |>
        dplyr::select(item_code_trade, item_cbs),
      by = "item_code_trade"
    ) |>
    dplyr::left_join(
      items |> dplyr::select(item_cbs, item_cbs_code),
      by = "item_cbs"
    ) |>
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .by = c(
        year,
        area,
        area_code,
        element,
        item_cbs,
        item_cbs_code
      )
    ) |>
    dplyr::filter(year > 2013)
}

# Commodity Balances (non-food) item codes that are a downstream link of a
# chain mapped onto the same CBS item, so their `production` is the upstream
# link's `Processed` reported a second time (whep#1250). Rubber 836 -> 837:
# on the `faostat-cbs-new` pin (reporting areas, 2010-2023) 837 production /
# 836 Processed has median 1.00 over 374 rows, and no 837 production row
# lacks an 836 Processed row. Summing both links booked Thailand 2020 at
# 8.26 Mt against 4.86 Mt in FAOSTAT_prod, and Uzbekistan -- which grows no
# rubber but processes imported 836 -- as a 3.2 kt producer. Dropping the
# downstream production counts the chain's production once, at its primary
# link, and closes the aggregated balance: supply (primary production plus
# both links' net trade and stock change) then equals the last link's uses.
#
# Tobacco 828/829/831 (cigarettes, cigars, other manufactured tobacco,
# whep#1276) are listed on a different ground: the chain reports no
# `Processed`, so the link is not confirmed by a ratio, but the products are
# not a crop. Primary tobacco production is the unmanufactured leaf (826), the
# only tobacco item FAOSTAT_prod carries, and the products are made from leaf
# already in the balance as 826 production or import. Over the years read
# here (2014+) the pin gives them production in 5 areas, up to 261 kt a year
# (2014); the Netherlands 2019 has 54.3 kt of 831 and no 826 production.
# Their trade is still booked, in product mass.
#
# Deliberately NOT listed, though the shape is the same: wool 987 -> 988
# (greasy -> degreased, ~0.6 t/t) and silk 1185 -> 1186/1187 (cocoons -> raw
# silk, ~0.14 t/t, whep#1251) change mass basis along the chain, so which
# link's production to keep is a basis decision, not a dedup.
.cb_chain_downstream_codes <- function() {
  c(837L, 828L, 829L, 831L)
}

.assemble_cbs_sources <- function(
  inputs,
  palm_kernels,
  traded_res,
  fiber_tobacco,
  items
) {
  fbs_new <- if (data.table::is.data.table(inputs$fbs_new)) {
    data.table::copy(inputs$fbs_new)
  } else {
    data.table::as.data.table(inputs$fbs_new)
  }
  fbs_new <- fbs_new[
    !(element %in%
      c("processing", "domestic_supply", "stock_variation") &
      item_cbs_code == 2635)
  ]
  fbs_new <- fbs_new[
    !(element %in%
      c(
        "production",
        "domestic_supply",
        "processing",
        "stock_variation",
        "other_uses",
        "food"
      ) &
      item_cbs == "Palm kernels")
  ]
  if (!data.table::is.data.table(palm_kernels)) {
    data.table::setDT(palm_kernels)
  }
  fbs_new <- data.table::rbindlist(
    list(fbs_new, palm_kernels),
    use.names = TRUE,
    fill = TRUE
  )
  fbs_new[, source := "FAOSTAT_FBS_New"]

  fbs_old <- if (data.table::is.data.table(inputs$fbs_old)) {
    data.table::copy(inputs$fbs_old)
  } else {
    data.table::as.data.table(inputs$fbs_old)
  }
  fbs_old[, source := "FAOSTAT_FBS_Old"]

  cbs <- data.table::rbindlist(
    list(
      inputs$cbs_animals,
      inputs$cbs_crops,
      fiber_tobacco
    ),
    use.names = TRUE,
    fill = TRUE
  )
  cbs[, source := "FAOSTAT_CBS"]

  primary <- data.table::rbindlist(
    list(
      inputs$primary_cbs,
      inputs$crop_residues
    ),
    use.names = TRUE,
    fill = TRUE
  )
  primary[, source := "FAOSTAT_prod"]

  if (!data.table::is.data.table(traded_res)) {
    data.table::setDT(traded_res)
  }
  trade <- traded_res
  trade[, source := "FAOSTAT_trade"]

  # Historical (pre-1961) trade evidence. FAOSTAT trade begins in 1961, so this
  # is the only import/export source feeding the pre-1961 extension.
  trade_hist <- .prepare_trade_hist_source(inputs$trade_hist)

  dt <- data.table::rbindlist(
    list(fbs_new, fbs_old, cbs, primary, trade, trade_hist),
    use.names = TRUE,
    fill = TRUE
  )
  dt <- dt[!is.na(year) & !is.na(area) & !is.na(element)]

  # Copy the production row only. Relabelling every element would leave
  # import, export and supply rows under `processing_primary` too, which
  # `.select_best_source()` sums within a source and averages across the
  # non-primary ones: harmless only while FAOSTAT_prod reports the key
  # (whep#1189).
  dt_pp <- dt[item_cbs %in% .cbs_pp_items() & element == "production"]
  dt_pp[, element := "processing_primary"]

  data.table::rbindlist(list(dt, dt_pp), use.names = TRUE, fill = TRUE)
}

# The items whose entire production is destined for processing, so that their
# `processing_primary` row is a copy of the production row rather than a
# reported destiny (whep#143). Named here rather than inline because the
# construction is what makes their destiny share a trade ratio instead of an
# apportionment -- see `.apply_share_overflow()`.
.cbs_pp_items <- function() {
  c(
    "Oil, palm fruit",
    "Hops",
    "Seed cotton",
    "Coconuts",
    "Hemp",
    "Kapok fruit",
    "Linum"
  )
}

# Label historical trade with its source and restrict it to the pre-1961
# extension window, where FAOSTAT trade does not reach. The polity resolution
# itself already happened in .read_historical_trade(), which keys these rows to
# the polity active in their own reported year.
.prepare_trade_hist_source <- function(trade_hist) {
  if (is.null(trade_hist) || nrow(trade_hist) == 0L) {
    return(data.table::data.table())
  }
  dt <- data.table::as.data.table(trade_hist)
  dt <- dt[year < 1961L]
  data.table::set(dt, j = "source", value = "trade_hist")
  dt
}

.select_best_source <- function(cbs_raw_all, rebase = NULL) {
  # Pivot sources into columns — avoids grouped summarise + nth overhead.
  # Key on the integer `area_code`, not the `area` name: sources disagree on
  # the name for the same code (plain name vs periodized polity name, e.g.
  # code 41 -> "China, mainland" vs "China (PRC)"). Keying on the name would
  # scatter the sources for one country into separate groups so both survive
  # selection and get summed downstream (double-counting production). The
  # human-readable name is re-attached from a per-code lookup at the end.
  key_cols <- c(
    "area_code",
    "year",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  group_cols <- c(
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )

  # `unit` is deliberately not a key -- the selected CBS is tonnes throughout
  # and the output carries no unit column -- so assert that, instead of
  # assuming it. Everything below reads `value` with `unit` already gone: the
  # `fun.aggregate` SUMS a duplicated (key, source) pair and the `other_mean`
  # below AVERAGES across the non-primary sources, so one key reported in two
  # units would silently become one number denominated in neither. The
  # comment on `fun.aggregate` already named that hazard; this is the part
  # that makes it an error rather than a sum.
  #
  # It holds on the real record, and by more than luck: every source that
  # reaches here with a `unit` normalises to `"tonnes"` -- FBS_New's `1000 t`,
  # FBS_Old's `1000 tonnes`, both old CBS pins' `tonnes`, and
  # `.primary_to_cbs()`'s explicit `unit == "tonnes"` filter. FBS_New's one
  # non-mass unit (`1000 No`, total population) is on an element
  # `.extract_fao()` drops. The rest arrive without the column and are tonnes
  # by construction; see `.abort_if_units_mixed()` on why `NA` is tolerated.
  .abort_if_units_mixed(cbs_raw_all, "cbs_raw_all", key_cols = key_cols)

  dt_raw <- data.table::as.data.table(cbs_raw_all)
  dt_raw <- dt_raw[!is.na(area)]
  area_lookup <- .cbs_area_labels(dt_raw)
  # `fao_flag` is kept here on purpose. Reducing to (key, source, value) is
  # what made the documented `fao_flag` column structurally NA: it was gone
  # before `.format_cbs_output()` could carry it, so the branch that stamps
  # NA_character_ was the only one that ever ran (whep#953).
  keep_cols <- c(key_cols, "source", "value")
  if ("fao_flag" %in% names(dt_raw)) {
    keep_cols <- c(keep_cols, "fao_flag")
  }
  dt_raw <- dt_raw[, keep_cols, with = FALSE]

  # Pivot only primary sources (3 cols) instead of all sources.
  # Avoids expensive frankv over many source columns.
  primary_sources <- c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")
  src_pivot <- dt_raw[source %in% primary_sources]
  # `fun.aggregate` is REQUIRED here, and omitting it was a silent data-corruption bug.
  #
  # `dcast()` with no `fun.aggregate` falls back to `length()` as soon as ANY duplicate
  # (key, source) combination exists -- and it applies that function to EVERY cell, not just the
  # duplicated ones. So one duplicate anywhere turns the whole table into row counts. Measured
  # before this change, on a real 2010-2023 build:
  #
  #   classes = FAOSTAT_FBS_New:integer  FAOSTAT_FBS_Old:integer  FAOSTAT_prod:integer
  #   maxima  = 4, 4, 1
  #
  # Those columns are tonnes. A maximum of 4 is impossible. 31,642 duplicated combinations
  # existed at full range, in buckets 206 and 999, so the fallback fired in every build.
  #
  # SUM is the right aggregate, established from the data rather than assumed. The duplicates
  # were one reporting bucket's folded members: `.aggregate_to_polities()` then emitted one row
  # per (bucket, polity_name), and `key_cols` deliberately excludes the name -- see the comment
  # above, which is why that exclusion is correct. FABIO's rest-of-world IS the sum of its
  # members, so summing reproduces the bucket; `first` would keep one member and discard the
  # rest.
  #
  # NEITHER of those two buckets duplicates any more, so the measurement above is history and
  # not a live diagnosis (whep#557):
  #
  #   - 999 stopped because its members are no longer folded into the bucket by default: see
  #     `.unfold_rest_of_world()`, whose `"all"` default gives each member upstream names its
  #     own `polity_area_code`. The members upstream names nowhere DO stay on 999, and they
  #     all share the one aggregate polity `ROW-1850-2025`, so the bucket key still carries a
  #     single territory. Asserted on `.polity_crosswalk()` in test_polity_folds.R -- not on
  #     raw `polity_area_crosswalk`, which carries both answers per member and so shows 44
  #     apparent folds before the choice is made.
  #   - 206 stopped when whep#563 removed `polity_name` from `.aggregate_to_polities()`'s
  #     grouping keys, so a bucket folding several live territories (206 is the only one --
  #     Sudan and South Sudan from 2011, asserted in test_polity_folds.R) now emits one row.
  #
  # `fun.aggregate` STAYS regardless, as a guard rather than as a fix for a known duplicate:
  # `dcast()`'s fallback is global, so any future duplicate anywhere -- a bucket or a re-mapped
  # item code -- would silently turn every cell of the table into a row count instead of
  # erroring. The third case this used to list, one key reported in two units, is no longer
  # left to it: summing across units is not a repaired duplicate but a wrong number, so
  # `.abort_if_units_mixed()` above rejects it before the cast (whep#1024).
  #
  # All-NA cells stay NA rather than collapsing to 0: `sum(na.rm = TRUE)` of nothing is 0, and a
  # zero where there is no observation is a different claim from a missing one. `fill = NA` is
  # respected either way -- verified on a synthetic cast, absent combinations remain NA whether
  # or not a function is supplied.
  src_pivot[, `:=`(
    .val_num = as.double(value),
    .v_ok = as.integer(!is.na(value))
  )]
  src_agg <- src_pivot[,
    .(value = sum(.val_num, na.rm = TRUE), .v_ok = sum(.v_ok)),
    by = c(key_cols, "source")
  ]
  src_agg[.v_ok == 0L, value := NA_real_]
  src_agg[, .v_ok := NULL]
  if (nrow(src_agg) == 0L) {
    wide <- src_agg[, key_cols, with = FALSE]
  } else {
    wide <- data.table::dcast(
      src_agg,
      stats::as.formula(paste(
        paste(key_cols, collapse = " + "),
        "~ source"
      )),
      value.var = "value",
      fill = NA_real_
    )
  }
  for (col in setdiff(primary_sources, names(wide))) {
    wide[, (col) := NA_real_]
  }

  # Mean of non-primary sources (computed separately)
  other_dt <- dt_raw[
    !source %in% primary_sources & !is.na(value),
    .(other_mean = mean(value, na.rm = TRUE)),
    by = key_cols
  ]
  wide[other_dt, other_mean := i.other_mean, on = key_cols]

  # Ensure all keys are present (some may only have non-primary sources)
  other_only <- dt_raw[
    !source %in% primary_sources,
    key_cols,
    with = FALSE
  ]
  other_only <- other_only[!wide, on = key_cols]
  if (nrow(other_only) > 0L) {
    other_only <- unique(other_only)
    other_only[other_dt, other_mean := i.other_mean, on = key_cols]
    wide <- data.table::rbindlist(
      list(wide, other_only),
      use.names = TRUE,
      fill = TRUE
    )
  }

  # --- Harmonize old and new FBS ---
  # Trust FBS_New as the reference. In the overlap period (2010-2013),
  # compute a scaling ratio to align FBS_Old to FBS_New level, then
  # apply it to all FBS_Old years for a smooth transition.
  overlap <- wide[
    year >= 2010L &
      year <= 2013L &
      !is.na(FAOSTAT_FBS_New) &
      !is.na(FAOSTAT_FBS_Old) &
      FAOSTAT_FBS_Old != 0
  ]
  overlap[, .ratio := FAOSTAT_FBS_New / FAOSTAT_FBS_Old]
  overlap_ratio <- overlap[,
    .(
      n_overlap = .N,
      scale_raw = stats::median(.ratio, na.rm = TRUE)
    ),
    by = group_cols
  ][is.finite(scale_raw)]

  # Guard against extreme ratios (unit changes, near-zero overlap values) and
  # against extrapolating a single overlap year to five decades: clamp to a
  # plausible band and require a minimum number of overlap observations.
  overlap_ratio <- .clamp_fbs_scale_ratio(overlap_ratio)

  wide[
    overlap_ratio,
    scale_new_old := i.scale_new_old,
    on = group_cols
  ]

  # Scale FBS_Old to match FBS_New level
  wide[,
    FBS_Old_scaled := data.table::fifelse(
      !is.na(scale_new_old) & !is.na(FAOSTAT_FBS_Old),
      FAOSTAT_FBS_Old * scale_new_old,
      FAOSTAT_FBS_Old
    )
  ]

  # Source selection: Primary > FBS_New > scaled FBS_Old > other. Coerce every
  # source to double first: the pivoted FAOSTAT_prod / FAOSTAT_FBS_New inherit
  # the raw `value` type (integer for some global sources), while FBS_Old_scaled
  # and other_mean are computed doubles, and fcoalesce() aborts on a mixed
  # integer/double set. Production quantities are continuous, so double is the
  # correct common type.
  wide[,
    value := data.table::fcoalesce(
      as.double(FAOSTAT_prod),
      as.double(FAOSTAT_FBS_New),
      as.double(FBS_Old_scaled),
      as.double(other_mean)
    )
  ]
  wide[,
    source := data.table::fcase(
      !is.na(FAOSTAT_prod)                                                ,
      "FAOSTAT_prod"                                                      ,
      !is.na(FAOSTAT_FBS_New)                                             ,
      "FAOSTAT_FBS_New"                                                   ,
      !is.na(FBS_Old_scaled) & !is.na(scale_new_old) & scale_new_old != 1 ,
      "FAOSTAT_FBS_Old_scaled"                                            ,
      !is.na(FAOSTAT_FBS_Old)                                             ,
      "FAOSTAT_FBS_Old"                                                   ,
      default = "mean"
    )
  ]

  # Clamp negative/infinite values for key elements
  clamp_elems <- c(
    "production",
    "import",
    "export",
    "domestic_supply",
    "food",
    "feed",
    "seed",
    "processing",
    "other_uses"
  )
  wide[
    element %in% clamp_elems & (value < 0 | is.infinite(value)),
    value := 0
  ]

  wide <- .rebase_selected_fbs(wide, rebase)
  wide[area_lookup, area := i.area, on = "area_code"]
  wide <- .add_best_source_flag(wide, dt_raw, key_cols, primary_sources)

  wide <- wide |>
    dplyr::select(
      area,
      area_code,
      item_cbs,
      item_cbs_code,
      element,
      year,
      source,
      value,
      fao_flag
    )
}

# The FAOSTAT observation-status flag of the source the value was TAKEN from.
#
# The pick has to follow the value. `.select_best_source()` chooses the value
# by a stated priority (FAOSTAT_prod > FBS_New > scaled FBS_Old > mean of the
# rest), and the sources disagree about provenance: measured on a real
# 2010-2013 `cbs_raw_all`, 289,262 of its 1,010,180 selection keys (28.6%) are
# reported with more than one distinct flag across sources. Keeping whichever
# flag sorted first would therefore attribute one vintage's provenance to
# another vintage's number in a quarter of the table.
#
# Within a single source there is nothing to choose: 0 of 1,906,689
# (key, source) groups carry two distinct flags, because
# `.aggregate_to_polities()` has already folded the polity buckets with
# `.fold_fao_flag()`. The `mean` branch is the one place that really does
# average several sources, so it gets that same fold -- keep the flag when
# every averaged source agrees, `NA` when they do not (whep#581).
.add_best_source_flag <- function(wide, dt_raw, key_cols, primary_sources) {
  wide[, fao_flag := NA_character_]
  if (!"fao_flag" %in% names(dt_raw)) {
    return(wide)
  }
  flags <- dt_raw[!is.na(fao_flag)]
  flags[,
    source_group := data.table::fifelse(
      source %in% primary_sources,
      source,
      "mean"
    )
  ]
  flags <- .fold_flags_by(flags, c(key_cols, "source_group"))
  # A scaled or rebased FBS_Old value is FBS_Old's number times a ratio, so
  # it keeps FBS_Old's flag, and a rebased FBS_New value keeps FBS_New's;
  # every other label is the group name already.
  wide[,
    source_group := data.table::fcase(
      source %in% c("FAOSTAT_FBS_Old_scaled", "FAOSTAT_FBS_Old_rebased") ,
      "FAOSTAT_FBS_Old"                                                  ,
      source == "FAOSTAT_FBS_New_rebased"                                ,
      "FAOSTAT_FBS_New"                                                  ,
      default = source
    )
  ]
  wide[flags, fao_flag := i.fao_flag, on = c(key_cols, "source_group")]
  wide[, source_group := NULL]
  wide
}

# `.fold_fao_flag()`'s rule -- one flag if the group agrees, otherwise none --
# applied per group without calling it once per group. A group that keeps two
# rows after the distinct-flag dedup disagrees, so dropping those leaves
# exactly the agreeing groups, and a key absent from the result joins as NA.
# It is the same answer (asserted against the helper in test_build_cbs.R) and
# 5x cheaper: measured on a real 2010-2013 `cbs_raw_all`, 1.4 s against 6.8 s
# for 1.9M groups, which is most of what carrying the flag costs at all.
.fold_flags_by <- function(flags, by_cols) {
  enc <- .dt_encode_flag(flags$fao_flag)
  if (length(enc$vocab) == 0L) {
    return(flags[0L, c(by_cols, "fao_flag"), with = FALSE])
  }
  work <- data.table::setDT(c(
    as.list(flags)[by_cols],
    list(.f_lo = enc$lo, .f_hi = enc$hi)
  ))
  out <- work[, .(.f_lo = min(.f_lo), .f_hi = max(.f_hi)), by = by_cols]
  out <- out[.f_lo == .f_hi]
  out[, fao_flag := enc$vocab[.f_lo]]
  out[, c(".f_lo", ".f_hi") := NULL]
  out
}

# Bounds for the FBS_Old -> FBS_New scaling ratio. The [lower, upper] band
# mirrors the clamp used for processing scalings; min_overlap avoids
# extrapolating a single overlap year to the whole FBS_Old series.
.fbs_scale_ratio_bounds <- function() {
  list(lower = 0.2, upper = 5, min_overlap = 2L)
}

# Clamp the FBS scaling ratio to a plausible band and drop groups whose
# overlap window is too thin to trust. Groups that fail the overlap threshold
# are dropped so they stay unscaled (source remains FAOSTAT_FBS_Old).
.clamp_fbs_scale_ratio <- function(overlap_ratio) {
  bounds <- .fbs_scale_ratio_bounds()
  overlap_ratio <- overlap_ratio[n_overlap >= bounds$min_overlap]
  overlap_ratio[,
    scale_new_old := pmin(pmax(scale_raw, bounds$lower), bounds$upper)
  ]
  overlap_ratio[, c("n_overlap", "scale_raw") := NULL]
  overlap_ratio[]
}

# One observation per (year, territory, item, element), from the best source
# that reports it.
#
# The territory is the `area_code`, NOT the `area` label. `area` is the
# PERIODIZED polity name, and the frames this collapses speak two vocabularies
# of it: `.select_best_source()` stamps one periodized name per code
# ("Algeria (1919-1962)") while `.prepare_historical_cbs()` names its rows from
# the crosswalk's static `area_name` ("Algeria") -- and for 97 of the 262 codes
# in that lookup the static name is not ANY of the code's polity names, so the
# two can never agree. With the label in the key those are two territories:
# nothing collapses, both rows survive, and downstream they are summed rather
# than reconciled. whep#709.
#
# The label is re-attached from `.cbs_area_labels()` afterwards, which is the
# same deterministic per-code rule `.select_best_source()` uses (whep#580), so
# the frame keeps exactly one label per code on the way out.
.collapse_cbs_observations <- function(df) {
  dt <- data.table::as.data.table(df)
  if (!"source" %in% names(dt)) {
    dt[, source := NA_character_]
  }

  # A row with no label cannot name its code, and `setorderv()` sorts NA first,
  # so an unlabelled row would otherwise win the lookup for a code that has a
  # perfectly good label elsewhere.
  area_lookup <- .cbs_area_labels(dt[!is.na(area)])
  key_cols <- c(
    "year",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  # The flag folds with the mean rather than being dropped: this collapse runs
  # over the WHOLE frame when `historical_data` is supplied, so dropping it
  # here would put every 1961+ row back to NA on that path alone (whep#953).
  # The best-source pick below keeps one row per key, so the surviving flag is
  # the one belonging to the source that survived with it.
  if ("fao_flag" %in% names(dt)) {
    enc <- .dt_encode_flag(dt$fao_flag)
    if (length(enc$vocab) == 0L) {
      dt <- dt[,
        .(value = mean(value, na.rm = TRUE)),
        by = c(key_cols, "source")
      ]
      dt[, fao_flag := NA_character_]
    } else {
      dt[, `:=`(.f_lo = enc$lo, .f_hi = enc$hi)]
      dt <- dt[,
        .(
          value = mean(value, na.rm = TRUE),
          .f_lo = min(.f_lo),
          .f_hi = max(.f_hi)
        ),
        by = c(key_cols, "source")
      ]
      dt[, fao_flag := .dt_decode_flag(.f_lo, .f_hi, enc$vocab)]
      dt[, c(".f_lo", ".f_hi") := NULL]
    }
  } else {
    dt <- dt[,
      .(value = mean(value, na.rm = TRUE)),
      by = c(key_cols, "source")
    ]
  }
  dt <- dt[!is.nan(value)]
  dt[, .source_rank := .cbs_source_rank(source, year)]
  data.table::setorderv(dt, c(key_cols, ".source_rank", "source"))
  out <- dt[dt[, .I[1L], by = key_cols]$V1]
  out[, .source_rank := NULL]
  tibble::as_tibble(.attach_cbs_area_label(out, area_lookup))
}

# Put a code's one display label back on a frame that is keyed on the code.
.attach_cbs_area_label <- function(df, area_lookup) {
  dt <- data.table::as.data.table(df)
  if ("area" %in% names(dt)) {
    dt[, area := NULL]
  }
  dt[area_lookup, on = "area_code", area := i.area]
  data.table::setcolorder(dt, c("year", "area", "area_code"))
  dt[]
}

.cbs_source_rank <- function(source, year) {
  source <- tidyr::replace_na(source, "")
  dplyr::case_when(
    year < 1961L & stringr::str_starts(source, "historical_") ~ 1L,
    source == "FAOSTAT_prod" ~ 2L,
    source %in% c("FAOSTAT_FBS_New", "FAOSTAT_FBS_New_rebased") ~ 3L,
    source %in% c("FAOSTAT_FBS_Old_scaled", "FAOSTAT_FBS_Old_rebased") ~ 4L,
    source == "FAOSTAT_FBS_Old" ~ 5L,
    source == "FAOSTAT_CBS" ~ 6L,
    source == "FAOSTAT_trade" ~ 7L,
    stringr::str_starts(source, "historical_") ~ 8L,
    source == "mean" ~ 9L,
    source == "historical_fill" ~ 10L,
    TRUE ~ 11L
  )
}

# The order `.assemble_cbs_sources()` binds its sources in. It is what decided
# the `area` label of every code before whep#580 -- a bind order plus
# `unique(by =)` keeping the first row -- so naming it is what turns that
# accident into a rule. Sources not listed rank last, which is where the
# pre-1961 `trade_hist` rows already sat.
.cbs_area_label_source_order <- function() {
  c(
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_CBS",
    "FAOSTAT_prod",
    "FAOSTAT_trade"
  )
}

# The `area` label an `area_code` carries through the rest of the build, one per
# code.
#
# This used to keep the FIRST row of `dt_raw` for each code, so the label was
# decided by whatever happened to be sorted first (whep#580). `area` is the
# periodized polity name and a code legitimately changes it at a period
# boundary, so one code offers several labels over a multi-year build: measured
# on a real 1850-2023 `cbs_raw_all`, 75 of 216 codes carry more than one label
# (up to four), and shuffling the input rows flipped the label for 13 of them.
# That is the same failure mode as whep#546 -- one period of a code standing in
# for all of them instead of one member of a bucket standing in for all of them
# -- and it matters because `area` is a join key: whep#382 measured a
# 702,166-row drop when one bucket grew a second `area` vocabulary.
#
# The pick is now a stated total order rather than a row position: the source
# that reports the code earliest in `.cbs_area_label_source_order()`, its
# earliest year, then the label alphabetically. On the real 1850-2023
# `cbs_raw_all` that reproduces all 216 of today's labels exactly, so it removes
# the order dependence WITHOUT moving a published value. That mattered most
# because `area` used to be the key `.polity_code_from_labels()` read the
# pre-1962 frame's polity out of, so which period named a code decided which
# countries found a population and land proxy. **whep#698 removed that read**:
# `.fill_with_proxies()` keys on the reporting bucket now, and no label decides
# an identity here any more. The two alternative rules measured at the time
# still say what the label is worth -- labelling from the code's most recent
# reporting year cost area 248 (Yugoslavia) its entire pre-1961 proxy fill,
# 32,677 keys, and labelling from the 1961 back-cast anchor moved the resolved
# polity of 40 codes -- but the second of those is now moot and the first is a
# question about `area` as a GROUPING key, which is what it still is.
#
# It stays ONE label per code on purpose. Labelling per `(area_code, year)` is
# more faithful still, and whep#709 has taken the historical extension off the
# label -- the year skeleton, the observed-source join, the share fills and the
# proxy fills are all keyed on the code now, so a second label no longer
# multiplies rows there. whep#691 has since taken the destiny-share skeleton off
# it too -- `.interpolate_destiny_shares()` keys on the code and calls
# `.attach_cbs_area_label()` at the end, so this lookup now feeds the label back
# on in three places instead of being read as a key. whep#699 has taken the
# last of them -- the `primary_area` seed join keys on the code now -- so no
# join inside the historical extension reads this label any more; it is a
# display name that `.finalise_historical()` carries out. It stays one label
# per code because that is what a display name is, and because whep#731 is the
# issue that decides whether the CBS should carry the column at all.
.cbs_area_labels <- function(dt_raw) {
  cols <- intersect(c("area_code", "year", "area", "source"), names(dt_raw))
  labels <- unique(dt_raw[, cols, with = FALSE])
  if (nrow(labels) == 0L) {
    return(labels[, .(area_code, area)])
  }
  order_vec <- .cbs_area_label_source_order()
  if (rlang::has_name(labels, "source")) {
    labels[, label_source_rank := match(source, order_vec)]
    labels[
      is.na(label_source_rank),
      label_source_rank := length(order_vec) + 1L
    ]
  } else {
    labels[, label_source_rank := 1L]
  }
  data.table::setorderv(
    labels,
    intersect(
      c("area_code", "label_source_rank", "year", "area"),
      names(labels)
    )
  )
  unique(labels, by = "area_code")[, .(area_code, area)]
}

# Take the provenance columns off before a pivot cycle, so `src_lookup` can
# put them back afterwards. Both have to go, not just `source`: a surviving
# `fao_flag` becomes an id column of `tidyr::pivot_wider()` -- splitting one
# key into a row per flag -- and collides with the re-joined copy on the way
# out, arriving as `fao_flag.x` / `fao_flag.y`.
.drop_cbs_provenance <- function(df) {
  dplyr::select(df, -dplyr::any_of(c("source", "fao_flag")))
}

# The provenance the `.fix_cbs()` steps park here and re-join at their end,
# because the pivot cycles in between cannot carry a non-numeric passenger.
# `fao_flag` travels with `source` rather than beside it, so the row that
# names the source is the row that names its flag -- `unique(by = by_cols)`
# keeps one row per key, and taking the two from different rows would let a
# key claim FBS_New's provenance for an FBS_Old number.
.extract_source_lookup <- function(df) {
  dt <- if (data.table::is.data.table(df)) df else data.table::as.data.table(df)
  by_cols <- c("year", "area_code", "item_cbs_code", "element")
  cols <- c(by_cols, "source", intersect("fao_flag", names(dt)))
  unique(dt[, cols, with = FALSE], by = by_cols)
}

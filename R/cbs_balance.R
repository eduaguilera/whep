# -- Fill destiny gaps ---------------------------------------------------------

.cbs_fill_destinies <- function(cbs_raw4, coverage_log = NULL) {
  destiny_list <- c(
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )

  cli::cli_progress_step("Computing destiny shares")
  balance <- dplyr::filter(cbs_raw4, !element %in% destiny_list) |>
    dplyr::mutate(elem_cat = "balance")

  destiny <- dplyr::filter(cbs_raw4, element %in% destiny_list) |>
    dplyr::mutate(elem_cat = "destiny") |>
    .compute_destiny_shares()

  cli::cli_progress_step("Interpolating destiny shares")
  destiny_filled <- .interpolate_destiny_shares(balance, destiny) |>
    .cbs_world_coverage(balance, coverage_log)

  cli::cli_progress_step("Assembling destiny output")
  .assemble_cbs_destinies(balance, destiny_filled)
}

# Compute each destiny element's share of total destinies per (year, area, item).
# "Other processing residues" items are special-cased: feed = 1, all others = 0.
.compute_destiny_shares <- function(destiny) {
  items <- data.table::as.data.table(whep::items_full)[,
    .(item_cbs, comm_group)
  ]
  items <- unique(items, by = "item_cbs")

  dt <- data.table::as.data.table(destiny)
  dt <- merge(dt, items, by = "item_cbs", all.x = TRUE, sort = FALSE)

  grp <- c("year", "area_code", "item_cbs", "item_cbs_code")
  dt[, sum_dests := sum(value, na.rm = TRUE), by = grp]
  dt[sum_dests == 0, sum_dests := NA_real_]

  dt[,
    dest_share := data.table::fifelse(
      comm_group == "Other processing residues",
      as.numeric(element == "feed"),
      value / sum_dests
    )
  ]

  dt[, c("sum_dests", "comm_group") := NULL]
  dt
}

# Fill dest_share across time using a sparse skeleton:
# interpolate/extrapolate shares at all years with domestic_supply data.
#
# Every key here is the CODE, never the `area` label (whep#691). The two sides
# are two filters of one frame today, so the labels cannot disagree -- but that
# is the caller's invariant, not this function's, and an unmatched key here is a
# dropped row rather than an error. The label is detached and re-attached once
# from the code at the end, the pattern `.select_best_source()` already uses.
.interpolate_destiny_shares <- function(balance, destiny) {
  by_cols <- c(
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element",
    "elem_cat"
  )

  if (!data.table::is.data.table(balance)) {
    data.table::setDT(balance)
  }
  if (!data.table::is.data.table(destiny)) {
    data.table::setDT(destiny)
  }
  dt_bal <- balance
  dt_dest <- destiny

  area_lookup <- .cbs_area_labels(dt_dest[!is.na(area)])

  # Target years: where domestic_supply exists (shares needed here).
  ds_keys <- unique(dt_bal[
    element == "domestic_supply",
    .(year, area_code, item_cbs, item_cbs_code)
  ])

  dest_elem <- unique(dt_dest[,
    .(area_code, item_cbs, item_cbs_code, element, elem_cat)
  ])

  target_rows <- ds_keys[
    dest_elem,
    on = c("area_code", "item_cbs", "item_cbs_code"),
    nomatch = 0,
    allow.cartesian = TRUE
  ]

  # Anchor years: known shares outside the target set.
  anchor_rows <- unique(dt_dest[
    !is.na(dest_share),
    c("year", by_cols),
    with = FALSE
  ])

  anti_keys <- c(
    "year",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  anchor_rows <- anchor_rows[!target_rows, on = anti_keys]

  # Deduplicate destiny: multiple rows per key can exist when
  # different sources contribute to one key.
  join_keys <- c(
    "year",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )

  destiny_dedup <- dt_dest[,
    .(
      dest_share = mean(dest_share, na.rm = TRUE),
      value = sum(value, na.rm = TRUE),
      source = source[1L]
    ),
    by = join_keys
  ]
  destiny_dedup[is.nan(dest_share), dest_share := NA_real_]

  skeleton <- data.table::rbindlist(
    list(
      target_rows[, c("year", by_cols), with = FALSE],
      anchor_rows[, c("year", by_cols), with = FALSE]
    ),
    use.names = TRUE,
    fill = TRUE
  )

  out <- merge(
    skeleton,
    destiny_dedup,
    by = join_keys,
    all.x = TRUE,
    sort = FALSE
  )
  # Unbounded along the year axis on purpose: one observed split anywhere in
  # the series is carried to every year that has none. What the frame does not
  # contain, it cannot carry -- a key with no anchor at all keeps `dest_share`
  # NA and falls back to the world average split in `.assemble_cbs_destinies()`,
  # which is the other half of whep#833. The fallback hands the key a
  # `processing` share it never reported, and `.cbs_second_processed_round()`
  # then MANUFACTURES the oil and cake rows that crush implies. Measured at
  # 2010, that is 30 keys a scoped build has and the full-range build does not
  # (Qatar barley: all feed in the full build, 22% processing in the scoped
  # one, whence beer, brans and DDGS). Their nearest anchors are 7 to 43 years
  # away, so this is not a margin the window can be widened by.
  out <- .fill_linear_dt(
    out,
    dest_share,
    time_col = year,
    .by = by_cols,
    .copy = FALSE
  )
  .attach_cbs_area_label(out, area_lookup)
}

# Apply filled destiny shares to domestic supply and return final CBS rows.
.assemble_cbs_destinies <- function(balance, destiny_filled) {
  if (!data.table::is.data.table(balance)) {
    data.table::setDT(balance)
  }
  if (!data.table::is.data.table(destiny_filled)) {
    data.table::setDT(destiny_filled)
  }
  dt <- data.table::rbindlist(
    list(balance, destiny_filled),
    use.names = TRUE,
    fill = TRUE
  )

  dt <- .add_global_destiny_shares(dt)

  dt[,
    value := data.table::fifelse(
      elem_cat == "destiny",
      data.table::fcoalesce(
        domestic_supply * dest_share,
        domestic_supply * dest_share_global
      ),
      data.table::fcoalesce(value, 0)
    )
  ]
  dt[, value := data.table::fcoalesce(value, 0)]

  dt <- dt[
    value != 0 & area != "",
    .(year, area, area_code, item_cbs, item_cbs_code, element, source, value)
  ]

  dt
}

.add_global_destiny_shares <- function(df) {
  if (!data.table::is.data.table(df)) {
    data.table::setDT(df)
  }
  dt <- df

  global_shares <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "item_cbs", "item_cbs_code", "element", "elem_cat")
  ]
  global_shares[,
    dest_share_global := value / sum(value, na.rm = TRUE),
    by = c("year", "item_cbs", "item_cbs_code", "elem_cat")
  ]
  global_shares[, value := NULL]

  ds <- dt[
    element == "domestic_supply",
    .(year, area_code, item_cbs, item_cbs_code, domestic_supply = value)
  ]

  # Update-join: add columns in-place instead of merge+copy
  dt[
    global_shares,
    dest_share_global := i.dest_share_global,
    on = c("year", "item_cbs", "item_cbs_code", "element", "elem_cat")
  ]
  dt[
    ds,
    domestic_supply := i.domestic_supply,
    on = c("year", "area_code", "item_cbs", "item_cbs_code")
  ]
  dt
}

# -- Final balance -------------------------------------------------------------

.cbs_final_balance <- function(cbs_raw7, years, src_lookup = NULL) {
  items <- whep::items_full

  # Save source provenance before test_cbs pivot cycles
  if (is.null(src_lookup)) {
    src_lookup <- .extract_source_lookup(cbs_raw7)
  }

  items_dd <- data.table::as.data.table(items)[,
    .(item_cbs, default_destiny)
  ]
  items_dd <- unique(items_dd, by = "item_cbs")

  cbs_raw8 <- cbs_raw7 |>
    dplyr::filter(year %in% years) |>
    .drop_cbs_provenance() |>
    .test_cbs()
  cbs_raw8 <- merge(
    cbs_raw8,
    items_dd,
    by = "item_cbs",
    all.x = TRUE,
    sort = FALSE
  )
  cbs_raw8 <- .cbs_fix_final_balance(cbs_raw8)
  cbs_raw8[, default_destiny := NULL]
  cbs_raw8 <- .untest_cbs(cbs_raw8)

  cbs_out <- .test_cbs(cbs_raw8)
  cbs_out <- merge(
    cbs_out,
    items_dd,
    by = "item_cbs",
    all.x = TRUE,
    sort = FALSE
  )
  dp_mask <- cbs_out$check == FALSE &
    cbs_out$destiny_replacement == "default_prone"
  cbs_out <- .fill_default_destiny(cbs_out, dp_mask)
  cbs_out[, default_destiny := NULL]
  cbs_out <- .untest_cbs(cbs_out)

  if (!data.table::is.data.table(cbs_out)) {
    data.table::setDT(cbs_out)
  }
  cbs_out <- cbs_out[value != 0]
  if (!data.table::is.data.table(src_lookup)) {
    data.table::setDT(src_lookup)
  }
  merge(
    cbs_out,
    src_lookup,
    by = c("year", "area_code", "item_cbs_code", "element"),
    all.x = TRUE,
    sort = FALSE
  )
}

# Book the unexplained destiny residual on the item's default destiny.
#
# A `default_prone` row is one whose supply side already agrees with
# `domestic_supply` (`.test_cbs()` sets the flag from
# `.supply_sides_agree()`), so the only thing left out of balance is the
# destiny split.
# Writing the whole `domestic_supply` onto the default column is right when the
# row carries no other destiny -- the case this repair was written for, and
# 6420 of the 7000 rows it fires on in a 2009-2024 build. On the other 580 it
# left the existing split standing and booked domestic supply a second time, so
# `sum(destinies)` came out at up to 2x `domestic_supply` (whep#996: 17.58 Mt
# over 338 rows of a 2014-2019 wide CBS, every one of them a cake or molasses
# item). Assigning the residual instead leaves the all-zero case bit-identical
# and restores `sum(destinies) == domestic_supply` on the rest, keeping the
# split the row already reported rather than discarding it -- which matters
# because the alternative reading, clearing the other destinies, moves 2.1 Mt
# of palm kernel cake from `feed` to human `food` on one row alone.
#
# The residual is floored at 0: on 269 rows of that build the other destinies
# already exceed `domestic_supply` (by 86 kt in total), and a negative food or
# feed is not a use. Those rows stay visible to
# `check_supply_use_balance()` instead.
.fill_default_destiny <- function(cbs_out, dp_mask) {
  destinies <- c(
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )
  targets <- c(
    Feed = "feed",
    Food = "food",
    Other_uses = "other_uses",
    Processing = "processing"
  )

  for (label in names(targets)) {
    target <- targets[[label]]
    rows <- which(dp_mask & cbs_out$default_destiny == label)
    if (length(rows) == 0L) {
      next
    }
    others <- rowSums(as.matrix(
      cbs_out[rows, setdiff(destinies, target), with = FALSE]
    ))
    data.table::set(
      cbs_out,
      i = rows,
      j = target,
      value = pmax(cbs_out[["domestic_supply"]][rows] - others, 0)
    )
  }
  cbs_out
}

# Reconcile the final CBS balance. Clamp domestic supply at 0 first, then
# recompute export from the clamped supply so the export fix cannot read a
# negative supply, and clamp export at 0 so no negative exports survive.
.cbs_fix_final_balance <- function(cbs_dt) {
  cbs_dt[, domestic_supply := pmax(domestic_supply, 0)]
  cbs_dt[,
    export := data.table::fifelse(
      balance < 0,
      pmax(production + import - stock_variation - domestic_supply, 0),
      export
    )
  ]
  cbs_dt[]
}

.format_cbs_output <- function(df) {
  df <- tibble::as_tibble(df)

  # `processing_primary` is a genuine destiny -- `domestic_supply` is built
  # from it upstream (.reestimate_domestic_supply(), .apply_filled_shares(),
  # .fill_historical_destinies()), so dropping it here left the published
  # `sum(uses) == domestic_supply` identity broken for the pp_items whose
  # entire production is destined for processing (palm fruit, hops, seed
  # cotton, coconuts, hemp, kapok fruit, linum). whep#143.
  cbs_elements <- c(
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

  has_flag <- "fao_flag" %in% names(df)
  # `sel_cols` and the grouped sum below keep only the key, so the identity the
  # input carries is lifted out first and written back after the sum, never
  # added to `by_cols` (whep#707). It is a function of `(area_code, year)`,
  # both of which the sum keeps.
  polity_identity <- .park_polity_identity(list(df))

  sel_cols <- c(
    "year",
    "area_code",
    "item_cbs_code",
    "element",
    "value",
    "source"
  )
  if (has_flag) {
    sel_cols <- c(sel_cols, "fao_flag")
  }

  dt <- df |>
    dplyr::filter(element %in% cbs_elements) |>
    dplyr::select(dplyr::all_of(sel_cols)) |>
    .normalise_cbs_values()

  if (!data.table::is.data.table(dt)) {
    data.table::setDT(dt)
  }

  by_cols <- c("year", "area_code", "item_cbs_code", "element")
  # Dedup by key + value only (not source/flag). Fewer sort columns
  # than unique(dt) on all columns. source[1L] in the aggregation
  # below handles differing sources for the same key+value.
  dt <- unique(dt, by = c(by_cols, "value"))
  dt[, `:=`(
    .val_num = as.double(value),
    .v_ok = as.integer(!is.na(value))
  )]
  if (has_flag) {
    # `first(source)` is an arbitrary pick and always was; the flag must not be,
    # because it is a claim about the summed value rather than a label for one
    # of its parts. Encoding flags lets a single C GForce pass match
    # `.fold_fao_flag()` exactly (whep#581).
    enc <- .dt_encode_flag(dt$fao_flag)
    if (length(enc$vocab) == 0L) {
      dt <- dt[,
        .(
          value = sum(.val_num, na.rm = TRUE),
          .v_ok = sum(.v_ok),
          source = data.table::first(source)
        ),
        by = by_cols
      ]
      dt[, fao_flag := NA_character_]
    } else {
      dt[, `:=`(.f_lo = enc$lo, .f_hi = enc$hi)]
      dt <- dt[,
        .(
          value = sum(.val_num, na.rm = TRUE),
          .v_ok = sum(.v_ok),
          source = data.table::first(source),
          .f_lo = min(.f_lo),
          .f_hi = max(.f_hi)
        ),
        by = by_cols
      ]
      dt[, fao_flag := .dt_decode_flag(.f_lo, .f_hi, enc$vocab)]
      dt[, c(".f_lo", ".f_hi") := NULL]
    }
  } else {
    dt <- dt[,
      .(
        value = sum(.val_num, na.rm = TRUE),
        .v_ok = sum(.v_ok),
        source = data.table::first(source)
      ),
      by = by_cols
    ]
    dt[, fao_flag := NA_character_]
  }
  dt[.v_ok == 0L, value := NA_real_]
  dt[, .v_ok := NULL]
  # Final rounding (coarser than the pre-dedup pass): the CBS balancing
  # cascade amplifies single-ULP input noise up to ~1e-8 relative, so 7 s.f.
  # (half the rounding unit, ~5e-7, is ~70x the worst observed noise) is needed
  # to fully absorb it. Done after the grouped sum, so the summed total is the
  # value that gets stabilised. The pre-dedup pass above stays at 9 s.f. so it
  # only removes 1-ULP noise without merging genuinely distinct values in the
  # value-keyed dedup.
  tibble::as_tibble(as.data.frame(dt)) |>
    dplyr::mutate(value = .round_reproducible(.data$value, 7)) |>
    .attach_polity_identity(polity_identity) |>
    .add_reporting_polity_columns()
}

.normalise_cbs_values <- function(df) {
  if (!is.list(df$value)) {
    return(df)
  }

  df |>
    dplyr::mutate(value = purrr::map_dbl(value, .sum_if_any_cbs))
}

.sum_if_any_cbs <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }

  sum(x, na.rm = TRUE)
}

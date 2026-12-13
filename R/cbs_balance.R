# -- Fill destiny gaps ---------------------------------------------------------

.cbs_bal_key <- function(df) {
  if (rlang::has_name(df, "polity_code")) {
    return("polity_code")
  }
  if (rlang::has_name(df, "area_code")) {
    return("area_code")
  }
  if (rlang::has_name(df, "reporting_polity_code")) {
    return("reporting_polity_code")
  }
  "polity_code"
}

.cbs_fill_destinies <- function(cbs_raw4) {
  destiny_list <- c(
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )

  key_col <- .cbs_bal_key(cbs_raw4)
  cli::cli_progress_step("Computing destiny shares")
  # Shallow list wrapper avoids copying cbs_raw4 before splitting, and
  # subsetting allocates fresh independent tables so cbs_raw4 is never mutated.
  dt_in <- data.table::setDT(as.list(cbs_raw4))
  elem_vec <- dt_in[["element"]]
  is_dest <- if (is.character(elem_vec)) {
    data.table::chmatch(elem_vec, destiny_list, nomatch = 0L) > 0L
  } else {
    elem_vec %in% destiny_list
  }

  balance <- dt_in[!is_dest]
  balance[, elem_cat := "balance"]

  destiny <- dt_in[is_dest]
  destiny[, elem_cat := "destiny"]
  rm(dt_in, elem_vec, is_dest)

  destiny <- .compute_destiny_shares(destiny, .copy = FALSE, key_col = key_col)

  cli::cli_progress_step("Interpolating destiny shares")
  destiny_filled <- .interpolate_destiny_shares(
    balance,
    destiny,
    .copy = FALSE,
    key_col = key_col
  )
  rm(destiny)

  cli::cli_progress_step("Assembling destiny output")
  .assemble_cbs_destinies(balance, destiny_filled, key_col = key_col)
}

# Compute each destiny element's share of total destinies per (year, polity,
# item). "Other processing residues" items assign 1 to feed and 0 to all other
# destinies.
.compute_destiny_shares <- function(
  destiny,
  .copy = TRUE,
  key_col = .cbs_bal_key(destiny)
) {
  dt <- if (data.table::is.data.table(destiny)) {
    if (.copy) data.table::copy(destiny) else destiny
  } else {
    data.table::as.data.table(destiny)
  }

  if (nrow(dt) == 0L) {
    dt[, dest_share := numeric(0)]
    return(dt)
  }

  items <- unique(
    data.table::as.data.table(whep::items_full)[, .(item_cbs, comm_group)],
    by = "item_cbs"
  )
  opr_flag <- items$comm_group == "Other processing residues"
  is_opr <- opr_flag[match(dt$item_cbs, items$item_cbs)]

  grp <- c("year", key_col, "item_cbs", "item_cbs_code")
  dt[, sum_dests := sum(value, na.rm = TRUE), by = grp]

  dt[,
    dest_share := data.table::fifelse(
      is_opr,
      as.numeric(element == "feed"),
      data.table::fifelse(sum_dests == 0, NA_real_, value / sum_dests)
    )
  ]

  dt[, sum_dests := NULL]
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
.interpolate_destiny_shares <- function(
  balance,
  destiny,
  .copy = TRUE,
  key_col = .cbs_bal_key(destiny)
) {
  by_cols <- c(
    key_col,
    "item_cbs",
    "item_cbs_code",
    "element",
    "elem_cat"
  )
  join_keys <- c(
    "year",
    key_col,
    "item_cbs",
    "item_cbs_code",
    "element"
  )

  dt_bal <- if (data.table::is.data.table(balance)) {
    balance
  } else {
    data.table::setDT(as.list(balance))
  }
  dt_dest <- if (data.table::is.data.table(destiny)) {
    if (.copy) data.table::copy(destiny) else destiny
  } else {
    data.table::as.data.table(destiny)
  }

  area_lookup <- .cbs_destiny_area_lookup(dt_dest, key_col)
  skel <- .prep_destiny_skeleton(dt_bal, dt_dest, by_cols, join_keys, key_col)

  if (skel$status == "complete") {
    out <- skel$dt
    reused_grp <- skel$grp
  } else {
    target_rows <- if (key_col == "area_code") {
      skel$sub_ds[
        skel$sub_el,
        on = c("area_code", "item_cbs", "item_cbs_code"),
        nomatch = 0L,
        allow.cartesian = TRUE
      ]
    } else {
      skel$sub_ds[
        skel$sub_el,
        on = skel$grp_cols,
        nomatch = 0L,
        allow.cartesian = TRUE
      ]
    }
    out <- .finish_destiny_skeleton(skel, target_rows, by_cols, join_keys)
    reused_grp <- NULL
  }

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
  fill_by <- if (
    nrow(out) > 0L &&
      !anyNA(out$elem_cat) &&
      all(out$elem_cat == out$elem_cat[1L])
  ) {
    setdiff(by_cols, "elem_cat")
  } else {
    by_cols
  }
  out <- .fill_dest_share_linear(out, fill_by, grp = reused_grp)
  .set_cbs_area_label(out, area_lookup, key_col)
}

# Attach the display area label in-place via match() instead of
# `.attach_cbs_area_label()`, which calls `as.data.table()` and deep-copies.
.set_cbs_area_label <- function(dt, area_lookup, key_col) {
  if (is.null(area_lookup)) {
    data.table::setcolorder(dt, c("year", key_col))
    return(dt)
  }
  area_vals <- area_lookup$area[match(dt[[key_col]], area_lookup[[key_col]])]
  data.table::set(dt, j = "area", value = area_vals)
  data.table::setcolorder(dt, c("year", "area", key_col))
  dt
}

# Resolve one display label per territorial key without copying all columns of
# dt_dest; only keys with multiple distinct labels need source/year ranking.
.cbs_destiny_area_lookup <- function(dt_dest, key_col) {
  if (!"area" %in% names(dt_dest)) {
    return(NULL)
  }
  ua <- unique(dt_dest, by = c(key_col, "area"))[
    !is.na(area),
    c(key_col, "area"),
    with = FALSE
  ]
  key_vals <- ua[[key_col]]
  if (nrow(ua) == 0L || anyDuplicated(key_vals) == 0L) {
    return(ua)
  }
  multi <- unique(key_vals[duplicated(key_vals)])
  cols <- intersect(c(key_col, "year", "area", "source"), names(dt_dest))
  keep_multi <- !is.na(dt_dest$area) & dt_dest[[key_col]] %in% multi
  labels <- unique(dt_dest[keep_multi, cols, with = FALSE])
  order_vec <- .cbs_area_label_source_order()
  if ("source" %in% names(labels)) {
    rk <- match(labels$source, order_vec)
    rk[is.na(rk)] <- length(order_vec) + 1L
    labels[, label_source_rank := rk]
  } else {
    labels[, label_source_rank := 1L]
  }
  data.table::setorderv(
    labels,
    intersect(c(key_col, "label_source_rank", "year", "area"), names(labels))
  )
  resolved <- unique(labels, by = key_col)[, c(key_col, "area"), with = FALSE]
  data.table::rbindlist(list(ua[!key_vals %in% multi], resolved))
}

# Sort dt_dest once on (key_col, item_cbs, item_cbs_code, element, year) so
# duplicate detection, distinct element extraction, and linear interpolation
# share one sort and one rleidv() pass. Returns status = "complete" when every
# target key is already present, or the minimal subset needing cartesian join.
.prep_destiny_skeleton <- function(
  dt_bal,
  dt_dest,
  by_cols,
  join_keys,
  key_col = by_cols[[1L]]
) {
  grp_cols <- c(key_col, "item_cbs", "item_cbs_code")
  ds_key_cols <- c("year", grp_cols)
  key_ec <- c(grp_cols, "element")
  keep_cols <- c("year", by_cols, "dest_share", "value", "source")

  if (nrow(dt_dest) == 0L) {
    empty <- dt_dest[, intersect(keep_cols, names(dt_dest)), with = FALSE]
    return(list(status = "complete", dt = empty, grp = NULL))
  }

  # Stable radix sort preserves tie order for data.table::first(source).
  data.table::setorderv(dt_dest, c(key_ec, "year"))
  nn <- nrow(dt_dest)
  grp <- data.table::rleidv(dt_dest, cols = key_ec)

  has_dups <- if (nn <= 1L) {
    FALSE
  } else {
    yr <- dt_dest$year
    same_grp <- grp[-1L] == grp[-nn]
    same_yr <- (yr[-1L] == yr[-nn]) | (is.na(yr[-1L]) & is.na(yr[-nn]))
    any(same_grp & same_yr, na.rm = TRUE)
  }

  one_const_ec <- !anyNA(dt_dest$elem_cat) &&
    all(dt_dest$elem_cat == dt_dest$elem_cat[1L])
  if (one_const_ec) {
    first_pos <- if (nn == 1L) {
      1L
    } else {
      c(1L, which(grp[-1L] != grp[-nn]) + 1L)
    }
    dest_elem <- dt_dest[first_pos, by_cols, with = FALSE]
    one_elem_cat <- TRUE
  } else {
    dest_elem <- unique(dt_dest[, by_cols, with = FALSE])
    one_elem_cat <- anyDuplicated(dest_elem, by = key_ec) == 0L
  }

  ds_keys <- unique(dt_bal[
    element == "domestic_supply",
    ds_key_cols,
    with = FALSE
  ])

  if (!one_elem_cat) {
    return(list(
      status = "full",
      grp_cols = grp_cols,
      sub_ds = ds_keys,
      sub_el = dest_elem,
      dt_dest = dt_dest
    ))
  }

  dest_work <- .dedup_destiny_shares(
    dt_dest,
    dest_elem,
    by_cols,
    join_keys,
    has_dups = has_dups
  )

  in_ds <- rep(FALSE, nrow(dest_work))
  if (nrow(ds_keys) > 0L && nrow(dest_work) > 0L) {
    hit <- dest_work[
      ds_keys,
      on = ds_key_cols,
      which = TRUE,
      nomatch = 0L,
      allow.cartesian = TRUE
    ]
    in_ds[hit] <- TRUE
  }

  ds_cnt <- ds_keys[, .N, by = grp_cols]
  el_cnt <- dest_elem[, .N, by = grp_cols]
  exp_cnt <- merge(ds_cnt, el_cnt, by = grp_cols, sort = FALSE)
  n_exp <- as.numeric(exp_cnt[["N.x"]]) * as.numeric(exp_cnt[["N.y"]])
  n_target_exp <- sum(n_exp)
  n_in_ds <- sum(in_ds)

  keep_mask <- in_ds | !is.na(dest_work$dest_share)
  all_kept <- all(keep_mask)
  kept <- if (all_kept) dest_work else dest_work[keep_mask]

  if (n_in_ds == n_target_exp) {
    reused_grp <- if (!has_dups && all_kept && one_const_ec) grp else NULL
    return(list(status = "complete", dt = kept, grp = reused_grp))
  }

  pres_cnt <- dest_work[in_ds, .N, by = grp_cols]
  exp_cnt <- merge(exp_cnt, pres_cnt, by = grp_cols, all.x = TRUE, sort = FALSE)
  n_pres <- data.table::fcoalesce(as.numeric(exp_cnt[["N"]]), 0)
  incomplete <- exp_cnt[n_pres < n_exp, grp_cols, with = FALSE]

  list(
    status = "partial",
    grp_cols = grp_cols,
    kept = kept,
    sub_ds = ds_keys[incomplete, on = grp_cols, nomatch = 0L],
    sub_el = dest_elem[incomplete, on = grp_cols, nomatch = 0L],
    sub_exist = dest_work[incomplete, on = grp_cols, nomatch = 0L][,
      join_keys,
      with = FALSE
    ]
  )
}

.finish_destiny_skeleton <- function(skel, target_rows, by_cols, join_keys) {
  if (skel$status == "partial") {
    missing_rows <- target_rows[!skel$sub_exist, on = join_keys][,
      c("year", by_cols),
      with = FALSE
    ]
    return(data.table::rbindlist(
      list(skel$kept, missing_rows),
      use.names = TRUE,
      fill = TRUE
    ))
  }

  dt_dest <- skel$dt_dest
  anchor_rows <- unique(dt_dest[
    !is.na(dest_share),
    c("year", by_cols),
    with = FALSE
  ])
  anchor_rows <- anchor_rows[!target_rows, on = join_keys]

  destiny_dedup <- dt_dest[,
    .(
      dest_share = mean(dest_share, na.rm = TRUE),
      value = sum(value, na.rm = TRUE),
      source = data.table::first(source)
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
  merge(skeleton, destiny_dedup, by = join_keys, all.x = TRUE, sort = FALSE)
}

.dedup_destiny_shares <- function(
  dt_dest,
  dest_elem,
  by_cols,
  join_keys,
  has_dups
) {
  keep_cols <- c("year", by_cols, "dest_share", "value", "source")

  if (!has_dups) {
    extra <- setdiff(names(dt_dest), keep_cols)
    if (length(extra) > 0L) {
      data.table::set(dt_dest, j = extra, value = NULL)
    }
    data.table::setcolorder(dt_dest, keep_cols)
    if (!is.double(dt_dest$value) || anyNA(dt_dest$value)) {
      data.table::set(
        dt_dest,
        j = "value",
        value = data.table::fcoalesce(as.double(dt_dest$value), 0)
      )
    }
    if (!is.double(dt_dest$dest_share)) {
      data.table::set(
        dt_dest,
        j = "dest_share",
        value = as.double(dt_dest$dest_share)
      )
    }
    if (any(is.nan(dt_dest$dest_share))) {
      dt_dest[is.nan(dest_share), dest_share := NA_real_]
    }
    return(dt_dest)
  }

  dedup <- dt_dest[,
    .(
      dest_share = mean(dest_share, na.rm = TRUE),
      value = sum(value, na.rm = TRUE),
      source = data.table::first(source)
    ),
    by = join_keys
  ]
  dedup[is.nan(dest_share), dest_share := NA_real_]

  elem_cats <- unique(dest_elem$elem_cat)
  if (length(elem_cats) == 1L) {
    dedup[, elem_cat := elem_cats[1L]]
  } else {
    key_ec <- setdiff(join_keys, "year")
    dedup <- merge(dedup, dest_elem, by = key_ec, all.x = TRUE, sort = FALSE)
  }
  data.table::setcolorder(dedup, keep_cols)
  dedup
}

# Vectorized linear interpolation + LOCF/NOCB on dest_share in-place.
# Uses anchor row indices (2 integer nafills) instead of 6 double nafills and
# computes interpolation arithmetic only on NA rows, skipping unused source tags.
.fill_dest_share_linear <- function(dt, by_cols, grp = NULL) {
  if (nrow(dt) == 0L || !anyNA(dt$dest_share)) {
    return(dt)
  }

  if (is.null(grp)) {
    data.table::setorderv(dt, c(by_cols, "year"))
    grp <- data.table::rleidv(dt, cols = by_cols)
  }

  val <- dt$dest_share
  is_na <- is.na(val)
  na_pos <- which(is_na)
  nn <- length(val)

  valid_idx <- data.table::fifelse(is_na, NA_integer_, seq_len(nn))
  locf_idx <- data.table::nafill(valid_idx, "locf")
  nocb_idx <- data.table::nafill(valid_idx, "nocb")

  g_na <- grp[na_pos]
  li <- locf_idx[na_pos]
  ni <- nocb_idx[na_pos]
  l_ok <- !is.na(li) & grp[li] == g_na
  n_ok <- !is.na(ni) & grp[ni] == g_na

  both <- which(l_ok & n_ok)
  if (length(both) > 0L) {
    tm <- as.numeric(dt$year)
    p <- na_pos[both]
    l <- li[both]
    r <- ni[both]
    tl <- tm[l]
    denom <- tm[r] - tl
    frac <- data.table::fifelse(
      !is.na(denom) & denom != 0,
      (tm[p] - tl) / denom,
      NA_real_
    )
    interp <- val[l] + (val[r] - val[l]) * frac
    ok <- !is.na(interp)
    if (any(ok)) {
      val[p[ok]] <- interp[ok]
    }
  }

  bwd <- which(!l_ok & n_ok)
  if (length(bwd) > 0L) {
    val[na_pos[bwd]] <- val[ni[bwd]]
  }

  fwd <- which(l_ok & !n_ok)
  if (length(fwd) > 0L) {
    val[na_pos[fwd]] <- val[li[fwd]]
  }

  data.table::set(dt, j = "dest_share", value = val)
  dt
}

# Apply filled destiny shares to domestic supply and return final CBS rows.
.assemble_cbs_destinies <- function(
  balance,
  destiny_filled,
  key_col = .cbs_bal_key(balance)
) {
  if (!data.table::is.data.table(balance)) {
    data.table::setDT(balance)
  }
  if (!data.table::is.data.table(destiny_filled)) {
    data.table::setDT(destiny_filled)
  }

  bal_pure <- nrow(balance) == 0L ||
    all(!is.na(balance$elem_cat) & balance$elem_cat != "destiny")
  dest_pure <- nrow(destiny_filled) == 0L ||
    all(!is.na(destiny_filled$elem_cat) & destiny_filled$elem_cat == "destiny")

  if (!bal_pure || !dest_pure) {
    return(.assemble_cbs_destinies_mixed(
      balance,
      destiny_filled,
      key_col = key_col
    ))
  }

  has_area <- "area" %in% names(balance) && "area" %in% names(destiny_filled)
  out_cols <- c(
    "year",
    if (has_area) "area",
    key_col,
    "item_cbs",
    "item_cbs_code",
    "element",
    "source",
    "value"
  )
  ds_cols <- c("year", key_col, "item_cbs", "item_cbs_code")

  ds <- balance[
    element == "domestic_supply",
    c(ds_cols, "value"),
    with = FALSE
  ]
  data.table::setnames(ds, "value", "domestic_supply")

  bal_keep <- !is.na(balance$value) & balance$value != 0
  if (has_area) {
    bal_keep <- bal_keep & !is.na(balance$area) & balance$area != ""
  }
  bal_out <- balance[bal_keep, out_cols, with = FALSE]
  if (!is.double(bal_out$value)) {
    bal_out[, value := as.double(value)]
  }

  na_share <- which(is.na(destiny_filled$dest_share))
  if (length(na_share) > 0L) {
    global_shares <- .compute_global_dest_shares(destiny_filled)
    if (nrow(global_shares) > 0L) {
      na_dt <- destiny_filled[
        na_share,
        .(year, item_cbs, item_cbs_code, element)
      ]
      na_dt[
        global_shares,
        dest_share_global := i.dest_share_global,
        on = c("year", "item_cbs", "item_cbs_code", "element")
      ]
      data.table::set(
        destiny_filled,
        i = na_share,
        j = "dest_share",
        value = na_dt$dest_share_global
      )
    }
  }

  dest_ok <- !is.na(destiny_filled$dest_share) & destiny_filled$dest_share != 0
  if (has_area) {
    dest_ok <- dest_ok &
      !is.na(destiny_filled$area) &
      destiny_filled$area != ""
  }
  keep_dest <- which(dest_ok)

  if (length(keep_dest) > 0L && nrow(ds) > 0L) {
    dest_cols <- c(
      "year",
      if (has_area) "area",
      key_col,
      "item_cbs",
      "item_cbs_code",
      "element",
      "source",
      "dest_share"
    )
    dest_out <- destiny_filled[keep_dest, dest_cols, with = FALSE]
    dest_out[
      ds,
      domestic_supply := i.domestic_supply,
      on = ds_cols
    ]
    dest_out[, value := domestic_supply * dest_share]
    dest_out <- dest_out[
      !is.na(value) & value != 0,
      out_cols,
      with = FALSE
    ]
  } else {
    dest_out <- bal_out[0L]
  }

  data.table::rbindlist(list(bal_out, dest_out), use.names = TRUE)
}

.compute_global_dest_shares <- function(dt_dest) {
  nz <- dt_dest[
    !is.na(value) & value != 0,
    .(year, item_cbs, item_cbs_code, element, value)
  ]
  if (nrow(nz) == 0L) {
    return(data.table::data.table(
      year = dt_dest$year[0L],
      item_cbs = character(0),
      item_cbs_code = dt_dest$item_cbs_code[0L],
      element = character(0),
      dest_share_global = numeric(0)
    ))
  }
  gs <- nz[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "item_cbs", "item_cbs_code", "element")
  ]
  gs[,
    dest_share_global := value / sum(value, na.rm = TRUE),
    by = c("year", "item_cbs", "item_cbs_code")
  ]
  gs[, value := NULL]
  gs
}

.assemble_cbs_destinies_mixed <- function(
  balance,
  destiny_filled,
  key_col = .cbs_bal_key(balance)
) {
  has_area <- "area" %in% names(balance) && "area" %in% names(destiny_filled)
  dt <- data.table::rbindlist(
    list(balance, destiny_filled),
    use.names = TRUE,
    fill = TRUE
  )
  dt <- .add_global_destiny_shares(dt, key_col = key_col)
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
  out_cols <- c(
    "year",
    if (has_area) "area",
    key_col,
    "item_cbs",
    "item_cbs_code",
    "element",
    "source",
    "value"
  )
  keep <- dt$value != 0
  if (has_area) {
    keep <- keep & !is.na(dt$area) & dt$area != ""
  }
  dt[keep, out_cols, with = FALSE]
}

.add_global_destiny_shares <- function(df, key_col = .cbs_bal_key(df)) {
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

  ds_cols <- c("year", key_col, "item_cbs", "item_cbs_code")
  ds <- dt[
    element == "domestic_supply",
    c(ds_cols, "value"),
    with = FALSE
  ]
  data.table::setnames(ds, "value", "domestic_supply")

  dt[
    global_shares,
    dest_share_global := i.dest_share_global,
    on = c("year", "item_cbs", "item_cbs_code", "element", "elem_cat")
  ]
  dt[
    ds,
    domestic_supply := i.domestic_supply,
    on = ds_cols
  ]
  dt
}

# -- Final balance -------------------------------------------------------------

.cbs_final_balance <- function(cbs_raw7, years, src_lookup = NULL) {
  items <- whep::items_full
  key_col <- .cbs_bal_key(cbs_raw7)
  merge_cols <- c("year", key_col, "item_cbs_code", "element")

  # Save source provenance before test_cbs pivot cycles
  if (is.null(src_lookup)) {
    dt_src <- if (data.table::is.data.table(cbs_raw7)) {
      cbs_raw7
    } else {
      data.table::as.data.table(cbs_raw7)
    }
    src_cols <- c(merge_cols, "source", intersect("fao_flag", names(dt_src)))
    src_lookup <- unique(dt_src[, src_cols, with = FALSE], by = merge_cols)
  } else if (
    key_col == "polity_code" && !rlang::has_name(src_lookup, "polity_code")
  ) {
    src_lookup <- .ensure_polity_key(src_lookup)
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
    by = merge_cols,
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
  key_col <- .cbs_bal_key(df)
  if (key_col == "reporting_polity_code") {
    df <- .ensure_polity_key(df)
    key_col <- "polity_code"
  }
  # `sel_cols` and the grouped sum below keep only the key, so the identity the
  # legacy input carries is lifted out first and written back after the sum,
  # never added to `by_cols` (whep#707).
  polity_identity <- .park_polity_identity(list(df))

  sel_cols <- c(
    "year",
    key_col,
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

  by_cols <- c("year", key_col, "item_cbs_code", "element")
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

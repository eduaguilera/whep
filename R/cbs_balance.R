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

  items_ref <- whep::items_full
  opr_rows <- !is.na(items_ref$comm_group) &
    items_ref$comm_group == "Other processing residues"
  is_opr <- if (rlang::has_name(dt, "item_cbs_code")) {
    opr_codes <- unique(as.integer(
      items_ref$item_cbs_code[opr_rows & !is.na(items_ref$item_cbs_code)]
    ))
    !is.na(dt$item_cbs_code) & as.integer(dt$item_cbs_code) %in% opr_codes
  } else {
    opr_names <- unique(
      items_ref$item_cbs[opr_rows & !is.na(items_ref$item_cbs)]
    )
    !is.na(dt$item_cbs) & dt$item_cbs %in% opr_names
  }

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

.cbs_method_balance_choices <- function() {
  c("legacy", "stone_byron_discrepancy", "stone_byron_exact")
}

.cbs_final_balance <- function(
  cbs_raw7,
  years,
  src_lookup = NULL,
  method_balance = .cbs_method_balance_choices(),
  defer_balance = FALSE,
  unc_lookup = NULL
) {
  method_balance <- rlang::arg_match(
    method_balance,
    .cbs_method_balance_choices()
  )
  key_col <- .cbs_bal_key(cbs_raw7)
  merge_cols <- c("year", key_col, "item_cbs_code", "element")
  dt_in <- data.table::setDT(as.list(cbs_raw7))
  yr_keep <- dt_in[["year"]] %in% years
  all_years <- all(yr_keep)

  # Save source provenance before test_cbs pivot cycle
  dedup_src <- is.null(src_lookup)
  if (dedup_src) {
    src_cols <- c(merge_cols, "source", intersect("fao_flag", names(dt_in)))
    src_lookup <- if (all_years) {
      data.table::setDT(as.list(dt_in)[src_cols])
    } else {
      dt_in[yr_keep, src_cols, with = FALSE]
    }
  } else {
    if (
      key_col == "polity_code" && !rlang::has_name(src_lookup, "polity_code")
    ) {
      src_lookup <- .ensure_polity_key(src_lookup)
    }
    if (!data.table::is.data.table(src_lookup)) {
      src_lookup <- data.table::setDT(as.list(src_lookup))
    }
  }

  keep_in <- setdiff(names(dt_in), c("source", "fao_flag"))
  cbs_in <- if (all_years) {
    data.table::setDT(as.list(dt_in)[keep_in])
  } else {
    dt_in[yr_keep, keep_in, with = FALSE]
  }

  if (identical(method_balance, "legacy")) {
    cbs_wide <- .test_cbs(cbs_in)
    cbs_wide <- .cbs_fix_final_balance(cbs_wide)
    cbs_wide <- .test_cbs_score(cbs_wide, update_multi_type = FALSE)
    cbs_wide <- .cbs_apply_default_destiny(cbs_wide)

    return(.cbs_final_melt_src(
      cbs_wide,
      src_lookup,
      merge_cols,
      key_col,
      dedup_src = dedup_src
    ))
  }

  # Under Stone-Byron balancing, skip legacy export-clobbering and default-
  # destiny overwriting so raw/calibrated provenance survives into the GLS
  # solver. When build_commodity_balances() defers balancing until after
  # .cbs_restore_accounts(), return the un-clobbered long table directly.
  out <- .cbs_final_passthrough(
    cbs_in = cbs_in,
    src_lookup = src_lookup,
    merge_cols = merge_cols,
    key_col = key_col,
    dedup_src = dedup_src
  )
  if (isTRUE(defer_balance)) {
    return(out)
  }
  .cbs_reconcile_stone_byron(
    out,
    method_balance = method_balance,
    unc_lookup = unc_lookup
  )
}

.cbs_final_passthrough <- function(
  cbs_in,
  src_lookup,
  merge_cols,
  key_col,
  dedup_src = FALSE
) {
  cbs_wide <- .test_cbs(cbs_in)
  .cbs_final_melt_src(
    cbs_wide,
    src_lookup,
    merge_cols,
    key_col,
    dedup_src = dedup_src
  )
}

.cbs_sb_key_col <- function(df) {
  if (
    rlang::has_name(df, "polity_code") &&
      !anyNA(df[["polity_code"]]) &&
      !rlang::has_name(df, "reporting_polity_code")
  ) {
    return("polity_code")
  }
  if (
    rlang::has_name(df, "reporting_polity_code") &&
      !anyNA(df[["reporting_polity_code"]])
  ) {
    return("reporting_polity_code")
  }
  if (rlang::has_name(df, "polity_code") && !anyNA(df[["polity_code"]])) {
    return("polity_code")
  }
  if (rlang::has_name(df, "area_code")) {
    return("area_code")
  }
  .cbs_bal_key(df)
}

.cbs_sb_elem_sd <- function(elem_dt, keys, unc_lookup = NULL) {
  n <- nrow(elem_dt)
  if (n == 0L) {
    return(numeric(0))
  }
  val <- as.double(elem_dt[["value"]])
  elem_chr <- as.character(elem_dt[["element"]])
  defaults <- .rb_default_cbs_sd_rel()
  elem_def <- unname(defaults[elem_chr])
  elem_def[is.na(elem_def)] <- 0.25

  src_chr <- if ("source" %in% names(elem_dt)) {
    as.character(elem_dt[["source"]])
  } else {
    rep(NA_character_, n)
  }
  is_derived <- is.na(src_chr) |
    src_chr %in%
      c(
        "Processed",
        "Processed_round2",
        "trade_balance_residual",
        "trade_default_zero",
        "WHEP_default_destiny",
        "mean"
      ) |
    startsWith(src_chr, "historical_fill")
  src_sd <- data.table::fifelse(is_derived, pmax(elem_def, 0.25), elem_def)

  flg_sd <- rep(NA_real_, n)
  if ("fao_flag" %in% names(elem_dt)) {
    rel <- default_flag_reliability()
    flg_chr <- as.character(elem_dt[["fao_flag"]])
    matched <- as.numeric(rel[["obs_sd_log"]][match(
      flg_chr,
      as.character(rel[["flag"]])
    )])
    ok_flg <- is.finite(matched) & matched > 0
    flg_sd[ok_flg] <- matched[ok_flg]
  }
  rel_sd <- data.table::fcoalesce(flg_sd, src_sd)

  if (
    !is.null(unc_lookup) &&
      nrow(unc_lookup) > 0L &&
      "value_sd_log" %in% names(unc_lookup)
  ) {
    key_col <- keys[[2L]]
    ul <- data.table::as.data.table(unc_lookup)
    ul_geo <- if (key_col %in% names(ul)) {
      key_col
    } else if (
      key_col == "reporting_polity_code" && "polity_code" %in% names(ul)
    ) {
      "polity_code"
    } else if (
      key_col == "polity_code" && "reporting_polity_code" %in% names(ul)
    ) {
      "reporting_polity_code"
    } else {
      NULL
    }
    if (!is.null(ul_geo) && key_col %in% names(elem_dt)) {
      join_k_ul <- c("year", ul_geo, "item_cbs_code", "element")
      join_k_el <- c("year", key_col, "item_cbs_code", "element")
      if (all(join_k_ul %in% names(ul)) && all(join_k_el %in% names(elem_dt))) {
        ul_sub <- unique(
          ul[
            is.finite(as.double(ul[["value_sd_log"]])) &
              as.double(ul[["value_sd_log"]]) > 0,
            c(join_k_ul, "value_sd_log"),
            with = FALSE
          ],
          by = join_k_ul
        )
        if (nrow(ul_sub) > 0L) {
          if (!identical(ul_geo, key_col)) {
            data.table::setnames(ul_sub, ul_geo, key_col)
          }
          hit <- ul_sub[
            elem_dt[, join_k_el, with = FALSE],
            on = join_k_el,
            which = TRUE
          ]
          ok_u <- !is.na(hit)
          if (any(ok_u)) {
            rel_sd[ok_u] <- as.double(ul_sub[["value_sd_log"]][hit[ok_u]])
          }
        }
      }
    }
  }

  sd_val <- pmax(abs(val) * rel_sd, 1e-3)
  sd_val[is.na(val)] <- NA_real_
  sd_val
}

.cbs_seed_default_destiny <- function(wide_list, template, n_keys) {
  dom_cols <- intersect(
    c(
      "food",
      "feed",
      "seed",
      "processing",
      "processing_primary",
      "other_uses",
      "losses",
      "tourist_consumption"
    ),
    names(wide_list)
  )
  has_dom <- rep(FALSE, n_keys)
  for (col in dom_cols) {
    v <- wide_list[[col]]
    has_dom <- has_dom | (!is.na(v) & v > 0)
  }
  prod_v <- if ("production" %in% names(wide_list)) {
    data.table::fcoalesce(wide_list[["production"]], 0)
  } else {
    double(n_keys)
  }
  imp_v <- if ("import" %in% names(wide_list)) {
    data.table::fcoalesce(wide_list[["import"]], 0)
  } else {
    double(n_keys)
  }
  exp_v <- if ("export" %in% names(wide_list)) {
    data.table::fcoalesce(wide_list[["export"]], 0)
  } else {
    double(n_keys)
  }
  sv_v <- if ("stock_variation" %in% names(wide_list)) {
    data.table::fcoalesce(wide_list[["stock_variation"]], 0)
  } else {
    double(n_keys)
  }
  res_v <- if ("residuals" %in% names(wide_list)) {
    data.table::fcoalesce(wide_list[["residuals"]], 0)
  } else {
    double(n_keys)
  }
  net_sup <- prod_v + imp_v - exp_v - sv_v - res_v
  need_seed <- which(!has_dom & net_sup > 0)
  if (length(need_seed) == 0L) {
    return(list(
      wide_list = wide_list,
      seeded_gid = integer(0),
      seeded_elem = character(0)
    ))
  }

  items_dd <- unique(
    data.table::as.data.table(whep::items_full)[, .(
      item_cbs_code,
      default_destiny
    )],
    by = "item_cbs_code"
  )
  dd <- items_dd[["default_destiny"]][match(
    as.integer(template[["item_cbs_code"]][need_seed]),
    as.integer(items_dd[["item_cbs_code"]])
  )]
  targets <- c(
    Feed = "feed",
    Food = "food",
    Other_uses = "other_uses",
    Processing = "processing"
  )
  target_el <- unname(targets[dd])
  valid <- !is.na(target_el)
  if (!any(valid)) {
    return(list(
      wide_list = wide_list,
      seeded_gid = integer(0),
      seeded_elem = character(0)
    ))
  }

  seeded_gid <- need_seed[valid]
  seeded_elem <- target_el[valid]
  keep_seed <- logical(length(seeded_gid))
  for (el in unique(seeded_elem)) {
    sel <- which(seeded_elem == el)
    gids <- seeded_gid[sel]
    keep_seed[sel] <- if (!el %in% names(wide_list)) {
      TRUE
    } else {
      is.na(wide_list[[el]][gids])
    }
  }
  seeded_gid <- seeded_gid[keep_seed]
  seeded_elem <- seeded_elem[keep_seed]
  if (length(seeded_gid) == 0L) {
    return(list(
      wide_list = wide_list,
      seeded_gid = integer(0),
      seeded_elem = character(0)
    ))
  }
  for (el in unique(seeded_elem)) {
    sel <- seeded_elem == el
    gids <- seeded_gid[sel]
    if (!el %in% names(wide_list)) {
      wide_list[[el]] <- rep(NA_real_, n_keys)
      wide_list[[paste0(el, "_sd")]] <- rep(NA_real_, n_keys)
    }
    vals <- net_sup[gids]
    wide_list[[el]][gids] <- vals
    wide_list[[paste0(el, "_sd")]][gids] <- pmax(vals * 0.25, 1e-3)
  }

  list(
    wide_list = wide_list,
    seeded_gid = seeded_gid,
    seeded_elem = seeded_elem
  )
}

.cbs_sb_pivot_inputs <- function(dt_all, keys, unc_lookup = NULL) {
  reconcile_elems <- c(
    "production",
    "import",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses",
    "losses",
    "tourist_consumption",
    "stock_variation"
  )
  tmpl_cols <- setdiff(
    names(dt_all),
    c("element", "value", "source", "fao_flag", "method_balance")
  )
  template <- unique(dt_all[, tmpl_cols, with = FALSE], by = keys)
  n_keys <- nrow(template)
  key_tbl <- template[, keys, with = FALSE]

  has_flag <- "fao_flag" %in% names(dt_all)
  has_src <- "source" %in% names(dt_all)
  elem_cols <- c(
    keys,
    "element",
    "value",
    if (has_src) "source",
    if (has_flag) "fao_flag"
  )
  elem_dt <- dt_all[
    dt_all[["element"]] %in% reconcile_elems,
    elem_cols,
    with = FALSE
  ]

  by_el <- c(keys, "element")
  if (nrow(elem_dt) > 0L && anyDuplicated(elem_dt, by = by_el) > 0L) {
    val_num <- as.double(elem_dt[["value"]])
    v_ok <- as.integer(!is.na(val_num))
    data.table::set(elem_dt, j = ".val_num", value = val_num)
    data.table::set(elem_dt, j = ".v_ok", value = v_ok)
    if (has_src && has_flag) {
      elem_dt <- elem_dt[,
        .(
          value = sum(.val_num, na.rm = TRUE),
          .v_ok = sum(.v_ok),
          source = data.table::first(source),
          fao_flag = .fold_fao_flag(fao_flag)
        ),
        by = by_el
      ]
    } else if (has_src) {
      elem_dt <- elem_dt[,
        .(
          value = sum(.val_num, na.rm = TRUE),
          .v_ok = sum(.v_ok),
          source = data.table::first(source)
        ),
        by = by_el
      ]
    } else {
      elem_dt <- elem_dt[,
        .(value = sum(.val_num, na.rm = TRUE), .v_ok = sum(.v_ok)),
        by = by_el
      ]
    }
    elem_dt[elem_dt[[".v_ok"]] == 0L, value := NA_real_]
    data.table::set(elem_dt, j = ".v_ok", value = NULL)
  }

  sd_val <- .cbs_sb_elem_sd(elem_dt, keys, unc_lookup = unc_lookup)
  elem_gid <- if (nrow(elem_dt) > 0L) {
    key_tbl[elem_dt[, keys, with = FALSE], on = keys, which = TRUE]
  } else {
    integer(0)
  }

  present_elems <- intersect(reconcile_elems, unique(elem_dt[["element"]]))
  wide_list <- list()
  for (el in present_elems) {
    pos <- which(elem_dt[["element"]] == el)
    v_col <- rep(NA_real_, n_keys)
    s_col <- rep(NA_real_, n_keys)
    v_col[elem_gid[pos]] <- as.double(elem_dt[["value"]][pos])
    s_col[elem_gid[pos]] <- sd_val[pos]
    wide_list[[el]] <- v_col
    wide_list[[paste0(el, "_sd")]] <- s_col
  }

  res_dt <- dt_all[dt_all[["element"]] == "residuals", elem_cols, with = FALSE]
  if (nrow(res_dt) > 0L) {
    res_gid <- key_tbl[res_dt[, keys, with = FALSE], on = keys, which = TRUE]
    res_vec <- double(n_keys)
    res_vals <- as.double(res_dt[["value"]])
    ok_r <- !is.na(res_gid) & !is.na(res_vals)
    if (any(ok_r)) {
      res_vec[res_gid[ok_r]] <- res_vals[ok_r]
    }
    wide_list[["residuals"]] <- res_vec
  }

  seeded <- .cbs_seed_default_destiny(wide_list, template, n_keys)
  wide_list <- seeded$wide_list
  present_elems <- intersect(reconcile_elems, names(wide_list))

  # Ensure reconcile_cbs_balances() always sees >= 1 supply and >= 1 use col.
  if (!any(c("production", "import") %in% present_elems)) {
    wide_list[["production"]] <- rep(NA_real_, n_keys)
    wide_list[["production_sd"]] <- rep(NA_real_, n_keys)
  }
  use_check <- setdiff(reconcile_elems, c("production", "import"))
  if (!any(use_check %in% present_elems)) {
    wide_list[["food"]] <- rep(NA_real_, n_keys)
    wide_list[["food_sd"]] <- rep(NA_real_, n_keys)
  }

  list(
    template = template,
    elem_dt = elem_dt,
    elem_gid = elem_gid,
    res_dt = res_dt,
    present_elems = present_elems,
    wide_tbl = tibble::new_tibble(wide_list, nrow = n_keys),
    seeded_gid = seeded$seeded_gid,
    seeded_elem = seeded$seeded_elem,
    has_src = has_src,
    has_flag = has_flag
  )
}

.cbs_sb_rebuild_long <- function(
  piv,
  rec,
  keys,
  method_balance,
  emit_disc_all = FALSE
) {
  template <- piv$template
  n_keys <- nrow(template)
  elem_dt <- data.table::copy(piv$elem_dt)
  elem_gid <- piv$elem_gid
  has_src <- piv$has_src
  has_flag <- piv$has_flag

  if (nrow(elem_dt) > 0L) {
    new_vals <- as.double(elem_dt[["value"]])
    for (el in piv$present_elems) {
      pos <- which(elem_dt[["element"]] == el)
      if (length(pos) > 0L) {
        new_vals[pos] <- rec[[el]][elem_gid[pos]]
      }
    }
    data.table::set(elem_dt, j = "value", value = new_vals)
  }

  parts <- list(elem_dt)

  if (length(piv$seeded_gid) > 0L) {
    s_vals <- double(length(piv$seeded_gid))
    for (el in unique(piv$seeded_elem)) {
      sel <- piv$seeded_elem == el
      s_vals[sel] <- rec[[el]][piv$seeded_gid[sel]]
    }
    seed_dt <- template[piv$seeded_gid, keys, with = FALSE]
    data.table::set(seed_dt, j = "element", value = piv$seeded_elem)
    data.table::set(seed_dt, j = "value", value = s_vals)
    if (has_src) {
      data.table::set(
        seed_dt,
        j = "source",
        value = rep("WHEP_default_destiny", nrow(seed_dt))
      )
    }
    if (has_flag) {
      data.table::set(
        seed_dt,
        j = "fao_flag",
        value = rep(NA_character_, nrow(seed_dt))
      )
    }
    parts <- c(parts, list(seed_dt))
  }

  if (nrow(piv$res_dt) > 0L) {
    parts <- c(parts, list(piv$res_dt))
  }

  dom_cols <- intersect(
    c(
      "food",
      "feed",
      "seed",
      "processing",
      "processing_primary",
      "other_uses",
      "losses",
      "tourist_consumption"
    ),
    names(rec)
  )
  dom_sup <- double(n_keys)
  for (col in dom_cols) {
    v <- rec[[col]]
    ok <- !is.na(v)
    if (any(ok)) {
      dom_sup[ok] <- dom_sup[ok] + v[ok]
    }
  }
  ds_dt <- template[, keys, with = FALSE]
  data.table::set(ds_dt, j = "element", value = rep("domestic_supply", n_keys))
  data.table::set(ds_dt, j = "value", value = dom_sup)
  if (has_src) {
    data.table::set(
      ds_dt,
      j = "source",
      value = rep("WHEP_stone_byron", n_keys)
    )
  }
  if (has_flag) {
    data.table::set(
      ds_dt,
      j = "fao_flag",
      value = rep(NA_character_, n_keys)
    )
  }
  parts <- c(parts, list(ds_dt))

  disc_vec <- data.table::fcoalesce(as.double(rec[["balance_discrepancy"]]), 0)
  emit_disc <- emit_disc_all ||
    identical(method_balance, "stone_byron_discrepancy") ||
    any(disc_vec != 0)
  if (emit_disc) {
    disc_dt <- template[, keys, with = FALSE]
    data.table::set(
      disc_dt,
      j = "element",
      value = rep("balance_discrepancy", n_keys)
    )
    data.table::set(disc_dt, j = "value", value = disc_vec)
    if (has_src) {
      data.table::set(
        disc_dt,
        j = "source",
        value = rep("WHEP_stone_byron", n_keys)
      )
    }
    if (has_flag) {
      data.table::set(
        disc_dt,
        j = "fao_flag",
        value = rep(NA_character_, n_keys)
      )
    }
    parts <- c(parts, list(disc_dt))
  }

  combined <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  extra_tmpl <- setdiff(names(template), keys)
  if (length(extra_tmpl) > 0L) {
    key_tbl <- template[, keys, with = FALSE]
    hit <- key_tbl[combined[, keys, with = FALSE], on = keys, which = TRUE]
    for (col in extra_tmpl) {
      data.table::set(combined, j = col, value = template[[col]][hit])
    }
  }
  data.table::set(
    combined,
    j = "method_balance",
    value = rep(method_balance, nrow(combined))
  )

  col_order <- c(
    intersect(names(template), names(combined)),
    "element",
    "value",
    if (has_src) "source",
    if (has_flag) "fao_flag",
    "method_balance"
  )
  col_order <- unique(c(col_order, names(combined)))
  data.table::setcolorder(combined, col_order)
  combined
}

.cbs_reconcile_stone_byron <- function(
  df,
  method_balance = c("stone_byron_discrepancy", "stone_byron_exact"),
  unc_lookup = NULL
) {
  method_balance <- rlang::arg_match(method_balance)
  closure <- if (identical(method_balance, "stone_byron_exact")) {
    "exact"
  } else {
    "discrepancy"
  }
  is_dt <- data.table::is.data.table(df)
  if (nrow(df) == 0L) {
    out <- if (is_dt) data.table::copy(df) else tibble::as_tibble(df)
    out[["method_balance"]] <- character(0)
    attr(out, "balance_reconciliation") <- tibble::tibble(
      n_rows = 0L,
      n_feasible = 0L,
      n_bound_active = 0L,
      max_abs_residual = 0,
      total_abs_discrepancy = 0,
      method_balance = method_balance
    )
    return(out)
  }

  dt_all <- data.table::as.data.table(df)
  key_col <- .cbs_sb_key_col(dt_all)
  keys <- c("year", key_col, "item_cbs_code")
  piv <- .cbs_sb_pivot_inputs(dt_all, keys, unc_lookup = unc_lookup)
  rec <- reconcile_cbs_balances(piv$wide_tbl, closure = closure)

  has_data <- rep(FALSE, nrow(piv$wide_tbl))
  for (el in piv$present_elems) {
    has_data <- has_data | !is.na(piv$wide_tbl[[el]])
  }
  n_infeas <- sum(has_data & !rec[["balance_feasible"]])
  if (n_infeas > 0L) {
    cli::cli_warn(
      "{n_infeas} CBS key{?s} could not close under {.val {method_balance}}; \\
       boundary-clamped values retained.",
      class = "whep_cbs_reconcile_infeasible"
    )
  }

  emit_disc_all <- "method_cbs_account" %in%
    names(dt_all) &&
    any(dt_all[["method_cbs_account"]] == "source", na.rm = TRUE)
  out_dt <- .cbs_sb_rebuild_long(
    piv = piv,
    rec = rec,
    keys = keys,
    method_balance = method_balance,
    emit_disc_all = emit_disc_all
  )

  res_vals <- rec[["balance_residual"]][has_data]
  disc_vals <- rec[["balance_discrepancy"]][has_data]
  diag_tbl <- tibble::tibble(
    n_rows = sum(has_data),
    n_feasible = sum(rec[["balance_feasible"]][has_data], na.rm = TRUE),
    n_bound_active = sum(rec[["balance_bound_active"]][has_data], na.rm = TRUE),
    max_abs_residual = if (length(res_vals) > 0L) {
      max(abs(res_vals), na.rm = TRUE)
    } else {
      0
    },
    total_abs_discrepancy = sum(abs(disc_vals), na.rm = TRUE),
    method_balance = method_balance
  )

  out <- if (is_dt) {
    out_dt
  } else {
    data.table::setDF(out_dt)
    attr(out_dt, ".internal.selfref") <- NULL
    tibble::as_tibble(out_dt)
  }
  attr(out, "balance_reconciliation") <- diag_tbl
  out
}

.cbs_apply_default_destiny <- function(cbs_wide) {
  dp_mask <- cbs_wide[["check"]] == FALSE &
    cbs_wide[["destiny_replacement"]] == "default_prone"
  if (!any(dp_mask, na.rm = TRUE)) {
    return(cbs_wide)
  }
  items_dd <- unique(
    data.table::as.data.table(whep::items_full)[, .(
      item_cbs,
      default_destiny
    )],
    by = "item_cbs"
  )
  dd <- items_dd[["default_destiny"]][data.table::chmatch(
    cbs_wide[["item_cbs"]],
    items_dd[["item_cbs"]]
  )]
  data.table::set(cbs_wide, j = "default_destiny", value = dd)
  cbs_wide <- .fill_default_destiny(cbs_wide, dp_mask)
  data.table::set(cbs_wide, j = "default_destiny", value = NULL)
  cbs_wide
}

.cbs_encode_key_pair <- function(x, y) {
  if (is.character(y)) {
    u <- unique(y)
    return(list(
      x = data.table::chmatch(as.character(x), u) - 1L,
      y = data.table::chmatch(y, u) - 1L,
      k = length(u)
    ))
  }
  if (is.numeric(y) && is.numeric(x)) {
    rg <- range(y)
    if (all(is.finite(rg)) && max(abs(rg)) < 2e9) {
      span <- as.double(rg[2L]) - as.double(rg[1L]) + 1
      if (span >= 1 && span <= 65536) {
        yi <- if (is.integer(y)) y else as.integer(y)
        if (is.integer(y) || all(yi == y)) {
          min_y <- as.integer(rg[1L])
          n_span <- as.integer(span)
          y_off <- yi - min_y + 1L
          present <- logical(n_span)
          present[y_off] <- TRUE
          k <- sum(present)
          lut <- integer(n_span)
          lut[present] <- seq_len(k)
          xi <- if (is.integer(x)) x else suppressWarnings(as.integer(x))
          in_rg <- !is.na(x) &
            !is.na(xi) &
            (is.integer(x) | xi == x) &
            xi >= min_y &
            xi <= (min_y + n_span - 1L)
          x_id <- rep(NA_integer_, length(x))
          if (any(in_rg)) {
            mapped <- lut[xi[in_rg] - min_y + 1L]
            mapped[mapped == 0L] <- NA_integer_
            x_id[in_rg] <- mapped - 1L
          }
          return(list(x = x_id, y = lut[y_off] - 1L, k = k))
        }
      }
    }
  }
  u <- unique(y)
  list(x = match(x, u) - 1L, y = match(y, u) - 1L, k = length(u))
}

.cbs_dense_src_idx <- function(
  cbs_wide,
  nz_list,
  measure_cols,
  src_lookup,
  key_col,
  dedup_src = FALSE
) {
  if (
    anyNA(src_lookup[["year"]]) ||
      anyNA(src_lookup[[key_col]]) ||
      anyNA(src_lookup[["item_cbs_code"]]) ||
      anyNA(src_lookup[["element"]])
  ) {
    return(NULL)
  }

  ye <- .cbs_encode_key_pair(cbs_wide[["year"]], src_lookup[["year"]])
  pe <- .cbs_encode_key_pair(cbs_wide[[key_col]], src_lookup[[key_col]])
  ie <- .cbs_encode_key_pair(
    cbs_wide[["item_cbs_code"]],
    src_lookup[["item_cbs_code"]]
  )
  dom <- as.double(ye$k) * as.double(pe$k) * as.double(ie$k)
  if (dom <= 0 || dom > 15000000) {
    return(NULL)
  }

  wide_slot <- (ye$x * pe$k + pe$x) * ie$k + ie$x + 1L
  rhs_slot <- (ye$y * pe$k + pe$y) * ie$k + ie$y + 1L

  re_raw <- src_lookup[["element"]]
  re_chr <- if (is.factor(re_raw)) as.character(re_raw) else re_raw
  re_id <- data.table::chmatch(re_chr, measure_cols, nomatch = 0L)
  keep_r <- which(re_id > 0L)
  f_r <- structure(
    re_id[keep_r],
    levels = as.character(seq_along(measure_cols)),
    class = "factor"
  )
  r_by_el <- split.default(keep_r, f_r)

  lut <- integer(as.integer(dom))
  idx_list <- vector("list", length(measure_cols))
  for (k in seq_along(measure_cols)) {
    nz <- nz_list[[k]]
    if (length(nz) == 0L) {
      idx_list[[k]] <- integer(0L)
      next
    }
    r_rows <- r_by_el[[k]]
    if (length(r_rows) == 0L) {
      idx_list[[k]] <- rep(NA_integer_, length(nz))
      next
    }
    rs <- rhs_slot[r_rows]
    if (dedup_src) {
      lut[rev(rs)] <- rev(r_rows)
    } else {
      lut[rs] <- r_rows
      if (!all(lut[rs] == r_rows)) {
        return(NULL)
      }
    }
    ws <- wide_slot[nz]
    hit <- rep(NA_integer_, length(nz))
    ok <- !is.na(ws)
    if (any(ok)) {
      h <- lut[ws[ok]]
      h[h == 0L] <- NA_integer_
      hit[ok] <- h
    }
    idx_list[[k]] <- hit
    lut[rs] <- 0L
  }
  unlist(idx_list, use.names = FALSE)
}

.cbs_final_melt_src <- function(
  cbs_wide,
  src_lookup,
  merge_cols,
  key_col,
  dedup_src = FALSE
) {
  drop_cols <- intersect(
    c(
      "ds_destinies",
      "balance",
      "balance2",
      "multi_type",
      "default_destiny",
      "destiny_replacement",
      "check"
    ),
    names(cbs_wide)
  )
  for (col in drop_cols) {
    data.table::set(cbs_wide, j = col, value = NULL)
  }

  element_cols <- c(
    "domestic_supply",
    "export",
    "feed",
    "food",
    "import",
    "other_uses",
    "processing",
    "processing_primary",
    "production",
    "seed",
    "stock_variation"
  )
  measure_cols <- intersect(element_cols, names(cbs_wide))
  id_cols <- setdiff(names(cbs_wide), measure_cols)

  nz_list <- vector("list", length(measure_cols))
  val_list <- vector("list", length(measure_cols))
  for (k in seq_along(measure_cols)) {
    v <- cbs_wide[[measure_cols[k]]]
    nz <- which(!is.na(v) & v != 0)
    nz_list[[k]] <- nz
    val_list[[k]] <- v[nz]
  }

  row_idx <- unlist(nz_list, use.names = FALSE)
  counts <- lengths(nz_list)
  cbs_out <- cbs_wide[row_idx, id_cols, with = FALSE]
  data.table::set(cbs_out, j = "element", value = rep(measure_cols, counts))
  data.table::set(
    cbs_out,
    j = "value",
    value = unlist(val_list, use.names = FALSE)
  )

  extra_src <- setdiff(names(src_lookup), merge_cols)
  out_order <- c(merge_cols, setdiff(id_cols, merge_cols), "value", extra_src)
  if (length(extra_src) == 0L) {
    data.table::setcolorder(cbs_out, out_order)
    return(cbs_out)
  }

  has_collision <- any(extra_src %in% names(cbs_out))
  if (!has_collision && nrow(cbs_out) == 0L) {
    for (col in extra_src) {
      data.table::set(cbs_out, j = col, value = src_lookup[[col]][0L])
    }
    data.table::setcolorder(cbs_out, out_order)
    return(cbs_out)
  }
  if (!has_collision && nrow(src_lookup) == 0L) {
    na_idx <- rep(NA_integer_, nrow(cbs_out))
    for (col in extra_src) {
      data.table::set(cbs_out, j = col, value = src_lookup[[col]][na_idx])
    }
    data.table::setcolorder(cbs_out, out_order)
    return(cbs_out)
  }

  if (!has_collision) {
    idx <- .cbs_dense_src_idx(
      cbs_wide,
      nz_list,
      measure_cols,
      src_lookup,
      key_col,
      dedup_src = dedup_src
    )
    if (!is.null(idx)) {
      for (col in extra_src) {
        data.table::set(cbs_out, j = col, value = src_lookup[[col]][idx])
      }
      data.table::setcolorder(cbs_out, out_order)
      return(cbs_out)
    }
  }

  if (dedup_src) {
    src_lookup <- unique(src_lookup, by = merge_cols)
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
  if (!data.table::is.data.table(cbs_dt)) {
    data.table::setDT(cbs_dt)
  }
  ds <- pmax(cbs_dt[["domestic_supply"]], 0)
  data.table::set(cbs_dt, j = "domestic_supply", value = ds)
  bal <- cbs_dt[["balance"]]
  neg <- which(bal < 0)
  na_bal <- which(is.na(bal))
  if (length(neg) > 0L || length(na_bal) > 0L) {
    if (!is.double(cbs_dt[["export"]])) {
      data.table::set(
        cbs_dt,
        j = "export",
        value = as.double(cbs_dt[["export"]])
      )
    }
    if (length(neg) > 0L) {
      new_exp <- pmax(
        cbs_dt[["production"]][neg] +
          cbs_dt[["import"]][neg] -
          cbs_dt[["stock_variation"]][neg] -
          ds[neg],
        0
      )
      data.table::set(cbs_dt, i = neg, j = "export", value = new_exp)
    }
    if (length(na_bal) > 0L) {
      data.table::set(cbs_dt, i = na_bal, j = "export", value = NA_real_)
    }
  }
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

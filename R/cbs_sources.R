# -- Source combination --------------------------------------------------------

.cbs_combine_sources <- function(inputs) {
  inputs <- .cbs_palm_coverage(inputs)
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

  # Select best value among sources, with FBS trade on the old vintage's
  # level (whep#1495, whep#1550). Excluding account-only elements inside
  # .select_best_source() avoids copying the full assembled table first.
  out <- .select_best_source(
    cbs_raw_all,
    rebase = inputs$fbs_rebase,
    exclude_elements = .cbs_account_only_elements()
  )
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
  res_items <- c(
    "Molasses",
    "Jute",
    "Jute-Like Fibres",
    "Sisal",
    "Hard Fibres, Other",
    "Soft Fibres, Other",
    "Palm kernels",
    "Hides and skins"
  )
  # Pre-filter the small crosswalk (~700 rows) to the ~63 residue trade codes
  # before touching the multi-million-row FAOSTAT trade table.
  lookup <- cbs_trade |>
    dplyr::select("item_code_trade", "item_cbs") |>
    dplyr::left_join(
      items |>
        dplyr::select("item_cbs", "item_cbs_code", "comm_group"),
      by = "item_cbs"
    ) |>
    dplyr::filter(
      .data$comm_group == "Oil cakes" | .data$item_cbs %in% res_items
    ) |>
    dplyr::select("item_code_trade", "item_cbs", "item_cbs_code")

  yr <- fao_trade[["year"]]
  ict <- fao_trade[["item_code_trade"]]
  keep <- which(!is.na(yr) & yr > 2013 & ict %in% lookup[["item_code_trade"]])

  keep_cols <- intersect(
    c(
      "year",
      "area",
      "area_code",
      "item_code_trade",
      "element",
      "unit",
      "value"
    ),
    names(fao_trade)
  )
  dt <- data.table::setDT(as.list(fao_trade)[keep_cols])[keep]
  lk_dt <- data.table::setDT(as.list(lookup))
  if (
    is.integer(dt[["item_code_trade"]]) &&
      is.double(lk_dt[["item_code_trade"]])
  ) {
    data.table::set(
      dt,
      j = "item_code_trade",
      value = as.double(dt[["item_code_trade"]])
    )
  } else if (
    is.double(dt[["item_code_trade"]]) &&
      is.integer(lk_dt[["item_code_trade"]])
  ) {
    data.table::set(
      lk_dt,
      j = "item_code_trade",
      value = as.double(lk_dt[["item_code_trade"]])
    )
  }

  joined <- lk_dt[
    dt,
    on = "item_code_trade",
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  joined <- .drop_non_mass_rows(
    tibble::as_tibble(as.list(joined)),
    "faostat-trade-totals"
  )

  by_cols <- c(
    "year",
    "area",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  if (nrow(joined) == 0L) {
    return(tibble::as_tibble(c(
      as.list(joined)[by_cols],
      list(value = joined[["value"]][0L])
    )))
  }
  joined |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = dplyr::all_of(by_cols)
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

  yr <- cbs_new[["year"]]
  el <- cbs_new[["element"]]
  ic <- cbs_new[["item_cbs_code"]]
  keep <- which(
    !is.na(yr) &
      yr > 2013 &
      !(el == "production" & ic %in% .cb_chain_downstream_codes())
  )
  by_cols <- c(
    "year",
    "area",
    "area_code",
    "element",
    "item_cbs",
    "item_cbs_code"
  )
  if (length(keep) == 0L) {
    return(tibble::tibble(
      year = cbs_new[["year"]][0L],
      area = cbs_new[["area"]][0L],
      area_code = cbs_new[["area_code"]][0L],
      element = cbs_new[["element"]][0L],
      item_cbs = cbs_trade[["item_cbs"]][0L],
      item_cbs_code = items[["item_cbs_code"]][0L],
      value = cbs_new[["value"]][0L]
    ))
  }

  sub_dt <- data.table::setDT(list(
    year = yr[keep],
    area = cbs_new[["area"]][keep],
    area_code = cbs_new[["area_code"]][keep],
    element = el[keep],
    item_code_trade = ic[keep],
    value = cbs_new[["value"]][keep]
  ))
  ct_dt <- data.table::setDT(
    as.list(cbs_trade)[c("item_code_trade", "item_cbs")]
  )
  if (
    is.integer(sub_dt[["item_code_trade"]]) &&
      is.double(ct_dt[["item_code_trade"]])
  ) {
    data.table::set(
      sub_dt,
      j = "item_code_trade",
      value = as.double(sub_dt[["item_code_trade"]])
    )
  } else if (
    is.double(sub_dt[["item_code_trade"]]) &&
      is.integer(ct_dt[["item_code_trade"]])
  ) {
    data.table::set(
      ct_dt,
      j = "item_code_trade",
      value = as.double(ct_dt[["item_code_trade"]])
    )
  }

  joined <- ct_dt[sub_dt, on = "item_code_trade", allow.cartesian = TRUE]
  it_dt <- data.table::setDT(as.list(items)[c("item_cbs", "item_cbs_code")])
  joined <- it_dt[joined, on = "item_cbs", allow.cartesian = TRUE]
  tibble::as_tibble(as.list(joined)[c(by_cols, "value")]) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = dplyr::all_of(by_cols)
    )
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
  fbs_new <- data.table::as.data.table(inputs$fbs_new)
  if (nrow(fbs_new) > 0L) {
    el_fn <- fbs_new[["element"]]
    ic_fn <- fbs_new[["item_cbs_code"]]
    it_fn <- fbs_new[["item_cbs"]]
    drop_tea <- .chr_in(
      el_fn,
      c("processing", "domestic_supply", "stock_variation")
    ) &
      ic_fn == 2635
    drop_pk <- .chr_in(
      el_fn,
      c(
        "production",
        "domestic_supply",
        "processing",
        "stock_variation",
        "other_uses",
        "food"
      )
    ) &
      it_fn == "Palm kernels"
    fbs_new <- fbs_new[!(drop_tea | drop_pk)]
  }

  # Historical (pre-1961) trade evidence. FAOSTAT trade begins in 1961, so this
  # is the only import/export source feeding the pre-1961 extension.
  trade_hist <- .prepare_trade_hist_source(inputs$trade_hist)

  raw_parts <- list(
    FAOSTAT_FBS_New = fbs_new,
    FAOSTAT_FBS_New = palm_kernels,
    FAOSTAT_FBS_Old = inputs$fbs_old,
    FAOSTAT_CBS = inputs$cbs_animals,
    FAOSTAT_CBS = inputs$cbs_crops,
    FAOSTAT_CBS = fiber_tobacco,
    FAOSTAT_prod = inputs$primary_cbs,
    FAOSTAT_prod = inputs$crop_residues,
    FAOSTAT_trade = traded_res,
    trade_hist = trade_hist
  )

  # Copy the production row only. Relabelling every element would leave
  # import, export and supply rows under `processing_primary` too, which
  # `.select_best_source()` sums within a source and averages across the
  # non-primary ones: harmless only while FAOSTAT_prod reports the key
  # (whep#1189). Building per-source slices and binding once with `idcol`
  # avoids intermediate copies of the full ~11M-row table.
  pp_items <- .cbs_pp_items()
  clean_parts <- vector("list", length(raw_parts))
  names(clean_parts) <- names(raw_parts)
  pp_parts <- vector("list", length(raw_parts))
  names(pp_parts) <- names(raw_parts)

  for (i in seq_along(raw_parts)) {
    part <- .cbs_prep_source_part(raw_parts[[i]])
    if (!is.null(part)) {
      clean_parts[[i]] <- part
      pp <- .cbs_extract_pp_slice(part, pp_items)
      if (!is.null(pp)) {
        pp_parts[[i]] <- pp
      }
    }
  }

  all_parts <- c(clean_parts, pp_parts)
  non_null <- !vapply(all_parts, is.null, logical(1L))
  all_parts <- all_parts[non_null]
  if (length(all_parts) == 0L) {
    return(data.table::data.table())
  }
  data.table::rbindlist(
    all_parts,
    use.names = TRUE,
    fill = TRUE,
    idcol = "source"
  )
}

.chr_in <- function(x, table) {
  if (is.character(x)) {
    return(data.table::chmatch(x, table, nomatch = 0L) > 0L)
  }
  x %in% table
}

.cbs_prep_source_part <- function(part) {
  if (is.null(part) || ncol(part) == 0L) {
    return(NULL)
  }
  cols <- names(part)
  if ("source" %in% cols) {
    cols <- setdiff(cols, "source")
    if (length(cols) == 0L) {
      return(NULL)
    }
    part <- data.table::setDT(as.list(part)[cols])
  } else if (!data.table::is.data.table(part)) {
    part <- data.table::setDT(as.list(part))
  }
  if (nrow(part) == 0L) {
    return(part)
  }
  req <- c("year", "area", "element")
  if (!all(req %in% names(part))) {
    return(part[0L])
  }
  if (
    anyNA(part[["year"]]) || anyNA(part[["area"]]) || anyNA(part[["element"]])
  ) {
    keep <- !is.na(part[["year"]]) &
      !is.na(part[["area"]]) &
      !is.na(part[["element"]])
    return(part[keep])
  }
  part
}

.cbs_extract_pp_slice <- function(part, pp_items) {
  if (
    is.null(part) ||
      nrow(part) == 0L ||
      !all(c("item_cbs", "element") %in% names(part))
  ) {
    return(NULL)
  }
  idx <- which(
    .chr_in(part[["item_cbs"]], pp_items) & part[["element"]] == "production"
  )
  if (length(idx) == 0L) {
    return(NULL)
  }
  pp <- part[idx]
  data.table::set(
    pp,
    j = "element",
    value = rep("processing_primary", nrow(pp))
  )
  pp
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

.select_best_source <- function(
  cbs_raw_all,
  rebase = NULL,
  exclude_elements = NULL
) {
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
  primary_sources <- c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")

  dt_raw <- data.table::as.data.table(cbs_raw_all)
  excl_idx <- NULL
  if (
    !is.null(exclude_elements) &&
      length(exclude_elements) > 0L &&
      nrow(dt_raw) > 0L
  ) {
    is_excl <- .chr_in(dt_raw[["element"]], exclude_elements)
    if (any(is_excl)) {
      excl_idx <- which(!is_excl)
    }
  }

  # `unit` is deliberately not a key -- the selected CBS is tonnes throughout
  # and the output carries no unit column -- so assert that, instead of
  # assuming it. Every source that reaches here with a `unit` normalises to
  # `"tonnes"`; the rest arrive without the column and are tonnes by
  # construction (whep#1024).
  .cbs_check_units_filtered(dt_raw, key_cols, excl_idx)

  if (!is.null(excl_idx)) {
    keep_idx <- excl_idx[!is.na(dt_raw[["area"]][excl_idx])]
  } else if (anyNA(dt_raw[["area"]])) {
    keep_idx <- which(!is.na(dt_raw[["area"]]))
  } else {
    keep_idx <- NULL
  }

  n_keep <- if (is.null(keep_idx)) nrow(dt_raw) else length(keep_idx)
  if (n_keep == 0L) {
    return(.cbs_empty_selected(dt_raw))
  }

  v_ac <- if (is.null(keep_idx)) {
    dt_raw[["area_code"]]
  } else {
    dt_raw[["area_code"]][keep_idx]
  }
  v_yr <- if (is.null(keep_idx)) {
    dt_raw[["year"]]
  } else {
    dt_raw[["year"]][keep_idx]
  }
  v_ic <- if (is.null(keep_idx)) {
    dt_raw[["item_cbs_code"]]
  } else {
    dt_raw[["item_cbs_code"]][keep_idx]
  }
  v_item <- if (is.null(keep_idx)) {
    dt_raw[["item_cbs"]]
  } else {
    dt_raw[["item_cbs"]][keep_idx]
  }
  v_elem <- if (is.null(keep_idx)) {
    dt_raw[["element"]]
  } else {
    dt_raw[["element"]][keep_idx]
  }
  v_src <- if (is.null(keep_idx)) {
    dt_raw[["source"]]
  } else {
    dt_raw[["source"]][keep_idx]
  }
  v_area <- if (is.null(keep_idx)) {
    dt_raw[["area"]]
  } else {
    dt_raw[["area"]][keep_idx]
  }
  val_num <- as.double(
    if (is.null(keep_idx)) dt_raw[["value"]] else dt_raw[["value"]][keep_idx]
  )
  has_flag_col <- "fao_flag" %in% names(dt_raw)
  v_flag <- if (!has_flag_col) {
    NULL
  } else if (is.null(keep_idx)) {
    dt_raw[["fao_flag"]]
  } else {
    dt_raw[["fao_flag"]][keep_idx]
  }

  ac_enc <- .cbs_encode_int_dense(v_ac)
  ac_vocab <- ac_enc$vocab
  ac_id <- ac_enc$id
  n_ac <- length(ac_vocab)

  yr_enc <- .cbs_encode_year_dense(v_yr)
  yr_vocab <- yr_enc$vocab
  yr_id <- yr_enc$id
  n_yr <- length(yr_vocab)

  std_elems <- c(
    "production",
    "import",
    "export",
    "stock_variation",
    "domestic_supply",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses"
  )
  el_enc <- .cbs_encode_chr_known(v_elem, std_elems)
  el_vocab <- el_enc$vocab
  el_id <- el_enc$id
  n_el <- length(el_vocab)

  std_items <- unique(whep::items_full$item_cbs)
  std_items <- std_items[!is.na(std_items)]
  item_enc <- .cbs_encode_chr_known(v_item, std_items)
  item_vocab <- item_enc$vocab
  item_id <- item_enc$id
  n_item <- length(item_vocab)

  ic_enc <- .cbs_encode_int_dense(v_ic)
  ic_vocab <- ic_enc$vocab
  ic_id <- ic_enc$id
  n_ic <- length(ic_vocab)

  # Guard 32-bit packed key space; fall back to multi-column data.table path if
  # a synthetic input exceeds the dense integer bound.
  if (as.double(n_item) * as.double(n_ic) > 2e9) {
    sub_raw <- if (is.null(keep_idx)) dt_raw else dt_raw[keep_idx]
    return(.cbs_select_best_fallback(
      sub_raw,
      key_cols,
      primary_sources,
      rebase
    ))
  }
  pair_raw <- (item_id - 1L) * n_ic + ic_id
  pair_enc <- .cbs_encode_int_dense(pair_raw, max_span = 200000L)
  pair_vocab <- pair_enc$vocab
  pair_id <- pair_enc$id
  n_pair <- length(pair_vocab)
  n_grp_space <- as.double(n_ac) * as.double(n_pair) * as.double(n_el)
  if (n_grp_space > 5e7 || n_grp_space * as.double(n_yr) > 2e9) {
    sub_raw <- if (is.null(keep_idx)) dt_raw else dt_raw[keep_idx]
    return(.cbs_select_best_fallback(
      sub_raw,
      key_cols,
      primary_sources,
      rebase
    ))
  }

  pair_item <- item_vocab[((pair_vocab - 1L) %/% n_ic) + 1L]
  pair_ic <- ic_vocab[((pair_vocab - 1L) %% n_ic) + 1L]
  grp_id <- ((ac_id - 1L) * n_pair + (pair_id - 1L)) * n_el + el_id
  key_id <- (grp_id - 1L) * n_yr + yr_id

  area_lut_raw <- .cbs_area_labels_encoded(ac_id, n_ac, v_area, v_yr, v_src)
  area_lookup <- data.table::data.table(
    area_code = ac_vocab,
    area = area_lut_raw
  )
  ac_dt <- data.table::data.table(area_code = ac_vocab)
  ac_dt[area_lookup, area := i.area, on = "area_code"]
  area_lut <- ac_dt[["area"]]
  src_id <- data.table::chmatch(
    as.character(v_src),
    primary_sources,
    nomatch = 4L
  )
  flag_enc <- .cbs_encode_flags(v_flag)
  use_flags <- !is.null(flag_enc$id)

  # Single multi-threaded radix sort on packed integer key_id replaces the
  # multi-column dcast + other_mean/other_only joins + 6-col flag join.
  work_list <- list(k = key_id, s = src_id, v = val_num)
  if (use_flags) {
    work_list$f <- flag_enc$id
  }
  work_dt <- data.table::setDT(work_list)
  flag_vocab <- flag_enc$vocab
  rm(
    work_list,
    key_id,
    src_id,
    val_num,
    flag_enc,
    v_ac,
    v_yr,
    v_ic,
    v_item,
    v_elem,
    v_src,
    v_area,
    v_flag,
    ac_enc,
    yr_enc,
    el_enc,
    item_enc,
    ic_enc,
    pair_enc,
    ac_id,
    yr_id,
    el_id,
    item_id,
    ic_id,
    pair_raw,
    pair_id,
    grp_id,
    keep_idx,
    excl_idx,
    dt_raw
  )
  data.table::setorderv(work_dt, "k")

  ks <- work_dt[["k"]]
  src_o <- work_dt[["s"]]
  val_o <- work_dt[["v"]]
  flg_o <- if (use_flags) work_dt[["f"]] else NULL
  rm(work_dt)

  r_ord <- data.table::rleid(ks)
  n_keys <- r_ord[length(r_ord)]
  u_keys <- integer(n_keys)
  u_keys[r_ord] <- ks
  rm(ks)

  # Aggregate FBS_New (2) and FBS_Old (3) first for overlap scaling. Duplicate
  # (key, source) rows are summed (all-NA stays NA), matching whep#557/#1024.
  v2 <- .cbs_agg_sorted_vals(
    r_ord,
    val_o,
    which(src_o == 2L & !is.na(val_o)),
    n_keys,
    FALSE
  )
  v3 <- .cbs_agg_sorted_vals(
    r_ord,
    val_o,
    which(src_o == 3L & !is.na(val_o)),
    n_keys,
    FALSE
  )

  u_yr_id <- ((u_keys - 1L) %% n_yr) + 1L
  u_grp_id <- ((u_keys - 1L) %/% n_yr) + 1L
  u_el_id <- ((u_grp_id - 1L) %% n_el) + 1L
  tmp_g <- (u_grp_id - 1L) %/% n_el
  u_pair_id <- (tmp_g %% n_pair) + 1L
  u_ac_id <- (tmp_g %/% n_pair) + 1L
  rm(u_keys, tmp_g)

  # Harmonize old and new FBS in the 2010-2013 overlap window and apply the
  # clamped median scaling ratio to FBS_Old rows in place.
  scaled_res <- .cbs_overlap_scale(
    v2,
    v3,
    u_yr_id,
    u_grp_id,
    yr_vocab,
    as.integer(n_grp_space)
  )
  v3 <- scaled_res$v3
  was_scaled <- scaled_res$was_scaled
  rm(u_grp_id, scaled_res)

  # Source selection: Primary (1) > FBS_New (2) > scaled/raw FBS_Old (3) >
  # mean of non-primary sources (4). Scatter prod (1) and fallback other (4)
  # directly into val_out without allocating extra n_keys-length vectors.
  val_out <- v3
  winner <- data.table::fifelse(!is.na(v3), 3L, 4L)
  rm(v3)
  m2 <- which(!is.na(v2))
  if (length(m2) > 0L) {
    val_out[m2] <- v2[m2]
    winner[m2] <- 2L
  }
  rm(v2, m2)

  idx1 <- which(src_o == 1L & !is.na(val_o))
  if (length(idx1) > 0L) {
    val_out <- .cbs_scatter_sorted_vals(val_out, r_ord, val_o, idx1, FALSE)
    winner[r_ord[idx1]] <- 1L
  }
  rm(idx1)

  idx4 <- which(src_o == 4L & !is.na(val_o) & winner[r_ord] == 4L)
  if (length(idx4) > 0L) {
    val_out <- .cbs_scatter_sorted_vals(val_out, r_ord, val_o, idx4, TRUE)
  }
  rm(val_o, idx4)

  flg_out <- if (use_flags) {
    .cbs_select_winner_flags(r_ord, src_o, flg_o, winner, flag_vocab, n_keys)
  } else {
    rep(NA_character_, n_keys)
  }
  rm(r_ord, src_o, flg_o)

  src_code <- data.table::fifelse(winner == 3L & was_scaled, 5L, winner)
  src_labels <- c(
    "FAOSTAT_prod",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old",
    "mean",
    "FAOSTAT_FBS_Old_scaled"
  )
  src_out <- src_labels[src_code]
  rm(winner, src_code, was_scaled)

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
  is_clamp_el <- .chr_in(el_vocab, clamp_elems)
  clamp_m <- is_clamp_el[u_el_id] & (val_out < 0 | is.infinite(val_out))
  clamp_m[is.na(clamp_m)] <- FALSE
  if (any(clamp_m)) {
    val_out[clamp_m] <- 0
  }

  wide <- data.table::setDT(list(
    area = area_lut[u_ac_id],
    area_code = ac_vocab[u_ac_id],
    item_cbs = pair_item[u_pair_id],
    item_cbs_code = pair_ic[u_pair_id],
    element = el_vocab[u_el_id],
    year = yr_vocab[u_yr_id],
    source = src_out,
    value = val_out,
    fao_flag = flg_out
  ))
  if (!is.null(rebase) && nrow(rebase) > 0L) {
    wide <- .rebase_selected_fbs(wide, rebase)
  }
  wide
}

.cbs_check_units_filtered <- function(dt_raw, key_cols, keep_idx) {
  if (is.null(keep_idx)) {
    .abort_if_units_mixed(dt_raw, "cbs_raw_all", key_cols = key_cols)
    return(invisible(NULL))
  }
  if (!rlang::has_name(dt_raw, "unit")) {
    .abort_if_units_mixed(dt_raw, "cbs_raw_all", key_cols = key_cols)
    return(invisible(NULL))
  }
  if (length(.distinct_units(dt_raw)) <= 1L) {
    return(invisible(NULL))
  }
  sub_units <- unique(as.character(dt_raw[["unit"]][keep_idx]))
  sub_units <- sub_units[!is.na(sub_units)]
  if (length(sub_units) <= 1L) {
    return(invisible(NULL))
  }
  .abort_if_units_mixed(dt_raw[keep_idx], "cbs_raw_all", key_cols = key_cols)
  invisible(NULL)
}

.cbs_empty_selected <- function(dt_raw) {
  data.table::data.table(
    area = character(),
    area_code = dt_raw[["area_code"]][0L],
    item_cbs = character(),
    item_cbs_code = dt_raw[["item_cbs_code"]][0L],
    element = character(),
    year = dt_raw[["year"]][0L],
    source = character(),
    value = numeric(),
    fao_flag = character()
  )
}

.cbs_encode_int_dense <- function(x, max_span = 50000L) {
  if (is.integer(x) && length(x) > 0L && !anyNA(x)) {
    rng <- range(x)
    span <- as.double(rng[2L]) - as.double(rng[1L]) + 1
    if (span <= max_span) {
      span_i <- as.integer(span)
      off <- x - rng[1L] + 1L
      pres <- which(tabulate(off, nbins = span_i) > 0L)
      lut <- integer(span_i)
      lut[pres] <- seq_along(pres)
      return(list(vocab = pres + rng[1L] - 1L, id = lut[off]))
    }
  }
  vocab <- unique(x)
  list(vocab = vocab, id = match(x, vocab))
}

.cbs_encode_year_dense <- function(v_yr) {
  if (is.integer(v_yr) && length(v_yr) > 0L && !anyNA(v_yr)) {
    rng <- range(v_yr)
    span <- as.double(rng[2L]) - as.double(rng[1L]) + 1
    if (span <= 1000L) {
      return(list(
        vocab = seq.int(rng[1L], rng[2L]),
        id = v_yr - rng[1L] + 1L
      ))
    }
  }
  .cbs_encode_int_dense(v_yr)
}

.cbs_encode_chr_known <- function(x, known) {
  if (!is.character(x)) {
    x <- as.character(x)
  }
  id <- data.table::chmatch(x, known)
  if (!anyNA(id)) {
    return(list(vocab = known, id = id))
  }
  miss <- is.na(id)
  extra <- unique(x[miss])
  vocab <- c(known, extra)
  id[miss] <- length(known) + data.table::chmatch(x[miss], extra)
  list(vocab = vocab, id = id)
}

.cbs_encode_flags <- function(v_flag) {
  if (is.null(v_flag)) {
    return(list(vocab = character(), id = NULL))
  }
  if (!is.character(v_flag)) {
    v_flag <- as.character(v_flag)
  }
  # Slot 1 holds NA_character_ so chmatch distinguishes NA (1L), known flags
  # (2..K), and unknown non-NA flags (0L) in one C pass.
  std_flags <- c(NA_character_, "A", "E", "I", "X", "M", "T", "")
  fid <- data.table::chmatch(v_flag, std_flags, nomatch = 0L)
  vocab <- std_flags
  if (any(fid == 0L)) {
    unk <- fid == 0L
    extra <- unique(v_flag[unk])
    vocab <- c(std_flags, extra)
    fid[unk] <- length(std_flags) + data.table::chmatch(v_flag[unk], extra)
  }
  if (!any(fid > 1L)) {
    return(list(vocab = character(), id = NULL))
  }
  list(vocab = vocab, id = fid)
}

.cbs_agg_sorted_vals <- function(r_ord, val_o, s_idx, n_keys, is_mean) {
  out_val <- rep(NA_real_, n_keys)
  .cbs_scatter_sorted_vals(out_val, r_ord, val_o, s_idx, is_mean)
}

.cbs_scatter_sorted_vals <- function(out_val, r_ord, val_o, s_idx, is_mean) {
  m <- length(s_idx)
  if (m == 0L) {
    return(out_val)
  }
  rs <- r_ord[s_idx]
  vs <- val_o[s_idx]
  out_val[rs] <- vs
  if (m <= 1L) {
    return(out_val)
  }
  eq_idx <- which(diff(rs) == 0L)
  if (length(eq_idx) == 0L) {
    return(out_val)
  }
  dup_pos <- unique(c(eq_idx, eq_idx + 1L))
  dt_d <- data.table::setDT(list(.r = rs[dup_pos], .v = vs[dup_pos]))
  j_expr <- if (is_mean) {
    quote(list(.v = mean(.v)))
  } else {
    quote(list(.v = sum(.v)))
  }
  agg_d <- dt_d[, eval(j_expr), by = ".r"]
  out_val[agg_d[[".r"]]] <- agg_d[[".v"]]
  out_val
}

.cbs_overlap_scale <- function(
  v2,
  v3,
  u_yr_id,
  u_grp_id,
  yr_vocab,
  n_grp_space
) {
  n_keys <- length(v3)
  was_scaled <- logical(n_keys)
  is_ov_yr <- !is.na(yr_vocab) & yr_vocab >= 2010L & yr_vocab <= 2013L
  ov_idx <- which(is_ov_yr[u_yr_id] & !is.na(v2) & !is.na(v3) & v3 != 0)
  if (length(ov_idx) == 0L) {
    return(list(v3 = v3, was_scaled = was_scaled))
  }

  ratio <- v2[ov_idx] / v3[ov_idx]
  ov_grp <- u_grp_id[ov_idx]
  bounds <- .fbs_scale_ratio_bounds()

  if (anyNA(ratio)) {
    j_cnt <- quote(list(.n = .N))
    all_cnt <- data.table::setDT(list(.g = ov_grp))[, eval(j_cnt), by = ".g"]
    ok_r <- !is.na(ratio)
    ov_grp <- ov_grp[ok_r]
    ratio <- ratio[ok_r]
    if (length(ratio) == 0L) {
      return(list(v3 = v3, was_scaled = was_scaled))
    }
  } else {
    all_cnt <- NULL
  }

  ov_dt <- data.table::setDT(list(.g = ov_grp, .r = ratio))
  data.table::setorderv(ov_dt, c(".g", ".r"))
  j_n <- quote(list(.n = .N))
  runs <- ov_dt[, eval(j_n), by = ".g"]
  n_fin <- runs[[".n"]]
  ends <- cumsum(n_fin)
  starts <- ends - n_fin + 1L
  n_ov <- if (is.null(all_cnt)) {
    n_fin
  } else {
    all_cnt[[".n"]][match(runs[[".g"]], all_cnt[[".g"]])]
  }
  keep_g <- n_ov >= bounds$min_overlap
  if (!any(keep_g)) {
    return(list(v3 = v3, was_scaled = was_scaled))
  }

  s_k <- starts[keep_g]
  n_k <- n_fin[keep_g]
  r_v <- ov_dt[[".r"]]
  mid_lo <- s_k + (n_k - 1L) %/% 2L
  mid_hi <- s_k + n_k %/% 2L
  med <- data.table::fifelse(
    n_k %% 2L == 1L,
    r_v[mid_lo],
    0.5 * (r_v[mid_lo] + r_v[mid_hi])
  )
  fin <- is.finite(med)
  if (!any(fin)) {
    return(list(v3 = v3, was_scaled = was_scaled))
  }

  clamped <- pmin(pmax(med[fin], bounds$lower), bounds$upper)
  scale_lut <- rep(NA_real_, n_grp_space)
  scale_lut[runs[[".g"]][keep_g][fin]] <- clamped
  has3_idx <- which(!is.na(v3))
  sc <- scale_lut[u_grp_id[has3_idx]]
  ok_sc <- !is.na(sc)
  if (any(ok_sc)) {
    sc_idx <- has3_idx[ok_sc]
    sc_v <- sc[ok_sc]
    v3[sc_idx] <- v3[sc_idx] * sc_v
    was_scaled[sc_idx[sc_v != 1]] <- TRUE
  }
  list(v3 = v3, was_scaled = was_scaled)
}

.cbs_select_winner_flags <- function(
  r_ord,
  src_o,
  flg_o,
  winner,
  flag_vocab,
  n_keys
) {
  flg_out <- rep(NA_character_, n_keys)
  keep_f <- which(flg_o > 1L & src_o == winner[r_ord])
  mf <- length(keep_f)
  if (mf == 0L) {
    return(flg_out)
  }
  rf <- r_ord[keep_f]
  ff <- flg_o[keep_f]
  flg_out[rf] <- flag_vocab[ff]
  if (mf <= 1L) {
    return(flg_out)
  }
  eq_idx <- which(diff(rf) == 0L)
  if (length(eq_idx) == 0L) {
    return(flg_out)
  }
  dup_pos <- unique(c(eq_idx, eq_idx + 1L))
  rd <- rf[dup_pos]
  fd <- ff[dup_pos]
  flg_out[rd] <- NA_character_
  dt_f <- data.table::setDT(list(.r = rd, .lo = fd, .hi = fd))
  j_mm <- quote(list(.lo = min(.lo), .hi = max(.hi)))
  agg_f <- dt_f[, eval(j_mm), by = ".r"]
  agree <- agg_f[[".lo"]] == agg_f[[".hi"]]
  if (any(agree)) {
    flg_out[agg_f[[".r"]][agree]] <- flag_vocab[agg_f[[".lo"]][agree]]
  }
  flg_out
}

.cbs_select_best_fallback <- function(
  dt_raw,
  key_cols,
  primary_sources,
  rebase
) {
  group_cols <- c("area_code", "item_cbs", "item_cbs_code", "element")
  area_lookup <- .cbs_area_labels(dt_raw)
  keep_cols <- c(key_cols, "source", "value")
  if ("fao_flag" %in% names(dt_raw)) {
    keep_cols <- c(keep_cols, "fao_flag")
  }
  dt_raw <- dt_raw[, keep_cols, with = FALSE]
  src_pivot <- dt_raw[source %in% primary_sources]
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
      stats::as.formula(paste(paste(key_cols, collapse = " + "), "~ source")),
      value.var = "value",
      fill = NA_real_
    )
  }
  for (col in setdiff(primary_sources, names(wide))) {
    wide[, (col) := NA_real_]
  }
  other_dt <- dt_raw[
    !source %in% primary_sources & !is.na(value),
    .(other_mean = mean(value, na.rm = TRUE)),
    by = key_cols
  ]
  wide[other_dt, other_mean := i.other_mean, on = key_cols]
  other_only <- dt_raw[!source %in% primary_sources, key_cols, with = FALSE]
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
  overlap <- wide[
    year >= 2010L &
      year <= 2013L &
      !is.na(FAOSTAT_FBS_New) &
      !is.na(FAOSTAT_FBS_Old) &
      FAOSTAT_FBS_Old != 0
  ]
  overlap[, .ratio := FAOSTAT_FBS_New / FAOSTAT_FBS_Old]
  overlap_ratio <- overlap[,
    .(n_overlap = .N, scale_raw = stats::median(.ratio, na.rm = TRUE)),
    by = group_cols
  ][is.finite(scale_raw)]
  overlap_ratio <- .clamp_fbs_scale_ratio(overlap_ratio)
  wide[overlap_ratio, scale_new_old := i.scale_new_old, on = group_cols]
  wide[,
    FBS_Old_scaled := data.table::fifelse(
      !is.na(scale_new_old) & !is.na(FAOSTAT_FBS_Old),
      FAOSTAT_FBS_Old * scale_new_old,
      FAOSTAT_FBS_Old
    )
  ]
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
  data.table::set(
    wide,
    j = "area",
    value = area_lookup[["area"]][match(
      wide[["area_code"]],
      area_lookup[["area_code"]]
    )]
  )
  wide <- .add_best_source_flag(wide, dt_raw, key_cols, primary_sources)
  wide[,
    c(
      "area",
      "area_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "year",
      "source",
      "value",
      "fao_flag"
    ),
    with = FALSE
  ]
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
  if (nrow(dt_raw) == 0L) {
    return(data.table::data.table(
      area_code = dt_raw[["area_code"]][0L],
      area = dt_raw[["area"]][0L]
    ))
  }
  ac_enc <- .cbs_encode_int_dense(dt_raw[["area_code"]])
  v_yr <- if ("year" %in% names(dt_raw)) dt_raw[["year"]] else NULL
  v_src <- if ("source" %in% names(dt_raw)) dt_raw[["source"]] else NULL
  out_area <- .cbs_area_labels_encoded(
    ac_enc$id,
    length(ac_enc$vocab),
    dt_raw[["area"]],
    v_yr,
    v_src
  )
  res <- data.table::data.table(area_code = ac_enc$vocab, area = out_area)
  data.table::setorderv(res, "area_code")
  res
}

.cbs_area_labels_encoded <- function(ac_id, n_ac, v_area, v_yr, v_src) {
  out_area <- rep(NA_character_, n_ac)
  if (n_ac == 0L) {
    return(out_area)
  }
  found <- logical(n_ac)
  order_vec <- .cbs_area_label_source_order()
  rk <- if (!is.null(v_src)) {
    data.table::chmatch(
      as.character(v_src),
      order_vec,
      nomatch = length(order_vec) + 1L
    )
  } else {
    rep(1L, length(ac_id))
  }
  max_rk <- length(order_vec) + 1L
  for (r in seq_len(max_rk)) {
    if (all(found)) {
      break
    }
    idx <- which(rk == r & !found[ac_id])
    if (length(idx) == 0L) {
      next
    }
    ac_s <- ac_id[idx]
    if (!is.null(v_yr)) {
      yr_s <- v_yr[idx]
      if (anyNA(yr_s)) {
        has_na <- logical(n_ac)
        has_na[ac_s[is.na(yr_s)]] <- TRUE
        yr_num <- as.double(yr_s)
        yr_num[is.na(yr_num)] <- -Inf
        tmp <- data.table::setDT(list(.ac = ac_s, .yr = yr_num))
        j_min <- quote(list(.my = min(.yr)))
        min_dt <- tmp[, eval(j_min), by = ".ac"]
        min_lut <- rep(NA_real_, n_ac)
        min_lut[min_dt[[".ac"]]] <- min_dt[[".my"]]
        keep_y <- data.table::fifelse(
          has_na[ac_s],
          is.na(yr_s),
          yr_num == min_lut[ac_s]
        )
      } else {
        tmp <- data.table::setDT(list(.ac = ac_s, .yr = yr_s))
        j_min <- quote(list(.my = min(.yr)))
        min_dt <- tmp[, eval(j_min), by = ".ac"]
        min_lut <- rep(yr_s[1L], n_ac)
        min_lut[min_dt[[".ac"]]] <- min_dt[[".my"]]
        keep_y <- yr_s == min_lut[ac_s]
      }
      idx <- idx[keep_y]
      ac_s <- ac_s[keep_y]
    }
    sub <- data.table::setDT(list(.ac = ac_s, .ar = v_area[idx]))
    sub <- unique(sub)
    data.table::setorderv(sub, c(".ac", ".ar"))
    sub <- unique(sub, by = ".ac")
    out_area[sub[[".ac"]]] <- sub[[".ar"]]
    found[sub[[".ac"]]] <- TRUE
  }
  out_area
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

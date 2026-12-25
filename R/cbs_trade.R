# Align a companion trade or lookup frame onto the active territorial key at
# Boundary 1. Zero-copy no-op when `df` already carries `geo_col`.
.cbs_trade_align_geo <- function(df, geo_col) {
  if (is.null(df) || rlang::has_name(df, geo_col)) {
    return(df)
  }
  if (geo_col == "polity_code") {
    return(.ensure_polity_key(df))
  }
  if (geo_col == "reporting_polity_code") {
    return(.ensure_polity_key(df, polity_col = "reporting_polity_code"))
  }
  df
}

# Resolve a mixed-key boundary where an unmigrated caller supplies an
# `area_code`-only CBS alongside a native `polity_code` trade record.
.cbs_trade_resolve_boundary <- function(cbs, trade, src_lookup = NULL) {
  geo_col <- .cbs_active_geo_col(cbs)
  drop_temp_polity <- FALSE

  if (
    geo_col == "area_code" &&
      !is.null(trade) &&
      nrow(trade) > 0L &&
      !rlang::has_name(trade, "area_code") &&
      any(c("polity_code", "reporting_polity_code") %in% names(trade))
  ) {
    cbs <- .ensure_polity_key(cbs)
    geo_col <- "polity_code"
    drop_temp_polity <- TRUE
  }

  trade <- .cbs_trade_align_geo(trade, geo_col)
  src_lookup <- .cbs_trade_align_geo(src_lookup, geo_col)

  list(
    cbs = cbs,
    trade = trade,
    src_lookup = src_lookup,
    geo_col = geo_col,
    drop_temp_polity = drop_temp_polity
  )
}

# Map FAOSTAT trade item codes onto CBS item codes.
.cbs_trade_item_bridge <- function() {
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
  unique(
    trade_bridge[!is.na(item_cbs_code), .(item_code_trade, item_cbs_code)]
  )
}

# Policy 9 opt-in bilateral trade mirror reconciliation hook.
# Resolves reporter and partner polities at Boundary 1, bridges raw trade item
# codes to CBS items when needed, reconciles directed pairs via Ten Cate (2014)
# precision weighting and Stone-Byron world balance closure
# (`reconcile_trade_matrix()`), and aggregates to the CBS reporter-level trade
# contract while preserving explicit `"reconcile_residual"` discrepancy rows
# under `closure = "discrepancy"` (Policy 9 default).
.cbs_reconcile_bilateral_trade <- function(
  bilateral_trade,
  closure = c("discrepancy", "exact"),
  cif_fob_ratio = 1.0,
  include_uncertainty = FALSE,
  options = list()
) {
  if (!is.data.frame(bilateral_trade)) {
    cli::cli_abort("{.arg bilateral_trade} must be a data frame or tibble.")
  }
  closure <- rlang::arg_match(closure)
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort("{.arg include_uncertainty} must be `TRUE` or `FALSE`.")
  }
  rt_closure <- if (closure == "discrepancy") "soft" else "exact"

  prep <- .cbs_bilat_prepare_input(bilateral_trade, options)
  if (nrow(prep$data) == 0L) {
    return(.cbs_bilat_empty_output(prep$has_unit, bilateral_trade))
  }

  reconciled <- reconcile_trade_matrix(
    data = prep$data,
    cif_fob_ratio = cif_fob_ratio,
    closure = rt_closure,
    include_uncertainty = include_uncertainty,
    options = options
  )
  .cbs_bilat_agg_reconciled(
    reconciled = reconciled,
    has_unit = prep$has_unit,
    closure = closure,
    include_uncertainty = include_uncertainty
  )
}

.cbs_bilat_prepare_input <- function(bilateral_trade, options) {
  has_unit <- rlang::has_name(bilateral_trade, "unit")
  df <- .ensure_polity_key(bilateral_trade)
  df <- .cbs_bilat_ensure_partner(df)

  has_cbs_item <- rlang::has_name(df, "item_cbs_code")
  has_trade_item <- rlang::has_name(df, "item_code_trade")
  if (!has_cbs_item && !has_trade_item) {
    cli::cli_abort(
      "Column {.field item_cbs_code} (or {.field item_code_trade}) not found in {.arg bilateral_trade}."
    )
  }
  req_cols <- c("year", "element", "value")
  miss_req <- setdiff(req_cols, names(df))
  if (length(miss_req) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {miss_req}} not found in {.arg bilateral_trade}."
    )
  }
  if (nrow(df) == 0L) {
    return(list(data = df[0L, , drop = FALSE], has_unit = has_unit))
  }

  dt <- data.table::copy(data.table::as.data.table(df))
  if (!has_cbs_item && has_trade_item) {
    dt <- dt[element %in% c("import", "export")]
    dt <- merge(
      dt,
      .cbs_trade_item_bridge(),
      by = "item_code_trade",
      all = FALSE,
      sort = FALSE
    )
    if (has_unit) {
      dt[,
        value := data.table::fifelse(unit == "1000 An", value * 1000, value)
      ]
      dt[, unit := data.table::fifelse(unit == "1000 An", "An", unit)]
    }
  }
  if (nrow(dt) == 0L) {
    return(list(data = tibble::as_tibble(dt), has_unit = has_unit))
  }

  dt <- .cbs_bilat_collapse_pairs(dt, has_unit, options)
  list(data = tibble::as_tibble(dt), has_unit = has_unit)
}

.cbs_bilat_ensure_partner <- function(df) {
  if (rlang::has_name(df, "partner_polity_code")) {
    return(df)
  }
  legacy_partner <- intersect(
    c("area_code_partner", "area_code_p"),
    names(df)
  )
  if (length(legacy_partner) == 0L) {
    cli::cli_abort(c(
      "Mirror reconciliation requires {.field partner_polity_code} in {.arg bilateral_trade}.",
      "i" = "Supply a bilateral trade table keyed on {.field polity_code} and {.field partner_polity_code}."
    ))
  }
  pcol <- legacy_partner[[1L]]
  out <- tibble::as_tibble(df)
  if (nrow(out) == 0L) {
    out[["partner_polity_code"]] <- character(0L)
    return(out)
  }
  pvals <- out[[pcol]]
  partner_pol <- rep(NA_character_, nrow(out))
  known <- which(!is.na(pvals))
  if (length(known) > 0L) {
    key_tbl <- tibble::tibble(
      year = out[["year"]][known],
      ..whep_partner = pvals[known]
    )
    resolved <- .ensure_polity_key(
      key_tbl,
      year_col = "year",
      polity_col = "partner_polity_code",
      area_col = "..whep_partner"
    )
    partner_pol[known] <- resolved[["partner_polity_code"]]
  }
  out[["partner_polity_code"]] <- partner_pol
  out
}

.cbs_bilat_collapse_pairs <- function(dt, has_unit, options) {
  pair_keys <- c(
    "year",
    "item_cbs_code",
    if (has_unit) "unit",
    "polity_code",
    "partner_polity_code",
    "element"
  )
  if (anyDuplicated(dt, by = pair_keys) == 0L) {
    return(dt)
  }
  if (!is.null(options$sd_col)) {
    cli::cli_abort(c(
      "Duplicate bilateral trade keys cannot be collapsed when {.arg options$sd_col} is supplied.",
      "i" = "Aggregate duplicate ({.field {pair_keys}}) rows before mirror reconciliation."
    ))
  }
  flag_col <- options$flag_col
  if (is.null(flag_col)) {
    if (rlang::has_name(dt, "fao_flag")) {
      flag_col <- "fao_flag"
    } else if (rlang::has_name(dt, "flag")) {
      flag_col <- "flag"
    }
  }
  out <- dt[, .(value = sum(value, na.rm = TRUE)), by = pair_keys]
  if (!is.null(flag_col) && rlang::has_name(dt, flag_col)) {
    flag_src <- data.table::copy(dt[,
      c(pair_keys, flag_col),
      with = FALSE
    ])
    if (flag_col != "fao_flag") {
      data.table::setnames(flag_src, flag_col, "fao_flag")
    }
    out <- .add_folded_fao_flags(
      out,
      flag_src,
      pair_keys,
      unflagged = "blocks"
    )
    out <- data.table::as.data.table(out)
    if (flag_col != "fao_flag") {
      data.table::setnames(out, "fao_flag", flag_col)
    }
  }
  out
}

.cbs_bilat_agg_reconciled <- function(
  reconciled,
  has_unit,
  closure,
  include_uncertainty
) {
  agg_keys <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    if (has_unit) "unit",
    "element"
  )
  block_keys <- c("year", "item_cbs_code", if (has_unit) "unit")

  n_rec <- nrow(reconciled)
  if (n_rec == 0L) {
    empty_out <- .cbs_bilat_empty_output(has_unit, reconciled)
    if (include_uncertainty) {
      attr(empty_out, "bilateral_reconciled") <- reconciled
    }
    return(empty_out)
  }

  agg_key_df <- structure(
    as.list(reconciled)[agg_keys],
    class = "data.frame",
    row.names = c(NA_integer_, -n_rec)
  )
  gid <- vctrs::vec_group_id(agg_key_df)
  ng <- attr(gid, "n")
  attributes(gid) <- NULL

  u_loc <- integer(ng)
  u_loc[rev(gid)] <- seq.int(n_rec, 1L, by = -1L)

  v_num <- as.double(.subset2(reconciled, "value"))
  val_agg <- .cbs_sum_by_gid_exact(v_num, gid, ng, all_na_as_na = TRUE)

  mc <- .subset2(reconciled, "mirror_conflict")
  mc_pos <- which(!is.na(mc) & mc)
  mc_cnt <- if (length(mc_pos) > 0L) {
    as.integer(tabulate(gid[mc_pos], nbins = ng))
  } else {
    integer(ng)
  }

  agg_list <- lapply(as.list(reconciled)[agg_keys], function(x) x[u_loc])
  agg_list[["value"]] <- val_agg
  agg_list[["source"]] <- rep("trade_mirror_reconciled", ng)
  agg_list[["fao_flag"]] <- rep(NA_character_, ng)
  agg_list[["reconcile_residual"]] <- .subset2(
    reconciled,
    "reconcile_residual"
  )[u_loc]
  agg_list[["mirror_conflicts"]] <- mc_cnt
  agg_list[["method_trade_reconcile"]] <- .subset2(
    reconciled,
    "method_trade_reconcile"
  )[u_loc]
  agg <- whep_carry_access(tibble::new_tibble(agg_list, nrow = ng), reconciled)

  blk_key_df <- structure(
    as.list(reconciled)[block_keys],
    class = "data.frame",
    row.names = c(NA_integer_, -n_rec)
  )
  bid <- vctrs::vec_group_id(blk_key_df)
  nb <- attr(bid, "n")
  attributes(bid) <- NULL

  u_blk <- integer(nb)
  u_blk[rev(bid)] <- seq.int(n_rec, 1L, by = -1L)

  el_v <- .subset2(reconciled, "element")
  flow_pos <- which(.chr_in(el_v, c("export", "import")))
  n_flows <- if (length(flow_pos) > 0L) {
    as.integer(tabulate(bid[flow_pos], nbins = nb))
  } else {
    integer(nb)
  }
  conf_pos <- which(!is.na(mc) & mc & !is.na(el_v) & el_v == "export")
  n_conf <- if (length(conf_pos) > 0L) {
    as.integer(tabulate(bid[conf_pos], nbins = nb))
  } else {
    integer(nb)
  }

  sum_list <- lapply(as.list(reconciled)[block_keys], function(x) x[u_blk])
  sum_list[["n_flows"]] <- n_flows
  sum_list[["n_conflicts"]] <- n_conf
  sum_list[["reconcile_residual"]] <- .subset2(
    reconciled,
    "reconcile_residual"
  )[u_blk]
  sum_list[["closure"]] <- rep(closure, nb)
  sum_list[["method_trade_reconcile"]] <- .subset2(
    reconciled,
    "method_trade_reconcile"
  )[u_blk]
  summary_tbl <- whep_carry_access(
    tibble::new_tibble(sum_list, nrow = nb),
    reconciled
  )

  attr(agg, "trade_mirror_summary") <- summary_tbl
  if (include_uncertainty) {
    attr(agg, "bilateral_reconciled") <- reconciled
  }
  agg
}

.cbs_sum_by_gid_exact <- function(v, gid, ng, all_na_as_na = FALSE) {
  ok_idx <- which(!is.na(v))
  if (length(ok_idx) == 0L) {
    return(rep(if (isTRUE(all_na_as_na)) NA_real_ else 0, ng))
  }
  g_ok <- gid[ok_idx]
  v_ok <- v[ok_idx]
  cnt <- tabulate(g_ok, nbins = ng)
  s <- if (isTRUE(all_na_as_na)) rep(NA_real_, ng) else numeric(ng)
  c_of <- cnt[g_ok]
  m1 <- c_of == 1L
  if (any(m1)) {
    s[g_ok[m1]] <- v_ok[m1]
  }
  u2 <- which(cnt == 2L)
  if (length(u2) > 0L) {
    m2 <- c_of == 2L
    g2 <- g_ok[m2]
    v2 <- v_ok[m2]
    n2 <- length(g2)
    p1 <- integer(ng)
    p2 <- integer(ng)
    p2[g2] <- seq_len(n2)
    p1[rev(g2)] <- seq.int(n2, 1L, by = -1L)
    s[u2] <- v2[p1[u2]] + v2[p2[u2]]
  }
  u3 <- which(cnt >= 3L)
  if (length(u3) > 0L) {
    m3 <- c_of >= 3L
    g3 <- g_ok[m3]
    v3 <- v_ok[m3]
    lut <- integer(ng)
    lut[u3] <- seq_along(u3)
    f3 <- structure(
      lut[g3],
      levels = as.character(seq_along(u3)),
      class = "factor"
    )
    s[u3] <- vapply(
      split.default(v3, f3),
      base::sum,
      numeric(1L),
      USE.NAMES = FALSE
    )
  }
  s
}

.cbs_bilat_empty_output <- function(has_unit, ...) {
  cols <- list(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer()
  )
  if (has_unit) {
    cols[["unit"]] <- character()
  }
  cols[["element"]] <- character()
  cols[["value"]] <- numeric()
  cols[["source"]] <- character()
  cols[["fao_flag"]] <- character()
  cols[["reconcile_residual"]] <- numeric()
  cols[["mirror_conflicts"]] <- integer()
  cols[["method_trade_reconcile"]] <- character()
  out <- tibble::new_tibble(cols, nrow = 0L)

  sum_cols <- list(year = integer(), item_cbs_code = integer())
  if (has_unit) {
    sum_cols[["unit"]] <- character()
  }
  sum_cols[["n_flows"]] <- integer()
  sum_cols[["n_conflicts"]] <- integer()
  sum_cols[["reconcile_residual"]] <- numeric()
  sum_cols[["closure"]] <- character()
  sum_cols[["method_trade_reconcile"]] <- character()
  attr(out, "trade_mirror_summary") <- whep_carry_access(
    tibble::new_tibble(sum_cols, nrow = 0L),
    ...
  )
  whep_carry_access(out, ...)
}

# Aggregate fao_trade (which uses item_code_trade) to CBS item codes.
# Returns a data.table keyed on native `(year, polity_code, item_cbs_code,
# element, unit)` (or legacy `area_code` when `polity_code` is absent).
# When `reconcile_mirror = TRUE`, runs Policy 9 Ten-Cate / Stone-Byron
# bilateral mirror reconciliation via `.cbs_reconcile_bilateral_trade()`.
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
.aggregate_fao_trade_to_cbs <- function(
  fao_trade,
  reconcile_mirror = FALSE,
  closure = c("discrepancy", "exact"),
  options = list()
) {
  if (!rlang::is_bool(reconcile_mirror)) {
    cli::cli_abort("{.arg reconcile_mirror} must be `TRUE` or `FALSE`.")
  }
  if (reconcile_mirror) {
    rec <- .cbs_reconcile_bilateral_trade(
      bilateral_trade = fao_trade,
      closure = closure,
      options = options
    )
    out <- data.table::as.data.table(rec)
    data.table::setattr(
      out,
      "trade_mirror_summary",
      attr(rec, "trade_mirror_summary")
    )
    return(out)
  }

  trade_bridge <- .cbs_trade_item_bridge()
  fao_dt <- if (data.table::is.data.table(fao_trade)) {
    fao_trade
  } else {
    data.table::setDT(as.list(fao_trade))
  }
  keep_el <- which(.chr_in(fao_dt[["element"]], c("import", "export")))
  dt <- fao_dt[keep_el]
  if (anyDuplicated(trade_bridge[["item_code_trade"]]) == 0L) {
    m_idx <- match(
      as.double(dt[["item_code_trade"]]),
      as.double(trade_bridge[["item_code_trade"]])
    )
    ok <- !is.na(m_idx)
    if (!all(ok)) {
      dt <- dt[which(ok)]
      m_idx <- m_idx[ok]
    }
    data.table::set(
      dt,
      j = "item_cbs_code",
      value = trade_bridge[["item_cbs_code"]][m_idx]
    )
  } else {
    dt <- merge(
      dt,
      trade_bridge,
      by = "item_code_trade",
      all = FALSE,
      sort = FALSE
    )
  }
  u_v <- dt[["unit"]]
  is_kan <- !is.na(u_v) & u_v == "1000 An"
  if (any(is_kan)) {
    val_v <- as.double(dt[["value"]])
    val_v[is_kan] <- val_v[is_kan] * 1000
    data.table::set(dt, j = "value", value = val_v)
    u_v[is_kan] <- "An"
    data.table::set(dt, j = "unit", value = u_v)
  }
  data.table::set(dt, j = "source", value = rep("FAOSTAT_trade", nrow(dt)))
  out <- .sum_trade_provenance(dt, c(.cbs_trade_keys(dt), "unit")) |>
    data.table::as.data.table()
  whep_carry_access(out, fao_trade)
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
  out <- .drop_non_mass_rows(trade, source_label) |>
    .sum_trade_provenance() |>
    data.table::as.data.table()
  whep_carry_access(out, trade)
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
  dt <- if (data.table::is.data.table(df)) {
    df
  } else {
    data.table::as.data.table(df)
  }
  if (!rlang::has_name(dt, "unit")) {
    cli::cli_abort(c(
      "The {.val {source_label}} record has no {.field unit} column.",
      "i" = "A frame summed on {.field value} must carry the unit of the \\
             quantity it sums."
    ))
  }
  is_mass <- dt$unit %in% .mass_trade_units()
  if (all(is_mass)) {
    return(dt)
  }
  non_mass <- dt[!is_mass]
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
  dt[is_mass]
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
      data.table::fifelse(
        element == "Export quantity",
        "export",
        NA_character_
      )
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

  raw_chr <- as.character(iso3c)
  u_raw <- unique(raw_chr)
  q_iso <- toupper(trimws(u_raw))[data.table::chmatch(raw_chr, u_raw)]
  q_yr <- as.numeric(year)
  key_df <- structure(
    list(iso = q_iso, yr = q_yr),
    class = "data.frame",
    row.names = c(NA_integer_, -n)
  )
  grp <- vctrs::vec_group_id(key_df)
  nu <- attr(grp, "n")
  attributes(grp) <- NULL
  u_loc <- integer(nu)
  u_loc[rev(grp)] <- seq.int(n, 1L, by = -1L)
  u_iso <- q_iso[u_loc]
  u_yr <- q_yr[u_loc]

  valid_u <- which(!is.na(u_iso) & !is.na(u_yr))
  hit_u <- rep(NA_integer_, nu)
  p_ok <- which(!is.na(pstart) & !is.na(jend))
  if (length(valid_u) > 0L && length(p_ok) > 0L) {
    p_dt <- data.table::setDT(list(
      .iso = iso[p_ok],
      .s = pstart[p_ok],
      .e = jend[p_ok],
      .pr = p_ok
    ))
    q_dt <- data.table::setDT(list(
      .iso = u_iso[valid_u],
      .yr = u_yr[valid_u],
      .uid = valid_u
    ))
    m <- p_dt[
      q_dt,
      on = c(".iso == .iso", ".s <= .yr", ".e > .yr"),
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    if (nrow(m) > 0L) {
      data.table::setorderv(m, c(".uid", ".pr"))
      m <- unique(m, by = ".uid")
      hit_u[m[[".uid"]]] <- m[[".pr"]]
    }
  }

  hit_idx <- hit_u[grp]
  list(
    polity_code = codes[hit_idx],
    polity_name = pnames[hit_idx]
  )
}

# Historical trade reader for the frozen `historical-trade-exports` and
# `historical-trade-imports` pins (20260325T121518Z-d548c /
# 20260325T121523Z-72a63). See `?whep_inputs` (section "Historical trade pins")
# and whep#1329 for the verified multi-source composition, verified upstream
# compilation defects (Spanish decimal-comma stripping behind whep#1117,
# stacked with an unverified upstream unit on USA item 831 behind whep#1085,
# plus pre-1900 USA ASCN/statab + HSCT_1910 double-summing), and the
# unverified external assembly script.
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

  dt <- dt[!is.na(polity_code)]
  out <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c(
      "year",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element"
    )
  ]
  out[, unit := "tonnes"]
  # Carry Boundary-1 reporting bucket `area_code` from `.resolve_hist_trade_polities()`
  # for unmigrated historical-trade callers until the final core sweep.
  if ("area_code" %in% names(dt)) {
    k_src <- paste(dt[["year"]], dt[["polity_code"]], sep = "\r")
    k_out <- paste(out[["year"]], out[["polity_code"]], sep = "\r")
    idx <- data.table::chmatch(k_out, k_src)
    data.table::set(out, j = "area_code", value = dt[["area_code"]][idx])
  }
  # Pin the row order, for the reason `.extract_fao()` does: the two pins are
  # read through arrow's multi-threaded scanner and the `by=` aggregation above
  # emits groups in order of first appearance, so this table came back in a
  # session-dependent order -- 2 distinct orders over 7 sessions on the real
  # pins at 1950-1965, same 45,871 rows and same values each time (whep#420).
  # The `by=` key is unique, so the order is total.
  data.table::setorderv(
    out,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "item_cbs",
      "element"
    )
  )
  col_ord <- intersect(
    c(
      "year",
      "area_code",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "value",
      "unit"
    ),
    names(out)
  )
  data.table::setcolorder(out, col_ord)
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
  geo_col <- .cbs_active_geo_col(fao_trade)
  dt <- .hist_trade_mass_rows(fao_trade, geo_col)
  if (nrow(dt) == 0L) {
    return(empty)
  }
  dt <- if (geo_col %in% c("polity_code", "reporting_polity_code")) {
    .hist_trade_polity_iso3(dt, geo_col)
  } else {
    .hist_trade_legacy_iso3(dt)
  }
  if (nrow(dt) == 0L) {
    return(empty)
  }
  dt[,
    .(reporter_max = max(value, na.rm = TRUE)),
    by = c("iso3c", "item_code_trade", "element")
  ]
}

# Map native `polity_code` rows directly to reporter ISO3 codes using
# `whep::polity_area_crosswalk` (for FAOSTAT reporting-era codes such as
# `BEC-1885-1966` -> `BWA` and `F215-1961-1964` -> `TZA`) with fallback to
# `whep::polities$iso3_code`.
.hist_trade_polity_iso3 <- function(dt, geo_col) {
  cw <- whep::polity_area_crosswalk
  cw_ok <- !is.na(cw$polity_code) &
    cw$mapping_status != "not_a_reporting_area" &
    !is.na(cw$area_iso3c) &
    nchar(as.character(cw$area_iso3c)) == 3L
  cw_pol <- as.character(cw$polity_code)[cw_ok]
  cw_iso <- toupper(trimws(as.character(cw$area_iso3c)[cw_ok]))

  p <- whep::polities
  p_pol <- as.character(.subset2(p, "polity_code"))
  p_iso <- toupper(trimws(as.character(.subset2(p, "iso3_code"))))
  p_ok <- !is.na(p_pol) & !is.na(p_iso) & nchar(p_iso) == 3L
  p_pol <- p_pol[p_ok]
  p_iso <- p_iso[p_ok]

  pol_vec <- as.character(.subset2(dt, geo_col))
  iso_vec <- cw_iso[match(pol_vec, cw_pol)]
  miss <- is.na(iso_vec)
  if (any(miss)) {
    iso_vec[miss] <- p_iso[match(pol_vec[miss], p_pol)]
  }
  keep <- !is.na(iso_vec) & nzchar(iso_vec)
  if (!any(keep)) {
    return(data.table::data.table(
      iso3c = character(),
      item_code_trade = integer(),
      element = character(),
      value = numeric()
    ))
  }
  data.table::data.table(
    iso3c = iso_vec[keep],
    item_code_trade = .subset2(dt, "item_code_trade")[keep],
    element = .subset2(dt, "element")[keep],
    value = .subset2(dt, "value")[keep]
  )
}

# Legacy Boundary-1 ISO3 bridge for unmigrated `area_code`-only trade tables.
.hist_trade_legacy_iso3 <- function(dt) {
  dt <- dt[,
    c("area_code", "year", "item_code_trade", "element", "value"),
    with = FALSE
  ]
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
  merge(
    dt,
    bridge,
    by = c("area_code", "year"),
    sort = FALSE,
    allow.cartesian = TRUE
  )
}

# The FAOSTAT trade rows either bound may use: import and export flows carried
# in a mass unit. A head count in `An` / `1000 An` is not a mass and cannot
# bound a tonnage (whep#865).
.hist_trade_mass_rows <- function(fao_trade, extra_cols = character()) {
  needed <- c("item_code_trade", "element", "unit", "value", "year", extra_cols)
  if (!all(needed %in% names(fao_trade))) {
    cli::cli_abort(c(
      "{.arg fao_trade} is missing {.field {setdiff(needed, names(fao_trade))}}.",
      "i" = "The historical trade screen bounds a tonnage with a tonnage."
    ))
  }
  keep <- which(
    .chr_in(.subset2(fao_trade, "unit"), .mass_trade_units()) &
      .chr_in(.subset2(fao_trade, "element"), c("import", "export"))
  )
  data.table::setDT(
    lapply(as.list(fao_trade)[needed], function(x) x[keep])
  )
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
# So the pin is wrong at the producer and has to be fixed there (whep#1329
# verified that whep#1117 comes from Spanish decimal-comma stripping on 4,316
# USA FAOdataset rows plus 748 Mitchell rows, and whep#1085 stacks that comma
# stripping onto an unverified upstream unit in USA "Tobacco." = 11513,6; the
# original assembly script for `total_exports.csv` / `total_imports.csv`
# remains unverified external lineage -- see `?whep_inputs`). This screen only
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
  bnd <- .cbs_trade_resolve_boundary(cbs, fao_trade_cbs)
  cbs_in <- bnd$cbs
  trade_in <- bnd$trade
  geo_col <- bnd$geo_col
  has_area <- rlang::has_name(cbs_in, "area")
  carry_col <- if (bnd$drop_temp_polity) "area_code" else NULL

  candidates <- if (method == "none") {
    .cbs_trade_empty_candidates(cbs_in, geo_col, carry_col = carry_col)
  } else {
    .cbs_trade_only_candidates(
      cbs_in,
      trade_in,
      years,
      geo_col = geo_col,
      carry_col = carry_col
    ) |>
      .cbs_recovery_net_exports(method)
  }

  out_cols <- c(
    "year",
    if (!bnd$drop_temp_polity) geo_col,
    carry_col,
    "item_cbs_code",
    "element",
    if (has_area) "area",
    "item_cbs",
    "value",
    "source",
    "fao_flag"
  )

  n_c <- nrow(candidates)
  if (n_c == 0L) {
    empty_l <- lapply(
      as.list(candidates)[setdiff(
        out_cols,
        c("element", "value", "source", "fao_flag")
      )],
      function(x) x[0L]
    )
    empty_l[["element"]] <- character(0L)
    empty_l[["value"]] <- numeric(0L)
    empty_l[["source"]] <- character(0L)
    empty_l[["fao_flag"]] <- character(0L)
    return(whep_carry_access(
      tibble::new_tibble(empty_l[out_cols], nrow = 0L),
      cbs,
      fao_trade_cbs
    ))
  }
  imp_v <- as.double(.subset2(candidates, "import"))
  exp_v <- as.double(.subset2(candidates, "export"))
  val2 <- double(2L * n_c)
  val2[seq.int(1L, 2L * n_c, by = 2L)] <- imp_v
  val2[seq.int(2L, 2L * n_c, by = 2L)] <- exp_v
  keep_p <- which(!is.na(val2) & val2 > 0)
  n_p <- length(keep_p)
  if (n_p == 0L) {
    empty_l <- lapply(
      as.list(candidates)[setdiff(
        out_cols,
        c("element", "value", "source", "fao_flag")
      )],
      function(x) x[0L]
    )
    empty_l[["element"]] <- character(0L)
    empty_l[["value"]] <- numeric(0L)
    empty_l[["source"]] <- character(0L)
    empty_l[["fao_flag"]] <- character(0L)
    return(whep_carry_access(
      tibble::new_tibble(empty_l[out_cols], nrow = 0L),
      cbs,
      fao_trade_cbs
    ))
  }
  row_i <- (keep_p + 1L) %/% 2L
  is_imp_p <- (keep_p %% 2L) == 1L
  cand_keep <- setdiff(names(candidates), c("import", "export"))
  piv_list <- lapply(as.list(candidates)[cand_keep], function(x) x[row_i])
  piv_list[["element"]] <- data.table::fifelse(is_imp_p, "import", "export")
  piv_list[["value"]] <- val2[keep_p]
  piv_tbl <- tibble::new_tibble(piv_list, nrow = n_p)
  out_tbl <- .cbs_recovery_provenance(piv_tbl, trade_in, geo_col = geo_col)
  whep_carry_access(
    tibble::new_tibble(as.list(out_tbl)[out_cols], nrow = nrow(out_tbl)),
    cbs,
    fao_trade_cbs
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
# Each candidate key is unique in the record, which
# `.abort_if_trade_key_duplicated()` has already enforced.
.cbs_recovery_provenance <- function(
  rows,
  fao_trade_cbs,
  geo_col = .cbs_active_geo_col(rows)
) {
  n_rows <- nrow(rows)
  if (n_rows == 0L) {
    out <- if (data.table::is.data.table(rows)) {
      tibble::as_tibble(data.table::copy(rows))
    } else {
      tibble::as_tibble(rows)
    }
    out[["source"]] <- character(0L)
    out[["fao_flag"]] <- character(0L)
    return(out)
  }
  keys <- c("year", geo_col, "item_cbs_code", "element")
  tr_keys <- data.table::setDT(as.list(fao_trade_cbs)[keys])
  rows_keys <- data.table::setDT(as.list(rows)[keys])
  idx <- tr_keys[rows_keys, on = keys, which = TRUE]
  if (length(idx) != n_rows) {
    cli::cli_abort(c(
      "Crosswalked trade is not unique per {.val {keys}}.",
      "i" = "Aggregate the trade record before recovering CBS rows."
    ))
  }
  rec_val <- .subset2(fao_trade_cbs, "value")[idx]
  tr_src <- .as_chr_col(fao_trade_cbs, "source")
  tr_flg <- .as_chr_col(fao_trade_cbs, "fao_flag")
  rec_src <- if (is.null(tr_src)) {
    rep(NA_character_, n_rows)
  } else {
    tr_src[idx]
  }
  rec_flg <- if (is.null(tr_flg)) {
    rep(NA_character_, n_rows)
  } else {
    tr_flg[idx]
  }
  changed <- .subset2(rows, "value") != rec_val
  out <- if (data.table::is.data.table(rows)) {
    tibble::as_tibble(data.table::copy(rows))
  } else {
    rows
  }
  out[["source"]] <- data.table::fifelse(
    changed,
    .capped_source_label(rec_src),
    rec_src
  )
  out[["fao_flag"]] <- data.table::fifelse(changed, NA_character_, rec_flg)
  out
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

.cbs_trade_empty_candidates <- function(cbs, geo_col, carry_col = NULL) {
  geo_proto <- if (rlang::has_name(cbs, geo_col)) {
    .subset2(cbs, geo_col)[0L]
  } else {
    character()
  }
  cols <- list(year = numeric())
  cols[[geo_col]] <- geo_proto
  if (!is.null(carry_col) && rlang::has_name(cbs, carry_col)) {
    cols[[carry_col]] <- .subset2(cbs, carry_col)[0L]
  }
  cols[["item_cbs_code"]] <- numeric()
  if (rlang::has_name(cbs, "area")) {
    cols[["area"]] <- character()
  }
  cols[["item_cbs"]] <- character()
  cols[["import"]] <- numeric()
  cols[["export"]] <- numeric()
  tibble::new_tibble(cols, nrow = 0L)
}

# The (year, polity, item) keys the trade record carries and the CBS does not,
# restricted as documented above and labelled from the CBS itself.
.cbs_trade_only_candidates <- function(
  cbs,
  fao_trade_cbs,
  years,
  geo_col = .cbs_active_geo_col(cbs),
  carry_col = NULL
) {
  empty <- .cbs_trade_empty_candidates(cbs, geo_col, carry_col = carry_col)
  if (is.null(fao_trade_cbs) || nrow(fao_trade_cbs) == 0L) {
    return(empty)
  }

  trade_dt <- if (data.table::is.data.table(fao_trade_cbs)) {
    fao_trade_cbs
  } else {
    data.table::setDT(as.list(fao_trade_cbs))
  }
  keep_tr <- which(
    trade_dt[["year"]] %in%
      years &
      .chr_in(trade_dt[["element"]], c("import", "export")) &
      !(trade_dt[["item_cbs_code"]] %in% .live_animal_cbs_codes())
  )
  trade <- trade_dt[keep_tr]
  key3 <- c("year", geo_col, "item_cbs_code")
  covered <- unique(data.table::setDT(stats::setNames(
    list(
      .subset2(cbs, "year"),
      .subset2(cbs, geo_col),
      .subset2(cbs, "item_cbs_code")
    ),
    key3
  )))
  trade <- trade[!covered, on = key3]
  trade <- .drop_off_window_trade(trade)
  if (nrow(trade) == 0L) {
    return(empty)
  }

  .abort_if_trade_key_duplicated(trade, geo_col = geo_col)
  cast_formula <- stats::as.formula(
    paste("year +", geo_col, "+ item_cbs_code ~ element")
  )
  wide_tr <- data.table::dcast(
    trade,
    cast_formula,
    value.var = "value",
    fill = 0
  )
  for (col in c("import", "export")) {
    if (!(col %in% names(wide_tr))) {
      data.table::set(wide_tr, j = col, value = numeric(nrow(wide_tr)))
    }
  }
  .label_recovered_rows(
    .cbs_dt_to_tibble(wide_tr),
    cbs,
    geo_col = geo_col,
    carry_col = carry_col,
    covered_keys = covered
  )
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
  if (method == "none") {
    return(candidates[0L, , drop = FALSE])
  }
  if (method == "net_import") {
    imp_v <- .subset2(candidates, "import")
    exp_v <- .subset2(candidates, "export")
    keep <- which(!is.na(imp_v) & !is.na(exp_v) & imp_v > exp_v)
    return(candidates[keep, , drop = FALSE])
  }
  residual <- if (method == "byproduct_residual") {
    .subset2(candidates, "item_cbs_code") %in% .cbs_residual_byproducts()
  } else {
    rep(FALSE, nrow(candidates))
  }
  imp_v <- .subset2(candidates, "import")
  keep <- which((!is.na(imp_v) & imp_v > 0) | residual)
  out <- candidates[keep, , drop = FALSE]
  res_k <- residual[keep]
  imp_k <- .subset2(out, "import")
  exp_k <- .subset2(out, "export")
  excess <- pmax(exp_k - imp_k, 0)
  .report_recovery_excess(excess, res_k)
  out[["export"]] <- data.table::fifelse(res_k, exp_k, pmin(exp_k, imp_k))
  out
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

# Resolve a `polity_code`-native table onto a minimal `(area_code, year)` view
# for Boundary-1 FAOSTAT reporting-window checks (Policy 11, whep#884). Every
# `polity_code` in `.polity_crosswalk(include_unmapped = FALSE)` maps to a
# single FAOSTAT `area_code`, so frames lacking `area_code` stay guarded without
# carrying legacy columns downstream.
.cbs_off_window_frame <- function(dt) {
  if (
    is.null(dt) ||
      nrow(dt) == 0L ||
      rlang::has_name(dt, "area_code") ||
      !rlang::has_name(dt, "year")
  ) {
    return(dt)
  }
  pol_col <- if (rlang::has_name(dt, "polity_code")) {
    "polity_code"
  } else if (rlang::has_name(dt, "reporting_polity_code")) {
    "reporting_polity_code"
  } else {
    NULL
  }
  if (is.null(pol_col)) {
    return(dt)
  }
  cw <- .polity_crosswalk(include_unmapped = FALSE)
  if (!all(c("polity_code", "area_code") %in% names(cw))) {
    return(dt)
  }
  cw_pol <- .subset2(cw, "polity_code")
  cw_area <- .subset2(cw, "area_code")
  valid <- !is.na(cw_pol) & !is.na(cw_area)
  cw_pol <- as.character(cw_pol[valid])
  cw_area <- as.integer(cw_area[valid])
  first <- !duplicated(cw_pol)
  idx <- data.table::chmatch(
    as.character(.subset2(dt, pol_col)),
    cw_pol[first]
  )
  data.table::data.table(
    area_code = cw_area[first][idx],
    year = as.integer(.subset2(dt, "year"))
  )
}

# Trade rows whose `(area_code, year)` the area vocabulary does not report
# cannot become CBS rows: the territory already reports under another code in
# those years, so a created row duplicates it instead of filling a gap. Dropped
# with the tonnage named, because the alternative -- harmonising the source onto
# the vocabulary WHEP's CBS uses -- is a science decision (whep#884), not
# something this step may take silently.
.drop_off_window_trade <- function(trade) {
  checked <- .cbs_off_window_frame(trade)
  keys <- .off_window_area_keys(checked)
  if (nrow(keys) == 0L) {
    return(trade)
  }
  chk_area <- as.integer(.subset2(checked, "area_code"))
  chk_yr <- as.integer(.subset2(checked, "year"))
  chk_key <- paste(chk_area, chk_yr, sep = "\r")
  drop_key <- paste(
    .subset2(keys, "area_code"),
    .subset2(keys, "year"),
    sep = "\r"
  )
  drop_mask <- !is.na(chk_area) &
    !is.na(chk_yr) &
    !is.na(data.table::chmatch(chk_key, drop_key))
  keep_i <- which(!drop_mask)
  keep <- if (data.table::is.data.table(trade)) {
    trade[keep_i]
  } else {
    trade[keep_i, , drop = FALSE]
  }
  keep <- whep_carry_access(keep, trade)
  dropped <- nrow(trade) - nrow(keep)
  tonnes <- round(
    sum(trade$value, na.rm = TRUE) - sum(keep$value, na.rm = TRUE)
  )
  areas <- sort(unique(.subset2(keys, "area_code")))
  area_list <- paste(areas, collapse = ", ")
  cli::cli_alert_info(
    "Not recovering {dropped} trade row{?s} ({tonnes} t) in \\
     area{?s} {area_list}: no reporting area lands on \\
     {cli::qty(length(areas))}{?it/them} in those years, so a created row \\
     would duplicate the territory that does (whep#884)."
  )
  keep
}

.cbs_align_to_polity_col <- function(df) {
  if (!rlang::has_name(df, "year")) {
    return(NULL)
  }
  if (rlang::has_name(df, "polity_code")) {
    return(df)
  }
  if (rlang::has_name(df, "reporting_polity_code")) {
    out <- tibble::as_tibble(df)
    out[["polity_code"]] <- as.character(out[["reporting_polity_code"]])
    return(out)
  }
  if (rlang::has_name(df, "area_code")) {
    return(.ensure_polity_key(df))
  }
  NULL
}

# Report constituent trade rows whose `(year, polity_code)` is absent from `cbs`
# while a `polity_containment` container polity is present in `cbs` (Policy 12,
# whep#884). Records whether the year lies strictly before `end_year` so
# inclusive container end-years such as BLX-1850-1999 in 1999 remain visible.
# Diagnostic only: folding legacy net-product-weight FishStat rows into
# live-weight fish CBS waits on whep#1616 and whep#1617 (PR #1665).
.cbs_trade_union_mismatches <- function(
  trade,
  cbs,
  containment = whep::polity_containment
) {
  empty <- whep_carry_access(
    tibble::tibble(
      member_polity = character(),
      container_polity = character(),
      in_half_open = logical(),
      year_min = integer(),
      year_max = integer(),
      n_years = integer(),
      n_rows = integer(),
      import_tonnes = numeric(),
      export_tonnes = numeric(),
      total_tonnes = numeric()
    ),
    trade,
    cbs
  )
  if (
    is.null(trade) ||
      is.null(cbs) ||
      nrow(trade) == 0L ||
      nrow(cbs) == 0L ||
      is.null(containment) ||
      nrow(containment) == 0L
  ) {
    return(empty)
  }
  if (!all(c("element", "value") %in% names(trade))) {
    return(empty)
  }

  tr_pol <- .cbs_align_to_polity_col(trade)
  cbs_pol <- .cbs_align_to_polity_col(cbs)
  if (is.null(tr_pol) || is.null(cbs_pol)) {
    return(empty)
  }

  tr_dt <- data.table::data.table(
    year = as.integer(.subset2(tr_pol, "year")),
    polity_code = as.character(.subset2(tr_pol, "polity_code")),
    element = as.character(.subset2(tr_pol, "element")),
    value = as.numeric(.subset2(tr_pol, "value"))
  )
  tr_dt <- tr_dt[
    !is.na(tr_dt[["year"]]) &
      !is.na(tr_dt[["polity_code"]]) &
      tr_dt[["element"]] %in% c("import", "export")
  ]
  if (nrow(tr_dt) == 0L) {
    return(empty)
  }

  cbs_py <- unique(data.table::data.table(
    year = as.integer(.subset2(cbs_pol, "year")),
    polity_code = as.character(.subset2(cbs_pol, "polity_code"))
  ))
  cbs_py <- cbs_py[
    !is.na(cbs_py[["year"]]) & !is.na(cbs_py[["polity_code"]])
  ]
  if (nrow(cbs_py) == 0L) {
    return(empty)
  }

  cbs_key <- paste(cbs_py[["year"]], cbs_py[["polity_code"]], sep = "\r")
  tr_key <- paste(tr_dt[["year"]], tr_dt[["polity_code"]], sep = "\r")
  orphan <- tr_dt[is.na(data.table::chmatch(tr_key, cbs_key))]
  if (nrow(orphan) == 0L) {
    return(empty)
  }

  edges <- data.table::setDT(list(
    member_polity = as.character(.subset2(containment, "member_code")),
    container_polity = as.character(.subset2(containment, "container_code")),
    start_year = as.integer(.subset2(containment, "start_year")),
    end_year = as.integer(.subset2(containment, "end_year"))
  ))
  edges <- edges[
    !is.na(edges[["member_polity"]]) &
      !is.na(edges[["container_polity"]]) &
      !is.na(edges[["start_year"]]) &
      !is.na(edges[["end_year"]])
  ]
  if (nrow(edges) == 0L) {
    return(empty)
  }

  orphan_py <- unique(orphan[, c("year", "polity_code"), with = FALSE])
  data.table::setnames(orphan_py, "polity_code", "member_polity")
  matched <- merge(
    orphan_py,
    edges,
    by = "member_polity",
    all = FALSE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  yr_m <- matched[["year"]]
  in_span <- yr_m >= matched[["start_year"]] & yr_m <= matched[["end_year"]]
  matched <- matched[which(in_span)]
  if (nrow(matched) == 0L) {
    return(empty)
  }
  ck <- paste(matched[["year"]], matched[["container_polity"]], sep = "\r")
  in_cbs <- !is.na(data.table::chmatch(ck, cbs_key))
  matched <- matched[which(in_cbs)]
  if (nrow(matched) == 0L) {
    return(empty)
  }
  data.table::set(
    matched,
    j = "in_half_open",
    value = matched[["year"]] < matched[["end_year"]]
  )
  matched <- unique(
    matched[,
      c("year", "member_polity", "container_polity", "in_half_open"),
      with = FALSE
    ]
  )

  data.table::setnames(orphan, "polity_code", "member_polity")
  joined <- merge(
    orphan,
    matched,
    by = c("year", "member_polity"),
    all = FALSE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  if (nrow(joined) == 0L) {
    return(empty)
  }
  grp_cols <- c("member_polity", "container_polity", "in_half_open")
  nj <- nrow(joined)
  key_df <- structure(
    as.list(joined)[grp_cols],
    class = "data.frame",
    row.names = c(NA_integer_, -nj)
  )
  gid <- vctrs::vec_group_id(key_df)
  ng <- attr(gid, "n")
  attributes(gid) <- NULL
  u_loc <- integer(ng)
  u_loc[rev(gid)] <- seq.int(nj, 1L, by = -1L)

  j_yr <- joined[["year"]]
  j_el <- joined[["element"]]
  j_val <- as.double(joined[["value"]])

  out_dt <- data.table::setDT(
    lapply(as.list(joined)[grp_cols], function(x) x[u_loc])
  )
  yr_dt <- data.table::setDT(list(.g = gid, .y = j_yr))
  yr_agg <- yr_dt[,
    list(
      year_min = min(.SD[[".y"]]),
      year_max = max(.SD[[".y"]]),
      n_years = data.table::uniqueN(.SD[[".y"]])
    ),
    by = ".g"
  ]
  yr_ord <- match(seq_len(ng), yr_agg[[".g"]])
  data.table::set(out_dt, j = "year_min", value = yr_agg[["year_min"]][yr_ord])
  data.table::set(out_dt, j = "year_max", value = yr_agg[["year_max"]][yr_ord])
  data.table::set(out_dt, j = "n_years", value = yr_agg[["n_years"]][yr_ord])
  data.table::set(out_dt, j = "n_rows", value = as.integer(tabulate(gid, ng)))

  imp_v <- data.table::fifelse(j_el == "import", j_val, NA_real_)
  exp_v <- data.table::fifelse(j_el == "export", j_val, NA_real_)
  data.table::set(
    out_dt,
    j = "import_tonnes",
    value = .cbs_sum_by_gid_exact(imp_v, gid, ng)
  )
  data.table::set(
    out_dt,
    j = "export_tonnes",
    value = .cbs_sum_by_gid_exact(exp_v, gid, ng)
  )
  data.table::set(
    out_dt,
    j = "total_tonnes",
    value = .cbs_sum_by_gid_exact(j_val, gid, ng)
  )
  data.table::setorderv(out_dt, "total_tonnes", order = -1L)
  whep_carry_access(.cbs_dt_to_tibble(out_dt), trade, cbs)
}

# One `(year, geo_col, item_cbs_code, element)` per trade row, or the dcast
# below silently sums two records into one created row. The bridge in
# `.aggregate_fao_trade_to_cbs()` already aggregates on exactly this key, so a
# duplicate here means the key stopped being the key -- the shape of whep#164
# and whep#240, and the reason this is an abort and not a warning.
.abort_if_trade_key_duplicated <- function(
  trade,
  geo_col = .cbs_active_geo_col(trade)
) {
  key <- c("year", geo_col, "item_cbs_code", "element")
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

# The `area` label is a property of the `(year, geo_col)` bucket, so it is read
# from the CBS rows of that same bucket -- an inner join, which also enforces
# the "areas the CBS already covers" restriction. The item label is year-free
# and comes from the canonical lookup, so an item the CBS names nowhere (Meat
# Meal, 2112, after 2013, when FAOSTAT's balance for it ends) still gets one.
.label_recovered_rows <- function(
  candidates,
  cbs,
  geo_col = .cbs_active_geo_col(cbs),
  carry_col = NULL,
  covered_keys = NULL
) {
  has_area <- rlang::has_name(cbs, "area")
  has_carry <- !is.null(carry_col) && rlang::has_name(cbs, carry_col)
  if (!has_area && !has_carry && !is.null(covered_keys)) {
    areas <- unique(covered_keys[, c("year", geo_col), with = FALSE])
  } else {
    cols <- c(
      "year",
      geo_col,
      if (has_carry) carry_col,
      if (has_area) "area"
    )
    areas <- unique(data.table::setDT(as.list(cbs)[cols]))
    if (has_area) {
      .abort_if_area_label_ambiguous(areas, geo_col = geo_col)
    }
    if (has_carry && anyDuplicated(areas, by = c("year", geo_col)) > 0L) {
      areas <- unique(areas, by = c("year", geo_col))
    }
  }

  hit <- .cbs_match_key_rows(areas, candidates, c("year", geo_col))
  ok <- which(!is.na(hit))
  out <- candidates[ok, , drop = FALSE]
  extra <- setdiff(names(areas), c("year", geo_col))
  for (col in extra) {
    out[[col]] <- areas[[col]][hit[ok]]
  }
  add_item_cbs_name(out, name_column = "item_cbs")
}

# One territorial bucket must carry one `area` label in a given year (whep#563).
.abort_if_area_label_ambiguous <- function(
  areas,
  geo_col = .cbs_active_geo_col(areas)
) {
  areas_dt <- if (data.table::is.data.table(areas)) {
    areas
  } else {
    data.table::as.data.table(areas)
  }
  key_cols <- c("year", geo_col)
  if (anyDuplicated(areas_dt, by = key_cols) > 0L) {
    n_ambig <- sum(
      duplicated(areas_dt, by = key_cols) &
        !duplicated(areas_dt, by = key_cols, fromLast = TRUE)
    )
    cli::cli_abort(c(
      "{n_ambig} (year, {geo_col}) bucket{?s} carr{?ies/y} more than \\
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
  .abort_if_off_window_areas(
    .cbs_off_window_frame(recovered),
    what = "CBS row"
  )
  geo_col <- .cbs_active_geo_col(recovered)
  areas <- length(unique(.subset2(recovered, geo_col)))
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
  # `rbindlist()` accepts data.frames/tibbles directly, avoiding a full
  # 10M-row `as.data.table(cbs)` copy before binding (whep#777).
  data.table::rbindlist(
    list(
      cbs,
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
  proto <- stats::setNames(
    lapply(absent, function(col) .subset2(frame, col)[0L]),
    absent
  ) |>
    tibble::as_tibble()
  ensure_columns(recovered, proto)
}

# The source lookup is frozen before the recovered rows exist, so their
# provenance has to be appended or every recovered element ships `source = NA`.
# Their keys are absent from the CBS by construction, so the lookup stays
# unique on its key.
.add_recovered_sources <- function(src_lookup, recovered) {
  if (nrow(recovered) == 0L) {
    return(src_lookup)
  }
  geo_col <- .cbs_active_geo_col(src_lookup)
  by_cols <- c("year", geo_col, "item_cbs_code", "element")
  rec_aligned <- .cbs_trade_align_geo(recovered, geo_col)
  # The lookup carries `fao_flag` whenever the CBS does (whep#1037), so the
  # recovered rows are completed to its schema for the same reason the bind
  # above completes them to the CBS's.
  rows <- .cbs_recovered_to_schema(rec_aligned, src_lookup)
  cols <- intersect(names(src_lookup), c(by_cols, "source", "fao_flag"))
  rows_dt <- unique(data.table::setDT(as.list(rows)[cols]), by = by_cols)
  src_dt <- if (data.table::is.data.table(src_lookup)) {
    src_lookup
  } else {
    data.table::setDT(as.list(src_lookup))
  }
  if (nrow(rows_dt) > 0L && nrow(src_dt) > 0L) {
    hit <- .cbs_match_key_rows(src_dt, rows_dt, by_cols)
    rows_dt <- rows_dt[is.na(hit)]
  }
  if (nrow(rows_dt) == 0L) {
    return(src_dt)
  }
  data.table::rbindlist(
    list(src_dt, rows_dt),
    use.names = TRUE
  )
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

# -- Impute trade + domestic supply --------------------------------------------

.cbs_impute_trade <- function(
  cbs_raw3,
  fao_trade_cbs = NULL,
  src_lookup = NULL,
  trade_zero = "prefer_record",
  reconcile_mirror = FALSE,
  mirror_closure = c("discrepancy", "exact"),
  mirror_options = list()
) {
  trade_zero <- rlang::arg_match(trade_zero, .cbs_trade_zero_choices())
  if (!rlang::is_bool(reconcile_mirror)) {
    cli::cli_abort("{.arg reconcile_mirror} must be `TRUE` or `FALSE`.")
  }
  if (nrow(cbs_raw3) == 0L) {
    return(whep_carry_access(
      .cbs_impute_empty(cbs_raw3),
      cbs_raw3,
      fao_trade_cbs
    ))
  }

  mirror_summary <- NULL
  mirror_residuals <- NULL
  if (reconcile_mirror && !is.null(fao_trade_cbs) && nrow(fao_trade_cbs) > 0L) {
    mirror_closure <- rlang::arg_match(mirror_closure)
    fao_trade_cbs <- .cbs_reconcile_bilateral_trade(
      bilateral_trade = fao_trade_cbs,
      closure = mirror_closure,
      options = mirror_options
    )
    mirror_summary <- attr(fao_trade_cbs, "trade_mirror_summary")
    mirror_residuals <- fao_trade_cbs[
      fao_trade_cbs$element == "reconcile_residual",
      ,
      drop = FALSE
    ]
  }

  bnd <- .cbs_trade_resolve_boundary(cbs_raw3, fao_trade_cbs, src_lookup)
  cbs_in <- bnd$cbs
  trade_in <- bnd$trade
  sl_in <- bnd$src_lookup
  geo_col <- bnd$geo_col
  drop_temp_polity <- bnd$drop_temp_polity
  carry_col <- if (drop_temp_polity) "area_code" else NULL
  rm(bnd)

  idx <- .cbs_impute_index_keys(
    cbs_in,
    geo_col = geo_col,
    carry_col = carry_col
  )
  wk <- idx$wk
  n_keys <- idx$n_keys
  wide <- .cbs_scatter_wide(cbs_in, idx$k_cbs, n_keys)
  tr <- .cbs_join_trade_records(wk, trade_in, geo_col = geo_col)

  imp_before <- wide$import
  exp_before <- wide$export
  if (is.null(tr)) {
    hit_imp <- rep(FALSE, n_keys)
    hit_exp <- rep(FALSE, n_keys)
  } else {
    hit_imp <- .is_trade_zero_conflict(imp_before, tr$imp_val)
    hit_exp <- .is_trade_zero_conflict(exp_before, tr$exp_val)
    .alert_trade_zero_hits(hit_imp, hit_exp, tr$imp_val, tr$exp_val)
  }

  filled <- .cbs_apply_trade_tiers(
    wide,
    wk$item_cbs_code,
    tr,
    hit_imp,
    hit_exp,
    trade_zero
  )

  out_elems <- c(
    "domestic_supply",
    "production",
    "export",
    "import",
    "stock_variation",
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )
  prov <- .cbs_impute_provenance(
    wk = wk,
    cbs_raw3 = cbs_in,
    k_cbs = idx$k_cbs,
    src_lookup = sl_in,
    out_elems = out_elems,
    trade_state = list(
      imp_before = imp_before,
      exp_before = exp_before,
      imp_final = filled$import,
      exp_final = filled$export,
      hit_imp = hit_imp,
      hit_exp = hit_exp,
      rec_imp_val = if (is.null(tr)) NULL else tr$imp_val,
      rec_exp_val = if (is.null(tr)) NULL else tr$exp_val,
      rec_imp_src = if (is.null(tr)) NULL else tr$imp_src,
      rec_exp_src = if (is.null(tr)) NULL else tr$exp_src,
      rec_imp_flg = if (is.null(tr)) NULL else tr$imp_flg,
      rec_exp_flg = if (is.null(tr)) NULL else tr$exp_flg
    ),
    trade_zero = trade_zero,
    geo_col = geo_col
  )

  out_val <- c(
    filled$domestic_supply,
    filled$production,
    filled$export,
    filled$import,
    filled$stock_variation,
    filled$food,
    filled$feed,
    filled$seed,
    filled$other_uses,
    filled$processing,
    filled$processing_primary
  )
  rm(idx, wide, tr, imp_before, exp_before, hit_imp, hit_exp, filled)

  out_cols <- list(year = rep(wk$year, 11L))
  if (rlang::has_name(wk, "area")) {
    out_cols[["area"]] <- rep(wk$area, 11L)
  }
  if (!drop_temp_polity) {
    out_cols[[geo_col]] <- rep(.subset2(wk, geo_col), 11L)
  }
  if (!is.null(carry_col) && rlang::has_name(wk, carry_col)) {
    out_cols[[carry_col]] <- rep(.subset2(wk, carry_col), 11L)
  }
  if (rlang::has_name(wk, "item_cbs")) {
    out_cols[["item_cbs"]] <- rep(wk$item_cbs, 11L)
  }
  out_cols[["item_cbs_code"]] <- rep(wk$item_cbs_code, 11L)
  out_cols[["element"]] <- rep(out_elems, each = n_keys)
  out_cols[["value"]] <- out_val
  out_cols[["source"]] <- prov$source
  out_cols[["fao_flag"]] <- prov$fao_flag

  out <- tibble::new_tibble(out_cols, nrow = 11L * n_keys)
  if (!is.null(mirror_summary)) {
    attr(out, "trade_mirror_summary") <- mirror_summary
    attr(out, "trade_mirror_residuals") <- mirror_residuals
  }
  whep_carry_access(out, cbs_raw3, fao_trade_cbs)
}

.cbs_impute_empty <- function(cbs_raw3) {
  geo_col <- .cbs_active_geo_col(cbs_raw3)
  cols <- list(year = .subset2(cbs_raw3, "year")[0L])
  if (rlang::has_name(cbs_raw3, "area")) {
    cols[["area"]] <- .subset2(cbs_raw3, "area")[0L]
  }
  cols[[geo_col]] <- .subset2(cbs_raw3, geo_col)[0L]
  if (rlang::has_name(cbs_raw3, "item_cbs")) {
    cols[["item_cbs"]] <- .subset2(cbs_raw3, "item_cbs")[0L]
  }
  cols[["item_cbs_code"]] <- .subset2(cbs_raw3, "item_cbs_code")[0L]
  cols[["element"]] <- character()
  cols[["value"]] <- numeric()
  cols[["source"]] <- character()
  cols[["fao_flag"]] <- character()
  tibble::new_tibble(cols, nrow = 0L)
}

.cbs_impute_index_keys <- function(
  cbs_raw3,
  geo_col = .cbs_active_geo_col(cbs_raw3),
  carry_col = NULL
) {
  key3 <- c("year", geo_col, "item_cbs_code")
  dt_keys <- data.table::setDT(stats::setNames(
    list(
      .subset2(cbs_raw3, "year"),
      .subset2(cbs_raw3, geo_col),
      .subset2(cbs_raw3, "item_cbs_code")
    ),
    key3
  ))
  n_in <- nrow(dt_keys)
  k_cbs <- data.table::frankv(
    dt_keys,
    cols = key3,
    ties.method = "dense",
    na.last = FALSE
  )
  n_keys <- if (n_in == 0L) 0L else max(k_cbs)
  u_loc <- integer(n_keys)
  if (n_in > 0L) {
    u_loc[rev(k_cbs)] <- seq.int(n_in, 1L, by = -1L)
  }
  wk_cols <- stats::setNames(
    list(
      .subset2(dt_keys, "year")[u_loc],
      .subset2(dt_keys, geo_col)[u_loc],
      .subset2(dt_keys, "item_cbs_code")[u_loc]
    ),
    key3
  )
  if (!is.null(carry_col) && rlang::has_name(cbs_raw3, carry_col)) {
    wk_cols[[carry_col]] <- .subset2(cbs_raw3, carry_col)[u_loc]
  }
  if (rlang::has_name(cbs_raw3, "area")) {
    wk_cols[["area"]] <- .subset2(cbs_raw3, "area")[u_loc]
  }
  if (rlang::has_name(cbs_raw3, "item_cbs")) {
    wk_cols[["item_cbs"]] <- .subset2(cbs_raw3, "item_cbs")[u_loc]
  }
  wk <- data.table::setDT(wk_cols)
  data.table::setkeyv(wk, key3)
  list(wk = wk, k_cbs = k_cbs, n_keys = n_keys)
}

.cbs_scatter_wide <- function(cbs_raw3, k_cbs, n_keys) {
  in_elems <- c(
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
  e_idx <- data.table::chmatch(.subset2(cbs_raw3, "element"), in_elems)
  vals <- .subset2(cbs_raw3, "value")
  if (!is.double(vals)) {
    vals <- as.numeric(vals)
  }

  cols <- list(
    production = rep(NA_real_, n_keys),
    import = rep(NA_real_, n_keys),
    export = rep(NA_real_, n_keys),
    stock_variation = rep(NA_real_, n_keys),
    food = numeric(n_keys),
    feed = numeric(n_keys),
    seed = numeric(n_keys),
    other_uses = numeric(n_keys),
    processing = numeric(n_keys),
    processing_primary = numeric(n_keys)
  )
  for (j in 1L:4L) {
    rows <- which(e_idx == j)
    if (length(rows) > 0L) {
      cols[[j]][k_cbs[rows]] <- vals[rows]
    }
  }
  not_na <- !is.na(vals)
  for (j in 5L:10L) {
    rows <- which(e_idx == j & not_na)
    if (length(rows) > 0L) {
      cols[[j]][k_cbs[rows]] <- vals[rows]
    }
  }
  cols$domestic_supply <- cols$food +
    cols$other_uses +
    cols$feed +
    cols$processing +
    cols$processing_primary +
    cols$seed
  cols
}

.cbs_join_trade_records <- function(
  wk,
  fao_trade_cbs,
  geo_col = .cbs_active_geo_col(wk)
) {
  if (is.null(fao_trade_cbs) || nrow(fao_trade_cbs) == 0L) {
    return(NULL)
  }
  n_keys <- nrow(wk)
  key3 <- c("year", geo_col, "item_cbs_code")
  tr_item <- .subset2(fao_trade_cbs, "item_cbs_code")
  tradeable <- unique(tr_item)

  tr_elem <- .subset2(fao_trade_cbs, "element")
  is_imp <- !is.na(tr_elem) & tr_elem == "import"
  is_exp <- !is.na(tr_elem) & tr_elem == "export"
  keep <- which(is_imp | is_exp)

  imp_val <- rep(NA_real_, n_keys)
  exp_val <- rep(NA_real_, n_keys)
  imp_src <- rep(NA_character_, n_keys)
  exp_src <- rep(NA_character_, n_keys)
  imp_flg <- rep(NA_character_, n_keys)
  exp_flg <- rep(NA_character_, n_keys)

  if (length(keep) > 0L) {
    all_keep <- length(keep) == nrow(fao_trade_cbs)
    tr_keys <- if (all_keep) {
      data.table::setDT(stats::setNames(
        list(
          .subset2(fao_trade_cbs, "year"),
          .subset2(fao_trade_cbs, geo_col),
          tr_item
        ),
        key3
      ))
    } else {
      data.table::setDT(stats::setNames(
        list(
          .subset2(fao_trade_cbs, "year")[keep],
          .subset2(fao_trade_cbs, geo_col)[keep],
          tr_item[keep]
        ),
        key3
      ))
    }
    k_tr <- wk[tr_keys, on = key3, which = TRUE]
    tr_val_raw <- .subset2(fao_trade_cbs, "value")
    tr_val <- if (all_keep) tr_val_raw else tr_val_raw[keep]
    if (!is.double(tr_val)) {
      tr_val <- as.numeric(tr_val)
    }
    tr_src <- .as_chr_col(fao_trade_cbs, "source")
    tr_flg <- .as_chr_col(fao_trade_cbs, "fao_flag")
    keep_imp <- if (all_keep) is_imp else is_imp[keep]

    m_imp <- which(!is.na(k_tr) & keep_imp)
    m_exp <- which(!is.na(k_tr) & !keep_imp)
    k_imp <- k_tr[m_imp]
    k_exp <- k_tr[m_exp]
    if (anyDuplicated(k_imp) > 0L || anyDuplicated(k_exp) > 0L) {
      cli::cli_abort(c(
        "Crosswalked trade is not unique per {.val {c(key3, 'element')}}.",
        "i" = "Aggregate the trade record before imputing CBS trade."
      ))
    }
    if (length(m_imp) > 0L) {
      imp_val[k_imp] <- tr_val[m_imp]
      src_idx <- if (all_keep) m_imp else keep[m_imp]
      if (!is.null(tr_src)) {
        imp_src[k_imp] <- tr_src[src_idx]
      }
      if (!is.null(tr_flg)) {
        imp_flg[k_imp] <- tr_flg[src_idx]
      }
    }
    if (length(m_exp) > 0L) {
      exp_val[k_exp] <- tr_val[m_exp]
      src_idx <- if (all_keep) m_exp else keep[m_exp]
      if (!is.null(tr_src)) {
        exp_src[k_exp] <- tr_src[src_idx]
      }
      if (!is.null(tr_flg)) {
        exp_flg[k_exp] <- tr_flg[src_idx]
      }
    }
  }

  list(
    tradeable = tradeable,
    imp_val = imp_val,
    exp_val = exp_val,
    imp_src = imp_src,
    exp_src = exp_src,
    imp_flg = imp_flg,
    exp_flg = exp_flg
  )
}

.alert_trade_zero_hits <- function(hit_imp, hit_exp, imp_val, exp_val) {
  pairs <- sum(hit_imp) + sum(hit_exp)
  if (pairs == 0L) {
    return(invisible(NULL))
  }
  tonnes <- round(sum(imp_val[hit_imp]) + sum(exp_val[hit_exp]))
  cli::cli_alert_info(
    "CBS trade zeros against a positive trade record: \\
     {pairs} key{?s}, {tonnes} tonnes."
  )
  invisible(NULL)
}

.cbs_apply_trade_tiers <- function(
  wide,
  item_codes,
  tr,
  hit_imp,
  hit_exp,
  trade_zero
) {
  imp <- wide$import
  exp <- wide$export
  prod <- wide$production
  ds_old <- wide$domestic_supply
  sv <- .zero_na(wide$stock_variation)

  # Tier 1: standalone FAOSTAT/FishStat trade fills NA (and CBS zeros under
  # `"prefer_record"`).
  if (!is.null(tr)) {
    na_imp <- is.na(imp)
    if (any(na_imp)) {
      imp[na_imp] <- tr$imp_val[na_imp]
    }
    na_exp <- is.na(exp)
    if (any(na_exp)) {
      exp[na_exp] <- tr$exp_val[na_exp]
    }
    if (trade_zero == "prefer_record") {
      if (any(hit_imp)) {
        imp[hit_imp] <- tr$imp_val[hit_imp]
      }
      if (any(hit_exp)) {
        exp[hit_exp] <- tr$exp_val[hit_exp]
      }
    }
  }

  # Tier 2: DS-production residual for tradeable items (excluding ethanol 2659
  # and raw sugar cane/beet 2536/2537).
  prod_na <- is.na(prod)
  prod_zero <- prod
  if (any(prod_na)) {
    prod_zero[prod_na] <- 0
  }

  na_imp2 <- is.na(imp)
  na_exp2 <- is.na(exp)
  has_na_imp <- any(na_imp2)
  has_na_exp <- any(na_exp2)
  if (has_na_imp || has_na_exp) {
    if (is.null(tr)) {
      if (has_na_imp) {
        imp[na_imp2] <- 0
      }
      if (has_na_exp) {
        exp[na_exp2] <- 0
      }
    } else {
      is_tradeable <- (item_codes %in% tr$tradeable) &
        !(item_codes %in% c(2659L, 2536L, 2537L))
      anchor <- !prod_na & prod > 0 & ds_old > 0
      eligible <- is_tradeable & anchor
      net_trade <- ds_old - prod_zero
      if (has_na_imp) {
        imp[na_imp2] <- 0
        t2_imp <- which(na_imp2 & eligible & net_trade > 0)
        if (length(t2_imp) > 0L) {
          imp[t2_imp] <- net_trade[t2_imp]
        }
      }
      if (has_na_exp) {
        exp[na_exp2] <- 0
        t2_exp <- which(na_exp2 & eligible & net_trade < 0)
        if (length(t2_exp) > 0L) {
          exp[t2_exp] <- -net_trade[t2_exp]
        }
      }
    }
  }

  # Re-estimate domestic supply, impute missing production (#142), close stock.
  ds2 <- wide$food +
    wide$feed +
    wide$seed +
    wide$other_uses +
    wide$processing +
    wide$processing_primary
  net_bal1 <- prod_zero + imp - exp
  net_bal2 <- net_bal1 - sv
  ds3 <- data.table::fifelse(
    !is.na(ds_old) & ds_old != 0,
    ds_old,
    data.table::fifelse(
      !is.na(ds2) & ds2 != 0,
      ds2,
      data.table::fifelse(
        net_bal1 > 0,
        net_bal1,
        data.table::fifelse(net_bal2 > 0, net_bal2, 0)
      )
    )
  )
  if (any(prod_na)) {
    prod_calc <- ds_old[prod_na] - imp[prod_na] + exp[prod_na] + sv[prod_na]
    prod[prod_na] <- pmax(prod_calc, 0)
  }
  sv_out <- prod + imp - exp - ds3

  food <- wide$food
  tea <- which(item_codes == 2635)
  if (length(tea) > 0L) {
    food[tea] <- ds3[tea]
  }

  list(
    domestic_supply = ds3,
    production = prod,
    export = exp,
    import = imp,
    stock_variation = sv_out,
    food = food,
    feed = wide$feed,
    seed = wide$seed,
    other_uses = wide$other_uses,
    processing = wide$processing,
    processing_primary = wide$processing_primary
  )
}

.cbs_impute_provenance <- function(
  wk,
  cbs_raw3,
  k_cbs,
  src_lookup,
  out_elems,
  trade_state,
  trade_zero,
  geo_col = .cbs_active_geo_col(wk)
) {
  n_keys <- nrow(wk)
  n_out <- length(out_elems) * n_keys
  pos <- integer(0)
  base_src <- NULL
  base_flg <- NULL

  if (is.null(src_lookup)) {
    e_cbs <- data.table::chmatch(.subset2(cbs_raw3, "element"), out_elems)
    all_keep <- !anyNA(e_cbs)
    cbs_src <- .as_chr_col(cbs_raw3, "source")
    cbs_flg <- .as_chr_col(cbs_raw3, "fao_flag")
    if (all_keep) {
      pos <- (e_cbs - 1L) * n_keys + k_cbs
      base_src <- cbs_src
      base_flg <- cbs_flg
    } else {
      keep <- which(!is.na(e_cbs))
      if (length(keep) > 0L) {
        pos <- (e_cbs[keep] - 1L) * n_keys + k_cbs[keep]
        if (!is.null(cbs_src)) {
          base_src <- cbs_src[keep]
        }
        if (!is.null(cbs_flg)) {
          base_flg <- cbs_flg[keep]
        }
      }
    }
  } else if (nrow(src_lookup) > 0L) {
    key3 <- c("year", geo_col, "item_cbs_code")
    e_sl <- data.table::chmatch(.subset2(src_lookup, "element"), out_elems)
    all_keep <- !anyNA(e_sl)
    keep <- if (all_keep) NULL else which(!is.na(e_sl))
    if (all_keep || length(keep) > 0L) {
      sl_keys <- if (all_keep) {
        data.table::setDT(stats::setNames(
          list(
            .subset2(src_lookup, "year"),
            .subset2(src_lookup, geo_col),
            .subset2(src_lookup, "item_cbs_code")
          ),
          key3
        ))
      } else {
        data.table::setDT(stats::setNames(
          list(
            .subset2(src_lookup, "year")[keep],
            .subset2(src_lookup, geo_col)[keep],
            .subset2(src_lookup, "item_cbs_code")[keep]
          ),
          key3
        ))
      }
      k_sl <- wk[sl_keys, on = key3, which = TRUE]
      rm(sl_keys)
      all_hit <- !anyNA(k_sl)
      sl_src <- .as_chr_col(src_lookup, "source")
      sl_flg <- .as_chr_col(src_lookup, "fao_flag")
      if (all_keep && all_hit) {
        pos <- (e_sl - 1L) * n_keys + k_sl
        base_src <- sl_src
        base_flg <- sl_flg
      } else {
        hit <- if (all_hit) seq_along(k_sl) else which(!is.na(k_sl))
        if (length(hit) > 0L) {
          src_rows <- if (all_keep) hit else keep[hit]
          pos <- (e_sl[src_rows] - 1L) * n_keys + k_sl[hit]
          if (!is.null(sl_src)) {
            base_src <- sl_src[src_rows]
          }
          if (!is.null(sl_flg)) {
            base_flg <- sl_flg[src_rows]
          }
        }
      }
      rm(k_sl)
    }
  }

  out_src <- rep(NA_character_, n_out)
  out_flg <- rep(NA_character_, n_out)
  if (length(pos) > 0L) {
    if (!is.null(base_src)) {
      out_src[pos] <- base_src
    }
    if (!is.null(base_flg)) {
      out_flg[pos] <- base_flg
    }
  }
  rm(pos, base_src, base_flg)

  prefer_rec <- trade_zero == "prefer_record"
  exp_patch <- .cbs_trade_source_patch(
    trade_state$exp_before,
    trade_state$exp_final,
    trade_state$hit_exp,
    trade_state$rec_exp_val,
    trade_state$rec_exp_src,
    trade_state$rec_exp_flg,
    prefer_rec
  )
  if (!is.null(exp_patch)) {
    idx <- (match("export", out_elems) - 1L) * n_keys + exp_patch$idx
    out_src[idx] <- exp_patch$source
    out_flg[idx] <- exp_patch$fao_flag
  }

  imp_patch <- .cbs_trade_source_patch(
    trade_state$imp_before,
    trade_state$imp_final,
    trade_state$hit_imp,
    trade_state$rec_imp_val,
    trade_state$rec_imp_src,
    trade_state$rec_imp_flg,
    prefer_rec
  )
  if (!is.null(imp_patch)) {
    idx <- (match("import", out_elems) - 1L) * n_keys + imp_patch$idx
    out_src[idx] <- imp_patch$source
    out_flg[idx] <- imp_patch$fao_flag
  }

  list(source = out_src, fao_flag = out_flg)
}

.cbs_trade_source_patch <- function(
  before_val,
  final_val,
  hit,
  rec_val,
  rec_src,
  rec_flg,
  prefer_rec
) {
  changed <- which(is.na(before_val) | (prefer_rec & hit))
  if (length(changed) == 0L) {
    return(NULL)
  }
  fv <- final_val[changed]
  if (is.null(rec_val)) {
    src <- data.table::fifelse(
      !is.na(fv) & fv > 0,
      "trade_balance_residual",
      "trade_default_zero"
    )
    return(list(
      idx = changed,
      source = src,
      fao_flag = rep(NA_character_, length(changed))
    ))
  }
  has_rec <- !is.na(rec_val[changed])
  src <- data.table::fifelse(
    has_rec,
    rec_src[changed],
    data.table::fifelse(
      !is.na(fv) & fv > 0,
      "trade_balance_residual",
      "trade_default_zero"
    )
  )
  flg <- data.table::fifelse(has_rec, rec_flg[changed], NA_character_)
  list(idx = changed, source = src, fao_flag = flg)
}

.as_chr_col <- function(df, col) {
  if (!col %in% names(df)) {
    return(NULL)
  }
  x <- .subset2(df, col)
  if (is.character(x)) x else as.character(x)
}

.zero_na <- function(x) {
  if (anyNA(x)) {
    x[is.na(x)] <- 0
  }
  x
}

.reestimate_domestic_supply <- function(df) {
  ds_old <- .subset2(df, "domestic_supply")
  prod <- .subset2(df, "production")
  imp <- .subset2(df, "import")
  exp <- .subset2(df, "export")
  sv <- .subset2(df, "stock_variation")

  ds2 <- .zero_na(.subset2(df, "food")) +
    .zero_na(.subset2(df, "feed")) +
    .zero_na(.subset2(df, "seed")) +
    .zero_na(.subset2(df, "other_uses")) +
    .zero_na(.subset2(df, "processing")) +
    .zero_na(.subset2(df, "processing_primary"))

  prod_zero <- .zero_na(prod)
  net_bal1 <- prod_zero + imp - exp
  net_bal2 <- net_bal1 - sv
  ds3 <- data.table::fifelse(
    !is.na(ds_old) & ds_old != 0,
    ds_old,
    data.table::fifelse(
      !is.na(ds2) & ds2 != 0,
      ds2,
      data.table::fifelse(
        net_bal1 > 0,
        net_bal1,
        data.table::fifelse(net_bal2 > 0, net_bal2, 0)
      )
    )
  )

  prod_na <- is.na(prod)
  if (any(prod_na)) {
    prod_calc <- ds_old[prod_na] - imp[prod_na] + exp[prod_na] + sv[prod_na]
    prod[prod_na] <- pmax(prod_calc, 0)
  }

  out <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  out[["production"]] <- prod
  out[["stock_variation"]] <- prod + imp - exp - ds3
  out[["domestic_supply"]] <- ds3
  out
}

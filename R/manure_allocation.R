#' Allocate field-available manure to cropland and grassland by crop.
#'
#' @description
#' Distributes the manure nitrogen, carbon and volatile solids that survive
#' management (the output of [apply_management_losses()]) across cropland crops
#' and grassland, with a local agronomic cap and an explicit overflow path. The
#' collected/housed manure fills cropland up to each crop's cap (weighted by
#' West-2014 receptivity by default), the surplus spills onto grassland up to the
#' grassland cap, and any residual beyond all reachable sinks follows the
#' `disposal_method`. The in-situ grazing stream is deposited on grassland where
#' it falls, uncapped. Carbon and volatile solids ride along with each stream at
#' its post-storage bundle ratio, so mass is conserved by construction.
#'
#' @param applied A tibble from [apply_management_losses()] with at least `year`,
#'   `territory` (a stringified `area_code`, see [estimate_n_excretion()]),
#'   `sub_territory`, `stream`, `applied_n`, `applied_c` and `applied_vs`.
#' @param gridded A named list describing the land surface for each polity:
#'   * `crops`: a tibble keyed by `year`, `territory`, `sub_territory`, `crop`
#'     (a code, `as.character(item_prod_code)`; this function treats it as an
#'     opaque label but the downstream nitrogen balance resolves it through
#'     [items_prod_full], so a name is deprecated there)
#'     with the allocation weight (`manure_n_receptivity` for
#'     `"area_x_receptivity"`, `crop_n_demand` for `"crop_n_demand"`) and the cap
#'     basis (`crop_n_cap`, t N, for `"potential_uptake"`/`"realised_removal"`;
#'     `crop_area_ha` for `"fixed_ceiling"`).
#'   * `grass` (optional): a tibble keyed by `year`, `territory`, `sub_territory`
#'     with `grass_n_cap` (t N) or `grass_area_ha`. The grassland cap is scaled by
#'     `f_n_tolerance` on the same footing as the uptake-based crop caps (not for
#'     `"fixed_ceiling"`). Absent grassland means no grassland sink (cap zero).
#' @param options A named list of method options: `method`
#'   (`"area_x_receptivity"` default, or `"crop_n_demand"`), `cap_method`
#'   (`"potential_uptake"` default, `"realised_removal"`, or `"fixed_ceiling"`),
#'   `f_n_tolerance` (default 1.2, applied to the uptake-based caps),
#'   `fixed_ceiling_kg_ha` (default 170, EU Nitrates), `disposal_method`
#'   (`"over_apply_local"` default, `"polity_room"`, `"unmanaged_disposal"`,
#'   `"retain_unallocated"`, or `"split_fates"`), and `residual_fate_shares`
#'   (required when `disposal_method = "split_fates"`). Under `"polity_room"`,
#'   subnational post-transport residual fills remaining cropland room within
#'   the same polity before spreading any polity-wide overflow proportionally
#'   by cropland area; at national resolution it matches `"over_apply_local"`.
#'   Under `"split_fates"`, post-capacity residual manure stays on its local
#'   cell and is split explicitly across `"cropland"`, `"grassland"`,
#'   `"forest_natural"`, and `"disposal"` according to the caller-supplied
#'   named numeric vector `residual_fate_shares` (finite non-negative values
#'   summing to 1 within `1e-9`; no default forest/natural share is assumed
#'   without evidence; whep#391).
#'
#' @return A tibble with one row per allocation target: `year`, `territory`,
#'   `sub_territory`, `land_use` (`"Cropland"`/`"Grassland"`/
#'   `"Forest_Natural"`/`"Disposal"`/`"Unallocated"`), `crop`, `source_stream`
#'   (`"collected"`/`"grazing"`),
#'   `manure_type` (`"Excreta"`/`"Solid"`/`"Liquid"`, carried from `applied`
#'   when present; each allocated row's N/C/VS is split across the
#'   `manure_type`s in proportion to their share of the cell's collected N,
#'   so the capacity-filling math itself stays pooled), `applied_n`,
#'   `applied_c`, `applied_vs`, `over_cap` and the `method_allocation`,
#'   `method_cap` and `disposal_method` provenance columns. The N split by
#'   `manure_type` is exact (mass-conserving per type); `applied_c` and
#'   `applied_vs` are split by the SAME N-proportional share, not by each
#'   `manure_type`'s own C:N/VS:N ratio, so a per-`manure_type` carbon or
#'   volatile-solids figure does not reflect that type's actual composition
#'   (e.g. solid vs. liquid manure have materially different C:N). Callers
#'   needing manure-type-specific carbon/VS (e.g. CH4 potential by system)
#'   should not rely on the `manure_type`-broken-out `applied_c`/
#'   `applied_vs` columns without accounting for this.
#' @export
#' @examples
#' applied <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~stream, ~manure_type,
#'   ~applied_n, ~applied_c, ~applied_vs,
#'   2020L, "203", NA, "collected", "Solid", 80, 800, 40,
#'   2020L, "203", NA, "grazing", "Excreta", 20, 380, 12
#' )
#' crops <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity, ~crop_n_cap,
#'   2020L, "203", NA, "44", 6, 50,
#'   2020L, "203", NA, "15", 4, 40
#' )
#' allocate_manure_to_land(applied, list(crops = crops))
allocate_manure_to_land <- function(
  applied,
  gridded = list(),
  options = list()
) {
  opt <- .allocate_options(options)
  .check_applied_cols(applied)
  .check_streams(applied)
  .check_applied_finite(applied)
  streams <- .prepare_streams_and_shares(applied)
  crops <- .prepare_crop_layer(gridded[["crops"]], opt)
  grass_cap <- .prepare_grass_cap(gridded[["grass"]], opt)
  cropland <- .fill_cropland_fast(streams, crops)
  leftover <- .grass_leftover_fast(streams, cropland$placed_cell, grass_cap)
  .warn_disposal_fast(streams, leftover)
  out <- .assemble_and_attach_types(streams, cropland, leftover, opt)
  whep_carry_access(out, applied, gridded[["crops"]], gridded[["grass"]])
}

#' Summarize manure allocation fates and reconcile total mass.
#'
#' @description
#' Aggregates manure allocation rows from [allocate_manure_to_land()] or
#' [build_livestock_nutrient_flows()] by land-use fate (`Cropland`,
#' `Grassland`, `Forest_Natural`, `Disposal`, `Unallocated`) and separates
#' agricultural N inputs (`Cropland` + `Grassland`) from non-agricultural
#' fates (`Forest_Natural` + `Disposal` + `Unallocated`). Optionally
#' reconciles the fate ledger against the field-available manure table from
#' [apply_management_losses()], proving that
#' `ag_n + non_ag_n == field_available_n` within `tol` (whep#391).
#'
#' @param applied A tibble from [allocate_manure_to_land()], or the named list
#'   returned by [build_livestock_nutrient_flows()] (whose `applied` element
#'   is extracted automatically). Must contain `land_use` and `applied_n`.
#' @param group_by Optional character vector of grouping columns present in
#'   `applied` (default `c("year", "territory")`). Pass `NULL` for a single
#'   overall summary row.
#' @param field_available Optional reference tibble of field-available manure
#'   (for example from [apply_management_losses()]) containing `applied_n` and
#'   every column in `group_by`. When supplied, adds `field_available_n`,
#'   `field_available_diff_n`, and logical `balanced`.
#' @param tol Positive numeric scalar tolerance (default `1e-12`) for the
#'   reconciliation check.
#'
#' @return A tibble with any `group_by` columns plus `cropland_n`,
#'   `grassland_n`, `forest_natural_n`, `disposal_n`, `unallocated_n`,
#'   `ag_n`, `non_ag_n`, `total_n`, `over_cap_n`, `reconciliation_diff_n`,
#'   carbon and volatile-solids totals (`ag_c`, `non_ag_c`, `total_c`,
#'   `ag_vs`, `non_ag_vs`, `total_vs`) when present, and `field_available_n`,
#'   `field_available_diff_n`, and `balanced` when `field_available` is
#'   supplied.
#' @export
#' @examples
#' applied <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~stream, ~manure_type,
#'   ~applied_n, ~applied_c, ~applied_vs,
#'   2020L, "203", NA, "collected", "Solid", 110, 1100, 55,
#'   2020L, "203", NA, "grazing", "Excreta", 20, 380, 12
#' )
#' crops <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity, ~crop_n_cap,
#'   2020L, "203", NA, "44", 6, 50,
#'   2020L, "203", NA, "15", 4, 30
#' )
#' alloc <- suppressWarnings(allocate_manure_to_land(
#'   applied,
#'   list(crops = crops),
#'   options = list(
#'     disposal_method = "split_fates",
#'     residual_fate_shares = c(
#'       cropland = 0.25,
#'       grassland = 0.25,
#'       forest_natural = 0.3,
#'       disposal = 0.2
#'     )
#'   )
#' ))
#' summarize_manure_fates(alloc, field_available = applied)
summarize_manure_fates <- function(
  applied,
  group_by = c("year", "territory"),
  field_available = NULL,
  tol = 1e-12
) {
  tbl <- .extract_manure_applied(applied)
  .check_fate_summary_args(tbl, group_by, tol)
  summary <- .summarise_manure_fates_tbl(tbl, group_by)
  if (is.null(field_available)) {
    return(whep_carry_access(summary, applied))
  }
  out <- .reconcile_field_available(
    summary,
    field_available,
    group_by,
    tol,
    has_over_cap = rlang::has_name(tbl, "over_cap")
  )
  whep_carry_access(out, applied, field_available)
}

# Private helpers ----

.residual_fate_land_uses <- function() {
  c(
    cropland = "Cropland",
    grassland = "Grassland",
    forest_natural = "Forest_Natural",
    disposal = "Disposal"
  )
}

.valid_manure_land_uses <- function() {
  c("Cropland", "Grassland", "Forest_Natural", "Disposal", "Unallocated")
}

.check_residual_fate_shares <- function(
  shares,
  error_call = rlang::caller_env()
) {
  valid <- names(.residual_fate_land_uses())
  if (is.null(shares)) {
    cli::cli_abort(
      c(
        "{.arg residual_fate_shares} must be supplied when
         {.code disposal_method = \"split_fates\"}.",
        i = "Pass a named numeric vector over {.val {valid}} summing to 1.",
        i = "No default forest/natural share is assumed without evidence."
      ),
      class = c(
        "whep_manure_fate_shares_missing",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  if (!is.numeric(shares) || is.logical(shares) || length(shares) == 0L) {
    cli::cli_abort(
      c(
        "{.arg residual_fate_shares} must be a non-empty named numeric vector.",
        i = "Supported fate names: {.val {valid}}."
      ),
      class = c(
        "whep_manure_fate_shares_values",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  nms <- names(shares)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    cli::cli_abort(
      c(
        "Every entry of {.arg residual_fate_shares} must be named.",
        i = "Supported fate names: {.val {valid}}."
      ),
      class = c(
        "whep_manure_fate_shares_names",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  dups <- unique(nms[duplicated(nms)])
  if (length(dups) > 0L) {
    cli::cli_abort(
      "Duplicate fate name{?s} in {.arg residual_fate_shares}: {.val {dups}}.",
      class = c(
        "whep_manure_fate_shares_names",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  bad_nms <- setdiff(nms, valid)
  if (length(bad_nms) > 0L) {
    cli::cli_abort(
      c(
        "Unknown fate name{?s} in {.arg residual_fate_shares}:
         {.val {bad_nms}}.",
        i = "Supported fate names: {.val {valid}}."
      ),
      class = c(
        "whep_manure_fate_shares_names",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  if (anyNA(shares) || any(!is.finite(shares)) || any(shares < 0)) {
    bad_vals <- shares[is.na(shares) | !is.finite(shares) | shares < 0]
    cli::cli_abort(
      c(
        "{.arg residual_fate_shares} must contain finite non-negative numbers.",
        x = "Invalid value{?s}: {.val {bad_vals}}."
      ),
      class = c(
        "whep_manure_fate_shares_values",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  tot <- sum(shares)
  if (!is.finite(tot) || abs(tot - 1) > 1e-9) {
    cli::cli_abort(
      c(
        "{.arg residual_fate_shares} must sum to 1 (within 1e-9).",
        x = "Got sum {.val {tot}}."
      ),
      class = c(
        "whep_manure_fate_shares_sum",
        "whep_manure_fate_shares_invalid"
      ),
      call = error_call
    )
  }
  ordered <- shares[intersect(valid, nms)]
  positive <- ordered[ordered > 0]
  positive / sum(positive)
}

.abort_unused_fate_shares <- function(
  disposal_method,
  error_call = rlang::caller_env()
) {
  cli::cli_abort(
    c(
      "{.arg residual_fate_shares} is only used when
       {.code disposal_method = \"split_fates\"}.",
      x = "Current {.arg disposal_method} is {.val {disposal_method}}.",
      i = "Set {.code disposal_method = \"split_fates\"} or omit
           {.arg residual_fate_shares}."
    ),
    class = c(
      "whep_manure_fate_shares_unused",
      "whep_manure_fate_shares_invalid"
    ),
    call = error_call
  )
}

.allocate_options <- function(options) {
  opt <- utils::modifyList(
    list(
      method = "area_x_receptivity",
      cap_method = "potential_uptake",
      f_n_tolerance = 1.2,
      fixed_ceiling_kg_ha = 170,
      disposal_method = "over_apply_local",
      residual_fate_shares = NULL
    ),
    options
  )
  methods <- c("area_x_receptivity", "crop_n_demand")
  caps <- c("potential_uptake", "realised_removal", "fixed_ceiling")
  disp <- c(
    "over_apply_local",
    "polity_room",
    "unmanaged_disposal",
    "retain_unallocated",
    "split_fates"
  )
  if (!opt$method %in% methods) {
    cli::cli_abort(
      "Unknown {.arg method} {.val {opt$method}}. Use {.val {methods}}."
    )
  }
  if (!opt$cap_method %in% caps) {
    cli::cli_abort(
      "Unknown {.arg cap_method} {.val {opt$cap_method}}. Use {.val {caps}}."
    )
  }
  if (!opt$disposal_method %in% disp) {
    cli::cli_abort(
      "Unknown {.arg disposal_method} {.val {opt$disposal_method}}. Use {.val {disp}}."
    )
  }
  for (nm in c("f_n_tolerance", "fixed_ceiling_kg_ha")) {
    val <- opt[[nm]]
    if (
      !is.numeric(val) ||
        is.logical(val) ||
        length(val) != 1L ||
        !is.finite(val) ||
        val < 0
    ) {
      cli::cli_abort(
        "{.arg {nm}} must be a single finite non-negative number."
      )
    }
  }
  if (identical(opt$disposal_method, "split_fates")) {
    opt$residual_fate_shares <- .check_residual_fate_shares(
      opt$residual_fate_shares
    )
  } else if (!is.null(opt$residual_fate_shares)) {
    .abort_unused_fate_shares(opt$disposal_method)
  }
  opt
}

.check_applied_cols <- function(applied) {
  req <- c(
    "year",
    "territory",
    "sub_territory",
    "stream",
    "applied_n",
    "applied_c",
    "applied_vs"
  )
  miss <- req[!req %in% names(applied)]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg applied} is missing column{?s}: {.val {miss}}.")
  }
  invisible(NULL)
}

# The stream label is a branch key: only "collected" and "grazing" are summed,
# so an unexpected value would be dropped (silent mass loss). Abort instead.
.check_streams <- function(applied) {
  s <- applied$stream
  bad_idx <- is.na(s) | (s != "collected" & s != "grazing")
  if (any(bad_idx)) {
    bad <- unique(s[bad_idx])
    valid <- c("collected", "grazing")
    cli::cli_abort(
      "Unexpected {.field stream} value(s): {.val {bad}}. Expected {.val {valid}}."
    )
  }
  invisible(NULL)
}

# .prepare_streams_and_shares() sums applied_n / applied_c / applied_vs without
# na.rm (whep#226). On the internal driver path
# (build_livestock_nutrient_flows()) that sum is never NA: measured on real
# 1970 and 2010 national runs, zero of the ~462k apply_management_losses() rows
# carry an NA in any of the three columns, at any of the two aggregation sites
# downstream. But allocate_manure_to_land() is exported, so an external caller
# can hand it a tibble with a genuine NA. Adding na.rm there would be the wrong
# fix either way: a whole-NA group would silently become a fabricated 0 instead
# of staying missing, exactly the trap #972 documents. Aborting here catches
# the bad input before it can poison an aggregated total (or, worse, silently
# zero one), the same choice apply_management_losses() already makes for its
# own loss fractions.
.check_applied_finite <- function(applied) {
  cols <- c("applied_n", "applied_c", "applied_vs")
  bad <- vapply(cols, \(col) any(!is.finite(applied[[col]])), logical(1L))
  if (any(bad)) {
    cli::cli_abort(
      "{.arg applied} has non-finite value{?s} in column{?s}:
       {.val {cols[bad]}}.",
      class = "whep_manure_applied_non_finite"
    )
  }
  neg <- vapply(cols, \(col) any(applied[[col]] < 0), logical(1L))
  if (any(neg)) {
    cli::cli_abort(
      "{.arg applied} has negative value{?s} in column{?s}:
       {.val {cols[neg]}}.",
      class = "whep_manure_applied_negative"
    )
  }
  invisible(NULL)
}

.ma_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::new_tibble(as.list(data.table::copy(x)), nrow = nrow(x)))
  }
  if (tibble::is_tibble(x)) {
    return(x)
  }
  tibble::as_tibble(x)
}

.ma_norm_sub <- function(x) {
  if (rlang::has_name(x, "sub_territory") && !is.character(x$sub_territory)) {
    if (data.table::is.data.table(x)) {
      x <- data.table::copy(x)
    }
    x$sub_territory <- as.character(x$sub_territory)
  }
  x
}

.ma_dt_to_tibble <- function(dt) {
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::new_tibble(as.list(dt), nrow = nrow(dt))
}

# Single-pass collapse of per-system manure into per-cell collected/grazing
# totals plus CSR-indexed per-(cell, stream) manure_type shares. Pooling keeps
# the capacity-filling math (crop caps, grassland spillover, disposal) pooled
# across manure_type while avoiding duplicate grouping and 4-column joins.
.prepare_streams_and_shares <- function(applied) {
  n_app <- nrow(applied)
  yr <- applied$year
  terr <- applied$territory
  sub <- applied$sub_territory
  if (!is.character(sub)) {
    sub <- as.character(sub)
  }
  valid_mt <- c("Excreta", "Solid", "Liquid")
  if (rlang::has_name(applied, "manure_type")) {
    mt <- applied$manure_type
    mt_idx <- if (is.character(mt)) {
      data.table::chmatch(mt, valid_mt)
    } else {
      match(mt, valid_mt)
    }
    if (anyNA(mt_idx)) {
      bad <- unique(mt[is.na(mt_idx)])
      cli::cli_abort(c(
        "Unexpected or missing {.field manure_type} value{?s}: {.val {bad}}.",
        i = "Expected one of {.val Excreta}, {.val Solid} or {.val Liquid}."
      ))
    }
  } else {
    mt_idx <- rep.int(1L, n_app)
  }
  if (n_app == 0L) {
    return(list(
      n_cells = 0L,
      all_sub_na = TRUE,
      year = yr[0L],
      territory = terr[0L],
      sub_territory = character(),
      coll_n = numeric(),
      coll_c = numeric(),
      coll_vs = numeric(),
      graze_n = numeric(),
      graze_c = numeric(),
      graze_vs = numeric(),
      cs_count = integer(),
      cs_offset = integer(),
      ts_type = character(),
      ts_share = numeric()
    ))
  }

  all_sub_na <- all(is.na(sub))
  is_graz <- applied$stream == "grazing"
  sm <- mt_idx
  if (any(is_graz)) {
    sm[is_graz] <- sm[is_graz] + 3L
  }
  an <- as.numeric(applied$applied_n)
  ac <- as.numeric(applied$applied_c)
  avs <- as.numeric(applied$applied_vs)
  if (all_sub_na) {
    cell_keys <- c("year", "territory")
    dt <- data.table::setDT(list(
      year = yr,
      territory = terr,
      .sm = sm,
      .an = an,
      .ac = ac,
      .avs = avs
    ))
  } else {
    cell_keys <- c("year", "territory", "sub_territory")
    dt <- data.table::setDT(list(
      year = yr,
      territory = terr,
      sub_territory = sub,
      .sm = sm,
      .an = an,
      .ac = ac,
      .avs = avs
    ))
  }

  j_agg <- quote(list(.sn = sum(.an), .sc = sum(.ac), .svs = sum(.avs)))
  agg <- dt[, eval(j_agg), by = c(cell_keys, ".sm")]
  agg[, ".cid" := .GRP, by = cell_keys]

  cid_agg <- agg$.cid
  first_r <- which(!duplicated(cid_agg))
  n_cells <- length(first_r)
  cell_year <- agg$year[first_r]
  cell_terr <- agg$territory[first_r]
  cell_sub <- if (all_sub_na) {
    rep.int(NA_character_, n_cells)
  } else {
    agg$sub_territory[first_r]
  }

  coll_n <- numeric(n_cells)
  coll_c <- numeric(n_cells)
  coll_vs <- numeric(n_cells)
  graze_n <- numeric(n_cells)
  graze_c <- numeric(n_cells)
  graze_vs <- numeric(n_cells)

  sm_agg <- agg$.sm
  is_c_agg <- sm_agg <= 3L
  if (any(is_c_agg)) {
    c_sub <- agg[is_c_agg]
    if (anyDuplicated(c_sub$.cid) == 0L) {
      ci <- c_sub$.cid
      coll_n[ci] <- c_sub$.sn
      coll_c[ci] <- c_sub$.sc
      coll_vs[ci] <- c_sub$.svs
    } else {
      j_c <- quote(list(.cn = sum(.sn), .cc = sum(.sc), .cv = sum(.svs)))
      c_tot <- c_sub[, eval(j_c), by = ".cid"]
      ci <- c_tot$.cid
      coll_n[ci] <- c_tot$.cn
      coll_c[ci] <- c_tot$.cc
      coll_vs[ci] <- c_tot$.cv
    }
  }
  if (any(!is_c_agg)) {
    g_sub <- agg[!is_c_agg]
    if (anyDuplicated(g_sub$.cid) == 0L) {
      gi <- g_sub$.cid
      graze_n[gi] <- g_sub$.sn
      graze_c[gi] <- g_sub$.sc
      graze_vs[gi] <- g_sub$.svs
    } else {
      j_g <- quote(list(.gn = sum(.sn), .gc = sum(.sc), .gv = sum(.svs)))
      g_tot <- g_sub[, eval(j_g), by = ".cid"]
      gi <- g_tot$.cid
      graze_n[gi] <- g_tot$.gn
      graze_c[gi] <- g_tot$.gc
      graze_vs[gi] <- g_tot$.gv
    }
  }

  cs_id <- (cid_agg - 1L) * 2L + data.table::fifelse(is_c_agg, 1L, 2L)
  ord_cs <- order(cs_id)
  cs_sorted <- cs_id[ord_cs]
  mt_labels <- c(valid_mt, valid_mt)
  ts_type <- c(mt_labels[sm_agg[ord_cs]], "Excreta")
  sn_sorted <- agg$.sn[ord_cs]
  stream_tot <- numeric(2L * n_cells)
  stream_tot[seq.int(1L, 2L * n_cells, by = 2L)] <- coll_n
  stream_tot[seq.int(2L, 2L * n_cells, by = 2L)] <- graze_n
  denom <- stream_tot[cs_sorted]
  share_v <- numeric(length(sn_sorted))
  pos_d <- denom > 0
  if (any(pos_d)) {
    share_v[pos_d] <- sn_sorted[pos_d] / denom[pos_d]
  }
  ts_share <- c(share_v, 1)

  cs_count <- tabulate(cs_sorted, nbins = 2L * n_cells)
  first_cs <- which(!duplicated(cs_sorted))
  cs_offset <- integer(2L * n_cells)
  cs_offset[cs_sorted[first_cs]] <- first_cs
  zero_cs <- which(cs_count == 0L)
  if (length(zero_cs) > 0L) {
    cs_count[zero_cs] <- 1L
    cs_offset[zero_cs] <- length(ts_type)
  }

  list(
    n_cells = n_cells,
    all_sub_na = all_sub_na,
    year = cell_year,
    territory = cell_terr,
    sub_territory = cell_sub,
    coll_n = coll_n,
    coll_c = coll_c,
    coll_vs = coll_vs,
    graze_n = graze_n,
    graze_c = graze_c,
    graze_vs = graze_vs,
    cs_count = cs_count,
    cs_offset = cs_offset,
    ts_type = ts_type,
    ts_share = ts_share
  )
}

.prepare_crop_layer <- function(crops, opt) {
  if (is.null(crops)) {
    cli::cli_abort("{.arg gridded} must include a {.field crops} layer.")
  }
  crops_in <- crops
  crops <- .ma_norm_sub(.ma_as_tibble(crops))
  weight_col <- if (opt$method == "crop_n_demand") {
    "crop_n_demand"
  } else {
    "manure_n_receptivity"
  }
  if (!rlang::has_name(crops, weight_col)) {
    cli::cli_abort(
      "{.field crops} needs {.field {weight_col}} for {.arg method} {.val {opt$method}}."
    )
  }
  .check_crop_weight(crops, weight_col)
  cap_n <- .compute_crop_caps(crops, opt)
  cols <- as.list(crops)
  cols$weight <- crops[[weight_col]]
  cols$cap_n <- cap_n
  out <- tibble::new_tibble(cols, nrow = nrow(crops))
  whep_carry_access(out, crops_in)
}

# The allocation weight must be finite and non-negative (whep#1043).
#
# `.fill_cropland()` divides by `sum(weight)` behind an `if_else(sum_w > 0,
# ...)` guard. That guard is safe only while the terms are non-negative: an
# IEEE sum of non-negative terms is exactly zero iff every term is zero, so no
# residue can manufacture a tiny positive denominator. A signed sum can --
# `sum(c(0.1, -0.3, 0.2))` is 2.78e-17, not 0 -- and the guard then takes the
# dividing branch on a denominator made entirely of rounding residue.
#
# Measured on a single 100 t N collection with caps that bind on nothing:
# weights `c(6, -4)` put 300 t N on one crop and -200 t N on the other, and
# `c(0.1, -0.3, 0.2)` gives shares of order 1e16 and 1200 / -2304 / 1200 t N
# plus 4 t of disposal. Both conserve N exactly, report `over_cap = FALSE` and
# emit no warning, so a mass-balance check downstream cannot see them.
#
# The precondition is not hypothetical: `.resolve_crop_caps()` below already
# `pmax()`es the sibling `crop_n_cap` because "the underlying growth model's
# own edge cases" emit negatives, and the same layer supplies the weight.
# `allocate_manure_to_land()` is exported, and its only in-repo caller
# (`soil_carbon_inputs.R`, `manure_n_receptivity = crop_area_ha`) is
# non-negative by construction -- so nothing on the pipeline path changes.
#
# Aborting rather than clamping to zero is deliberate, and follows
# `.check_applied_finite()` in this file: `pmax(weight, 0)` would silently
# reallocate a crop's manure to its neighbours, which is a share the caller
# should choose rather than discover.
.check_crop_weight <- function(crops, weight_col) {
  w <- crops[[weight_col]]
  bad <- unique(w[is.na(w) | !is.finite(w) | w < 0])
  if (length(bad) == 0L) {
    return(invisible(NULL))
  }
  shown <- utils::head(bad, 3)
  cli::cli_abort(
    c(
      "{.field {weight_col}} in {.field crops} must be finite and
       non-negative.",
      x = "{cli::qty(length(bad))}Rejected value{?s}: {.val {shown}}.",
      i = "A signed allocation weight turns the {.code sum(weight) > 0} guard
           into a cancellation test, so rounding residue decides whether the
           collected manure is divided by it."
    ),
    class = "whep_manure_weight_invalid"
  )
}

.check_cap_values <- function(
  vals,
  col,
  layer,
  allow_negative = FALSE,
  allow_na = FALSE
) {
  non_fin <- if (allow_na) {
    is.nan(vals) | is.infinite(vals)
  } else {
    !is.finite(vals)
  }
  bad_mask <- if (allow_negative) {
    non_fin
  } else {
    non_fin | (!is.na(vals) & vals < 0)
  }
  if (!any(bad_mask)) {
    return(invisible(NULL))
  }
  bad <- unique(vals[bad_mask])
  shown <- utils::head(bad, 3L)
  req <- if (allow_negative) "finite" else "finite and non-negative"
  cli::cli_abort(
    c(
      "{.field {col}} in {.field {layer}} must be {req}.",
      x = "{cli::qty(length(bad))}Rejected value{?s}: {.val {shown}}."
    ),
    class = "whep_manure_cap_invalid"
  )
}

# Caps: fixed_ceiling = rate x area (the legal ceiling, no tolerance); the
# uptake-based caps are the supplied potential/realised N x f_n_tolerance.
.compute_crop_caps <- function(crops, opt) {
  if (opt$cap_method == "fixed_ceiling") {
    if (!rlang::has_name(crops, "crop_area_ha")) {
      cli::cli_abort(
        "{.val fixed_ceiling} needs {.field crop_area_ha} in {.field crops}."
      )
    }
    area <- crops$crop_area_ha
    .check_cap_values(area, "crop_area_ha", "crops")
    cap_n <- opt$fixed_ceiling_kg_ha / 1000 * area
    .check_cap_values(cap_n, "crop_area_ha", "crops")
    return(cap_n)
  }
  if (!rlang::has_name(crops, "crop_n_cap")) {
    cli::cli_abort(
      "{.val {opt$cap_method}} needs a precomputed {.field crop_n_cap} in {.field crops}."
    )
  }
  raw_cap <- crops$crop_n_cap
  .check_cap_values(raw_cap, "crop_n_cap", "crops", allow_negative = TRUE)
  # A capacity can't be negative; the supplied crop_n_cap occasionally is,
  # from the underlying growth model's own edge cases.
  cap_n <- raw_cap * opt$f_n_tolerance
  .check_cap_values(cap_n, "crop_n_cap", "crops", allow_negative = TRUE)
  neg <- cap_n < 0
  if (any(neg)) {
    cap_n[neg] <- 0
  }
  cap_n
}

.prepare_grass_cap <- function(grass, opt) {
  if (is.null(grass)) {
    return(NULL)
  }
  grass_in <- grass
  grass <- .ma_norm_sub(.ma_as_tibble(grass))
  if (opt$cap_method == "fixed_ceiling") {
    if (!rlang::has_name(grass, "grass_area_ha")) {
      cli::cli_abort(
        "{.val fixed_ceiling} needs {.field grass_area_ha} in {.field grass}."
      )
    }
    area <- grass$grass_area_ha
    .check_cap_values(area, "grass_area_ha", "grass")
    grass_n_cap <- opt$fixed_ceiling_kg_ha / 1000 * area
    .check_cap_values(grass_n_cap, "grass_area_ha", "grass")
  } else {
    if (!rlang::has_name(grass, "grass_n_cap")) {
      cli::cli_abort(
        "{.val {opt$cap_method}} needs a precomputed {.field grass_n_cap} in {.field grass}."
      )
    }
    raw_cap <- grass$grass_n_cap
    .check_cap_values(
      raw_cap,
      "grass_n_cap",
      "grass",
      allow_negative = TRUE,
      allow_na = TRUE
    )
    # A capacity can't be negative; the supplied grass_n_cap occasionally is,
    # from the underlying growth model's own edge cases.
    grass_n_cap <- raw_cap * opt$f_n_tolerance
    .check_cap_values(
      grass_n_cap,
      "grass_n_cap",
      "grass",
      allow_negative = TRUE,
      allow_na = TRUE
    )
    neg <- !is.na(grass_n_cap) & grass_n_cap < 0
    if (any(neg)) {
      grass_n_cap[neg] <- 0
    }
  }
  out <- tibble::new_tibble(
    list(
      year = grass$year,
      territory = grass$territory,
      sub_territory = grass$sub_territory,
      grass_n_cap = grass_n_cap
    ),
    nrow = nrow(grass)
  )
  whep_carry_access(out, grass_in)
}

.ma_harmonize_key_pair <- function(x_vec, y_vec) {
  if (is.integer(x_vec) && is.double(y_vec)) {
    list(x = as.double(x_vec), y = y_vec)
  } else if (is.double(x_vec) && is.integer(y_vec)) {
    list(x = x_vec, y = as.double(y_vec))
  } else {
    list(x = x_vec, y = y_vec)
  }
}

.ma_build_join_keys <- function(streams, other, other_sub_na) {
  yr_pair <- .ma_harmonize_key_pair(streams$year, other$year)
  tr_pair <- .ma_harmonize_key_pair(streams$territory, other$territory)
  if (streams$all_sub_na && other_sub_na) {
    list(
      cols = c("year", "territory"),
      s_dt = data.table::setDT(list(year = yr_pair$x, territory = tr_pair$x)),
      o_dt = data.table::setDT(list(year = yr_pair$y, territory = tr_pair$y))
    )
  } else {
    list(
      cols = c("year", "territory", "sub_territory"),
      s_dt = data.table::setDT(list(
        year = yr_pair$x,
        territory = tr_pair$x,
        sub_territory = streams$sub_territory
      )),
      o_dt = data.table::setDT(list(
        year = yr_pair$y,
        territory = tr_pair$y,
        sub_territory = other$sub_territory
      ))
    )
  }
}

# Single room-weighted pass (analogue of the source implementation's organic
# amendment redistribution): proportional fill clamped to cap, then the clamped
# excess redistributed to remaining room.
.fill_cropland_fast <- function(streams, crops) {
  n_cells <- streams$n_cells
  n_crops <- nrow(crops)
  empty_placed <- numeric(n_cells)
  if (n_crops == 0L || n_cells == 0L) {
    return(list(
      cid = integer(),
      crop = crops$crop[0L],
      alloc_n = numeric(),
      placed_cell = empty_placed
    ))
  }
  keys <- .ma_build_join_keys(streams, crops, all(is.na(crops$sub_territory)))
  pos <- keys$s_dt[keys$o_dt, on = keys$cols, which = TRUE]
  .check_crops_joined_vec(pos, streams)

  keep <- which(!is.na(pos) & streams$coll_n[pos] > 0)
  if (length(keep) == 0L) {
    return(list(
      cid = integer(),
      crop = crops$crop[0L],
      alloc_n = numeric(),
      placed_cell = empty_placed
    ))
  }

  cid <- pos[keep]
  w <- as.numeric(crops$weight[keep])
  cap <- as.numeric(crops$cap_n[keep])
  cn <- streams$coll_n[cid]
  n_k <- length(cid)

  u_cid <- cid[!duplicated(cid)]
  sw_cell <- numeric(n_cells)
  sw_cell[u_cid] <- rowsum(w, cid, reorder = FALSE)[, 1L]
  sum_w <- sw_cell[cid]

  share <- numeric(n_k)
  pos_w <- sum_w > 0
  if (any(pos_w)) {
    share[pos_w] <- w[pos_w] / sum_w[pos_w]
  }
  a0 <- cn * share
  cap_lt <- !is.na(cap) & cap < a0
  if (any(cap_lt)) {
    a0[cap_lt] <- cap[cap_lt]
  }
  if (anyNA(cap)) {
    a0[is.na(cap)] <- NA_real_
  }
  room <- cap - a0

  ar_rs <- rowsum(cbind(a0, room), cid, reorder = FALSE)
  sa0_cell <- numeric(n_cells)
  sa0_cell[u_cid] <- ar_rs[, 1L]
  sr_cell <- numeric(n_cells)
  sr_cell[u_cid] <- ar_rs[, 2L]

  excess0 <- cn - sa0_cell[cid]
  sum_room <- sr_cell[cid]
  crop_alloc_n <- a0
  pos_r <- !is.na(sum_room) & sum_room > 0
  if (any(pos_r)) {
    rm_p <- room[pos_r]
    add_p <- excess0[pos_r] * rm_p / sum_room[pos_r]
    over_r <- !is.na(rm_p) & !is.na(add_p) & rm_p < add_p
    if (any(over_r)) {
      add_p[over_r] <- rm_p[over_r]
    }
    if (anyNA(rm_p)) {
      add_p[is.na(rm_p)] <- NA_real_
    }
    crop_alloc_n[pos_r] <- a0[pos_r] + add_p
  }

  placed_cell <- numeric(n_cells)
  placed_cell[u_cid] <- rowsum(crop_alloc_n, cid, reorder = FALSE)[, 1L]

  list(
    cid = cid,
    crop = crops$crop[keep],
    alloc_n = crop_alloc_n,
    placed_cell = placed_cell
  )
}

# A crop layer keyed on another territory vocabulary (an ISO3 against the
# stringified `area_code` estimate_n_excretion() writes, a cell id against a
# polity) joins no stream. Every crop then receives nothing, and the whole
# collected pool leaves through the grassland spill or the disposal path: N, C
# and VS are still conserved to the tonne and `over_cap` stays FALSE on every
# grassland row, so no mass balance downstream can see that cropland got no
# manure at all (whep#1034). Only judged when some collected manure exists and
# the layer has rows, so a grazing-only run and an empty layer are left alone.
.check_crops_joined_vec <- function(pos, streams) {
  n_crops <- length(pos)
  if (n_crops == 0L || !any(streams$coll_n > 0)) {
    return(invisible(NULL))
  }
  check_inputs_supplied(
    tibble::new_tibble(list(coll_n = streams$coll_n[pos]), nrow = n_crops),
    c(collected_manure_on_cropland = "coll_n"),
    details = c(
      i = "No {.field crops} row shares a {.field year}, {.field territory}
           and {.field sub_territory} with collected manure.",
      i = "Key the crop layer on the same {.field territory} as
           {.arg applied}."
    )
  )
}

# Collected N not placed on cropland spills to grassland up to its cap; the rest
# is residual handed to the disposal path.
.grass_leftover_fast <- function(streams, placed_cell, grass_cap) {
  n_cells <- streams$n_cells
  leftover_n <- streams$coll_n - placed_cell
  if (is.null(grass_cap) || nrow(grass_cap) == 0L || n_cells == 0L) {
    grass_cap_n <- numeric(n_cells)
    grass_alloc <- pmin(leftover_n, grass_cap_n)
    return(list(
      cid = seq_len(n_cells),
      grass_alloc = grass_alloc,
      residual = leftover_n - grass_alloc
    ))
  }

  keys <- .ma_build_join_keys(
    streams,
    grass_cap,
    all(is.na(grass_cap$sub_territory))
  )
  if (anyDuplicated(keys$o_dt) == 0L) {
    g_keys <- keys$o_dt
    g_caps <- grass_cap$grass_n_cap
  } else {
    # Aggregate duplicate grassland keys before joining so each cell's leftover
    # is matched at most once and mass conservation holds strictly.
    g_dt <- keys$o_dt
    by_cols <- keys$cols
    gc_raw <- as.numeric(grass_cap$grass_n_cap)
    gc_raw[is.na(gc_raw)] <- 0
    data.table::set(g_dt, j = ".gc", value = gc_raw)
    g_agg <- g_dt[, lapply(.SD, sum), by = by_cols, .SDcols = ".gc"]
    g_caps <- g_agg[[".gc"]]
    g_keys <- g_agg[, by_cols, with = FALSE]
  }

  g_pos <- g_keys[keys$s_dt, on = keys$cols, which = TRUE]
  joined_flag <- rep.int(NA_real_, n_cells)
  matched <- !is.na(g_pos)
  if (any(matched)) {
    joined_flag[matched] <- 1
  }
  .check_grass_joined_vec(joined_flag, nrow(grass_cap))
  grass_cap_n <- numeric(n_cells)
  if (any(matched)) {
    gc_vals <- g_caps[g_pos[matched]]
    gc_vals[is.na(gc_vals)] <- 0
    grass_cap_n[matched] <- gc_vals
  }

  grass_alloc <- pmin(leftover_n, grass_cap_n)
  list(
    cid = seq_len(n_cells),
    grass_alloc = grass_alloc,
    residual = leftover_n - grass_alloc
  )
}

# A supplied grassland layer that joins no stream reads, after the coalesce
# below, exactly like the documented "no grassland sink": cap zero everywhere,
# so the spill that should land on grassland goes to disposal or is over-applied
# on cropland, and the allocation still conserves N exactly (whep#1034). Absent
# grassland (`grass = NULL`) stays a legitimate zero-cap choice; a layer that was
# passed and matched nothing is a key mismatch. The test is on the join, not on
# the cap's value, because a cap floored to zero is a real answer.
.check_grass_joined_vec <- function(joined_flag, n_grass) {
  if (n_grass == 0L) {
    return(invisible(NULL))
  }
  check_inputs_supplied(
    tibble::new_tibble(
      list(grass_layer_joined = joined_flag),
      nrow = length(joined_flag)
    ),
    c(grassland_cap = "grass_layer_joined"),
    details = c(
      i = "No {.field grass} row shares a {.field year}, {.field territory}
           and {.field sub_territory} with {.arg applied}.",
      i = "Pass {.code grass = NULL} to allocate with no grassland sink."
    )
  )
}

.assemble_and_attach_types <- function(streams, cropland, leftover, opt) {
  n1 <- length(cropland$cid)
  c1_cid <- cropland$cid
  c1_lu <- rep.int("Cropland", n1)
  c1_crop <- cropland$crop
  c1_n <- cropland$alloc_n
  c1_oc <- rep.int(FALSE, n1)

  gs_i <- which(leftover$grass_alloc > 1e-12)
  n2 <- length(gs_i)
  c2_cid <- leftover$cid[gs_i]
  c2_lu <- rep.int("Grassland", n2)
  c2_crop <- rep.int(NA_character_, n2)
  c2_n <- leftover$grass_alloc[gs_i]
  c2_oc <- rep.int(FALSE, n2)

  rem_i <- which(leftover$residual > 1e-12)
  n_rem <- length(rem_i)
  if (n_rem == 0L) {
    c3_cid <- integer()
    c3_lu <- character()
    c3_crop <- character()
    c3_n <- numeric()
    c3_oc <- logical()
  } else if (identical(opt$disposal_method, "split_fates")) {
    shares <- opt$residual_fate_shares
    lu_map <- .residual_fate_land_uses()
    n_fates <- length(shares)
    c3_cid <- rep.int(leftover$cid[rem_i], n_fates)
    c3_lu <- rep(unname(lu_map[names(shares)]), each = n_rem)
    c3_crop <- rep.int(NA_character_, n_rem * n_fates)
    c3_n <- rep.int(leftover$residual[rem_i], n_fates) *
      rep(unname(shares), each = n_rem)
    c3_oc <- rep.int(TRUE, n_rem * n_fates)
  } else {
    fate <- switch(
      opt$disposal_method,
      over_apply_local = list(land_use = "Cropland", over_cap = TRUE),
      polity_room = list(land_use = "Cropland", over_cap = TRUE),
      unmanaged_disposal = list(land_use = "Disposal", over_cap = FALSE),
      retain_unallocated = list(land_use = "Unallocated", over_cap = FALSE)
    )
    c3_cid <- leftover$cid[rem_i]
    c3_lu <- rep.int(fate$land_use, n_rem)
    c3_crop <- rep.int(NA_character_, n_rem)
    c3_n <- leftover$residual[rem_i]
    c3_oc <- rep.int(fate$over_cap, n_rem)
  }

  coll_cid <- c(c1_cid, c2_cid, c3_cid)
  coll_n_v <- c(c1_n, c2_n, c3_n)
  n_coll <- length(coll_cid)

  cn_s <- streams$coll_n
  c_ratio <- numeric(streams$n_cells)
  vs_ratio <- numeric(streams$n_cells)
  pos_cn <- cn_s > 0
  if (any(pos_cn)) {
    c_ratio[pos_cn] <- streams$coll_c[pos_cn] / cn_s[pos_cn]
    vs_ratio[pos_cn] <- streams$coll_vs[pos_cn] / cn_s[pos_cn]
  }
  coll_c_v <- coll_n_v * c_ratio[coll_cid]
  coll_vs_v <- coll_n_v * vs_ratio[coll_cid]

  gz_i <- which(streams$graze_n > 1e-12)
  n_gz <- length(gz_i)
  n_pool <- n_coll + n_gz

  if (n_pool == 0L) {
    return(tibble::new_tibble(
      list(
        year = streams$year[0L],
        territory = streams$territory[0L],
        sub_territory = character(),
        land_use = character(),
        crop = character(),
        source_stream = character(),
        manure_type = character(),
        applied_n = numeric(),
        applied_c = numeric(),
        applied_vs = numeric(),
        over_cap = logical(),
        method_allocation = character(),
        method_cap = character(),
        disposal_method = character()
      ),
      nrow = 0L
    ))
  }

  p_cid <- c(coll_cid, gz_i)
  p_lu <- c(c1_lu, c2_lu, c3_lu, rep.int("Grassland", n_gz))
  p_crop <- c(c1_crop, c2_crop, c3_crop, rep.int(NA_character_, n_gz))
  p_st <- c(rep.int("collected", n_coll), rep.int("grazing", n_gz))
  p_n <- c(coll_n_v, streams$graze_n[gz_i])
  p_c <- c(coll_c_v, streams$graze_c[gz_i])
  p_vs <- c(coll_vs_v, streams$graze_vs[gz_i])
  p_oc <- c(c1_oc, c2_oc, c3_oc, rep.int(FALSE, n_gz))
  p_cs <- (p_cid - 1L) * 2L + c(rep.int(1L, n_coll), rep.int(2L, n_gz))

  n_rep <- streams$cs_count[p_cs]
  off_v <- streams$cs_offset[p_cs]
  if (all(n_rep == 1L)) {
    out_cid <- p_cid
    ts_idx <- off_v
    sh <- streams$ts_share[ts_idx]
    out_lu <- p_lu
    out_crop <- p_crop
    out_st <- p_st
    out_oc <- p_oc
    out_n <- p_n * sh
    out_c <- p_c * sh
    out_vs <- p_vs * sh
    out_mt <- streams$ts_type[ts_idx]
  } else {
    exp_idx <- rep.int(seq_len(n_pool), n_rep)
    ts_idx <- rep.int(off_v, n_rep) + sequence(n_rep) - 1L
    out_cid <- p_cid[exp_idx]
    sh <- streams$ts_share[ts_idx]
    out_lu <- p_lu[exp_idx]
    out_crop <- p_crop[exp_idx]
    out_st <- p_st[exp_idx]
    out_oc <- p_oc[exp_idx]
    out_n <- p_n[exp_idx] * sh
    out_c <- p_c[exp_idx] * sh
    out_vs <- p_vs[exp_idx] * sh
    out_mt <- streams$ts_type[ts_idx]
  }

  n_out <- length(out_cid)
  tibble::new_tibble(
    list(
      year = streams$year[out_cid],
      territory = streams$territory[out_cid],
      sub_territory = streams$sub_territory[out_cid],
      land_use = out_lu,
      crop = out_crop,
      source_stream = out_st,
      manure_type = out_mt,
      applied_n = out_n,
      applied_c = out_c,
      applied_vs = out_vs,
      over_cap = out_oc,
      method_allocation = rep.int(opt$method, n_out),
      method_cap = rep.int(opt$cap_method, n_out),
      disposal_method = rep.int(opt$disposal_method, n_out)
    ),
    nrow = n_out
  )
}

.warn_disposal_fast <- function(streams, leftover) {
  coll_v <- streams$coll_n[leftover$cid]
  bad <- which(coll_v > 0 & leftover$residual / coll_v > 0.05)
  if (length(bad) > 0L) {
    terr_bad <- unique(streams$territory[leftover$cid[bad]])
    cli::cli_warn(
      "Manure disposal exceeds 5% of collected N in {length(bad)} polit{?y/ies}: {.val {terr_bad}}."
    )
  }
  invisible(NULL)
}

.extract_manure_applied <- function(applied) {
  if (
    is.list(applied) &&
      !is.data.frame(applied) &&
      is.data.frame(applied$applied)
  ) {
    return(.ma_norm_sub(.ma_as_tibble(applied$applied)))
  }
  if (!is.data.frame(applied)) {
    cli::cli_abort(
      "{.arg applied} must be a tibble or a {.fun build_livestock_nutrient_flows} list."
    )
  }
  .ma_norm_sub(.ma_as_tibble(applied))
}

.check_fate_summary_args <- function(tbl, group_by, tol) {
  req <- c("land_use", "applied_n")
  miss <- req[!req %in% names(tbl)]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg applied} is missing column{?s}: {.val {miss}}.")
  }
  if (!is.null(group_by)) {
    if (!is.character(group_by) || anyNA(group_by)) {
      cli::cli_abort(
        "{.arg group_by} must be a character vector or {.code NULL}."
      )
    }
    miss_g <- setdiff(group_by, names(tbl))
    if (length(miss_g) > 0L) {
      cli::cli_abort(
        "{.arg group_by} column{?s} not found in {.arg applied}: {.val {miss_g}}."
      )
    }
  }
  if (
    !is.numeric(tol) ||
      is.logical(tol) ||
      length(tol) != 1L ||
      !is.finite(tol) ||
      tol < 0
  ) {
    cli::cli_abort("{.arg tol} must be a finite non-negative numeric scalar.")
  }
  valid <- .valid_manure_land_uses()
  lu <- tbl$land_use
  bad_idx <- if (is.character(lu)) {
    is.na(data.table::chmatch(lu, valid))
  } else {
    is.na(lu) | !lu %in% valid
  }
  if (any(bad_idx)) {
    bad_lu <- unique(lu[bad_idx])
    cli::cli_abort(
      c(
        "Unexpected {.field land_use} value{?s}: {.val {bad_lu}}.",
        i = "Expected one of {.val {valid}}."
      ),
      class = "whep_manure_fate_unknown_land_use"
    )
  }
  invisible(NULL)
}

.ma_masked_num <- function(x, mask) {
  out <- numeric(length(x))
  if (any(mask)) {
    out[mask] <- x[mask]
  }
  out
}

.summarise_manure_fates_tbl <- function(tbl, group_by) {
  has_c <- rlang::has_name(tbl, "applied_c")
  has_vs <- rlang::has_name(tbl, "applied_vs")
  has_oc <- rlang::has_name(tbl, "over_cap")
  n <- nrow(tbl)
  lu <- tbl$land_use
  an <- as.numeric(tbl$applied_n)
  is_crop <- lu == "Cropland"
  is_grass <- lu == "Grassland"
  is_fn <- lu == "Forest_Natural"
  is_disp <- lu == "Disposal"
  is_unall <- lu == "Unallocated"
  is_ag <- is_crop | is_grass
  is_non_ag <- is_fn | is_disp | is_unall
  is_oc <- if (has_oc) tbl$over_cap %in% TRUE else logical(n)

  if (is.null(group_by) || length(group_by) == 0L) {
    ag_n <- sum(an[is_ag])
    non_ag_n <- sum(an[is_non_ag])
    total_n <- sum(an)
    cols <- list(
      cropland_n = sum(an[is_crop]),
      grassland_n = sum(an[is_grass]),
      forest_natural_n = sum(an[is_fn]),
      disposal_n = sum(an[is_disp]),
      unallocated_n = sum(an[is_unall]),
      ag_n = ag_n,
      non_ag_n = non_ag_n,
      total_n = total_n,
      over_cap_n = if (has_oc) sum(an[is_oc]) else NA_real_,
      reconciliation_diff_n = total_n - (ag_n + non_ag_n)
    )
    if (has_c) {
      ac <- as.numeric(tbl$applied_c)
      cols$ag_c <- sum(ac[is_ag])
      cols$non_ag_c <- sum(ac[is_non_ag])
      cols$total_c <- sum(ac)
    }
    if (has_vs) {
      avs <- as.numeric(tbl$applied_vs)
      cols$ag_vs <- sum(avs[is_ag])
      cols$non_ag_vs <- sum(avs[is_non_ag])
      cols$total_vs <- sum(avs)
    }
    return(tibble::new_tibble(cols, nrow = 1L))
  }

  if (n == 0L) {
    cols <- c(
      lapply(as.list(tbl)[group_by], `[`, 0L),
      list(
        cropland_n = numeric(),
        grassland_n = numeric(),
        forest_natural_n = numeric(),
        disposal_n = numeric(),
        unallocated_n = numeric(),
        ag_n = numeric(),
        non_ag_n = numeric(),
        total_n = numeric(),
        over_cap_n = numeric(),
        reconciliation_diff_n = numeric()
      )
    )
    if (has_c) {
      cols$ag_c <- numeric()
      cols$non_ag_c <- numeric()
      cols$total_c <- numeric()
    }
    if (has_vs) {
      cols$ag_vs <- numeric()
      cols$non_ag_vs <- numeric()
      cols$total_vs <- numeric()
    }
    return(tibble::new_tibble(cols, nrow = 0L))
  }

  dt_cols <- c(
    as.list(tbl)[group_by],
    list(
      cropland_n = .ma_masked_num(an, is_crop),
      grassland_n = .ma_masked_num(an, is_grass),
      forest_natural_n = .ma_masked_num(an, is_fn),
      disposal_n = .ma_masked_num(an, is_disp),
      unallocated_n = .ma_masked_num(an, is_unall),
      ag_n = .ma_masked_num(an, is_ag),
      non_ag_n = .ma_masked_num(an, is_non_ag),
      total_n = an
    )
  )
  sum_cols <- c(
    "cropland_n",
    "grassland_n",
    "forest_natural_n",
    "disposal_n",
    "unallocated_n",
    "ag_n",
    "non_ag_n",
    "total_n"
  )
  if (has_oc) {
    dt_cols$over_cap_n <- .ma_masked_num(an, is_oc)
    sum_cols <- c(sum_cols, "over_cap_n")
  }
  if (has_c) {
    ac <- as.numeric(tbl$applied_c)
    dt_cols$ag_c <- .ma_masked_num(ac, is_ag)
    dt_cols$non_ag_c <- .ma_masked_num(ac, is_non_ag)
    dt_cols$total_c <- ac
    sum_cols <- c(sum_cols, "ag_c", "non_ag_c", "total_c")
  }
  if (has_vs) {
    avs <- as.numeric(tbl$applied_vs)
    dt_cols$ag_vs <- .ma_masked_num(avs, is_ag)
    dt_cols$non_ag_vs <- .ma_masked_num(avs, is_non_ag)
    dt_cols$total_vs <- avs
    sum_cols <- c(sum_cols, "ag_vs", "non_ag_vs", "total_vs")
  }

  dt <- data.table::setDT(dt_cols)
  agg <- dt[, lapply(.SD, sum), by = group_by, .SDcols = sum_cols]
  n_out <- nrow(agg)
  out_cols <- as.list(agg)[c(
    group_by,
    "cropland_n",
    "grassland_n",
    "forest_natural_n",
    "disposal_n",
    "unallocated_n",
    "ag_n",
    "non_ag_n",
    "total_n"
  )]
  out_cols$over_cap_n <- if (has_oc) {
    agg$over_cap_n
  } else {
    rep.int(NA_real_, n_out)
  }
  out_cols$reconciliation_diff_n <- out_cols$total_n -
    (out_cols$ag_n + out_cols$non_ag_n)
  if (has_c) {
    out_cols$ag_c <- agg$ag_c
    out_cols$non_ag_c <- agg$non_ag_c
    out_cols$total_c <- agg$total_c
  }
  if (has_vs) {
    out_cols$ag_vs <- agg$ag_vs
    out_cols$non_ag_vs <- agg$non_ag_vs
    out_cols$total_vs <- agg$total_vs
  }
  tibble::new_tibble(out_cols, nrow = n_out)
}

.reconcile_field_available <- function(
  summary,
  field_available,
  group_by,
  tol,
  has_over_cap = TRUE
) {
  if (!is.data.frame(field_available)) {
    cli::cli_abort("{.arg field_available} must be a data frame or tibble.")
  }
  fa <- .ma_norm_sub(.ma_as_tibble(field_available))
  req <- c("applied_n", group_by %||% character())
  miss <- req[!req %in% names(fa)]
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg field_available} is missing column{?s}: {.val {miss}}."
    )
  }
  if (is.null(group_by) || length(group_by) == 0L) {
    fa_n <- sum(fa$applied_n)
    diff_n <- summary$total_n - fa_n
    cols <- as.list(summary)
    cols$field_available_n <- rep.int(fa_n, nrow(summary))
    cols$field_available_diff_n <- diff_n
    cols$balanced <- abs(diff_n) <= tol &
      abs(summary$reconciliation_diff_n) <= tol
    return(tibble::new_tibble(cols, nrow = nrow(summary)))
  }

  fa_dt <- data.table::setDT(c(
    as.list(fa)[group_by],
    list(.an = as.numeric(fa$applied_n))
  ))
  fa_agg <- fa_dt[,
    eval(quote(list(field_available_n = sum(.an)))),
    by = group_by
  ]

  s_dt <- data.table::setDT(as.list(summary))
  for (col in group_by) {
    pair <- .ma_harmonize_key_pair(s_dt[[col]], fa_agg[[col]])
    data.table::set(s_dt, j = col, value = pair$x)
    data.table::set(fa_agg, j = col, value = pair$y)
  }

  data.table::set(s_dt, j = ".ma_in_alloc", value = rep.int(TRUE, nrow(s_dt)))
  data.table::set(
    fa_agg,
    j = ".ma_in_fa",
    value = rep.int(TRUE, nrow(fa_agg))
  )

  merged <- merge(s_dt, fa_agg, by = group_by, all = TRUE, sort = FALSE)
  miss_alloc <- is.na(merged[[".ma_in_alloc"]])
  miss_fa <- is.na(merged[[".ma_in_fa"]])
  num_cols <- setdiff(names(summary), group_by)
  zero_cols <- if (has_over_cap) num_cols else setdiff(num_cols, "over_cap_n")
  out_cols <- as.list(merged)
  out_cols[[".ma_in_alloc"]] <- NULL
  out_cols[[".ma_in_fa"]] <- NULL
  if (any(miss_alloc)) {
    for (col in zero_cols) {
      v <- out_cols[[col]]
      v[miss_alloc] <- 0
      out_cols[[col]] <- v
    }
  }
  if (any(miss_fa)) {
    v <- out_cols[["field_available_n"]]
    v[miss_fa] <- 0
    out_cols[["field_available_n"]] <- v
  }
  out_cols$field_available_diff_n <- out_cols$total_n -
    out_cols$field_available_n
  out_cols$balanced <- abs(out_cols$field_available_diff_n) <= tol &
    abs(out_cols$reconciliation_diff_n) <= tol
  tibble::new_tibble(out_cols, nrow = nrow(merged))
}

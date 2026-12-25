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
  streams <- .aggregate_applied_streams(applied)
  type_shares <- .manure_type_shares(applied)
  crops <- .prepare_crop_layer(gridded[["crops"]], opt)
  grass_cap <- .prepare_grass_cap(gridded[["grass"]], opt)
  cropland <- .fill_cropland(streams, crops)
  .assemble_allocation(streams, cropland, grass_cap, opt) |>
    .reattach_manure_type(type_shares)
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
    return(summary)
  }
  .reconcile_field_available(
    summary,
    field_available,
    group_by,
    tol,
    has_over_cap = rlang::has_name(tbl, "over_cap")
  )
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
  miss <- req[!purrr::map_lgl(req, ~ rlang::has_name(applied, .x))]
  if (length(miss) > 0) {
    cli::cli_abort("{.arg applied} is missing column{?s}: {.val {miss}}.")
  }
  invisible(NULL)
}

# The stream label is a branch key: only "collected" and "grazing" are summed,
# so an unexpected value would be dropped (silent mass loss). Abort instead.
.check_streams <- function(applied) {
  bad <- setdiff(unique(applied$stream), c("collected", "grazing"))
  if (length(bad) > 0) {
    valid <- c("collected", "grazing")
    cli::cli_abort(
      "Unexpected {.field stream} value(s): {.val {bad}}. Expected {.val {valid}}."
    )
  }
  invisible(NULL)
}

# .aggregate_applied_streams() and .manure_type_shares() both sum applied_n /
# applied_c / applied_vs without na.rm (whep#226). On the internal driver
# path (build_livestock_nutrient_flows()) that sum is never NA: measured on
# real 1970 and 2010 national runs, zero of the ~462k applied_management_
# losses() rows carry an NA in any of the three columns, at any of the two
# aggregation sites downstream. But allocate_manure_to_land() is exported, so
# an external caller can hand it a tibble with a genuine NA. Adding na.rm
# there would be the wrong fix either way: a whole-NA group would silently
# become a fabricated 0 instead of staying missing, exactly the trap #972
# documents. Aborting here catches the bad input before it can poison an
# aggregated total (or, worse, silently zero one), the same choice
# apply_management_losses() already makes for its own loss fractions.
.check_applied_finite <- function(applied) {
  cols <- c("applied_n", "applied_c", "applied_vs")
  bad <- purrr::map_lgl(cols, ~ any(!is.finite(applied[[.x]])))
  if (any(bad)) {
    cli::cli_abort(
      "{.arg applied} has non-finite value{?s} in column{?s}:
       {.val {cols[bad]}}.",
      class = "whep_manure_applied_non_finite"
    )
  }
  invisible(NULL)
}

# Collapse the per-system manure to per-polity collected and grazing totals.
# The capacity-filling math (crop caps, grassland spillover, disposal) stays
# pooled across manure_type here; the per-manure_type split is reattached
# downstream from .manure_type_shares(), the same proportional-share pattern
# .stream_ratios() already uses for applied_c/applied_vs.
.aggregate_applied_streams <- function(applied) {
  dt <- data.table::setDT(as.list(.ma_norm_sub(applied)))
  is_c <- dt$stream == "collected"
  is_g <- dt$stream == "grazing"
  dt[, `:=`(
    .cn = data.table::fifelse(is_c, as.numeric(applied_n), 0),
    .cc = data.table::fifelse(is_c, as.numeric(applied_c), 0),
    .cv = data.table::fifelse(is_c, as.numeric(applied_vs), 0),
    .gn = data.table::fifelse(is_g, as.numeric(applied_n), 0),
    .gc = data.table::fifelse(is_g, as.numeric(applied_c), 0),
    .gv = data.table::fifelse(is_g, as.numeric(applied_vs), 0)
  )]
  out <- dt[,
    .(
      coll_n = sum(.cn),
      coll_c = sum(.cc),
      coll_vs = sum(.cv),
      graze_n = sum(.gn),
      graze_c = sum(.gc),
      graze_vs = sum(.gv)
    ),
    by = c("year", "territory", "sub_territory")
  ]
  .ma_dt_to_tibble(out)
}

.ma_norm_sub <- function(x) {
  if (rlang::has_name(x, "sub_territory") && !is.character(x$sub_territory)) {
    x$sub_territory <- as.character(x$sub_territory)
  }
  x
}

.ma_dt_to_tibble <- function(dt) {
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::as_tibble(dt)
}

# Per-(year, territory, sub_territory, stream, manure_type) share of that
# stream's pooled N. A missing manure_type column (e.g. a caller that has not
# adopted the field yet) is treated as a single implicit "Excreta" bucket, so
# the reattachment step is a no-op share of 1 and every existing aggregate
# total is untouched.
.manure_type_shares <- function(applied) {
  dt <- data.table::setDT(as.list(.ma_norm_sub(applied)))
  if (!rlang::has_name(dt, "manure_type")) {
    dt[, manure_type := "Excreta"]
  }
  valid <- c("Excreta", "Solid", "Liquid")
  mt <- dt$manure_type
  bad <- unique(mt[is.na(mt) | !mt %in% valid])
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "Unexpected or missing {.field manure_type} value{?s}: {.val {bad}}.",
      i = "Expected one of {.val Excreta}, {.val Solid} or {.val Liquid}."
    ))
  }
  out <- dt[,
    .(type_n = sum(applied_n)),
    by = c("year", "territory", "sub_territory", "stream", "manure_type")
  ]
  out[,
    stream_n := sum(type_n),
    by = c("year", "territory", "sub_territory", "stream")
  ]
  out[, share := data.table::fifelse(stream_n > 0, type_n / stream_n, 0)]
  out[, c("type_n", "stream_n") := NULL]
  .ma_dt_to_tibble(out)
}

# Split each pooled allocation row's N/C/VS across manure_type in proportion
# to that manure_type's share of the row's source_stream (collected/grazing)
# pooled N for the same cell; a cell/stream with zero total N (share table has
# no matching rows, e.g. a "Disposal"/"Unallocated" cell whose stream never
# had positive pooled N) keeps a single "Excreta"-labelled row so mass is
# never silently dropped.
.reattach_manure_type <- function(allocation, type_shares) {
  a_dt <- data.table::setDT(as.list(allocation))
  a_dt[, .ma_row_id := .I]
  s_dt <- data.table::setDT(as.list(type_shares))
  data.table::setnames(s_dt, "stream", "source_stream")
  by_cols <- c("year", "territory", "sub_territory", "source_stream")
  joined <- s_dt[a_dt, on = by_cols, allow.cartesian = TRUE]
  unmatched <- is.na(joined$manure_type)
  if (any(unmatched)) {
    joined[unmatched, `:=`(manure_type = "Excreta", share = 1)]
  }
  joined[, `:=`(
    applied_n = applied_n * share,
    applied_c = applied_c * share,
    applied_vs = applied_vs * share
  )]
  data.table::setorderv(joined, ".ma_row_id")
  joined[, c(".ma_row_id", "share") := NULL]
  cols <- names(allocation)
  pos <- match("source_stream", cols)
  out_cols <- append(cols, "manure_type", after = pos)
  data.table::setcolorder(joined, out_cols)
  .ma_dt_to_tibble(joined)
}

.prepare_crop_layer <- function(crops, opt) {
  if (is.null(crops)) {
    cli::cli_abort("{.arg gridded} must include a {.field crops} layer.")
  }
  crops <- .ma_norm_sub(tibble::as_tibble(crops))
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
  crops |>
    dplyr::mutate(weight = .data[[weight_col]]) |>
    .resolve_crop_caps(opt)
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

# Caps: fixed_ceiling = rate x area (the legal ceiling, no tolerance); the
# uptake-based caps are the supplied potential/realised N x f_n_tolerance.
.resolve_crop_caps <- function(crops, opt) {
  if (opt$cap_method == "fixed_ceiling") {
    if (!rlang::has_name(crops, "crop_area_ha")) {
      cli::cli_abort(
        "{.val fixed_ceiling} needs {.field crop_area_ha} in {.field crops}."
      )
    }
    return(dplyr::mutate(
      crops,
      cap_n = opt$fixed_ceiling_kg_ha / 1000 * .data$crop_area_ha
    ))
  }
  if (!rlang::has_name(crops, "crop_n_cap")) {
    cli::cli_abort(
      "{.val {opt$cap_method}} needs a precomputed {.field crop_n_cap} in {.field crops}."
    )
  }
  # A capacity can't be negative; the supplied crop_n_cap occasionally is,
  # from the underlying growth model's own edge cases.
  dplyr::mutate(
    crops,
    cap_n = pmax(.data$crop_n_cap * opt$f_n_tolerance, 0)
  )
}

.prepare_grass_cap <- function(grass, opt) {
  if (is.null(grass)) {
    return(NULL)
  }
  grass <- .ma_norm_sub(tibble::as_tibble(grass))
  if (opt$cap_method == "fixed_ceiling") {
    if (!rlang::has_name(grass, "grass_area_ha")) {
      cli::cli_abort(
        "{.val fixed_ceiling} needs {.field grass_area_ha} in {.field grass}."
      )
    }
    grass <- dplyr::mutate(
      grass,
      grass_n_cap = opt$fixed_ceiling_kg_ha / 1000 * .data$grass_area_ha
    )
  } else {
    if (!rlang::has_name(grass, "grass_n_cap")) {
      cli::cli_abort(
        "{.val {opt$cap_method}} needs a precomputed {.field grass_n_cap} in {.field grass}."
      )
    }
    # A capacity can't be negative; the supplied grass_n_cap occasionally is,
    # from the underlying growth model's own edge cases.
    grass <- dplyr::mutate(
      grass,
      grass_n_cap = pmax(.data$grass_n_cap * opt$f_n_tolerance, 0)
    )
  }
  dplyr::select(grass, "year", "territory", "sub_territory", "grass_n_cap")
}

# Single room-weighted pass (analogue of the source implementation's organic
# amendment redistribution): proportional fill clamped to cap, then the clamped
# excess redistributed to remaining room.
.fill_cropland <- function(streams, crops) {
  by_cols <- c("year", "territory", "sub_territory")
  c_dt <- data.table::setDT(as.list(crops))
  s_dt <- data.table::setDT(as.list(streams[c(by_cols, "coll_n")]))
  joined <- s_dt[c_dt, on = by_cols, allow.cartesian = TRUE]
  .check_crops_joined(joined, streams)
  joined <- joined[!is.na(coll_n) & coll_n > 0]
  if (nrow(joined) == 0L) {
    joined[, `:=`(
      sum_w = numeric(),
      share = numeric(),
      a0 = numeric(),
      excess0 = numeric(),
      room = numeric(),
      sum_room = numeric(),
      crop_alloc_n = numeric()
    )]
    return(.ma_dt_to_tibble(joined))
  }
  joined[, sum_w := sum(weight), by = by_cols]
  joined[, share := data.table::fifelse(sum_w > 0, weight / sum_w, 0)]
  joined[, a0 := pmin(cap_n, coll_n * share)]
  joined[, room := cap_n - a0]
  joined[,
    `:=`(
      excess0 = coll_n - sum(a0),
      sum_room = sum(room)
    ),
    by = by_cols
  ]
  joined[,
    crop_alloc_n := a0 +
      data.table::fifelse(
        sum_room > 0,
        pmin(room, excess0 * room / sum_room),
        0
      )
  ]
  .ma_dt_to_tibble(joined)
}

# A crop layer keyed on another territory vocabulary (an ISO3 against the
# stringified `area_code` estimate_n_excretion() writes, a cell id against a
# polity) joins no stream. Every crop then receives nothing, and the whole
# collected pool leaves through the grassland spill or the disposal path: N, C
# and VS are still conserved to the tonne and `over_cap` stays FALSE on every
# grassland row, so no mass balance downstream can see that cropland got no
# manure at all (whep#1034). Only judged when some collected manure exists and
# the layer has rows, so a grazing-only run and an empty layer are left alone.
.check_crops_joined <- function(joined, streams) {
  if (nrow(joined) == 0L || !any(streams$coll_n > 0)) {
    return(joined)
  }
  check_inputs_supplied(
    joined,
    c(collected_manure_on_cropland = "coll_n"),
    details = c(
      i = "No {.field crops} row shares a {.field year}, {.field territory}
           and {.field sub_territory} with collected manure.",
      i = "Key the crop layer on the same {.field territory} as
           {.arg applied}."
    )
  )
}

.assemble_allocation <- function(streams, cropland, grass_cap, opt) {
  ratios <- .stream_ratios(streams)
  crop_rows <- dplyr::transmute(
    cropland,
    year = .data$year,
    territory = .data$territory,
    sub_territory = .data$sub_territory,
    land_use = "Cropland",
    crop = .data$crop,
    source_stream = "collected",
    applied_n = .data$crop_alloc_n,
    over_cap = FALSE
  )
  leftover <- .grass_leftover(streams, cropland, grass_cap)
  .warn_disposal(leftover)
  grass_spill <- leftover |>
    dplyr::filter(.data$grass_alloc > 1e-12) |>
    dplyr::transmute(
      year = .data$year,
      territory = .data$territory,
      sub_territory = .data$sub_territory,
      land_use = "Grassland",
      crop = NA_character_,
      source_stream = "collected",
      applied_n = .data$grass_alloc,
      over_cap = FALSE
    )
  collected_rows <- dplyr::bind_rows(
    crop_rows,
    grass_spill,
    .disposal_rows(leftover, opt)
  ) |>
    dplyr::left_join(ratios, by = c("year", "territory", "sub_territory")) |>
    dplyr::mutate(
      applied_c = .data$applied_n * .data$coll_c_per_n,
      applied_vs = .data$applied_n * .data$coll_vs_per_n
    ) |>
    dplyr::select(-"coll_c_per_n", -"coll_vs_per_n")
  dplyr::bind_rows(collected_rows, .grazing_rows(streams)) |>
    dplyr::mutate(
      method_allocation = opt$method,
      method_cap = opt$cap_method,
      disposal_method = opt$disposal_method
    ) |>
    dplyr::select(
      "year",
      "territory",
      "sub_territory",
      "land_use",
      "crop",
      "source_stream",
      "applied_n",
      "applied_c",
      "applied_vs",
      "over_cap",
      "method_allocation",
      "method_cap",
      "disposal_method"
    )
}

# Per-polity collected C:N and VS:N (the post-storage bundle each allocated tonne
# of collected N carries along).
.stream_ratios <- function(streams) {
  dplyr::transmute(
    streams,
    year = .data$year,
    territory = .data$territory,
    sub_territory = .data$sub_territory,
    coll_c_per_n = dplyr::if_else(
      .data$coll_n > 0,
      .data$coll_c / .data$coll_n,
      0
    ),
    coll_vs_per_n = dplyr::if_else(
      .data$coll_n > 0,
      .data$coll_vs / .data$coll_n,
      0
    )
  )
}

# Collected N not placed on cropland spills to grassland up to its cap; the rest
# is residual handed to the disposal path.
.grass_leftover <- function(streams, cropland, grass_cap) {
  by_cols <- c("year", "territory", "sub_territory")
  c_dt <- data.table::setDT(as.list(cropland))
  placed <- c_dt[, .(placed = sum(crop_alloc_n)), by = by_cols]
  s_dt <- data.table::setDT(as.list(streams[c(by_cols, "coll_n")]))
  s_dt[placed, placed := i.placed, on = by_cols]
  s_dt[, placed := data.table::fcoalesce(placed, 0)]
  s_dt[, leftover := coll_n - placed]
  out <- .ma_dt_to_tibble(s_dt) |>
    .join_grass_cap(grass_cap)
  out$grass_alloc <- pmin(out$leftover, out$grass_cap_n)
  out$residual <- out$leftover - out$grass_alloc
  out
}

.join_grass_cap <- function(leftover, grass_cap) {
  if (is.null(grass_cap)) {
    return(dplyr::mutate(leftover, grass_cap_n = 0))
  }
  leftover |>
    dplyr::left_join(
      dplyr::mutate(
        dplyr::rename(grass_cap, grass_cap_n = "grass_n_cap"),
        grass_layer_joined = 1
      ),
      by = c("year", "territory", "sub_territory")
    ) |>
    .check_grass_joined(grass_cap) |>
    dplyr::mutate(grass_cap_n = dplyr::coalesce(.data$grass_cap_n, 0)) |>
    dplyr::select(-"grass_layer_joined")
}

# A supplied grassland layer that joins no stream reads, after the coalesce
# below, exactly like the documented "no grassland sink": cap zero everywhere,
# so the spill that should land on grassland goes to disposal or is over-applied
# on cropland, and the allocation still conserves N exactly (whep#1034). Absent
# grassland (`grass = NULL`) stays a legitimate zero-cap choice; a layer that was
# passed and matched nothing is a key mismatch. The test is on the join, not on
# the cap's value, because a cap floored to zero is a real answer.
.check_grass_joined <- function(joined, grass_cap) {
  if (nrow(grass_cap) == 0L) {
    return(joined)
  }
  check_inputs_supplied(
    joined,
    c(grassland_cap = "grass_layer_joined"),
    details = c(
      i = "No {.field grass} row shares a {.field year}, {.field territory}
           and {.field sub_territory} with {.arg applied}.",
      i = "Pass {.code grass = NULL} to allocate with no grassland sink."
    )
  )
}

.disposal_rows <- function(leftover, opt) {
  if (identical(opt$disposal_method, "split_fates")) {
    return(.split_fate_disposal_rows(leftover, opt$residual_fate_shares))
  }
  fate <- switch(
    opt$disposal_method,
    over_apply_local = list(land_use = "Cropland", over_cap = TRUE),
    polity_room = list(land_use = "Cropland", over_cap = TRUE),
    unmanaged_disposal = list(land_use = "Disposal", over_cap = FALSE),
    retain_unallocated = list(land_use = "Unallocated", over_cap = FALSE)
  )
  leftover |>
    dplyr::filter(.data$residual > 1e-12) |>
    dplyr::transmute(
      year = .data$year,
      territory = .data$territory,
      sub_territory = .data$sub_territory,
      land_use = fate$land_use,
      crop = NA_character_,
      source_stream = "collected",
      applied_n = .data$residual,
      over_cap = fate$over_cap
    )
}

.split_fate_disposal_rows <- function(leftover, shares) {
  rem <- dplyr::filter(leftover, .data$residual > 1e-12)
  if (nrow(rem) == 0L) {
    return(tibble::tibble(
      year = rem$year[0L],
      territory = character(),
      sub_territory = character(),
      land_use = character(),
      crop = character(),
      source_stream = character(),
      applied_n = numeric(),
      over_cap = logical()
    ))
  }
  lu_map <- .residual_fate_land_uses()
  purrr::imap(shares, function(sh, nm) {
    dplyr::transmute(
      rem,
      year = .data$year,
      territory = .data$territory,
      sub_territory = .data$sub_territory,
      land_use = lu_map[[nm]],
      crop = NA_character_,
      source_stream = "collected",
      applied_n = .data$residual * sh,
      over_cap = TRUE
    )
  }) |>
    dplyr::bind_rows()
}

.extract_manure_applied <- function(applied) {
  if (
    is.list(applied) &&
      !is.data.frame(applied) &&
      is.data.frame(applied$applied)
  ) {
    return(tibble::as_tibble(.ma_norm_sub(applied$applied)))
  }
  if (!is.data.frame(applied)) {
    cli::cli_abort(
      "{.arg applied} must be a tibble or a {.fun build_livestock_nutrient_flows} list."
    )
  }
  tibble::as_tibble(.ma_norm_sub(applied))
}

.check_fate_summary_args <- function(tbl, group_by, tol) {
  req <- c("land_use", "applied_n")
  miss <- req[!purrr::map_lgl(req, ~ rlang::has_name(tbl, .x))]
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
  bad_lu <- unique(tbl$land_use[is.na(tbl$land_use) | !tbl$land_use %in% valid])
  if (length(bad_lu) > 0L) {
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

.summarise_manure_fates_tbl <- function(tbl, group_by) {
  has_c <- rlang::has_name(tbl, "applied_c")
  has_vs <- rlang::has_name(tbl, "applied_vs")
  has_oc <- rlang::has_name(tbl, "over_cap")
  ag_lu <- c("Cropland", "Grassland")
  non_ag_lu <- c("Forest_Natural", "Disposal", "Unallocated")
  work <- dplyr::mutate(
    tbl,
    .is_ag = .data$land_use %in% ag_lu,
    .is_non_ag = .data$land_use %in% non_ag_lu,
    .is_oc = if (has_oc) .data$over_cap %in% TRUE else FALSE,
    .c_val = if (has_c) as.numeric(.data$applied_c) else NA_real_,
    .vs_val = if (has_vs) as.numeric(.data$applied_vs) else NA_real_
  )
  out <- dplyr::summarise(
    work,
    cropland_n = sum(.data$applied_n[.data$land_use == "Cropland"]),
    grassland_n = sum(.data$applied_n[.data$land_use == "Grassland"]),
    forest_natural_n = sum(.data$applied_n[.data$land_use == "Forest_Natural"]),
    disposal_n = sum(.data$applied_n[.data$land_use == "Disposal"]),
    unallocated_n = sum(.data$applied_n[.data$land_use == "Unallocated"]),
    ag_n = sum(.data$applied_n[.data$.is_ag]),
    non_ag_n = sum(.data$applied_n[.data$.is_non_ag]),
    total_n = sum(.data$applied_n),
    over_cap_n = if (has_oc) sum(.data$applied_n[.data$.is_oc]) else NA_real_,
    reconciliation_diff_n = .data$total_n - (.data$ag_n + .data$non_ag_n),
    ag_c = sum(.data$.c_val[.data$.is_ag]),
    non_ag_c = sum(.data$.c_val[.data$.is_non_ag]),
    total_c = sum(.data$.c_val),
    ag_vs = sum(.data$.vs_val[.data$.is_ag]),
    non_ag_vs = sum(.data$.vs_val[.data$.is_non_ag]),
    total_vs = sum(.data$.vs_val),
    .by = dplyr::all_of(group_by %||% character())
  )
  if (!has_c) {
    out <- dplyr::select(out, -"ag_c", -"non_ag_c", -"total_c")
  }
  if (!has_vs) {
    out <- dplyr::select(out, -"ag_vs", -"non_ag_vs", -"total_vs")
  }
  out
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
  fa <- tibble::as_tibble(.ma_norm_sub(field_available))
  req <- c("applied_n", group_by %||% character())
  miss <- req[!purrr::map_lgl(req, ~ rlang::has_name(fa, .x))]
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg field_available} is missing column{?s}: {.val {miss}}."
    )
  }
  if (is.null(group_by) || length(group_by) == 0L) {
    fa_n <- sum(fa$applied_n)
    return(dplyr::mutate(
      summary,
      field_available_n = fa_n,
      field_available_diff_n = .data$total_n - fa_n,
      balanced = abs(.data$field_available_diff_n) <= tol &
        abs(.data$reconciliation_diff_n) <= tol
    ))
  }
  fa_agg <- dplyr::summarise(
    fa,
    field_available_n = sum(.data$applied_n),
    .by = dplyr::all_of(group_by)
  )
  num_cols <- setdiff(names(summary), group_by)
  zero_cols <- if (has_over_cap) num_cols else setdiff(num_cols, "over_cap_n")
  dplyr::full_join(summary, fa_agg, by = group_by) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(c(zero_cols, "field_available_n")),
        ~ dplyr::coalesce(.x, 0)
      ),
      field_available_diff_n = .data$total_n - .data$field_available_n,
      balanced = abs(.data$field_available_diff_n) <= tol &
        abs(.data$reconciliation_diff_n) <= tol
    )
}

.grazing_rows <- function(streams) {
  streams |>
    dplyr::filter(.data$graze_n > 1e-12) |>
    dplyr::transmute(
      year = .data$year,
      territory = .data$territory,
      sub_territory = .data$sub_territory,
      land_use = "Grassland",
      crop = NA_character_,
      source_stream = "grazing",
      applied_n = .data$graze_n,
      applied_c = .data$graze_c,
      applied_vs = .data$graze_vs,
      over_cap = FALSE
    )
}

.warn_disposal <- function(leftover) {
  bad <- dplyr::filter(
    leftover,
    .data$coll_n > 0 & .data$residual / .data$coll_n > 0.05
  )
  if (nrow(bad) > 0) {
    cli::cli_warn(
      "Manure disposal exceeds 5% of collected N in {nrow(bad)} polit{?y/ies}: {.val {unique(bad$territory)}}."
    )
  }
  invisible(NULL)
}

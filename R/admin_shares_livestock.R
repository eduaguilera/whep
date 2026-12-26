# Subnational livestock species-group assembly rules and drop diagnostics
# (#1340).
#
# Extracted from `inst/scripts/prepare_admin_shares_pin.R` so that the three
# methodological choices on live-animal head-count rows (species-group
# summation, shares-only multi-member handling, and unmapped FAOSTAT live-animal
# codes) are explicit, opt-in, documented, and testable offline while keeping
# the legacy defaults bit-for-bit unchanged (Policy 18).
#
# NSE globals: none. Every dplyr verb in this file references columns via
# `.data$<col>` or `dplyr::all_of()`, so no bare NSE symbols are introduced.

#' Assemble subnational livestock shares under explicit species-group rules
#'
#' @description
#' Map subnational live-animal head-count rows onto WHEP `species_group`
#' categories from `inst/extdata/livestock_mapping.csv`, apply explicit opt-in
#' policies for multi-member species groups and unmapped FAOSTAT live-animal
#' codes, and return both the assembled table and a per-item drop/merge
#' diagnostic.
#'
#' This function encapsulates the three methodological choices flagged in
#' `whep#1340`:
#'
#' 1. **Species-group aggregation** (`group_policy`): whether value-bearing
#'    multi-member groups (`sheep_goats` = sheep + goats, `poultry` = ducks +
#'    geese + turkeys, `equines` = horses + asses + mules) are summed to the
#'    engine's `species_group` (`"sum_group"`, legacy default) or kept separate
#'    at item granularity (`"keep_item"`).
#' 2. **Shares-only multi-member groups** (`multi_member_share_policy`): for
#'    consented shares-only families (`is.na(value)`), summing shares across
#'    species does not yield a valid group share. Under `"drop"` (legacy
#'    default), multi-member shares-only unit-years are dropped; under
#'    `"keep_item"`, shares-only livestock rows retain their item codes so
#'    within-country shares remain item-keyed and sum to 1 without loss.
#' 3. **Unmapped live-animal codes** (`unmapped_code_policy`):
#'    `inst/extdata/livestock_mapping.csv` keys pigs on manure codes `1049` and
#'    `1051` and splits cattle into `960` (`cattle_dairy`) and `961`
#'    (`cattle_non_dairy`). Under `"drop_legacy"` (legacy default), FAOSTAT
#'    live-animal codes `1034` (Pigs) and `866` (Cattle; aggregate of dairy and
#'    non-dairy per `inst/extdata/harmonization/animals_codes.csv`), non-livestock
#'    `1181` (Bees), and uncoded rows (`NA`) are dropped. Opting into
#'    `"map_pigs_1034"` maps `1034` to `"pigs"` without guessing a dairy versus
#'    non-dairy split for `866`. Opting into `"map_pigs_and_cattle_total"`
#'    additionally maps `866` to an explicit `"cattle_total"` label (outside
#'    the 11 split groups in [admin_shares_schema()] until downstream handling
#'    is decided). Bees (`1181`) and uncoded rows always remain dropped and
#'    audited.
#'
#' Legacy defaults (`group_policy = "sum_group"`,
#' `multi_member_share_policy = "drop"`, `unmapped_code_policy = "drop_legacy"`)
#' preserve the existing `prepare_admin_shares_pin.R` output bit-for-bit.
#'
#' @param rows Data frame of subnational administrative rows, either in the
#'   staged shape used by `inst/scripts/prepare_admin_shares_pin.R`
#'   (`item_code`, `source_native_id`, `quantity`, `year`, `value`, `share`) or
#'   in the raw [read_admin_family()] shape (`source_native_item_code`,
#'   `source_native_item_name`, `source_native_unit_id`, `quantity`, `year`,
#'   and `value` or `share`). Non-livestock rows (`quantity != "heads"`) pass
#'   through untouched.
#' @param group_policy Character scalar controlling value-bearing multi-member
#'   species groups. `"sum_group"` (default) sums multi-member value rows per
#'   species group and blanks item codes on group-keyed rows; `"keep_item"`
#'   preserves individual item codes without summing across species.
#' @param multi_member_share_policy Character scalar controlling shares-only
#'   multi-member species groups (`is.na(value)`). `"drop"` (default) drops
#'   unweighable multi-member share groups; `"keep_item"` retains shares-only
#'   livestock rows keyed by item code so each item's shares stay intact.
#' @param unmapped_code_policy Character scalar controlling FAOSTAT live-animal
#'   codes absent from `livestock_mapping.csv`. One of `"drop_legacy"`
#'   (default), `"map_pigs_1034"`, or `"map_pigs_and_cattle_total"`.
#' @param species_map Optional data frame with unique `item_code` and
#'   `species_group` columns overriding `inst/extdata/livestock_mapping.csv`.
#'   Defaults to `NULL`, which reads the package mapping file.
#'
#' @return A named list with four elements:
#'   - `rows`: Tibble of assembled rows (non-livestock rows unchanged plus
#'     kept or summed livestock rows), carrying `species_group` and
#'     `indicator_used`.
#'   - `diagnostics`: Tidy tibble returned by [diagnose_admin_livestock_drops()]
#'     summarising every dropped or merged head-count row by
#'     `(source_family, polity_code, item_code, item_name, species_group,
#'     drop_reason)`.
#'   - `counts`: Named list of exact integer conservation counts (`rows_in`,
#'     `rows_out`, `livestock_in`, `livestock_out`, `livestock_kept_unmerged`,
#'     `livestock_merged_in`, `livestock_merged_out`, `merged_species_member`,
#'     `dropped_unmapped`, `dropped_species_share`, `dropped_total`, and
#'     `unmapped_codes`).
#'   - `policies`: Named list recording the validated `group_policy`,
#'     `multi_member_share_policy`, and `unmapped_code_policy` values.
#'
#' @export
#'
#' @examples
#' rows <- tibble::tribble(
#'   ~source, ~source_native_id, ~item_code, ~item_name, ~quantity, ~year,
#'   ~value, ~share,
#'   "admin-stats-france-livestock", "FRA-01", "976", "Sheep", "heads", 2000L,
#'   100, NA_real_,
#'   "admin-stats-france-livestock", "FRA-01", "1016", "Goats", "heads", 2000L,
#'   50, NA_real_,
#'   "admin-stats-australia", "AUS-NSW", "1034", "Pigs", "heads", 2000L,
#'   400, NA_real_,
#'   "admin-stats-australia", "AUS-NSW", "866", "Cattle", "heads", 2000L,
#'   900, NA_real_
#' )
#' legacy <- assemble_admin_livestock(rows)
#' legacy$rows[, c("source", "species_group", "value")]
#' legacy$diagnostics
#'
#' recovered <- assemble_admin_livestock(
#'   rows,
#'   group_policy = "keep_item",
#'   unmapped_code_policy = "map_pigs_1034"
#' )
#' recovered$rows[, c("source", "item_code", "species_group", "value")]
assemble_admin_livestock <- function(
  rows,
  group_policy = c("sum_group", "keep_item"),
  multi_member_share_policy = c("drop", "keep_item"),
  unmapped_code_policy = c(
    "drop_legacy",
    "map_pigs_1034",
    "map_pigs_and_cattle_total"
  ),
  species_map = NULL
) {
  if (!is.data.frame(rows)) {
    cli::cli_abort(
      "{.arg rows} must be a data frame, not {.obj_type_friendly {rows}}.",
      class = "whep_error_admin_livestock_input"
    )
  }
  group_policy <- rlang::arg_match(group_policy)
  multi_member_share_policy <- rlang::arg_match(multi_member_share_policy)
  unmapped_code_policy <- rlang::arg_match(unmapped_code_policy)

  rows_in <- rows
  rows <- tibble::as_tibble(rows)
  cols <- .lsk_detect_columns(rows)
  map <- .lsk_build_species_map(species_map, unmapped_code_policy)
  policies <- list(
    group_policy = group_policy,
    multi_member_share_policy = multi_member_share_policy,
    unmapped_code_policy = unmapped_code_policy
  )

  if (!cols$has_species) {
    rows$species_group <- NA_character_
  }
  if (!cols$has_indicator) {
    rows$indicator_used <- NA_character_
  }
  out_cols <- names(rows)

  heads <- .lsk_is_head_row(rows)
  if (nrow(rows) == 0L || !any(heads)) {
    return(list(
      rows = whep_carry_access(rows, rows_in, species_map),
      diagnostics = whep_carry_access(
        .lsk_empty_diagnostics(),
        rows_in,
        species_map
      ),
      counts = .lsk_zero_counts(nrow(rows)),
      policies = policies
    ))
  }

  raw_code <- .lsk_clean_code(rows[[cols$code_col]])
  raw_name <- if (!is.null(cols$name_col)) {
    as.character(rows[[cols$name_col]])
  } else {
    rep(NA_character_, nrow(rows))
  }

  mapped_group <- rep(NA_character_, nrow(rows))
  mapped_group[heads] <- map$species_group[
    match(raw_code[heads], map$item_code)
  ]
  rows$species_group[heads] <- mapped_group[heads]
  rows$indicator_used[heads] <- "head_count"

  unmapped_mask <- heads & is.na(mapped_group)
  mapped_mask <- heads & !is.na(mapped_group)
  non_livestock <- rows[!heads, out_cols, drop = FALSE]

  grouped <- .lsk_group_livestock(
    rows = rows,
    mapped_mask = mapped_mask,
    raw_code = raw_code,
    raw_name = raw_name,
    cols = cols,
    out_cols = out_cols,
    group_policy = group_policy,
    multi_member_share_policy = multi_member_share_policy
  )

  out_dt <- data.table::rbindlist(
    list(non_livestock, grouped$kept, grouped$summed),
    use.names = TRUE
  )
  out_rows <- tibble::new_tibble(as.list(out_dt)[out_cols], nrow = nrow(out_dt))
  out_rows <- whep_carry_access(out_rows, rows_in, species_map)

  unmapped_audit <- .lsk_unmapped_audit(unmapped_mask, raw_code, raw_name)
  audit_events <- dplyr::bind_rows(unmapped_audit, grouped$audit)
  diagnostics <- .lsk_build_diagnostics(rows, audit_events, cols) |>
    whep_carry_access(rows_in, species_map)

  dropped_unmapped <- sum(unmapped_mask)
  dropped_share <- grouped$dropped_share
  livestock_in <- sum(heads)
  livestock_out <- nrow(grouped$kept) + nrow(grouped$summed)
  merged_removed <- grouped$merged_in - nrow(grouped$summed)

  counts <- list(
    rows_in = nrow(rows),
    rows_out = nrow(out_rows),
    livestock_in = livestock_in,
    livestock_out = livestock_out,
    livestock_kept_unmerged = nrow(grouped$kept),
    livestock_merged_in = grouped$merged_in,
    livestock_merged_out = nrow(grouped$summed),
    merged_species_member = merged_removed,
    dropped_unmapped = dropped_unmapped,
    dropped_species_share = dropped_share,
    dropped_total = dropped_unmapped + dropped_share,
    unmapped_codes = sort(unique(stats::na.omit(raw_code[unmapped_mask])))
  )

  list(
    rows = out_rows,
    diagnostics = diagnostics,
    counts = counts,
    policies = policies
  )
}

#' Diagnose dropped and merged subnational livestock rows
#'
#' @description
#' Audit every head-count row dropped or merged by
#' [assemble_admin_livestock()] under a chosen set of assembly policies,
#' summarised per `(source_family, polity_code, item_code, item_name,
#' species_group, drop_reason)`.
#'
#' Every unmapped code (such as Australia `866` Cattle, `1034` Pigs under
#' `"drop_legacy"`, or Latin America `1181` Bees), every uncoded row (such as
#' Australia name-only `"Dairy cattle"` and `"Meat cattle"`), every dropped
#' multi-member shares-only row, and every multi-member value row absorbed into
#' a species-group sum appears in the returned table with its row count,
#' distinct unit count, and year span.
#'
#' @inheritParams assemble_admin_livestock
#'
#' @return A tibble with one row per `(source_family, polity_code, item_code,
#'   item_name, species_group, drop_reason)` combination and columns:
#'   - `source_family`: Source family label (`source_family` or `source`).
#'   - `polity_code`: Year-aware polity code resolved from `polity_code`,
#'     `reporting_polity_code`, `area_code`, or the unit-id ISO3 prefix via
#'     [polity_area_crosswalk]; `NA_character_` when unresolved.
#'   - `item_code`: Source item code (`NA_character_` when uncoded).
#'   - `item_name`: Source item name (`NA_character_` when absent).
#'   - `species_group`: Mapped species group (`NA_character_` for unmapped
#'     drops).
#'   - `drop_reason`: One of `"missing_item_code"`, `"unmapped_item_code"`,
#'     `"multi_member_share_dropped"`, or `"merged_into_species_group"`.
#'   - `n_rows`: Integer count of input head-count rows in this bucket.
#'   - `n_units`: Integer count of distinct administrative units affected
#'     (`NA_integer_` when no unit identifier column is present).
#'   - `year_min`: Earliest year affected (`NA_integer_` when absent).
#'   - `year_max`: Latest year affected (`NA_integer_` when absent).
#'
#' @export
#'
#' @examples
#' rows <- tibble::tribble(
#'   ~source, ~source_native_id, ~item_code, ~item_name, ~quantity, ~year,
#'   ~value, ~share,
#'   "admin-stats-australia", "AUS-NSW", "866", "Cattle", "heads", 2000L,
#'   900, NA_real_,
#'   "admin-stats-australia", "AUS-NSW", "1034", "Pigs", "heads", 2000L,
#'   400, NA_real_,
#'   "admin-stats-australia", "AUS-NSW", NA_character_, "Dairy cattle", "heads",
#'   2000L, 300, NA_real_,
#'   "admin-stats-latam", "MEX-JAL", "1181", "Bees", "heads", 2000L,
#'   NA_real_, 0.12
#' )
#' diagnose_admin_livestock_drops(rows)
diagnose_admin_livestock_drops <- function(
  rows,
  group_policy = c("sum_group", "keep_item"),
  multi_member_share_policy = c("drop", "keep_item"),
  unmapped_code_policy = c(
    "drop_legacy",
    "map_pigs_1034",
    "map_pigs_and_cattle_total"
  ),
  species_map = NULL
) {
  assemble_admin_livestock(
    rows = rows,
    group_policy = group_policy,
    multi_member_share_policy = multi_member_share_policy,
    unmapped_code_policy = unmapped_code_policy,
    species_map = species_map
  )$diagnostics
}

# ---- Internal helpers -------------------------------------------------

.lsk_default_species_map <- function() {
  path <- system.file("extdata", "livestock_mapping.csv", package = "whep")
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort(
      "Could not locate {.file inst/extdata/livestock_mapping.csv}.",
      class = "whep_error_admin_livestock_map"
    )
  }
  raw <- utils::read.csv(
    path,
    colClasses = "character",
    stringsAsFactors = FALSE
  )
  tibble::as_tibble(raw) |>
    dplyr::distinct(.data$item_code, .data$species_group)
}

.lsk_build_species_map <- function(species_map, unmapped_code_policy) {
  base <- if (is.null(species_map)) {
    .lsk_default_species_map()
  } else {
    .lsk_validate_species_map(species_map)
  }
  # FAOSTAT live-animal codes absent from `livestock_mapping.csv` (verified
  # against `inst/extdata/harmonization/animals_codes.csv`):
  # - `1034` ("Pigs") corresponds exclusively to manure codes `1049` and `1051`
  #   -> `pigs`.
  # - `866` ("Cattle") aggregates `960` (`cattle_dairy`) and `961`
  #   (`cattle_non_dairy`), so opt-in mapping keeps an explicit `cattle_total`
  #   label rather than guessing a dairy/non-dairy split.
  extras <- if (unmapped_code_policy == "map_pigs_1034") {
    tibble::tibble(item_code = "1034", species_group = "pigs")
  } else if (unmapped_code_policy == "map_pigs_and_cattle_total") {
    tibble::tibble(
      item_code = c("1034", "866"),
      species_group = c("pigs", "cattle_total")
    )
  } else {
    tibble::tibble(item_code = character(), species_group = character())
  }
  if (nrow(extras) == 0L) {
    return(base)
  }
  add <- dplyr::filter(extras, !.data$item_code %in% base$item_code)
  dplyr::bind_rows(base, add)
}

.lsk_validate_species_map <- function(species_map) {
  if (
    !is.data.frame(species_map) ||
      !all(rlang::has_name(species_map, c("item_code", "species_group")))
  ) {
    cli::cli_abort(
      "{.arg species_map} must be a data frame with columns
       {.field item_code} and {.field species_group}.",
      class = "whep_error_admin_livestock_map"
    )
  }
  clean <- tibble::tibble(
    item_code = .lsk_clean_code(species_map$item_code),
    species_group = as.character(species_map$species_group)
  ) |>
    dplyr::distinct()
  if (anyNA(clean$item_code) || anyNA(clean$species_group)) {
    cli::cli_abort(
      "{.arg species_map} must not contain missing {.field item_code} or
       {.field species_group} values.",
      class = "whep_error_admin_livestock_map"
    )
  }
  dups <- clean$item_code[duplicated(clean$item_code)]
  if (length(dups) > 0L) {
    cli::cli_abort(
      "{.arg species_map} maps {.field item_code} {.val {unique(dups)}} to
       multiple {.field species_group} values.",
      class = "whep_error_admin_livestock_map"
    )
  }
  clean
}

.lsk_detect_columns <- function(rows) {
  code_col <- if (rlang::has_name(rows, "item_code")) {
    "item_code"
  } else if (rlang::has_name(rows, "source_native_item_code")) {
    "source_native_item_code"
  } else {
    cli::cli_abort(
      "{.arg rows} must carry {.field item_code} or
       {.field source_native_item_code}.",
      class = "whep_error_admin_livestock_input"
    )
  }
  name_col <- if (rlang::has_name(rows, "item_name")) {
    "item_name"
  } else if (rlang::has_name(rows, "source_native_item_name")) {
    "source_native_item_name"
  } else {
    NULL
  }
  unit_col <- if (rlang::has_name(rows, "source_native_id")) {
    "source_native_id"
  } else if (rlang::has_name(rows, "source_native_unit_id")) {
    "source_native_unit_id"
  } else if (rlang::has_name(rows, "level_polity_code")) {
    "level_polity_code"
  } else {
    NULL
  }
  source_col <- if (rlang::has_name(rows, "source_family")) {
    "source_family"
  } else if (rlang::has_name(rows, "source")) {
    "source"
  } else {
    NULL
  }
  list(
    code_col = code_col,
    name_col = name_col,
    unit_col = unit_col,
    source_col = source_col,
    has_value = rlang::has_name(rows, "value"),
    has_share = rlang::has_name(rows, "share"),
    has_flag = rlang::has_name(rows, "value_flag"),
    has_treatment = rlang::has_name(rows, "treatment_value"),
    has_indicator = rlang::has_name(rows, "indicator_used"),
    has_species = rlang::has_name(rows, "species_group")
  )
}

.lsk_is_head_row <- function(rows) {
  if (nrow(rows) == 0L) {
    return(logical(0))
  }
  if (rlang::has_name(rows, "quantity")) {
    return(!is.na(rows$quantity) & rows$quantity == "heads")
  }
  if (rlang::has_name(rows, "indicator_used")) {
    return(!is.na(rows$indicator_used) & rows$indicator_used == "head_count")
  }
  rep(FALSE, nrow(rows))
}

.lsk_clean_code <- function(x) {
  chr <- as.character(x)
  if (length(chr) == 0L) {
    return(character(0L))
  }
  distinct <- unique(chr)
  cleaned <- trimws(distinct)
  cleaned[!nzchar(cleaned)] <- NA_character_
  cleaned[match(chr, distinct)]
}

.lsk_item_cols_in <- function(out_cols) {
  intersect(
    c(
      "item_code",
      "source_native_item_code",
      "item_name",
      "source_native_item_name"
    ),
    out_cols
  )
}

.lsk_group_livestock <- function(
  rows,
  mapped_mask,
  raw_code,
  raw_name,
  cols,
  out_cols,
  group_policy,
  multi_member_share_policy
) {
  empty_rows <- rows[0L, out_cols, drop = FALSE]
  empty_audit <- .lsk_empty_audit_events()
  if (!any(mapped_mask)) {
    return(list(
      kept = empty_rows,
      summed = empty_rows,
      audit = empty_audit,
      dropped_share = 0L,
      merged_in = 0L
    ))
  }

  lv <- rows[mapped_mask, out_cols, drop = FALSE]
  n_lv <- nrow(lv)
  val_vec <- if (cols$has_value) {
    as.numeric(lv$value)
  } else {
    rep(NA_real_, n_lv)
  }
  share_only <- is.na(val_vec)
  item_cols <- .lsk_item_cols_in(out_cols)
  group_keys <- setdiff(
    out_cols,
    c(item_cols, "value", "share", "value_flag", "treatment_value")
  )

  orig_rows <- which(mapped_mask)
  lv_codes <- raw_code[mapped_mask]
  lv_names <- raw_name[mapped_mask]
  lv_species <- as.character(lv$species_group)

  grp_id <- if (length(group_keys) == 0L) {
    rep(1L, n_lv)
  } else {
    vctrs::vec_group_id(lv[group_keys])
  }
  n_g <- max(grp_id)
  n_members_g <- as.integer(tabulate(grp_id, nbins = n_g))
  n_val_g <- as.integer(tabulate(grp_id[!share_only], nbins = n_g))
  n_members <- n_members_g[grp_id]
  n_val <- n_val_g[grp_id]

  multi <- n_members > 1L
  drop_share_mask <- if (multi_member_share_policy == "drop") {
    multi & share_only
  } else {
    rep(FALSE, n_lv)
  }
  merge_mask <- if (group_policy == "sum_group") {
    multi & !share_only & n_val > 1L
  } else {
    rep(FALSE, n_lv)
  }
  kept_mask <- !drop_share_mask & !merge_mask

  kept <- lv[kept_mask, out_cols, drop = FALSE]
  keep_item_mask <- if (group_policy == "keep_item") {
    rep(TRUE, nrow(kept))
  } else if (multi_member_share_policy == "keep_item") {
    share_only[kept_mask]
  } else {
    rep(FALSE, nrow(kept))
  }
  if (any(!keep_item_mask)) {
    blank_i <- !keep_item_mask
    for (ic in item_cols) {
      vec <- kept[[ic]]
      vec[blank_i] <- vec[NA_integer_]
      kept[[ic]] <- vec
    }
  }

  merge_idx <- which(merge_mask)
  summed <- .lsk_summarise_multi_fast(
    lv = lv,
    merge_idx = merge_idx,
    grp_id = grp_id,
    val_vec = val_vec,
    group_keys = group_keys,
    cols = cols,
    out_cols = out_cols,
    template = empty_rows
  )

  drop_share_idx <- which(drop_share_mask)
  drop_share_audit <- .lsk_event_rows_idx(
    orig_rows,
    lv_codes,
    lv_names,
    lv_species,
    drop_share_idx,
    "multi_member_share_dropped"
  )
  merged_audit <- .lsk_event_rows_idx(
    orig_rows,
    lv_codes,
    lv_names,
    lv_species,
    merge_idx,
    "merged_into_species_group"
  )

  list(
    kept = kept,
    summed = summed,
    audit = dplyr::bind_rows(drop_share_audit, merged_audit),
    dropped_share = length(drop_share_idx),
    merged_in = length(merge_idx)
  )
}

.lsk_summarise_multi_fast <- function(
  lv,
  merge_idx,
  grp_id,
  val_vec,
  group_keys,
  cols,
  out_cols,
  template
) {
  if (length(merge_idx) == 0L) {
    return(template)
  }
  mg_raw <- grp_id[merge_idx]
  first_m <- !duplicated(mg_raw)
  first_rows <- merge_idx[first_m]
  n_mg <- length(first_rows)
  mg <- match(mg_raw, mg_raw[first_m])

  sum_val <- as.numeric(rowsum(val_vec[merge_idx], mg, reorder = FALSE))
  sum_flag <- if (cols$has_flag) {
    .lsk_collapse_flags_by_grp(as.character(lv$value_flag[merge_idx]), mg, n_mg)
  } else {
    NULL
  }
  sum_treat <- if (cols$has_treatment) {
    .lsk_collapse_treat_by_grp(
      as.character(lv$treatment_value[merge_idx]),
      mg,
      n_mg
    )
  } else {
    NULL
  }

  out <- vector("list", length(out_cols))
  names(out) <- out_cols
  for (gk in group_keys) {
    out[[gk]] <- lv[[gk]][first_rows]
  }
  if (cols$has_value) {
    out[["value"]] <- sum_val
  }
  if (cols$has_share) {
    out[["share"]] <- rep(NA_real_, n_mg)
  }
  if (cols$has_flag) {
    out[["value_flag"]] <- sum_flag
  }
  if (cols$has_treatment) {
    out[["treatment_value"]] <- sum_treat
  }
  for (ic in .lsk_item_cols_in(out_cols)) {
    out[[ic]] <- rep(template[[ic]][NA_integer_], n_mg)
  }
  tibble::new_tibble(out, nrow = n_mg)
}

.lsk_collapse_flags_by_grp <- function(flags, mg, n_mg) {
  out <- rep(NA_character_, n_mg)
  has_fl <- !is.na(flags) & nzchar(flags)
  if (!any(has_fl)) {
    return(out)
  }
  fl_nn <- flags[has_fl]
  mg_nn <- mg[has_fl]
  u_fl <- sort(unique(fl_nn))
  if (length(u_fl) == 1L) {
    out[mg_nn] <- u_fl[[1L]]
    return(out)
  }
  fc <- match(fl_nn, u_fl)
  dt <- data.table::data.table(.g = mg_nn, .c = fc)
  lo <- dt[, lapply(.SD, min), by = ".g", .SDcols = ".c"]
  hi <- dt[, lapply(.SD, max), by = ".g", .SDcols = ".c"]
  same <- lo$.c == hi$.c
  if (any(same)) {
    out[lo[[".g"]][same]] <- u_fl[lo$.c[same]]
  }
  if (any(!same)) {
    multi_g <- lo[[".g"]][!same]
    in_m <- mg_nn %in% multi_g
    sub_g <- mg_nn[in_m]
    sub_c <- fc[in_m]
    ord <- order(sub_g, sub_c, method = "radix")
    sg <- sub_g[ord]
    sc <- sub_c[ord]
    ns <- length(sg)
    keep <- if (ns == 1L) {
      TRUE
    } else {
      c(TRUE, sg[-1L] != sg[-ns] | sc[-1L] != sc[-ns])
    }
    parts <- split(u_fl[sc[keep]], sg[keep])
    out[as.integer(names(parts))] <- unname(vapply(
      parts,
      stringi::stri_flatten,
      character(1L),
      collapse = "; "
    ))
  }
  out
}

.lsk_collapse_treat_by_grp <- function(values, mg, n_mg) {
  is_inv <- !is.na(values) & values != "observed" & values != "reconstructed"
  tr_code <- rep(2L, length(values))
  tr_code[!is.na(values) & values == "observed"] <- 1L
  tr_code[!is.na(values) & values == "reconstructed"] <- 3L
  has_inv <- any(is_inv)
  if (has_inv) {
    tr_code[is_inv] <- 4L
  }
  dt <- data.table::data.table(.g = mg, .t = tr_code)
  mx <- dt[, lapply(.SD, max), by = ".g", .SDcols = ".t"]
  max_c <- mx$.t[match(seq_len(n_mg), mx[[".g"]])]
  out <- c("observed", NA_character_, "reconstructed", NA_character_)[max_c]
  if (has_inv) {
    inv_g <- mg[is_inv]
    inv_v <- values[is_inv]
    first_inv <- !duplicated(inv_g)
    out[inv_g[first_inv]] <- inv_v[first_inv]
  }
  out
}

.lsk_event_rows_idx <- function(
  orig_rows,
  lv_codes,
  lv_names,
  lv_species,
  idx,
  reason
) {
  if (length(idx) == 0L) {
    return(.lsk_empty_audit_events())
  }
  tibble::new_tibble(
    list(
      orig_row = orig_rows[idx],
      item_code = lv_codes[idx],
      item_name = lv_names[idx],
      species_group = lv_species[idx],
      drop_reason = rep(reason, length(idx))
    ),
    nrow = length(idx)
  )
}

.lsk_empty_audit_events <- function() {
  tibble::tibble(
    orig_row = integer(),
    item_code = character(),
    item_name = character(),
    species_group = character(),
    drop_reason = character()
  )
}

.lsk_unmapped_audit <- function(unmapped_mask, raw_code, raw_name) {
  if (!any(unmapped_mask)) {
    return(.lsk_empty_audit_events())
  }
  codes <- raw_code[unmapped_mask]
  tibble::tibble(
    orig_row = which(unmapped_mask),
    item_code = codes,
    item_name = raw_name[unmapped_mask],
    species_group = NA_character_,
    drop_reason = dplyr::if_else(
      is.na(codes),
      "missing_item_code",
      "unmapped_item_code"
    )
  )
}

.lsk_empty_diagnostics <- function() {
  tibble::tibble(
    source_family = character(),
    polity_code = character(),
    item_code = character(),
    item_name = character(),
    species_group = character(),
    drop_reason = character(),
    n_rows = integer(),
    n_units = integer(),
    year_min = integer(),
    year_max = integer()
  )
}

.lsk_build_diagnostics <- function(rows, audit_events, cols) {
  n_ev <- nrow(audit_events)
  if (n_ev == 0L) {
    return(.lsk_empty_diagnostics())
  }
  sub <- rows[audit_events$orig_row, , drop = FALSE]
  source_family <- if (!is.null(cols$source_col)) {
    as.character(sub[[cols$source_col]])
  } else {
    rep(NA_character_, n_ev)
  }
  polity_code <- .lsk_resolve_polity_code(sub, cols)
  has_unit <- !is.null(cols$unit_col)
  unit_vec <- if (has_unit) {
    as.character(sub[[cols$unit_col]])
  } else {
    NULL
  }
  has_year <- rlang::has_name(sub, "year")
  year_vec <- if (has_year) {
    as.integer(sub$year)
  } else {
    rep(NA_integer_, n_ev)
  }

  key_tbl <- tibble::new_tibble(
    list(
      source_family = source_family,
      polity_code = polity_code,
      item_code = audit_events$item_code,
      item_name = audit_events$item_name,
      species_group = audit_events$species_group,
      drop_reason = audit_events$drop_reason
    ),
    nrow = n_ev
  )
  g_id <- vctrs::vec_group_id(key_tbl)
  first_idx <- which(!duplicated(g_id))
  n_g <- length(first_idx)
  n_rows <- as.integer(tabulate(g_id, nbins = n_g))

  n_units <- if (has_unit) {
    ok_u <- !is.na(unit_vec)
    nu <- integer(n_g)
    if (any(ok_u)) {
      gu <- g_id[ok_u]
      uu <- unit_vec[ok_u]
      ord_u <- order(gu, uu, method = "radix")
      gu_s <- gu[ord_u]
      uu_s <- uu[ord_u]
      nk <- length(gu_s)
      keep_u <- if (nk == 1L) {
        TRUE
      } else {
        c(TRUE, gu_s[-1L] != gu_s[-nk] | uu_s[-1L] != uu_s[-nk])
      }
      nu <- as.integer(tabulate(gu_s[keep_u], nbins = n_g))
    }
    nu
  } else {
    rep(NA_integer_, n_g)
  }

  ok_y <- !is.na(year_vec)
  year_min <- rep(NA_integer_, n_g)
  year_max <- rep(NA_integer_, n_g)
  if (any(ok_y)) {
    ydt <- data.table::data.table(.g = g_id[ok_y], .y = year_vec[ok_y])
    ymn <- ydt[, lapply(.SD, min), by = ".g", .SDcols = ".y"]
    ymx <- ydt[, lapply(.SD, max), by = ".g", .SDcols = ".y"]
    year_min[ymn[[".g"]]] <- as.integer(ymn$.y)
    year_max[ymx[[".g"]]] <- as.integer(ymx$.y)
  }

  out <- tibble::new_tibble(
    list(
      source_family = source_family[first_idx],
      polity_code = polity_code[first_idx],
      item_code = audit_events$item_code[first_idx],
      item_name = audit_events$item_name[first_idx],
      species_group = audit_events$species_group[first_idx],
      drop_reason = audit_events$drop_reason[first_idx],
      n_rows = n_rows,
      n_units = n_units,
      year_min = year_min,
      year_max = year_max
    ),
    nrow = n_g
  )
  dplyr::arrange(
    out,
    .data$source_family,
    .data$polity_code,
    .data$drop_reason,
    .data$item_code,
    .data$item_name
  )
}

.lsk_resolve_polity_code <- function(sub, cols) {
  if (nrow(sub) == 0L) {
    return(character(0))
  }
  if (rlang::has_name(sub, "polity_code")) {
    return(as.character(sub$polity_code))
  }
  if (rlang::has_name(sub, "reporting_polity_code")) {
    return(as.character(sub$reporting_polity_code))
  }
  area_codes <- if (rlang::has_name(sub, "area_code")) {
    as.integer(sub$area_code)
  } else {
    iso3 <- if (rlang::has_name(sub, "iso3")) {
      as.character(sub$iso3)
    } else if (!is.null(cols$unit_col)) {
      .lsk_extract_iso3(as.character(sub[[cols$unit_col]]))
    } else {
      rep(NA_character_, nrow(sub))
    }
    lookup <- .lsk_iso3_area_lookup(iso3)
    as.integer(lookup$area_code[match(iso3, lookup$area_iso3c)])
  }

  if (all(is.na(area_codes))) {
    return(rep(NA_character_, nrow(sub)))
  }
  has_year <- rlang::has_name(sub, "year") && !all(is.na(sub$year))
  if (has_year) {
    pairs <- tibble::tibble(
      area_code = area_codes,
      year = as.integer(sub$year)
    )
    uniq <- dplyr::distinct(pairs)
    resolved <- add_polity_code(uniq, year_column = "year")
    key_pairs <- paste(pairs$area_code, pairs$year, sep = "\r")
    key_uniq <- paste(resolved$area_code, resolved$year, sep = "\r")
    return(as.character(resolved$polity_code[match(key_pairs, key_uniq)]))
  }
  uniq <- tibble::tibble(area_code = unique(area_codes))
  resolved <- add_polity_code(uniq, year_column = NULL)
  as.character(resolved$polity_code[match(area_codes, resolved$area_code)])
}

.lsk_extract_iso3 <- function(ids) {
  if (length(ids) == 0L) {
    return(character(0L))
  }
  distinct <- unique(ids)
  prefix <- sub("-.*$", "", distinct)
  out_u <- ifelse(
    !is.na(distinct) & nchar(prefix) == 3L & prefix != distinct,
    prefix,
    NA_character_
  )
  out_u[match(ids, distinct)]
}

.lsk_iso3_area_lookup <- function(iso3) {
  wanted <- unique(iso3[!is.na(iso3)])
  if (length(wanted) == 0L) {
    return(tibble::tibble(area_iso3c = character(), area_code = integer()))
  }
  cw <- whep::polity_area_crosswalk
  keep <- cw$area_iso3c %in% wanted & !is.na(cw$area_code)
  sub <- tibble::tibble(
    area_iso3c = as.character(cw$area_iso3c[keep]),
    area_code = as.integer(cw$area_code[keep])
  )
  pair_key <- paste(sub$area_iso3c, sub$area_code, sep = "\x1f")
  uniq <- sub[!duplicated(pair_key), , drop = FALSE]
  ambig <- duplicated(uniq$area_iso3c) |
    duplicated(uniq$area_iso3c, fromLast = TRUE)
  uniq[!ambig, , drop = FALSE]
}

.lsk_zero_counts <- function(n_rows) {
  list(
    rows_in = as.integer(n_rows),
    rows_out = as.integer(n_rows),
    livestock_in = 0L,
    livestock_out = 0L,
    livestock_kept_unmerged = 0L,
    livestock_merged_in = 0L,
    livestock_merged_out = 0L,
    merged_species_member = 0L,
    dropped_unmapped = 0L,
    dropped_species_share = 0L,
    dropped_total = 0L,
    unmapped_codes = character()
  )
}

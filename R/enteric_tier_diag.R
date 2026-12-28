# Offline diagnostic decomposing Tier 2 vs Tier 1 enteric CH4 emission gaps
# across polities, species, and IPCC regions (eduaguilera/whep#1127).
#
# Uses integer group IDs via `vctrs::vec_group_id()` and `vctrs::vec_match()`
# rather than year-free territorial joins or groupings so
# `tests/testthat/test_join_audit.R` stays unchanged.

#' Diagnose Tier 2 versus Tier 1 enteric CH4 emission gaps
#'
#' @description
#' Decomposes the difference between IPCC Tier 2 and Tier 1 enteric methane
#' (`CH4`) emissions across polities, species, and IPCC regions into five
#' exact, telescoping additive attributions and matching multiplicative ratios
#' (`eduaguilera/whep#1127`).
#'
#' For every `(territory, [year,] species)` key, the diagnostic builds six
#' checkpoints from the Tier 1 comparator `C0` to the evaluated Tier 2 run
#' `C5`:
#' - `C0` (`tier1_ref_ch4`): Tier 1 comparator emissions, either supplied in
#'   `tier1_ref` (such as pinned FAOSTAT IPCC 2006 Tier 1) or computed from
#'   `data` using `tier1_source`.
#' - `C1` (`tier1_2019_ref_heads_ch4`): IPCC (2019) Refinement Tier 1
#'   emissions evaluated at the comparator's head count `heads_tier1`.
#' - `C2` (`tier1_2019_ch4`): IPCC (2019) Refinement Tier 1 emissions
#'   evaluated at the Tier 2 head count `heads_tier2`.
#' - `C3` (`tier2_canonical_ch4`): Canonical Tier 2 emissions using
#'   `method_cohorts = "milk_animals"` (FAOSTAT dairy cattle routed to milking
#'   cows, `whep#1446`) and zero weight gain on mature cohorts
#'   (IPCC 2019 Refinement Vol. 4 Ch. 10 p. 10.18, `whep#1471`).
#' - `C4` (`tier2_cohort_ch4`): Tier 2 emissions under the evaluated cohort
#'   split (`tier2_config$method_cohorts` or supplied `cohort` rows) with zero
#'   weight gain on mature cohorts.
#' - `C5` (`tier2_ch4`): Evaluated Tier 2 emissions under both the evaluated
#'   cohort split and `tier2_config$adult_weight_gain`.
#'
#' From these six checkpoints, five disjoint additive deltas sum identically
#' to `total_gap = C5 - C0` to double-precision accuracy:
#' 1. `delta_comparator_edition = C1 - C0`: Tier 1 edition / comparator shift
#'    (for example IPCC 2006 Guidelines Tables 10.10 and 10.11 versus IPCC
#'    2019 Refinement Tables 10.10 and 10.11 Updated).
#' 2. `delta_head_count = C2 - C1`: Head-count mismatch between the Tier 2
#'    input and the Tier 1 comparator, priced at the IPCC 2019 Tier 1 EF.
#' 3. `delta_ge_ym_residual = C3 - C2`: Remaining Tier 2 biophysical energy
#'    balance versus IPCC 2019 Tier 1 EF difference (live weights, milk yield
#'    lactation energy `NEl`, growing-cohort `NEg`, activity, pregnancy,
#'    ambient temperature, diet digestible energy `DE%`, and `Ym`).
#' 4. `delta_cohort_split = C4 - C3`: Cohort-split distortion relative to
#'    canonical `milk_animals` dairy routing (negative for dairy cattle when
#'    cows are split uniformly across six cohorts).
#' 5. `delta_adult_weight_gain = C5 - C4`: Net energy for growth (`NEg`, IPCC
#'    Eq. 10.6) booked on mature cohorts (`"Adult Female"`, `"Adult Male"`,
#'    `"Adult"`, `"Sows"`, `"Boars"`, `"Layers"`).
#'
#' Whenever all checkpoints are strictly positive, the five corresponding
#' multiplicative ratios (`ratio_comparator_edition = C1 / C0`,
#' `ratio_head_count = C2 / C1`, `ratio_ge_ym_residual = C3 / C2`,
#' `ratio_cohort_split = C4 / C3`, `ratio_adult_weight_gain = C5 / C4`)
#' multiply identically to `total_ratio = C5 / C0`.
#'
#' Rows with missing (`NA`) checkpoint values (for example an unresolved
#' external comparator row or an uncovered species under
#' `options$tier2_uncovered = "leave_na"`) stay `NA` in `by_polity_species` and
#' are excluded jointly from both sides of the rolled-up totals in
#' `by_species`, `by_region`, and `summary`, with their count recorded in
#' `n_na_rows` so incomplete rows never turn into zeros or break paired totals.
#'
#' This function is a pure offline diagnostic and leaves all default WHEP
#' emission pipelines unchanged (Policy 18).
#'
#' @param data Data frame or tibble of livestock herds carrying `species`,
#'   `heads` (or `cohort_heads` when already expanded with `cohort`), and a
#'   territorial key (`polity_code`, `reporting_polity_code`, `iso3`, or
#'   `region`). Optional columns include `year`, `diet_quality`,
#'   `milk_yield_kg_day`, `weight_gain_kg_day`, `weight`, `temperature_c`,
#'   `pregnant_fraction`, `fat_percent`, `protein_percent`, `lactose_percent`,
#'   and `system`. Missing or absent `diet_quality` entries are explicitly set
#'   to `"Medium"` for the diagnostic run and recorded in `summary`.
#' @param tier1_ref Optional data frame or tibble giving external Tier 1
#'   comparator enteric CH4 emissions (for example pinned FAOSTAT IPCC 2006
#'   Tier 1 from `spatialize-livestock-country-data`). Must carry the same
#'   territorial key column as `data`, `species` (or unambiguous single-species
#'   `species_group`), optional `year`, an emission column (`enteric_ch4_kt`,
#'   `enteric_ch4_tier1`, or `enteric_ch4_kg`), and optional `heads` (or
#'   `heads_ref`). When `NULL` (default), Tier 1 comparator emissions are
#'   computed from `data` using `tier1_source`.
#' @param tier1_source Character scalar selecting the WHEP Tier 1 emission
#'   factor source when `tier1_ref` is `NULL`: `"ipcc_2019"` (default, current
#'   WHEP Tier 1 default from [ipcc_enteric_ef_tier1]), `"as_shipped"` (legacy
#'   pre-`whep#601` tables predominantly holding IPCC 2006 Tables 10.10 and
#'   10.11), or `"ipcc_2019_refinement"` (verified CSV table from
#'   [get_ipcc_2019_refinement_coefs()]). Ignored when `tier1_ref` is supplied.
#' @param tier2_config Optional named list configuring the evaluated Tier 2
#'   run and optional counterfactual sensitivities:
#'   - `method_cohorts`: `"milk_animals"` (default, routes `"Cattle, dairy"` to
#'     `"Adult Female"`) or `"uniform"` (equal split across cohorts).
#'   - `adult_weight_gain`: `"zero_mature"` (default, zero `NEg` on mature
#'     cohorts per IPCC 2019 p. 10.18), `"species_default"` (applies species
#'     default or supplied `weight_gain_kg_day` to mature cohorts to reproduce
#'     pre-`whep#1471` behavior), or `"as_supplied"` (retains caller-supplied
#'     `weight_gain_kg_day` verbatim on mature cohorts).
#'   - `system_shares`: Optional custom system-share tibble passed to
#'     [calculate_cohorts_systems()]. Default `NULL`.
#'   - `include_sensitivity`: Logical scalar. If `TRUE` (default), returns
#'     one-at-a-time counterfactual sensitivities (`uniform_cohorts`,
#'     `adult_weight_gain`, `zero_milk_yield`, `diet_low`, `diet_high`) in
#'     `sensitivity`.
#' @param unit Character scalar giving the output emission unit: `"kt"`
#'   (default, kilotonnes CH4, where `1 kt = 1e6 kg`) or `"kg"` (kilograms
#'   CH4).
#' @inheritParams manure_engine_options
#'
#' @return A named list of tibbles, each preserving restricted-input
#'   provenance via [whep_carry_access()]:
#'   - `by_polity_species`: One row per `(territory, [year,] species)` with
#'     head counts, all six checkpoints (`tier1_ref_ch4` through `tier2_ch4`),
#'     `total_gap`, `total_ratio`, `total_pct_gap`, the five additive deltas
#'     (`delta_comparator_edition`, `delta_head_count`, `delta_cohort_split`,
#'     `delta_adult_weight_gain`, `delta_ge_ym_residual`), `component_sum`,
#'     `conservation_err`, the five multiplicative ratios and
#'     `ratio_product_err`, plus biophysical diagnostics (`ef_tier1_ref_kg_head`,
#'     `ef_tier1_2019_kg_head`, `ef_tier2_kg_head`, `tier2_ge_mj_head_day`,
#'     `tier2_ym_pct`, `tier2_adult_neg_mj_day`, `tier2_milk_kg_head_day`).
#'   - `by_species`: Exact aggregation across polities by `species`.
#'   - `by_region`: Exact aggregation by IPCC region (`ipcc_region`).
#'   - `summary`: One-row global summary including configuration metadata and
#'     `max_row_conservation_err`.
#'   - `sensitivity`: Counterfactual sensitivity table by `(scenario, species)`
#'     when `tier2_config$include_sensitivity` is `TRUE`, otherwise `NULL`.
#'
#' @seealso [calculate_enteric_ch4()], [calculate_cohorts_systems()],
#'   [estimate_energy_demand()], [diagnose_ipcc_2019_divergence()]
#' @export
#'
#' @examples
#' herd <- tibble::tribble(
#'   ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
#'   "DEU-1990-2025", 2020L, "Cattle, dairy",     4e6,    22,
#'   "DEU-1990-2025", 2020L, "Cattle, non-dairy", 7e6,    NA_real_,
#'   "IND-1949-2025", 2020L, "Buffalo",           1e7,    5
#' )
#' diag <- diagnose_enteric_ch4_tier_gap(
#'   herd,
#'   tier1_source = "as_shipped",
#'   tier2_config = list(
#'     method_cohorts = "uniform",
#'     adult_weight_gain = "species_default"
#'   )
#' )
#' diag$by_species[, c(
#'   "species",
#'   "total_gap",
#'   "delta_comparator_edition",
#'   "delta_cohort_split",
#'   "delta_adult_weight_gain",
#'   "delta_ge_ym_residual",
#'   "conservation_err"
#' )]
diagnose_enteric_ch4_tier_gap <- function(
  data,
  tier1_ref = NULL,
  tier1_source = c("ipcc_2019", "as_shipped", "ipcc_2019_refinement"),
  tier2_config = list(),
  unit = c("kt", "kg"),
  options = list()
) {
  tier1_source <- rlang::arg_match(tier1_source)
  unit <- rlang::arg_match(unit)
  opt <- .manure_options(options)
  cfg <- .etd_validate_tier2_config(tier2_config)
  checked <- .etd_validate_inputs(data, tier1_ref)

  if (checked$empty) {
    return(.etd_empty_result(
      checked = checked,
      tier1_source = tier1_source,
      cfg = cfg,
      unit = unit,
      raw_data = data,
      raw_ref = tier1_ref
    ))
  }

  prep <- .etd_prepare_herd(checked$data, checked$key_cols, checked$terr_col)
  scale <- if (identical(unit, "kt")) 1e6 else 1
  t1_2019_src <- .etd_resolve_2019_src(tier1_source, options)

  t1_eval <- .etd_eval_tier1(
    herd_base = prep$herd_base,
    tier1_ref = checked$tier1_ref,
    key_cols = checked$key_cols,
    terr_col = checked$terr_col,
    tier1_source = tier1_source,
    t1_2019_src = t1_2019_src,
    opt = opt
  )

  t2_eval <- .etd_eval_tier2_ladder(
    prep = prep,
    key_cols = checked$key_cols,
    cfg = cfg,
    opt = opt,
    t1_2019_src = t1_2019_src
  )

  by_row <- .etd_assemble_rows(
    t1_eval = t1_eval,
    t2_eval = t2_eval,
    key_cols = checked$key_cols,
    terr_col = checked$terr_col,
    unit = unit,
    scale = scale,
    camelid_mapping = opt$camelid_mapping
  )
  .etd_assert_conservation(by_row)

  by_species <- .etd_summarise_by_col(by_row, "species", unit, scale)
  by_region <- .etd_summarise_by_col(by_row, "ipcc_region", unit, scale)
  summary_tbl <- .etd_summarise_global(
    by_row = by_row,
    checked = checked,
    prep = prep,
    tier1_source = tier1_source,
    cfg = cfg,
    unit = unit,
    scale = scale
  )
  .etd_assert_conservation(by_species)
  .etd_assert_conservation(by_region)
  .etd_assert_conservation(summary_tbl)

  sens_tbl <- if (cfg$include_sensitivity) {
    .etd_eval_sensitivity(
      prep = prep,
      by_row = by_row,
      by_species = by_species,
      key_cols = checked$key_cols,
      cfg = cfg,
      opt = opt,
      t1_2019_src = t1_2019_src,
      unit = unit,
      scale = scale
    )
  }

  list(
    by_polity_species = whep_carry_access(by_row, data, tier1_ref),
    by_species = whep_carry_access(by_species, data, tier1_ref),
    by_region = whep_carry_access(by_region, data, tier1_ref),
    summary = whep_carry_access(summary_tbl, data, tier1_ref),
    sensitivity = if (!is.null(sens_tbl)) {
      whep_carry_access(sens_tbl, data, tier1_ref)
    }
  )
}

# Private helpers (.etd_*) ----

#' Validate `tier2_config` list and fill defaults.
#' @noRd
.etd_validate_tier2_config <- function(tier2_config) {
  if (!is.list(tier2_config)) {
    cli::cli_abort(
      "{.arg tier2_config} must be a named list.",
      class = "whep_error_invalid_arg"
    )
  }
  allowed <- c(
    "method_cohorts",
    "adult_weight_gain",
    "system_shares",
    "include_sensitivity"
  )
  if (length(tier2_config) > 0L) {
    nms <- names(tier2_config)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "Every element of {.arg tier2_config} must be named.",
        class = "whep_error_invalid_arg"
      )
    }
    bad <- setdiff(nms, allowed)
    if (length(bad) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg tier2_config} field{?s}: {.field {bad}}.",
          i = "Allowed fields are {.field {allowed}}."
        ),
        class = "whep_error_invalid_arg"
      )
    }
  }
  method_cohorts <- tier2_config$method_cohorts %||% "milk_animals"
  method_cohorts <- rlang::arg_match(
    method_cohorts,
    c("milk_animals", "uniform"),
    error_arg = "tier2_config$method_cohorts"
  )
  adult_wg <- tier2_config$adult_weight_gain %||% "zero_mature"
  adult_wg <- rlang::arg_match(
    adult_wg,
    c("zero_mature", "species_default", "as_supplied"),
    error_arg = "tier2_config$adult_weight_gain"
  )
  sys_shares <- tier2_config$system_shares %||% NULL
  if (!is.null(sys_shares)) {
    req_ss <- c("species_gen", "system", "system_share")
    if (
      !is.data.frame(sys_shares) || !all(rlang::has_name(sys_shares, req_ss))
    ) {
      cli::cli_abort(
        "{.code tier2_config$system_shares} must be a data frame with columns
         {.field {req_ss}}.",
        class = "whep_error_invalid_arg"
      )
    }
  }
  inc_sens <- tier2_config$include_sensitivity %||% TRUE
  if (!rlang::is_bool(inc_sens)) {
    cli::cli_abort(
      "{.code tier2_config$include_sensitivity} must be {.val TRUE} or
       {.val FALSE}.",
      class = "whep_error_invalid_arg"
    )
  }
  list(
    method_cohorts = method_cohorts,
    adult_weight_gain = adult_wg,
    system_shares = sys_shares,
    include_sensitivity = inc_sens
  )
}

#' Validate `data` and optional `tier1_ref` at the public boundary.
#' @noRd
.etd_validate_inputs <- function(data, tier1_ref) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame or tibble.",
      class = "whep_error_invalid_arg"
    )
  }
  df <- .as_livestock_tibble(data)
  terr_candidates <- c("polity_code", "reporting_polity_code", "iso3", "region")
  terr_hits <- intersect(terr_candidates, names(df))
  if (length(terr_hits) == 0L) {
    cli::cli_abort(
      c(
        "{.arg data} must carry a territorial key column.",
        i = "Supply one of {.field {terr_candidates}}."
      ),
      class = "whep_error_invalid_arg"
    )
  }
  terr_col <- terr_hits[[1L]]

  if (!rlang::has_name(df, "species")) {
    cli::cli_abort(
      "{.arg data} must carry a {.field species} column.",
      class = "whep_error_invalid_arg"
    )
  }
  has_ch <- rlang::has_name(df, "cohort_heads")
  has_hd <- rlang::has_name(df, "heads")
  if (!has_hd && !has_ch) {
    cli::cli_abort(
      "{.arg data} must carry a {.field heads} or {.field cohort_heads}
       column.",
      class = "whep_error_invalid_arg"
    )
  }
  cnt_col <- if (has_ch) "cohort_heads" else "heads"
  cnt_vec <- df[[cnt_col]]
  if (!is.numeric(cnt_vec)) {
    cli::cli_abort(
      "{.field {cnt_col}} in {.arg data} must be numeric.",
      class = "whep_error_invalid_arg"
    )
  }
  if (
    any(cnt_vec < 0, na.rm = TRUE) ||
      any(is.nan(cnt_vec)) ||
      any(!is.finite(cnt_vec) & !is.na(cnt_vec))
  ) {
    cli::cli_abort(
      "{.field {cnt_col}} in {.arg data} must be finite and non-negative.",
      class = "whep_error_invalid_arg"
    )
  }

  ref_norm <- if (!is.null(tier1_ref)) {
    .etd_validate_tier1_ref(tier1_ref, terr_col)
  }

  use_year <- rlang::has_name(df, "year") &&
    (is.null(ref_norm) || rlang::has_name(ref_norm, "year"))
  key_cols <- if (use_year) {
    c(terr_col, "year", "species")
  } else {
    c(terr_col, "species")
  }

  list(
    data = df,
    tier1_ref = ref_norm,
    terr_col = terr_col,
    key_cols = key_cols,
    use_year = use_year,
    empty = nrow(df) == 0L && (is.null(ref_norm) || nrow(ref_norm) == 0L)
  )
}

#' Validate and normalize external `tier1_ref` table into internal kg CH4.
#' @noRd
.etd_validate_tier1_ref <- function(tier1_ref, terr_col) {
  if (!is.data.frame(tier1_ref)) {
    cli::cli_abort(
      "{.arg tier1_ref} must be a data frame, tibble, or {.code NULL}.",
      class = "whep_error_invalid_arg"
    )
  }
  ref <- .as_livestock_tibble(tier1_ref)
  if (!rlang::has_name(ref, terr_col)) {
    cli::cli_abort(
      "{.arg tier1_ref} must carry the same territorial key {.field {terr_col}}
       as {.arg data}.",
      class = "whep_error_invalid_arg"
    )
  }
  if (!rlang::has_name(ref, "species")) {
    if (rlang::has_name(ref, "species_group")) {
      ref <- .etd_map_species_group(ref)
    } else {
      cli::cli_abort(
        "{.arg tier1_ref} must carry a {.field species} or single-species
         {.field species_group} column.",
        class = "whep_error_invalid_arg"
      )
    }
  }
  em_cols <- intersect(
    c("enteric_ch4_kt", "enteric_ch4_tier1", "enteric_ch4_kg"),
    names(ref)
  )
  if (length(em_cols) == 0L) {
    cli::cli_abort(
      "{.arg tier1_ref} must carry one of {.field enteric_ch4_kt},
       {.field enteric_ch4_tier1}, or {.field enteric_ch4_kg}.",
      class = "whep_error_invalid_arg"
    )
  }
  em_col <- em_cols[[1L]]
  em_val <- ref[[em_col]]
  if (!is.numeric(em_val)) {
    cli::cli_abort(
      "{.field {em_col}} in {.arg tier1_ref} must be numeric.",
      class = "whep_error_invalid_arg"
    )
  }
  if (
    any(em_val < 0, na.rm = TRUE) ||
      any(is.nan(em_val)) ||
      any(!is.finite(em_val) & !is.na(em_val))
  ) {
    cli::cli_abort(
      "{.field {em_col}} in {.arg tier1_ref} must be finite and non-negative.",
      class = "whep_error_invalid_arg"
    )
  }
  ref$.etd_ref_kg <- if (identical(em_col, "enteric_ch4_kt")) {
    as.numeric(em_val) * 1e6
  } else {
    as.numeric(em_val)
  }

  hd_cols <- intersect(c("heads_ref", "heads"), names(ref))
  if (length(hd_cols) > 0L) {
    hd_col <- hd_cols[[1L]]
    hd_val <- ref[[hd_col]]
    if (!is.numeric(hd_val) || any(hd_val < 0, na.rm = TRUE)) {
      cli::cli_abort(
        "{.field {hd_col}} in {.arg tier1_ref} must be numeric and
         non-negative.",
        class = "whep_error_invalid_arg"
      )
    }
    ref$.etd_ref_heads <- as.numeric(hd_val)
    ref$.etd_has_ref_heads <- TRUE
  } else {
    ref$.etd_ref_heads <- NA_real_
    ref$.etd_has_ref_heads <- FALSE
  }
  ref
}

#' Map unambiguous single-species spatializer groups onto IPCC species labels.
#' @noRd
.etd_map_species_group <- function(ref) {
  lut <- .gridded_species_map()
  sg <- as.character(ref$species_group)
  bad <- setdiff(unique(sg[!is.na(sg)]), lut$species_group)
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Aggregate {.field species_group} value{?s} in {.arg tier1_ref}
         cannot map 1-to-1 to IPCC species: {.val {bad}}.",
        i = "Split aggregate groups to species grain and supply a
             {.field species} column."
      ),
      class = "whep_error_invalid_arg"
    )
  }
  ref$species <- lut$species[match(sg, lut$species_group)]
  ref
}

#' Pick which IPCC 2019 Tier 1 table anchors Checkpoint C1/C2.
#' @noRd
.etd_resolve_2019_src <- function(tier1_source, options) {
  if (
    identical(tier1_source, "ipcc_2019_refinement") ||
      identical(options$enteric_ef_source, "ipcc_2019_refinement")
  ) {
    "ipcc_2019_refinement"
  } else {
    "ipcc_2019"
  }
}

#' Normalize input herd data and separate expanded vs unexpanded forms.
#' @noRd
.etd_prepare_herd <- function(df, key_cols, terr_col) {
  n <- nrow(df)
  if (n == 0L) {
    return(list(
      raw = df,
      herd_base = df,
      is_expanded = FALSE,
      diet_assumed_n = 0L
    ))
  }
  diet_assumed_n <- 0L
  if (!rlang::has_name(df, "diet_quality")) {
    df$diet_quality <- rep("Medium", n)
    diet_assumed_n <- n
  } else {
    miss_d <- is.na(df$diet_quality)
    if (any(miss_d)) {
      df$diet_quality[miss_d] <- "Medium"
      diet_assumed_n <- sum(miss_d)
    }
  }
  if (!rlang::has_name(df, "heads") && rlang::has_name(df, "cohort_heads")) {
    df$heads <- df$cohort_heads
  }
  df[[terr_col]] <- as.character(df[[terr_col]])
  df$species <- as.character(df$species)

  is_expanded <- rlang::has_name(df, "cohort") && !all(is.na(df$cohort))
  herd_base <- if (is_expanded) {
    .etd_collapse_cohorts_to_herd(df, key_cols)
  } else {
    df
  }
  list(
    raw = df,
    herd_base = herd_base,
    is_expanded = is_expanded,
    diet_assumed_n = diet_assumed_n
  )
}

#' Extract `key_cols` at `idx` as a tibble.
#' @noRd
.etd_slice_keys <- function(df, key_cols, idx) {
  cols <- stats::setNames(
    vector("list", length(key_cols)),
    key_cols
  )
  for (col in key_cols) {
    cols[[col]] <- df[[col]][idx]
  }
  tibble::new_tibble(cols, nrow = length(idx))
}

#' Collapse pre-expanded cohort rows back to herd grain for canonical C3.
#' @noRd
.etd_collapse_cohorts_to_herd <- function(df, key_cols) {
  keys <- tibble::new_tibble(unclass(df)[key_cols], nrow = nrow(df))
  gid <- vctrs::vec_group_id(keys)
  n_grp <- max(gid)
  first_idx <- match(seq_len(n_grp), gid)
  cnt <- as.numeric(.animal_count(df))
  out <- .etd_slice_keys(df, key_cols, first_idx)
  out$heads <- as.numeric(rowsum(cnt, gid, reorder = TRUE))

  wt_cols <- intersect(
    c(
      "milk_yield_kg_day",
      "temperature_c",
      "fat_percent",
      "protein_percent",
      "lactose_percent",
      "grazing_distance_km",
      "work_hours_day",
      "work_coef",
      "cfi"
    ),
    names(df)
  )
  for (col in wt_cols) {
    out[[col]] <- .etd_group_wmean(df[[col]], cnt, gid, n_grp)
  }
  if (rlang::has_name(df, "weight_gain_kg_day")) {
    stages <- .cohort_life_stages()
    mature <- stages$cohort[.is_mature_stage(stages$cohort_life_stage)]
    grow_w <- ifelse(df$cohort %in% mature, 0, cnt)
    out$weight_gain_kg_day <- .etd_group_wmean(
      df$weight_gain_kg_day,
      grow_w,
      gid,
      n_grp
    )
  }
  out$diet_quality <- as.character(df$diet_quality[first_idx])
  out
}

#' Weighted mean per integer group ID, returning `NA` when all values are `NA`.
#' @noRd
.etd_group_wmean <- function(x, w, gid, n_grp) {
  x_num <- as.numeric(x)
  ok <- !is.na(x_num) & !is.na(w) & w > 0
  res <- rep(NA_real_, n_grp)
  if (!any(ok)) {
    return(res)
  }
  num <- as.numeric(rowsum(x_num[ok] * w[ok], gid[ok], reorder = TRUE))
  den <- as.numeric(rowsum(w[ok], gid[ok], reorder = TRUE))
  grp_u <- sort(unique(gid[ok]))
  res[grp_u] <- num / den
  res
}

#' Evaluate Tier 1 checkpoints C0, C1, and C2 per unique key.
#' @noRd
.etd_eval_tier1 <- function(
  herd_base,
  tier1_ref,
  key_cols,
  terr_col,
  tier1_source,
  t1_2019_src,
  opt
) {
  opt_2019 <- opt
  opt_2019$enteric_ef_source <- t1_2019_src
  opt_2019$ef_edition <- NULL

  t2_keys <- if (nrow(herd_base) > 0L) {
    t1_on_t2 <- calculate_enteric_ch4(herd_base, tier = 1, options = opt_2019)
    .etd_agg_tier1_frame(t1_on_t2, key_cols, "enteric_ch4_tier1", "heads")
  } else {
    .etd_empty_t1_agg(key_cols, herd_base)
  }

  if (is.null(tier1_ref)) {
    opt_comp <- opt
    opt_comp$enteric_ef_source <- tier1_source
    opt_comp$ef_edition <- NULL
    comp_df <- calculate_enteric_ch4(herd_base, tier = 1, options = opt_comp)
    comp_agg <- .etd_agg_tier1_frame(
      comp_df,
      key_cols,
      "enteric_ch4_tier1",
      "heads"
    )
    # Match explicitly on key_cols because `.join_enteric_ef_tier1()` partitions
    # cattle and non-cattle rows and can reorder rows relative to `t2_keys`.
    c_idx <- .etd_match_key_tbl(t2_keys, comp_agg, key_cols)
    out <- t2_keys
    out$heads_tier1 <- out$heads_agg
    out$heads_tier2 <- out$heads_agg
    out$c0_kg <- comp_agg$ch4_kg[c_idx]
    out$c1_kg <- out$ch4_kg
    out$c2_kg <- out$ch4_kg
    out$ef_2019 <- ifelse(
      out$heads_agg > 0,
      out$ch4_kg / out$heads_agg,
      NA_real_
    )
    return(out)
  }

  ref_agg <- .etd_agg_ref_frame(tier1_ref, key_cols, terr_col)
  union_keys <- .etd_union_keys(t2_keys, ref_agg, key_cols)
  idx_t2 <- .etd_match_key_tbl(union_keys, t2_keys, key_cols)
  idx_ref <- .etd_match_key_tbl(union_keys, ref_agg, key_cols)

  in_t2 <- !is.na(idx_t2)
  in_ref <- !is.na(idx_ref)
  has_ref_heads <- any(ref_agg$has_ref_heads)

  if (any(in_ref & !in_t2) && !has_ref_heads) {
    cli::cli_abort(
      c(
        "{sum(in_ref & !in_t2)} key{?s} in {.arg tier1_ref} {?is/are} absent
         from {.arg data}, and {.arg tier1_ref} carries no {.field heads}
         column.",
        i = "Supply {.field heads} (or {.field heads_ref}) in
             {.arg tier1_ref} so IPCC 2019 comparator emissions and head-count
             deltas are well defined."
      ),
      class = "whep_error_invalid_arg"
    )
  }

  # Exact IPCC 2019 Tier 1 EF on every union key via a 1-head prototype.
  proto <- union_keys
  proto$heads <- rep(1, nrow(proto))
  ef_2019 <- calculate_enteric_ch4(
    proto,
    tier = 1,
    options = opt_2019
  )$enteric_ef_kgch4

  heads_t2 <- ifelse(in_t2, t2_keys$heads_agg[idx_t2], 0)
  heads_t1 <- ifelse(
    in_ref,
    ifelse(
      ref_agg$has_ref_heads[idx_ref],
      ref_agg$heads_ref[idx_ref],
      heads_t2
    ),
    0
  )
  c0_kg <- ifelse(in_ref, ref_agg$ch4_kg[idx_ref], 0)
  c1_kg <- heads_t1 * ef_2019
  c2_kg <- ifelse(in_t2, t2_keys$ch4_kg[idx_t2], 0)

  out <- union_keys
  out$heads_tier1 <- heads_t1
  out$heads_tier2 <- heads_t2
  out$c0_kg <- c0_kg
  out$c1_kg <- c1_kg
  out$c2_kg <- c2_kg
  out$ef_2019 <- ef_2019
  out
}

#' Aggregate a Tier 1 calculated tibble onto `key_cols` via integer group IDs.
#' @noRd
.etd_agg_tier1_frame <- function(df, key_cols, ch4_col, hd_col) {
  keys <- tibble::new_tibble(unclass(df)[key_cols], nrow = nrow(df))
  gid <- vctrs::vec_group_id(keys)
  n_grp <- max(gid)
  first_idx <- match(seq_len(n_grp), gid)
  out <- .etd_slice_keys(df, key_cols, first_idx)
  out$heads_agg <- as.numeric(rowsum(
    as.numeric(df[[hd_col]]),
    gid,
    reorder = TRUE
  ))
  out$ch4_kg <- as.numeric(rowsum(
    as.numeric(df[[ch4_col]]),
    gid,
    reorder = TRUE
  ))
  out
}

#' Aggregate external `tier1_ref` onto `key_cols` via integer group IDs.
#' @noRd
.etd_agg_ref_frame <- function(ref, key_cols, terr_col) {
  ref[[terr_col]] <- as.character(ref[[terr_col]])
  ref$species <- as.character(ref$species)
  if (nrow(ref) == 0L) {
    out <- .etd_slice_keys(ref, key_cols, integer())
    out$ch4_kg <- numeric()
    out$heads_ref <- numeric()
    out$has_ref_heads <- logical()
    return(out)
  }
  keys <- tibble::new_tibble(unclass(ref)[key_cols], nrow = nrow(ref))
  gid <- vctrs::vec_group_id(keys)
  n_grp <- max(gid)
  first_idx <- match(seq_len(n_grp), gid)
  out <- .etd_slice_keys(ref, key_cols, first_idx)
  out$ch4_kg <- as.numeric(rowsum(ref$.etd_ref_kg, gid, reorder = TRUE))
  has_hd <- any(ref$.etd_has_ref_heads)
  out$has_ref_heads <- rep(has_hd, n_grp)
  out$heads_ref <- if (has_hd) {
    as.numeric(rowsum(ref$.etd_ref_heads, gid, reorder = TRUE))
  } else {
    rep(NA_real_, n_grp)
  }
  out
}

#' Build empty Tier 1 aggregate schema matching `key_cols`.
#' @noRd
.etd_empty_t1_agg <- function(key_cols, template) {
  out <- .etd_slice_keys(template, key_cols, integer())
  out$heads_agg <- numeric()
  out$ch4_kg <- numeric()
  out
}

#' Union unique keys across two tables without year-free territorial joins.
#' @noRd
.etd_union_keys <- function(x, y, key_cols) {
  kx <- tibble::new_tibble(unclass(x)[key_cols], nrow = nrow(x))
  ky <- tibble::new_tibble(unclass(y)[key_cols], nrow = nrow(y))
  both <- vctrs::vec_rbind(kx, ky)
  vctrs::vec_unique(both)
}

#' Match rows of `x` into unique-key table `y` on `key_cols`.
#' @noRd
.etd_match_key_tbl <- function(x, y, key_cols) {
  kx <- tibble::new_tibble(unclass(x)[key_cols], nrow = nrow(x))
  ky <- tibble::new_tibble(unclass(y)[key_cols], nrow = nrow(y))
  vctrs::vec_match(kx, ky)
}

#' Run Tier 2 checkpoints C3 (canonical), C4 (cohort split), and C5 (evaluated).
#' @noRd
.etd_eval_tier2_ladder <- function(prep, key_cols, cfg, opt, t1_2019_src) {
  if (nrow(prep$herd_base) == 0L) {
    out <- .etd_slice_keys(prep$herd_base, key_cols, integer())
    out$c3_kg <- numeric()
    out$c4_kg <- numeric()
    out$c5_kg <- numeric()
    out$ge_mj_day <- numeric()
    out$ym_pct <- numeric()
    out$adult_neg_mj_day <- numeric()
    out$milk_kg_day <- numeric()
    out$method_scope <- character()
    return(out)
  }

  opt_t2 <- opt
  opt_t2$enteric_ef_source <- t1_2019_src
  opt_t2$ef_edition <- NULL

  exp_c3 <- prep$herd_base |>
    calculate_cohorts_systems(
      system_shares = cfg$system_shares,
      method_cohorts = "milk_animals"
    ) |>
    .etd_apply_adult_wg(mode = "zero_mature")
  res_c3 <- .etd_run_enteric_t2(exp_c3, opt_t2)

  same_c4_c3 <- !prep$is_expanded &&
    identical(cfg$method_cohorts, "milk_animals")
  exp_c4 <- if (same_c4_c3) {
    exp_c3
  } else if (prep$is_expanded) {
    .etd_apply_adult_wg(prep$raw, mode = "zero_mature")
  } else {
    prep$herd_base |>
      calculate_cohorts_systems(
        system_shares = cfg$system_shares,
        method_cohorts = cfg$method_cohorts
      ) |>
      .etd_apply_adult_wg(mode = "zero_mature")
  }
  res_c4 <- if (same_c4_c3) res_c3 else .etd_run_enteric_t2(exp_c4, opt_t2)

  same_c5_c4 <- identical(cfg$adult_weight_gain, "zero_mature")
  exp_c5 <- if (same_c5_c4) {
    exp_c4
  } else if (
    prep$is_expanded && identical(cfg$adult_weight_gain, "as_supplied")
  ) {
    prep$raw
  } else if (prep$is_expanded) {
    .etd_apply_adult_wg(prep$raw, mode = cfg$adult_weight_gain)
  } else {
    prep$herd_base |>
      calculate_cohorts_systems(
        system_shares = cfg$system_shares,
        method_cohorts = cfg$method_cohorts
      ) |>
      .etd_apply_adult_wg(mode = cfg$adult_weight_gain)
  }
  res_c5 <- if (same_c5_c4) res_c4 else .etd_run_enteric_t2(exp_c5, opt_t2)

  agg_c3 <- .etd_agg_t2_checkpoint(res_c3, key_cols, opt_t2$camelid_mapping)
  agg_c4 <- if (same_c4_c3) {
    agg_c3
  } else {
    .etd_agg_t2_checkpoint(res_c4, key_cols, opt_t2$camelid_mapping)
  }
  agg_c5 <- if (same_c5_c4) {
    agg_c4
  } else {
    .etd_agg_t2_checkpoint(res_c5, key_cols, opt_t2$camelid_mapping)
  }

  idx4 <- .etd_match_key_tbl(agg_c3, agg_c4, key_cols)
  idx5 <- .etd_match_key_tbl(agg_c3, agg_c5, key_cols)

  out <- tibble::new_tibble(unclass(agg_c3)[key_cols], nrow = nrow(agg_c3))
  out$c3_kg <- agg_c3$ch4_kg
  out$c4_kg <- agg_c4$ch4_kg[idx4]
  out$c5_kg <- agg_c5$ch4_kg[idx5]
  out$ge_mj_day <- agg_c5$ge_mj_day[idx5]
  out$ym_pct <- agg_c5$ym_pct[idx5]
  out$adult_neg_mj_day <- agg_c5$adult_neg_mj_day[idx5]
  out$milk_kg_day <- agg_c5$milk_kg_day[idx5]
  out$method_scope <- agg_c5$method_scope[idx5]
  out
}

#' Set mature-cohort `weight_gain_kg_day` per diagnostic policy.
#' @noRd
.etd_apply_adult_wg <- function(data, mode) {
  if (nrow(data) == 0L || identical(mode, "as_supplied")) {
    return(data)
  }
  stages <- .cohort_life_stages()
  mature <- stages$cohort[.is_mature_stage(stages$cohort_life_stage)]
  is_mat <- rlang::has_name(data, "cohort") && any(data$cohort %in% mature)
  if (!is_mat) {
    return(data)
  }
  mat_mask <- data$cohort %in% mature
  if (!rlang::has_name(data, "weight_gain_kg_day")) {
    data$weight_gain_kg_day <- rep(NA_real_, nrow(data))
  }
  if (identical(mode, "zero_mature")) {
    data$weight_gain_kg_day[mat_mask] <- 0
    return(data)
  }
  sp_gen <- if (rlang::has_name(data, "species_gen")) {
    data$species_gen
  } else {
    .get_general_species(data$species)
  }
  def_key <- dplyr::case_when(
    .is_dairy(data$species) & sp_gen == "Cattle" ~ "Dairy Cattle",
    sp_gen == "Cattle" ~ "Other Cattle",
    TRUE ~ sp_gen
  )
  defs <- livestock_production_defaults
  def_wg <- defs$weight_gain_kg_day[match(def_key, defs$category)]
  def_wg[is.na(def_wg)] <- 0
  cur_wg <- as.numeric(data$weight_gain_kg_day)
  cur_wg[mat_mask] <- ifelse(
    !is.na(cur_wg[mat_mask]) & cur_wg[mat_mask] > 0,
    cur_wg[mat_mask],
    def_wg[mat_mask]
  )
  data$weight_gain_kg_day <- cur_wg
  data
}

#' Muffle repeated `whep_tier2_uncovered` informational messages.
#' @noRd
.etd_muffle_uncovered_msg <- function(cnd) {
  if (inherits(cnd, "message")) {
    tryInvokeRestart("muffleMessage")
  }
}

#' Run `calculate_enteric_ch4(tier = 2)` with repeated info messages muffled.
#' @noRd
.etd_run_enteric_t2 <- function(data, opt) {
  withCallingHandlers(
    calculate_enteric_ch4(data, tier = 2, options = opt),
    whep_tier2_uncovered = .etd_muffle_uncovered_msg
  )
}

#' Aggregate a Tier 2 cohort-level emission table onto `key_cols`.
#' @noRd
.etd_agg_t2_checkpoint <- function(res, key_cols, camelid_mapping) {
  keys <- tibble::new_tibble(unclass(res)[key_cols], nrow = nrow(res))
  gid <- vctrs::vec_group_id(keys)
  n_grp <- max(gid)
  first_idx <- match(seq_len(n_grp), gid)
  cnt <- as.numeric(.animal_count(res))

  out <- .etd_slice_keys(res, key_cols, first_idx)
  out$ch4_kg <- as.numeric(rowsum(
    as.numeric(res$enteric_ch4_tier2),
    gid,
    reorder = TRUE
  ))

  covered <- .has_tier2_method(out$species, camelid_mapping)
  out$method_scope <- ifelse(covered, "tier2_energy_balance", "tier1_fallback")

  ge_vec <- if (rlang::has_name(res, "gross_energy")) {
    as.numeric(res$gross_energy)
  } else {
    rep(NA_real_, nrow(res))
  }
  ym_vec <- if (rlang::has_name(res, "ym_factor")) {
    as.numeric(res$ym_factor)
  } else {
    rep(NA_real_, nrow(res))
  }
  milk_vec <- if (rlang::has_name(res, "milk_yield_kg_day")) {
    as.numeric(res$milk_yield_kg_day)
  } else {
    rep(0, nrow(res))
  }
  neg_vec <- if (rlang::has_name(res, "ne_growth")) {
    as.numeric(res$ne_growth)
  } else {
    rep(NA_real_, nrow(res))
  }
  stage_vec <- if (rlang::has_name(res, "cohort_life_stage")) {
    res$cohort_life_stage
  } else {
    rep(NA_character_, nrow(res))
  }
  mat_neg <- ifelse(
    is.na(neg_vec),
    NA_real_,
    ifelse(.is_mature_stage(stage_vec), neg_vec, 0)
  )

  out$ge_mj_day <- .etd_group_wmean(ge_vec, cnt, gid, n_grp)
  out$ym_pct <- .etd_group_wmean(ym_vec, cnt, gid, n_grp)
  out$adult_neg_mj_day <- .etd_group_wmean(mat_neg, cnt, gid, n_grp)
  out$milk_kg_day <- .etd_group_wmean(milk_vec, cnt, gid, n_grp)
  out
}

#' Assemble the per-key (polity, optional year, species) decomposition tibble.
#' @noRd
.etd_assemble_rows <- function(
  t1_eval,
  t2_eval,
  key_cols,
  terr_col,
  unit,
  scale,
  camelid_mapping = "legacy_camels"
) {
  idx_t2 <- .etd_match_key_tbl(t1_eval, t2_eval, key_cols)
  in_t2 <- !is.na(idx_t2)

  c0 <- t1_eval$c0_kg / scale
  c1 <- t1_eval$c1_kg / scale
  c2 <- t1_eval$c2_kg / scale
  c3 <- ifelse(in_t2, t2_eval$c3_kg[idx_t2] / scale, 0)
  c4 <- ifelse(in_t2, t2_eval$c4_kg[idx_t2] / scale, 0)
  c5 <- ifelse(in_t2, t2_eval$c5_kg[idx_t2] / scale, 0)

  ipcc_reg <- .etd_ipcc_region(t1_eval, terr_col)
  sp_gen <- .get_general_species(t1_eval$species, camelid_mapping)
  scope <- ifelse(
    in_t2,
    t2_eval$method_scope[idx_t2],
    ifelse(
      .has_tier2_method(t1_eval$species, camelid_mapping = camelid_mapping),
      "tier2_energy_balance",
      "tier1_fallback"
    )
  )

  h1 <- t1_eval$heads_tier1
  h2 <- t1_eval$heads_tier2

  out <- tibble::new_tibble(unclass(t1_eval)[key_cols], nrow = nrow(t1_eval))
  out$species_gen <- sp_gen
  out$ipcc_region <- ipcc_reg
  out$tier2_method_scope <- scope
  out$unit <- rep(unit, nrow(t1_eval))
  out$heads_tier1 <- h1
  out$heads_tier2 <- h2
  out$heads_diff <- h2 - h1
  out <- .etd_attach_decomposition(out, c0, c1, c2, c3, c4, c5)

  out$ef_tier1_ref_kg_head <- ifelse(h1 > 0, (c0 * scale) / h1, NA_real_)
  out$ef_tier1_2019_kg_head <- t1_eval$ef_2019
  out$ef_tier2_kg_head <- ifelse(h2 > 0, (c5 * scale) / h2, NA_real_)
  out$tier2_ge_mj_head_day <- ifelse(
    in_t2,
    t2_eval$ge_mj_day[idx_t2],
    NA_real_
  )
  out$tier2_ym_pct <- ifelse(in_t2, t2_eval$ym_pct[idx_t2], NA_real_)
  out$tier2_adult_neg_mj_day <- ifelse(
    in_t2,
    t2_eval$adult_neg_mj_day[idx_t2],
    NA_real_
  )
  out$tier2_milk_kg_head_day <- ifelse(
    in_t2,
    t2_eval$milk_kg_day[idx_t2],
    NA_real_
  )
  out
}

#' Attach checkpoints, exact additive deltas, multiplicative ratios, and errors.
#' @noRd
.etd_attach_decomposition <- function(tbl, c0, c1, c2, c3, c4, c5) {
  d_comp <- c1 - c0
  d_head <- c2 - c1
  d_res <- c3 - c2
  d_coh <- c4 - c3
  d_awg <- c5 - c4
  tot_gap <- c5 - c0
  comp_sum <- d_comp + d_head + d_coh + d_awg + d_res
  cons_err <- comp_sum - tot_gap

  r_tot <- .etd_safe_ratio(c5, c0)
  r_comp <- .etd_safe_ratio(c1, c0)
  r_head <- .etd_safe_ratio(c2, c1)
  r_res <- .etd_safe_ratio(c3, c2)
  r_coh <- .etd_safe_ratio(c4, c3)
  r_awg <- .etd_safe_ratio(c5, c4)
  r_prod <- r_comp * r_head * r_res * r_coh * r_awg
  r_err <- ifelse(
    is.na(r_prod) | is.na(r_tot),
    NA_real_,
    r_prod - r_tot
  )

  tbl$tier1_ref_ch4 <- c0
  tbl$tier1_2019_ref_heads_ch4 <- c1
  tbl$tier1_2019_ch4 <- c2
  tbl$tier2_canonical_ch4 <- c3
  tbl$tier2_cohort_ch4 <- c4
  tbl$tier2_ch4 <- c5
  tbl$total_gap <- tot_gap
  tbl$total_ratio <- r_tot
  tbl$total_pct_gap <- ifelse(
    !is.na(c0) & c0 > 0,
    100 * tot_gap / c0,
    NA_real_
  )
  tbl$delta_comparator_edition <- d_comp
  tbl$delta_head_count <- d_head
  tbl$delta_cohort_split <- d_coh
  tbl$delta_adult_weight_gain <- d_awg
  tbl$delta_ge_ym_residual <- d_res
  tbl$component_sum <- comp_sum
  tbl$conservation_err <- cons_err
  tbl$ratio_comparator_edition <- r_comp
  tbl$ratio_head_count <- r_head
  tbl$ratio_cohort_split <- r_coh
  tbl$ratio_adult_weight_gain <- r_awg
  tbl$ratio_ge_ym_residual <- r_res
  tbl$ratio_product_err <- r_err
  tbl
}

#' Strictly positive denominator ratio, returning `NA_real_` otherwise.
#' @noRd
.etd_safe_ratio <- function(num, den) {
  ifelse(
    !is.na(num) & !is.na(den) & num > 0 & den > 0,
    num / den,
    NA_real_
  )
}

#' Resolve IPCC region label per row, labelling unresolved rows cleanly.
#' @noRd
.etd_ipcc_region <- function(df, terr_col) {
  reg <- if (identical(terr_col, "region")) {
    as.character(df$region)
  } else {
    .lve_ipcc_region_of(df)
  }
  ifelse(is.na(reg) | !nzchar(reg), "Global / Unmapped", reg)
}

#' Identify rows where all six checkpoints are non-missing.
#' @noRd
.etd_complete_mask <- function(tbl) {
  !is.na(tbl$tier1_ref_ch4) &
    !is.na(tbl$tier1_2019_ref_heads_ch4) &
    !is.na(tbl$tier1_2019_ch4) &
    !is.na(tbl$tier2_canonical_ch4) &
    !is.na(tbl$tier2_cohort_ch4) &
    !is.na(tbl$tier2_ch4)
}

#' Sum `x` over complete rows per group ID; returns `NA` for all-incomplete groups.
#' @noRd
.etd_group_sum_complete <- function(x, gid, n_grp, complete) {
  res <- rep(NA_real_, n_grp)
  if (!any(complete)) {
    return(res)
  }
  s <- as.numeric(rowsum(
    as.numeric(x[complete]),
    gid[complete],
    reorder = TRUE
  ))
  grp_u <- sort(unique(gid[complete]))
  res[grp_u] <- s
  res
}

#' Assert float64 additive conservation on every row.
#' @noRd
.etd_assert_conservation <- function(tbl) {
  if (nrow(tbl) == 0L) {
    return(invisible(NULL))
  }
  scale <- pmax(
    1,
    abs(tbl$tier1_ref_ch4),
    abs(tbl$tier2_ch4),
    na.rm = TRUE
  )
  tol <- 1e-12 * scale
  bad <- !is.na(tbl$conservation_err) & abs(tbl$conservation_err) > tol
  if (any(bad)) {
    max_err <- max(abs(tbl$conservation_err[bad]))
    cli::cli_abort(
      "Enteric CH4 gap decomposition failed conservation check
       (max error {.val {signif(max_err, 4)}}).",
      class = "whep_error_enteric_conservation"
    )
  }
  invisible(NULL)
}

#' Aggregate `by_polity_species` across one column with paired completeness.
#' @noRd
.etd_summarise_by_col <- function(by_row, group_col, unit, scale) {
  g_vals <- by_row[[group_col]]
  gid <- vctrs::vec_group_id(g_vals)
  n_grp <- max(gid)
  first_idx <- match(seq_len(n_grp), gid)
  complete <- .etd_complete_mask(by_row)

  n_rows <- as.integer(tabulate(gid, nbins = n_grp))
  n_na <- as.integer(tabulate(gid[!complete], nbins = n_grp))
  h1 <- .etd_group_sum_complete(by_row$heads_tier1, gid, n_grp, complete)
  h2 <- .etd_group_sum_complete(by_row$heads_tier2, gid, n_grp, complete)
  c0 <- .etd_group_sum_complete(by_row$tier1_ref_ch4, gid, n_grp, complete)
  c1 <- .etd_group_sum_complete(
    by_row$tier1_2019_ref_heads_ch4,
    gid,
    n_grp,
    complete
  )
  c2 <- .etd_group_sum_complete(by_row$tier1_2019_ch4, gid, n_grp, complete)
  c3 <- .etd_group_sum_complete(
    by_row$tier2_canonical_ch4,
    gid,
    n_grp,
    complete
  )
  c4 <- .etd_group_sum_complete(by_row$tier2_cohort_ch4, gid, n_grp, complete)
  c5 <- .etd_group_sum_complete(by_row$tier2_ch4, gid, n_grp, complete)

  out <- tibble::new_tibble(
    stats::setNames(list(g_vals[first_idx]), group_col),
    nrow = n_grp
  )
  out$n_rows <- n_rows
  out$n_na_rows <- n_na
  out$unit <- rep(unit, n_grp)
  out$heads_tier1 <- h1
  out$heads_tier2 <- h2
  out$heads_diff <- h2 - h1
  out <- .etd_attach_decomposition(out, c0, c1, c2, c3, c4, c5)
  out$ef_tier1_ref_kg_head <- ifelse(
    !is.na(h1) & h1 > 0,
    (c0 * scale) / h1,
    NA_real_
  )
  out$ef_tier1_2019_kg_head <- ifelse(
    !is.na(h2) & h2 > 0,
    (c2 * scale) / h2,
    NA_real_
  )
  out$ef_tier2_kg_head <- ifelse(
    !is.na(h2) & h2 > 0,
    (c5 * scale) / h2,
    NA_real_
  )
  w_comp <- ifelse(complete, by_row$heads_tier2, 0)
  out$tier2_ge_mj_head_day <- .etd_group_wmean(
    by_row$tier2_ge_mj_head_day,
    w_comp,
    gid,
    n_grp
  )
  out$tier2_ym_pct <- .etd_group_wmean(
    by_row$tier2_ym_pct,
    w_comp,
    gid,
    n_grp
  )
  out$tier2_adult_neg_mj_day <- .etd_group_wmean(
    by_row$tier2_adult_neg_mj_day,
    w_comp,
    gid,
    n_grp
  )
  out$tier2_milk_kg_head_day <- .etd_group_wmean(
    by_row$tier2_milk_kg_head_day,
    w_comp,
    gid,
    n_grp
  )
  out[order(out[[group_col]]), , drop = FALSE]
}

#' Build one-row global summary tibble.
#' @noRd
.etd_summarise_global <- function(
  by_row,
  checked,
  prep,
  tier1_source,
  cfg,
  unit,
  scale
) {
  complete <- .etd_complete_mask(by_row)
  has_comp <- any(complete)
  c0 <- if (has_comp) sum(by_row$tier1_ref_ch4[complete]) else NA_real_
  c1 <- if (has_comp) {
    sum(by_row$tier1_2019_ref_heads_ch4[complete])
  } else {
    NA_real_
  }
  c2 <- if (has_comp) sum(by_row$tier1_2019_ch4[complete]) else NA_real_
  c3 <- if (has_comp) sum(by_row$tier2_canonical_ch4[complete]) else NA_real_
  c4 <- if (has_comp) sum(by_row$tier2_cohort_ch4[complete]) else NA_real_
  c5 <- if (has_comp) sum(by_row$tier2_ch4[complete]) else NA_real_
  h1 <- if (has_comp) sum(by_row$heads_tier1[complete]) else NA_real_
  h2 <- if (has_comp) sum(by_row$heads_tier2[complete]) else NA_real_

  comp_label <- if (is.null(checked$tier1_ref)) {
    tier1_source
  } else {
    "supplied_tier1_ref"
  }
  max_err <- if (all(is.na(by_row$conservation_err))) {
    NA_real_
  } else {
    max(abs(by_row$conservation_err), na.rm = TRUE)
  }

  out <- tibble::tibble(
    n_rows = nrow(by_row),
    n_na_rows = as.integer(sum(!complete)),
    n_polities = length(unique(by_row[[checked$terr_col]])),
    n_species = length(unique(by_row$species)),
    comparator_source = comp_label,
    tier2_cohort_method = if (prep$is_expanded) {
      "supplied_cohorts"
    } else {
      cfg$method_cohorts
    },
    adult_weight_gain_mode = cfg$adult_weight_gain,
    diet_assumed_medium_rows = as.integer(prep$diet_assumed_n),
    unit = unit,
    heads_tier1 = h1,
    heads_tier2 = h2,
    heads_diff = h2 - h1
  )
  out <- .etd_attach_decomposition(out, c0, c1, c2, c3, c4, c5)
  out$ef_tier1_ref_kg_head <- ifelse(
    !is.na(h1) & h1 > 0,
    (c0 * scale) / h1,
    NA_real_
  )
  out$ef_tier1_2019_kg_head <- ifelse(
    !is.na(h2) & h2 > 0,
    (c2 * scale) / h2,
    NA_real_
  )
  out$ef_tier2_kg_head <- ifelse(
    !is.na(h2) & h2 > 0,
    (c5 * scale) / h2,
    NA_real_
  )
  out$max_row_conservation_err <- max_err
  out
}

#' Run a single counterfactual Tier 2 sensitivity scenario aggregated by species.
#' @noRd
.etd_run_sensitivity_scenario <- function(
  label,
  df,
  mc,
  awg,
  system_shares,
  opt_t2,
  unit,
  scale
) {
  exp_df <- df |>
    calculate_cohorts_systems(
      system_shares = system_shares,
      method_cohorts = mc
    ) |>
    .etd_apply_adult_wg(mode = awg)
  res <- .etd_run_enteric_t2(exp_df, opt_t2)
  sp <- as.character(res$species)
  gid <- vctrs::vec_group_id(sp)
  n_grp <- max(gid)
  first_idx <- match(seq_len(n_grp), gid)
  tibble::tibble(
    scenario = rep(label, n_grp),
    species = sp[first_idx],
    unit = rep(unit, n_grp),
    heads_tier2 = as.numeric(rowsum(
      as.numeric(.animal_count(res)),
      gid,
      reorder = TRUE
    )),
    tier2_ch4 = as.numeric(rowsum(
      as.numeric(res$enteric_ch4_tier2),
      gid,
      reorder = TRUE
    )) /
      scale
  )
}

#' Evaluate one-at-a-time counterfactual levers on the canonical Tier 2 herd.
#' @noRd
.etd_eval_sensitivity <- function(
  prep,
  by_row,
  by_species,
  key_cols,
  cfg,
  opt,
  t1_2019_src,
  unit,
  scale
) {
  if (nrow(prep$herd_base) == 0L) {
    return(.etd_empty_sensitivity())
  }
  complete <- .etd_complete_mask(by_row)
  if (!any(complete)) {
    return(.etd_empty_sensitivity())
  }
  comp_keys <- .etd_slice_keys(by_row, key_cols, which(complete))
  hb_idx <- .etd_match_key_tbl(prep$herd_base, comp_keys, key_cols)
  hb <- prep$herd_base[!is.na(hb_idx), , drop = FALSE]
  if (nrow(hb) == 0L) {
    return(.etd_empty_sensitivity())
  }
  opt_t2 <- opt
  opt_t2$enteric_ef_source <- t1_2019_src
  opt_t2$ef_edition <- NULL

  hb_nomilk <- hb
  hb_nomilk$milk_yield_kg_day <- rep(0, nrow(hb_nomilk))
  hb_low <- hb
  hb_low$diet_quality <- rep("Low", nrow(hb_low))
  hb_high <- hb
  hb_high$diet_quality <- rep("High", nrow(hb_high))

  ss <- cfg$system_shares
  raw_s <- dplyr::bind_rows(
    .etd_run_sensitivity_scenario(
      "canonical_tier2",
      hb,
      "milk_animals",
      "zero_mature",
      ss,
      opt_t2,
      unit,
      scale
    ),
    .etd_run_sensitivity_scenario(
      "uniform_cohorts",
      hb,
      "uniform",
      "zero_mature",
      ss,
      opt_t2,
      unit,
      scale
    ),
    .etd_run_sensitivity_scenario(
      "adult_weight_gain",
      hb,
      "milk_animals",
      "species_default",
      ss,
      opt_t2,
      unit,
      scale
    ),
    .etd_run_sensitivity_scenario(
      "zero_milk_yield",
      hb_nomilk,
      "milk_animals",
      "zero_mature",
      ss,
      opt_t2,
      unit,
      scale
    ),
    .etd_run_sensitivity_scenario(
      "diet_low",
      hb_low,
      "milk_animals",
      "zero_mature",
      ss,
      opt_t2,
      unit,
      scale
    ),
    .etd_run_sensitivity_scenario(
      "diet_high",
      hb_high,
      "milk_animals",
      "zero_mature",
      ss,
      opt_t2,
      unit,
      scale
    )
  )

  can <- raw_s[raw_s$scenario == "canonical_tier2", , drop = FALSE]
  c_idx <- match(raw_s$species, can$species)
  s_idx <- match(raw_s$species, by_species$species)
  can_ch4 <- can$tier2_ch4[c_idx]
  t1_ref <- by_species$tier1_ref_ch4[s_idx]
  t1_19 <- by_species$tier1_2019_ch4[s_idx]

  raw_s$delta_vs_canonical <- raw_s$tier2_ch4 - can_ch4
  raw_s$pct_vs_canonical <- ifelse(
    !is.na(can_ch4) & can_ch4 > 0,
    100 * raw_s$delta_vs_canonical / can_ch4,
    NA_real_
  )
  raw_s$ratio_vs_tier1_ref <- .etd_safe_ratio(raw_s$tier2_ch4, t1_ref)
  raw_s$ratio_vs_tier1_2019 <- .etd_safe_ratio(raw_s$tier2_ch4, t1_19)
  raw_s
}

#' Build zero-row aggregated table matching `.etd_summarise_by_col()` schema.
#' @noRd
.etd_empty_agg_tbl <- function(col) {
  out <- tibble::new_tibble(
    stats::setNames(list(character()), col),
    nrow = 0L
  )
  out$n_rows <- integer()
  out$n_na_rows <- integer()
  out$unit <- character()
  out$heads_tier1 <- numeric()
  out$heads_tier2 <- numeric()
  out$heads_diff <- numeric()
  out <- .etd_attach_decomposition(
    out,
    numeric(),
    numeric(),
    numeric(),
    numeric(),
    numeric(),
    numeric()
  )
  out$ef_tier1_ref_kg_head <- numeric()
  out$ef_tier1_2019_kg_head <- numeric()
  out$ef_tier2_kg_head <- numeric()
  out$tier2_ge_mj_head_day <- numeric()
  out$tier2_ym_pct <- numeric()
  out$tier2_adult_neg_mj_day <- numeric()
  out$tier2_milk_kg_head_day <- numeric()
  out
}

#' Return properly typed empty diagnostic result carrying access provenance.
#' @noRd
.etd_empty_result <- function(
  checked,
  tier1_source,
  cfg,
  unit,
  raw_data,
  raw_ref
) {
  key_cols <- checked$key_cols
  key_list <- stats::setNames(vector("list", length(key_cols)), key_cols)
  for (col in key_cols) {
    key_list[[col]] <- if (identical(col, "year")) integer() else character()
  }
  by_row <- tibble::new_tibble(key_list, nrow = 0L)
  by_row$species_gen <- character()
  by_row$ipcc_region <- character()
  by_row$tier2_method_scope <- character()
  by_row$unit <- character()
  by_row$heads_tier1 <- numeric()
  by_row$heads_tier2 <- numeric()
  by_row$heads_diff <- numeric()
  by_row <- .etd_attach_decomposition(
    by_row,
    numeric(),
    numeric(),
    numeric(),
    numeric(),
    numeric(),
    numeric()
  )
  by_row$ef_tier1_ref_kg_head <- numeric()
  by_row$ef_tier1_2019_kg_head <- numeric()
  by_row$ef_tier2_kg_head <- numeric()
  by_row$tier2_ge_mj_head_day <- numeric()
  by_row$tier2_ym_pct <- numeric()
  by_row$tier2_adult_neg_mj_day <- numeric()
  by_row$tier2_milk_kg_head_day <- numeric()

  comp_label <- if (is.null(checked$tier1_ref)) {
    tier1_source
  } else {
    "supplied_tier1_ref"
  }
  summary_tbl <- tibble::tibble(
    n_rows = 0L,
    n_na_rows = 0L,
    n_polities = 0L,
    n_species = 0L,
    comparator_source = comp_label,
    tier2_cohort_method = cfg$method_cohorts,
    adult_weight_gain_mode = cfg$adult_weight_gain,
    diet_assumed_medium_rows = 0L,
    unit = unit,
    heads_tier1 = 0,
    heads_tier2 = 0,
    heads_diff = 0
  )
  summary_tbl <- .etd_attach_decomposition(summary_tbl, 0, 0, 0, 0, 0, 0)
  summary_tbl$ef_tier1_ref_kg_head <- NA_real_
  summary_tbl$ef_tier1_2019_kg_head <- NA_real_
  summary_tbl$ef_tier2_kg_head <- NA_real_
  summary_tbl$max_row_conservation_err <- 0

  list(
    by_polity_species = whep_carry_access(by_row, raw_data, raw_ref),
    by_species = whep_carry_access(
      .etd_empty_agg_tbl("species"),
      raw_data,
      raw_ref
    ),
    by_region = whep_carry_access(
      .etd_empty_agg_tbl("ipcc_region"),
      raw_data,
      raw_ref
    ),
    summary = whep_carry_access(summary_tbl, raw_data, raw_ref),
    sensitivity = if (cfg$include_sensitivity) {
      whep_carry_access(.etd_empty_sensitivity(), raw_data, raw_ref)
    }
  )
}

#' Empty sensitivity table schema.
#' @noRd
.etd_empty_sensitivity <- function() {
  tibble::tibble(
    scenario = character(),
    species = character(),
    unit = character(),
    heads_tier2 = numeric(),
    tier2_ch4 = numeric(),
    delta_vs_canonical = numeric(),
    pct_vs_canonical = numeric(),
    ratio_vs_tier1_ref = numeric(),
    ratio_vs_tier1_2019 = numeric()
  )
}

#' Return verified IPCC 2019 Refinement Tier 1 livestock coefficients
#'
#' @description
#' Reads one of the primary-source-verified IPCC (2019) Refinement to the 2006
#' IPCC Guidelines (Vol. 4, Ch. 10 and Ch. 11) Tier 1 livestock coefficient
#' tables shipped under `inst/extdata/coefs/` for `eduaguilera/whep#601`:
#'
#' - `"enteric_ef"`: `ipcc_2019_refinement_enteric_ef.csv`, transcribing
#'   Table 10.11 (Updated) pp. 10.40-10.43 (regional cattle and buffalo,
#'   including Tier 1 regional means and Tier 1a high/low productivity rows)
#'   and Table 10.10 (Updated) p. 10.38 (non-cattle species split by
#'   productivity system). Cells with no published factor (North America and
#'   Oceania buffalo, poultry) are retained as explicit `NA` rows.
#' - `"n2o_ef3"`: `ipcc_2019_refinement_n2o_ef3.csv`, transcribing every row
#'   of Table 10.21 (Updated) pp. 10.91-10.93 for direct manure management
#'   N2O (`EF3`), plus the Chapter 11 Table 11.1 (Updated) p. 11.13 grazing
#'   deposition factors (`EF3PRP,CPP` aggregated/wet/dry and `EF3PRP,SO`) to
#'   which Table 10.21 defers `Pasture/Range/Paddock`.
#' - `"n_excretion"`: `ipcc_2019_refinement_n_excretion_tier1.csv`, deriving
#'   annual per-head Tier 1 nitrogen excretion via Equation 10.30 (Updated)
#'   p. 10.80 (`nrate_kg_1000kg_day * tam_kg * 365 / 1000`) from Table 10.19
#'   (Updated) pp. 10.83-10.84 and Table 10A.5 (New) pp. 10.117-10.118.
#'   North America and Oceania buffalo are retained as explicit `NA` rows
#'   matching Table 10.19 footnote 2.
#'
#' Every row carries primary-source provenance (`ipcc_table` / `nrate_table` &
#' `tam_table`, page numbers, productivity/climate assumptions, unit, and PDF
#' MD5 checksum: `c1784e747af9bb307e93f4170c12679a` for Vol. 4 Ch. 10 and
#' `06c11d4f5a2b729564f8b3bd1ba11824` for Vol. 4 Ch. 11).
#'
#' @param table Character scalar naming the verified IPCC 2019 Refinement table
#'   to load: `"enteric_ef"`, `"n2o_ef3"`, or `"n_excretion"`.
#' @return A tibble containing the requested verified coefficient table with
#'   full provenance columns.
#' @export
#' @examples
#' get_ipcc_2019_refinement_coefs("enteric_ef")
#' get_ipcc_2019_refinement_coefs("n2o_ef3")
#' get_ipcc_2019_refinement_coefs("n_excretion")
get_ipcc_2019_refinement_coefs <- function(
  table = c("enteric_ef", "n2o_ef3", "n_excretion")
) {
  table <- rlang::arg_match(table)
  csv_name <- switch(
    table,
    enteric_ef = "ipcc_2019_refinement_enteric_ef",
    n2o_ef3 = "ipcc_2019_refinement_n2o_ef3",
    n_excretion = "ipcc_2019_refinement_n_excretion_tier1"
  )
  whep_coef_table(csv_name)
}

#' Diagnose divergence between legacy `ipcc_2019_*` datasets and 2019 Refinement
#'
#' @description
#' Pure offline comparison of the four legacy `ipcc_2019_*` package datasets
#' audited in `eduaguilera/whep#601` ([ipcc_2019_enteric_ef_cattle],
#' [ipcc_2019_enteric_ef_other], [ipcc_2019_n2o_ef_direct], and
#' [ipcc_2019_n_excretion]) against the primary-source-verified IPCC (2019)
#' Refinement tables returned by [get_ipcc_2019_refinement_coefs()].
#'
#' Where a single legacy row spans multiple 2019 Refinement rows (for example,
#' legacy `Sheep`, `Goats`, and `Swine` against High/Low productivity systems in
#' Table 10.10, legacy `Buffalo` against regional Table 10.11 rows, legacy
#' `Pasture/Range/Paddock` against Ch. 11 `cattle_poultry_pigs` and
#' `sheep_other`, or legacy `"Global"` non-cattle N excretion against all nine
#' regional rows), every comparison pair is emitted with its `context` and
#' `region` tagged so no divergence is hidden.
#'
#' @param only_divergent Logical scalar. If `FALSE` (default), returns every
#'   audited cell including exact matches; if `TRUE`, keeps only rows where
#'   `differs` is `TRUE`.
#' @return A tibble with one row per audited cell containing `legacy_dataset`,
#'   `region`, `category`, `context`, `unit`, `stored_value`, `verified_value`,
#'   `diff_abs`, `pct_change`, `differs`, `status` (`"exact_match"`,
#'   `"diverges"`, `"no_ipcc_counterpart"`, or `"unpublished_in_2019"`),
#'   `stored_edition_provenance`, and `verified_source`.
#' @export
#' @examples
#' div <- diagnose_ipcc_2019_divergence()
#' dplyr::count(div, legacy_dataset, status)
diagnose_ipcc_2019_divergence <- function(only_divergent = FALSE) {
  if (!rlang::is_bool(only_divergent)) {
    cli::cli_abort(
      "{.arg only_divergent} must be {.val TRUE} or {.val FALSE}.",
      class = "whep_error_invalid_arg"
    )
  }
  enteric <- get_ipcc_2019_refinement_coefs("enteric_ef")
  ef3 <- get_ipcc_2019_refinement_coefs("n2o_ef3")
  nex <- get_ipcc_2019_refinement_coefs("n_excretion")

  out <- dplyr::bind_rows(
    .i19_divergence_cattle(enteric),
    .i19_divergence_other(enteric),
    .i19_divergence_ef3(ef3),
    .i19_divergence_nex(nex)
  ) |>
    .i19_finalize_divergence()

  if (only_divergent) {
    out <- out[out$differs, , drop = FALSE]
  }
  out
}

#' Check WHEP N excretion against FAOSTAT element 72538 and pasture-residual floor
#'
#' @description
#' Offline diagnostic comparing country-species (or country-year-species) WHEP
#' total livestock nitrogen excretion against FAOSTAT Emissions - Livestock
#' Manure element 72538 (`faostat_excreted_n`), plus the pasture (element
#' 72380) and positive residual (`max(0, 72538 - 72380 - 72386)`) floor checks
#' described in `eduaguilera/whep#601`.
#'
#' The function never mutates inputs or forces equality between WHEP and
#' FAOSTAT (the two use different IPCC editions and herd methods). Instead it
#' flags two independent anomalies:
#'
#' 1. **Extreme total ratio**: `whep_excreted_n / faostat_excreted_n` outside
#'    `ratio_bounds` (default `c(0.5, 2.0)`), reported in `ratio_flag` and
#'    `is_extreme_ratio`.
#' 2. **Before-loss pasture + residual floor infeasibility**:
#'    - `abs_floor_infeasibility_n = max(0, (faostat_pasture_n +
#'      faostat_residual_n) - whep_excreted_n)`: shortfall when WHEP total
#'      excretion is smaller than the absolute FAOSTAT pasture + positive
#'      residual streams combined.
#'    - `residual_infeasibility_n = max(0, faostat_residual_n -
#'      whep_excreted_n * (1 - faostat_pasture_share))`: shortfall when
#'      allocating FAOSTAT's pasture share onto WHEP's total leaves too little
#'      non-pasture excretion to fit FAOSTAT's positive residual stream
#'      (the exact infeasibility metric reported for LBN, NPL, PSE, SAU, and
#'      TUR in `eduaguilera/whep#601`).
#'
#' Both tables must be expressed in the same mass unit (for example tonnes N
#' per year). `faostat_manure` may be supplied either in wide format
#' (`faostat_excreted_n`, with optional `faostat_pasture_n` and
#' `faostat_treated_n`) or in long FAOSTAT format (`element_code` containing
#' `72538` and optionally `72380` / `72386`, plus `value`). Multiple rows with
#' the same key (for example dairy and non-dairy cattle mapped to `"cattle"`)
#' are summed before comparison.
#'
#' @param whep_excretion Data frame with a territory key (`polity_code`,
#'   `iso3`, or `area_code`), a species key (`species_group` or `species`), an
#'   optional `year` column, and one numeric excretion column
#'   (`whep_excreted_n`, `excreted_n`, `manure_n_t`, or `manure_n_mg`).
#' @param faostat_manure Data frame sharing the same territory and species key
#'   columns (and `year` when comparing by year), in either wide format
#'   (`faostat_excreted_n`, optional `faostat_pasture_n`, `faostat_treated_n`)
#'   or long format (`element_code` and `value`).
#' @param ratio_bounds Numeric vector of length 2 giving strictly positive
#'   `c(lower, upper)` bounds for `whep_excreted_n / faostat_excreted_n`.
#'   Defaults to `c(0.5, 2.0)`.
#' @return A tibble with one row per `(territory, [year], species)` key
#'   containing `whep_excreted_n`, `faostat_excreted_n`, `faostat_pasture_n`,
#'   `faostat_treated_n`, `faostat_pasture_share`, `faostat_residual_n`,
#'   `whep_to_faostat_ratio`, `ratio_flag`, `is_extreme_ratio`, `abs_floor_n`,
#'   `abs_floor_infeasibility_n`, `is_below_abs_floor`,
#'   `residual_infeasibility_n`, and `is_below_residual_floor`.
#' @export
#' @examples
#' whep_tbl <- tibble::tribble(
#'   ~iso3, ~species_group, ~whep_excreted_n,
#'   "NPL", "cattle",       56938.649,
#'   "DEU", "cattle",       950000.0
#' )
#' fao_tbl <- tibble::tribble(
#'   ~iso3, ~species_group, ~faostat_excreted_n, ~faostat_pasture_n,
#'   ~faostat_treated_n,
#'   "NPL", "cattle",       139621.035,          69873.628,
#'   33604.670,
#'   "DEU", "cattle",       920000.0,            250000.0,
#'   670000.0
#' )
#' check_excretion_faostat_floor(whep_tbl, fao_tbl)
check_excretion_faostat_floor <- function(
  whep_excretion,
  faostat_manure,
  ratio_bounds = c(0.5, 2.0)
) {
  .i19_validate_ratio_bounds(ratio_bounds)
  if (!is.data.frame(whep_excretion) || !is.data.frame(faostat_manure)) {
    cli::cli_abort(
      "{.arg whep_excretion} and {.arg faostat_manure} must be data frames.",
      class = "whep_error_excretion_floor_input"
    )
  }
  whep_in <- whep_excretion
  fao_in <- faostat_manure
  if (data.table::is.data.table(whep_excretion)) {
    whep_excretion <- data.table::copy(whep_excretion)
  }
  if (data.table::is.data.table(faostat_manure)) {
    faostat_manure <- data.table::copy(faostat_manure)
  }

  terr_col <- .i19_pick_shared_col(
    whep_excretion,
    faostat_manure,
    c("polity_code", "iso3", "area_code"),
    "territory"
  )
  sp_col <- .i19_pick_shared_col(
    whep_excretion,
    faostat_manure,
    c("species_group", "species"),
    "species"
  )
  use_year <- rlang::has_name(whep_excretion, "year") &&
    rlang::has_name(faostat_manure, "year")
  key_cols <- if (use_year) c(terr_col, "year", sp_col) else c(terr_col, sp_col)

  whep_agg <- .i19_prepare_whep_nex(whep_excretion, key_cols)
  fao_agg <- .i19_prepare_faostat_nex(faostat_manure, key_cols)

  if (nrow(whep_agg) == 0L && nrow(fao_agg) == 0L) {
    return(whep_carry_access(.i19_empty_floor_tbl(key_cols), whep_in, fao_in))
  }

  out <- .i19_assemble_floor_tbl(whep_agg, fao_agg, key_cols, ratio_bounds)
  whep_carry_access(out, whep_in, fao_in)
}

# Private helpers (.i19_*) ----

.i19_divergence_cattle <- function(enteric) {
  ref <- enteric[
    enteric$tier_level == "Tier 1" &
      enteric$category %in% c("Dairy Cattle", "Other Cattle"),
    ,
    drop = FALSE
  ]
  legacy <- whep::ipcc_2019_enteric_ef_cattle
  idx <- match(
    paste(legacy$region, legacy$category, sep = "\r"),
    paste(ref$region, ref$category, sep = "\r")
  )
  is_global <- legacy$region == "Global"
  verified <- ref$ef_kg_ch4_head_yr[idx]
  v_src <- ifelse(
    is_global,
    NA_character_,
    paste0(ref$ipcc_table[idx], ", ", ref$ipcc_page[idx])
  )
  tibble::tibble(
    legacy_dataset = "ipcc_2019_enteric_ef_cattle",
    region = as.character(legacy$region),
    category = as.character(legacy$category),
    context = ifelse(is_global, "Global fallback", "Tier 1 Mean"),
    unit = "kg CH4 head-1 yr-1",
    stored_value = as.numeric(legacy$ef_kg_head_yr),
    verified_value = as.numeric(verified),
    status_hint = ifelse(is_global, "no_ipcc_counterpart", NA_character_),
    stored_edition_provenance = .i19_cattle_provenance(
      legacy$region,
      legacy$category
    ),
    verified_source = v_src
  )
}

.i19_cattle_provenance <- function(region, category) {
  key <- paste(region, category, sep = " | ")
  neither <- c(
    "Oceania | Dairy Cattle",
    "Middle East | Dairy Cattle",
    "Indian Subcontinent | Dairy Cattle",
    "Indian Subcontinent | Other Cattle"
  )
  same_both <- c(
    "Eastern Europe | Other Cattle",
    "Latin America | Other Cattle"
  )
  dplyr::case_when(
    region == "Global" ~ "unverified_global_fallback",
    key %in% neither ~ "neither_edition",
    key %in% same_both ~ "both_editions_match",
    TRUE ~ "ipcc_2006_table_10_11"
  )
}

.i19_divergence_other <- function(enteric) {
  legacy <- whep::ipcc_2019_enteric_ef_other
  t10 <- enteric[
    enteric$tier_level == "Tier 1" &
      enteric$ipcc_table == "Table 10.10 (Updated)",
    ,
    drop = FALSE
  ]
  buf_ref <- enteric[
    enteric$tier_level == "Tier 1" & enteric$category == "Buffalo",
    ,
    drop = FALSE
  ]

  rows <- lapply(seq_len(nrow(legacy)), function(i) {
    cat_i <- legacy$category[[i]]
    val_i <- as.numeric(legacy$ef_kg_head_yr[[i]])
    if (identical(cat_i, "Buffalo")) {
      return(tibble::tibble(
        legacy_dataset = "ipcc_2019_enteric_ef_other",
        region = as.character(buf_ref$region),
        category = cat_i,
        context = "Tier 1 regional",
        unit = "kg CH4 head-1 yr-1",
        stored_value = val_i,
        verified_value = as.numeric(buf_ref$ef_kg_ch4_head_yr),
        status_hint = ifelse(
          is.na(buf_ref$ef_kg_ch4_head_yr),
          "unpublished_in_2019",
          NA_character_
        ),
        stored_edition_provenance = "ipcc_2006_table_10_10_developed",
        verified_source = paste0(buf_ref$ipcc_table, ", ", buf_ref$ipcc_page)
      ))
    }
    lookup_cat <- if (startsWith(cat_i, "Swine")) "Swine" else cat_i
    sub_ref <- t10[t10$category == lookup_cat, , drop = FALSE]
    tibble::tibble(
      legacy_dataset = "ipcc_2019_enteric_ef_other",
      region = as.character(sub_ref$region),
      category = cat_i,
      context = as.character(sub_ref$productivity_system),
      unit = "kg CH4 head-1 yr-1",
      stored_value = val_i,
      verified_value = as.numeric(sub_ref$ef_kg_ch4_head_yr),
      status_hint = ifelse(
        is.na(sub_ref$ef_kg_ch4_head_yr),
        "unpublished_in_2019",
        NA_character_
      ),
      stored_edition_provenance = .i19_other_provenance(
        cat_i,
        sub_ref$productivity_system
      ),
      verified_source = paste0(sub_ref$ipcc_table, ", ", sub_ref$ipcc_page)
    )
  })
  dplyr::bind_rows(rows)
}

.i19_other_provenance <- function(category, productivity_system) {
  dplyr::case_when(
    category == "Poultry" ~ "project_zero_assumption",
    category %in% c("Camels", "Horses", "Mules and Asses") ~
      "both_editions_match",
    category == "Goats" & productivity_system == "Low" ~
      "both_editions_match",
    startsWith(category, "Swine") & productivity_system == "High" ~
      "both_editions_match",
    TRUE ~ "ipcc_2006_table_10_10_developed"
  )
}

.i19_divergence_ef3 <- function(ef3) {
  ref <- ef3[
    ef3$climate_disaggregation %in% c("all", "aggregated"),
    ,
    drop = FALSE
  ]
  legacy <- whep::ipcc_2019_n2o_ef_direct
  rows <- lapply(seq_len(nrow(legacy)), function(i) {
    sys_i <- legacy$system[[i]]
    val_i <- as.numeric(legacy$ef_kg_n2o_n_per_kg_n[[i]])
    sub_ref <- ref[ref$system == sys_i, , drop = FALSE]
    if (nrow(sub_ref) == 0L) {
      return(tibble::tibble(
        legacy_dataset = "ipcc_2019_n2o_ef_direct",
        region = "All",
        category = sys_i,
        context = "WHEP composite or fallback",
        unit = "kg N2O-N (kg N excreted)-1",
        stored_value = val_i,
        verified_value = NA_real_,
        status_hint = "no_ipcc_counterpart",
        stored_edition_provenance = .i19_ef3_provenance(sys_i),
        verified_source = NA_character_
      ))
    }
    tibble::tibble(
      legacy_dataset = "ipcc_2019_n2o_ef_direct",
      region = "All",
      category = sys_i,
      context = as.character(sub_ref$animal_class),
      unit = "kg N2O-N (kg N excreted)-1",
      stored_value = val_i,
      verified_value = as.numeric(sub_ref$ef3_kg_n2o_n_per_kg_n),
      status_hint = ifelse(
        is.na(sub_ref$ef3_kg_n2o_n_per_kg_n),
        "unpublished_in_2019",
        NA_character_
      ),
      stored_edition_provenance = .i19_ef3_provenance(sys_i),
      verified_source = paste0(sub_ref$ipcc_table, ", ", sub_ref$ipcc_page)
    )
  })
  dplyr::bind_rows(rows)
}

.i19_ef3_provenance <- function(system) {
  both_match <- c(
    "Liquid/Slurry - With Crust",
    "Composting - In-vessel",
    "Poultry Manure - High Rise",
    "Poultry Manure - Deep Litter"
  )
  ipcc_2006 <- c(
    "Solid Storage",
    "Anaerobic Digester",
    "Composting - Static Pile",
    "Composting - Passive"
  )
  neither <- c(
    "Uncovered Anaerobic Lagoon",
    "Liquid/Slurry - No Crust",
    "Dry Lot",
    "Daily Spread",
    "Composting - Intensive"
  )
  dplyr::case_when(
    system %in% both_match ~ "both_editions_match",
    system %in% ipcc_2006 ~ "ipcc_2006_table_10_21",
    system == "Pasture/Range/Paddock" ~ "ipcc_2006_ch11_table_11_1_so",
    system == "Burned for Fuel" ~ "reported_outside_manure_ch10",
    system %in% neither ~ "neither_edition",
    TRUE ~ "whep_unverified_composite"
  )
}

.i19_divergence_nex <- function(nex) {
  legacy <- whep::ipcc_2019_n_excretion
  rows <- lapply(seq_len(nrow(legacy)), function(i) {
    reg_i <- legacy$region[[i]]
    cat_i <- legacy$category[[i]]
    val_i <- as.numeric(legacy$nex_kg_n_head_yr[[i]])
    if (
      identical(reg_i, "Global") && cat_i %in% c("Dairy Cattle", "Other Cattle")
    ) {
      return(tibble::tibble(
        legacy_dataset = "ipcc_2019_n_excretion",
        region = "Global",
        category = cat_i,
        context = "Global fallback",
        unit = "kg N head-1 yr-1",
        stored_value = val_i,
        verified_value = NA_real_,
        status_hint = "no_ipcc_counterpart",
        stored_edition_provenance = "unverified_global_fallback",
        verified_source = NA_character_
      ))
    }
    sub_ref <- if (identical(reg_i, "Global")) {
      nex[nex$category == cat_i, , drop = FALSE]
    } else {
      nex[nex$region == reg_i & nex$category == cat_i, , drop = FALSE]
    }
    v_src <- paste0(
      sub_ref$nrate_table,
      " (",
      sub_ref$nrate_page,
      ") x ",
      sub_ref$tam_table,
      " (",
      sub_ref$tam_page,
      ")"
    )
    tibble::tibble(
      legacy_dataset = "ipcc_2019_n_excretion",
      region = as.character(sub_ref$region),
      category = cat_i,
      context = ifelse(
        identical(reg_i, "Global"),
        paste0("Legacy Global vs ", sub_ref$productivity_system),
        as.character(sub_ref$productivity_system)
      ),
      unit = "kg N head-1 yr-1",
      stored_value = val_i,
      verified_value = as.numeric(sub_ref$nex_kg_head_yr),
      status_hint = ifelse(
        is.na(sub_ref$nex_kg_head_yr),
        "unpublished_in_2019",
        NA_character_
      ),
      stored_edition_provenance = "unverified_per_head_nex",
      verified_source = v_src
    )
  })
  dplyr::bind_rows(rows)
}

.i19_finalize_divergence <- function(tbl) {
  diff_abs <- tbl$verified_value - tbl$stored_value
  pct_change <- ifelse(
    !is.na(tbl$verified_value) &
      !is.na(tbl$stored_value) &
      abs(tbl$stored_value) > 0,
    100 * diff_abs / tbl$stored_value,
    NA_real_
  )
  exact <- !is.na(tbl$verified_value) &
    !is.na(tbl$stored_value) &
    abs(diff_abs) <= 1e-12
  status <- ifelse(
    !is.na(tbl$status_hint),
    tbl$status_hint,
    ifelse(exact, "exact_match", "diverges")
  )
  tibble::tibble(
    legacy_dataset = tbl$legacy_dataset,
    region = tbl$region,
    category = tbl$category,
    context = tbl$context,
    unit = tbl$unit,
    stored_value = tbl$stored_value,
    verified_value = tbl$verified_value,
    diff_abs = diff_abs,
    pct_change = pct_change,
    differs = status != "exact_match",
    status = status,
    stored_edition_provenance = tbl$stored_edition_provenance,
    verified_source = tbl$verified_source
  )
}

.i19_validate_ratio_bounds <- function(ratio_bounds) {
  valid <- is.numeric(ratio_bounds) &&
    length(ratio_bounds) == 2L &&
    all(is.finite(ratio_bounds)) &&
    ratio_bounds[[1L]] > 0 &&
    ratio_bounds[[1L]] < ratio_bounds[[2L]]
  if (!valid) {
    cli::cli_abort(
      "{.arg ratio_bounds} must be a finite numeric pair with \\
       0 < lower < upper.",
      class = "whep_error_excretion_floor_input"
    )
  }
  invisible(NULL)
}

.i19_pick_shared_col <- function(x, y, candidates, label) {
  found <- candidates[
    vapply(
      candidates,
      function(nm) rlang::has_name(x, nm) && rlang::has_name(y, nm),
      logical(1L)
    )
  ]
  if (length(found) == 0L) {
    cli::cli_abort(
      "Both tables must share a {label} column ({.val {candidates}}).",
      class = "whep_error_excretion_floor_input"
    )
  }
  found[[1L]]
}

.i19_validate_num_col <- function(x, col_name, arg_name) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      "Column {.field {col_name}} in {.arg {arg_name}} must be numeric.",
      class = "whep_error_excretion_floor_input"
    )
  }
  vals <- as.double(x)
  if (any(is.nan(vals)) || any(!is.na(vals) & !is.finite(vals))) {
    cli::cli_abort(
      "Column {.field {col_name}} in {.arg {arg_name}} must contain finite \\
       numeric values (or {.code NA}).",
      class = "whep_error_excretion_floor_input"
    )
  }
  vals
}

.i19_prepare_whep_nex <- function(df, key_cols) {
  val_candidates <- c(
    "whep_excreted_n",
    "excreted_n",
    "manure_n_t",
    "manure_n_mg"
  )
  val_col <- val_candidates[
    vapply(val_candidates, function(nm) rlang::has_name(df, nm), logical(1L))
  ]
  if (length(val_col) == 0L) {
    cli::cli_abort(
      "{.arg whep_excretion} must contain one excretion column from \\
       {.val {val_candidates}}.",
      class = "whep_error_excretion_floor_input"
    )
  }
  col_nm <- val_col[[1L]]
  vals <- .i19_validate_num_col(df[[col_nm]], col_nm, "whep_excretion")
  .i19_agg_by_key(df, key_cols, list(whep_excreted_n = vals))
}

.i19_prepare_faostat_nex <- function(df, key_cols) {
  is_wide <- rlang::has_name(df, "faostat_excreted_n")
  is_long <- rlang::has_name(df, "element_code") && rlang::has_name(df, "value")
  if (!is_wide && !is_long) {
    cli::cli_abort(
      "{.arg faostat_manure} must contain either {.field faostat_excreted_n} \\
       or FAOSTAT long columns {.field element_code} and {.field value}.",
      class = "whep_error_excretion_floor_input"
    )
  }
  if (is_wide) {
    n <- nrow(df)
    ex <- .i19_validate_num_col(
      df$faostat_excreted_n,
      "faostat_excreted_n",
      "faostat_manure"
    )
    pa <- if (rlang::has_name(df, "faostat_pasture_n")) {
      .i19_validate_num_col(
        df$faostat_pasture_n,
        "faostat_pasture_n",
        "faostat_manure"
      )
    } else {
      rep(NA_real_, n)
    }
    tr <- if (rlang::has_name(df, "faostat_treated_n")) {
      .i19_validate_num_col(
        df$faostat_treated_n,
        "faostat_treated_n",
        "faostat_manure"
      )
    } else {
      rep(NA_real_, n)
    }
    return(.i19_agg_by_key(
      df,
      key_cols,
      list(
        faostat_excreted_n = ex,
        faostat_pasture_n = pa,
        faostat_treated_n = tr
      )
    ))
  }
  .i19_pivot_faostat_long(df, key_cols)
}

.i19_pivot_faostat_long <- function(df, key_cols) {
  val <- .i19_validate_num_col(df$value, "value", "faostat_manure")
  if (nrow(df) == 0L) {
    return(.i19_agg_by_key(
      df,
      key_cols,
      list(
        faostat_excreted_n = numeric(0L),
        faostat_pasture_n = numeric(0L),
        faostat_treated_n = numeric(0L)
      )
    ))
  }
  ec <- as.integer(df$element_code)
  keep <- ec %in% c(72538L, 72380L, 72386L)
  if (!any(ec == 72538L, na.rm = TRUE)) {
    cli::cli_abort(
      "Long {.arg faostat_manure} must include element code {.val 72538} \\
       (total livestock manure N excreted).",
      class = "whep_error_excretion_floor_input"
    )
  }
  keep_idx <- which(keep)
  ec_k <- ec[keep_idx]
  val_k <- val[keep_idx]
  n_k <- length(keep_idx)
  key_df <- tibble::new_tibble(
    stats::setNames(
      lapply(key_cols, function(col) df[[col]][keep_idx]),
      key_cols
    ),
    nrow = n_k
  )
  ex <- rep(NA_real_, n_k)
  pa <- rep(NA_real_, n_k)
  tr <- rep(NA_real_, n_k)
  m_ex <- ec_k == 72538L
  m_pa <- ec_k == 72380L
  m_tr <- ec_k == 72386L
  ex[m_ex] <- val_k[m_ex]
  pa[m_pa] <- val_k[m_pa]
  tr[m_tr] <- val_k[m_tr]
  .i19_agg_by_key(
    key_df,
    key_cols,
    list(
      faostat_excreted_n = ex,
      faostat_pasture_n = pa,
      faostat_treated_n = tr
    )
  )
}

.i19_agg_by_key <- function(df, key_cols, value_lists) {
  n <- nrow(df)
  val_names <- names(value_lists)
  if (n == 0L) {
    empty_cols <- stats::setNames(
      lapply(key_cols, function(col) df[[col]][0L]),
      key_cols
    )
    for (nm in val_names) {
      empty_cols[[nm]] <- numeric(0L)
    }
    return(tibble::new_tibble(empty_cols, nrow = 0L))
  }
  cols <- stats::setNames(
    lapply(key_cols, function(col) df[[col]]),
    key_cols
  )
  cnt_names <- paste0(".i19_n_", seq_along(val_names))
  for (i in seq_along(val_names)) {
    v <- value_lists[[i]]
    cols[[val_names[[i]]]] <- v
    cols[[cnt_names[[i]]]] <- as.integer(!is.na(v))
  }
  dt <- data.table::setDT(cols)
  sum_cols <- c(val_names, cnt_names)
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = key_cols,
    .SDcols = sum_cols
  ]
  for (i in seq_along(val_names)) {
    nm <- val_names[[i]]
    cnt <- agg[[cnt_names[[i]]]]
    if (any(cnt == 0L)) {
      v <- agg[[nm]]
      v[cnt == 0L] <- NA_real_
      data.table::set(agg, j = nm, value = v)
    }
  }
  out_cols <- c(key_cols, val_names)
  lst <- as.list(agg[, out_cols, with = FALSE])
  attr(lst, ".internal.selfref") <- NULL
  tibble::new_tibble(lst, nrow = nrow(agg))
}

.i19_assemble_floor_tbl <- function(whep_agg, fao_agg, key_cols, ratio_bounds) {
  n_w <- nrow(whep_agg)
  n_f <- nrow(fao_agg)
  w_keys <- vector("list", length(key_cols))
  f_keys <- vector("list", length(key_cols))
  names(w_keys) <- key_cols
  names(f_keys) <- key_cols
  for (col in key_cols) {
    cast <- vctrs::vec_cast_common(whep_agg[[col]], fao_agg[[col]])
    w_keys[[col]] <- cast[[1L]]
    f_keys[[col]] <- cast[[2L]]
  }
  w_key_df <- tibble::new_tibble(w_keys, nrow = n_w)
  f_key_df <- tibble::new_tibble(f_keys, nrow = n_f)
  in_w <- vctrs::vec_match(f_key_df, w_key_df)
  fao_only <- which(is.na(in_w))
  n_f_only <- length(fao_only)
  n_out <- n_w + n_f_only

  out_cols <- vector("list", length(key_cols) + 14L)
  names(out_cols) <- c(
    key_cols,
    "whep_excreted_n",
    "faostat_excreted_n",
    "faostat_pasture_n",
    "faostat_treated_n",
    "faostat_pasture_share",
    "faostat_residual_n",
    "whep_to_faostat_ratio",
    "ratio_flag",
    "is_extreme_ratio",
    "abs_floor_n",
    "abs_floor_infeasibility_n",
    "is_below_abs_floor",
    "residual_infeasibility_n",
    "is_below_residual_floor"
  )
  for (col in key_cols) {
    out_cols[[col]] <- if (n_f_only == 0L) {
      w_keys[[col]]
    } else if (n_w == 0L) {
      f_keys[[col]][fao_only]
    } else {
      vctrs::vec_c(w_keys[[col]], f_keys[[col]][fao_only])
    }
  }

  w_ex <- if (n_f_only == 0L) {
    whep_agg$whep_excreted_n
  } else {
    c(whep_agg$whep_excreted_n, rep(NA_real_, n_f_only))
  }
  f_ex <- rep(NA_real_, n_out)
  f_pa <- rep(NA_real_, n_out)
  f_tr <- rep(NA_real_, n_out)
  hit_f <- which(!is.na(in_w))
  if (length(hit_f) > 0L) {
    w_pos <- in_w[hit_f]
    f_ex[w_pos] <- fao_agg$faostat_excreted_n[hit_f]
    f_pa[w_pos] <- fao_agg$faostat_pasture_n[hit_f]
    f_tr[w_pos] <- fao_agg$faostat_treated_n[hit_f]
  }
  if (n_f_only > 0L) {
    tail_pos <- seq.int(n_w + 1L, n_out)
    f_ex[tail_pos] <- fao_agg$faostat_excreted_n[fao_only]
    f_pa[tail_pos] <- fao_agg$faostat_pasture_n[fao_only]
    f_tr[tail_pos] <- fao_agg$faostat_treated_n[fao_only]
  }

  valid_f_ex <- is.finite(f_ex) & f_ex > 0
  p_share <- rep(NA_real_, n_out)
  ok_p <- valid_f_ex & is.finite(f_pa)
  p_share[ok_p] <- f_pa[ok_p] / f_ex[ok_p]

  f_res <- rep(NA_real_, n_out)
  ok_r <- is.finite(f_ex) & is.finite(f_pa) & is.finite(f_tr)
  f_res[ok_r] <- pmax(0, f_ex[ok_r] - f_pa[ok_r] - f_tr[ok_r])

  ratio <- rep(NA_real_, n_out)
  ok_rat <- valid_f_ex & is.finite(w_ex)
  ratio[ok_rat] <- w_ex[ok_rat] / f_ex[ok_rat]

  r_flag <- .i19_classify_ratio(ratio, ratio_bounds)
  is_ext <- r_flag == "below_lower" | r_flag == "above_upper"

  abs_floor <- rep(NA_real_, n_out)
  ok_af <- is.finite(f_pa) & is.finite(f_res)
  abs_floor[ok_af] <- f_pa[ok_af] + f_res[ok_af]

  abs_inf <- rep(NA_real_, n_out)
  ok_ai <- is.finite(abs_floor) & is.finite(w_ex)
  abs_inf[ok_ai] <- pmax(0, abs_floor[ok_ai] - w_ex[ok_ai])

  res_inf <- rep(NA_real_, n_out)
  ok_ri <- is.finite(f_res) & is.finite(p_share) & is.finite(w_ex)
  res_inf[ok_ri] <- pmax(0, f_res[ok_ri] - w_ex[ok_ri] * (1 - p_share[ok_ri]))

  out_cols$whep_excreted_n <- w_ex
  out_cols$faostat_excreted_n <- f_ex
  out_cols$faostat_pasture_n <- f_pa
  out_cols$faostat_treated_n <- f_tr
  out_cols$faostat_pasture_share <- p_share
  out_cols$faostat_residual_n <- f_res
  out_cols$whep_to_faostat_ratio <- ratio
  out_cols$ratio_flag <- r_flag
  out_cols$is_extreme_ratio <- is_ext
  out_cols$abs_floor_n <- abs_floor
  out_cols$abs_floor_infeasibility_n <- abs_inf
  out_cols$is_below_abs_floor <- is.finite(abs_inf) & abs_inf > 0
  out_cols$residual_infeasibility_n <- res_inf
  out_cols$is_below_residual_floor <- is.finite(res_inf) & res_inf > 0

  ord_keys <- lapply(out_cols[key_cols], .i19_order_key)
  ord <- do.call(order, c(ord_keys, list(method = "radix")))
  out_cols <- lapply(out_cols, `[`, ord)
  tibble::new_tibble(out_cols, nrow = n_out)
}

.i19_order_key <- function(x) {
  if (is.character(x)) {
    u <- unique(x)
    u_ord <- u[order(u)]
    return(match(x, u_ord))
  }
  x
}

.i19_classify_ratio <- function(ratio, ratio_bounds) {
  out <- rep("within_bounds", length(ratio))
  na_mask <- is.na(ratio)
  out[na_mask] <- "uncomparable"
  ok <- !na_mask
  out[ok & ratio < ratio_bounds[[1L]]] <- "below_lower"
  out[ok & ratio > ratio_bounds[[2L]]] <- "above_upper"
  out
}

.i19_empty_floor_tbl <- function(key_cols) {
  key_init <- stats::setNames(
    lapply(key_cols, function(col) {
      if (identical(col, "year") || identical(col, "area_code")) {
        integer(0L)
      } else {
        character(0L)
      }
    }),
    key_cols
  )
  dplyr::bind_cols(
    tibble::as_tibble(key_init),
    tibble::tibble(
      whep_excreted_n = numeric(0L),
      faostat_excreted_n = numeric(0L),
      faostat_pasture_n = numeric(0L),
      faostat_treated_n = numeric(0L),
      faostat_pasture_share = numeric(0L),
      faostat_residual_n = numeric(0L),
      whep_to_faostat_ratio = numeric(0L),
      ratio_flag = character(0L),
      is_extreme_ratio = logical(0L),
      abs_floor_n = numeric(0L),
      abs_floor_infeasibility_n = numeric(0L),
      is_below_abs_floor = logical(0L),
      residual_infeasibility_n = numeric(0L),
      is_below_residual_floor = logical(0L)
    )
  )
}

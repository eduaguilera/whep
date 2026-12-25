#' Return live-animal whole-body nutrient composition
#'
#' @description
#' Loads and validates the curated whole-body live-animal nutrient table
#' (`inst/extdata/coefs/live_animal_nutrients.csv`) covering every live-animal
#' item in [items_full] (`Cat_1 == "Live animals"`, 22 items). Existing
#' [items_full] and [biomass_coefs] defaults remain unchanged under standing
#' methodological Policy 18 until expert sign-off on downstream integration.
#'
#' All 12 sourced rows report elemental nitrogen (`n_kg_per_kg`), elemental
#' phosphorus (`p_kg_per_kg`), and elemental potassium (`k_kg_per_kg`) in kg
#' per kg of full live body weight (`gut_contents_included = TRUE`) verified
#' directly from Statistics Netherlands (Van der Most and Van Bruggen, 2025,
#' *Dierlijke mest en mineralen 2024*, Table 3.2.1 for grazing animals and
#' Table 4.2.1 for housed animals; elemental g/kg live weight divided by
#' 1000). Underlying pig updates come from Royer and Bikker (2025, Wageningen
#' Livestock Research Public Report 1554, \doi{10.18174/688160}, live-weight
#' basis including gut fill), and laying-hen crude protein and crude fat
#' (`protein_kg_per_kg = 0.1916`, `fat_kg_per_kg = 0.1571`, whole hen with
#' feathers and gut contents) come from van Eck et al. (2024, *Poultry Science*
#' 103(11):104124, \doi{10.1016/j.psj.2024.104124}, Table 8, White breed laying
#' weeks 20-75 mean), which is the primary source CBS Table 4.2.1 converts via
#' `CP / 6.25` to `30.7 g N/kg`.
#'
#' Published empty-body (gut-free) proximate compositions for cattle
#' (Lancaster, 2022, \doi{10.3390/ani12243554}, Table 4: 40.51% DM, 18.16% CP,
#' 18.03% fat of empty body weight) and pigs (Ruiz-Ascacibar et al., 2019,
#' \doi{10.1017/S1751731118000770}, Table 1: 16.5-17.3% CP and 16.3-22.1% fat
#' at 87 kg empty body weight) are intentionally not mixed into live-weight
#' rows without an explicit gut-fill conversion policy; `dm_kg_per_kg`,
#' `protein_kg_per_kg`, and `fat_kg_per_kg` remain `NA` where no live-weight
#' source has been verified.
#'
#' The 10 species without a verified live-weight source (buffaloes, geese,
#' asses, mules, camels, other camelids, other rodents, bees, game, and
#' animals live nes) are kept explicit with `coverage_status = "unsourced"`,
#' `borrowed_from = NA`, and `NA` nutrient columns rather than silently
#' borrowing from a relative.
#'
#' @param item_cbs Optional character vector of WHEP live-animal `item_cbs`
#'   names to filter to. When `NULL` (default), returns all live-animal items.
#'   Aborts if any supplied value is `NA` or not a live-animal item in
#'   [items_full].
#' @param include_unsourced Logical scalar. If `TRUE` (default), keeps
#'   unsourced live-animal rows with `NA` nutrient values; if `FALSE`, returns
#'   only rows with `coverage_status == "sourced"`.
#' @return A tibble with one row per selected WHEP live-animal item containing
#'   `item_cbs`, `item_cbs_code`, converted concentrations (`n_kg_per_kg`,
#'   `p_kg_per_kg`, `k_kg_per_kg`, `dm_kg_per_kg`, `protein_kg_per_kg`,
#'   `fat_kg_per_kg`), raw published audit columns (`raw_n_value`,
#'   `raw_p_value`, `raw_k_value`, `raw_mineral_unit`, `raw_protein_value`,
#'   `raw_fat_value`, `raw_proximate_unit`, `ref_live_weight_kg`), and
#'   provenance fields (`gut_contents_included`, `coverage_status`,
#'   `borrowed_from`, `source`, `source_table`, `source_row`, `source_url`,
#'   `notes`).
#' @export
#' @examples
#' get_live_animal_nutrients(include_unsourced = FALSE)
#' get_live_animal_nutrients(item_cbs = c("Cattle, dairy", "Pigs", "Buffaloes"))
get_live_animal_nutrients <- function(
  item_cbs = NULL,
  include_unsourced = TRUE
) {
  .validate_live_animal_args(item_cbs, include_unsourced)
  tbl <- .read_live_animal_coefs() |>
    .validate_live_animal_tbl()

  if (!is.null(item_cbs)) {
    unknown <- setdiff(item_cbs, tbl$item_cbs)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Unknown live-animal {.arg item_cbs}: {.val {unknown}}.",
          i = "Valid live-animal items come from {.code items_full} where
               {.code Cat_1 == \"Live animals\"}."
        ),
        class = "whep_error_invalid_live_animal"
      )
    }
    tbl <- tbl |>
      dplyr::filter(.data$item_cbs %in% .env$item_cbs)
  }

  if (!include_unsourced) {
    tbl <- tbl |>
      dplyr::filter(.data$coverage_status == "sourced")
  }

  tbl
}

#' Cross-check live-animal nitrogen retention by mass balance
#'
#' @description
#' Computes nitrogen retained in live-weight gain (`weight_gain_kg *
#' n_kg_per_kg`), the implied nitrogen retention fraction (`retained_n_kg /
#' n_intake_kg`), and compares it against the IPCC 2019 Tier 2 reference
#' retention fraction in [ipcc_tier2_n_retention] (IPCC 2019 Refinement, Vol 4,
#' Ch 10, Table 10.20) where a matching IPCC category exists.
#'
#' For growing and finishing animals (`Cattle, non-dairy`, `Pigs`,
#' `Chickens, broilers`, `Ducks`, `Turkeys`), live-weight gain accounts for all
#' retained nitrogen and directly cross-checks [ipcc_tier2_n_retention]. For
#' lactating or laying animals (`Cattle, dairy`, `Buffaloes`,
#' `Chickens, layers`), IPCC Table 10.20 reflects total product retention
#' (growth plus milk or eggs), so growth-only retention is strictly lower than
#' the IPCC total fraction.
#'
#' Unsourced species (`n_kg_per_kg` is `NA`) pass through cleanly with `NA`
#' retained nitrogen and `NA` retention fractions rather than crashing or
#' borrowing a coefficient from another species.
#'
#' @param weight_gain_kg Non-negative numeric vector of live-weight gain in kg.
#' @param n_intake_kg Non-negative numeric vector of dietary nitrogen intake in
#'   kg. Zero intake yields `NA_real_` for `implied_n_retention_frac`, while
#'   `exceeds_intake` still flags positive retained nitrogen against zero
#'   intake.
#' @param item_cbs Character vector of WHEP live-animal `item_cbs` names,
#'   recycled to a common length with `weight_gain_kg` and `n_intake_kg`.
#' @param nutrients Optional tibble overriding [get_live_animal_nutrients()].
#'   Must contain unique `item_cbs` keys and numeric `n_kg_per_kg`. When `NULL`
#'   (default), uses `get_live_animal_nutrients(include_unsourced = TRUE)`.
#' @return A tibble with one row per observation containing `item_cbs`,
#'   `item_cbs_code`, `weight_gain_kg`, `n_intake_kg`, `n_kg_per_kg`,
#'   `retained_n_kg`, `implied_n_retention_frac`, `ipcc_category`,
#'   `ipcc_n_retention_frac`, `retention_diff`, `retention_ratio`,
#'   `exceeds_intake`, `coverage_status`, and `gut_contents_included`.
#' @export
#' @examples
#' check_live_animal_n_retention(
#'   weight_gain_kg = c(100, 2.5, 100),
#'   n_intake_kg = c(8.5, 0.24, 35),
#'   item_cbs = c("Pigs", "Chickens, broilers", "Buffaloes")
#' )
check_live_animal_n_retention <- function(
  weight_gain_kg,
  n_intake_kg,
  item_cbs,
  nutrients = NULL
) {
  inputs <- .validate_n_retention_inputs(
    weight_gain_kg,
    n_intake_kg,
    item_cbs
  )
  nut_tbl <- .prepare_nutrient_override(nutrients)

  if (nrow(inputs) == 0L) {
    return(whep_carry_access(.empty_n_retention_check(), nutrients))
  }

  unknown <- setdiff(stats::na.omit(inputs$item_cbs), nut_tbl$item_cbs)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown {.arg item_cbs} not present in {.arg nutrients}:
         {.val {unknown}}.",
        i = "Pass valid WHEP live-animal names or include them in
             {.arg nutrients}."
      ),
      class = "whep_error_invalid_live_animal"
    )
  }

  ipcc_ref <- .live_animal_ipcc_map() |>
    dplyr::left_join(
      whep::ipcc_tier2_n_retention |>
        dplyr::rename(
          ipcc_category = "category",
          ipcc_n_retention_frac = "n_retention_frac"
        ),
      by = "ipcc_category",
      na_matches = "never"
    )

  out <- inputs |>
    dplyr::left_join(nut_tbl, by = "item_cbs", na_matches = "never") |>
    dplyr::left_join(ipcc_ref, by = "item_cbs", na_matches = "never") |>
    dplyr::mutate(
      retained_n_kg = .data$weight_gain_kg * .data$n_kg_per_kg,
      implied_n_retention_frac = dplyr::if_else(
        !is.na(.data$n_intake_kg) & .data$n_intake_kg > 0,
        .data$retained_n_kg / .data$n_intake_kg,
        NA_real_
      ),
      retention_diff = .data$implied_n_retention_frac -
        .data$ipcc_n_retention_frac,
      retention_ratio = dplyr::if_else(
        !is.na(.data$ipcc_n_retention_frac) &
          .data$ipcc_n_retention_frac > 0,
        .data$implied_n_retention_frac / .data$ipcc_n_retention_frac,
        NA_real_
      ),
      exceeds_intake = dplyr::if_else(
        !is.na(.data$retained_n_kg) & !is.na(.data$n_intake_kg),
        .data$retained_n_kg > .data$n_intake_kg,
        NA
      )
    ) |>
    dplyr::select(
      "item_cbs",
      "item_cbs_code",
      "weight_gain_kg",
      "n_intake_kg",
      "n_kg_per_kg",
      "retained_n_kg",
      "implied_n_retention_frac",
      "ipcc_category",
      "ipcc_n_retention_frac",
      "retention_diff",
      "retention_ratio",
      "exceeds_intake",
      "coverage_status",
      "gut_contents_included"
    )
  whep_carry_access(out, nutrients)
}

.validate_live_animal_args <- function(item_cbs, include_unsourced) {
  if (!rlang::is_bool(include_unsourced)) {
    cli::cli_abort(
      "{.arg include_unsourced} must be a single logical value.",
      class = "whep_error_invalid_argument"
    )
  }
  if (is.null(item_cbs)) {
    return(invisible(NULL))
  }
  if (
    !is.character(item_cbs) ||
      length(item_cbs) == 0L ||
      anyNA(item_cbs)
  ) {
    cli::cli_abort(
      "{.arg item_cbs} must be {.code NULL} or a non-empty character vector
       without {.code NA}.",
      class = "whep_error_invalid_live_animal"
    )
  }
  invisible(NULL)
}

.read_live_animal_coefs <- function() {
  path <- system.file(
    "extdata",
    "coefs",
    "live_animal_nutrients.csv",
    package = "whep",
    mustWork = TRUE
  )
  readr::read_csv(
    path,
    col_types = readr::cols(
      item_cbs = readr::col_character(),
      item_cbs_code = readr::col_integer(),
      n_kg_per_kg = readr::col_double(),
      p_kg_per_kg = readr::col_double(),
      k_kg_per_kg = readr::col_double(),
      dm_kg_per_kg = readr::col_double(),
      protein_kg_per_kg = readr::col_double(),
      fat_kg_per_kg = readr::col_double(),
      raw_n_value = readr::col_double(),
      raw_p_value = readr::col_double(),
      raw_k_value = readr::col_double(),
      raw_mineral_unit = readr::col_character(),
      raw_protein_value = readr::col_double(),
      raw_fat_value = readr::col_double(),
      raw_proximate_unit = readr::col_character(),
      ref_live_weight_kg = readr::col_double(),
      gut_contents_included = readr::col_logical(),
      coverage_status = readr::col_character(),
      borrowed_from = readr::col_character(),
      source = readr::col_character(),
      source_table = readr::col_character(),
      source_row = readr::col_character(),
      source_url = readr::col_character(),
      notes = readr::col_character()
    ),
    na = c("", "NA"),
    progress = FALSE
  )
}

.validate_live_animal_tbl <- function(tbl) {
  live_ref <- whep::items_full |>
    dplyr::filter(.data$Cat_1 == "Live animals") |>
    dplyr::transmute(
      item_cbs = as.character(.data$item_cbs),
      ref_code = as.integer(.data$item_cbs_code)
    )

  if (anyNA(tbl$item_cbs)) {
    cli::cli_abort(
      "Live-animal nutrient table contains missing {.field item_cbs} values.",
      class = "whep_error_live_animal_schema"
    )
  }

  dup_items <- unique(tbl$item_cbs[duplicated(tbl$item_cbs)])
  if (length(dup_items) > 0L) {
    cli::cli_abort(
      "Live-animal nutrient table contains duplicate {.field item_cbs}
       row{?s}: {.val {dup_items}}.",
      class = "whep_error_live_animal_schema"
    )
  }

  missing_items <- setdiff(live_ref$item_cbs, tbl$item_cbs)
  if (length(missing_items) > 0L) {
    cli::cli_abort(
      "Live-animal nutrient table is missing {.code items_full} rows:
       {.val {missing_items}}.",
      class = "whep_error_live_animal_schema"
    )
  }

  extra_items <- setdiff(tbl$item_cbs, live_ref$item_cbs)
  if (length(extra_items) > 0L) {
    cli::cli_abort(
      "Live-animal nutrient table contains unknown {.field item_cbs} row{?s}:
       {.val {extra_items}}.",
      class = "whep_error_live_animal_schema"
    )
  }

  joined <- tbl |>
    dplyr::inner_join(live_ref, by = "item_cbs", na_matches = "never")
  bad_codes <- joined |>
    dplyr::filter(
      is.na(.data$item_cbs_code) | .data$item_cbs_code != .data$ref_code
    )
  if (nrow(bad_codes) > 0L) {
    cli::cli_abort(
      "Mismatched {.field item_cbs_code} in live-animal nutrient table for
       {.val {bad_codes$item_cbs}}.",
      class = "whep_error_live_animal_schema"
    )
  }

  bad_status <- setdiff(unique(tbl$coverage_status), c("sourced", "unsourced"))
  if (length(bad_status) > 0L) {
    cli::cli_abort(
      "Invalid {.field coverage_status} values: {.val {bad_status}}.",
      class = "whep_error_live_animal_schema"
    )
  }

  tbl
}

.validate_n_retention_inputs <- function(
  weight_gain_kg,
  n_intake_kg,
  item_cbs
) {
  if (!is.numeric(weight_gain_kg)) {
    cli::cli_abort(
      "{.arg weight_gain_kg} must be numeric.",
      class = "whep_error_invalid_argument"
    )
  }
  if (!is.numeric(n_intake_kg)) {
    cli::cli_abort(
      "{.arg n_intake_kg} must be numeric.",
      class = "whep_error_invalid_argument"
    )
  }
  if (!is.character(item_cbs)) {
    cli::cli_abort(
      "{.arg item_cbs} must be a character vector.",
      class = "whep_error_invalid_argument"
    )
  }

  recycled <- tryCatch(
    vctrs::vec_recycle_common(
      weight_gain_kg = as.double(weight_gain_kg),
      n_intake_kg = as.double(n_intake_kg),
      item_cbs = item_cbs
    ),
    error = function(err) {
      cli::cli_abort(
        "{.arg weight_gain_kg}, {.arg n_intake_kg}, and {.arg item_cbs} must
         have compatible lengths.",
        parent = err,
        class = "whep_error_invalid_argument"
      )
    }
  )

  .check_nonneg_finite(recycled$weight_gain_kg, "weight_gain_kg")
  .check_nonneg_finite(recycled$n_intake_kg, "n_intake_kg")

  tibble::tibble(
    item_cbs = recycled$item_cbs,
    weight_gain_kg = recycled$weight_gain_kg,
    n_intake_kg = recycled$n_intake_kg
  )
}

.check_nonneg_finite <- function(x, arg_name) {
  non_na <- x[!is.na(x)]
  if (any(is.nan(x)) || any(!is.finite(non_na)) || any(non_na < 0)) {
    cli::cli_abort(
      "{.arg {arg_name}} must contain finite, non-negative values (or
       {.code NA}).",
      class = "whep_error_invalid_argument"
    )
  }
  invisible(NULL)
}

.prepare_nutrient_override <- function(nutrients) {
  if (is.null(nutrients)) {
    return(
      get_live_animal_nutrients(include_unsourced = TRUE) |>
        dplyr::select(
          "item_cbs",
          "item_cbs_code",
          "n_kg_per_kg",
          "coverage_status",
          "gut_contents_included"
        )
    )
  }
  if (!is.data.frame(nutrients)) {
    cli::cli_abort(
      "{.arg nutrients} must be {.code NULL} or a data frame.",
      class = "whep_error_invalid_argument"
    )
  }
  required <- c("item_cbs", "n_kg_per_kg")
  missing_cols <- required[!rlang::has_name(nutrients, required)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg nutrients} is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_error_missing_column"
    )
  }
  if (anyNA(nutrients$item_cbs)) {
    cli::cli_abort(
      "{.field item_cbs} in {.arg nutrients} must not contain {.code NA}.",
      class = "whep_error_invalid_argument"
    )
  }
  if (!is.numeric(nutrients$n_kg_per_kg)) {
    cli::cli_abort(
      "{.field n_kg_per_kg} in {.arg nutrients} must be numeric.",
      class = "whep_error_invalid_argument"
    )
  }
  n_vals <- as.double(nutrients$n_kg_per_kg)
  n_non_na <- n_vals[!is.na(n_vals)]
  if (
    any(is.nan(n_vals)) ||
      any(!is.finite(n_non_na)) ||
      any(n_non_na < 0 | n_non_na > 1)
  ) {
    cli::cli_abort(
      "{.field n_kg_per_kg} in {.arg nutrients} must contain finite values in
       [0, 1] (or {.code NA}).",
      class = "whep_error_invalid_argument"
    )
  }
  if (anyDuplicated(nutrients$item_cbs) > 0L) {
    cli::cli_abort(
      "{.arg nutrients} must contain at most one row per {.field item_cbs}.",
      class = "whep_error_invalid_argument"
    )
  }

  nut_src <- if (data.table::is.data.table(nutrients)) {
    data.table::copy(nutrients)
  } else {
    nutrients
  }
  nut_tbl <- tibble::new_tibble(
    .subset(nut_src, seq_along(nut_src)),
    nrow = nrow(nut_src)
  ) |>
    whep_carry_access(nutrients)

  proto <- tibble::tibble(
    item_cbs = character(),
    item_cbs_code = integer(),
    n_kg_per_kg = double(),
    coverage_status = character(),
    gut_contents_included = logical()
  )
  ensure_columns(nut_tbl, proto, extra = "drop") |>
    dplyr::mutate(
      item_cbs = as.character(.data$item_cbs),
      item_cbs_code = as.integer(.data$item_cbs_code),
      n_kg_per_kg = as.double(.data$n_kg_per_kg),
      coverage_status = as.character(.data$coverage_status),
      gut_contents_included = as.logical(.data$gut_contents_included)
    ) |>
    whep_carry_access(nutrients)
}

.live_animal_ipcc_map <- function() {
  tibble::tribble(
    ~item_cbs,            ~ipcc_category,
    "Cattle, dairy",      "Dairy Cattle",
    "Cattle, non-dairy",  "Other Cattle",
    "Buffaloes",          "Buffalo",
    "Sheep",              "Sheep",
    "Goats",              "Goats",
    "Pigs",               "Swine",
    "Hogs",               "Swine",
    "Chickens, layers",   "Poultry",
    "Chickens, broilers", "Poultry",
    "Ducks",              "Poultry",
    "Geese",              "Poultry",
    "Turkeys",            "Poultry",
    "Horses",             "Horses",
    "Camels",             "Camels",
    "Asses",              "Mules and Asses",
    "Mules",              "Mules and Asses"
  )
}

.empty_n_retention_check <- function() {
  tibble::tibble(
    item_cbs = character(),
    item_cbs_code = integer(),
    weight_gain_kg = double(),
    n_intake_kg = double(),
    n_kg_per_kg = double(),
    retained_n_kg = double(),
    implied_n_retention_frac = double(),
    ipcc_category = character(),
    ipcc_n_retention_frac = double(),
    retention_diff = double(),
    retention_ratio = double(),
    exceeds_intake = logical(),
    coverage_status = character(),
    gut_contents_included = logical()
  )
}

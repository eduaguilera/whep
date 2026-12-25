# Variable-aware comparator. Given a variable name and a ground-truth findings
# file, extract WHEP's value via the registry's extractor, join on the variable's
# grain keys, and judge the ratio (reusing judge_probes' unit canonicalization +
# tolerance). Works for the parameter (cycle_length, cropping_intensity) and
# external (occupation) archetypes; production/area keep using run_validation.
#
# GT findings JSON: an array of objects with gt_value, gt_unit and the keys the
# grain needs - crop (name) and/or area_iso3 and/or year.
#
# Usage:
#   Rscript validation/compare_variable.R <variable> <gt.json> [years_csv]

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".")
    library(dplyr)
  })
  source("validation/validate.R")
  source("validation/variables.R")
}

# --- per-variable WHEP extraction + grain plumbing ---------------------------

.prod_cache_path <- function() {
  y0 <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MIN", "1970")))
  y1 <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MAX", "2010")))
  if (is.na(y0) || is.na(y1) || y0 > y1) {
    cli::cli_abort("Invalid VAL_YEAR_MIN / VAL_YEAR_MAX window.")
  }
  sprintf(".whep_cache/primary_prod_%d_%d.rds", y0, y1)
}

.whep_for_variable <- function(variable, years) {
  if (variable == "cycle_length") {
    return(extract_cycle_length())
  }
  cache_path <- .prod_cache_path()
  if (!file.exists(cache_path)) {
    cli::cli_abort("No cached WHEP production at {.path {cache_path}}.")
  }
  prod <- readRDS(cache_path)
  if (variable == "cropping_intensity") {
    return(extract_cropping_intensity(prod, years))
  }
  if (variable == "occupation") {
    return(extract_occupation_intensity(prod, years))
  }
  if (variable == "land_per_tonne") {
    return(extract_land_per_tonne(prod, years))
  }
  cli::cli_abort(
    "Variable {.val {variable}} uses run_validation (production/area)."
  )
}

.grain_keys <- function(grain) {
  switch(
    grain,
    crop = "item_cbs_code",
    country_crop = c("area_code", "item_cbs_code"),
    country_crop_year = c("area_code", "item_cbs_code", "year"),
    cli::cli_abort("Unsupported grain {.val {grain}}.")
  )
}

.parse_years_csv <- function(raw) {
  if (is.null(raw) || length(raw) == 0L || is.na(raw) || !nzchar(trimws(raw))) {
    return(NULL)
  }
  parts <- trimws(strsplit(raw, ",")[[1L]])
  parts <- parts[nzchar(parts)]
  yrs <- suppressWarnings(as.integer(parts))
  if (length(yrs) == 0L || any(is.na(yrs))) {
    cli::cli_abort("Invalid year list: {.val {raw}}.")
  }
  yrs
}

.resolve_gt_keys <- function(gt, lookups) {
  # Prefer a provided item_cbs_code; otherwise derive it from the crop name.
  if (rlang::has_name(gt, "item_cbs_code")) {
    gt <- dplyr::mutate(
      gt,
      item_cbs_code = suppressWarnings(as.integer(.data$item_cbs_code))
    )
  } else if (rlang::has_name(gt, "crop")) {
    items <- lookups$items_prod |>
      dplyr::transmute(
        crop_lc = tolower(.data$item_prod),
        item_cbs_code = suppressWarnings(as.integer(.data$item_cbs_code))
      ) |>
      dplyr::filter(!is.na(.data$crop_lc), !is.na(.data$item_cbs_code)) |>
      dplyr::distinct(.data$crop_lc, .keep_all = TRUE)
    gt <- gt |>
      dplyr::mutate(crop_lc = tolower(.data$crop)) |>
      dplyr::left_join(items, by = "crop_lc", na_matches = "never")
  }
  if (rlang::has_name(gt, "area_code")) {
    gt <- dplyr::mutate(
      gt,
      area_code = suppressWarnings(as.integer(.data$area_code))
    )
  } else if (rlang::has_name(gt, "area_iso3")) {
    areas <- lookups$regions |>
      dplyr::transmute(
        area_iso3 = .data$iso3c,
        area_code = suppressWarnings(as.integer(.data$code))
      ) |>
      dplyr::filter(!is.na(.data$area_iso3), !is.na(.data$area_code)) |>
      dplyr::distinct(.data$area_iso3, .keep_all = TRUE)
    gt <- dplyr::left_join(gt, areas, by = "area_iso3", na_matches = "never")
  }
  if (rlang::has_name(gt, "year")) {
    gt <- dplyr::mutate(gt, year = suppressWarnings(as.integer(.data$year)))
  }
  gt
}

.judge_bound <- function(joined, spec) {
  base <- .unit_base_table()
  whep_base <- dplyr::rename(
    base,
    whep_unit = "unit",
    whep_dim = "dim",
    whep_factor = "factor"
  )
  gt_base <- dplyr::rename(
    base,
    gt_unit = "unit",
    gt_dim = "dim",
    gt_factor = "factor"
  )
  if (!rlang::has_name(joined, "gt_unit")) {
    joined <- dplyr::mutate(joined, gt_unit = spec$unit)
  }
  tol_mult <- 1 + spec$tolerance_pct / 100
  joined |>
    dplyr::mutate(
      whep_value = as.numeric(.data$whep_value),
      gt_value = as.numeric(.data$gt_value),
      whep_unit = as.character(spec$unit),
      gt_unit = as.character(.data$gt_unit)
    ) |>
    dplyr::left_join(whep_base, by = "whep_unit", na_matches = "never") |>
    dplyr::left_join(gt_base, by = "gt_unit", na_matches = "never") |>
    dplyr::mutate(
      whep_canonical = .data$whep_value * .data$whep_factor,
      gt_canonical = .data$gt_value * .data$gt_factor,
      both_zero = is.finite(.data$whep_canonical) &
        is.finite(.data$gt_canonical) &
        .data$whep_canonical == 0 &
        .data$gt_canonical == 0,
      ratio = dplyr::case_when(
        is.na(.data$whep_canonical) | is.na(.data$gt_canonical) ~ NA_real_,
        !is.finite(.data$whep_canonical) | !is.finite(.data$gt_canonical) ~
          NA_real_,
        .data$both_zero ~ 1,
        .data$gt_canonical == 0 ~
          dplyr::if_else(.data$whep_canonical > 0, Inf, -Inf),
        TRUE ~ .data$whep_canonical / .data$gt_canonical
      ),
      deviation_pct = dplyr::case_when(
        is.na(.data$ratio) ~ NA_real_,
        .data$both_zero ~ 0,
        !is.finite(.data$ratio) ~ Inf,
        TRUE ~ (.data$ratio - 1) * 100
      ),
      verdict = dplyr::case_when(
        is.na(.data$gt_value) ~ "uncovered",
        is.na(.data$whep_value) ~ "missing_whep",
        is.na(.data$whep_dim) | is.na(.data$gt_dim) ~ "unknown_unit",
        .data$whep_dim != .data$gt_dim ~ "unit_mismatch",
        !is.finite(.data$gt_canonical) ~ "non_finite",
        !is.finite(.data$whep_canonical) ~
          dplyr::if_else(
            .data$whep_canonical > 0,
            "exceeds_potential",
            "non_finite"
          ),
        .data$both_zero ~ "within_potential",
        .data$gt_canonical <= 0 ~
          dplyr::if_else(
            .data$whep_canonical <= .data$gt_canonical,
            "within_potential",
            "exceeds_potential"
          ),
        .data$whep_canonical <= .data$gt_canonical * tol_mult ~
          "within_potential",
        TRUE ~ "exceeds_potential"
      )
    ) |>
    dplyr::select(-"both_zero")
}

compare_variable_checks <- function(
  variable,
  whep,
  gt,
  lookups = whep_validation_lookups(),
  mode = c("ratio", "bound")
) {
  mode <- rlang::arg_match(mode)
  reg <- whep_variable_registry()
  spec <- reg[reg$name == variable, , drop = FALSE]
  if (nrow(spec) != 1L) {
    cli::cli_abort("Unknown variable {.val {variable}}.")
  }
  gt_res <- .resolve_gt_keys(gt, lookups)
  keys <- intersect(
    .grain_keys(spec$grain),
    intersect(names(gt_res), names(whep))
  )
  if (length(keys) == 0L) {
    cli::cli_abort("Ground truth shares no grain key with the WHEP extractor.")
  }
  joined <- dplyr::inner_join(whep, gt_res, by = keys, na_matches = "never")
  checks <- if (identical(mode, "bound")) {
    .judge_bound(joined, spec)
  } else {
    if (!rlang::has_name(joined, "gt_unit")) {
      joined <- dplyr::mutate(joined, gt_unit = NA_character_)
    }
    joined |>
      dplyr::mutate(
        whep_unit = spec$unit,
        tolerance_pct = spec$tolerance_pct,
        resolve_status = "ok"
      ) |>
      judge_probes()
  }
  if (!rlang::has_name(checks, "source")) {
    checks <- dplyr::mutate(checks, source = NA_character_)
  }
  checks |>
    dplyr::transmute(
      variable = variable,
      dplyr::across(dplyr::any_of(c(
        "area_iso3",
        "area_code",
        "crop",
        "item_cbs_code",
        "year"
      ))),
      .data$verdict,
      .data$whep_value,
      .data$gt_value,
      .data$gt_unit,
      ratio = round(.data$ratio, 3),
      deviation_pct = round(.data$deviation_pct, 1),
      source = as.character(.data$source)
    )
}

# --- main --------------------------------------------------------------------

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) < 2L) {
    cli::cli_abort(
      "Usage: Rscript validation/compare_variable.R <variable> <gt.json> \\
       [years] [mode]"
    )
  }
  variable <- args[[1L]]
  gt_path <- args[[2L]]
  if (!file.exists(gt_path)) {
    cli::cli_abort("Ground-truth file not found: {.path {gt_path}}.")
  }
  years <- if (length(args) >= 3L) .parse_years_csv(args[[3L]]) else NULL
  # "ratio" (default): symmetric tolerance. "bound": one-sided - the GT is a
  # ceiling (e.g. GAEZ potential); pass if WHEP value stays at/below it.
  mode <- if (length(args) >= 4L) args[[4L]] else "ratio"
  mode <- rlang::arg_match(mode, c("ratio", "bound"))

  lookups <- whep_validation_lookups()
  whep <- .whep_for_variable(variable, years)
  gt <- jsonlite::fromJSON(gt_path) |> tibble::as_tibble()
  out <- compare_variable_checks(variable, whep, gt, lookups, mode = mode)
  print(out, n = Inf, width = Inf)
  invisible(out)
}

if (sys.nframe() == 0L) {
  main()
}

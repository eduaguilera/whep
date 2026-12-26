# Point-level validation harness for WHEP outputs.
#
# Idea: instead of scoring WHEP against one aggregate reference (e.g. FABIO),
# sample concrete factual points - "USA wheat production 2000", "China rice
# production 1970" - and check each against a value fetched from a source the
# field already trusts (USDA NASS, EUROSTAT, FAOSTAT, national statistics).
#
# A *probe* is one such point: {layer, area_iso3, item_name, year, element,
# unit}. WHEP values are EXTRACTED from a WHEP output tibble the caller passes
# in; this harness never triggers the remote pipeline itself, so the
# deterministic core runs offline and is fully testable.
#
# Ground truth lives in a pinned corpus (ground_truth.csv): each row is a value
# fetched once from a trusted source, with citation, definition and tolerance.
# Research (web subagents) populates it; checks are then deterministic and free
# - "research once, pin forever". judge_probes() canonicalises units and
# assigns a verdict per probe.
#
# Sourced by run_validation.R. Depends on whep datasets polity_area_crosswalk,
# items_prod_full, items_cbs for code lookups.

# --- Helpers -----------------------------------------------------------------

# Coerce to integer without the noisy "NAs introduced by coercion" warning;
# non-numeric codes (some lookup rows) become NA, which is the intended
# "did not resolve" signal.
.as_int <- function(x) {
  suppressWarnings(as.integer(x))
}

# Write an RDS file atomically via a sibling temp file so an interrupted build
# never leaves a truncated cache on disk.
.write_rds_atomic <- function(obj, path) {
  dir_path <- dirname(path)
  dir.create(dir_path, showWarnings = FALSE, recursive = TRUE)
  tmp <- tempfile(
    pattern = paste0(".", basename(path), ".tmp."),
    tmpdir = dir_path
  )
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  saveRDS(obj, tmp)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Failed to move {.path {tmp}} to {.path {path}}.")
  }
  invisible(path)
}

.write_csv_atomic <- function(df, path) {
  dir_path <- dirname(path)
  dir.create(dir_path, showWarnings = FALSE, recursive = TRUE)
  tmp <- tempfile(
    pattern = paste0(".", basename(path), ".tmp."),
    tmpdir = dir_path
  )
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  readr::write_csv(df, tmp)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Failed to move {.path {tmp}} to {.path {path}}.")
  }
  invisible(path)
}

# Map polity_code -> FAOSTAT reporting area_code for export-boundary validation
# joins when an upstream WHEP output follows Policy 11 (polity_code only).
.polity_to_area_map <- function() {
  whep::polity_area_crosswalk |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_code)) |>
    dplyr::distinct(
      .data$polity_code,
      .data$area_code,
      .data$polity_area_code
    ) |>
    dplyr::mutate(n_areas = dplyr::n(), .by = "polity_code") |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$n_areas == 1L,
        as.integer(.data$area_code),
        as.integer(.data$polity_area_code)
      )
    ) |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::distinct(.data$polity_code, .keep_all = TRUE) |>
    dplyr::select("polity_code", "area_code")
}

.attach_area_from_polity <- function(df) {
  if (rlang::has_name(df, "area_code")) {
    return(df)
  }
  if (!rlang::has_name(df, "polity_code")) {
    cli::cli_abort(
      "Input table must contain {.field area_code} or {.field polity_code}."
    )
  }
  dplyr::left_join(
    df,
    .polity_to_area_map(),
    by = "polity_code",
    na_matches = "never"
  )
}

# Disambiguate duplicate probe_ids while leaving unique ids untouched.
.make_unique_probe_ids <- function(ids) {
  if (!anyDuplicated(ids)) {
    return(ids)
  }
  seen <- stats::ave(seq_along(ids), ids, FUN = seq_along)
  ifelse(seen == 1L, ids, paste0(ids, "-", seen))
}

# Return the cached object if present, else run build_fn() and persist it.
# The cache key is the file path; callers encode the relevant parameters (e.g.
# years) in the name. The cache is NOT keyed on a code or input-pin hash, so
# delete the file or pass refresh = TRUE when the WHEP code or its input pins
# change, otherwise a stale build is reused.
harness_build_or_cache <- function(cache_path, build_fn, refresh = FALSE) {
  if (!refresh && file.exists(cache_path)) {
    cli::cli_alert_info("Using cached {.path {cache_path}}.")
    return(readRDS(cache_path))
  }
  result <- build_fn()
  .write_rds_atomic(result, cache_path)
  cli::cli_alert_success("Built and cached {.path {cache_path}}.")
  result
}

# --- Lookups -----------------------------------------------------------------

whep_validation_lookups <- function() {
  regions <- whep::polity_area_crosswalk |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::summarise(
      iso3c = dplyr::first(.data$area_iso3c),
      polity_area_code = as.integer(dplyr::first(.data$polity_area_code)),
      polity_name = dplyr::first(.data$area_name),
      year_start = if (all(is.na(.data$map_year_start))) {
        NA_integer_
      } else {
        as.integer(min(.data$map_year_start, na.rm = TRUE))
      },
      year_end = if (all(is.na(.data$map_year_end))) {
        NA_integer_
      } else {
        as.integer(max(.data$map_year_end, na.rm = TRUE))
      },
      .by = "area_code"
    ) |>
    dplyr::transmute(
      iso3c = .data$iso3c,
      code = as.integer(.data$area_code),
      polity_area_code = .data$polity_area_code,
      polity_name = .data$polity_name,
      year_start = .data$year_start,
      year_end = .data$year_end
    )
  list(
    regions = regions,
    items_prod = whep::items_prod_full,
    items_cbs = whep::items_cbs
  )
}

# Resolve ISO3 -> (area_code, polity_area_code), honoring [year_start, year_end]
# when one ISO3 spans multiple FAOSTAT area codes (e.g. ETH 62/238, SDN 206/276).
.resolve_area_by_year <- function(probes, area_lookup) {
  has_bounds <- all(c("year_start", "year_end") %in% names(area_lookup)) &&
    rlang::has_name(probes, "year")
  if (!has_bounds || nrow(probes) == 0L) {
    dedup <- dplyr::distinct(area_lookup, .data$area_iso3, .keep_all = TRUE)
    return(dplyr::left_join(
      probes,
      dplyr::select(dedup, "area_iso3", "area_code", "polity_area_code"),
      by = "area_iso3",
      na_matches = "never"
    ))
  }
  yrs <- .as_int(probes$year)
  iso <- probes$area_iso3
  n <- nrow(probes)
  out_code <- rep(NA_integer_, n)
  out_pol <- rep(NA_integer_, n)
  for (i in seq_len(n)) {
    if (is.na(iso[[i]])) {
      next
    }
    cand <- area_lookup[area_lookup$area_iso3 == iso[[i]], , drop = FALSE]
    if (nrow(cand) == 0L) {
      next
    }
    if (nrow(cand) == 1L) {
      pick <- 1L
    } else {
      y <- yrs[[i]]
      in_span <- !is.na(y) &
        !is.na(cand$year_start) &
        !is.na(cand$year_end) &
        y >= cand$year_start &
        y <= cand$year_end
      if (any(in_span)) {
        pick <- which(in_span)[[1L]]
      } else if (!is.na(y) && any(!is.na(cand$year_start))) {
        ord <- order(cand$year_start, cand$year_end)
        cand <- cand[ord, , drop = FALSE]
        pick <- if (y < cand$year_start[[1L]]) 1L else nrow(cand)
      } else {
        pick <- nrow(cand)
      }
    }
    out_code[[i]] <- cand$area_code[[pick]]
    out_pol[[i]] <- cand$polity_area_code[[pick]]
  }
  dplyr::mutate(
    probes,
    area_code = out_code,
    polity_area_code = out_pol
  )
}

# Resolve human probe keys (ISO3 country, item name) to WHEP integer codes.
resolve_probes <- function(probes, lookups = whep_validation_lookups()) {
  area_lookup <- lookups$regions |>
    dplyr::mutate(
      area_iso3 = .data$iso3c,
      area_code = .as_int(.data$code),
      polity_area_code = .as_int(.data$polity_area_code)
    ) |>
    dplyr::filter(!is.na(.data$area_iso3), !is.na(.data$area_code)) |>
    dplyr::select(dplyr::any_of(c(
      "area_iso3",
      "area_code",
      "polity_area_code",
      "year_start",
      "year_end"
    )))

  item_lookup <- lookups$items_prod |>
    dplyr::transmute(
      item_name = .data$item_prod,
      item_prod_code = .as_int(.data$item_prod_code),
      item_cbs_code = .as_int(.data$item_cbs_code)
    ) |>
    dplyr::filter(!is.na(.data$item_name), !is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_name, .keep_all = TRUE)

  probes |>
    .resolve_area_by_year(area_lookup) |>
    dplyr::left_join(item_lookup, by = "item_name", na_matches = "never") |>
    dplyr::mutate(
      resolve_status = dplyr::case_when(
        is.na(.data$area_code) ~ "unknown_area",
        is.na(.data$item_prod_code) ~ "unknown_item",
        TRUE ~ "ok"
      )
    )
}

# --- WHEP value extraction ---------------------------------------------------

# whep_data is a named list of WHEP output tibbles keyed by layer: a
# "production" tibble from get_primary_production() and, when CBS probes are
# researched, a "cbs" tibble from build_commodity_balances().
extract_whep_values <- function(probes, whep_data) {
  if (nrow(probes) == 0L) {
    return(dplyr::mutate(
      probes,
      whep_value = numeric(0),
      whep_unit = as.character(.data$unit)
    ))
  }
  layers <- unique(probes$layer)
  purrr::map_dfr(layers, function(layer) {
    if (is.na(layer)) {
      rows <- dplyr::filter(probes, is.na(.data$layer))
      return(.extract_unsupported(rows, whep_data))
    }
    rows <- dplyr::filter(probes, !is.na(.data$layer), .data$layer == !!layer)
    extractor <- switch(
      layer,
      production = .extract_production,
      cbs = .extract_cbs,
      .extract_unsupported
    )
    extractor(rows, whep_data)
  })
}

# Production layer: harvested area is just unit == "ha" here.
.extract_production <- function(rows, whep_data) {
  rows <- dplyr::mutate(
    rows,
    area_code = .as_int(.data$area_code),
    item_prod_code = .as_int(.data$item_prod_code),
    year = .as_int(.data$year)
  )
  prod <- whep_data[["production"]]
  if (is.null(prod)) {
    return(dplyr::mutate(
      rows,
      whep_value = NA_real_,
      whep_unit = as.character(rows$unit)
    ))
  }
  prod |>
    .attach_area_from_polity() |>
    dplyr::transmute(
      area_code = .as_int(.data$area_code),
      item_prod_code = .as_int(.data$item_prod_code),
      year = .as_int(.data$year),
      unit = as.character(.data$unit),
      whep_value = as.numeric(.data$value)
    ) |>
    dplyr::filter(
      !is.na(.data$area_code),
      !is.na(.data$item_prod_code),
      !is.na(.data$year),
      !is.na(.data$unit)
    ) |>
    dplyr::right_join(
      rows,
      by = c("area_code", "item_prod_code", "year", "unit"),
      na_matches = "never"
    ) |>
    dplyr::mutate(whep_unit = as.character(.data$unit))
}

# Commodity-balance layer: keyed by element (production, food, feed, ...).
.extract_cbs <- function(rows, whep_data) {
  rows <- dplyr::mutate(
    rows,
    area_code = .as_int(.data$area_code),
    item_cbs_code = .as_int(.data$item_cbs_code),
    year = .as_int(.data$year)
  )
  cbs <- whep_data[["cbs"]]
  if (is.null(cbs)) {
    return(dplyr::mutate(rows, whep_value = NA_real_, whep_unit = "tonnes"))
  }
  cbs |>
    .attach_area_from_polity() |>
    dplyr::transmute(
      area_code = .as_int(.data$area_code),
      item_cbs_code = .as_int(.data$item_cbs_code),
      year = .as_int(.data$year),
      element = as.character(.data$element),
      whep_value = as.numeric(.data$value)
    ) |>
    dplyr::filter(
      !is.na(.data$area_code),
      !is.na(.data$item_cbs_code),
      !is.na(.data$year),
      !is.na(.data$element)
    ) |>
    dplyr::right_join(
      rows,
      by = c("area_code", "item_cbs_code", "year", "element"),
      na_matches = "never"
    ) |>
    dplyr::mutate(whep_unit = "tonnes")
}

# Footprint and any future layer: not wired as a probe target yet.
.extract_unsupported <- function(rows, whep_data) {
  dplyr::mutate(
    rows,
    whep_value = NA_real_,
    whep_unit = as.character(rows$unit)
  )
}

# --- Judging -----------------------------------------------------------------

# checks must have: whep_value, whep_unit, gt_value, gt_unit, tolerance_pct.
judge_probes <- function(checks, default_tolerance_pct = 10) {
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
  if (!rlang::has_name(checks, "resolve_status")) {
    checks <- dplyr::mutate(checks, resolve_status = "ok")
  }
  checks |>
    dplyr::mutate(
      whep_value = as.numeric(.data$whep_value),
      gt_value = as.numeric(.data$gt_value),
      whep_unit = as.character(.data$whep_unit),
      gt_unit = as.character(.data$gt_unit),
      tolerance_pct = dplyr::coalesce(
        as.numeric(.data$tolerance_pct),
        as.numeric(default_tolerance_pct)
      )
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
        !is.finite(.data$gt_canonical) ~ NA_real_,
        .data$both_zero ~ 1,
        !is.finite(.data$whep_canonical) ~
          dplyr::if_else(.data$whep_canonical > 0, Inf, -Inf),
        .data$gt_canonical == 0 ~
          dplyr::if_else(.data$whep_canonical > 0, Inf, -Inf),
        TRUE ~ .data$whep_canonical / .data$gt_canonical
      ),
      deviation_pct = dplyr::case_when(
        is.na(.data$ratio) ~ NA_real_,
        .data$both_zero ~ 0,
        !is.finite(.data$ratio) ~ Inf,
        TRUE ~ abs(.data$ratio - 1) * 100
      ),
      verdict = dplyr::case_when(
        !is.na(.data$resolve_status) & .data$resolve_status != "ok" ~
          .data$resolve_status,
        is.na(.data$gt_value) ~ "uncovered",
        is.na(.data$whep_value) ~ "missing_whep",
        is.na(.data$whep_dim) | is.na(.data$gt_dim) ~ "unknown_unit",
        .data$whep_dim != .data$gt_dim ~ "unit_mismatch",
        !is.finite(.data$gt_canonical) ~ "non_finite",
        !is.finite(.data$whep_canonical) ~
          dplyr::if_else(.data$whep_canonical > 0, "flag_high", "flag_low"),
        !is.na(.data$tolerance_pct) &
          .data$deviation_pct <= .data$tolerance_pct ~ "pass",
        .data$whep_canonical > .data$gt_canonical ~ "flag_high",
        TRUE ~ "flag_low"
      )
    ) |>
    dplyr::select(-"both_zero")
}

# Canonicalise reported units to one base per physical dimension so a WHEP
# value in "tonnes" can be compared to ground truth reported in "Mt", etc.
.unit_base_table <- function() {
  tibble::tribble(
    ~unit, ~dim, ~factor,
    "t", "mass_t", 1,
    "tonne", "mass_t", 1,
    "tonnes", "mass_t", 1,
    "kg", "mass_t", 1e-3,
    "kt", "mass_t", 1e3,
    "1000 tonnes", "mass_t", 1e3,
    "thousand tonnes", "mass_t", 1e3,
    "Mt", "mass_t", 1e6,
    "ha", "area_ha", 1,
    "kha", "area_ha", 1e3,
    "1000 ha", "area_ha", 1e3,
    "Mha", "area_ha", 1e6,
    "km2", "area_ha", 100,
    "heads", "count", 1,
    "head", "count", 1,
    "An", "count", 1,
    "1000 head", "count", 1e3,
    # coefficient / intensity units (parameter & occupation variables)
    "months", "months", 1,
    "ratio", "ratio", 1,
    "ha_yr_per_t", "occ_intensity", 1,
    "m2_yr_per_kg", "occ_intensity", 0.1
  )
}

# --- Orchestration -----------------------------------------------------------

run_validation <- function(
  probes,
  whep_data,
  corpus,
  lookups = whep_validation_lookups()
) {
  corpus_join <- corpus |>
    dplyr::select(
      "probe_id",
      "gt_value",
      "gt_unit",
      "tolerance_pct",
      "source",
      "url",
      "definition",
      "confidence"
    )

  probes |>
    resolve_probes(lookups) |>
    extract_whep_values(whep_data) |>
    dplyr::left_join(corpus_join, by = "probe_id", na_matches = "never") |>
    judge_probes() |>
    dplyr::select(
      "probe_id",
      "pool",
      "layer",
      "area_iso3",
      "item_name",
      "year",
      "element",
      "verdict",
      "whep_value",
      "whep_unit",
      "gt_value",
      "gt_unit",
      "ratio",
      "deviation_pct",
      "tolerance_pct",
      "source",
      "url",
      "definition",
      "confidence"
    )
}

# --- Ground-truth corpus I/O -------------------------------------------------

ground_truth_columns <- function() {
  c(
    "probe_id",
    "gt_value",
    "gt_unit",
    "source",
    "url",
    "definition",
    "tolerance_pct",
    "confidence",
    "retrieved_on",
    "researcher",
    "notes"
  )
}

read_ground_truth <- function(path) {
  if (!file.exists(path)) {
    return(.empty_ground_truth())
  }
  path |>
    readr::read_csv(
      show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character())
    ) |>
    dplyr::mutate(
      gt_value = suppressWarnings(as.numeric(.data$gt_value)),
      tolerance_pct = suppressWarnings(as.numeric(.data$tolerance_pct))
    )
}

# Append researched rows, keeping the most recent entry per probe_id.
append_ground_truth <- function(path, new_rows) {
  existing <- read_ground_truth(path)
  num_cols <- c("gt_value", "tolerance_pct")
  char_cols <- setdiff(names(new_rows), num_cols)
  new_norm <- new_rows |>
    dplyr::mutate(
      dplyr::across(dplyr::any_of(char_cols), as.character),
      dplyr::across(
        dplyr::any_of(num_cols),
        ~ suppressWarnings(as.numeric(.x))
      )
    )
  combined <- dplyr::bind_rows(existing, new_norm)
  keep <- !duplicated(combined$probe_id, fromLast = TRUE)
  .write_csv_atomic(combined[keep, , drop = FALSE], path)
}

.empty_ground_truth <- function() {
  cols <- ground_truth_columns()
  empty <- rlang::rep_named(cols, list(character(0)))
  out <- tibble::as_tibble(empty)
  out |>
    dplyr::mutate(
      gt_value = numeric(0),
      tolerance_pct = numeric(0)
    )
}

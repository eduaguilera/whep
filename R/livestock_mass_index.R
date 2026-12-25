#' Build a time-varying animal-mass index from carcass-weight series
#'
#' @description
#' Derives a dimensionless `(polity_code, species, year)` live-weight index from
#' slaughtered-animal carcass-weight series (such as FAOSTAT QCL
#' Yield/Carcass Weight or meat production divided by slaughtered heads)
#' anchored to a reference window `ref_years`. Under a constant species
#' dressing percentage, the carcass-weight ratio `CW_t / CW_ref` equals the
#' live-weight ratio `LW_t / LW_ref` and is invariant to any multiplicative
#' rescaling of carcass weights.
#'
#' @details
#' For each `(polity_code, species)` series:
#'
#' 1. Raw `carcass_weight_kg` is read directly or derived as
#'    `meat_production_t * 1000 / slaughtered_heads`. Non-positive or
#'    non-finite inputs trigger a warning (`whep_warn_invalid_slaughter`) and
#'    become `NA_real_` so invalid slaughter counts never generate `Inf`,
#'    `NaN`, or negative weights. Observed `carcass_weight_kg` values are
#'    returned unmodified.
#' 2. Optional centered rolling median smoothing (`smooth_window`) runs within
#'    each contiguous run of valid calendar years (`diff(year) == 1L` and
#'    finite positive weight). Smoothing suppresses single-year reporting
#'    spikes without leaking across missing years or pre-1961 gaps and without
#'    imputing `NA` rows.
#' 3. Each series with at least `min_obs` valid observations in `ref_years`
#'    anchors on its own reference-window mean smoothed carcass weight
#'    (`anchor_scope = "polity"`), so unclamped series satisfy
#'    `mean(mass_index[year %in% ref_years]) == 1.0` to floating-point
#'    precision. Series with fewer than `min_obs` reference observations stay
#'    unanchored (`anchor_scope = "missing_ref"`, `mass_index = NA_real_`,
#'    `method_animal_mass = "constant_tam"`) unless
#'    `anchor_fallback = "region_median"` explicitly requests the regional
#'    median reference carcass weight across anchored polities of the same
#'    species (`anchor_scope = "region_median"`).
#' 4. Ratios outside `bounds` are clamped to `[bounds[1], bounds[2]]` and
#'    flagged with `mass_index_clamped = TRUE`.
#'
#' Carcass weights describe slaughtered animals rather than the standing herd,
#' and shifts in age at slaughter confound carcass weight with mature body
#' mass. Dairy and breeding cohorts require separate treatment rather than
#' silently inheriting beef or market-swine carcass indices (whep#1938).
#' Time-varying dressing percentages are tracked separately (whep#1937).
#'
#' @param slaughter_data A data frame with `year`, a territorial key
#'   (`polity_code`, `reporting_polity_code`, or `area_code` resolved
#'   year-aware onto `polity_code`), a species key (`species`,
#'   `item_cbs_code`, or FAOSTAT meat `item_prod_code`), and either
#'   `carcass_weight_kg` or both `meat_production_t` and `slaughtered_heads`.
#'   An optional `region` column overrides region lookup when
#'   `anchor_fallback = "region_median"`.
#' @param ref_years Integer or numeric vector of calendar years defining the
#'   reference window where `mean(mass_index) == 1.0`. Default `2015:2019`.
#' @param min_obs Positive integer giving the minimum valid observations inside
#'   `ref_years` required to form a polity-level anchor. Default `3L`.
#' @param bounds Length-2 numeric vector `c(lower, upper)` clamping extreme
#'   index values, with `0 < lower <= 1 <= upper`. Default `c(0.3, 2.0)`.
#' @param smooth_window Single odd positive integer width for centered rolling
#'   median smoothing within contiguous calendar-year runs, or `NULL` / `1L`
#'   for no smoothing. Default `3L`.
#' @param anchor_fallback Strategy for `(polity_code, species)` series with
#'   fewer than `min_obs` observations in `ref_years`: `"none"` (default;
#'   leave unanchored with `anchor_scope = "missing_ref"`) or
#'   `"region_median"` (use the median `ref_carcass_weight_kg` across anchored
#'   polities in the same region and species).
#'
#' @return An ungrouped tibble sorted by `polity_code`, `species`, and `year`
#'   with columns `polity_code`, `species`, `year`, `carcass_weight_kg`,
#'   `ref_carcass_weight_kg`, `mass_index`, `mass_index_clamped`,
#'   `anchor_scope`, and `method_animal_mass` (`"carcass_index"` where an
#'   index was derived, `"constant_tam"` otherwise).
#'
#' @export
#'
#' @examples
#' slaughter <- tibble::tribble(
#'   ~polity_code,     ~species, ~year, ~carcass_weight_kg,
#'   "ESP-1800-2025",  "Cattle", 1961L, 180,
#'   "ESP-1800-2025",  "Cattle", 1962L, 185,
#'   "ESP-1800-2025",  "Cattle", 2015L, 260,
#'   "ESP-1800-2025",  "Cattle", 2016L, 265,
#'   "ESP-1800-2025",  "Cattle", 2017L, 270,
#'   "ESP-1800-2025",  "Cattle", 2018L, 275,
#'   "ESP-1800-2025",  "Cattle", 2019L, 280
#' )
#' build_animal_mass_index(slaughter)
build_animal_mass_index <- function(
  slaughter_data,
  ref_years = 2015:2019,
  min_obs = 3L,
  bounds = c(0.3, 2.0),
  smooth_window = 3L,
  anchor_fallback = c("none", "region_median")
) {
  anchor_fallback <- rlang::arg_match(anchor_fallback)
  args <- .validate_mass_index_args(ref_years, min_obs, bounds, smooth_window)
  tbl <- .validate_slaughter_input(slaughter_data)

  if (nrow(tbl) == 0L) {
    return(.empty_mass_index())
  }

  species_vec <- .resolve_slaughter_species(tbl)
  cw_vec <- .compute_carcass_weight(tbl)
  work <- .ensure_polity_key(tbl)
  work$year <- as.integer(work$year)
  work$species <- species_vec
  work$carcass_weight_kg <- cw_vec

  .check_unique_mass_keys(
    work,
    c("polity_code", "species", "year"),
    "slaughter_data"
  )

  work |>
    dplyr::arrange(.data$polity_code, .data$species, .data$year) |>
    .smooth_mass_series(args$smooth_window) |>
    .compute_mass_anchors(args$ref_years, args$min_obs, anchor_fallback) |>
    .finalize_mass_index(args$bounds)
}

#' Scale constant animal mass by a time-varying live-weight index
#'
#' @description
#' Applies an optional `(polity_code, species, year)` index from
#' [build_animal_mass_index()] onto a constant animal-mass table such as
#' `ipcc_n_excretion_tier1` (`tam_kg`, IPCC 2019 Refinement Vol. 4 Ch. 10
#' Table 10A.5 and Equation 10.30) or `gleam_animal_weights` (`weight_kg` or
#' `live_weight_kg`). The default `method = "constant"` leaves every mass
#' value bit-for-bit unchanged and stamps `method_animal_mass = "constant"`.
#'
#' @details
#' Under `method = "carcass_index"`, `base_mass` joins strictly on exact
#' species or category names so dairy and breeding categories never silently
#' inherit a general slaughter-animal index (whep#1938). When `base_mass`
#' carries `tam_kg` alongside `nex_kg_n_head_yr` (the IPCC 2019 Tier 1
#' excretion schema), `nex_kg_n_head_yr` scales by the same applied factor so
#' Equation 10.30 (`Nex = Nrate * TAM / 1000 * 365`) remains exact.
#'
#' Years before a series's earliest valid index observation (`year < t_min`,
#' such as pre-1961 rows) follow `pre_index_policy` explicitly:
#'
#' - `"constant_flagged"`: keeps the constant base mass with
#'   `method_animal_mass = "constant_pre_index"`.
#' - `"carry_first"`: carries the earliest observed `mass_index` backward with
#'   `method_animal_mass = "carried_earliest_index"`.
#' - `"na"`: leaves the scaled mass as `NA_real_` with
#'   `method_animal_mass = "missing_index"`.
#'
#' Unobserved non-pre-index rows (species or polities with no index, interior
#' missing years, or years past the end of `mass_index`) never carry values
#' forward: `"constant_flagged"` keeps constant mass stamped
#' `"constant_no_index"`, while `"carry_first"` and `"na"` return `NA_real_`
#' stamped `"missing_index"`.
#'
#' @param base_mass A data frame holding one mass column (`tam_kg`,
#'   `live_weight_kg`, or `weight_kg`), a species column (`species` or
#'   `category`), and either a territorial key (`polity_code`,
#'   `reporting_polity_code`, or `area_code` with `year`) or a `region` column
#'   (matching IPCC or GLEAM regions, as in [ipcc_n_excretion_tier1] and
#'   [gleam_animal_weights]).
#' @param mass_index Optional tibble from [build_animal_mass_index()] with
#'   columns `polity_code`, `species`, `year`, and `mass_index`. Ignored when
#'   `method = "constant"`; required when `method = "carcass_index"`.
#' @param method Method selecting animal mass over time: `"constant"` (default,
#'   unchanged base mass) or `"carcass_index"` (scale by `mass_index`).
#' @param pre_index_policy Explicit rule for years preceding a series's
#'   earliest observed `mass_index` under `method = "carcass_index"`:
#'   `"constant_flagged"` (default), `"carry_first"`, or `"na"`.
#'
#' @return An ungrouped tibble with the mass column scaled according to
#'   `method` and `pre_index_policy`, plus `mass_index` (the applied scaling
#'   factor) and `method_animal_mass` provenance. Region-only `base_mass`
#'   inputs expand onto the matching `polity_code` and `year` rows of
#'   `mass_index` under `method = "carcass_index"`.
#'
#' @export
#'
#' @examples
#' slaughter <- tibble::tribble(
#'   ~polity_code,    ~species, ~year, ~carcass_weight_kg,
#'   "ESP-1800-2025", "Cattle", 1961L, 180,
#'   "ESP-1800-2025", "Cattle", 2015L, 260,
#'   "ESP-1800-2025", "Cattle", 2016L, 270,
#'   "ESP-1800-2025", "Cattle", 2017L, 280
#' )
#' idx <- build_animal_mass_index(slaughter, ref_years = 2015:2017)
#' panel <- tibble::tribble(
#'   ~polity_code,    ~species, ~year, ~tam_kg,
#'   "ESP-1800-2025", "Cattle", 1850L, 405,
#'   "ESP-1800-2025", "Cattle", 1961L, 405,
#'   "ESP-1800-2025", "Cattle", 2016L, 405
#' )
#' scale_animal_mass_by_year(panel, idx, method = "carcass_index")
scale_animal_mass_by_year <- function(
  base_mass,
  mass_index = NULL,
  method = c("constant", "carcass_index"),
  pre_index_policy = c("constant_flagged", "carry_first", "na")
) {
  method <- rlang::arg_match(method)
  pre_index_policy <- rlang::arg_match(pre_index_policy)
  spec <- .validate_base_mass(base_mass)
  tbl <- spec$data

  if (method == "constant") {
    tbl$mass_index <- rep(1, nrow(tbl))
    tbl$method_animal_mass <- rep("constant", nrow(tbl))
    return(tbl)
  }

  idx <- .validate_mass_index_tbl(mass_index)
  panel <- .prepare_mass_scale_panel(tbl, idx, spec$species_col)
  .apply_mass_index_panel(
    panel = panel,
    idx = idx,
    mass_col = spec$mass_col,
    species_col = spec$species_col,
    pre_index_policy = pre_index_policy
  )
}

# Private helpers ----

.as_mass_tibble <- function(data) {
  if (tibble::is_tibble(data) && is.null(attr(data, ".internal.selfref"))) {
    return(dplyr::ungroup(data))
  }
  out <- tibble::as_tibble(as.data.frame(data))
  attr(out, ".internal.selfref") <- NULL
  dplyr::ungroup(out)
}

.empty_mass_index <- function() {
  tibble::tibble(
    polity_code = character(),
    species = character(),
    year = integer(),
    carcass_weight_kg = double(),
    ref_carcass_weight_kg = double(),
    mass_index = double(),
    mass_index_clamped = logical(),
    anchor_scope = character(),
    method_animal_mass = character()
  )
}

.validate_mass_index_args <- function(
  ref_years,
  min_obs,
  bounds,
  smooth_window
) {
  if (
    !is.numeric(ref_years) ||
      length(ref_years) == 0L ||
      any(!is.finite(ref_years)) ||
      any(ref_years != trunc(ref_years))
  ) {
    cli::cli_abort(
      "{.arg ref_years} must be a non-empty vector of whole-number years.",
      class = "whep_error_invalid_arg"
    )
  }
  ref_years <- sort(unique(as.integer(ref_years)))

  if (
    !is.numeric(min_obs) ||
      length(min_obs) != 1L ||
      !is.finite(min_obs) ||
      min_obs < 1 ||
      min_obs != trunc(min_obs)
  ) {
    cli::cli_abort(
      "{.arg min_obs} must be a single positive integer.",
      class = "whep_error_invalid_arg"
    )
  }
  min_obs <- as.integer(min_obs)
  if (min_obs > length(ref_years)) {
    cli::cli_abort(
      "{.arg min_obs} ({min_obs}) exceeds the count of unique {.arg ref_years} ({length(ref_years)}).",
      class = "whep_error_invalid_arg"
    )
  }

  if (
    !is.numeric(bounds) ||
      length(bounds) != 2L ||
      anyNA(bounds) ||
      !is.finite(bounds[1L]) ||
      bounds[1L] <= 0 ||
      bounds[1L] > 1 ||
      bounds[2L] < 1 ||
      bounds[1L] > bounds[2L]
  ) {
    cli::cli_abort(
      "{.arg bounds} must be length-2 numeric with 0 < bounds[1] <= 1 <= bounds[2].",
      class = "whep_error_invalid_arg"
    )
  }

  if (is.null(smooth_window)) {
    smooth_window <- 1L
  } else if (
    !is.numeric(smooth_window) ||
      length(smooth_window) != 1L ||
      !is.finite(smooth_window) ||
      smooth_window < 1 ||
      smooth_window != trunc(smooth_window) ||
      (as.integer(smooth_window) %% 2L) != 1L
  ) {
    cli::cli_abort(
      "{.arg smooth_window} must be NULL or a single odd positive integer.",
      class = "whep_error_invalid_arg"
    )
  } else {
    smooth_window <- as.integer(smooth_window)
  }

  list(
    ref_years = ref_years,
    min_obs = min_obs,
    bounds = as.double(bounds),
    smooth_window = smooth_window
  )
}

.validate_slaughter_input <- function(slaughter_data) {
  if (!is.data.frame(slaughter_data)) {
    cli::cli_abort(
      "{.arg slaughter_data} must be a data frame.",
      class = "whep_error_invalid_arg"
    )
  }
  tbl <- .as_mass_tibble(slaughter_data)

  has_geo <- any(rlang::has_name(
    tbl,
    c("polity_code", "reporting_polity_code", "area_code")
  ))
  has_species <- any(rlang::has_name(
    tbl,
    c("species", "item_cbs_code", "item_prod_code")
  ))
  has_year <- rlang::has_name(tbl, "year")
  has_cw <- rlang::has_name(tbl, "carcass_weight_kg")
  has_ratio <- all(rlang::has_name(
    tbl,
    c("meat_production_t", "slaughtered_heads")
  ))

  missing <- c(
    if (!has_geo) "polity_code (or reporting_polity_code / area_code)",
    if (!has_species) "species (or item_cbs_code / item_prod_code)",
    if (!has_year) "year",
    if (!has_cw && !has_ratio) {
      "carcass_weight_kg (or meat_production_t and slaughtered_heads)"
    }
  )
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing required column{?s} in {.arg slaughter_data}: {.field {missing}}.",
      class = "whep_error_schema_violation"
    )
  }

  if (nrow(tbl) > 0L) {
    yr <- tbl$year
    if (!is.numeric(yr) || any(!is.finite(yr)) || any(yr != trunc(yr))) {
      cli::cli_abort(
        "Column {.field year} in {.arg slaughter_data} must contain finite whole numbers.",
        class = "whep_error_invalid_arg"
      )
    }
  }
  tbl
}

.resolve_slaughter_species <- function(tbl) {
  if (rlang::has_name(tbl, "species")) {
    sp <- tbl$species
    if (!is.character(sp)) {
      cli::cli_abort(
        "Column {.field species} must be a character vector.",
        class = "whep_error_invalid_arg"
      )
    }
    non_na <- sp[!is.na(sp)]
    if (any(!nzchar(trimws(non_na)))) {
      cli::cli_abort(
        "Column {.field species} must not contain empty strings.",
        class = "whep_error_invalid_arg"
      )
    }
    return(sp)
  }

  if (rlang::has_name(tbl, "item_cbs_code")) {
    codes <- suppressWarnings(as.integer(tbl$item_cbs_code))
    lkp <- whep::animals_codes |>
      dplyr::transmute(
        code = as.integer(.data$item_cbs_code),
        species = as.character(.data$item_cbs)
      ) |>
      dplyr::distinct(.data$code, .keep_all = TRUE)
    sp <- lkp$species[match(codes, lkp$code)]
    bad <- unique(tbl$item_cbs_code[!is.na(tbl$item_cbs_code) & is.na(sp)])
    if (length(bad) > 0L) {
      cli::cli_abort(
        "Unmapped {.field item_cbs_code} value{?s}: {.val {bad}}.",
        class = "whep_error_unmapped_species"
      )
    }
    return(sp)
  }

  codes <- suppressWarnings(as.integer(tbl$item_prod_code))
  lkp <- .faostat_meat_prod_species()
  sp <- lkp$species[match(codes, lkp$item_prod_code)]
  bad <- unique(tbl$item_prod_code[!is.na(tbl$item_prod_code) & is.na(sp)])
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Unmapped FAOSTAT meat {.field item_prod_code} value{?s}: {.val {bad}}.",
      class = "whep_error_unmapped_species"
    )
  }
  sp
}

# Canonical FAOSTAT QCL meat item_prod_code to species mapping (matching
# whep::items_prim and whep::animals_codes$Item_Code_product plus buffalo meat
# code 947 used by .yield_product_map()).
.faostat_meat_prod_species <- function() {
  tibble::tribble(
    ~item_prod_code, ~species,
    867L,            "Cattle",
    947L,            "Buffalo",
    977L,            "Sheep",
    1017L,           "Goats",
    1035L,           "Swine",
    1058L,           "Chickens",
    1069L,           "Ducks",
    1073L,           "Geese",
    1080L,           "Turkeys",
    1097L,           "Horses",
    1108L,           "Asses",
    1111L,           "Mules",
    1127L,           "Camels",
    1141L,           "Rabbits and hares"
  )
}

.compute_carcass_weight <- function(tbl) {
  if (rlang::has_name(tbl, "carcass_weight_kg")) {
    cw <- tbl$carcass_weight_kg
    if (!is.numeric(cw)) {
      cli::cli_abort(
        "Column {.field carcass_weight_kg} must be numeric.",
        class = "whep_error_invalid_arg"
      )
    }
    cw <- as.double(cw)
    bad <- !is.na(cw) & (!is.finite(cw) | cw <= 0)
    if (any(bad)) {
      cli::cli_warn(
        "Set {sum(bad)} row{?s} with non-positive or non-finite {.field carcass_weight_kg} to {.val NA}.",
        class = "whep_warn_invalid_slaughter"
      )
      cw[bad] <- NA_real_
    }
    return(cw)
  }

  meat <- tbl$meat_production_t
  heads <- tbl$slaughtered_heads
  if (!is.numeric(meat) || !is.numeric(heads)) {
    cli::cli_abort(
      "Columns {.field meat_production_t} and {.field slaughtered_heads} must be numeric.",
      class = "whep_error_invalid_arg"
    )
  }
  meat <- as.double(meat)
  heads <- as.double(heads)
  bad_meat <- !is.na(meat) & (!is.finite(meat) | meat <= 0)
  bad_heads <- !is.na(heads) & (!is.finite(heads) | heads <= 0)
  bad <- bad_meat | bad_heads
  if (any(bad)) {
    cli::cli_warn(
      "Set {sum(bad)} row{?s} with non-positive or non-finite {.field meat_production_t} or {.field slaughtered_heads} to {.val NA}.",
      class = "whep_warn_invalid_slaughter"
    )
  }
  valid <- !bad & !is.na(meat) & !is.na(heads)
  cw <- rep(NA_real_, length(meat))
  cw[valid] <- meat[valid] * 1000 / heads[valid]
  cw[!is.finite(cw)] <- NA_real_
  cw
}

.check_unique_mass_keys <- function(tbl, keys, arg_name) {
  sub <- tbl[stats::complete.cases(tbl[keys]), keys, drop = FALSE]
  if (nrow(sub) == 0L) {
    return(invisible(NULL))
  }
  if (anyDuplicated(sub) > 0L) {
    cli::cli_abort(
      "{.arg {arg_name}} contains duplicate {.field {keys}} key{?s}.",
      class = "whep_error_duplicate_keys"
    )
  }
  invisible(NULL)
}

.series_key_vec <- function(polity_code, species) {
  ok <- !is.na(polity_code) & !is.na(species)
  out <- rep(NA_character_, length(polity_code))
  out[ok] <- paste(polity_code[ok], species[ok], sep = "\037")
  out
}

.smooth_mass_series <- function(work, smooth_window) {
  has_key <- !is.na(work$polity_code) & !is.na(work$species)
  if (smooth_window == 1L) {
    work$.cw_smooth <- dplyr::if_else(has_key, work$carcass_weight_kg, NA_real_)
    return(work)
  }
  cw_smooth <- rep(NA_real_, nrow(work))
  valid_pos <- which(has_key)
  if (length(valid_pos) > 0L) {
    keys <- .series_key_vec(
      work$polity_code[valid_pos],
      work$species[valid_pos]
    )
    groups <- split(valid_pos, keys)
    smoothed <- lapply(
      groups,
      .smooth_indexed_series,
      years = work$year,
      cw = work$carcass_weight_kg,
      smooth_window = smooth_window
    )
    cw_smooth[unlist(groups, use.names = FALSE)] <- unlist(
      smoothed,
      use.names = FALSE
    )
  }
  work$.cw_smooth <- cw_smooth
  work
}

.smooth_indexed_series <- function(pos, years, cw, smooth_window) {
  .smooth_one_carcass_series(years[pos], cw[pos], smooth_window)
}

.smooth_one_carcass_series <- function(years, cw, smooth_window) {
  n <- length(cw)
  if (n == 0L || smooth_window == 1L) {
    return(cw)
  }
  out <- rep(NA_real_, n)
  valid <- !is.na(cw)
  if (!any(valid)) {
    return(out)
  }
  v_idx <- which(valid)
  v_yr <- years[v_idx]
  v_cw <- cw[v_idx]
  run_id <- cumsum(c(TRUE, diff(v_yr) > 1L))
  half_w <- (smooth_window - 1L) %/% 2L
  runs <- split(v_cw, run_id)
  smoothed <- lapply(runs, .smooth_contiguous_run, half_w = half_w)
  out[v_idx] <- unlist(smoothed, use.names = FALSE)
  out
}

.smooth_contiguous_run <- function(vals, half_w) {
  m <- length(vals)
  if (m <= 1L || half_w <= 0L) {
    return(vals)
  }
  vapply(
    seq_len(m),
    .window_median_at,
    double(1L),
    vals = vals,
    half_w = half_w,
    m = m
  )
}

.window_median_at <- function(k, vals, half_w, m) {
  lo <- max(1L, k - half_w)
  hi <- min(m, k + half_w)
  stats::median(vals[lo:hi])
}

.ref_mean_or_na <- function(vals, in_ref, min_obs) {
  if (sum(in_ref) < min_obs) {
    return(NA_real_)
  }
  mean(vals[in_ref])
}

.group_ref_mean <- function(pos, vals, in_ref, min_obs) {
  .ref_mean_or_na(vals[pos], in_ref[pos], min_obs)
}

.compute_mass_anchors <- function(work, ref_years, min_obs, anchor_fallback) {
  has_key <- !is.na(work$polity_code) & !is.na(work$species)
  in_ref <- has_key & work$year %in% ref_years & !is.na(work$.cw_smooth)
  work_keys <- .series_key_vec(work$polity_code, work$species)
  valid_pos <- which(has_key)

  if (length(valid_pos) == 0L) {
    work$ref_carcass_weight_kg <- rep(NA_real_, nrow(work))
    work$anchor_scope <- rep("missing_ref", nrow(work))
    return(work)
  }

  groups <- split(valid_pos, work_keys[valid_pos])
  first_pos <- vapply(groups, `[[`, integer(1L), 1L)
  ref_vals <- vapply(
    groups,
    .group_ref_mean,
    double(1L),
    vals = work$.cw_smooth,
    in_ref = in_ref,
    min_obs = min_obs
  )

  anchors <- tibble::tibble(
    .series_key = names(groups),
    polity_code = work$polity_code[first_pos],
    species = work$species[first_pos],
    ref_carcass_weight_kg = unname(ref_vals),
    anchor_scope = dplyr::if_else(!is.na(ref_vals), "polity", "missing_ref")
  )

  if (
    anchor_fallback == "region_median" &&
      any(anchors$anchor_scope == "missing_ref")
  ) {
    anchors <- .apply_regional_anchors(anchors, work)
  }

  hit <- match(work_keys, anchors$.series_key, incomparables = NA_character_)
  work$ref_carcass_weight_kg <- anchors$ref_carcass_weight_kg[hit]
  work$anchor_scope <- dplyr::coalesce(
    anchors$anchor_scope[hit],
    "missing_ref"
  )
  work
}

.apply_regional_anchors <- function(anchors, work) {
  pol_reg <- .polity_anchor_region(anchors$polity_code, work)
  anchors$.reg <- pol_reg

  reg_med <- anchors |>
    dplyr::filter(.data$anchor_scope == "polity", !is.na(.data$.reg)) |>
    dplyr::summarise(
      .reg_ref = stats::median(.data$ref_carcass_weight_kg),
      .by = c(".reg", "species")
    )

  anchors |>
    dplyr::left_join(reg_med, by = c(".reg", "species")) |>
    dplyr::mutate(
      .use_reg = .data$anchor_scope == "missing_ref" &
        !is.na(.data$.reg_ref) &
        !is.na(.data$polity_code) &
        !is.na(.data$species),
      ref_carcass_weight_kg = dplyr::if_else(
        .data$.use_reg,
        .data$.reg_ref,
        .data$ref_carcass_weight_kg
      ),
      anchor_scope = dplyr::if_else(
        .data$.use_reg,
        "region_median",
        .data$anchor_scope
      )
    ) |>
    dplyr::select(
      ".series_key",
      "polity_code",
      "species",
      "ref_carcass_weight_kg",
      "anchor_scope"
    )
}

.polity_anchor_region <- function(polity_codes, work) {
  if (rlang::has_name(work, "region")) {
    ok <- !is.na(work$polity_code) & !is.na(work$region)
    from_col <- as.character(work$region[ok])[
      match(polity_codes, work$polity_code[ok], incomparables = NA_character_)
    ]
  } else {
    from_col <- rep(NA_character_, length(polity_codes))
  }
  lookup_df <- tibble::tibble(polity_code = polity_codes)
  ipcc_reg <- .add_ipcc_region(lookup_df)$region
  gleam_reg <- .gleam_region_of(lookup_df)
  dplyr::coalesce(from_col, ipcc_reg, gleam_reg)
}

.finalize_mass_index <- function(work, bounds) {
  raw_idx <- dplyr::if_else(
    !is.na(work$.cw_smooth) & !is.na(work$ref_carcass_weight_kg),
    work$.cw_smooth / work$ref_carcass_weight_kg,
    NA_real_
  )
  low <- !is.na(raw_idx) & raw_idx < bounds[1L]
  high <- !is.na(raw_idx) & raw_idx > bounds[2L]
  clamped <- low | high
  idx <- dplyr::case_when(
    low ~ bounds[1L],
    high ~ bounds[2L],
    .default = raw_idx
  )
  method_col <- dplyr::if_else(!is.na(idx), "carcass_index", "constant_tam")

  tibble::tibble(
    polity_code = as.character(work$polity_code),
    species = as.character(work$species),
    year = as.integer(work$year),
    carcass_weight_kg = as.double(work$carcass_weight_kg),
    ref_carcass_weight_kg = as.double(work$ref_carcass_weight_kg),
    mass_index = as.double(idx),
    mass_index_clamped = as.logical(clamped),
    anchor_scope = as.character(work$anchor_scope),
    method_animal_mass = as.character(method_col)
  )
}

.validate_base_mass <- function(base_mass) {
  if (!is.data.frame(base_mass)) {
    cli::cli_abort(
      "{.arg base_mass} must be a data frame.",
      class = "whep_error_invalid_arg"
    )
  }
  tbl <- .as_mass_tibble(base_mass)

  mass_candidates <- c("tam_kg", "live_weight_kg", "weight_kg")
  mass_hits <- intersect(mass_candidates, names(tbl))
  if (length(mass_hits) == 0L) {
    cli::cli_abort(
      "{.arg base_mass} must contain one mass column ({.field {mass_candidates}}).",
      class = "whep_error_schema_violation"
    )
  }
  if (length(mass_hits) > 1L) {
    cli::cli_abort(
      "{.arg base_mass} contains multiple mass columns ({.field {mass_hits}}); supply exactly one.",
      class = "whep_error_schema_violation"
    )
  }
  if (!is.numeric(tbl[[mass_hits]])) {
    cli::cli_abort(
      "Mass column {.field {mass_hits}} in {.arg base_mass} must be numeric.",
      class = "whep_error_invalid_arg"
    )
  }

  species_col <- if (rlang::has_name(tbl, "species")) {
    "species"
  } else if (rlang::has_name(tbl, "category")) {
    "category"
  } else {
    cli::cli_abort(
      "{.arg base_mass} must contain column {.field species} or {.field category}.",
      class = "whep_error_schema_violation"
    )
  }
  if (!is.character(tbl[[species_col]])) {
    cli::cli_abort(
      "Column {.field {species_col}} in {.arg base_mass} must be character.",
      class = "whep_error_invalid_arg"
    )
  }

  list(data = tbl, mass_col = mass_hits, species_col = species_col)
}

.validate_mass_index_tbl <- function(mass_index) {
  if (is.null(mass_index)) {
    cli::cli_abort(
      "{.arg mass_index} must be supplied when {.code method = \"carcass_index\"}.",
      class = "whep_error_missing_mass_index"
    )
  }
  if (!is.data.frame(mass_index)) {
    cli::cli_abort(
      "{.arg mass_index} must be a data frame.",
      class = "whep_error_invalid_arg"
    )
  }
  idx <- .as_mass_tibble(mass_index)
  req <- c("polity_code", "species", "year", "mass_index")
  missing <- setdiff(req, names(idx))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing required column{?s} in {.arg mass_index}: {.field {missing}}.",
      class = "whep_error_schema_violation"
    )
  }
  if (!is.numeric(idx$mass_index)) {
    cli::cli_abort(
      "Column {.field mass_index} must be numeric.",
      class = "whep_error_invalid_arg"
    )
  }
  vals <- as.double(idx$mass_index)
  bad <- !is.na(vals) & (!is.finite(vals) | vals <= 0)
  if (any(bad)) {
    cli::cli_abort(
      "Non-missing {.field mass_index} values must be finite and strictly positive.",
      class = "whep_error_invalid_arg"
    )
  }
  if (nrow(idx) > 0L) {
    yr <- idx$year
    if (!is.numeric(yr) || any(!is.finite(yr)) || any(yr != trunc(yr))) {
      cli::cli_abort(
        "Column {.field year} in {.arg mass_index} must contain finite whole numbers.",
        class = "whep_error_invalid_arg"
      )
    }
  }
  idx$polity_code <- as.character(idx$polity_code)
  idx$species <- as.character(idx$species)
  idx$year <- as.integer(idx$year)
  idx$mass_index <- vals
  .check_unique_mass_keys(
    idx,
    c("polity_code", "species", "year"),
    "mass_index"
  )
  idx
}

.prepare_mass_scale_panel <- function(tbl, idx, species_col) {
  has_polity <- rlang::has_name(tbl, "polity_code") ||
    rlang::has_name(tbl, "reporting_polity_code")
  has_area <- rlang::has_name(tbl, "area_code")
  has_year <- rlang::has_name(tbl, "year")
  has_region <- rlang::has_name(tbl, "region")

  if (has_year && nrow(tbl) > 0L) {
    yr <- tbl$year
    if (!is.numeric(yr) || any(!is.finite(yr)) || any(yr != trunc(yr))) {
      cli::cli_abort(
        "Column {.field year} in {.arg base_mass} must contain finite whole numbers.",
        class = "whep_error_invalid_arg"
      )
    }
    tbl$year <- as.integer(yr)
  } else if (has_year) {
    tbl$year <- integer()
  }

  if (has_polity || (has_area && has_year)) {
    out <- if (nrow(tbl) > 0L) {
      .ensure_polity_key(tbl)
    } else {
      tbl$polity_code <- character()
      tbl
    }
    if (!has_year) {
      yrs <- sort(unique(idx$year))
      out <- tidyr::crossing(out, year = yrs)
    }
    return(out)
  }

  if (has_area && !has_year) {
    cli::cli_abort(
      "Resolving {.field area_code} in {.arg base_mass} requires column {.field year} or {.field polity_code}.",
      class = "whep_error_schema_violation"
    )
  }

  if (has_region) {
    return(.expand_region_base_mass(tbl, idx, has_year))
  }

  cli::cli_abort(
    "{.arg base_mass} must contain {.field polity_code}, {.field area_code} with {.field year}, or {.field region}.",
    class = "whep_error_schema_violation"
  )
}

.expand_region_base_mass <- function(tbl, idx, has_year) {
  if (nrow(tbl) == 0L) {
    tbl$polity_code <- character()
    if (!has_year) {
      tbl$year <- integer()
    }
    return(tbl)
  }

  polities <- sort(unique(idx$polity_code[!is.na(idx$polity_code)]))
  base_regions <- unique(as.character(tbl$region[!is.na(tbl$region)]))
  pol_map <- tibble::tibble(
    polity_code = polities,
    region = .match_polity_base_region(polities, base_regions)
  ) |>
    dplyr::filter(!is.na(.data$region))

  if (nrow(idx) > 0L && nrow(pol_map) == 0L) {
    cli::cli_abort(
      "No {.field polity_code} in {.arg mass_index} matched any {.field region} in {.arg base_mass}.",
      class = "whep_error_unmatched_mass_join"
    )
  }

  expanded <- tbl |>
    dplyr::inner_join(
      pol_map,
      by = "region",
      relationship = "many-to-many"
    ) |>
    dplyr::relocate("polity_code", .before = 1L)

  if (!has_year) {
    yrs <- sort(unique(idx$year))
    expanded <- tidyr::crossing(expanded, year = yrs)
  }
  expanded
}

.match_polity_base_region <- function(polities, base_regions) {
  if (length(polities) == 0L) {
    return(character())
  }
  lookup_df <- tibble::tibble(polity_code = polities)
  ipcc_reg <- .add_ipcc_region(lookup_df)$region
  gleam_reg <- .gleam_region_of(lookup_df)
  dplyr::if_else(
    ipcc_reg %in% base_regions,
    ipcc_reg,
    dplyr::if_else(gleam_reg %in% base_regions, gleam_reg, NA_character_)
  )
}

.apply_mass_index_panel <- function(
  panel,
  idx,
  mass_col,
  species_col,
  pre_index_policy
) {
  if (nrow(panel) == 0L) {
    panel$mass_index <- double()
    panel$method_animal_mass <- character()
    return(panel)
  }

  valid_idx <- idx |>
    dplyr::filter(
      !is.na(.data$mass_index),
      !is.na(.data$polity_code),
      !is.na(.data$species)
    ) |>
    dplyr::select("polity_code", "species", "year", .obs_idx = "mass_index")

  ord <- order(valid_idx$polity_code, valid_idx$species, valid_idx$year)
  valid_ord <- valid_idx[ord, , drop = FALSE]
  v_keys <- .series_key_vec(valid_ord$polity_code, valid_ord$species)
  first_pos <- which(!duplicated(v_keys))
  first_keys <- v_keys[first_pos]
  first_years <- valid_ord$year[first_pos]
  first_idxs <- valid_ord$.obs_idx[first_pos]

  work <- panel |>
    dplyr::mutate(.join_species = as.character(.data[[species_col]])) |>
    dplyr::left_join(
      valid_idx,
      by = c("polity_code", ".join_species" = "species", "year"),
      na_matches = "never"
    )

  p_keys <- .series_key_vec(work$polity_code, work$.join_species)
  m_first <- match(p_keys, first_keys, incomparables = NA_character_)
  work$.first_year <- first_years[m_first]
  work$.first_idx <- first_idxs[m_first]

  has_obs <- !is.na(work$.obs_idx)
  is_pre <- !has_obs & !is.na(work$.first_year) & work$year < work$.first_year
  is_other <- !has_obs & !is_pre

  applied <- rep(NA_real_, nrow(work))
  provenance <- rep(NA_character_, nrow(work))

  applied[has_obs] <- work$.obs_idx[has_obs]
  provenance[has_obs] <- "carcass_index"

  if (pre_index_policy == "constant_flagged") {
    applied[is_pre] <- 1
    provenance[is_pre] <- "constant_pre_index"
    applied[is_other] <- 1
    provenance[is_other] <- "constant_no_index"
  } else if (pre_index_policy == "carry_first") {
    applied[is_pre] <- work$.first_idx[is_pre]
    provenance[is_pre] <- "carried_earliest_index"
    applied[is_other] <- NA_real_
    provenance[is_other] <- "missing_index"
  } else {
    applied[is_pre] <- NA_real_
    provenance[is_pre] <- "missing_index"
    applied[is_other] <- NA_real_
    provenance[is_other] <- "missing_index"
  }

  base_vals <- as.double(panel[[mass_col]])
  keep_const <- provenance %in% c("constant_pre_index", "constant_no_index")
  scaled <- dplyr::if_else(
    keep_const,
    base_vals,
    dplyr::if_else(is.na(applied), NA_real_, base_vals * applied)
  )

  out <- panel
  out[[mass_col]] <- scaled
  if (mass_col == "tam_kg" && rlang::has_name(out, "nex_kg_n_head_yr")) {
    base_nex <- as.double(out$nex_kg_n_head_yr)
    out$nex_kg_n_head_yr <- dplyr::if_else(
      keep_const,
      base_nex,
      dplyr::if_else(is.na(applied), NA_real_, base_nex * applied)
    )
  }
  out$mass_index <- applied
  out$method_animal_mass <- provenance
  out
}

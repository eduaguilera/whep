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
    return(whep_carry_access(.empty_mass_index(), slaughter_data))
  }

  species_vec <- .resolve_slaughter_species(tbl)
  cw_vec <- .compute_carcass_weight(tbl)
  work <- .ensure_polity_key(tbl)
  pol <- as.character(work$polity_code)
  sp <- as.character(species_vec)
  yr <- as.integer(work$year)
  ord <- order(pol, sp, yr, na.last = TRUE, method = "radix")
  pol <- pol[ord]
  sp <- sp[ord]
  yr <- yr[ord]
  cw <- cw_vec[ord]
  reg_col <- if (rlang::has_name(work, "region")) {
    as.character(work$region)[ord]
  } else {
    NULL
  }

  .check_sorted_mass_keys(pol, sp, yr, "slaughter_data")

  cw_smooth <- .smooth_mass_vec(pol, sp, yr, cw, args$smooth_window)
  anc <- .compute_mass_anchors_vec(
    pol = pol,
    sp = sp,
    yr = yr,
    cw_smooth = cw_smooth,
    reg_col = reg_col,
    ref_years = args$ref_years,
    min_obs = args$min_obs,
    anchor_fallback = anchor_fallback
  )
  out <- .finalize_mass_index_vec(
    pol = pol,
    sp = sp,
    yr = yr,
    cw = cw,
    cw_smooth = cw_smooth,
    ref_cw = anc$ref_cw,
    anchor_scope = anc$scope,
    bounds = args$bounds
  )
  whep_carry_access(out, slaughter_data)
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
    return(whep_carry_access(tbl, base_mass))
  }

  idx <- .validate_mass_index_tbl(mass_index)
  panel <- .prepare_mass_scale_panel(tbl, idx, spec$species_col)
  out <- .apply_mass_index_panel(
    panel = panel,
    idx = idx,
    mass_col = spec$mass_col,
    species_col = spec$species_col,
    pre_index_policy = pre_index_policy
  )
  whep_carry_access(out, base_mass, mass_index)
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
    bad <- is.nan(cw) | (!is.na(cw) & (!is.finite(cw) | cw <= 0))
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
  bad_meat <- is.nan(meat) | (!is.na(meat) & (!is.finite(meat) | meat <= 0))
  bad_heads <- is.nan(heads) |
    (!is.na(heads) & (!is.finite(heads) | heads <= 0))
  bad <- bad_meat | bad_heads
  valid <- !bad & !is.na(meat) & !is.na(heads)
  cw <- rep(NA_real_, length(meat))
  cw[valid] <- meat[valid] * 1000 / heads[valid]
  bad_ratio <- valid & (!is.finite(cw) | cw <= 0)
  if (any(bad_ratio)) {
    cw[bad_ratio] <- NA_real_
  }
  bad_all <- bad | bad_ratio
  if (any(bad_all)) {
    cli::cli_warn(
      "Set {sum(bad_all)} row{?s} with non-positive, non-finite, or overflowing {.field meat_production_t} or {.field slaughtered_heads} to {.val NA}.",
      class = "whep_warn_invalid_slaughter"
    )
  }
  cw
}

.check_unique_mass_keys <- function(tbl, keys, arg_name) {
  cols <- tbl[keys]
  ok <- !is.na(cols[[1L]])
  for (col in cols[-1L]) {
    ok <- ok & !is.na(col)
  }
  if (!any(ok)) {
    return(invisible(NULL))
  }
  dt <- data.table::setDT(lapply(cols, `[`, ok))
  if (anyDuplicated(dt) > 0L) {
    cli::cli_abort(
      "{.arg {arg_name}} contains duplicate {.field {keys}} key{?s}.",
      class = "whep_error_duplicate_keys"
    )
  }
  invisible(NULL)
}

.check_sorted_mass_keys <- function(pol, sp, yr, arg_name) {
  n <- length(pol)
  if (n <= 1L) {
    return(invisible(NULL))
  }
  same_yr <- which(yr[-1L] == yr[-n])
  if (length(same_yr) > 0L) {
    i1 <- same_yr
    i2 <- same_yr + 1L
    ok <- !is.na(pol[i1]) &
      !is.na(pol[i2]) &
      !is.na(sp[i1]) &
      !is.na(sp[i2]) &
      !is.na(yr[i1])
    if (any(ok & pol[i1] == pol[i2] & sp[i1] == sp[i2])) {
      keys <- c("polity_code", "species", "year")
      cli::cli_abort(
        "{.arg {arg_name}} contains duplicate {.field {keys}} key{?s}.",
        class = "whep_error_duplicate_keys"
      )
    }
  }
  invisible(NULL)
}

.series_key_vec <- function(polity_code, species) {
  ok <- !is.na(polity_code) & !is.na(species)
  out <- rep(NA_character_, length(polity_code))
  out[ok] <- paste(polity_code[ok], species[ok], sep = "\037")
  out
}

.median3_vec <- function(a, b, c_val) {
  lo1 <- pmin.int(a, b)
  hi1 <- pmax.int(a, b)
  pmax.int(lo1, pmin.int(hi1, c_val))
}

.median4_vec <- function(v1, v2, v3, v4) {
  a1 <- pmin.int(v1, v2)
  b1 <- pmax.int(v1, v2)
  a2 <- pmin.int(v3, v4)
  b2 <- pmax.int(v3, v4)
  0.5 * (pmax.int(a1, a2) + pmin.int(b1, b2))
}

.median_windows <- function(vals, lo, hi) {
  vapply(
    seq_along(lo),
    function(k) {
      x <- vals[lo[k]:hi[k]]
      m <- length(x)
      half <- (m + 1L) %/% 2L
      if ((m %% 2L) == 1L) {
        sort.int(x, partial = half)[half]
      } else {
        s <- sort.int(x, partial = c(half, half + 1L))
        0.5 * (s[half] + s[half + 1L])
      }
    },
    double(1L)
  )
}

.smooth_mass_vec <- function(pol, sp, yr, cw, smooth_window) {
  n <- length(cw)
  has_key <- !is.na(pol) & !is.na(sp)
  if (smooth_window == 1L) {
    out <- cw
    out[!has_key] <- NA_real_
    return(out)
  }
  out <- rep(NA_real_, n)
  v_idx <- which(has_key & !is.na(cw))
  nv <- length(v_idx)
  if (nv == 0L) {
    return(out)
  }
  if (nv == 1L) {
    out[v_idx] <- cw[v_idx]
    return(out)
  }
  v_pol <- pol[v_idx]
  v_sp <- sp[v_idx]
  v_yr <- yr[v_idx]
  v_cw <- cw[v_idx]
  run_start <- c(
    TRUE,
    v_pol[-1L] != v_pol[-nv] |
      v_sp[-1L] != v_sp[-nv] |
      (v_yr[-1L] - v_yr[-nv]) != 1L
  )
  starts <- which(run_start)
  ends <- c(starts[-1L] - 1L, nv)
  res <- v_cw

  if (smooth_window == 3L) {
    ge2 <- which((ends - starts) >= 1L)
    if (length(ge2) > 0L) {
      s <- starts[ge2]
      e <- ends[ge2]
      res[s] <- 0.5 * (v_cw[s] + v_cw[s + 1L])
      res[e] <- 0.5 * (v_cw[e - 1L] + v_cw[e])
      run_end <- logical(nv)
      run_end[ends] <- TRUE
      mid <- which(!run_start & !run_end)
      if (length(mid) > 0L) {
        res[mid] <- .median3_vec(v_cw[mid - 1L], v_cw[mid], v_cw[mid + 1L])
      }
    }
    out[v_idx] <- res
    return(out)
  }

  half_w <- (smooth_window - 1L) %/% 2L
  run_id <- cumsum(run_start)
  r_start <- starts[run_id]
  r_end <- ends[run_id]
  pos <- seq_len(nv)
  is_int <- (pos - r_start) >= half_w & (r_end - pos) >= half_w
  if (nv >= smooth_window && any(is_int)) {
    rm_all <- as.double(
      stats::runmed(v_cw, k = smooth_window, endrule = "keep")
    )
    res[is_int] <- rm_all[is_int]
  }
  bnd <- which(!is_int & (r_end > r_start))
  if (length(bnd) > 0L) {
    lo <- pmax(r_start[bnd], bnd - half_w)
    hi <- pmin(r_end[bnd], bnd + half_w)
    wlen <- hi - lo + 1L
    i2 <- which(wlen == 2L)
    if (length(i2) > 0L) {
      res[bnd[i2]] <- 0.5 * (v_cw[lo[i2]] + v_cw[hi[i2]])
    }
    i3 <- which(wlen == 3L)
    if (length(i3) > 0L) {
      l3 <- lo[i3]
      res[bnd[i3]] <- .median3_vec(v_cw[l3], v_cw[l3 + 1L], v_cw[l3 + 2L])
    }
    i4 <- which(wlen == 4L)
    if (length(i4) > 0L) {
      l4 <- lo[i4]
      res[bnd[i4]] <- .median4_vec(
        v_cw[l4],
        v_cw[l4 + 1L],
        v_cw[l4 + 2L],
        v_cw[l4 + 3L]
      )
    }
    i5 <- which(wlen >= 5L)
    if (length(i5) > 0L) {
      res[bnd[i5]] <- .median_windows(v_cw, lo[i5], hi[i5])
    }
  }
  out[v_idx] <- res
  out
}

.compute_mass_anchors_vec <- function(
  pol,
  sp,
  yr,
  cw_smooth,
  reg_col,
  ref_years,
  min_obs,
  anchor_fallback
) {
  n <- length(pol)
  vp <- which(!is.na(pol) & !is.na(sp))
  m <- length(vp)
  if (m == 0L) {
    return(list(
      ref_cw = rep(NA_real_, n),
      scope = rep("missing_ref", n)
    ))
  }
  vp_pol <- pol[vp]
  vp_sp <- sp[vp]
  g_start <- if (m == 1L) {
    TRUE
  } else {
    c(TRUE, vp_pol[-1L] != vp_pol[-m] | vp_sp[-1L] != vp_sp[-m])
  }
  g_id <- cumsum(g_start)
  first_pos <- vp[which(g_start)]
  n_grp <- length(first_pos)

  in_ref_v <- yr[vp] %in% ref_years & !is.na(cw_smooth[vp])
  ref_vals <- rep(NA_real_, n_grp)
  if (any(in_ref_v)) {
    g_ref <- g_id[in_ref_v]
    x_ref <- cw_smooth[vp[in_ref_v]]
    cnt <- tabulate(g_ref, nbins = n_grp)
    sums <- rowsum(x_ref, g_ref, reorder = FALSE)
    g_pres <- as.integer(rownames(sums))
    keep <- cnt[g_pres] >= min_obs
    if (any(keep)) {
      g_ok <- g_pres[keep]
      ref_vals[g_ok] <- sums[keep, 1L] / cnt[g_ok]
    }
  }

  scope_g <- rep("missing_ref", n_grp)
  scope_g[!is.na(ref_vals)] <- "polity"
  if (
    anchor_fallback == "region_median" &&
      any(scope_g == "missing_ref")
  ) {
    anc <- .apply_regional_anchors_vec(
      a_pol = pol[first_pos],
      a_sp = sp[first_pos],
      ref_vals = ref_vals,
      scope_g = scope_g,
      pol = pol,
      reg_col = reg_col
    )
    ref_vals <- anc$ref_vals
    scope_g <- anc$scope_g
  }

  ref_out <- rep(NA_real_, n)
  scope_out <- rep("missing_ref", n)
  ref_out[vp] <- ref_vals[g_id]
  scope_out[vp] <- scope_g[g_id]
  list(ref_cw = ref_out, scope = scope_out)
}

.apply_regional_anchors_vec <- function(
  a_pol,
  a_sp,
  ref_vals,
  scope_g,
  pol,
  reg_col
) {
  pol_reg <- .polity_anchor_region_vec(a_pol, pol, reg_col)
  src <- scope_g == "polity" & !is.na(pol_reg)
  if (!any(src)) {
    return(list(ref_vals = ref_vals, scope_g = scope_g))
  }
  src_key <- paste(pol_reg[src], a_sp[src], sep = "\037")
  src_groups <- split(ref_vals[src], src_key)
  reg_meds <- vapply(src_groups, stats::median, double(1L))

  miss <- scope_g == "missing_ref" &
    !is.na(pol_reg) &
    !is.na(a_pol) &
    !is.na(a_sp)
  if (any(miss)) {
    m_idx <- which(miss)
    m_key <- paste(pol_reg[m_idx], a_sp[m_idx], sep = "\037")
    hit <- match(m_key, names(reg_meds))
    ok <- !is.na(hit)
    if (any(ok)) {
      upd <- m_idx[ok]
      ref_vals[upd] <- unname(reg_meds[hit[ok]])
      scope_g[upd] <- "region_median"
    }
  }
  list(ref_vals = ref_vals, scope_g = scope_g)
}

.polity_anchor_region_vec <- function(polity_codes, work_pol, reg_col) {
  u_pol <- unique(polity_codes)
  if (!is.null(reg_col)) {
    ok <- !is.na(work_pol) & !is.na(reg_col)
    from_col <- reg_col[ok][
      match(u_pol, work_pol[ok], incomparables = NA_character_)
    ]
  } else {
    from_col <- rep(NA_character_, length(u_pol))
  }
  lookup_df <- tibble::tibble(polity_code = u_pol)
  gleam_reg <- .gleam_region_of(lookup_df)
  ipcc_reg <- .lve_gleam_to_ipcc_region(gleam_reg)
  reg_u <- data.table::fcoalesce(from_col, ipcc_reg, gleam_reg)
  reg_u[match(polity_codes, u_pol)]
}

.finalize_mass_index_vec <- function(
  pol,
  sp,
  yr,
  cw,
  cw_smooth,
  ref_cw,
  anchor_scope,
  bounds
) {
  raw_idx <- cw_smooth / ref_cw
  low <- !is.na(raw_idx) & raw_idx < bounds[1L]
  high <- !is.na(raw_idx) & raw_idx > bounds[2L]
  clamped <- low | high
  idx <- raw_idx
  if (any(low)) {
    idx[low] <- bounds[1L]
  }
  if (any(high)) {
    idx[high] <- bounds[2L]
  }
  method_col <- rep("constant_tam", length(pol))
  method_col[!is.na(idx)] <- "carcass_index"

  tibble::new_tibble(
    list(
      polity_code = pol,
      species = sp,
      year = yr,
      carcass_weight_kg = as.double(cw),
      ref_carcass_weight_kg = as.double(ref_cw),
      mass_index = as.double(idx),
      mass_index_clamped = clamped,
      anchor_scope = anchor_scope,
      method_animal_mass = method_col
    ),
    nrow = length(pol)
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
  bad <- is.nan(vals) | (!is.na(vals) & (!is.finite(vals) | vals <= 0))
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
  gleam_reg <- .gleam_region_of(lookup_df)
  ipcc_reg <- .lve_gleam_to_ipcc_region(gleam_reg)
  out <- rep(NA_character_, length(polities))
  in_gl <- gleam_reg %in% base_regions
  if (any(in_gl)) {
    out[in_gl] <- gleam_reg[in_gl]
  }
  in_ip <- ipcc_reg %in% base_regions
  if (any(in_ip)) {
    out[in_ip] <- ipcc_reg[in_ip]
  }
  out
}

.apply_mass_index_panel <- function(
  panel,
  idx,
  mass_col,
  species_col,
  pre_index_policy
) {
  np <- nrow(panel)
  if (np == 0L) {
    panel$mass_index <- double()
    panel$method_animal_mass <- character()
    return(panel)
  }

  ok <- !is.na(idx$mass_index) & !is.na(idx$polity_code) & !is.na(idx$species)
  obs_idx <- rep(NA_real_, np)
  first_year <- rep(NA_integer_, np)
  first_idx <- rep(NA_real_, np)

  if (any(ok)) {
    v_pol <- idx$polity_code[ok]
    v_sp <- idx$species[ok]
    v_yr <- idx$year[ok]
    v_val <- idx$mass_index[ok]
    p_pol <- as.character(panel$polity_code)
    p_sp <- as.character(panel[[species_col]])
    p_yr <- panel$year

    pol_u <- unique(v_pol)
    sp_u <- unique(v_sp)
    n_pol <- length(pol_u)
    n_sp <- length(sp_u)
    yr_min <- min(v_yr)
    yr_span_dbl <- as.double(max(v_yr)) - as.double(yr_min) + 1
    box_size <- as.double(n_pol) * as.double(n_sp)

    if (box_size <= 1e7 && box_size * yr_span_dbl <= 5e6) {
      yr_span <- as.integer(yr_span_dbl)
      v_pi <- match(v_pol, pol_u)
      v_si <- match(v_sp, sp_u)
      v_pair <- (v_pi - 1L) * n_sp + v_si
      ord_desc <- order(v_yr, decreasing = TRUE, method = "radix")
      n_box <- as.integer(box_size)
      first_yr_tbl <- rep(NA_integer_, n_box)
      first_val_tbl <- rep(NA_real_, n_box)
      first_yr_tbl[v_pair[ord_desc]] <- v_yr[ord_desc]
      first_val_tbl[v_pair[ord_desc]] <- v_val[ord_desc]

      obs_tbl <- rep(NA_real_, n_box * yr_span)
      obs_tbl[(v_pair - 1L) * yr_span + (v_yr - yr_min + 1L)] <- v_val

      p_pi <- match(p_pol, pol_u)
      p_si <- match(p_sp, sp_u)
      in_box <- !is.na(p_pi) & !is.na(p_si)
      if (any(in_box)) {
        bi <- which(in_box)
        p_pair <- (p_pi[bi] - 1L) * n_sp + p_si[bi]
        first_year[bi] <- first_yr_tbl[p_pair]
        first_idx[bi] <- first_val_tbl[p_pair]
        y_off <- as.double(p_yr[bi]) - as.double(yr_min) + 1
        in_yr <- !is.na(y_off) & y_off >= 1 & y_off <= yr_span
        if (any(in_yr)) {
          yi <- which(in_yr)
          obs_idx[bi[yi]] <- obs_tbl[
            (p_pair[yi] - 1L) * yr_span + as.integer(y_off[yi])
          ]
        }
      }
    } else {
      ord <- order(v_pol, v_sp, v_yr, method = "radix")
      v_keys <- .series_key_vec(v_pol[ord], v_sp[ord])
      first_pos <- which(!duplicated(v_keys))
      m_first <- match(
        .series_key_vec(p_pol, p_sp),
        v_keys[first_pos],
        incomparables = NA_character_
      )
      first_year <- v_yr[ord][first_pos][m_first]
      first_idx <- v_val[ord][first_pos][m_first]

      v_dt <- data.table::setDT(list(
        polity_code = v_pol,
        species = v_sp,
        year = v_yr,
        .obs_idx = v_val
      ))
      p_dt <- data.table::setDT(list(
        polity_code = p_pol,
        species = p_sp,
        year = p_yr
      ))
      obs_idx <- v_dt[
        p_dt,
        on = c("polity_code", "species", "year")
      ][[".obs_idx"]]
    }
  }

  has_obs <- !is.na(obs_idx)
  is_pre <- !has_obs & !is.na(first_year) & panel$year < first_year
  is_other <- !has_obs & !is_pre

  applied <- rep(NA_real_, np)
  provenance <- rep(NA_character_, np)

  applied[has_obs] <- obs_idx[has_obs]
  provenance[has_obs] <- "carcass_index"

  if (pre_index_policy == "constant_flagged") {
    applied[is_pre] <- 1
    provenance[is_pre] <- "constant_pre_index"
    applied[is_other] <- 1
    provenance[is_other] <- "constant_no_index"
  } else if (pre_index_policy == "carry_first") {
    applied[is_pre] <- first_idx[is_pre]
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
  keep_const <- provenance == "constant_pre_index" |
    provenance == "constant_no_index"
  scaled <- base_vals * applied
  if (any(keep_const)) {
    scaled[keep_const] <- base_vals[keep_const]
  }

  out <- panel
  out[[mass_col]] <- scaled
  if (mass_col == "tam_kg" && rlang::has_name(out, "nex_kg_n_head_yr")) {
    base_nex <- as.double(out$nex_kg_n_head_yr)
    scaled_nex <- base_nex * applied
    if (any(keep_const)) {
      scaled_nex[keep_const] <- base_nex[keep_const]
    }
    out$nex_kg_n_head_yr <- scaled_nex
  }
  out$mass_index <- applied
  out$method_animal_mass <- provenance
  out
}

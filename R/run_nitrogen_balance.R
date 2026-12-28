# The nitrogen-balance driver's blocking policy
# (inst/scripts/run_nitrogen_balance.R), factored out of the script so it is
# unit-testable: `inst/scripts/` is `.Rbuildignore`d and no test can source
# it directly (the same reason .n_drop_uncelled_fertilizer() lives in
# R/n_balance_spatialize.R rather than in the driver itself).

# Stages the driver tolerates failing: none (#1860). Both livestock_intake
# (#1289) and carbon_balance (#1860) are major terms of the balance, so a
# failure must block writing the balance rather than silently zero-filling
# manure or soil nitrogen mineralization. WHEP_NBD_SKIP_HEAVY=1 remains the
# explicit way to skip heavy stages (recorded as "skip", listed in Section 5b).
.nbd_tolerated_stages <- function() {
  character()
}

# Input-contract error classes that indicate a schema, horizon, or
# territorial-key defect rather than a missing optional local surface (#1812,
# #1860). A stage failing with one of these classes blocks the run even when
# an explicit `tolerated` override lists that stage.
.nbd_fatal_error_classes <- function() {
  c(
    "whep_polity_key",
    "whep_polity_support",
    "whep_polity_input_irrigation",
    "whep_luh2_horizon",
    "whep_crop_allocation_identity",
    "whep_crop_component_coverage",
    "whep_crop_allocation_year",
    "whep_nbd_prebuilt_carbon",
    "whep_nbd_carbon_cache_mismatch",
    "whep_regime_ratio_uncovered"
  )
}

# Abort before entering year 1 when the upfront continuous soil-carbon march
# failed (#1860). Explicit WHEP_NBD_SKIP_HEAVY skips (`status == "skip"`) pass.
.nbd_check_series_carbon <- function(series_carbon) {
  if (is.null(series_carbon) || !identical(series_carbon$status, "FAIL")) {
    return(invisible(series_carbon))
  }
  detail <- series_carbon$detail %||% "unknown error"
  cls <- .nbd_series_error_classes(series_carbon$error_class)
  cli::cli_abort(
    c(
      "Continuous soil carbon march failed; stopping before building any
       nitrogen balance year.",
      x = "{detail}",
      i = "Set {.envvar WHEP_NBD_SKIP_HEAVY}=1 to explicitly skip the soil
           carbon stage."
    ),
    class = c("whep_nbd_carbon_failed", cls)
  )
}

.nbd_series_error_classes <- function(error_class) {
  if (
    !is.character(error_class) ||
      length(error_class) != 1L ||
      is.na(error_class) ||
      !nzchar(error_class)
  ) {
    return(character())
  }
  tokens <- strsplit(error_class, "|", fixed = TRUE)[[1L]]
  tokens <- tokens[nzchar(tokens)]
  setdiff(
    tokens,
    c(
      "rlang_error",
      "simpleError",
      "error",
      "condition",
      "whep_nbd_carbon_failed"
    )
  )
}

.nbd_clean_tibble <- function(df) {
  out <- tibble::as_tibble(df)
  if (!is.null(attr(out, ".internal.selfref", exact = TRUE))) {
    attr(out, ".internal.selfref") <- NULL
  }
  whep_carry_access(out, df)
}

.nbd_env_scalar <- function(value, name) {
  if (is.null(value)) {
    return("")
  }
  raw <- as.character(value)
  if (length(raw) == 0L) {
    return("")
  }
  if (length(raw) != 1L) {
    cli::cli_abort(
      "{.envvar {name}} must be a single string, not length {length(raw)}."
    )
  }
  if (is.na(raw)) {
    return("")
  }
  trimws(raw)
}

.nbd_scalar_int_year <- function(year) {
  if (is.numeric(year) && length(year) == 1L && is.finite(year)) {
    if (year == trunc(year) && abs(year) <= .Machine$integer.max) {
      return(as.integer(year))
    }
    return(NA_integer_)
  }
  if (is.character(year) && length(year) == 1L && !is.na(year)) {
    raw <- trimws(year)
    if (grepl("^[0-9]+$", raw)) {
      num <- suppressWarnings(as.numeric(raw))
      if (is.finite(num) && num <= .Machine$integer.max) {
        return(as.integer(num))
      }
    }
  }
  NA_integer_
}

.nbd_check_scalar_year <- function(
  year,
  arg = "year",
  call = rlang::caller_env()
) {
  yr <- .nbd_scalar_int_year(year)
  if (is.na(yr)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single valid integer year, not {.val {year}}.",
      call = call
    )
  }
  yr
}

.nbd_is_fatal_failure <- function(
  report,
  fatal_classes = .nbd_fatal_error_classes()
) {
  .check_columns(report, "status", "report")
  if (nrow(report) == 0L || !rlang::has_name(report, "error_class")) {
    return(rep(FALSE, nrow(report)))
  }
  cls <- as.character(report$error_class)
  is_fail <- !is.na(report$status) & report$status == "FAIL"
  vapply(
    seq_len(nrow(report)),
    function(i) {
      if (!is_fail[[i]] || is.na(cls[[i]]) || !nzchar(cls[[i]])) {
        return(FALSE)
      }
      tokens <- strsplit(cls[[i]], "|", fixed = TRUE)[[1L]]
      any(tokens %in% fatal_classes)
    },
    logical(1L)
  )
}

# The report rows that stop the run: a FAILED stage that is not tolerated, or a
# tolerated stage that failed with a fatal input-contract error class (#1812).
# The single source of truth behind the driver's "5b. Terms this run does
# NOT carry" / blocker split, so a change to the policy is made once and is
# provable by a test rather than only by reading the script.
.nbd_blocking_failures <- function(
  report,
  tolerated = .nbd_tolerated_stages(),
  fatal_classes = .nbd_fatal_error_classes()
) {
  tbl <- .nbd_clean_tibble(report)
  .check_columns(tbl, c("input", "status"), "report")
  fatal <- .nbd_is_fatal_failure(tbl, fatal_classes)
  tbl[
    !is.na(tbl$status) &
      tbl$status == "FAIL" &
      (!(tbl$input %in% tolerated) | fatal),
    ,
    drop = FALSE
  ]
}

# The report rows the balance runs WITHOUT: a tolerated stage that did not
# succeed (excluding fatal input-contract failures, which block), or any stage
# skipped on request (WHEP_NBD_SKIP_HEAVY). A skip is not a failure, so it does
# not block, but it is not an absence to hide either: a skipped
# livestock_intake empties the manure and intake terms exactly as a failed one
# would, and the "5b" section must say so.
.nbd_carried_gaps <- function(
  report,
  tolerated = .nbd_tolerated_stages(),
  fatal_classes = .nbd_fatal_error_classes()
) {
  tbl <- .nbd_clean_tibble(report)
  .check_columns(tbl, c("input", "status"), "report")
  fatal <- .nbd_is_fatal_failure(tbl, fatal_classes)
  tbl[
    !is.na(tbl$status) &
      tbl$status != "ok" &
      !fatal &
      (tbl$input %in% tolerated | tbl$status == "skip"),
    ,
    drop = FALSE
  ]
}

# The balance terms that are zero when a given stage is missing, for the
# "5b" message. Stages not listed contribute no term of their own.
.nbd_gap_terms <- function(inputs) {
  terms <- c(
    carbon_balance = "som_mineralization",
    livestock_intake = "manure and livestock intake"
  )
  unname(terms[intersect(inputs, names(terms))])
}

# The cell support every country-keyed input of the gridded balance is placed
# on: the crop NPP, and the livestock chain's heads, grass ceiling and the crop
# layer its manure is spread over (whep#1320). One table for all of them, so a
# polity that has cells for its fertiliser also has cells for its animals, and
# a border cell is split between polities the same way for both.
#
# `year_aware` is `cell_polity` itself, the support read at the driven year
# (.nbd_cell_polity() in the driver). Its `cell_area_frac` and `polity_frac`
# are the same value, the polity's share of the cell's measured land, which is
# the share the carbon support carries as `cell_area_frac`; so every consumer
# (.normalize_country_grid(), .sci_cell_crop_area()) reads the right share
# whichever column it looks for first. `constant` is the carbon path's fixed
# 2015 snapshot (.sci_read_country_grid()), which has no cell for any
# dissolved union -- read only when it is the one selected.
.nbd_placement_support <- function(
  mode,
  cell_polity,
  fixed = .sci_read_country_grid
) {
  mode <- rlang::arg_match0(mode, c("year_aware", "constant"))
  if (mode == "year_aware") {
    return(cell_polity)
  }
  fixed()
}

# Per-polycell cropland hectares from build_ag_land_support(), keyed on
# polity_code (#1811).
.nbd_cropland_ha <- function(ag_land_support) {
  .check_columns(
    ag_land_support,
    c("lon", "lat", "polity_code", "year", "land_use", "area_ha"),
    "ag_land_support"
  )
  lu <- ag_land_support$land_use
  keep <- !is.na(lu) & lu == "cropland"
  if (!any(keep)) {
    return(
      tibble::new_tibble(
        list(
          lon = ag_land_support$lon[0L],
          lat = ag_land_support$lat[0L],
          polity_code = ag_land_support$polity_code[0L],
          year = ag_land_support$year[0L],
          cropland_ha = ag_land_support$area_ha[0L]
        ),
        nrow = 0L
      ) |>
        whep_carry_access(ag_land_support)
    )
  }
  dt <- data.table::setDT(list(
    lon = ag_land_support$lon[keep],
    lat = ag_land_support$lat[keep],
    polity_code = ag_land_support$polity_code[keep],
    year = ag_land_support$year[keep],
    cropland_ha = ag_land_support$area_ha[keep]
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "year"),
    .SDcols = "cropland_ha"
  ]
  tibble::new_tibble(
    list(
      lon = agg[["lon"]],
      lat = agg[["lat"]],
      polity_code = agg[["polity_code"]],
      year = agg[["year"]],
      cropland_ha = agg[["cropland_ha"]]
    ),
    nrow = nrow(agg)
  ) |>
    whep_carry_access(ag_land_support)
}

# The crops table the NPP -> BNF -> residue chain descends from, keyed on
# polity_code (#1811).
.nbd_crops_table <- function(primary_prod, year) {
  yr <- .nbd_check_scalar_year(year)
  .sci_crop_prod_wide(primary_prod) |>
    dplyr::filter(.data$year == !!yr) |>
    dplyr::mutate(sub_territory = as.character(.data$polity_code)) |>
    whep_carry_access(primary_prod)
}

# Spread national per-crop NPP onto cells via the crop allocation. When `npp`
# is keyed on polity_code and `allocation` comes from a legacy area_code
# cell_polity, resolve the allocation onto polity_code at the boundary so
# .n_grid_npp() pairs both tables in polity_code space (#1811).
.nbd_grid_npp <- function(npp, allocation) {
  if (
    .crop_alloc_has_identity(npp) &&
      !.crop_alloc_has_identity(allocation$weights)
  ) {
    allocation <- .n_allocation_to_polity(allocation)
  }
  .n_grid_npp(npp, allocation)
}

.nbd_distinct_year_polity <- function(df) {
  .check_columns(df, c("year", "polity_code"), "df")
  if (nrow(df) == 0L) {
    return(
      tibble::new_tibble(
        list(year = df$year[0L], polity_code = df$polity_code[0L]),
        nrow = 0L
      ) |>
        whep_carry_access(df)
    )
  }
  dt <- unique(data.table::setDT(list(
    year = df$year,
    polity_code = df$polity_code
  )))
  tibble::new_tibble(
    list(year = dt[["year"]], polity_code = dt[["polity_code"]]),
    nrow = nrow(dt)
  ) |>
    whep_carry_access(df)
}

.nbd_positive_cropland_keys <- function(cropland_ha) {
  .check_columns(
    cropland_ha,
    c("year", "polity_code", "cropland_ha"),
    "cropland_ha"
  )
  vals <- cropland_ha$cropland_ha
  keep <- is.finite(vals) & vals > 0
  if (!any(keep)) {
    return(
      tibble::new_tibble(
        list(
          year = cropland_ha$year[0L],
          polity_code = cropland_ha$polity_code[0L]
        ),
        nrow = 0L
      ) |>
        whep_carry_access(cropland_ha)
    )
  }
  dt <- unique(data.table::setDT(list(
    year = cropland_ha$year[keep],
    polity_code = cropland_ha$polity_code[keep]
  )))
  tibble::new_tibble(
    list(year = dt[["year"]], polity_code = dt[["polity_code"]]),
    nrow = nrow(dt)
  ) |>
    whep_carry_access(cropland_ha)
}

# Drop synthetic fertiliser for polities that lack crop shares or a positive
# cropland cell, keyed on (year, polity_code) (#1811).
.nbd_drop_uncelled_fert <- function(
  fertilizer,
  primary_prod,
  cropland_ha = NULL,
  action = "drop",
  coello_rates = NULL
) {
  if (is.null(fertilizer) || is.null(primary_prod)) {
    return(list(fertilizer = fertilizer, removed = NULL))
  }
  shares <- .n_synthetic_crop_shares(primary_prod, "coello", coello_rates)
  supported <- .nbd_distinct_year_polity(shares)
  if (!is.null(cropland_ha)) {
    crop_keys <- .nbd_positive_cropland_keys(cropland_ha)
    supported <- dplyr::semi_join(
      supported,
      crop_keys,
      by = c("year", "polity_code")
    ) |>
      whep_carry_access(supported, crop_keys)
  }
  res <- .n_drop_uncelled_fertilizer(fertilizer, supported, action)
  res$fertilizer <- whep_carry_access(
    res$fertilizer,
    fertilizer,
    primary_prod,
    cropland_ha,
    coello_rates,
    supported
  )
  res$removed <- whep_carry_access(
    res$removed,
    fertilizer,
    primary_prod,
    cropland_ha,
    coello_rates,
    supported
  )
  res
}

# Drop FAOSTAT applied manure for polities that lack crop shares or a positive
# cropland cell, keyed on (year, polity_code) (#1811).
.nbd_drop_uncelled_manure <- function(
  manure,
  primary_prod,
  cropland_ha,
  action = "drop"
) {
  if (is.null(manure) || is.null(primary_prod) || is.null(cropland_ha)) {
    return(list(manure = manure, removed = NULL))
  }
  crop_keys <- .nbd_positive_cropland_keys(cropland_ha)
  supported <- .n_crop_area_shares(primary_prod) |>
    .nbd_distinct_year_polity() |>
    dplyr::semi_join(crop_keys, by = c("year", "polity_code")) |>
    whep_carry_access(primary_prod, crop_keys)
  res <- .n_drop_uncelled_manure(manure, supported, action)
  res$manure <- whep_carry_access(
    res$manure,
    manure,
    primary_prod,
    cropland_ha,
    supported
  )
  res$removed <- whep_carry_access(
    res$removed,
    manure,
    primary_prod,
    cropland_ha,
    supported
  )
  res
}

# Build the crop allocation from an already-built gridded crop layer
# (regime_areas from .sci_engine_crops()) so the driver runs the crop engine
# once instead of three times (#1832).
.nbd_alloc_from_layer <- function(
  years,
  cell_polity,
  regime_areas,
  fodder_patterns = NULL
) {
  if (is.null(years) || length(years) == 0L) {
    cli::cli_abort(
      "Crop allocation requires finite, nonmissing whole numeric years
       representable as R integers; character years are not accepted.",
      class = "whep_crop_allocation_year"
    )
  }
  .crop_alloc_check_years(years)
  if (is.null(regime_areas)) {
    cli::cli_abort(
      "{.arg regime_areas} is required to build the crop allocation."
    )
  }
  support <- .normalize_carbon_support(cell_polity, "cell_polity")
  fodder <- fodder_patterns %||% .sci_read_fodder_patterns()
  parts <- lapply(sort(unique(as.integer(years))), \(yr) {
    .crop_allocation_year(yr, support, NULL, fodder, regime_areas)
  })
  weights <- dplyr::bind_rows(lapply(parts, \(p) p$weights)) |>
    whep_carry_access(parts, cell_polity, regime_areas, fodder)
  fallback <- dplyr::bind_rows(lapply(parts, \(p) p$fallback)) |>
    whep_carry_access(parts, cell_polity, regime_areas, fodder)
  list(
    weights = weights,
    fallback = fallback,
    share = .crop_allocation_share(support)
  ) |>
    .crop_allocation_check(years, supplied = FALSE)
}

# Assemble the `data` list passed to build_nitrogen_balance(), forwarding the
# already-built `regime_areas` (to both the regime split and the loss drivers),
# `regime_production` (to the regime split), and optional Meisinger
# `initial_retained_pool` so neither reruns upstream builders (#1832, #1532).
.nbd_balance_data <- function(
  nbd_data,
  n_inputs,
  regime_areas = NULL,
  regime_production = NULL,
  initial_retained_pool = NULL,
  regime_ratio = NULL
) {
  out <- nbd_data
  out$n_inputs <- n_inputs
  if (!is.null(regime_areas)) {
    out$regime_areas <- regime_areas
    driver_inputs <- out$n_loss_driver_inputs %||% list()
    driver_inputs$regime_areas <- regime_areas
    out$n_loss_driver_inputs <- driver_inputs
  }
  if (!is.null(regime_production)) {
    out$regime_production <- .nbd_strip_cb_extracts(regime_production)
  }
  if (!is.null(initial_retained_pool)) {
    out$initial_retained_pool <- initial_retained_pool
  }
  if (!is.null(regime_ratio)) {
    out$regime_ratio <- regime_ratio
  }
  out
}

# Resolve WHEP_NBD_SHARED_RATIO for inst/scripts/run_nitrogen_balance.R.
# Defaults to "separate" so existing runs stay bit-for-bit unchanged (#1537).
.nbd_regime_ratio_policy <- function(
  env = Sys.getenv("WHEP_NBD_SHARED_RATIO", "")
) {
  raw <- .nbd_env_scalar(env, "WHEP_NBD_SHARED_RATIO")
  policy <- if (nzchar(raw)) raw else "separate"
  rlang::arg_match0(
    policy,
    c("separate", "shared_from_carbon"),
    arg_nm = "WHEP_NBD_SHARED_RATIO"
  )
}

# Resolve WHEP_NBD_PRE1961_SYNTH for inst/scripts/run_nitrogen_balance.R.
# Defaults to "none" so pre-1961 runs keep the current loud whep_absent_input
# abort unless explicitly opted into Smil (2001) backcasting (#1827, Policy 18).
.nbd_pre1961_synth_policy <- function(
  env = Sys.getenv("WHEP_NBD_PRE1961_SYNTH", "")
) {
  raw <- .nbd_env_scalar(env, "WHEP_NBD_PRE1961_SYNTH")
  policy <- if (nzchar(raw)) raw else "none"
  rlang::arg_match0(
    policy,
    c("none", "smil_2001"),
    arg_nm = "WHEP_NBD_PRE1961_SYNTH"
  )
}

# Resolve WHEP_NBD_PRE1950_POP for inst/scripts/run_nitrogen_balance.R.
# Defaults to "wpp" so pre-1950 runs keep the current loud
# whep_total_population_uncovered abort unless explicitly opted into
# read_population() ("historical_panel") (#1827, Policy 18).
.nbd_pre1950_pop_policy <- function(
  env = Sys.getenv("WHEP_NBD_PRE1950_POP", "")
) {
  raw <- .nbd_env_scalar(env, "WHEP_NBD_PRE1950_POP")
  policy <- if (nzchar(raw)) raw else "wpp"
  rlang::arg_match0(
    policy,
    c("wpp", "historical_panel"),
    arg_nm = "WHEP_NBD_PRE1950_POP"
  )
}

# Load national synthetic fertiliser for one driven year (#1827). Under "none"
# (default) or for years >= 1961, filters the raw FAOSTAT pin identically to
# legacy runs. Under "smil_2001" for years < 1961, delegates to
# backcast_synthetic_n_smil() (1913-1960 backcast; <1913 zero pre-Haber-Bosch).
.nbd_driver_fertilizer <- function(
  year,
  pre1961_synth = c("none", "smil_2001"),
  raw = NULL,
  smil_global = NULL
) {
  pre1961_synth <- rlang::arg_match(pre1961_synth)
  yr <- .nbd_check_scalar_year(year)
  fert_raw <- raw %||% whep_read_file("faostat-fertilizer-nutrients")
  if (identical(pre1961_synth, "none") || yr >= 1961L) {
    return(
      .nbd_clean_tibble(fert_raw) |>
        dplyr::filter(as.integer(.data$Year) == !!yr)
    )
  }
  backcast_synthetic_n_smil(
    faostat_synth = fert_raw,
    years = yr,
    smil_global = smil_global
  ) |>
    .nbd_clean_tibble()
}

# Translate a legitimately zero pre-Haber-Bosch (<1913) synthetic N table into
# NULL for build_n_inputs() only under opt-in "smil_2001", so build_n_inputs()
# does not abort with whep_absent_input on zero pre-1913 synthetic N while
# keeping every post-1912 or "none" absence a loud abort (#1827).
.nbd_fertilizer_for_balance <- function(
  fertilizer,
  pre1961_synth = c("none", "smil_2001"),
  year
) {
  pre1961_synth <- rlang::arg_match(pre1961_synth)
  yr <- .nbd_check_scalar_year(year)
  is_pre_hb <- identical(pre1961_synth, "smil_2001") &&
    yr < .snb_first_smil_year() &&
    is.data.frame(fertilizer) &&
    rlang::has_name(fertilizer, "method_synthetic_n") &&
    rlang::has_name(fertilizer, "synthetic_n_t") &&
    nrow(fertilizer) > 0L &&
    is.numeric(fertilizer$synthetic_n_t) &&
    isTRUE(all(fertilizer$method_synthetic_n == "zero_pre_haber_bosch")) &&
    isTRUE(all(fertilizer$synthetic_n_t == 0))
  if (!is_pre_hb) {
    return(fertilizer)
  }
  cli::cli_inform(c(
    i = "Year {yr} precedes industrial Haber-Bosch synthesis (1913);
         synthetic N input is zero ({.val zero_pre_haber_bosch})."
  ))
  NULL
}

# Area codes carrying positive national production or synthetic nitrogen in
# the driven year. Handles both raw FAOSTAT fertilizer and polity-keyed
# backcast_synthetic_n_smil() output (#1827).
.nbd_reporting_areas <- function(primary_prod, fertilizer) {
  produced <- .nbd_positive_prod_areas(primary_prod)
  fertilised <- .nbd_positive_fert_areas(fertilizer)
  sort(unique(as.integer(stats::na.omit(c(produced, fertilised)))))
}

.nbd_positive_prod_areas <- function(primary_prod) {
  if (is.null(primary_prod) || nrow(primary_prod) == 0L) {
    return(integer())
  }
  val <- primary_prod$value
  pos <- is.finite(val) & val > 0
  if (!any(pos)) {
    return(integer())
  }
  if (rlang::has_name(primary_prod, "area_code")) {
    return(as.integer(primary_prod$area_code[pos]))
  }
  if (rlang::has_name(primary_prod, "polity_code")) {
    return(.nbd_polity_to_area_codes(unique(primary_prod$polity_code[pos])))
  }
  integer()
}

.nbd_positive_fert_areas <- function(fertilizer) {
  if (is.null(fertilizer) || nrow(fertilizer) == 0L) {
    return(integer())
  }
  is_polity_fert <- rlang::has_name(fertilizer, "polity_code") &&
    !rlang::has_name(fertilizer, "Area Code")
  if (is_polity_fert) {
    pos_pol <- .synthetic_n_polity(fertilizer) |>
      dplyr::filter(
        is.finite(.data$synthetic_n_t),
        .data$synthetic_n_t > 0
      ) |>
      dplyr::pull("polity_code") |>
      unique()
    return(.nbd_polity_to_area_codes(pos_pol))
  }
  .synthetic_n_country(fertilizer) |>
    dplyr::filter(
      is.finite(.data$synthetic_n_t),
      .data$synthetic_n_t > 0
    ) |>
    dplyr::pull("area_code") |>
    as.integer()
}

.nbd_polity_to_area_codes <- function(polity_codes) {
  pol <- as.character(polity_codes)
  pol <- pol[!is.na(pol) & nzchar(pol)]
  if (length(pol) == 0L) {
    return(integer())
  }
  cw <- whep::polity_area_crosswalk
  idx <- match(pol, as.character(cw$polity_code), incomparables = NA_character_)
  as.integer(stats::na.omit(unique(cw$polity_area_code[idx])))
}

# Build gridded total population for one driven year with the configured
# pre-1950 population policy (#1827).
.nbd_build_total_population <- function(
  year,
  cell_polity,
  pop_source = c("wpp", "historical_panel"),
  uncovered_polities = c("warn", "abort"),
  data = list(),
  hyde_dir = NULL
) {
  pop_source <- rlang::arg_match(pop_source)
  uncovered_polities <- rlang::arg_match(uncovered_polities)
  pop_data <- data
  pop_data$cell_polity <- cell_polity
  build_total_population_grid(
    years = as.integer(year),
    hyde_dir = hyde_dir,
    data = pop_data,
    pop_source = pop_source,
    uncovered_polities = uncovered_polities
  )
}

# Resolve WHEP_NBD_UNCOVERED_RATIO for inst/scripts/run_nitrogen_balance.R.
# Defaults to "area_split" so uncovered cells keep the legacy fallback unless
# explicitly hardened to "abort" (#1537).
.nbd_uncovered_ratio_policy <- function(
  env = Sys.getenv("WHEP_NBD_UNCOVERED_RATIO", "")
) {
  raw <- .nbd_env_scalar(env, "WHEP_NBD_UNCOVERED_RATIO")
  policy <- if (nzchar(raw)) raw else "area_split"
  rlang::arg_match0(
    policy,
    c("area_split", "abort"),
    arg_nm = "WHEP_NBD_UNCOVERED_RATIO"
  )
}

# Build one canonical regime_ratio table per year on the carbon chain's
# crop-cell support using a single shared ratio cache so both
# build_carbon_balance() and build_nitrogen_balance() read identical ratios
# under `regime_ratio_policy = "shared_from_carbon"` (#1537).
.nbd_build_shared_regime_ratio <- function(
  years,
  country_grid = NULL,
  ratio_data = NULL,
  engine_inputs = NULL
) {
  yrs <- .nbd_parse_years(years)
  grid <- country_grid %||% .sci_read_country_grid(geographic_key = "polity")
  r_data <- ratio_data %||% list(cache = new.env(parent = emptyenv()))
  if (is.null(r_data$cache)) {
    r_data$cache <- new.env(parent = emptyenv())
  }
  parts <- lapply(yrs, \(yr) {
    cells_yr <- .nbd_carbon_ratio_cells(
      yr,
      grid,
      engine_inputs = engine_inputs
    )
    if (nrow(cells_yr) == 0L) {
      return(whep_carry_access(.nbd_empty_regime_ratio(), cells_yr))
    }
    build_regime_yield_ratio(cells = cells_yr, data = r_data) |>
      whep_carry_access(cells_yr)
  })
  non_empty <- Filter(\(p) nrow(p) > 0L, parts)
  if (length(non_empty) == 0L) {
    return(
      .nbd_empty_regime_ratio() |>
        whep_carry_access(parts, grid, r_data, engine_inputs)
    )
  }
  dplyr::bind_rows(non_empty) |>
    whep_carry_access(parts, grid, r_data, engine_inputs)
}

.nbd_carbon_ratio_cells <- function(year, country_grid, engine_inputs = NULL) {
  crops <- if (is.null(engine_inputs)) {
    .sci_engine_crops(year, country_grid)
  } else {
    .sci_engine_crops(year, country_grid, engine_inputs)
  }
  if (is.null(crops) || nrow(crops) == 0L) {
    return(
      tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        polity_code = character(),
        item_prod_code = integer(),
        year = integer(),
        rainfed_ha = numeric(),
        irrigated_ha = numeric()
      ) |>
        whep_carry_access(crops, country_grid, engine_inputs)
    )
  }
  crops <- .cb_to_polity_only(crops)
  dt <- data.table::setDT(list(
    lon = round(as.numeric(crops$lon), 2),
    lat = round(as.numeric(crops$lat), 2),
    polity_code = as.character(crops$polity_code),
    item_prod_code = as.integer(crops$item_prod_code),
    year = as.integer(crops$year),
    rainfed_ha = as.numeric(crops$rainfed_ha),
    irrigated_ha = as.numeric(crops$irrigated_ha)
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat", "polity_code", "item_prod_code", "year"),
    .SDcols = c("rainfed_ha", "irrigated_ha")
  ]
  tot <- agg[["rainfed_ha"]] + agg[["irrigated_ha"]]
  keep <- !is.na(tot) & tot > 0
  tibble::new_tibble(
    list(
      lon = agg[["lon"]][keep],
      lat = agg[["lat"]][keep],
      polity_code = agg[["polity_code"]][keep],
      item_prod_code = agg[["item_prod_code"]][keep],
      year = agg[["year"]][keep],
      rainfed_ha = agg[["rainfed_ha"]][keep],
      irrigated_ha = agg[["irrigated_ha"]][keep]
    ),
    nrow = sum(keep)
  ) |>
    whep_carry_access(crops, country_grid, engine_inputs)
}

.nbd_empty_regime_ratio <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = integer(),
    year = integer(),
    ratio_unbounded = numeric()
  )
}

# Slice a shared regime_ratio table to one target year for
# build_nitrogen_balance(), returning NULL untouched and returning a
# single-year table without copying so identical() holds (#1537).
.nbd_slice_regime_ratio <- function(regime_ratio, year) {
  if (is.null(regime_ratio)) {
    return(NULL)
  }
  yr <- .nbd_check_scalar_year(year)
  if (
    !rlang::has_name(regime_ratio, "year") ||
      isTRUE(all(as.integer(regime_ratio$year) == yr))
  ) {
    return(regime_ratio)
  }
  dplyr::filter(
    regime_ratio,
    !is.na(.data$year) & as.integer(.data$year) == !!yr
  )
}

# Resolve WHEP_NBD_LEACHING for inst/scripts/run_nitrogen_balance.R. Defaults
# to "ipcc_fracleach" so default driver runs stay bit-for-bit unchanged (#1532).
.nbd_leaching_method <- function(env = Sys.getenv("WHEP_NBD_LEACHING", "")) {
  raw <- .nbd_env_scalar(env, "WHEP_NBD_LEACHING")
  method <- if (nzchar(raw)) raw else "ipcc_fracleach"
  rlang::arg_match0(
    method,
    c(
      "ipcc_fracleach",
      "meisinger_drainage",
      "fracleach_surplus",
      "image_gnm"
    ),
    arg_nm = "WHEP_NBD_LEACHING"
  )
}

# Retained-nitrate pool persistence for Meisinger year-partitioned marches
# (<root>/retained_n_pool/year_<YYYY>.parquet, #1532). Atomic write via .tmp +
# rename matches whep_n_balance_grid/ and carbon_march/.
.nbd_retained_pool_dir <- function(root) {
  file.path(root, "retained_n_pool")
}

.nbd_retained_pool_path <- function(root, year) {
  yr <- .nbd_check_scalar_year(year)
  file.path(
    .nbd_retained_pool_dir(root),
    paste0("year_", yr, ".parquet")
  )
}

.nbd_check_retained_pool <- function(pool, source) {
  if (!is.data.frame(pool) || !rlang::has_name(pool, "retained_profile_n_t")) {
    cli::cli_abort(
      "Retained nitrate pool from {source} must be a data frame carrying
       {.field retained_profile_n_t}.",
      class = "whep_nbd_retained_pool_invalid"
    )
  }
  vals <- pool$retained_profile_n_t
  if (!is.numeric(vals) || any(!is.finite(vals)) || any(vals < 0)) {
    cli::cli_abort(
      "{.field retained_profile_n_t} in retained nitrate pool from {source}
       must hold finite non-negative numeric values.",
      class = "whep_nbd_retained_pool_invalid"
    )
  }
  .nbd_clean_tibble(pool)
}

.nbd_write_retained_pool <- function(root, year, balance) {
  yr <- .nbd_check_scalar_year(year)
  pool <- .nbd_check_retained_pool(
    attr(balance, "retained_pool"),
    "build_nitrogen_balance()"
  )
  dest <- .nbd_retained_pool_path(root, yr)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(dest, ".tmp")
  arrow::write_parquet(pool, tmp)
  .nbd_march_install(tmp, dest)
  invisible(dest)
}

.nbd_read_retained_pool <- function(
  root,
  year,
  march_root = NULL,
  identity = NULL
) {
  yr <- .nbd_check_scalar_year(year)
  if (!is.null(march_root) && !is.null(identity)) {
    .nbd_march_read(march_root, identity)
  }
  prev_year <- yr - 1L
  path <- .nbd_retained_pool_path(root, prev_year)
  if (file.exists(path)) {
    src <- arrow::ReadableFile$create(path)
    on.exit(src$close(), add = TRUE)
    return(.nbd_check_retained_pool(arrow::read_parquet(src), path))
  }
  if (
    !is.null(march_root) &&
      !is.null(identity) &&
      .nbd_march_has_year(march_root, prev_year, identity)
  ) {
    cli::cli_abort(
      c(
        "Year {prev_year} is recorded in {.file {march_root}}, but its
         persisted Meisinger retained nitrate pool {.file {path}} is missing.",
        i = "Rebuild {prev_year} with {.envvar WHEP_NBD_MARCH_FORCE}=1 so year
             {yr} does not silently reset to steady state."
      ),
      class = "whep_nbd_retained_pool_missing"
    )
  }
  NULL
}

# Runtime paths pkgload::load_all(".") and inst/scripts/run_nitrogen_balance.R
# execute or load: R code, driver scripts, packaged datasets (`data/`), and
# bundled tables/manifests (`inst/extdata/`).
.nbd_whep_paths <- function() {
  c("R", "inst/scripts", "data", "inst/extdata")
}

# Commit and working-tree cleanliness of the WHEP checkout for the nitrogen
# balance march manifest. Uses `git status --porcelain --untracked-files=no`
# across `.nbd_whep_paths()` so both staged (`git add`) and unstaged
# modifications to code or package data mark `clean = FALSE`, and hashes both
# staged and unstaged diffs (including binary `.rda` files via `--binary`).
.nbd_whep_state <- function(repo = ".") {
  sha <- .sjr_git(repo, c("rev-parse", "HEAD"))
  if (
    !is.null(attr(sha, "status")) ||
      length(sha) != 1L ||
      !grepl("^[0-9a-f]{40}$", sha)
  ) {
    cli::cli_abort(
      "Cannot read the WHEP commit of {.file {repo}}; run from a git
       checkout.",
      class = "whep_sjr_no_sha"
    )
  }
  scope <- .nbd_whep_paths()
  status <- .sjr_git(
    repo,
    c("status", "--porcelain", "--untracked-files=no", "--", scope)
  )
  diff_cached <- .sjr_git(repo, c("diff", "--binary", "--cached", "--", scope))
  diff_work <- .sjr_git(repo, c("diff", "--binary", "--", scope))
  if (
    !is.null(attr(status, "status")) ||
      !is.null(attr(diff_cached, "status")) ||
      !is.null(attr(diff_work, "status"))
  ) {
    cli::cli_abort(
      "Cannot read the state of the WHEP tree at {.file {repo}}.",
      class = "whep_sjr_no_sha"
    )
  }
  clean <- length(status) == 0L
  list(
    sha = sha,
    clean = clean,
    dirty_paths = substring(status, 4L),
    diff_sha256 = if (clean) {
      NA_character_
    } else {
      .sjr_text_sha256(c(diff_cached, diff_work))
    }
  )
}

# Build the march identity for inst/scripts/run_nitrogen_balance.R from the
# driver's option set, without the retired placeholder_climate flag (#1813).
.nbd_driver_march_identity <- function(
  config,
  whep_state = .nbd_whep_state()
) {
  required <- c(
    "resolution",
    "loss_methods",
    "unsupported_fertilizer",
    "human_n_basis",
    "manure_method",
    "cell_support",
    "component_policy",
    "skip_heavy"
  )
  missing <- setdiff(required, names(config))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing driver march-identity option{?s}: {.val {missing}}."
    )
  }
  lm_req <- c("nh3", "n2o", "leaching", "regime")
  if (
    !is.list(config$loss_methods) ||
      length(setdiff(lm_req, names(config$loss_methods))) > 0L
  ) {
    lm_miss <- setdiff(lm_req, names(config$loss_methods))
    cli::cli_abort(
      "{.arg config$loss_methods} must be a list containing {.val {lm_req}}
       (missing: {.val {lm_miss}})."
    )
  }
  has_source <- !is.null(config$carbon_source)
  has_mode <- !is.null(config$carbon_mode)
  carbon_source <- if (has_source) {
    rlang::arg_match0(
      config$carbon_source,
      c("built", "prebuilt"),
      arg_nm = "carbon_source"
    )
  } else if (has_mode && identical(config$carbon_mode, "prebuilt")) {
    "prebuilt"
  } else {
    "built"
  }
  carbon_mode <- rlang::arg_match0(
    config$carbon_mode %||%
      if (carbon_source == "prebuilt") "prebuilt" else "continuous",
    c("continuous", "rolling_30yr", "prebuilt"),
    arg_nm = "carbon_mode"
  )
  if (
    (carbon_source == "prebuilt" && carbon_mode != "prebuilt") ||
      (carbon_source == "built" && carbon_mode == "prebuilt")
  ) {
    cli::cli_abort(
      "{.arg carbon_source} ({.val {carbon_source}}) conflicts with
       {.arg carbon_mode} ({.val {carbon_mode}})."
    )
  }
  carbon_spinup_start <- .nbd_parse_spinup_start(config$carbon_spinup_start)
  carbon_prebuilt_sha256 <- .nbd_prebuilt_sha256_option(config, carbon_source)
  regime_ratio_policy <- rlang::arg_match0(
    config$regime_ratio_policy %||% "separate",
    c("separate", "shared_from_carbon"),
    arg_nm = "regime_ratio_policy"
  )
  uncovered_ratio <- rlang::arg_match0(
    config$uncovered_ratio %||% "area_split",
    c("area_split", "abort"),
    arg_nm = "uncovered_ratio"
  )
  pre1961_synth <- rlang::arg_match0(
    config$pre1961_synth %||% "none",
    c("none", "smil_2001"),
    arg_nm = "pre1961_synth"
  )
  pre1950_pop <- rlang::arg_match0(
    config$pre1950_pop %||% "wpp",
    c("wpp", "historical_panel"),
    arg_nm = "pre1950_pop"
  )
  .nbd_march_identity(
    whep_state,
    list(
      resolution = config$resolution,
      regime = config$loss_methods$regime,
      loss_methods = config$loss_methods[c("nh3", "n2o", "leaching")],
      unsupported_fertilizer = config$unsupported_fertilizer,
      human_n_basis = config$human_n_basis,
      manure_method = config$manure_method,
      cell_support = config$cell_support,
      component_policy = config$component_policy,
      skip_heavy = config$skip_heavy,
      carbon_source = carbon_source,
      carbon_mode = carbon_mode,
      carbon_spinup_start = carbon_spinup_start,
      carbon_prebuilt_sha256 = carbon_prebuilt_sha256,
      regime_ratio_policy = regime_ratio_policy,
      uncovered_ratio = uncovered_ratio,
      pre1961_synth = pre1961_synth,
      pre1950_pop = pre1950_pop
    )
  )
}

.nbd_prebuilt_sha256_option <- function(config, carbon_source) {
  path_raw <- config$carbon_path
  has_path <- !is.null(path_raw) &&
    length(path_raw) > 0L &&
    !(length(path_raw) == 1L &&
      (is.na(path_raw) || !nzchar(trimws(as.character(path_raw)))))
  sha_raw <- config$carbon_prebuilt_sha256
  has_sha <- !is.null(sha_raw) &&
    !(length(sha_raw) == 1L && is.na(sha_raw))
  if (carbon_source == "built") {
    if (has_path || has_sha) {
      cli::cli_abort(
        "{.arg carbon_source} = {.val built} conflicts with
         {.arg carbon_path} or {.arg carbon_prebuilt_sha256}."
      )
    }
    return(NA_character_)
  }
  if (!has_path && !has_sha) {
    .nbd_prebuilt_abort(
      "{.arg carbon_source} = {.val prebuilt} requires {.arg carbon_path} or
       {.arg carbon_prebuilt_sha256} in the march identity."
    )
  }
  if (has_sha) {
    .nbd_validate_prebuilt_sha(sha_raw)
  }
  if (has_path) {
    if (!is.character(path_raw) || length(path_raw) != 1L) {
      .nbd_prebuilt_abort(
        "{.arg carbon_path} must be a single non-empty string."
      )
    }
    computed <- .nbd_prebuilt_carbon_sha256(trimws(path_raw))
    if (has_sha && !identical(computed, sha_raw)) {
      .nbd_prebuilt_abort(
        "Supplied {.arg carbon_prebuilt_sha256} does not match
         {.file {path_raw}}."
      )
    }
    return(computed)
  }
  sha_raw
}

.nbd_validate_prebuilt_sha <- function(value) {
  ok <- is.character(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    grepl("^([0-9a-f]{64}|per_year)$", value)
  if (!ok) {
    .nbd_prebuilt_abort(
      "{.arg carbon_prebuilt_sha256} must be a 64-character hex SHA-256 or
       {.val per_year}, not {.val {value}}."
    )
  }
  invisible(value)
}

# Check whether `year` is already written under `root`, including per-year
# prebuilt carbon content checksums when `carbon_path` is a yearly directory
# (#1863).
.nbd_driver_march_has_year <- function(
  root,
  year,
  identity,
  carbon_path = NULL
) {
  yr <- as.integer(year)
  has <- .nbd_march_has_year(root, yr, identity)
  if (
    has &&
      identical(identity$options$loss_methods$leaching, "meisinger_drainage")
  ) {
    has <- file.exists(.nbd_retained_pool_path(root, yr))
  }
  if (!identical(identity$options$carbon_prebuilt_sha256, "per_year")) {
    return(has)
  }
  manifest <- .nbd_march_read(root, identity)
  if (is.null(manifest)) {
    return(FALSE)
  }
  .nbd_check_per_year_carbon(manifest, yr, carbon_path, root)
  has
}

.nbd_check_per_year_carbon <- function(manifest, year, carbon_path, root) {
  .nbd_prebuilt_check_path(carbon_path)
  written_years <- sort(unique(vapply(
    manifest$partitions,
    \(part) as.integer(part$year),
    integer(1L)
  )))
  lapply(written_years, \(wy) {
    .nbd_check_written_year_sha(manifest, wy, year, carbon_path, root)
  })
  invisible(TRUE)
}

.nbd_check_written_year_sha <- function(
  manifest,
  written_year,
  target_year,
  carbon_path,
  root
) {
  rec_sha <- .nbd_manifest_prebuilt_sha(manifest, written_year)
  resolved <- .nbd_prebuilt_resolve(carbon_path, year = written_year)
  if (length(resolved$files) == 0L) {
    if (identical(written_year, target_year)) {
      cli::cli_abort(
        c(
          "Year {written_year} in {.file {root}} has no matching pre-built
           carbon file in {.file {carbon_path}}.",
          i = "Choose another balance root, remove the old one, or set
               {.envvar WHEP_NBD_MARCH_FORCE}=1."
        ),
        class = "whep_nbd_march_incompatible"
      )
    }
    return(invisible(NULL))
  }
  cur_sha <- .nbd_prebuilt_carbon_sha256(carbon_path, year = written_year)
  if (is.na(rec_sha) || !identical(rec_sha, cur_sha)) {
    cli::cli_abort(
      c(
        "Year {written_year} in {.file {root}} was built from a different
         pre-built carbon table.",
        i = "Choose another balance root, remove the old one, or set
             {.envvar WHEP_NBD_MARCH_FORCE}=1."
      ),
      class = "whep_nbd_march_incompatible"
    )
  }
  invisible(NULL)
}

.nbd_prebuilt_carbon_detail <- function(path, year) {
  sha <- .nbd_prebuilt_carbon_sha256(path, year = year)
  paste0("carbon_source = prebuilt (", path, "; sha256=", sha, ")")
}

.nbd_manifest_prebuilt_sha <- function(manifest, year) {
  yr_report <- manifest$driver_report[[as.character(as.integer(year))]]
  if (is.null(yr_report) || is.null(yr_report$stages)) {
    return(NA_character_)
  }
  stages <- purrr::keep(yr_report$stages, \(st) {
    identical(st$input, "carbon_balance") && identical(st$status, "ok")
  })
  if (length(stages) == 0L) {
    return(NA_character_)
  }
  detail <- stages[[1L]]$detail
  if (!is.character(detail) || length(detail) != 1L || is.na(detail)) {
    return(NA_character_)
  }
  hit <- stringr::str_match(detail, "sha256=([0-9a-f]{64})")
  hit[1L, 2L]
}

.nbd_parse_spinup_start <- function(value) {
  if (
    is.null(value) ||
      (length(value) == 1L && is.na(value) && !is.nan(value))
  ) {
    return(NA_integer_)
  }
  ok <- is.numeric(value) &&
    length(value) == 1L &&
    is.finite(value) &&
    value == trunc(value) &&
    abs(value) <= .Machine$integer.max
  if (!ok) {
    cli::cli_abort(
      "{.arg carbon_spinup_start} must be a single integer or {.code NA}, not
       {.val {value}}."
    )
  }
  as.integer(value)
}

# Parse a CLI year specification into sorted unique integer years (#1826).
# Accepts a single year ("2010"), colon or hyphen ranges ("1961:2023",
# "1961-2023"), comma-separated lists ("1961,1990,2010"), combinations of
# those, or a numeric/integer vector of 4-digit calendar years.
.nbd_parse_years <- function(spec) {
  if (is.null(spec) || length(spec) == 0L) {
    .nbd_years_abort("Year specification must not be empty.")
  }
  if (is.numeric(spec)) {
    ok <- !anyNA(spec) &&
      all(is.finite(spec)) &&
      all(spec == trunc(spec)) &&
      all(spec >= 1000 & spec <= 9999)
    if (!ok) {
      .nbd_years_abort(
        "Year specification must contain 4-digit whole years, not
         {.val {spec}}."
      )
    }
    return(sort(unique(as.integer(spec))))
  }
  if (!is.character(spec) || length(spec) != 1L || is.na(spec)) {
    .nbd_years_abort(
      "Year specification must be a single string or integer vector."
    )
  }
  raw <- trimws(spec)
  if (!nzchar(raw)) {
    .nbd_years_abort("Year specification must not be empty.")
  }
  if (grepl("^,|,$|,,", gsub("\\s+", "", raw))) {
    .nbd_years_abort(
      "Invalid year specification {.val {spec}}: empty item in list."
    )
  }
  tokens <- trimws(strsplit(raw, ",", fixed = TRUE)[[1L]])
  parsed <- lapply(tokens, \(tok) .nbd_parse_year_token(tok, spec))
  sort(unique(as.integer(unlist(parsed, use.names = FALSE))))
}

.nbd_parse_year_token <- function(token, spec) {
  if (grepl("^[1-9][0-9]{3}$", token)) {
    return(as.integer(token))
  }
  if (grepl("^[1-9][0-9]{3}\\s*[:-]\\s*[1-9][0-9]{3}$", token)) {
    bounds <- as.integer(strsplit(token, "\\s*[:-]\\s*")[[1L]])
    if (bounds[[1L]] > bounds[[2L]]) {
      .nbd_years_abort(
        "Invalid year range {.val {token}} in {.val {spec}}: start year
         {.val {bounds[[1L]]}} is after end year {.val {bounds[[2L]]}}."
      )
    }
    return(seq.int(bounds[[1L]], bounds[[2L]]))
  }
  .nbd_years_abort(
    "Invalid year specification {.val {spec}}: cannot parse {.val {token}}.
     Expected a year ({.val 2010}), range ({.val 1961:2023} or
     {.val 1961-2023}), or comma-separated list ({.val 1961,1990,2010})."
  )
}

.nbd_years_abort <- function(
  message,
  ...,
  .envir = rlang::caller_env(),
  call = rlang::caller_env()
) {
  cli::cli_abort(
    message,
    ...,
    class = "whep_nbd_invalid_years",
    .envir = .envir,
    call = call
  )
}

# Plan the soil-carbon march(es) for `years` (#1826). Under "continuous"
# (default), one continuous march runs from `min(years) - spinup_years` through
# `max(years)`, matching `(y - spinup_years):y` for single-year runs while
# eliminating repeated 31-year spin-ups across multi-year series. Under
# "rolling_30yr", each target year runs its own `(y - spinup_years):y` window.
.nbd_carbon_march_plan <- function(
  years,
  spinup_years = 30L,
  mode = c("continuous", "rolling_30yr")
) {
  target_years <- .nbd_parse_years(years)
  mode <- rlang::arg_match(mode)
  ok_spinup <- is.numeric(spinup_years) &&
    length(spinup_years) == 1L &&
    !is.na(spinup_years) &&
    is.finite(spinup_years) &&
    spinup_years >= 0 &&
    spinup_years == trunc(spinup_years) &&
    spinup_years <= .Machine$integer.max
  if (!ok_spinup) {
    cli::cli_abort(
      "{.arg spinup_years} must be a non-negative integer, not
       {.val {spinup_years}}."
    )
  }
  spinup <- as.integer(spinup_years)
  if (mode == "continuous") {
    spinup_start <- min(target_years) - spinup
    march_years <- seq.int(spinup_start, max(target_years))
    runs <- list(list(march_years = march_years, target_years = target_years))
  } else {
    spinup_start <- NA_integer_
    march_years <- NULL
    runs <- lapply(target_years, \(yr) {
      list(march_years = seq.int(yr - spinup, yr), target_years = yr)
    })
  }
  list(
    mode = mode,
    target_years = target_years,
    spinup_years = spinup,
    spinup_start = spinup_start,
    march_years = march_years,
    runs = runs
  )
}

# Resolve WHEP_NBD_CARBON_MODE and WHEP_NBD_CARBON_BALANCE_PATH into one
# consistent configuration (#1826).
.nbd_resolve_carbon_config <- function(
  years,
  carbon_mode_env = "",
  carbon_path_env = "",
  spinup_years = 30L
) {
  target_years <- .nbd_parse_years(years)
  carbon_path <- .nbd_env_scalar(
    carbon_path_env,
    "WHEP_NBD_CARBON_BALANCE_PATH"
  )
  mode_raw <- .nbd_env_scalar(carbon_mode_env, "WHEP_NBD_CARBON_MODE")
  if (nzchar(carbon_path)) {
    if (nzchar(mode_raw) && !identical(mode_raw, "prebuilt")) {
      cli::cli_abort(
        "Cannot combine {.envvar WHEP_NBD_CARBON_BALANCE_PATH} with
         {.envvar WHEP_NBD_CARBON_MODE}={.val {mode_raw}}."
      )
    }
    return(list(
      carbon_source = "prebuilt",
      carbon_mode = "prebuilt",
      carbon_spinup_start = NA_integer_,
      carbon_path = carbon_path,
      plan = NULL
    ))
  }
  if (identical(mode_raw, "prebuilt")) {
    cli::cli_abort(
      "{.envvar WHEP_NBD_CARBON_MODE}={.val prebuilt} requires
       {.envvar WHEP_NBD_CARBON_BALANCE_PATH} to be set."
    )
  }
  mode <- rlang::arg_match0(
    if (nzchar(mode_raw)) mode_raw else "continuous",
    c("continuous", "rolling_30yr"),
    arg_nm = "WHEP_NBD_CARBON_MODE"
  )
  plan <- .nbd_carbon_march_plan(
    target_years,
    spinup_years = spinup_years,
    mode = mode
  )
  list(
    carbon_source = "built",
    carbon_mode = mode,
    carbon_spinup_start = plan$spinup_start,
    carbon_path = "",
    plan = plan
  )
}

.nbd_build_id_env <- new.env(parent = emptyenv())
.nbd_build_id_env$seq <- 0L

.nbd_carbon_build_id <- function() {
  .nbd_build_id_env$seq <- .nbd_build_id_env$seq + 1L
  stamp <- format(Sys.time(), tz = "UTC", "%Y%m%dT%H%M%OS6Z")
  .sjr_text_sha256(c(
    stamp,
    as.character(Sys.getpid()),
    as.character(.nbd_build_id_env$seq),
    tempfile("nbd_cb_")
  ))
}

.nbd_check_whep_state <- function(whep_state) {
  ok_sha <- is.list(whep_state) &&
    is.character(whep_state$sha) &&
    length(whep_state$sha) == 1L &&
    !is.na(whep_state$sha) &&
    nzchar(whep_state$sha)
  ok_clean <- is.list(whep_state) &&
    is.logical(whep_state$clean) &&
    length(whep_state$clean) == 1L &&
    !is.na(whep_state$clean)
  if (!ok_sha || !ok_clean) {
    cli::cli_abort(
      "{.arg whep_state} must be a list with non-empty {.field sha} and
       logical {.field clean}."
    )
  }
  invisible(whep_state)
}

.nbd_carbon_meta_expected <- function(
  resolution,
  spinup_start,
  method_grazing,
  whep_state,
  regime_ratio_policy = "separate",
  uncovered_ratio = "area_split"
) {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  .nbd_check_whep_state(whep_state)
  regime_ratio_policy <- rlang::arg_match0(
    regime_ratio_policy,
    c("separate", "shared_from_carbon"),
    arg_nm = "regime_ratio_policy"
  )
  uncovered_ratio <- rlang::arg_match0(
    uncovered_ratio,
    c("area_split", "abort"),
    arg_nm = "uncovered_ratio"
  )
  list(
    mode = "continuous",
    resolution = resolution,
    spinup_start = as.integer(spinup_start),
    method_grazing = method_grazing,
    regime_ratio_policy = regime_ratio_policy,
    uncovered_ratio = uncovered_ratio,
    whep_commit = whep_state$sha,
    whep_tree_clean = whep_state$clean,
    whep_diff_sha256 = whep_state$diff_sha256 %||% NA_character_
  )
}

.nbd_carbon_slice_path <- function(carbon_dir, year) {
  file.path(carbon_dir, paste0("year=", as.integer(year), ".parquet"))
}

.nbd_carbon_meta_path <- function(carbon_dir) {
  file.path(carbon_dir, "carbon_march_meta.json")
}

.nbd_check_carbon_meta <- function(carbon_dir, expected) {
  meta_path <- .nbd_carbon_meta_path(carbon_dir)
  if (!file.exists(meta_path)) {
    return(invisible(NULL))
  }
  rlang::check_installed("jsonlite", "to read carbon march cache metadata")
  stored <- jsonlite::read_json(meta_path, simplifyVector = FALSE)
  missing_keys <- setdiff(names(expected), names(stored))
  if (
    length(missing_keys) > 0L ||
      !identical(
        .nbd_march_json(stored[names(expected)]),
        .nbd_march_json(expected)
      )
  ) {
    cli::cli_abort(
      c(
        "Cached carbon march at {.file {carbon_dir}} was built with different
         parameters or WHEP code state (commit, tree state, spinup_start,
         resolution, or grazing method).",
        i = "Use a separate {.envvar WHEP_NBD_MARCH_ROOT}, remove
             {.file {carbon_dir}}, or set {.envvar WHEP_NBD_MARCH_FORCE}=1."
      ),
      class = "whep_nbd_carbon_cache_mismatch"
    )
  }
  invisible(stored)
}

.nbd_carbon_slice_build_id <- function(path) {
  src <- NULL
  on.exit(if (!is.null(src)) try(src$close(), silent = TRUE), add = TRUE)
  tryCatch(
    {
      src <- arrow::ReadableFile$create(path)
      rdr <- arrow::ParquetFileReader$create(src)
      rdr$GetSchema()$metadata$whep_carbon_build_id
    },
    error = function(e) NULL
  )
}

.nbd_carbon_slice_valid <- function(carbon_dir, year, stored) {
  path <- .nbd_carbon_slice_path(carbon_dir, year)
  if (!file.exists(path)) {
    return(FALSE)
  }
  yr_key <- as.character(as.integer(year))
  expected_sha <- stored$slice_sha256[[yr_key]]
  if (
    !is.character(expected_sha) ||
      length(expected_sha) != 1L ||
      !identical(unname(tools::sha256sum(path)), expected_sha)
  ) {
    return(FALSE)
  }
  identical(.nbd_carbon_slice_build_id(path), stored$build_id)
}

.nbd_carbon_cache_reusable <- function(stored, carbon_dir, target_years) {
  if (is.null(stored)) {
    return(FALSE)
  }
  build_id <- stored$build_id
  ok_bid <- is.character(build_id) &&
    length(build_id) == 1L &&
    !is.na(build_id) &&
    nzchar(build_id)
  if (!ok_bid) {
    return(FALSE)
  }
  stored_years <- suppressWarnings(as.integer(unlist(stored$years)))
  if (
    length(stored_years) == 0L ||
      anyNA(stored_years) ||
      !all(as.integer(target_years) %in% stored_years)
  ) {
    return(FALSE)
  }
  all(vapply(
    as.integer(target_years),
    \(yr) .nbd_carbon_slice_valid(carbon_dir, yr, stored),
    logical(1L)
  ))
}

.nbd_clear_carbon_cache <- function(carbon_dir) {
  if (!dir.exists(carbon_dir)) {
    return(invisible(NULL))
  }
  meta_path <- .nbd_carbon_meta_path(carbon_dir)
  if (file.exists(meta_path)) {
    unlink(meta_path)
  }
  stale <- list.files(
    carbon_dir,
    pattern = "^year=[0-9]{4}\\.parquet(\\.tmp)?$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  if (length(stale) > 0L) {
    unlink(stale)
  }
  invisible(NULL)
}

.nbd_write_carbon_meta <- function(carbon_dir, meta) {
  rlang::check_installed("jsonlite", "to write carbon march cache metadata")
  path <- .nbd_carbon_meta_path(carbon_dir)
  tmp <- paste0(path, ".tmp")
  jsonlite::write_json(
    meta,
    tmp,
    auto_unbox = TRUE,
    pretty = TRUE,
    digits = NA,
    null = "null",
    na = "null"
  )
  .nbd_march_install(tmp, path)
}

.nbd_invoke_carbon_builder <- function(
  resolution,
  years,
  method_grazing,
  output_dir = NULL,
  regime_ratio = NULL,
  uncovered_ratio = "area_split"
) {
  fmls <- names(formals(build_carbon_balance))
  args <- list(
    resolution = resolution,
    years = years,
    method_grazing = method_grazing
  )
  if (!is.null(output_dir) && ("output_dir" %in% fmls || "..." %in% fmls)) {
    args$output_dir <- output_dir
  }
  if (!is.null(regime_ratio) && ("data" %in% fmls || "..." %in% fmls)) {
    args$data <- list(regime_ratio = regime_ratio)
  }
  if (
    !identical(uncovered_ratio, "area_split") &&
      ("crop_groups" %in% fmls || "..." %in% fmls)
  ) {
    args$crop_groups <- list(uncovered_ratio = uncovered_ratio)
  }
  do.call(build_carbon_balance, args)
}

.nbd_extract_carbon_year <- function(cb_out, year, resolution = "grid") {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  yr <- .nbd_prebuilt_year(year)
  required <- .nbd_prebuilt_required_cols(resolution)
  tbl <- if (is.data.frame(cb_out)) {
    .nbd_prebuilt_check_cols(names(cb_out), required, "build_carbon_balance()")
    .nbd_clean_tibble(cb_out) |>
      dplyr::filter(.data$year == !!yr)
  } else if (is.character(cb_out) && length(cb_out) > 0L) {
    .nbd_prebuilt_read_parquet(
      cb_out,
      yr,
      required,
      path = dirname(cb_out[[1L]])
    )
  } else {
    cli::cli_abort(
      "Unexpected return type from {.fn build_carbon_balance}:
       {.obj_type_friendly {cb_out}}."
    )
  }
  if (nrow(tbl) == 0L) {
    cli::cli_abort(
      "Carbon balance contains no rows for target year {.val {yr}}.",
      class = "whep_nbd_carbon_missing_year"
    )
  }
  .nbd_clean_tibble(tbl)
}

.nbd_write_one_carbon_slice <- function(
  slice,
  yr,
  carbon_dir,
  build_id = NULL
) {
  if (nrow(slice) == 0L) {
    cli::cli_abort(
      "Carbon balance contains no rows for target year {.val {yr}}.",
      class = "whep_nbd_carbon_missing_year"
    )
  }
  dest <- .nbd_carbon_slice_path(carbon_dir, yr)
  tmp <- paste0(dest, ".tmp")
  out <- arrow::arrow_table(slice)
  if (!is.null(build_id)) {
    out$metadata <- c(out$metadata, list(whep_carbon_build_id = build_id))
  }
  arrow::write_parquet(out, tmp)
  .nbd_march_install(tmp, dest)
  unname(tools::sha256sum(dest))
}

.nbd_write_carbon_slices <- function(
  cb_out,
  target_years,
  carbon_dir,
  resolution,
  build_id = NULL
) {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  required <- .nbd_prebuilt_required_cols(resolution)
  if (is.data.frame(cb_out)) {
    .nbd_prebuilt_check_cols(names(cb_out), required, "build_carbon_balance()")
    cb_tbl <- .nbd_clean_tibble(cb_out)
    yr_idx <- split(seq_len(nrow(cb_tbl)), as.integer(cb_tbl$year))
    empty_slice <- cb_tbl[0L, , drop = FALSE]
    hashes <- vapply(
      target_years,
      \(yr) {
        rows <- yr_idx[[as.character(as.integer(yr))]]
        slice <- if (is.null(rows)) {
          empty_slice
        } else {
          cb_tbl[rows, , drop = FALSE]
        }
        .nbd_write_one_carbon_slice(slice, yr, carbon_dir, build_id = build_id)
      },
      character(1L)
    )
    rm(cb_tbl, yr_idx)
  } else if (is.character(cb_out) && length(cb_out) > 0L) {
    hashes <- vapply(
      target_years,
      \(yr) {
        slice <- .nbd_prebuilt_read_parquet(
          cb_out,
          yr,
          required,
          path = dirname(cb_out[[1L]])
        )
        .nbd_write_one_carbon_slice(slice, yr, carbon_dir, build_id = build_id)
      },
      character(1L)
    )
  } else {
    cli::cli_abort(
      "Unexpected return type from {.fn build_carbon_balance}:
       {.obj_type_friendly {cb_out}}."
    )
  }
  stats::setNames(as.list(hashes), as.character(as.integer(target_years)))
}

.nbd_check_carbon_dir_args <- function(carbon_dir, force) {
  ok_dir <- is.character(carbon_dir) &&
    length(carbon_dir) == 1L &&
    !is.na(carbon_dir) &&
    nzchar(carbon_dir)
  if (!ok_dir) {
    cli::cli_abort("{.arg carbon_dir} must be a non-empty directory path.")
  }
  if (!is.logical(force) || length(force) != 1L || is.na(force)) {
    cli::cli_abort("{.arg force} must be {.code TRUE} or {.code FALSE}.")
  }
  invisible(TRUE)
}

# Run one continuous soil-carbon march across `years` and persist per-year
# parquet slices in `carbon_dir` (`year=<Y>.parquet`) so resumed or multi-year
# runs read one year at a time without recomputing or holding all years in RAM
# (#1826, #1863).
.nbd_ensure_continuous_carbon <- function(
  years,
  carbon_dir,
  resolution = "grid",
  spinup_years = 30L,
  method_grazing = "lpjml",
  force = FALSE,
  whep_state = .nbd_whep_state(),
  regime_ratio = NULL,
  regime_ratio_policy = "separate",
  uncovered_ratio = "area_split"
) {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  .nbd_check_carbon_dir_args(carbon_dir, force)
  plan <- .nbd_carbon_march_plan(
    years,
    spinup_years = spinup_years,
    mode = "continuous"
  )
  slice_paths <- stats::setNames(
    .nbd_carbon_slice_path(carbon_dir, plan$target_years),
    as.character(plan$target_years)
  )
  expected <- .nbd_carbon_meta_expected(
    resolution = resolution,
    spinup_start = plan$spinup_start,
    method_grazing = method_grazing,
    whep_state = whep_state,
    regime_ratio_policy = regime_ratio_policy,
    uncovered_ratio = uncovered_ratio
  )
  if (
    identical(expected$regime_ratio_policy, "shared_from_carbon") &&
      is.null(regime_ratio)
  ) {
    cli::cli_abort(
      "{.code regime_ratio_policy = \"shared_from_carbon\"} requires a non-NULL
       {.arg regime_ratio} table.",
      class = "whep_nbd_shared_ratio_missing"
    )
  }
  if (!force) {
    stored <- .nbd_check_carbon_meta(carbon_dir, expected)
    if (.nbd_carbon_cache_reusable(stored, carbon_dir, plan$target_years)) {
      return(list(
        dir = carbon_dir,
        files = slice_paths,
        reused = TRUE,
        plan = plan
      ))
    }
  }
  dir.create(carbon_dir, recursive = TRUE, showWarnings = FALSE)
  if (force && file.exists(.nbd_carbon_meta_path(carbon_dir))) {
    unlink(.nbd_carbon_meta_path(carbon_dir))
  }
  blocks_dir <- tempfile("whep_nbd_cb_blocks_")
  on.exit(unlink(blocks_dir, recursive = TRUE), add = TRUE)
  cb_out <- .nbd_invoke_carbon_builder(
    resolution = resolution,
    years = plan$march_years,
    method_grazing = method_grazing,
    output_dir = blocks_dir,
    regime_ratio = regime_ratio,
    uncovered_ratio = uncovered_ratio
  )
  .nbd_clear_carbon_cache(carbon_dir)
  build_id <- .nbd_carbon_build_id()
  slice_sha256 <- .nbd_write_carbon_slices(
    cb_out,
    plan$target_years,
    carbon_dir,
    resolution,
    build_id = build_id
  )
  rm(cb_out)
  gc(verbose = FALSE)
  meta <- c(
    expected,
    list(
      years = I(as.integer(plan$target_years)),
      build_id = build_id,
      slice_sha256 = slice_sha256
    )
  )
  .nbd_write_carbon_meta(carbon_dir, meta)
  list(
    dir = carbon_dir,
    files = slice_paths,
    reused = FALSE,
    plan = plan
  )
}

.nbd_read_carbon_slice <- function(carbon_dir, year, resolution = "grid") {
  yr <- .nbd_prebuilt_year(year)
  .nbd_read_prebuilt_carbon(
    .nbd_carbon_slice_path(carbon_dir, yr),
    year = yr,
    resolution = resolution
  )
}

# Obtain one target year's carbon balance slice under the chosen mode (#1826).
.nbd_build_carbon_year <- function(
  year,
  mode = c("continuous", "rolling_30yr", "prebuilt"),
  resolution = "grid",
  spinup_years = 30L,
  carbon_dir = NULL,
  carbon_path = NULL,
  method_grazing = "lpjml",
  regime_ratio = NULL,
  uncovered_ratio = "area_split"
) {
  mode <- rlang::arg_match(mode)
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  yr <- .nbd_prebuilt_year(year)
  if (mode == "prebuilt") {
    return(.nbd_read_prebuilt_carbon(
      carbon_path,
      year = yr,
      resolution = resolution
    ))
  }
  if (mode == "continuous") {
    ok_dir <- is.character(carbon_dir) &&
      length(carbon_dir) == 1L &&
      !is.na(carbon_dir) &&
      nzchar(carbon_dir)
    if (!ok_dir) {
      cli::cli_abort(
        "{.arg carbon_dir} is required when {.arg mode} is {.val continuous}."
      )
    }
    return(.nbd_read_carbon_slice(carbon_dir, yr, resolution = resolution))
  }
  plan <- .nbd_carbon_march_plan(
    yr,
    spinup_years = spinup_years,
    mode = "rolling_30yr"
  )
  blocks_dir <- tempfile("whep_nbd_cb_roll_")
  on.exit(unlink(blocks_dir, recursive = TRUE), add = TRUE)
  cb_out <- .nbd_invoke_carbon_builder(
    resolution = resolution,
    years = plan$runs[[1L]]$march_years,
    method_grazing = method_grazing,
    output_dir = blocks_dir,
    regime_ratio = regime_ratio,
    uncovered_ratio = uncovered_ratio
  )
  .nbd_extract_carbon_year(cb_out, yr, resolution = resolution)
}

# Resolve per-year WHEP_NBD_OUT path for single-year and multi-year runs.
.nbd_out_path_for_year <- function(out_path, year, multi_year = FALSE) {
  if (
    !is.character(out_path) ||
      length(out_path) != 1L ||
      is.na(out_path) ||
      !nzchar(out_path)
  ) {
    return("")
  }
  if (!isTRUE(multi_year)) {
    return(out_path)
  }
  yr <- as.character(as.integer(year))
  if (grepl("\\{year\\}", out_path)) {
    return(gsub("\\{year\\}", yr, out_path))
  }
  if (grepl("\\.rds$", out_path, ignore.case = TRUE)) {
    return(sub(
      "(\\.rds)$",
      paste0("_", yr, "\\1"),
      out_path,
      ignore.case = TRUE
    ))
  }
  file.path(out_path, paste0("nitrogen_balance_", yr, ".rds"))
}

# Read and validate a pre-built carbon balance table for one year (Option 2 of
# #1826). Accepts a single .rds or .parquet file, or a directory of per-year or
# block-partitioned .parquet / .rds files (including Hive year=<Y>/ layouts).
.nbd_read_prebuilt_carbon <- function(path, year, resolution = "grid") {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  year <- .nbd_prebuilt_year(year)
  resolved <- .nbd_prebuilt_resolve(path, year = year)
  required <- .nbd_prebuilt_required_cols(resolution)
  if (length(resolved$files) == 0L) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} contains no rows for year
       {.val {year}}."
    )
  }
  tbl <- if (resolved$format == "parquet") {
    .nbd_prebuilt_read_parquet(
      resolved$files,
      year,
      required,
      path = path,
      hive_year = if (resolved$hive) year else NULL
    )
  } else {
    parts <- lapply(
      resolved$files,
      \(f) .nbd_prebuilt_read_rds(f, year, required)
    )
    dplyr::bind_rows(parts) |>
      whep_carry_access(parts)
  }
  if (nrow(tbl) == 0L) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} contains no rows for year
       {.val {year}}."
    )
  }
  .nbd_clean_tibble(tbl)
}

# Resolve a pre-built carbon path into its file set and layout, shared by both
# reading and content hashing (#1863).
.nbd_prebuilt_resolve <- function(path, year = NULL) {
  .nbd_prebuilt_check_path(path)
  if (!dir.exists(path)) {
    fmt <- if (grepl("\\.parquet$", path, ignore.case = TRUE)) {
      "parquet"
    } else if (grepl("\\.rds$", path, ignore.case = TRUE)) {
      "rds"
    } else {
      .nbd_prebuilt_abort(
        "Unsupported pre-built carbon balance format: {.file {path}}. Expected
         a {.val .rds} file, a {.val .parquet} file, or a directory."
      )
    }
    return(list(
      kind = "file",
      format = fmt,
      per_year = FALSE,
      hive = FALSE,
      files = path,
      rel = basename(path)
    ))
  }
  pq_rel <- sort(list.files(
    path,
    pattern = "\\.parquet$",
    recursive = TRUE,
    full.names = FALSE,
    ignore.case = TRUE
  ))
  if (length(pq_rel) > 0L) {
    return(.nbd_prebuilt_resolve_pq(path, pq_rel, year))
  }
  rds_rel <- sort(list.files(
    path,
    pattern = "\\.rds$",
    recursive = TRUE,
    full.names = FALSE,
    ignore.case = TRUE
  ))
  if (length(rds_rel) > 0L) {
    return(.nbd_prebuilt_resolve_rds(path, rds_rel, year))
  }
  .nbd_prebuilt_abort(
    "Pre-built carbon balance directory {.file {path}} contains no
     {.val .parquet} or {.val .rds} files."
  )
}

.nbd_prebuilt_resolve_pq <- function(path, pq_rel, year = NULL) {
  if (all(grepl("(^|/)year=[0-9]{4}(/|$)", pq_rel))) {
    rel <- if (is.null(year)) {
      pq_rel
    } else {
      pq_rel[grepl(paste0("(^|/)year=", year, "(/|$)"), pq_rel)]
    }
    return(list(
      kind = "dir",
      format = "parquet",
      per_year = TRUE,
      hive = TRUE,
      files = file.path(path, rel),
      rel = rel
    ))
  }
  if (all(grepl("(^|/)year=[0-9]{4}\\.parquet$", pq_rel, ignore.case = TRUE))) {
    rel <- if (is.null(year)) {
      pq_rel
    } else {
      pq_rel[grepl(
        paste0("(^|/)year=", year, "\\.parquet$"),
        pq_rel,
        ignore.case = TRUE
      )]
    }
    return(list(
      kind = "dir",
      format = "parquet",
      per_year = TRUE,
      hive = FALSE,
      files = file.path(path, rel),
      rel = rel
    ))
  }
  list(
    kind = "dir",
    format = "parquet",
    per_year = FALSE,
    hive = FALSE,
    files = file.path(path, pq_rel),
    rel = pq_rel
  )
}

.nbd_prebuilt_resolve_rds <- function(path, rds_rel, year = NULL) {
  explicit_year <- all(grepl(
    "(^|/)year=[0-9]{4}(/|\\.rds$)",
    rds_rel,
    ignore.case = TRUE
  ))
  hits <- regmatches(
    rds_rel,
    gregexpr("(?<![0-9])(1[0-9]{3}|2[0-9]{3})(?![0-9])", rds_rel, perl = TRUE)
  )
  multi_year_named <- length(rds_rel) > 1L &&
    all(lengths(hits) == 1L) &&
    length(unique(unlist(hits))) > 1L
  per_year <- explicit_year || multi_year_named
  rel <- if (!per_year || is.null(year)) {
    rds_rel
  } else if (explicit_year) {
    rds_rel[grepl(
      paste0("(^|/)year=", year, "(/|\\.rds$)"),
      rds_rel,
      ignore.case = TRUE
    )]
  } else {
    rds_rel[grepl(paste0("(^|[^0-9])", year, "([^0-9]|$)"), rds_rel)]
  }
  list(
    kind = "dir",
    format = "rds",
    per_year = per_year,
    hive = FALSE,
    files = file.path(path, rel),
    rel = rel
  )
}

# Content SHA-256 of a pre-built carbon table. Returns "per_year" for a
# year-partitioned directory when `year` is NULL so the root manifest stays
# invariant as new years are added while per-year checks hash each driven year.
.nbd_prebuilt_carbon_sha256 <- function(path, year = NULL) {
  yr <- if (is.null(year)) NULL else .nbd_prebuilt_year(year)
  resolved <- .nbd_prebuilt_resolve(path, year = yr)
  if (is.null(yr) && isTRUE(resolved$per_year)) {
    return("per_year")
  }
  if (length(resolved$files) == 0L) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} contains no files for year
       {.val {yr}}."
    )
  }
  if (length(resolved$files) == 1L) {
    return(unname(tools::sha256sum(resolved$files[[1L]])))
  }
  hashes <- unname(tools::sha256sum(resolved$files))
  .sjr_text_sha256(paste(resolved$rel, hashes, sep = ":"))
}

.nbd_prebuilt_abort <- function(
  message,
  ...,
  .envir = rlang::caller_env(),
  call = rlang::caller_env()
) {
  cli::cli_abort(
    message,
    ...,
    class = "whep_nbd_prebuilt_carbon",
    .envir = .envir,
    call = call
  )
}

.nbd_prebuilt_year <- function(year) {
  yr <- .nbd_scalar_int_year(year)
  if (is.na(yr)) {
    .nbd_prebuilt_abort(
      "{.arg year} must be a single valid integer, not {.val {year}}."
    )
  }
  yr
}

.nbd_prebuilt_check_path <- function(path) {
  if (
    !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)
  ) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance path must be a non-empty string."
    )
  }
  if (!file.exists(path) && !dir.exists(path)) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance path does not exist: {.file {path}}."
    )
  }
  invisible(path)
}

.nbd_prebuilt_required_cols <- function(resolution) {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  base <- c("polity_code", "year", "land_use", "son_change_kgn_ha", "area_ha")
  if (resolution == "grid") {
    c("lon", "lat", base)
  } else {
    base
  }
}

.nbd_prebuilt_check_cols <- function(cols, required, path) {
  missing <- setdiff(required, cols)
  if (length(missing) > 0L) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} is missing required
       column{?s}: {.val {missing}}."
    )
  }
  invisible(cols)
}

.nbd_prebuilt_read_parquet <- function(
  files,
  year,
  required,
  path = files[[1L]],
  hive_year = NULL
) {
  ds <- arrow::open_dataset(files, format = "parquet")
  cols <- names(ds)
  if (!is.null(hive_year) && !("year" %in% cols)) {
    .nbd_prebuilt_check_cols(c(cols, "year"), required, path)
    return(
      ds |>
        dplyr::collect() |>
        tibble::as_tibble() |>
        dplyr::mutate(year = as.integer(hive_year))
    )
  }
  .nbd_prebuilt_check_cols(cols, required, path)
  ds |>
    dplyr::filter(.data$year == !!year) |>
    dplyr::collect() |>
    tibble::as_tibble()
}

.nbd_prebuilt_read_rds <- function(path, year, required) {
  obj <- readRDS(path)
  if (!is.data.frame(obj)) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} must be a data frame, not
       {.obj_type_friendly {obj}}."
    )
  }
  .nbd_prebuilt_check_cols(names(obj), required, path)
  .nbd_clean_tibble(obj) |>
    dplyr::filter(.data$year == !!year)
}

# Run `fn` with `args` in-process (`isolate = FALSE`) or in a fresh callr
# subprocess (`isolate = TRUE`) so transient allocator pools (~19 GB from
# primary production / wide CBS builds, #777) return to the OS when the child
# exits.
.nbd_run_isolated <- function(fn, args = list(), isolate = FALSE) {
  if (!is.function(fn)) {
    cli::cli_abort("{.arg fn} must be a function.")
  }
  if (!is.list(args)) {
    cli::cli_abort("{.arg args} must be a list.")
  }
  if (!is.logical(isolate) || length(isolate) != 1L || is.na(isolate)) {
    cli::cli_abort("{.arg isolate} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!isolate) {
    return(do.call(fn, args))
  }
  if (!.nbd_has_callr()) {
    cli::cli_abort(
      c(
        "Package {.pkg callr} is required when {.arg isolate} is {.code TRUE}.",
        i = "Install {.pkg callr} or unset {.envvar WHEP_NBD_ISOLATE_BUILD} to
             run in-process."
      ),
      class = "whep_nbd_callr_required"
    )
  }
  payload_path <- tempfile(pattern = "whep_nbd_", fileext = ".rds")
  on.exit(unlink(payload_path), add = TRUE)
  saveRDS(list(fn = fn, args = args), payload_path)
  dev_path <- if (.nbd_needs_whep_dev(fn)) .nbd_whep_dev_path() else NULL
  tryCatch(
    callr::r(
      .nbd_run_isolated_child,
      args = list(payload_path = payload_path, dev_path = dev_path),
      libpath = .libPaths()
    ),
    callr_error = .nbd_rethrow_callr
  )
}

.nbd_has_callr <- function() {
  rlang::is_installed("callr")
}

.nbd_needs_whep_dev <- function(fn) {
  ns <- tryCatch(asNamespace("whep"), error = function(e) NULL)
  !is.null(ns) && identical(environment(fn), ns)
}

.nbd_whep_dev_path <- function() {
  ns <- tryCatch(asNamespace("whep"), error = function(e) NULL)
  if (is.null(ns)) {
    return(NULL)
  }
  path <- tryCatch(getNamespaceInfo(ns, "path"), error = function(e) NULL)
  if (
    is.character(path) &&
      length(path) == 1L &&
      !is.na(path) &&
      nzchar(path) &&
      !file.exists(file.path(path, "Meta", "package.rds")) &&
      file.exists(file.path(path, "DESCRIPTION"))
  ) {
    return(path)
  }
  NULL
}

.nbd_run_isolated_child <- function(payload_path, dev_path = NULL) {
  if (!is.null(dev_path) && rlang::is_installed("pkgload")) {
    load_all <- getExportedValue("pkgload", "load_all")
    suppressMessages(load_all(dev_path, quiet = TRUE))
  }
  payload <- readRDS(payload_path)
  do.call(payload$fn, payload$args)
}

.nbd_rethrow_callr <- function(cnd) {
  if (inherits(cnd$parent, "error")) {
    rlang::cnd_signal(cnd$parent)
  }
  rlang::cnd_signal(cnd)
}

# Parse a boolean environment flag (default FALSE; "1"/"true" enables,
# "0"/"false"/"" disables, anything else aborts).
.nbd_parse_flag <- function(value, name) {
  raw <- tolower(.nbd_env_scalar(value, name))
  if (raw %in% c("", "0", "false")) {
    return(FALSE)
  }
  if (raw %in% c("1", "true")) {
    return(TRUE)
  }
  cli::cli_abort(
    "{.envvar {name}} must be {.val 1}, {.val true}, {.val 0}, {.val false}, or
     empty, not {.val {value}}."
  )
}

# Strip the ~1.5 GB `.cb_extracts` CBS-only attribute from primary production
# so it is neither retained in memory nor serialised across subprocesses
# (#777, #1832).
.nbd_strip_cb_extracts <- function(x) {
  if (!is.null(x)) {
    attr(x, ".cb_extracts") <- NULL
  }
  x
}

.nbd_primary_prod <- function(year) {
  yr <- .nbd_parse_years(year)
  out <- get_primary_production(years = yr) |>
    .nbd_strip_cb_extracts()
  if (
    is.data.frame(out) &&
      rlang::has_name(out, "year") &&
      !all(out$year %in% yr)
  ) {
    out <- dplyr::filter(out, .data$year %in% !!yr)
  }
  out
}

# Build the wide CBS for `year` (single year or series) and, when the run needs
# a rainfed/irrigated split, trim the 1961-2023 yield-bound production slice
# from the full primary-production build CBS already populated in
# `.build_cache`, so an isolated subprocess returns both and
# build_nitrogen_balance() never rebuilds primary production in-process (#1832).
.nbd_cbs_with_regime_prod <- function(year, include_regime = TRUE) {
  yr <- .nbd_parse_years(year)
  cbs <- get_wide_cbs(years = yr)
  if (
    is.data.frame(cbs) &&
      rlang::has_name(cbs, "year") &&
      !all(cbs$year %in% yr)
  ) {
    cbs <- dplyr::filter(cbs, .data$year %in% !!yr)
  }
  regime_prod <- if (isTRUE(include_regime)) {
    .cached_cbs_primary_prod() |>
      .ryr_trim_production()
  } else {
    NULL
  }
  list(cbs = cbs, regime_production = regime_prod)
}

# Build and trim the 1961-2023 yield-bound production slice alone (used when
# CBS was skipped via WHEP_NBD_SKIP_HEAVY and a regime split runs) (#1832).
.nbd_regime_prod <- function() {
  get_primary_production(years = .ryr_bound_years()) |>
    .ryr_trim_production()
}

# Summarise boundary exceedance mass columns in Tg N/yr for Section 8 of the
# driver. Prefers crop-attributed columns when present (avoiding double
# counting repeated cell totals on "grid" rows), and otherwise sums the
# cell-resolution totals (`cell_*_n_t`).
.nbd_exceedance_totals <- function(exceedance) {
  tbl <- .nbd_clean_tibble(exceedance) |>
    dplyr::ungroup()
  crop_cols <- intersect(
    c(
      "actual_n_t",
      "critical_n_t",
      "signed_margin_n_t",
      "positive_overshoot_n_t",
      "exceedance_n_t",
      "within_boundary_n_t"
    ),
    names(tbl)
  )
  cols <- if (length(crop_cols) > 0L) {
    crop_cols
  } else {
    intersect(
      c(
        "cell_actual_n_t",
        "cell_critical_n_t",
        "cell_signed_margin_n_t",
        "cell_positive_overshoot_n_t"
      ),
      names(tbl)
    )
  }
  dplyr::summarise(
    tbl,
    dplyr::across(dplyr::all_of(cols), \(v) sum(v, na.rm = TRUE) / 1e6)
  ) |>
    whep_carry_access(exceedance)
}

# Opt-in LPJmL windspeed wiring into the ammonia-volatilisation chain and
# wind-driver sensitivity diagnostic (eduaguilera/whep#1078).
#
# MANNER's organic-manure path (R/manner_model.R) classifies windspeed_ms into
# three discrete bands: <= 4 m/s ("nowind", factor 1.0), 4-8 m/s ("moderawind",
# factor 1.2) and > 8 m/s ("strongwind", factor 1.6). Synthetic fertilisers do
# not read windspeed_ms. Because joining a monthly 0.5-degree wind archive onto
# annual or seasonal N-loss records embeds three modelling choices (temporal
# aggregation, out-of-record year handling and unmatched-cell policy), wiring
# stays strictly opt-in (Policy 18) while surfacing each choice and stamping
# provenance in `method_windspeed`.

#' Attach gridded LPJmL windspeed to nitrogen-loss records.
#'
#' @description
#' Joins GSWP3-W5E5 monthly windspeed (`windspeed_ms`, m/s) from
#' [read_lpjml_wind()] onto a gridded table of nitrogen-loss or driver rows on
#' `(lon, lat, year)` (or `(lon, lat, year, month)` when monthly matching is
#' selected), appending `windspeed_ms`, `method_windspeed` and `wind_fill_km`.
#'
#' Three modelling choices from `eduaguilera/whep#1078` are exposed explicitly
#' through `options` and stamped into `method_windspeed` rather than hidden as
#' silent defaults:
#'
#' 1. **Temporal aggregation (`aggregation`)**: `"annual_mean"` (default)
#'    averages all available months per `(lon, lat, year)`; `"monthly"` joins
#'    on `(lon, lat, year, month)` and requires a `month` column on `x`;
#'    `"months_mean"` averages over the calendar months named in
#'    `options$months` (an integer vector in `1:12`).
#' 2. **Out-of-record years (`year_policy`)**: `"abort"` (default, Policy 15)
#'    refuses any year in `x` absent from the wind archive; `"nearest_year"`
#'    maps uncovered years to the nearest available year in the wind table
#'    (ties toward the earlier year) and stamps `year_hold_last=<yr>`,
#'    `year_hold_first=<yr>` or `year_nearest=<yr>`; `"climatology"` averages
#'    across all available years in the wind table for uncovered years and
#'    stamps `year_climatology=<min>-<max>`.
#' 3. **Unmatched cells (`missing_policy`)**: `"abort"` (default) refuses any
#'    row without a finite windspeed so missing values never fall silently into
#'    MANNER's `"nowind"` class; `"nearest_cell"` fills unmatched coordinates
#'    from the nearest valid wind cell in the matched period by great-circle
#'    distance, stamping `nearest_wind_cell=<km>km` and recording distance in
#'    `wind_fill_km`; `"keep_na"` retains `NA_real_` stamped `"missing_wind"`
#'    for coverage diagnostics.
#'
#' @details
#' Coordinates are matched at two decimal places (`round(lon, 2)`,
#' `round(lat, 2)`), preserving the caller's original `lon` and `lat` values.
#' When `wind` is `NULL` and `year_policy` is `"nearest_year"` or
#' `"climatology"`, supply `options$reference_years` (for example `2019L` for
#' post-2019 hold-last or `1990:2019` for a 30-year climatology) whenever `x`
#' requests years outside the archive, avoiding loading all 119 global monthly
#' grids into memory.
#'
#' When `x` already carries `windspeed_ms` and `options$overwrite` is `FALSE`
#' (the default), finite non-negative supplied values are preserved (stamped
#' `"supplied"`, `wind_fill_km = 0`) and only missing rows are filled from
#' LPJmL. Setting `options$overwrite = TRUE` replaces all rows from LPJmL.
#'
#' @param x A data frame or tibble carrying `lon`, `lat` and `year` (plus
#'   `month` when `options$aggregation == "monthly"`).
#' @param wind Optional pre-loaded monthly windspeed tibble with `lon`, `lat`,
#'   `year`, `month` and `windspeed_ms` (the schema of [read_lpjml_wind()]).
#'   When `NULL` (default), [read_lpjml_wind()] is called for the needed years.
#' @param options Named list of wiring choices: `aggregation`
#'   (`"annual_mean"`, `"monthly"`, `"months_mean"`), `months` (integer vector
#'   in `1:12`, required when `aggregation == "months_mean"`), `year_policy`
#'   (`"abort"`, `"nearest_year"`, `"climatology"`), `missing_policy`
#'   (`"abort"`, `"nearest_cell"`, `"keep_na"`), `reference_years` (optional
#'   integer vector read alongside `x`'s years when `wind` is `NULL`),
#'   `overwrite` (logical, default `FALSE`) and `wind_dir` (optional directory
#'   override when the `wind_dir` argument is `NULL`).
#' @param wind_dir Optional directory path forwarded to [read_lpjml_wind()]
#'   when `wind` is `NULL`.
#' @param example If `TRUE`, return a small self-contained example output
#'   without reading external data. Defaults to `FALSE`.
#'
#' @return `x` with `windspeed_ms`, `method_windspeed` and `wind_fill_km`
#'   attached, preserving row count and row order.
#' @seealso [read_lpjml_wind()], [calculate_nh3()],
#'   [diagnose_nh3_wind_driver()].
#' @export
#' @examples
#' attach_nh3_windspeed(example = TRUE)
attach_nh3_windspeed <- function(
  x = NULL,
  wind = NULL,
  options = list(),
  wind_dir = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.nh3w_example_attach())
  }
  opts <- .nh3w_options(options)
  .nh3w_validate_x(x, opts$aggregation)
  x_tbl <- tibble::as_tibble(x)
  if (nrow(x_tbl) == 0L) {
    return(.nh3w_empty_attached(x_tbl))
  }
  supplied <- .nh3w_supplied_mask(x_tbl, opts$overwrite)
  if (all(supplied)) {
    return(dplyr::mutate(
      x_tbl,
      method_windspeed = "supplied",
      wind_fill_km = 0
    ))
  }
  need_idx <- which(!supplied)
  need <- x_tbl[need_idx, , drop = FALSE]
  wind_raw <- .nh3w_load_wind(need, wind, opts, wind_dir)
  wind_agg <- .nh3w_prep_wind(wind_raw, opts)
  matched <- .nh3w_match_rows(need, wind_agg, opts)
  .nh3w_merge_back(x_tbl, matched, need_idx, supplied)
}

#' Diagnose ammonia-volatilisation sensitivity to LPJmL windspeed.
#'
#' @description
#' Quantifies windspeed coverage, unmatched cells, MANNER windspeed-class
#' shares and ammonia-N volatilisation differences across `"manner"`,
#' `"manner_default"` and `"ipcc_tier1"` (`calculate_nh3(method = "ipcc")`),
#' comparing gridded LPJmL windspeed against missing wind defaulting to
#' MANNER's `"nowind"` class (`0 m/s`, factor `1.0`) and constant-wind
#' baselines (`constant_wind_ms`).
#'
#' @details
#' Attaches LPJmL windspeed via [attach_nh3_windspeed()] with
#' `missing_policy = "keep_na"` and `overwrite = TRUE` so unmatched cells are
#' measured and returned in `unmatched` rather than aborting. Method
#' comparisons are evaluated on matched rows only so every wind scenario covers
#' the exact same nitrogen mass. `"manner"` is evaluated whenever the required
#' non-wind MANNER columns exist on `x`; `"manner_default"` is evaluated on
#' organic rows whenever its non-wind driver columns exist; `"ipcc_tier1"` is
#' always evaluated on the matching scope (`"all"` and, for mixed
#' synthetic/organic inputs, `"organic"`).
#'
#' @param x A data frame or tibble carrying `lon`, `lat`, `year`, `n_input_t`
#'   and `fert_type`, plus the non-wind MANNER driver columns needed for the
#'   methods being compared (and `month` when `options$aggregation ==
#'   "monthly"`).
#' @param wind Optional pre-loaded monthly windspeed tibble matching
#'   [read_lpjml_wind()]. When `NULL`, [read_lpjml_wind()] is called.
#' @param constant_wind_ms Numeric vector of non-negative constant wind speeds
#'   (m/s) used as comparison baselines. Defaults to `c(2, 5, 9)`, spanning
#'   MANNER's `"nowind"` (`<= 4`), `"moderawind"` (`4-8`) and `"strongwind"`
#'   (`> 8`) classes.
#' @param options Named list of wiring options forwarded to
#'   [attach_nh3_windspeed()] (`missing_policy` is forced to `"keep_na"` and
#'   `overwrite` to `TRUE` during diagnosis).
#' @param wind_dir Optional directory path forwarded to [read_lpjml_wind()]
#'   when `wind` is `NULL`.
#' @param example If `TRUE`, return a small self-contained diagnostic result
#'   without reading external data. Defaults to `FALSE`.
#'
#' @return A named list of four tibbles:
#'   - `coverage`: one-row summary of row and cell match counts, organic versus
#'     synthetic counts, MANNER windspeed-class shares and windspeed quantiles.
#'   - `comparison`: per-`(method, scope, wind_scenario)` ammonia-N totals,
#'     implied emission factors, and deltas relative to `"lpjml_wind"` and
#'     `"ipcc_tier1"`.
#'   - `by_wind_class`: per-MANNER windspeed class (`"nowind"`, `"moderawind"`,
#'     `"strongwind"`, `"missing"`) counts, N-input shares and wind factors.
#'   - `unmatched`: distinct unmatched cells with affected row counts and N
#'     mass (`n_input_t`), ordered by descending `n_input_t`.
#' @seealso [attach_nh3_windspeed()], [calculate_nh3()], [read_lpjml_wind()].
#' @export
#' @examples
#' diag <- diagnose_nh3_wind_driver(example = TRUE)
#' diag$comparison
diagnose_nh3_wind_driver <- function(
  x = NULL,
  wind = NULL,
  constant_wind_ms = c(2, 5, 9),
  options = list(),
  wind_dir = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.nh3w_example_diagnose())
  }
  .nh3w_validate_diag_inputs(x, constant_wind_ms)
  diag_opts <- utils::modifyList(
    as.list(options),
    list(missing_policy = "keep_na", overwrite = TRUE)
  )
  opts <- .nh3w_options(diag_opts)
  attached <- attach_nh3_windspeed(
    x,
    wind = wind,
    options = diag_opts,
    wind_dir = wind_dir
  )
  list(
    coverage = .nh3w_diag_coverage(attached, opts),
    comparison = .nh3w_diag_compare(attached, constant_wind_ms),
    by_wind_class = .nh3w_diag_by_class(attached),
    unmatched = .nh3w_diag_unmatched(attached, opts$aggregation)
  )
}

# ---- Private helpers: options and validation --------------------------------

.nh3w_synthetic_keys <- function() {
  c("Urea", "AN", "CAN", "AS")
}

.nh3w_options <- function(options) {
  if (is.null(options)) {
    options <- list()
  }
  if (!is.list(options)) {
    cli::cli_abort(
      "{.arg options} must be a named list.",
      class = "whep_error_nh3_wind_options"
    )
  }
  valid <- c(
    "aggregation",
    "months",
    "year_policy",
    "missing_policy",
    "reference_years",
    "overwrite",
    "wind_dir"
  )
  unknown <- setdiff(names(options), valid)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "Unknown wind {cli::qty(length(unknown))}option{?s} {.val {unknown}}. \\
       Expected {.val {valid}}.",
      class = "whep_error_nh3_wind_options"
    )
  }
  aggregation <- options[["aggregation"]] %||% "annual_mean"
  agg <- rlang::arg_match(
    aggregation,
    c("annual_mean", "monthly", "months_mean")
  )
  months <- .nh3w_check_months(options[["months"]], agg)
  year_policy <- options[["year_policy"]] %||% "abort"
  year_policy <- rlang::arg_match(
    year_policy,
    c("abort", "nearest_year", "climatology")
  )
  missing_policy <- options[["missing_policy"]] %||% "abort"
  missing_policy <- rlang::arg_match(
    missing_policy,
    c("abort", "nearest_cell", "keep_na")
  )
  ref_years <- .nh3w_check_ref_years(options[["reference_years"]])
  overwrite <- options[["overwrite"]] %||% FALSE
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    cli::cli_abort(
      "{.code options$overwrite} must be {.code TRUE} or {.code FALSE}.",
      class = "whep_error_nh3_wind_options"
    )
  }
  opt_dir <- options[["wind_dir"]]
  if (!is.null(opt_dir) && (!is.character(opt_dir) || length(opt_dir) != 1L)) {
    cli::cli_abort(
      "{.code options$wind_dir} must be a single directory path or {.code NULL}.",
      class = "whep_error_nh3_wind_options"
    )
  }
  list(
    aggregation = agg,
    months = months,
    year_policy = year_policy,
    missing_policy = missing_policy,
    reference_years = ref_years,
    overwrite = overwrite,
    wind_dir = opt_dir
  )
}

.nh3w_check_months <- function(months, aggregation) {
  if (aggregation != "months_mean") {
    if (!is.null(months)) {
      cli::cli_abort(
        "{.code options$months} applies only when \\
         {.code aggregation = \"months_mean\"}.",
        class = "whep_error_nh3_wind_options"
      )
    }
    return(NULL)
  }
  if (
    is.null(months) ||
      !is.numeric(months) ||
      length(months) == 0L ||
      anyNA(months) ||
      any(!months %in% seq_len(12L))
  ) {
    cli::cli_abort(
      "{.code options$months} must be a non-empty integer vector in 1..12 \\
       when {.code aggregation = \"months_mean\"}.",
      class = "whep_error_nh3_wind_options"
    )
  }
  sort(unique(as.integer(months)))
}

.nh3w_check_ref_years <- function(ref_years) {
  if (is.null(ref_years)) {
    return(NULL)
  }
  if (
    !is.numeric(ref_years) ||
      length(ref_years) == 0L ||
      anyNA(ref_years) ||
      any(!is.finite(ref_years))
  ) {
    cli::cli_abort(
      "{.code options$reference_years} must be a non-empty finite integer \\
       vector.",
      class = "whep_error_nh3_wind_options"
    )
  }
  sort(unique(as.integer(ref_years)))
}

.nh3w_validate_x <- function(x, aggregation) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg x} must be a data frame or tibble.",
      class = "whep_error_nh3_wind_input"
    )
  }
  req <- c("lon", "lat", "year", if (aggregation == "monthly") "month")
  missing <- setdiff(req, names(x))
  if (length(missing) > 0L) {
    cls <- if (identical(missing, "month")) {
      c("whep_error_nh3_wind_missing_month", "whep_error_nh3_wind_input")
    } else {
      "whep_error_nh3_wind_input"
    }
    cli::cli_abort(
      c(
        "{.arg x} is missing required {cli::qty(length(missing))}column{?s} \\
         {.field {missing}}.",
        i = "Gridded LPJmL windspeed joins on {.field lon}, {.field lat} and \\
             {.field year} (plus {.field month} under monthly matching)."
      ),
      class = cls
    )
  }
  if (nrow(x) == 0L) {
    return(invisible(NULL))
  }
  bad_coord <- !is.finite(as.numeric(x$lon)) |
    !is.finite(as.numeric(x$lat)) |
    is.na(x$year) |
    !is.finite(as.numeric(x$year))
  if (any(bad_coord)) {
    cli::cli_abort(
      "{.arg x} has {sum(bad_coord)} row{?s} with missing or non-finite \\
       {.field lon}, {.field lat} or {.field year}.",
      class = "whep_error_nh3_wind_input"
    )
  }
  if (aggregation == "monthly") {
    m <- x$month
    bad_m <- is.na(m) | !is.numeric(m) | !m %in% seq_len(12L)
    if (any(bad_m)) {
      cli::cli_abort(
        "{.arg x} has {sum(bad_m)} row{?s} with invalid {.field month} \\
         (expected integers 1..12).",
        class = "whep_error_nh3_wind_missing_month"
      )
    }
  }
  invisible(NULL)
}

.nh3w_empty_attached <- function(x) {
  x$windspeed_ms <- double()
  x$method_windspeed <- character()
  x$wind_fill_km <- double()
  x
}

.nh3w_supplied_mask <- function(x, overwrite) {
  if (isTRUE(overwrite) || !rlang::has_name(x, "windspeed_ms")) {
    return(rep(FALSE, nrow(x)))
  }
  w <- x$windspeed_ms
  if (!is.numeric(w)) {
    cli::cli_abort(
      "Existing {.field windspeed_ms} column must be numeric.",
      class = "whep_error_nh3_wind_invalid"
    )
  }
  non_na <- !is.na(w)
  bad <- non_na & (!is.finite(w) | w < 0)
  if (any(bad)) {
    cli::cli_abort(
      "{.arg x} has {sum(bad)} row{?s} with negative or non-finite \\
       {.field windspeed_ms}.",
      class = "whep_error_nh3_wind_invalid"
    )
  }
  non_na
}

# ---- Private helpers: wind loading and aggregation --------------------------

.nh3w_load_wind <- function(need, wind, opts, wind_dir) {
  req_years <- sort(unique(as.integer(need$year)))
  if (!is.null(wind)) {
    .nh3w_validate_wind_tbl(wind)
    return(wind)
  }
  eff_dir <- wind_dir %||% opts$wind_dir
  read_years <- if (is.null(opts$reference_years)) {
    req_years
  } else {
    sort(unique(c(req_years, opts$reference_years)))
  }
  out <- read_lpjml_wind(years = read_years, wind_dir = eff_dir)
  .nh3w_validate_wind_tbl(out)
  if (
    opts$year_policy != "abort" &&
      is.null(opts$reference_years) &&
      !all(req_years %in% unique(as.integer(out$year)))
  ) {
    uncovered <- setdiff(req_years, unique(as.integer(out$year)))
    cli::cli_abort(
      c(
        "{.code year_policy = {.val {opts$year_policy}}} needs reference \\
         years to cover absent {cli::qty(length(uncovered))}year{?s} \\
         {.val {uncovered}}.",
        i = "Pass a pre-loaded {.arg wind} table or set \\
             {.code options$reference_years} (for example {.code 2019L} or \\
             {.code 1990:2019}) so whep does not load all 119 global monthly \\
             grids into memory."
      ),
      class = c("whep_error_nh3_wind_reference_years", "whep_absent_input")
    )
  }
  out
}

.nh3w_validate_wind_tbl <- function(wind) {
  req <- c("lon", "lat", "year", "month", "windspeed_ms")
  if (!is.data.frame(wind) || !all(req %in% names(wind))) {
    missing <- if (is.data.frame(wind)) setdiff(req, names(wind)) else req
    cli::cli_abort(
      "{.arg wind} must be a data frame with columns {.field {req}} \\
       (missing {.field {missing}}).",
      class = "whep_error_nh3_wind_table"
    )
  }
  invisible(NULL)
}

.nh3w_prep_wind <- function(wind, opts) {
  if (nrow(wind) == 0L) {
    return(.nh3w_empty_wind_agg(opts$aggregation))
  }
  dt <- data.table::data.table(
    .nh3w_lon = round(as.numeric(wind$lon), 2),
    .nh3w_lat = round(as.numeric(wind$lat), 2),
    .nh3w_year = as.integer(wind$year),
    .nh3w_month = as.integer(wind$month),
    .nh3w_val = as.numeric(wind$windspeed_ms)
  )
  dt <- dt[is.finite(.nh3w_val) & .nh3w_val >= 0]
  if (opts$aggregation == "months_mean") {
    sel_months <- opts$months
    dt <- dt[dt[[".nh3w_month"]] %in% sel_months]
  }
  if (nrow(dt) == 0L) {
    return(.nh3w_empty_wind_agg(opts$aggregation))
  }
  if (opts$aggregation == "monthly") {
    by_cols <- c(".nh3w_lon", ".nh3w_lat", ".nh3w_year", ".nh3w_month")
    dup <- anyDuplicated(dt, by = by_cols)
    if (dup > 0L) {
      cli::cli_abort(
        "{.arg wind} has duplicate {.field (lon, lat, year, month)} rows.",
        class = "whep_error_nh3_wind_duplicate"
      )
    }
    return(tibble::tibble(
      .nh3w_lon = dt[[".nh3w_lon"]],
      .nh3w_lat = dt[[".nh3w_lat"]],
      .nh3w_year = dt[[".nh3w_year"]],
      .nh3w_month = dt[[".nh3w_month"]],
      windspeed_ms = dt[[".nh3w_val"]]
    ))
  }
  by_cols <- c(".nh3w_lon", ".nh3w_lat", ".nh3w_year")
  agg <- dt[, list(windspeed_ms = mean(.nh3w_val)), by = by_cols]
  tibble::as_tibble(agg)
}

.nh3w_empty_wind_agg <- function(aggregation) {
  if (aggregation == "monthly") {
    tibble::tibble(
      .nh3w_lon = double(),
      .nh3w_lat = double(),
      .nh3w_year = integer(),
      .nh3w_month = integer(),
      windspeed_ms = double()
    )
  } else {
    tibble::tibble(
      .nh3w_lon = double(),
      .nh3w_lat = double(),
      .nh3w_year = integer(),
      windspeed_ms = double()
    )
  }
}

# ---- Private helpers: year resolution and spatial join ----------------------

.nh3w_base_stamp <- function(opts) {
  switch(
    opts$aggregation,
    annual_mean = "lpjml_annual_mean",
    monthly = "lpjml_monthly",
    months_mean = paste0(
      "lpjml_months_mean=",
      paste(opts$months, collapse = ",")
    )
  )
}

.nh3w_match_rows <- function(need, wind_agg, opts) {
  req_years <- sort(unique(as.integer(need$year)))
  avail_years <- sort(unique(wind_agg$.nh3w_year))
  yr_plan <- .nh3w_resolve_years(req_years, avail_years, opts$year_policy)
  base_stamp <- .nh3w_base_stamp(opts)
  keys <- .nh3w_make_keys(need, opts$aggregation, yr_plan)
  exact <- .nh3w_join_exact(keys, wind_agg, opts, yr_plan, base_stamp)
  if (opts$missing_policy == "nearest_cell") {
    exact <- .nh3w_fill_nearest_cell(exact, wind_agg, opts, yr_plan)
  }
  if (opts$missing_policy == "abort") {
    .nh3w_check_unmatched(exact, need, opts$aggregation)
  }
  exact
}

.nh3w_resolve_years <- function(req_years, avail_years, year_policy) {
  uncovered <- setdiff(req_years, avail_years)
  if (length(avail_years) == 0L) {
    cli::cli_abort(
      c(
        "No valid LPJmL windspeed records available for requested \\
         {cli::qty(length(req_years))}year{?s} {.val {req_years}}.",
        i = "Check {.envvar WHEP_WIND_DIR}, the wind pin or {.arg wind}."
      ),
      class = c("whep_error_nh3_wind_year_coverage", "whep_absent_input")
    )
  }
  if (length(uncovered) > 0L && year_policy == "abort") {
    span <- paste0(min(avail_years), "-", max(avail_years))
    cli::cli_abort(
      c(
        "Requested {cli::qty(length(uncovered))}year{?s} outside the LPJmL \\
         windspeed record ({span}): {.val {uncovered}}.",
        i = "Set {.code options = list(year_policy = \"nearest_year\")} or \\
             {.code \"climatology\"} (with {.code reference_years}) to \\
             opt into explicit year carry or climatology."
      ),
      class = c("whep_error_nh3_wind_year_coverage", "whep_absent_input")
    )
  }
  map_tbl <- .nh3w_year_map_table(req_years, avail_years, year_policy)
  list(
    map = map_tbl,
    avail_years = avail_years,
    use_clim = year_policy == "climatology" && length(uncovered) > 0L
  )
}

.nh3w_year_map_table <- function(req_years, avail_years, year_policy) {
  min_y <- min(avail_years)
  max_y <- max(avail_years)
  clim_tag <- paste0("year_climatology=", min_y, "-", max_y)
  mapped <- purrr::map_dfr(req_years, function(y) {
    if (y %in% avail_years) {
      return(tibble::tibble(
        .nh3w_year = y,
        .nh3w_src_year = y,
        .nh3w_use_clim = FALSE,
        .nh3w_yr_tag = NA_character_
      ))
    }
    if (year_policy == "climatology") {
      return(tibble::tibble(
        .nh3w_year = y,
        .nh3w_src_year = NA_integer_,
        .nh3w_use_clim = TRUE,
        .nh3w_yr_tag = clim_tag
      ))
    }
    idx <- which.min(abs(avail_years - y))
    src <- avail_years[idx]
    tag <- if (y > max_y) {
      paste0("year_hold_last=", src)
    } else if (y < min_y) {
      paste0("year_hold_first=", src)
    } else {
      paste0("year_nearest=", src)
    }
    tibble::tibble(
      .nh3w_year = y,
      .nh3w_src_year = src,
      .nh3w_use_clim = FALSE,
      .nh3w_yr_tag = tag
    )
  })
  mapped
}

.nh3w_make_keys <- function(need, aggregation, yr_plan) {
  base <- tibble::tibble(
    .nh3w_row = seq_len(nrow(need)),
    .nh3w_lon = round(as.numeric(need$lon), 2),
    .nh3w_lat = round(as.numeric(need$lat), 2),
    .nh3w_year = as.integer(need$year)
  )
  if (aggregation == "monthly") {
    base$.nh3w_month <- as.integer(need$month)
  }
  dplyr::left_join(
    base,
    yr_plan$map,
    by = ".nh3w_year",
    relationship = "many-to-one"
  )
}

.nh3w_join_exact <- function(keys, wind_agg, opts, yr_plan, base_stamp) {
  is_monthly <- opts$aggregation == "monthly"
  yr_keys <- keys[!keys$.nh3w_use_clim, , drop = FALSE]
  cl_keys <- keys[keys$.nh3w_use_clim, , drop = FALSE]
  yr_joined <- .nh3w_join_by_year(yr_keys, wind_agg, is_monthly)
  cl_joined <- .nh3w_join_climatology(cl_keys, wind_agg, is_monthly)
  combined <- dplyr::bind_rows(yr_joined, cl_joined) |>
    dplyr::arrange(.data$.nh3w_row)
  matched <- !is.na(combined$windspeed_ms)
  stamp <- ifelse(
    !matched,
    "missing_wind",
    ifelse(
      is.na(combined$.nh3w_yr_tag),
      base_stamp,
      paste0(base_stamp, ";", combined$.nh3w_yr_tag)
    )
  )
  combined$method_windspeed <- stamp
  combined$wind_fill_km <- ifelse(matched, 0, NA_real_)
  combined
}

.nh3w_join_by_year <- function(yr_keys, wind_agg, is_monthly) {
  if (nrow(yr_keys) == 0L) {
    yr_keys$windspeed_ms <- double()
    return(yr_keys)
  }
  w_ren <- dplyr::rename(wind_agg, .nh3w_src_year = ".nh3w_year")
  by_cols <- if (is_monthly) {
    c(".nh3w_lon", ".nh3w_lat", ".nh3w_src_year", ".nh3w_month")
  } else {
    c(".nh3w_lon", ".nh3w_lat", ".nh3w_src_year")
  }
  dplyr::left_join(yr_keys, w_ren, by = by_cols, relationship = "many-to-one")
}

.nh3w_join_climatology <- function(cl_keys, wind_agg, is_monthly) {
  if (nrow(cl_keys) == 0L) {
    cl_keys$windspeed_ms <- double()
    return(cl_keys)
  }
  clim <- .nh3w_build_climatology(wind_agg, is_monthly)
  by_cols <- if (is_monthly) {
    c(".nh3w_lon", ".nh3w_lat", ".nh3w_month")
  } else {
    c(".nh3w_lon", ".nh3w_lat")
  }
  dplyr::left_join(cl_keys, clim, by = by_cols, relationship = "many-to-one")
}

.nh3w_build_climatology <- function(wind_agg, is_monthly) {
  by_cols <- if (is_monthly) {
    c(".nh3w_lon", ".nh3w_lat", ".nh3w_month")
  } else {
    c(".nh3w_lon", ".nh3w_lat")
  }
  dt <- data.table::as.data.table(wind_agg)
  dt[, list(windspeed_ms = mean(windspeed_ms)), by = by_cols] |>
    tibble::as_tibble()
}

# ---- Private helpers: nearest-cell fill and unmatched guard -----------------

.nh3w_fill_nearest_cell <- function(res, wind_agg, opts, yr_plan) {
  miss <- is.na(res$windspeed_ms)
  if (!any(miss)) {
    return(res)
  }
  is_monthly <- opts$aggregation == "monthly"
  base_stamp <- .nh3w_base_stamp(opts)
  clim <- if (yr_plan$use_clim) .nh3w_build_climatology(wind_agg, is_monthly)
  grp_cols <- c(
    ".nh3w_use_clim",
    ".nh3w_src_year",
    if (is_monthly) ".nh3w_month"
  )
  groups <- dplyr::distinct(res[miss, grp_cols, drop = FALSE])
  purrr::reduce(
    seq_len(nrow(groups)),
    \(acc, g) {
      .nh3w_fill_one_group(
        acc,
        groups[g, , drop = FALSE],
        wind_agg,
        clim,
        is_monthly,
        base_stamp
      )
    },
    .init = res
  )
}

.nh3w_same_val <- function(a, b) {
  (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
}

.nh3w_fill_one_group <- function(
  res,
  grp,
  wind_agg,
  clim,
  is_monthly,
  base_stamp
) {
  in_grp <- is.na(res$windspeed_ms) &
    res$.nh3w_use_clim == grp$.nh3w_use_clim &
    .nh3w_same_val(res$.nh3w_src_year, grp$.nh3w_src_year)
  if (is_monthly) {
    in_grp <- in_grp & res$.nh3w_month == grp$.nh3w_month
  }
  if (!any(in_grp)) {
    return(res)
  }
  donors <- .nh3w_group_donors(grp, wind_agg, clim, is_monthly)
  if (nrow(donors) == 0L) {
    return(res)
  }
  lacking <- dplyr::distinct(
    res[in_grp, c(".nh3w_lon", ".nh3w_lat"), drop = FALSE]
  )
  filled <- .nh3w_nearest_coords(lacking, donors)
  idx <- which(in_grp)
  key_r <- paste(res$.nh3w_lon[idx], res$.nh3w_lat[idx], sep = "|")
  key_f <- paste(filled$.nh3w_lon, filled$.nh3w_lat, sep = "|")
  pos <- match(key_r, key_f)
  res$windspeed_ms[idx] <- filled$windspeed_ms[pos]
  res$wind_fill_km[idx] <- filled$wind_fill_km[pos]
  dist_tag <- paste0(
    "nearest_wind_cell=",
    round(filled$wind_fill_km[pos], 1),
    "km"
  )
  yr_tag <- res$.nh3w_yr_tag[idx]
  res$method_windspeed[idx] <- ifelse(
    is.na(yr_tag),
    paste0(base_stamp, ";", dist_tag),
    paste0(base_stamp, ";", yr_tag, ";", dist_tag)
  )
  res
}

.nh3w_group_donors <- function(grp, wind_agg, clim, is_monthly) {
  if (isTRUE(grp$.nh3w_use_clim)) {
    donors <- clim
  } else {
    src_y <- grp$.nh3w_src_year
    donors <- wind_agg[wind_agg$.nh3w_year == src_y, , drop = FALSE]
  }
  if (is_monthly) {
    m <- grp$.nh3w_month
    donors <- donors[donors$.nh3w_month == m, , drop = FALSE]
  }
  donors
}

.nh3w_nearest_coords <- function(lacking, donors) {
  rad <- pi / 180
  d_lat <- donors$.nh3w_lat * rad
  d_lon <- donors$.nh3w_lon * rad
  sin_d <- sin(d_lat)
  cos_d <- cos(d_lat)
  hits <- purrr::map(seq_len(nrow(lacking)), function(i) {
    lat1 <- lacking$.nh3w_lat[i] * rad
    lon1 <- lacking$.nh3w_lon[i] * rad
    cos_ang <- pmin(
      1,
      pmax(-1, sin(lat1) * sin_d + cos(lat1) * cos_d * cos(d_lon - lon1))
    )
    j <- which.max(cos_ang)
    list(val = donors$windspeed_ms[j], km = 6371.0088 * acos(cos_ang[j]))
  })
  tibble::tibble(
    .nh3w_lon = lacking$.nh3w_lon,
    .nh3w_lat = lacking$.nh3w_lat,
    windspeed_ms = purrr::map_dbl(hits, "val"),
    wind_fill_km = purrr::map_dbl(hits, "km")
  )
}

.nh3w_check_unmatched <- function(res, need, aggregation) {
  miss <- is.na(res$windspeed_ms)
  if (!any(miss)) {
    return(invisible(NULL))
  }
  n_rows <- sum(miss)
  n_cells <- nrow(dplyr::distinct(
    res[miss, c(".nh3w_lon", ".nh3w_lat"), drop = FALSE]
  ))
  yrs <- sort(unique(res$.nh3w_year[miss]))
  cli::cli_abort(
    c(
      "{cli::qty(n_rows)}{n_rows} row{?s} across \\
       {cli::qty(n_cells)}{n_cells} cell{?s} \\
       ({cli::qty(length(yrs))}year{?s} {.val {yrs}}) matched no LPJmL \\
       windspeed value.",
      i = "Set {.code options = list(missing_policy = \"nearest_cell\")} to \\
           fill from the nearest valid wind cell with distance provenance, or \\
           {.code \"keep_na\"} to inspect coverage without aborting."
    ),
    class = c("whep_error_nh3_wind_unmatched", "whep_absent_input")
  )
}

.nh3w_merge_back <- function(x_tbl, matched, need_idx, supplied) {
  n <- nrow(x_tbl)
  w_out <- if (rlang::has_name(x_tbl, "windspeed_ms")) {
    as.numeric(x_tbl$windspeed_ms)
  } else {
    rep(NA_real_, n)
  }
  m_out <- rep("supplied", n)
  k_out <- rep(0, n)
  w_out[need_idx] <- matched$windspeed_ms
  m_out[need_idx] <- matched$method_windspeed
  k_out[need_idx] <- matched$wind_fill_km
  x_tbl$windspeed_ms <- w_out
  x_tbl$method_windspeed <- m_out
  x_tbl$wind_fill_km <- k_out
  x_tbl
}

# ---- Private helpers: calculate_nh3() integration ---------------------------

.nh3w_attach_for_nh3 <- function(x, method, wind = NULL, options = list()) {
  if (!rlang::has_name(x, "manner_fertiliser")) {
    return(x)
  }
  x_tbl <- tibble::as_tibble(x)
  if (nrow(x_tbl) == 0L) {
    return(.nh3w_empty_attached(x_tbl))
  }
  is_org <- if (method == "manner_default") {
    rep(TRUE, nrow(x_tbl))
  } else {
    !x_tbl$manner_fertiliser %in% .nh3w_synthetic_keys()
  }
  if (!any(is_org)) {
    if (!rlang::has_name(x_tbl, "windspeed_ms")) {
      x_tbl$windspeed_ms <- rep(NA_real_, nrow(x_tbl))
    }
    x_tbl$method_windspeed <- rep("not_used_synthetic", nrow(x_tbl))
    x_tbl$wind_fill_km <- rep(NA_real_, nrow(x_tbl))
    return(x_tbl)
  }
  org_idx <- which(is_org)
  org_attached <- attach_nh3_windspeed(
    x_tbl[org_idx, , drop = FALSE],
    wind = wind,
    options = options
  )
  w_out <- if (rlang::has_name(x_tbl, "windspeed_ms")) {
    as.numeric(x_tbl$windspeed_ms)
  } else {
    rep(NA_real_, nrow(x_tbl))
  }
  m_out <- rep("not_used_synthetic", nrow(x_tbl))
  k_out <- rep(NA_real_, nrow(x_tbl))
  w_out[org_idx] <- org_attached$windspeed_ms
  m_out[org_idx] <- org_attached$method_windspeed
  k_out[org_idx] <- org_attached$wind_fill_km
  x_tbl$windspeed_ms <- w_out
  x_tbl$method_windspeed <- m_out
  x_tbl$wind_fill_km <- k_out
  x_tbl
}

.nh3w_check_organic_wind <- function(x, org_mask, arg = "x") {
  if (!any(org_mask) || !rlang::has_name(x, "windspeed_ms")) {
    return(invisible(NULL))
  }
  w <- x$windspeed_ms[org_mask]
  bad_na <- is.na(w)
  if (any(bad_na)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} has {sum(bad_na)} organic row{?s} with missing \\
         {.field windspeed_ms}.",
        i = "MANNER never substitutes {.val nowind} for missing windspeed. \\
             Use {.fn attach_nh3_windspeed} or \\
             {.code wind_source = \"lpjml\"}."
      ),
      class = c("whep_error_nh3_wind_na", "whep_error_nh3_missing_driver")
    )
  }
  bad_val <- !is.numeric(w) | !is.finite(w) | w < 0
  if (any(bad_val)) {
    cli::cli_abort(
      "{.arg {arg}} has {sum(bad_val)} organic row{?s} with negative or \\
       non-finite {.field windspeed_ms}.",
      class = "whep_error_nh3_wind_invalid"
    )
  }
  invisible(NULL)
}

# ---- Private helpers: diagnostic --------------------------------------------

.nh3w_validate_diag_inputs <- function(x, constant_wind_ms) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg x} must be a data frame or tibble.",
      class = "whep_error_nh3_wind_diag_input"
    )
  }
  req <- c("lon", "lat", "year", "n_input_t", "fert_type")
  missing <- setdiff(req, names(x))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg x} is missing required {cli::qty(length(missing))}column{?s} \\
       {.field {missing}}.",
      class = "whep_error_nh3_wind_diag_input"
    )
  }
  if (
    !is.numeric(constant_wind_ms) ||
      anyNA(constant_wind_ms) ||
      any(!is.finite(constant_wind_ms)) ||
      any(constant_wind_ms < 0)
  ) {
    cli::cli_abort(
      "{.arg constant_wind_ms} must be a finite non-negative numeric vector.",
      class = "whep_error_nh3_wind_diag_input"
    )
  }
  invisible(NULL)
}

.nh3w_classify_wind <- function(windspeed_ms) {
  dplyr::case_when(
    is.na(windspeed_ms) ~ "missing",
    windspeed_ms > 8 ~ "strongwind",
    windspeed_ms > 4 ~ "moderawind",
    .default = "nowind"
  )
}

.nh3w_wind_factor <- function(wind_class) {
  unname(c(
    nowind = 1.0,
    moderawind = 1.2,
    strongwind = 1.6,
    missing = NA_real_
  )[wind_class])
}

.nh3w_is_organic_row <- function(x) {
  if (rlang::has_name(x, "manner_fertiliser")) {
    !is.na(x$manner_fertiliser) &
      !x$manner_fertiliser %in% .nh3w_synthetic_keys()
  } else {
    !x$fert_type %in% c("Synthetic", "Recycling", "SOM")
  }
}

.nh3w_diag_coverage <- function(attached, opts) {
  n_rows <- nrow(attached)
  is_org <- .nh3w_is_organic_row(attached)
  matched <- !is.na(attached$windspeed_ms)
  cell_cols <- c(
    "lon",
    "lat",
    "year",
    if (opts$aggregation == "monthly") "month"
  )
  cell_tbl <- attached |>
    dplyr::mutate(
      .lon = round(as.numeric(.data$lon), 2),
      .lat = round(as.numeric(.data$lat), 2),
      .matched = .env$matched
    ) |>
    dplyr::summarise(
      .matched = any(.data$.matched),
      .by = dplyr::all_of(c(
        ".lon",
        ".lat",
        setdiff(cell_cols, c("lon", "lat"))
      ))
    )
  w_ok <- attached$windspeed_ms[matched]
  cls_ok <- .nh3w_classify_wind(w_ok)
  n_m <- length(w_ok)
  tibble::tibble(
    n_rows = n_rows,
    n_organic_rows = sum(is_org),
    n_synthetic_rows = sum(!is_org),
    n_cells = nrow(cell_tbl),
    n_matched_rows = n_m,
    n_unmatched_rows = n_rows - n_m,
    share_matched_rows = if (n_rows > 0L) n_m / n_rows else NA_real_,
    n_matched_cells = sum(cell_tbl$.matched),
    n_unmatched_cells = sum(!cell_tbl$.matched),
    share_matched_cells = if (nrow(cell_tbl) > 0L) {
      mean(cell_tbl$.matched)
    } else {
      NA_real_
    },
    n_nowind_rows = sum(cls_ok == "nowind"),
    n_moderawind_rows = sum(cls_ok == "moderawind"),
    n_strongwind_rows = sum(cls_ok == "strongwind"),
    share_nowind = if (n_m > 0L) mean(cls_ok == "nowind") else NA_real_,
    share_moderawind = if (n_m > 0L) mean(cls_ok == "moderawind") else NA_real_,
    share_strongwind = if (n_m > 0L) mean(cls_ok == "strongwind") else NA_real_,
    mean_windspeed_ms = if (n_m > 0L) mean(w_ok) else NA_real_,
    median_windspeed_ms = if (n_m > 0L) stats::median(w_ok) else NA_real_,
    p95_windspeed_ms = if (n_m > 0L) {
      unname(stats::quantile(w_ok, 0.95))
    } else {
      NA_real_
    },
    max_windspeed_ms = if (n_m > 0L) max(w_ok) else NA_real_,
    aggregation = opts$aggregation,
    year_policy = opts$year_policy
  )
}

.nh3w_diag_by_class <- function(attached) {
  cls <- .nh3w_classify_wind(attached$windspeed_ms)
  tot_n <- sum(attached$n_input_t, na.rm = TRUE)
  levels <- c("nowind", "moderawind", "strongwind", "missing")
  purrr::map_dfr(levels, function(lv) {
    sel <- cls == lv
    sub <- attached[sel, , drop = FALSE]
    n_cells <- if (nrow(sub) == 0L) {
      0L
    } else {
      nrow(dplyr::distinct(
        dplyr::transmute(
          sub,
          lon = round(as.numeric(.data$lon), 2),
          lat = round(as.numeric(.data$lat), 2),
          year = as.integer(.data$year)
        )
      ))
    }
    n_in <- sum(sub$n_input_t, na.rm = TRUE)
    tibble::tibble(
      wind_class = lv,
      wind_factor = .nh3w_wind_factor(lv),
      n_rows = nrow(sub),
      n_cells = n_cells,
      n_input_t = n_in,
      share_n_input = if (tot_n > 0) n_in / tot_n else NA_real_,
      mean_windspeed_ms = if (nrow(sub) > 0L && lv != "missing") {
        mean(sub$windspeed_ms)
      } else {
        NA_real_
      }
    )
  })
}

.nh3w_diag_unmatched <- function(attached, aggregation) {
  miss <- is.na(attached$windspeed_ms)
  key_cols <- c("lon", "lat", "year", if (aggregation == "monthly") "month")
  if (!any(miss)) {
    out <- attached[0L, key_cols, drop = FALSE]
    out$n_rows <- integer()
    out$n_input_t <- double()
    return(tibble::as_tibble(out))
  }
  attached[miss, c(key_cols, "n_input_t"), drop = FALSE] |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      n_input_t = sum(.data$n_input_t, na.rm = TRUE),
      .by = dplyr::all_of(key_cols)
    ) |>
    dplyr::arrange(dplyr::desc(.data$n_input_t))
}

.nh3w_diag_compare <- function(attached, constant_wind_ms) {
  matched <- attached[!is.na(attached$windspeed_ms), , drop = FALSE]
  if (nrow(matched) == 0L) {
    return(.nh3w_empty_comparison())
  }
  is_org <- .nh3w_is_organic_row(matched)
  all_org <- all(is_org)
  all_scope <- if (all_org) "organic" else "all"
  ipcc_all <- sum(
    calculate_nh3(matched, method = "ipcc", wind_source = "none")$nh3_n_t,
    na.rm = TRUE
  )
  parts <- list(
    .nh3w_diag_ipcc_row(matched, all_scope, ipcc_all)
  )
  if (.nh3w_diag_can_manner(matched)) {
    parts[[length(parts) + 1L]] <- .nh3w_diag_eval_manner(
      matched,
      "manner",
      all_scope,
      constant_wind_ms,
      ipcc_all
    )
  }
  if (any(is_org)) {
    org_rows <- matched[is_org, , drop = FALSE]
    ipcc_org <- if (all_org) {
      ipcc_all
    } else {
      sum(
        calculate_nh3(org_rows, method = "ipcc", wind_source = "none")$nh3_n_t,
        na.rm = TRUE
      )
    }
    if (!all_org) {
      parts[[length(parts) + 1L]] <- .nh3w_diag_ipcc_row(
        org_rows,
        "organic",
        ipcc_org
      )
    }
    if (.nh3w_diag_can_manner_def(org_rows)) {
      parts[[length(parts) + 1L]] <- .nh3w_diag_eval_manner(
        org_rows,
        "manner_default",
        "organic",
        constant_wind_ms,
        ipcc_org
      )
    }
  }
  dplyr::bind_rows(parts)
}

.nh3w_empty_comparison <- function() {
  tibble::tibble(
    method = character(),
    scope = character(),
    wind_scenario = character(),
    n_rows = integer(),
    n_input_t = double(),
    nh3_n_t = double(),
    implied_ef = double(),
    delta_vs_lpjml_t = double(),
    pct_vs_lpjml = double(),
    delta_vs_ipcc_t = double(),
    pct_vs_ipcc = double()
  )
}

.nh3w_diag_ipcc_row <- function(sub, scope, nh3_total) {
  n_in <- sum(sub$n_input_t, na.rm = TRUE)
  tibble::tibble(
    method = "ipcc_tier1",
    scope = scope,
    wind_scenario = "wind_invariant",
    n_rows = nrow(sub),
    n_input_t = n_in,
    nh3_n_t = nh3_total,
    implied_ef = if (n_in > 0) nh3_total / n_in else NA_real_,
    delta_vs_lpjml_t = NA_real_,
    pct_vs_lpjml = NA_real_,
    delta_vs_ipcc_t = 0,
    pct_vs_ipcc = 0
  )
}

.nh3w_diag_can_manner <- function(sub) {
  if (!rlang::has_name(sub, "manner_fertiliser")) {
    return(FALSE)
  }
  if (anyNA(sub$manner_fertiliser)) {
    return(FALSE)
  }
  synth <- .nh3w_synthetic_keys()
  has_s <- any(sub$manner_fertiliser %in% synth)
  has_o <- any(!sub$manner_fertiliser %in% synth)
  needs_sp <- !all(sub$manner_fertiliser %in% c(synth, "urban"))
  req <- c(
    if (has_s) {
      c(
        "soil_ph",
        "rate_kg_ha",
        "rainfall_mm",
        "irrigated",
        "temp_c",
        "temp_c_annual_mean"
      )
    },
    if (has_o) {
      c(
        "rainfall_mm",
        "irrigated",
        "windspeed_ms",
        "technique",
        "system",
        "temp_c",
        "incorporation_delay_h"
      )
    },
    if (needs_sp) "species"
  )
  all(req %in% names(sub))
}

.nh3w_diag_can_manner_def <- function(sub) {
  if (!rlang::has_name(sub, "manner_fertiliser")) {
    return(FALSE)
  }
  if (anyNA(sub$manner_fertiliser)) {
    return(FALSE)
  }
  organic_keys <- c(
    "cattle_slurry",
    "pig_slurry",
    "FYM",
    "poultry_manure",
    "urban"
  )
  if (!all(sub$manner_fertiliser %in% organic_keys)) {
    return(FALSE)
  }
  needs_sp <- !all(sub$manner_fertiliser == "urban")
  req <- c(
    "rainfall_mm",
    "irrigated",
    "windspeed_ms",
    "system",
    "temp_c",
    if (needs_sp) "species"
  )
  all(req %in% names(sub))
}

.nh3w_diag_eval_manner <- function(
  sub,
  method,
  scope,
  constant_wind_ms,
  ipcc_total
) {
  n_in <- sum(sub$n_input_t, na.rm = TRUE)
  scenarios <- c(
    list(
      lpjml_wind = sub$windspeed_ms,
      missing_wind_nowind = rep(0, nrow(sub))
    ),
    rlang::set_names(
      purrr::map(constant_wind_ms, \(v) rep(as.numeric(v), nrow(sub))),
      paste0("constant_", constant_wind_ms, "ms")
    )
  )
  totals <- purrr::map_dbl(scenarios, function(w_vec) {
    df <- sub
    df$windspeed_ms <- w_vec
    sum(calculate_nh3(df, method = method, wind_source = "none")$nh3_n_t)
  })
  base <- totals[["lpjml_wind"]]
  tibble::tibble(
    method = method,
    scope = scope,
    wind_scenario = names(totals),
    n_rows = nrow(sub),
    n_input_t = n_in,
    nh3_n_t = unname(totals),
    implied_ef = if (n_in > 0) unname(totals) / n_in else NA_real_,
    delta_vs_lpjml_t = unname(totals) - base,
    pct_vs_lpjml = if (base > 0) {
      100 * (unname(totals) - base) / base
    } else {
      NA_real_
    },
    delta_vs_ipcc_t = unname(totals) - ipcc_total,
    pct_vs_ipcc = if (ipcc_total > 0) {
      100 * (unname(totals) - ipcc_total) / ipcc_total
    } else {
      NA_real_
    }
  )
}

# ---- Private helpers: runnable examples -------------------------------------

.nh3w_example_attach <- function() {
  x <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~n_input_t, ~fert_type,
    -3.75, 40.25, 2010L, 10,         "Liquid",
     0.25, 52.25, 2010L, 10,         "Liquid"
  )
  wind <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~windspeed_ms,
    -3.75, 40.25, 2010L, 1L,     2.8,
    -3.75, 40.25, 2010L, 7L,     3.2,
     0.25, 52.25, 2010L, 1L,     6.4,
     0.25, 52.25, 2010L, 7L,     4.8
  )
  attach_nh3_windspeed(x, wind = wind)
}

.nh3w_example_diagnose <- function() {
  x <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~n_input_t, ~fert_type, ~manner_fertiliser,
    ~rainfall_mm, ~irrigated, ~technique, ~system, ~temp_c,
    ~incorporation_delay_h, ~species,
    -3.75, 40.25, 2010L, 10, "Liquid", "cattle_slurry",
    40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle",
     0.25, 52.25, 2010L, 10, "Liquid", "cattle_slurry",
    40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle",
    -68.75, -51.75, 2010L, 10, "Liquid", "cattle_slurry",
    40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle"
  )
  wind <- tibble::tribble(
    ~lon,   ~lat,   ~year, ~month, ~windspeed_ms,
    -3.75,   40.25, 2010L, 1L,     3.0,
     0.25,   52.25, 2010L, 1L,     5.5,
    -68.75, -51.75, 2010L, 1L,     9.2
  )
  diagnose_nh3_wind_driver(x, wind = wind)
}

# Time-series stability check (internal-consistency archetype).
#
# WHEP's own production series should be smooth; a single year that deviates
# sharply from its local neighbourhood is a candidate bug (bad gap-fill, a unit
# slip in one year, a boundary artifact) even when each year looks fine on its
# own. This needs NO external ground truth - it flags discontinuities within
# WHEP itself, across all years, for the top-N producers of each crop.
#
# Usage:
#   Rscript validation/stability.R         (uses the cached WHEP production)
# Config via env: VAL_CROPS, VAL_N_COUNTRIES, VAL_YEAR_MIN/MAX, VAL_STAB_THRESH.

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".")
    library(dplyr)
  })
  source("validation/validate.R")
}

# Reference value for spike detection: median of a year's immediate neighbours
# (excludes the year itself, so a one-year spike/dip stands out). x is ordered
# by year within the group.
.neighbor_median <- function(x) {
  n <- length(x)
  vapply(
    seq_len(n),
    function(i) {
      idx <- c(i - 1L, i + 1L)
      idx <- idx[idx >= 1L & idx <= n]
      nb <- x[idx]
      nb <- nb[!is.na(nb) & is.finite(nb)]
      if (length(nb) == 0L) NA_real_ else stats::median(nb)
    },
    numeric(1)
  )
}

.parse_crop_list <- function(raw) {
  parts <- trimws(strsplit(raw, ",")[[1L]])
  parts[nzchar(parts)]
}

detect_stability_spikes <- function(
  production,
  lookups = whep_validation_lookups(),
  crops = c("Wheat", "Rice", "Maize (corn)"),
  n_countries = 5L,
  thresh = 0.4
) {
  n_countries <- suppressWarnings(as.integer(n_countries))
  thresh <- suppressWarnings(as.numeric(thresh))
  if (length(n_countries) != 1L || is.na(n_countries) || n_countries < 1L) {
    cli::cli_abort("{.arg n_countries} must be a positive integer.")
  }
  if (length(thresh) != 1L || !is.finite(thresh) || thresh < 0) {
    cli::cli_abort("{.arg thresh} must be a finite non-negative number.")
  }

  crop_codes <- lookups$items_prod |>
    dplyr::transmute(
      item_name = .data$item_prod,
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code))
    ) |>
    dplyr::filter(.data$item_name %in% crops, !is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE)

  iso_by_area <- lookups$regions |>
    dplyr::transmute(
      area_code = suppressWarnings(as.integer(.data$code)),
      area_iso3 = .data$iso3c
    ) |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$area_iso3)) |>
    dplyr::distinct(.data$area_code, .keep_all = TRUE)

  series <- production |>
    .attach_area_from_polity() |>
    dplyr::mutate(
      area_code = suppressWarnings(as.integer(.data$area_code)),
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code)),
      year = suppressWarnings(as.integer(.data$year)),
      value = as.numeric(.data$value)
    ) |>
    dplyr::filter(
      .data$unit == "tonnes",
      .data$item_prod_code %in% crop_codes$item_prod_code,
      is.finite(.data$value),
      .data$value > 0
    ) |>
    dplyr::inner_join(iso_by_area, by = "area_code", na_matches = "never") |>
    dplyr::inner_join(
      crop_codes,
      by = "item_prod_code",
      na_matches = "never"
    ) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("area_iso3", "item_name", "year")
    )

  if (nrow(series) == 0L) {
    return(tibble::tibble(
      area_iso3 = character(),
      item_name = character(),
      year = integer(),
      value = numeric(),
      local_median = numeric(),
      deviation_pct = numeric()
    ))
  }

  # keep the top-N producers (by max output) per crop
  top_keys <- series |>
    dplyr::summarise(
      peak = max(.data$value),
      .by = c("area_iso3", "item_name")
    ) |>
    dplyr::slice_max(.data$peak, n = n_countries, by = "item_name") |>
    dplyr::select("area_iso3", "item_name")

  series |>
    dplyr::inner_join(
      top_keys,
      by = c("area_iso3", "item_name"),
      na_matches = "never"
    ) |>
    dplyr::arrange(.data$area_iso3, .data$item_name, .data$year) |>
    dplyr::mutate(
      local_median = .neighbor_median(.data$value),
      rel = .data$value / .data$local_median - 1,
      .by = c("area_iso3", "item_name")
    ) |>
    dplyr::filter(
      is.finite(.data$rel),
      abs(.data$rel) > thresh,
      .data$local_median > 0
    ) |>
    dplyr::transmute(
      .data$area_iso3,
      .data$item_name,
      .data$year,
      value = round(.data$value),
      local_median = round(.data$local_median),
      deviation_pct = round(100 * .data$rel, 1)
    ) |>
    dplyr::arrange(dplyr::desc(abs(.data$deviation_pct)))
}

main <- function() {
  crops <- .parse_crop_list(Sys.getenv("VAL_CROPS", "Wheat,Rice,Maize (corn)"))
  n_countries <- suppressWarnings(
    as.integer(Sys.getenv("VAL_N_COUNTRIES", "5"))
  )
  year_min <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MIN", "1970")))
  year_max <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MAX", "2010")))
  # Flag a year whose value is >threshold away from its 3-year local median.
  thresh <- suppressWarnings(as.numeric(Sys.getenv("VAL_STAB_THRESH", "0.4")))
  if (is.na(year_min) || is.na(year_max) || year_min > year_max) {
    cli::cli_abort("Invalid VAL_YEAR_MIN / VAL_YEAR_MAX window.")
  }

  cache_path <- sprintf(
    ".whep_cache/primary_prod_%d_%d.rds",
    year_min,
    year_max
  )
  if (!file.exists(cache_path)) {
    cli::cli_abort("No cached WHEP production at {.path {cache_path}}.")
  }
  production <- readRDS(cache_path)
  lookups <- whep_validation_lookups()
  n_crops <- lookups$items_prod |>
    dplyr::transmute(
      item_name = .data$item_prod,
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code))
    ) |>
    dplyr::filter(.data$item_name %in% crops, !is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_prod_code) |>
    nrow()

  flagged <- detect_stability_spikes(
    production,
    lookups = lookups,
    crops = crops,
    n_countries = n_countries,
    thresh = thresh
  )

  cat(sprintf(
    "METRIC n_discontinuities=%d threshold=%.0f%% crops=%d top_n=%d years=%d-%d\n",
    nrow(flagged),
    100 * thresh,
    n_crops,
    n_countries,
    year_min,
    year_max
  ))
  cat("\nDISCONTINUITIES_JSON_START\n")
  cat(jsonlite::toJSON(
    flagged,
    dataframe = "rows",
    auto_unbox = TRUE,
    pretty = TRUE
  ))
  cat("\nDISCONTINUITIES_JSON_END\n")
}

if (sys.nframe() == 0L) {
  main()
}

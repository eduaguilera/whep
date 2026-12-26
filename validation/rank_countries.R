# Rank the top-N production countries for a set of crops, to seed the
# subnational-validation subagents (one per country).
#
# Builds (and caches) WHEP production, ranks countries by total tonnes of the
# requested crops in a ranking year, excludes FAO aggregates (keeps only real
# ISO3 countries), and prints a COUNTRIES_JSON block for the workflow to parse.
#
# Config via env vars (all optional):
#   VAL_CROPS=Wheat,Rice,Maize  VAL_N_COUNTRIES=5
#   VAL_YEAR_MIN=1970  VAL_YEAR_MAX=2010  VAL_RANK_YEAR=2010

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".")
    library(dplyr)
  })
  source("validation/validate.R")
}

.parse_rank_config <- function(
  crops_raw = Sys.getenv("VAL_CROPS", "Wheat,Rice,Maize (corn)"),
  n_raw = Sys.getenv("VAL_N_COUNTRIES", "5"),
  ymin_raw = Sys.getenv("VAL_YEAR_MIN", "1970"),
  ymax_raw = Sys.getenv("VAL_YEAR_MAX", "2010"),
  ryear_raw = Sys.getenv("VAL_RANK_YEAR", "2010")
) {
  crops <- trimws(strsplit(crops_raw, ",")[[1L]])
  crops <- crops[nzchar(crops)]
  if (length(crops) == 0L) {
    cli::cli_abort("VAL_CROPS must list at least one crop.")
  }
  n_countries <- suppressWarnings(as.integer(n_raw))
  year_min <- suppressWarnings(as.integer(ymin_raw))
  year_max <- suppressWarnings(as.integer(ymax_raw))
  rank_year <- suppressWarnings(as.integer(ryear_raw))
  if (is.na(n_countries) || n_countries < 1L) {
    cli::cli_abort("VAL_N_COUNTRIES must be a positive integer.")
  }
  if (is.na(year_min) || is.na(year_max) || year_min > year_max) {
    cli::cli_abort("Invalid VAL_YEAR_MIN / VAL_YEAR_MAX window.")
  }
  if (is.na(rank_year) || rank_year < year_min || rank_year > year_max) {
    cli::cli_abort(
      "VAL_RANK_YEAR ({rank_year}) must lie within [{year_min}, {year_max}]."
    )
  }
  list(
    crops = crops,
    n_countries = n_countries,
    year_min = year_min,
    year_max = year_max,
    rank_year = rank_year
  )
}

rank_top_countries <- function(
  production,
  lookups = whep_validation_lookups(),
  crops = c("Wheat", "Rice", "Maize (corn)"),
  rank_year = 2010L,
  n_countries = 5L
) {
  crop_codes <- lookups$items_prod |>
    dplyr::transmute(
      item_name = .data$item_prod,
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code))
    ) |>
    dplyr::filter(.data$item_name %in% crops, !is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE)
  if (nrow(crop_codes) == 0L) {
    cli::cli_abort(
      "No requested crops matched items_prod_full: {.val {crops}}."
    )
  }

  iso_by_area <- lookups$regions |>
    dplyr::transmute(
      area_code = suppressWarnings(as.integer(.data$code)),
      iso3 = .data$iso3c,
      name = .data$polity_name
    ) |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$iso3)) |>
    dplyr::distinct(.data$area_code, .keep_all = TRUE)

  production |>
    .attach_area_from_polity() |>
    dplyr::mutate(
      area_code = suppressWarnings(as.integer(.data$area_code)),
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code)),
      year = suppressWarnings(as.integer(.data$year)),
      value = as.numeric(.data$value)
    ) |>
    dplyr::filter(
      .data$unit == "tonnes",
      .data$year == as.integer(rank_year),
      .data$item_prod_code %in% crop_codes$item_prod_code,
      is.finite(.data$value),
      .data$value > 0
    ) |>
    dplyr::inner_join(iso_by_area, by = "area_code", na_matches = "never") |>
    dplyr::summarise(
      total = sum(.data$value),
      .by = c("area_code", "iso3", "name")
    ) |>
    dplyr::slice_max(.data$total, n = n_countries, with_ties = FALSE) |>
    dplyr::arrange(dplyr::desc(.data$total))
}

.build_countries_payload <- function(
  crops,
  year_min,
  year_max,
  rank_year,
  top
) {
  list(
    crops = I(as.character(crops)),
    year_min = year_min,
    year_max = year_max,
    rank_year = rank_year,
    countries = dplyr::transmute(top, .data$iso3, .data$name, .data$area_code)
  )
}

main <- function() {
  cfg <- .parse_rank_config()
  production <- harness_build_or_cache(
    sprintf(".whep_cache/primary_prod_%d_%d.rds", cfg$year_min, cfg$year_max),
    function() {
      whep::build_primary_production(
        start_year = cfg$year_min,
        end_year = cfg$year_max
      ) |>
        dplyr::select(
          dplyr::any_of("polity_code"),
          "area_code",
          "item_prod_code",
          "item_cbs_code",
          "year",
          "unit",
          "value"
        )
    }
  )
  lookups <- whep_validation_lookups()
  matched_crops <- lookups$items_prod |>
    dplyr::transmute(
      item_name = .data$item_prod,
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code))
    ) |>
    dplyr::filter(
      .data$item_name %in% cfg$crops,
      !is.na(.data$item_prod_code)
    ) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE) |>
    dplyr::pull("item_name")

  top <- rank_top_countries(
    production,
    lookups = lookups,
    crops = cfg$crops,
    rank_year = cfg$rank_year,
    n_countries = cfg$n_countries
  )
  payload <- .build_countries_payload(
    crops = matched_crops,
    year_min = cfg$year_min,
    year_max = cfg$year_max,
    rank_year = cfg$rank_year,
    top = top
  )

  cat("COUNTRIES_JSON_START\n")
  cat(jsonlite::toJSON(
    payload,
    dataframe = "rows",
    auto_unbox = TRUE,
    pretty = TRUE
  ))
  cat("\nCOUNTRIES_JSON_END\n")
}

if (sys.nframe() == 0L) {
  main()
}

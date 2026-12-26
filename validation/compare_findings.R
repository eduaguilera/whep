# Compare subnational-derived national totals against WHEP national production.
#
# Reads per-country findings files written by the discover subagents
# (validation/cache/findings/<iso3>.json) plus the cached WHEP production,
# resolves each (country, crop, year) to a WHEP value, and judges the ratio.
# Prints a VERDICTS_JSON block.
#
# Findings files are written by agents (not schema-checked by the workflow
# runtime), so validation lives HERE, at the point of use - see read_findings().
# Each finding must have: country_iso3, crop, year, value (national total summed
# from subnational units), unit, basis, source, url.
#
# Usage:
#   Rscript validation/compare_findings.R [findings_dir_or_file]
#   (defaults to validation/cache/findings; respects VAL_YEAR_MIN/VAL_YEAR_MAX)

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".")
    library(dplyr)
  })
  source("validation/validate.R")
}

.normalize_finding_tbl <- function(parsed) {
  if (length(parsed) == 0L) {
    return(NULL)
  }
  if (!is.data.frame(parsed)) {
    if (!is.list(parsed) || is.null(names(parsed))) {
      return(NULL)
    }
    parsed <- lapply(parsed, function(x) if (is.null(x)) NA_character_ else x)
  }
  tib <- tibble::as_tibble(parsed)
  opt_char <- c("source", "url", "basis")
  for (col in opt_char) {
    if (!rlang::has_name(tib, col)) {
      tib[[col]] <- rep(NA_character_, nrow(tib))
    } else {
      tib[[col]] <- as.character(tib[[col]])
    }
  }
  tib |>
    dplyr::mutate(
      country_iso3 = as.character(.data$country_iso3),
      crop = as.character(.data$crop),
      year = suppressWarnings(as.integer(.data$year)),
      value = suppressWarnings(as.numeric(.data$value)),
      unit = as.character(.data$unit)
    )
}

# Read findings from a directory of per-country JSON files (or a single file),
# validating required columns at the point of use.
read_findings <- function(path) {
  if (!dir.exists(path) && !file.exists(path)) {
    cli::cli_abort("Findings path not found: {.path {path}}.")
  }
  files <- if (dir.exists(path)) {
    list.files(path, pattern = "\\.json$", full.names = TRUE)
  } else {
    path
  }
  if (length(files) == 0L) {
    cli::cli_abort("No JSON findings files found at {.path {path}}.")
  }
  required <- c("country_iso3", "crop", "year", "value", "unit")
  rows <- files |>
    purrr::map(function(f) {
      parsed <- jsonlite::fromJSON(f, simplifyDataFrame = TRUE)
      if (length(parsed) == 0L) {
        return(NULL)
      }
      raw_names <- names(parsed)
      missing <- setdiff(required, raw_names)
      if (length(missing) > 0L) {
        cli::cli_warn("Skipping {.file {f}}: missing {.val {missing}}.")
        return(NULL)
      }
      .normalize_finding_tbl(parsed)
    }) |>
    purrr::compact()
  if (length(rows) == 0L) {
    cli::cli_abort("No valid findings found at {.path {path}}.")
  }
  out <- dplyr::bind_rows(rows) |>
    dplyr::filter(
      is.finite(.data$value),
      !is.na(.data$year),
      !is.na(.data$crop),
      nzchar(trimws(.data$crop)),
      !is.na(.data$country_iso3),
      nzchar(trimws(.data$country_iso3)),
      !is.na(.data$unit),
      nzchar(trimws(.data$unit))
    )
  if (nrow(out) == 0L) {
    cli::cli_abort("All findings rows dropped (bad value or missing keys).")
  }
  cli::cli_alert_info(
    "Loaded {nrow(out)} finding{?s} from {length(rows)} file{?s}."
  )
  out
}

compare_findings_to_whep <- function(
  findings,
  production,
  lookups = whep_validation_lookups()
) {
  for (col in c("source", "url", "basis")) {
    if (!rlang::has_name(findings, col)) {
      findings[[col]] <- rep(NA_character_, nrow(findings))
    }
  }
  findings <- findings |>
    dplyr::mutate(
      year = suppressWarnings(as.integer(.data$year)),
      crop_lc = tolower(.data$crop),
      probe_id = .make_unique_probe_ids(sprintf(
        "sub-%s-%s-%d",
        .data$country_iso3,
        .data$crop_lc,
        .data$year
      ))
    )

  items <- lookups$items_prod |>
    dplyr::transmute(
      crop_lc = tolower(.data$item_prod),
      item_name = .data$item_prod
    ) |>
    dplyr::filter(!is.na(.data$crop_lc)) |>
    dplyr::distinct(.data$crop_lc, .keep_all = TRUE)

  probes <- findings |>
    dplyr::left_join(items, by = "crop_lc", na_matches = "never") |>
    dplyr::transmute(
      .data$probe_id,
      pool = "subnational",
      layer = "production",
      area_iso3 = .data$country_iso3,
      item_name = dplyr::coalesce(.data$item_name, .data$crop),
      .data$year,
      element = NA_character_,
      # Extraction matches WHEP production rows, which are in tonnes. The
      # finding's own unit (e.g. Mt) is kept as gt_unit below; the judge
      # canonicalises across them.
      unit = "tonnes"
    )

  corpus <- findings |>
    dplyr::transmute(
      .data$probe_id,
      gt_value = as.numeric(.data$value),
      gt_unit = .data$unit,
      source = as.character(.data$source),
      url = as.character(.data$url),
      definition = as.character(.data$basis),
      tolerance_pct = 10,
      confidence = "medium"
    )

  run_validation(probes, list(production = production), corpus, lookups)
}

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  findings_path <- if (length(args) >= 1L) {
    args[[1L]]
  } else {
    "validation/cache/findings"
  }
  year_min <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MIN", "1970")))
  year_max <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MAX", "2010")))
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
  findings <- read_findings(findings_path)
  verdicts <- compare_findings_to_whep(
    findings,
    production,
    whep_validation_lookups()
  )

  cat("VERDICTS_JSON_START\n")
  cat(jsonlite::toJSON(
    verdicts,
    dataframe = "rows",
    auto_unbox = TRUE,
    pretty = TRUE
  ))
  cat("\nVERDICTS_JSON_END\n")
}

if (sys.nframe() == 0L) {
  main()
}

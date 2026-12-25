# Build inst/extdata/cropgrids_fallow_land.csv: per-(area_code, item_cbs_code)
# crop PHYSICAL area WITH rotational fallow attributed to crops (the AEZ-grid
# fallow-inclusive companion of cropgrids_land.csv).
#
# Method: cropped physical area = CROPGRIDS national (cropgrids_land.csv). The
# fallow MAGNITUDE per country = FAOSTAT "Land with temporary fallow" (Land Use
# item 6640, reported separately from temporary meadows/pastures, so it excludes
# fodder). It is distributed to crops by gridded_fallow_weights(): each grid
# cell's rainfed crop area x crop-by-agro-climatic-zone propensity (GAEZ LGP +
# thermal), summed to country x item -> rainfed dryland cereals and rainfed
# monsoon rice get fallow; irrigated/continuous and perennial crops do not.
# build_cropgrids_land_extension(source = "cropgrids_fallow") then applies the
# resulting physical/harvested ratio to WHEP harvested area in every year.
#
# Inputs: the cropgrids-land pin and shipped fallow_propensity.csv; the grid-aez
# pin (built by data-raw/grid_aez.R, read by gridded_fallow_weights()); the spatialization
# inputs (<l_files>/whep/inputs via WHEP_LFILES_INPUT_DIR); and the
# faostat-landuse pin (FAOSTAT Land Use RL domain), via whep_read_file().

library(dplyr)
library(data.table)
library(readr)
devtools::load_all(".")

input_dir <- {
  val <- Sys.getenv("WHEP_LFILES_INPUT_DIR", unset = "")
  if (nzchar(val)) {
    val
  } else {
    file.path(getwd(), "LPJmL_inputs", "whep", "inputs")
  }
}
ref_year <- {
  val <- Sys.getenv("WHEP_CROPGRIDS_FALLOW_YEAR", unset = "")
  if (!nzchar(val)) {
    2020L
  } else {
    yr <- suppressWarnings(as.integer(val))
    if (is.na(yr) || !grepl("^[0-9]{4}$", trimws(val))) {
      cli::cli_abort(c(
        "Invalid {.envvar WHEP_CROPGRIDS_FALLOW_YEAR} value.",
        "x" = "Expected a 4-digit integer year, got {.val {val}}."
      ))
    }
    yr
  }
}

.ensure_ref_year_polity <- function(df, year) {
  if ("polity_code" %in% names(df)) {
    return(df)
  }
  df |>
    dplyr::filter(!is.na(.data$area_code), .data$area_code < 1000L) |>
    dplyr::mutate(year = as.integer(year)) |>
    whep::add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::select(-dplyr::any_of(c("year", "area_code")))
}

cropgrids <- whep::whep_read_file("cropgrids-land")

# Spatialize harvested area for the reference year (crop-level, no CFT agg).
inputs <- whep:::.load_landuse_inputs(
  input_dir,
  list(use_type_constraint = FALSE)
)
avail <- sort(unique(inputs$country_areas$year))
eligible_years <- avail[!is.na(avail) & avail <= ref_year]
if (length(eligible_years) == 0L) {
  cli::cli_abort(c(
    "No available land-use year is at or before {.val {ref_year}}.",
    "x" = "Available years: {.val {avail}}."
  ))
}
ref_year <- max(eligible_years)
message("Reference year: ", ref_year)

cropgrids <- .ensure_ref_year_polity(cropgrids, ref_year)

gridded <- whep::build_gridded_landuse(
  inputs$country_areas,
  inputs$crop_patterns,
  inputs$gridded_cropland,
  inputs$country_grid,
  config = list(
    years = ref_year,
    multicropping = inputs$multicropping,
    n_workers = 1L
  )
)

# map item_prod -> item_cbs per cell (rainfed area is the fallow-weighting base)
prod2cbs <- whep::items_prod_full |>
  dplyr::filter(
    grepl("^[0-9]+$", as.character(.data$item_prod_code)),
    !is.na(.data$item_cbs_code)
  ) |>
  dplyr::transmute(
    item_prod_code = as.integer(.data$item_prod_code),
    item_cbs_code = as.integer(.data$item_cbs_code)
  ) |>
  dplyr::distinct()

gridded_polity <- .ensure_ref_year_polity(gridded, ref_year)
gridded_cbs <- data.table::as.data.table(gridded_polity)[
  data.table::as.data.table(prod2cbs),
  on = "item_prod_code",
  nomatch = 0
][,
  .(rainfed_ha = sum(rainfed_ha, na.rm = TRUE)),
  by = .(lon, lat, polity_code, item_cbs_code)
]

weights <- whep::gridded_fallow_weights(tibble::as_tibble(gridded_cbs))

# FAOSTAT "Temporary fallow" (item 6640), reference year, ha
fallow_total <- whep::whep_read_file("faostat-landuse") |>
  dplyr::filter(
    .data[["Item Code"]] == 6640,
    .data$Element == "Area",
    .data$Year == ref_year
  ) |>
  dplyr::transmute(
    area_code = as.integer(.data[["Area Code"]]),
    fallow_ha = .data$Value * 1000
  ) |>
  dplyr::filter(!is.na(.data$fallow_ha), .data$fallow_ha > 0) |>
  .ensure_ref_year_polity(ref_year)

cropgrids_fallow_land <- whep::attribute_fallow_to_crops(
  cropgrids,
  tibble::as_tibble(fallow_total),
  weights
) |>
  dplyr::transmute(
    polity_code = as.character(.data$polity_code),
    item_cbs_code = as.integer(.data$item_cbs_code),
    physical_ha = round(.data$physical_ha, 1),
    harvested_ha = round(.data$harvested_ha, 1)
  ) |>
  dplyr::filter(.data$harvested_ha > 0) |>
  dplyr::arrange(.data$polity_code, .data$item_cbs_code)

readr::write_csv(
  cropgrids_fallow_land,
  here::here("inst", "extdata", "cropgrids_fallow_land.csv")
)

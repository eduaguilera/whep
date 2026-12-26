suppressPackageStartupMessages({
  if (!isNamespaceLoaded("whep")) {
    devtools::load_all(".")
  }
})

.fp_parse_ghg_tier <- function(raw) {
  tier <- suppressWarnings(as.integer(trimws(raw)))
  if (length(tier) != 1L || is.na(tier) || !tier %in% c(1L, 2L)) {
    stop("`WHEP_GHG_TIER` must be 1 or 2.", call. = FALSE)
  }
  tier
}

.fp_attach_names <- function(footprints) {
  out <- footprints
  if (
    !"origin_polity_name" %in% names(out) &&
      "origin_polity_code" %in% names(out)
  ) {
    out <- whep::add_polity_name(
      out,
      polity_col = "origin_polity_code",
      name_col = "origin_polity_name"
    )
  }
  if (
    !"target_polity_name" %in% names(out) &&
      "target_polity_code" %in% names(out)
  ) {
    out <- whep::add_polity_name(
      out,
      polity_col = "target_polity_code",
      name_col = "target_polity_name"
    )
  }
  out |>
    whep::add_item_cbs_name(
      name_column = "origin_item_name",
      code_column = "origin_item"
    ) |>
    whep::add_item_cbs_name(
      name_column = "target_item_name",
      code_column = "target_item"
    )
}

# Years to process
years <- c(1986, 1987)
grassland_metric <- tolower(Sys.getenv("WHEP_GRASSLAND_METRIC", "occupation"))
usable_grass_yield_dm_t_ha <- as.numeric(
  Sys.getenv("WHEP_USABLE_GRASS_YIELD_DM_T_HA", "2.06")
)

if (!grassland_metric %in% c("occupation", "active_grazing")) {
  stop(
    "`WHEP_GRASSLAND_METRIC` must be \"occupation\" or \"active_grazing\".",
    call. = FALSE
  )
}
if (is.na(usable_grass_yield_dm_t_ha) || usable_grass_yield_dm_t_ha <= 0) {
  stop(
    "`WHEP_USABLE_GRASS_YIELD_DM_T_HA` must be a positive number.",
    call. = FALSE
  )
}

# Land extension source for crops:
#   "spatial_physical" per-cell physical cropland from the gridded land-use
#                      pipeline (apportions LUH2 cropland by harvested share)
#   "cropgrids"        per-crop physical cropland from CROPGRIDS (harvested area
#                      x per-crop physical/harvested ratio; corrects
#                      double-cropping per crop, e.g. rice)
#   "cropgrids_fallow" (default) as "cropgrids" plus rotational fallow attributed
#                      to crops (FAOSTAT temporary fallow split by rainfed x
#                      propensity)
#   "hayr"             land occupation in hectare-years: active growing
#                      occupation (harvested area x MIRCA cycle length, counting
#                      every harvest) plus attributed rotational fallow. Measures
#                      land-TIME tied up, distinct from the physical-area methods;
#                      perennials/long-cycle crops occupy more land-time per
#                      hectare, short single-cropped crops less.
# Grassland always comes from the native grassland extension
# (build_grassland_land_extension); no external pin is needed.
crop_land_source <- tolower(
  Sys.getenv("WHEP_CROP_LAND_SOURCE", "cropgrids_fallow")
)
valid_sources <- c(
  "spatial_physical",
  "cropgrids",
  "cropgrids_fallow",
  "hayr"
)
if (!crop_land_source %in% valid_sources) {
  stop(
    paste0(
      "`WHEP_CROP_LAND_SOURCE` must be one of: ",
      paste(valid_sources, collapse = ", "),
      "."
    ),
    call. = FALSE
  )
}

# Environmental pressure traced through the supply chain:
#   "land" (default) physical/occupation land use (ha or ha-yr), assembled from
#                    the crop and grassland land extensions below.
#   "ghg"            livestock greenhouse-gas emissions (kg CO2e) from the IPCC
#                    enteric + manure pipeline (build_livestock_ghg_extension).
#   "energy"         livestock energy-use CO2 (kg CO2e) for meat production from
#                    GLEAM (build_energy_co2_extension); keyed on the
#                    same live-animal sectors as "ghg", so the two can be summed.
#   "nitrogen"       embodied nitrogen, selected by WHEP_N_METHOD (issue 663):
#                      "soil_n2o" (default) cropland soil N2O in kg CO2e
#                                 (build_crop_soil_n2o_extension), GWP100 from
#                                 WHEP_GHG_GWP so it is summable with "ghg"
#                      "exceedance" / "within_boundary" / "production"
#                                 embodied N from the SJOS-N chain
#                                 (build_n_exceedance_extension `category`)
# GHG tier (WHEP_GHG_TIER, 1 or 2) and GWP100 standard (WHEP_GHG_GWP, ar6/ar5/
# ar4) follow the multi-method convention; see build_livestock_ghg_extension().
# The manure engine's method levers ride along in its `options`:
# WHEP_MANURE_MMS_REGION (as_available/resolve/global),
# WHEP_MANURE_CLIMATE_SOURCE (assumed/from_data) and WHEP_MANURE_CLIMATE_ZONE
# (Cool/Temperate/Warm). Leave them unset for the published defaults; the
# extension validates whatever it is handed and names the valid values.
#
# WHY "soil_n2o" IS THE DEFAULT and not "exceedance", which reads as the headline
# method: the three exceedance categories are NOT runnable on a bare checkout.
# They need build_n_boundary_exceedance(resolution = "country"), hence
# build_nitrogen_balance(), hence the gridded layers behind WHEP_TYPE_CROPLAND_PATH,
# WHEP_GRIDDED_PASTURE_PATH and WHEP_POLITY_FRACTION_PATH.
# read_critical_n() fetches its own archive from Zenodo, but those balance inputs
# do not. So the runnable option is the default and the branch below refuses the
# others up front, naming the missing layer, rather than failing deep inside the
# balance. Set WHEP_N_METHOD explicitly once the layers are in place.
pressure <- tolower(Sys.getenv("WHEP_FOOTPRINT_PRESSURE", "land"))
valid_pressures <- c("land", "ghg", "energy", "nitrogen")
if (!pressure %in% valid_pressures) {
  stop(
    paste0(
      "`WHEP_FOOTPRINT_PRESSURE` must be one of: ",
      paste(paste0("\"", valid_pressures, "\""), collapse = ", "),
      "."
    ),
    call. = FALSE
  )
}
ghg_tier <- .fp_parse_ghg_tier(Sys.getenv("WHEP_GHG_TIER", "1"))
ghg_gwp <- tolower(Sys.getenv("WHEP_GHG_GWP", "ar6"))
# Which diet rung Tier 2 uses. WHEP resolves a diet per cell and a diet varies
# within a country, so the gridded rung is the default and the national one is
# opt-in. Both read a feed-intake table, which get_feed_intake() BUILDS -- it
# is not a pin -- so the build is started explicitly below and announced,
# rather than being reached silently through a default argument.
ghg_diet <- tolower(Sys.getenv("WHEP_GHG_DIET", "per_cell_feed"))

# An unset lever is dropped rather than passed as "", so an empty list means
# the shipped manure defaults and the published run is untouched.
manure_options <- list(
  mms_region = Sys.getenv("WHEP_MANURE_MMS_REGION", ""),
  climate_source = Sys.getenv("WHEP_MANURE_CLIMATE_SOURCE", ""),
  assumed_climate_zone = Sys.getenv("WHEP_MANURE_CLIMATE_ZONE", "")
)
manure_options <- manure_options[nzchar(unlist(manure_options))]

n_method <- tolower(Sys.getenv("WHEP_N_METHOD", "soil_n2o"))
n_surplus_method <- tolower(
  Sys.getenv("WHEP_N_SURPLUS_METHOD", "harvest_removal")
)
if (pressure == "nitrogen") {
  valid_n <- c("soil_n2o", "exceedance", "within_boundary", "production")
  if (!n_method %in% valid_n) {
    stop(
      paste0(
        "`WHEP_N_METHOD` must be one of: ",
        paste(paste0("\"", valid_n, "\""), collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }
  if (!n_surplus_method %in% c("harvest_removal", "full_balance")) {
    stop(
      paste0(
        "`WHEP_N_SURPLUS_METHOD` must be \"harvest_removal\" or ",
        "\"full_balance\"."
      ),
      call. = FALSE
    )
  }
  # Refuse the exceedance categories up front while their inputs are absent, so
  # the failure names the layer instead of surfacing from inside the balance.
  if (n_method != "soil_n2o") {
    missing_layers <- Filter(
      function(v) !nzchar(Sys.getenv(v)),
      c(
        "WHEP_TYPE_CROPLAND_PATH",
        "WHEP_GRIDDED_PASTURE_PATH"
      )
    )
    if (length(missing_layers) > 0) {
      cli::cli_abort(c(
        "`WHEP_N_METHOD = {n_method}` needs the gridded nitrogen-balance inputs.",
        "x" = "Unset: {.envvar {missing_layers}}.",
        "i" = paste(
          "These reach {.fun build_n_boundary_exceedance} through",
          "{.fun build_nitrogen_balance}; {.fun read_critical_n} fetches its own",
          "archive but the balance inputs are not downloaded."
        ),
        "i" = "{.code WHEP_N_METHOD=soil_n2o} needs none of them."
      ))
    }
  }
}

# Build IO model for selected years.
io <- build_io_model(years = years)

extension_use <- if (pressure == "nitrogen") {
  if (n_method == "soil_n2o") {
    build_crop_soil_n2o_extension(gwp = ghg_gwp) |>
      dplyr::filter(year %in% years) |>
      dplyr::select(year, polity_code, item_cbs_code, impact_u)
  } else {
    # The SJOS-N chain, end to end: balance -> surplus -> exceedance -> extension.
    # `resolution = "country"` is what build_n_exceedance_extension() consumes.
    build_nitrogen_balance() |>
      calculate_n_surplus(method = n_surplus_method) |>
      build_n_boundary_exceedance(resolution = "country") |>
      build_n_exceedance_extension(category = n_method) |>
      dplyr::filter(year %in% years) |>
      dplyr::select(year, polity_code, item_cbs_code, impact_u)
  }
} else if (pressure == "ghg") {
  ghg_data <- list()
  if (ghg_tier == 2L && ghg_diet != "uniform_medium") {
    cli::cli_inform(c(
      "Tier 2 needs a feed-intake table for {.val {ghg_diet}}.",
      i = "Building it with {.fun get_feed_intake}; this is the feed
           allocation, not a pin, and takes a long time.",
      i = "Set {.envvar WHEP_GHG_DIET} to {.val uniform_medium} to skip it and
           assume the IPCC {.val Medium} diet instead."
    ))
    ghg_data$feed_intake <- get_feed_intake(
      grain = if (ghg_diet == "per_cell_feed") "local" else "national"
    )
  }
  build_livestock_ghg_extension(
    tier = ghg_tier,
    gwp = ghg_gwp,
    method_diet = ghg_diet,
    options = manure_options,
    data = ghg_data
  ) |>
    dplyr::filter(year %in% years) |>
    dplyr::select(year, polity_code, item_cbs_code, impact_u)
} else if (pressure == "energy") {
  build_energy_co2_extension() |>
    dplyr::filter(year %in% years) |>
    dplyr::select(year, polity_code, item_cbs_code, impact_u)
} else {
  crop_land <- if (crop_land_source %in% c("cropgrids", "cropgrids_fallow")) {
    build_cropgrids_land_extension(source = crop_land_source) |>
      dplyr::filter(year %in% years)
  } else if (crop_land_source == "hayr") {
    build_hayr_land_extension() |>
      dplyr::filter(year %in% years)
  } else {
    input_dir <- Sys.getenv(
      "WHEP_LFILES_INPUT_DIR",
      file.path(getwd(), "LPJmL_inputs", "whep", "inputs")
    )
    get_crop_land_extension(input_dir = input_dir, years = years)
  }

  grass_land <- build_grassland_land_extension(
    grassland_metric = grassland_metric,
    usable_grass_yield_dm_t_ha = usable_grass_yield_dm_t_ha
  ) |>
    dplyr::filter(year %in% years) |>
    dplyr::select(year, polity_code, item_cbs_code, impact_u)

  dplyr::bind_rows(crop_land, grass_land)
}

# Trace the chosen extension through the supply chain for all selected years.
footprints <- build_footprint(extension_use, io = io)

.fp_attach_names(footprints)

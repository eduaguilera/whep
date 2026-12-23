#' Build gridded livestock dataset
#'
#' @description
#' Disaggregate country-level FAOSTAT livestock stocks and emissions to a
#' 0.5-degree grid. Each species group uses a tailored spatial proxy:
#'
#' - **Ruminants** (cattle, buffalo, sheep/goats, equines): LUH2
#'   managed pasture (`pastr`) plus rangeland (`range`), optionally
#'   weighted by a static manure-intensity reference (West et al. 2014).
#' - **Confined animals** (pigs, poultry): LUH2 aggregate cropland,
#'   reflecting intensive farming co-location with crop production.
#' - **Range specialists** (camels): LUH2 rangeland only.
#' - **Mixed** (other animals): 50/50 blend of pasture and cropland.
#'
#' For each country, year, and species group the function distributes the
#' national total proportionally to cell-level proxy weights:
#'
#' \deqn{\text{cell} = \frac{w_i}{\sum_{j \in \text{country}} w_j}
#'       \times T_{\text{country}}}
#'
#' where \eqn{w_i} is the proxy weight in cell \eqn{i} (land-use
#' hectares times optional reference-pattern intensity) and \eqn{T} is
#' the country total (heads or emissions).
#'
#' ## Methodology
#'
#' Livestock spatialization is not covered by LandInG (Ostberg et al.
#' 2023), which focuses on crops only. The approach here extends the
#' LandInG framework by using the same LUH2-based spatial proxies
#' (pasture, rangeland, cropland) for livestock distribution.
#'
#' Country-level data comes from [build_primary_production()] (stocks)
#' and the `faostat-emissions-livestock` pin (CH4/N2O emissions), with
#' predecessor redistribution and pre-1961 backfill already applied.
#'
#' The Zenodo livestock density input (Heinke 2025,
#' doi:10.5281/zenodo.14946695) provides an alternative calibrated
#' LSU/ha reference for use with the `glw_density` parameter.
#'
#' ## Data sources and references
#'
#' | Source | Use |
#' |--------|-----|
#' | FAOSTAT Production_Livestock (FAO 2024) | Country-level heads |
#' | FAOSTAT Emissions_livestock (FAO 2024) | Enteric CH4, manure CH4/N2O |
#' | LUH2 v2h (Hurtt et al. 2020) | Time-varying pasture + cropland |
#' | West et al. (2014) | Static manure-N intensity reference |
#' | GLW3 (Gilbert et al. 2018) | Species-specific density (optional) |
#' | Heinke (2025) | Calibrated LSU/ha density (optional) |
#' | IPCC 2006/2019 | N-excretion rates, emission factors |
#'
#' @param livestock_data A tibble with country-level livestock data.
#'   Required columns:
#'   - `year`: Integer year.
#'   - `polity_code` (native) or `area_code` (legacy): Territorial unit key.
#'     When both `livestock_data` and `country_grid` supply `polity_code`,
#'     allocation joins and groups natively on `(polity_code, year)` without
#'     converting through `area_code`.
#'   - `species_group`: Livestock functional-type name (e.g.
#'     `"cattle"`, `"pigs"`, `"poultry"`).
#'   - `heads`: Live animal count (number of head).
#'   Any additional numeric columns (e.g. `enteric_ch4_kt`,
#'   `manure_ch4_kt`, `manure_n2o_kt`, `manure_n_mg`) are
#'   distributed to the grid using the same proportional weights
#'   as `heads`.
#' @param gridded_pasture A tibble with annual gridded pasture extent.
#'   Required columns:
#'   - `lon`, `lat`: Cell centre coordinates (0.5 degree).
#'   - `year`: Integer year.
#'   - `pasture_ha`: Managed pasture area in hectares (LUH2 `pastr`).
#'   - `rangeland_ha`: Rangeland area in hectares (LUH2 `range`).
#' @param gridded_cropland A tibble with annual gridded cropland extent.
#'   Required columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `year`: Integer year.
#'   - `cropland_ha`: Total cropland area in hectares.
#' @param country_grid A tibble mapping grid cells to countries.
#'   Required columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `polity_code` (native) or `area_code` (legacy): Territorial unit key.
#'   - `cell_area_frac` (or `polity_frac`, `area_frac`, `country_frac`):
#'     This polity compartment's share of the physical cell, a partition
#'     summing to 1 over the polities that overlap the cell. Required: a
#'     grid carrying no share is refused, because defaulting it to 1 gives
#'     a border cell wholly to one polity. Pass 1 only where the polity
#'     does own the whole cell. A land fraction (`landfrac`) is a
#'     different quantity and is refused rather than reinterpreted.
#'   Optional columns:
#'   - `polycell_id`, `cell_id`: Stable compartment/cell identifiers
#'     preserved in outputs when present.
#'   - `year` or validity intervals (`valid_from`/`valid_to`,
#'     `start_year`/`end_year`, `from_year`/`to_year`) for historical,
#'     time-varying polity overlays. The start bound is inclusive; the end
#'     bound is **exclusive at a succession** and **inclusive at the open
#'     end**, so 2014 selects `"RUS-2014-2025"` and not `"RUS-1991-2014"`,
#'     while 2025 still selects `"RUS-2014-2025"` because no later interval of
#'     that compartment follows it. See [polities] for the full rule.
#'
#'   A `livestock_data` row whose `area_code` has no cell in a year, but
#'   whose [polity_area_crosswalk] bucket does, is folded onto that bucket
#'   for that year (and summed with any row already there), with a message.
#'   A bucket-keyed grid holds Sudan and South Sudan only as 206, while the
#'   livestock table keys them on 276 and 277 from 2012. A code with cells of
#'   its own is never folded.
#' @param species_proxy A tibble mapping each `species_group` to its
#'   spatial proxy type: `"pasture"`, `"cropland"`, `"rangeland"`, or
#'   `"mixed"`.
#'   Required columns:
#'   - `species_group`: Group name (must match `livestock_data`).
#'   - `spatial_proxy`: One of `"pasture"`, `"cropland"`,
#'     `"rangeland"`, or `"mixed"`.
#'   If `NULL`, a default mapping is used (see Details).
#' @param manure_pattern A tibble with static manure-intensity
#'   weights (e.g. from West et al. 2014). Optional.
#'   Expected columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `manure_intensity`: Relative intensity (kg N per ha or
#'     similar). Values are used multiplicatively with the
#'     land-use proxy.
#'   If `NULL`, land-use weights are used alone.
#' @param glw_density A tibble with species-specific gridded
#'   livestock density from GLW3 (Gilbert et al. 2018). Required when
#'   `proxy_method = "glw3"`; ignored, with a warning, under
#'   `proxy_method = "luh2"`.
#'   Expected columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `species_group`: Must match `livestock_data`.
#'   - `density`: Heads per cell (reference year ~2010).
#'   - `glw_variant`: Optional, `"DA"` or `"AW"`; [read_glw_density()]
#'     always supplies it. A table mixing the two products is refused,
#'     since one recorded label cannot describe both geographies.
#'   Under `"glw3"` it **replaces** the LUH2 proxy for every group, still
#'   masked by that year's LUH2 extent so a cell whose land use has gone
#'   receives nothing.
#' @param grass_productivity A tibble with grass productivity per cell
#'   (`lon`, `lat`, `grass_npp`) from [read_lpjml_grass_productivity()].
#'   Optional. When provided, it multiplies the `pasture`/`rangeland`
#'   (grazer) proxy weights so animals follow grass production rather than
#'   area alone; cropland/mixed proxies are unaffected. If `NULL`, area
#'   proxies are used alone.
#' @param years Integer vector of years to spatialize. If `NULL`
#'   (default), all years present in `livestock_data` are processed.
#'   When supplied, `livestock_data`, `gridded_pasture`, and
#'   `gridded_cropland` are filtered to this set before processing.
#' @param proxy_method Which spatial proxy carries the within-country
#'   weight: `"luh2"` (default) or `"glw3"`, validated with
#'   [rlang::arg_match()]. They are alternatives, never fallbacks: under
#'   `"glw3"` a `NULL` `glw_density`, or a `species_group` that table has
#'   no positive cell for, aborts instead of quietly reverting to the LUH2
#'   proxy. The resolved value is recorded per row in
#'   `method_livestock_proxy`. See *Which livestock proxy the weights come
#'   from*.
#' @param area_key Which area code the output is keyed on: `"grid"`
#'   (default, the reporting codes `livestock_data` and `country_grid` are
#'   keyed on) or `"polity_area"` (the [polity_area_crosswalk] bucket
#'   national tables are aggregated on). See
#'   [build_gridded_landuse()]'s *Which area code the output is keyed on*.
#' @param polity_support The UNFOLDED polity support, used to reconcile
#'   `livestock_data`'s polity vintage with a year-aware `country_grid`'s
#'   before the match is judged. `NULL` (default) skips the reconciliation,
#'   which is correct for a snapshot grid. It cannot be recovered from
#'   `country_grid`: the level-0 fold summarises `polity_code` away, so a grid
#'   alone cannot say which polity holds a cell. [read_polycell_support()]
#'   returns it, and [run_spatialize()] passes it automatically.
#'
#' @return A tibble with gridded livestock data. Columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `polity_code` (native mode, with no `area_code` or bucket columns) or
#'     `area_code` plus `polity_area_code`, `reporting_polity_code`,
#'     `reporting_polity_name`, `reporting_polity_has_geometry` (legacy mode).
#'   - `grid_area_code`: Only under `area_key = "polity_area"`; the
#'     reporting code the engine allocated on.
#'   - `polycell_id`, `cell_id`: Preserved when supplied in
#'     `country_grid`.
#'   - `year`: Integer year.
#'   - `species_group`: Livestock functional type.
#'   - `heads`: Allocated live animal count.
#'   - Any additional numeric columns from `livestock_data`
#'     (e.g. `enteric_ch4_kt`, `manure_ch4_kt`).
#'   - `method_livestock_proxy`: Which proxy produced the weights for
#'     this row, one of `"luh2_area"`, `"luh2_grass"`, `"glw3_da"`,
#'     `"glw3_aw"` (or plain `"glw3"` for a `glw_density` table carrying
#'     no `glw_variant`). Constant within a `(year, species_group)` block.
#'
#' @inheritSection build_gridded_landuse Which area code the output is keyed on
#'
#' @section Which livestock proxy the weights come from:
#' `proxy_method` selects the within-country weight, and every output row
#' records the resolved value in `method_livestock_proxy`:
#'
#' - `"luh2_area"`: LUH2 extent alone (`proxy_method = "luh2"`).
#' - `"luh2_grass"`: LUH2 extent times grass NPP (`proxy_method = "luh2"`
#'   with `grass_productivity` supplied). The grass weighting reaches the
#'   `pasture` and `rangeland` proxies only, so `cropland` and `mixed`
#'   groups in the same call stay `"luh2_area"`. The label is per species
#'   group, not per cell: a grazer cell with no `grass_npp` keeps its area
#'   weight but still travels under `"luh2_grass"`, because what the
#'   column records is the weighting regime the group ran under.
#' - `"glw3_da"` / `"glw3_aw"`: GLW3 density masked by that year's LUH2
#'   extent (`proxy_method = "glw3"`), from the dasymetric or the
#'   areal-weighted product respectively. The two are different
#'   within-country geographies, so the label names which one: it is read
#'   off `glw_density`'s `glw_variant` column, which [read_glw_density()]
#'   stamps, and therefore cannot disagree with the raster the weights
#'   came from. A `glw_density` built by hand, carrying no such column,
#'   travels as plain `"glw3"`.
#'
#' The default stays `"luh2"` even though `"glw3"` is the better-informed
#' proxy. GLW3 now has a data mechanism -- [read_glw_density()], the
#' `WHEP_GLW3_DIR` environment variable and
#' `inst/scripts/download/download_glw3.R` (whep#1000, task T15a-ii) --
#' but it is an opt-in local raster set, so a `"glw3"` default would abort
#' every run on a machine that has not fetched it, and GLW3 covers nine of
#' the eleven species groups (not `camels`, not `other`). This is a
#' deliberate, documented deviation from "the default is the most rigorous
#' available method", of the same shape as the interim `area_key = "grid"`
#' default in `R/spatialize_compartments.R`; whep#1000 task T20 is the gate
#' that revisits it.
#'
#' @section Species groups must be mapped, not guessed:
#' Every `species_group` in `livestock_data` must have a row in
#' `species_proxy`; an unmapped group aborts naming it. It used to fall
#' back to the `"pasture"` proxy silently, so a typo or a new FAOSTAT item
#' was given a grazing distribution with no trace in the output.
#'
#' The catch-all is explicit, not implicit.
#' `inst/extdata/livestock_mapping.csv` maps FAOSTAT items 1140 and 1150
#' (rabbits and hares, other rodents) and 1171 (live animals nes) onto the
#' group `"other"` with the `cropland` and `mixed` proxies, so a catch-all
#' group is reached by an explicit item mapping upstream and never by
#' name-matching here. A group carrying several proxies keeps the first,
#' as before.
#'
#' @export
#'
#' @examples
#' # Minimal example with toy data
#' livestock_data <- tibble::tribble(
#'   ~year, ~polity_code, ~species_group, ~heads,
#'   2000L, "ARM-1991-2025", "cattle", 5000
#' )
#' gridded_pasture <- tibble::tribble(
#'   ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
#'    0.25, 50.25, 2000L,         600,           200,
#'    0.75, 50.25, 2000L,         400,           100
#' )
#' gridded_cropland <- tibble::tribble(
#'   ~lon,  ~lat,  ~year, ~cropland_ha,
#'    0.25, 50.25, 2000L,          800,
#'    0.75, 50.25, 2000L,          500
#' )
#' country_grid <- tibble::tribble(
#'   ~lon,  ~lat, ~polity_code, ~cell_area_frac,
#'    0.25, 50.25, "ARM-1991-2025", 1,
#'    0.75, 50.25, "ARM-1991-2025", 1
#' )
#' build_gridded_livestock(
#'   livestock_data, gridded_pasture, gridded_cropland, country_grid
#' )
build_gridded_livestock <- function(
  livestock_data,
  gridded_pasture,
  gridded_cropland,
  country_grid,
  species_proxy = NULL,
  manure_pattern = NULL,
  glw_density = NULL,
  grass_productivity = NULL,
  years = NULL,
  proxy_method = c("luh2", "glw3"),
  area_key = c("grid", "polity_area"),
  polity_support = NULL
) {
  proxy_method <- rlang::arg_match(proxy_method)
  area_key <- rlang::arg_match(area_key)
  livestock_data <- .promote_reporting_polity(livestock_data)
  country_grid <- .promote_reporting_polity(country_grid)
  keyed <- .livestock_key_to_polity(livestock_data, country_grid, years)
  livestock_data <- keyed$livestock_data
  from_legacy_key <- keyed$from_legacy_key
  .check_livestock_polity_keys(livestock_data, country_grid, area_key)
  native <- rlang::has_name(livestock_data, "polity_code")
  if (native) {
    livestock_data <- dplyr::select(livestock_data, -dplyr::any_of("area_code"))
    country_grid <- dplyr::select(country_grid, -dplyr::any_of("area_code"))
  }
  .validate_livestock_inputs(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  country_grid <- .normalize_country_grid(country_grid)

  if (!is.null(years)) {
    years <- sort(unique(as.integer(years)))
    filtered <- .filter_livestock_years(
      years,
      livestock_data,
      gridded_pasture,
      gridded_cropland
    )
    livestock_data <- filtered$livestock_data
    gridded_pasture <- filtered$gridded_pasture
    gridded_cropland <- filtered$gridded_cropland
  }

  # Identify numeric value columns to distribute (beyond grouping keys)
  key_cols <- c("year", .spatial_geo_key(livestock_data), "species_group")
  numeric_cols <- setdiff(
    names(livestock_data)[
      vapply(livestock_data, is.numeric, logical(1))
    ],
    key_cols
  )
  if (length(numeric_cols) == 0L) {
    cli::cli_abort("No numeric columns found in {.arg livestock_data}.")
  }

  if (native) {
    reconciled <- .livestock_reconcile_polity(
      livestock_data,
      country_grid,
      numeric_cols,
      allow_unmatched = from_legacy_key
    )
    livestock_data <- reconciled$livestock_data
    country_grid <- reconciled$country_grid
    .check_livestock_polity_grid(livestock_data, country_grid)
  } else {
    # The livestock table is on a HISTORICAL-POLITY basis where the crop table is
    # on a constant-territory one: it reports the USSR through 1991 and Russia
    # only from 1992. So it needs the reconciliation in the opposite direction --
    # see `.level0_terminal_year_cells()`. Absent a support this is a no-op.
    reconciled <- .level0_reconcile_vintage(
      livestock_data,
      country_grid,
      polity_support
    )
    livestock_data <- reconciled$national
    country_grid <- reconciled$grid

    .warn_grid_missing_reporters(
      livestock_data,
      country_grid,
      "heads",
      "head"
    )
  }

  if (is.null(species_proxy)) {
    species_proxy <- .default_species_proxy()
  }

  years <- sort(unique(livestock_data$year))
  groups <- sort(unique(livestock_data$species_group))

  proxy_types <- .livestock_proxy_types(species_proxy, groups)
  .check_livestock_proxy_inputs(proxy_method, glw_density, groups)

  cli::cli_alert_info(
    "Spatializing {length(groups)} groups over {length(years)} years"
  )

  result <- purrr::map(
    years,
    \(yr) {
      country_grid_yr <- .filter_country_grid_year(
        country_grid,
        yr
      )
      if (nrow(country_grid_yr) == 0L) {
        cli::cli_abort("No {.arg country_grid} rows valid for year {yr}.")
      }
      .spatialize_livestock_year(
        yr = yr,
        livestock_yr = dplyr::filter(livestock_data, year == yr),
        pasture_yr = dplyr::filter(gridded_pasture, year == yr),
        cropland_yr = dplyr::filter(gridded_cropland, year == yr),
        country_grid = country_grid_yr,
        proxy_types = proxy_types,
        manure_pattern = manure_pattern,
        glw_density = glw_density,
        grass_productivity = grass_productivity,
        proxy_method = proxy_method,
        numeric_cols = numeric_cols
      )
    },
    .progress = length(years) > 5L
  ) |>
    dplyr::bind_rows()

  if (native) {
    return(tibble::as_tibble(result))
  }
  result |>
    .spatialize_apply_area_key(area_key, numeric_cols) |>
    .add_reporting_polity_columns()
}


# --- Private helpers : livestock spatialization ---------------------------

#' Default species-group → spatial-proxy mapping.
#' @noRd
.default_species_proxy <- function() {
  tibble::tribble(
    ~species_group,  ~spatial_proxy,
    "cattle",        "pasture",
    "buffalo",       "pasture",
    "sheep_goats",   "pasture",
    "equines",       "pasture",
    "camels",        "rangeland",
    "pigs",          "cropland",
    "poultry",       "cropland",
    "other",         "mixed"
  )
}


#' Build proxy weight grid for one proxy type.
#'
#' Returns a tibble with `lon`, `lat`, `area_code`, `weight` for
#' every grid cell that has the relevant land-use type.
#' @noRd
.build_proxy_grid <- function(
  proxy_type,
  pasture_yr,
  cropland_yr,
  country_grid,
  manure_pattern,
  grass_productivity = NULL
) {
  grid <- switch(
    proxy_type,
    pasture = {
      pasture_yr |>
        dplyr::transmute(
          lon,
          lat,
          weight = pasture_ha + rangeland_ha
        )
    },
    rangeland = {
      pasture_yr |>
        dplyr::transmute(
          lon,
          lat,
          weight = rangeland_ha
        )
    },
    cropland = {
      cropland_yr |>
        dplyr::transmute(
          lon,
          lat,
          weight = cropland_ha
        )
    },
    mixed = {
      # Combine pasture+rangeland and cropland 50/50
      p <- pasture_yr |>
        dplyr::transmute(lon, lat, p_wt = pasture_ha + rangeland_ha)
      c <- cropland_yr |>
        dplyr::transmute(lon, lat, c_wt = cropland_ha)
      dplyr::full_join(p, c, by = c("lon", "lat")) |>
        dplyr::mutate(
          p_wt = dplyr::if_else(is.na(p_wt), 0, p_wt),
          c_wt = dplyr::if_else(is.na(c_wt), 0, c_wt),
          weight = 0.5 * p_wt + 0.5 * c_wt
        ) |>
        dplyr::select(lon, lat, weight)
    },
    cli::cli_abort("Unknown proxy type: {.val {proxy_type}}")
  )

  # Join country assignment

  grid <- grid |>
    dplyr::inner_join(country_grid, by = c("lon", "lat")) |>
    dplyr::mutate(weight = weight * cell_area_frac) |>
    dplyr::filter(weight > 0)

  # Optionally weight grazers by grass productivity so animals follow grass
  # production, not just area (deserts get fewer than savannas). Uses the
  # exogenous natural-grass NPP to avoid the livestock -> lsuha -> NPP loop.
  if (
    !is.null(grass_productivity) && proxy_type %in% c("pasture", "rangeland")
  ) {
    grid <- grid |>
      dplyr::left_join(
        dplyr::select(grass_productivity, lon, lat, grass_npp),
        by = c("lon", "lat")
      ) |>
      .check_proxy_layer_joined("grass_npp", "grass_productivity") |>
      dplyr::mutate(
        weight = dplyr::if_else(is.na(grass_npp), weight, weight * grass_npp)
      ) |>
      dplyr::filter(weight > 0) |>
      dplyr::select(-grass_npp)
  }

  # Optionally multiply by manure-intensity reference pattern
  if (!is.null(manure_pattern)) {
    grid <- grid |>
      dplyr::left_join(
        dplyr::select(manure_pattern, lon, lat, manure_intensity),
        by = c("lon", "lat")
      ) |>
      .check_proxy_layer_joined("manure_intensity", "manure_pattern") |>
      # A cell the reference pattern does not cover takes the blend's floor,
      # 0.7 of its land-use weight: the pattern is read as recording no manure
      # there, not as missing. Whether the pattern reached the grid at all is
      # the check above.
      dplyr::mutate(manure_intensity = dplyr::coalesce(manure_intensity, 0))
    max_intensity <- if (nrow(grid) > 0L) max(grid$manure_intensity) else 0
    if (max_intensity > 0) {
      grid <- grid |>
        dplyr::mutate(
          # Blend: 70% land-use, 30% manure-reference (avoid zero-out)
          weight = weight * (0.7 + 0.3 * manure_intensity / max_intensity)
        )
    }
  }

  # Carry only the compartment key and the weight, as the GLW3 path does. The
  # join above brings every `country_grid` column along, and any of them
  # colliding with a `livestock_data` value column would be silently suffixed
  # in `.allocate_livestock_to_grid()`'s join and then never distributed.
  grid |>
    dplyr::select(
      dplyr::any_of(.compartment_id_cols(grid)),
      lon,
      lat,
      weight
    )
}


# A proxy layer that was passed but joins no cell of a non-empty grid is a key
# mismatch -- a pattern on another lattice, or keyed on rounded coordinates --
# and it leaves no trace. A manure pattern that matches nothing has nothing to
# blend, so the weights quietly revert to land use alone; a grass-productivity
# table that matches nothing multiplies nothing, yet every grazer row is still
# stamped `"luh2_grass"`. Heads are conserved exactly either way, so no total
# can see that the layer was never applied (whep#1034). The test is on the
# join, not on the values: a cell the layer covers with a zero is an answer,
# and a layer that covers only some cells is the documented partial case.
.check_proxy_layer_joined <- function(grid, value_col, arg) {
  if (nrow(grid) == 0L) {
    return(grid)
  }
  joined <- dplyr::mutate(
    grid,
    layer_joined = as.numeric(!is.na(.data[[value_col]]))
  )
  check_inputs_supplied(
    joined,
    rlang::set_names("layer_joined", arg),
    details = .proxy_layer_remedy(arg)
  )
  grid
}

# Static, so nothing is interpolated in a scope that cannot see `arg`.
.proxy_layer_remedy <- function(arg) {
  switch(
    arg,
    manure_pattern = c(
      i = "No {.arg manure_pattern} cell shares a {.field lon} and
           {.field lat} with the proxy grid.",
      i = "Key it on the 0.5-degree cell centres of {.arg country_grid}, or
           pass {.code manure_pattern = NULL} to allocate without it."
    ),
    grass_productivity = c(
      i = "No {.arg grass_productivity} cell shares a {.field lon} and
           {.field lat} with the proxy grid.",
      i = "Key it on the 0.5-degree cell centres of {.arg country_grid}, or
           pass {.code grass_productivity = NULL} to allocate without it."
    )
  )
}


#' Build proxy weight grid from GLW3 species-specific density,
#' scaled by LUH2 time trend.
#'
#' A group absent from `glw_density` yields a zero-row grid, which the
#' caller reports. It cannot arrive here: `.check_livestock_proxy_inputs()`
#' has already refused the whole call for such a group.
#' @noRd
.build_glw_proxy_grid <- function(
  group,
  glw_density,
  pasture_yr,
  cropland_yr,
  country_grid,
  proxy_type
) {
  glw_grp <- dplyr::filter(glw_density, species_group == group)

  # Get current land-use for temporal scaling
  lu <- switch(
    proxy_type,
    pasture = ,
    rangeland = {
      pasture_yr |>
        dplyr::transmute(
          lon,
          lat,
          lu_now = pasture_ha + rangeland_ha
        )
    },
    cropland = {
      cropland_yr |>
        dplyr::transmute(lon, lat, lu_now = cropland_ha)
    },
    mixed = {
      p <- pasture_yr |>
        dplyr::transmute(lon, lat, p_wt = pasture_ha + rangeland_ha)
      c <- cropland_yr |>
        dplyr::transmute(lon, lat, c_wt = cropland_ha)
      dplyr::full_join(p, c, by = c("lon", "lat")) |>
        dplyr::mutate(
          lu_now = dplyr::if_else(is.na(p_wt), 0, p_wt) +
            dplyr::if_else(is.na(c_wt), 0, c_wt)
        ) |>
        dplyr::select(lon, lat, lu_now)
    }
  )

  # GLW density as reference weight, scaled by land-use presence
  glw_grp |>
    dplyr::select(lon, lat, density) |>
    dplyr::inner_join(lu, by = c("lon", "lat")) |>
    dplyr::inner_join(country_grid, by = c("lon", "lat")) |>
    dplyr::mutate(
      # Where LU is zero now, the cell gets zero even if GLW has density
      weight = density * dplyr::if_else(lu_now > 0, 1, 0) * cell_area_frac
    ) |>
    dplyr::filter(weight > 0) |>
    dplyr::select(
      dplyr::any_of(.compartment_id_cols(country_grid)),
      lon,
      lat,
      weight
    )
}


#' Spatialize all species groups for a single year.
#'
#' `proxy_method` picks the weight builder outright: the LUH2 branch never
#' runs under `"glw3"` and the GLW3 branch never runs under `"luh2"`. The
#' try-GLW3-then-fall-back-to-LUH2 block this replaces changed the proxy of
#' whichever group the density table happened to be thin on, silently and
#' per year, so two groups in one output could rest on different evidence
#' with nothing recorded (whep#1000, task T15a-i).
#' @noRd
.spatialize_livestock_year <- function(
  yr,
  livestock_yr,
  pasture_yr,
  cropland_yr,
  country_grid,
  proxy_types,
  manure_pattern,
  glw_density,
  grass_productivity,
  proxy_method,
  numeric_cols
) {
  groups <- unique(livestock_yr$species_group)

  purrr::map(groups, \(grp) {
    grp_data <- dplyr::filter(livestock_yr, species_group == grp)
    proxy_type <- proxy_types[[grp]]

    proxy_grid <- if (proxy_method == "glw3") {
      .build_glw_proxy_grid(
        grp,
        glw_density,
        pasture_yr,
        cropland_yr,
        country_grid,
        proxy_type
      )
    } else {
      .build_proxy_grid(
        proxy_type,
        pasture_yr,
        cropland_yr,
        country_grid,
        manure_pattern,
        grass_productivity
      )
    }

    if (nrow(proxy_grid) == 0L) {
      .warn_empty_proxy_grid(grp, yr, proxy_method)
      return(tibble::tibble())
    }

    .allocate_livestock_to_grid(
      grp_data,
      proxy_grid,
      numeric_cols
    ) |>
      dplyr::mutate(
        year = yr,
        species_group = grp,
        .before = 1L
      ) |>
      dplyr::mutate(
        method_livestock_proxy = .livestock_proxy_method(
          proxy_method,
          proxy_type,
          grass_productivity,
          glw_density
        )
      )
  }) |>
    dplyr::bind_rows()
}


#' Resolve each species group's spatial proxy, or abort naming the group.
#'
#' Returns a named character vector, group -> proxy class. Where a group
#' carries several proxy rows the first wins, which is what the replaced
#' `proxy_row$spatial_proxy[1]` lookup did: `livestock_mapping.csv` maps
#' `"other"` to both `cropland` (rabbits, rodents) and `mixed` (live
#' animals nes), and `.read_livestock_mapping()` hands both rows over.
#'
#' The proxy class is checked here rather than at use: `.build_proxy_grid()`
#' aborts on an unknown class through its `switch()` default, but
#' `.build_glw_proxy_grid()`'s `switch()` has no default and would return
#' `NULL` land use and fail somewhere else entirely.
#' @noRd
.livestock_proxy_types <- function(species_proxy, groups) {
  .check_columns(
    species_proxy,
    c("species_group", "spatial_proxy"),
    "species_proxy"
  )
  lookup <- species_proxy |>
    dplyr::filter(species_group %in% groups, !is.na(spatial_proxy)) |>
    dplyr::distinct(species_group, .keep_all = TRUE)

  unmapped <- setdiff(groups, lookup$species_group)
  if (length(unmapped) > 0L) {
    cli::cli_abort(c(
      "{length(unmapped)} {.field species_group} value{?s} in \\
       {.arg livestock_data} {?has/have} no {.arg species_proxy} row:",
      "x" = "{.val {unmapped}}.",
      "i" = "An unmapped group used to fall back to the {.val pasture}
             proxy silently. Map it in {.arg species_proxy}, or upstream in
             {.file inst/extdata/livestock_mapping.csv}, which routes
             catch-all items onto the group {.val other}."
    ))
  }

  classes <- c("pasture", "cropland", "rangeland", "mixed")
  unknown <- setdiff(lookup$spatial_proxy, classes)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{.arg species_proxy} carries {length(unknown)} unknown \\
       {.field spatial_proxy} value{?s}:",
      "x" = "{.val {unknown}}.",
      "i" = "Expected one of {.val {classes}}."
    ))
  }

  stats::setNames(lookup$spatial_proxy, lookup$species_group)
}


#' Check the proxy table the requested method needs.
#'
#' `"glw3"` is a selected method, not an opportunistic one: a missing table
#' or a group the table has no positive cell for aborts rather than
#' allocating that group on the LUH2 proxy under a `"glw3"` label.
#' @noRd
.check_livestock_proxy_inputs <- function(proxy_method, glw_density, groups) {
  if (proxy_method != "glw3") {
    if (!is.null(glw_density)) {
      cli::cli_warn(c(
        "{.arg glw_density} is ignored under {.arg proxy_method} \\
         {.val {proxy_method}}.",
        "i" = "Pass {.code proxy_method = \"glw3\"} to allocate on it."
      ))
    }
    return(invisible(NULL))
  }
  if (is.null(glw_density)) {
    cli::cli_abort(c(
      "{.arg glw_density} is required when {.arg proxy_method} is \\
       {.val glw3}.",
      "i" = "The GLW3 density table is the whole weight under this method;
             there is no LUH2 fallback."
    ))
  }
  .check_columns(
    glw_density,
    c("lon", "lat", "species_group", "density"),
    "glw_density"
  )
  .check_glw_density_variant(glw_density)
  covered <- glw_density |>
    dplyr::filter(!is.na(density), density > 0) |>
    dplyr::pull(species_group) |>
    unique()
  missing_groups <- setdiff(groups, covered)
  if (length(missing_groups) > 0L) {
    cli::cli_abort(c(
      "{.arg glw_density} has no positive cell for {length(missing_groups)} \\
       {.field species_group} value{?s} in {.arg livestock_data}:",
      "x" = "{.val {missing_groups}}.",
      "i" = "Add the group to {.arg glw_density} or run those groups under
             {.code proxy_method = \"luh2\"}."
    ))
  }
  invisible(NULL)
}


#' A density table must not mix the two GLW3 products.
#'
#' The dasymetric and areal-weighted rasters are alternatives on
#' genuinely different within-country geographies, so a table holding both
#' would allocate some species on one and some on the other while
#' `method_livestock_proxy` recorded a single product for the lot. A table
#' carrying no `glw_variant` at all is a hand-built one and is allowed
#' through; [read_glw_density()] always stamps it.
#' @noRd
.check_glw_density_variant <- function(glw_density) {
  if (!rlang::has_name(glw_density, "glw_variant")) {
    return(invisible(NULL))
  }
  variants <- unique(glw_density$glw_variant)
  known <- c("DA", "AW")
  if (length(variants) != 1L || !(variants[[1]] %in% known)) {
    cli::cli_abort(c(
      "{.arg glw_density} must carry exactly one known \\
       {.field glw_variant}.",
      "x" = "Found {.val {variants}}.",
      "i" = "The GLW3 products are alternatives: {.val {known}}."
    ))
  }
  invisible(NULL)
}


#' The `method_livestock_proxy` value one species group runs under.
#'
#' Constant within a group: the grass weighting in `.build_proxy_grid()` is
#' applied to the whole grazer grid or to none of it.
#' @noRd
.livestock_proxy_method <- function(
  proxy_method,
  proxy_type,
  grass_productivity,
  glw_density = NULL
) {
  if (proxy_method == "glw3") {
    return(.glw_proxy_label(glw_density))
  }
  grazed <- proxy_type %in% c("pasture", "rangeland")
  if (!is.null(grass_productivity) && grazed) "luh2_grass" else "luh2_area"
}


#' Which GLW3 product a density table was read from, as a method label.
#'
#' [read_glw_density()] stamps `glw_variant` on every row it returns, so
#' the label is derived from the table itself and cannot drift from the
#' geography it describes. The two products are alternatives on genuinely
#' different within-country geographies -- the dasymetric one
#' redistributes census counts with high-resolution covariates, the
#' areal-weighted one spreads them evenly over the reporting unit -- and
#' before this an output could not say which of them it rested on.
#'
#' A hand-built table carrying no `glw_variant` is labelled plain
#' `"glw3"`. That is what is known about it; naming a product nobody
#' recorded would be the drift this column exists to prevent.
#' @noRd
.glw_proxy_label <- function(glw_density) {
  if (!rlang::has_name(glw_density, "glw_variant")) {
    return("glw3")
  }
  paste0("glw3_", tolower(unique(glw_density$glw_variant)))
}


#' Report a species group whose proxy has no positive cell this year.
#'
#' The group's national totals are dropped for the year -- the early return
#' happens before `.allocate_livestock_to_grid()`, so
#' `.warn_unallocated_livestock()` never sees them.
#' @noRd
.warn_empty_proxy_grid <- function(grp, yr, proxy_method) {
  cli::cli_warn(c(
    "No {.val {proxy_method}} proxy cell carries weight for \\
     {.val {grp}} in {yr}.",
    "x" = "The group's national totals are dropped for that year."
  ))
}


#' Proportionally allocate country totals to grid cells.
#'
#' For each country, distributes every numeric column using the
#' same cell weights (proxy area or density).
#' @noRd
.allocate_livestock_to_grid <- function(
  country_data,
  proxy_grid,
  numeric_cols
) {
  if (.spatial_geo_key(country_data) == "polity_code") {
    return(.allocate_livestock_polity(country_data, proxy_grid, numeric_cols))
  }
  # Get countries that have data
  needed <- unique(country_data$area_code)

  # Add country weight sums
  grid <- proxy_grid |>
    dplyr::filter(area_code %in% needed) |>
    dplyr::mutate(
      weight_sum = sum(weight),
      share = dplyr::if_else(
        weight_sum > 0,
        weight / weight_sum,
        0
      ),
      .by = area_code
    )

  # Surface countries with national totals but no allocatable proxy cell
  # before the inner join below silently drops them.
  .warn_unallocated_livestock(needed, grid, country_data)

  # Join country totals
  join_cols <- dplyr::select(
    country_data,
    area_code,
    dplyr::all_of(numeric_cols)
  )

  grid <- grid |>
    dplyr::inner_join(join_cols, by = "area_code")

  .distribute_livestock_values(grid, numeric_cols)
}


.allocate_livestock_polity <- function(
  country_data,
  proxy_grid,
  numeric_cols
) {
  if (nrow(country_data) == 0L) {
    return(.distribute_livestock_values(
      dplyr::mutate(proxy_grid[0L, , drop = FALSE], share = numeric(0)),
      character(0)
    ))
  }
  needed <- unique(country_data$polity_code)
  yr <- as.integer(country_data$year[[1L]])

  grid <- proxy_grid |>
    dplyr::filter(.data$polity_code %in% needed) |>
    dplyr::mutate(year = yr) |>
    dplyr::mutate(
      weight_sum = sum(.data$weight),
      share = dplyr::if_else(
        .data$weight_sum > 0,
        .data$weight / .data$weight_sum,
        0
      ),
      .by = c("year", "polity_code")
    )

  .warn_unallocated_livestock(needed, grid, country_data)

  join_cols <- country_data |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    dplyr::select("year", "polity_code", dplyr::all_of(numeric_cols))

  grid <- grid |>
    dplyr::inner_join(join_cols, by = c("year", "polity_code"))

  .distribute_livestock_values(grid, numeric_cols)
}

.distribute_livestock_values <- function(grid, numeric_cols) {
  for (col in numeric_cols) {
    grid <- grid |>
      dplyr::mutate(
        !!col := .data[[col]] * .data$share
      )
  }

  grid |>
    dplyr::select(
      dplyr::any_of(.compartment_id_cols(grid)),
      "lon",
      "lat",
      dplyr::all_of(numeric_cols)
    )
}

#' Warn about countries whose national totals cannot be allocated.
#'
#' A country with national livestock totals but no proxy grid cell (no
#' land-use weight in any of its cells) would be dropped by the inner
#' join with `country_data`, leaking its national total. Detect these
#' and warn with the count, leaked heads (when available), and identities.
#' @noRd
.warn_unallocated_livestock <- function(needed, grid, country_data) {
  geo_col <- .spatial_geo_key(country_data)
  dropped <- setdiff(needed, unique(grid[[geo_col]]))
  if (length(dropped) == 0L) {
    return(invisible(NULL))
  }
  lost_heads <- if (rlang::has_name(country_data, "heads")) {
    country_data |>
      dplyr::filter(.data[[geo_col]] %in% dropped) |>
      dplyr::pull("heads") |>
      sum(na.rm = TRUE)
  } else {
    NA_real_
  }
  head_msg <- if (is.na(lost_heads)) {
    ""
  } else {
    " ({round(lost_heads)} head{?s} dropped)"
  }
  # `codes` may be integer, so the plural marker must follow an explicit scalar
  # count: cli's make_quantity() errors on a numeric vector of length > 1.
  codes <- sort(dropped)
  cli::cli_warn(c(
    paste0(
      "{length(dropped)} countr{?y/ies} have national livestock totals ",
      "but no proxy grid cell",
      head_msg,
      ":"
    ),
    "x" = "{length(codes)} {geo_col}{cli::qty(length(codes))}{?s}: {.val {codes}}."
  ))
}

# Boundary-1 polity keying for legacy `area_code`-only livestock tables (such
# as the pre-#1820 `spatialize-livestock-country-data` pin) paired with a
# native `polity_code`-only grid (whep#1812). Leaves native `polity_code`
# tables and legacy `area_code` grids untouched.
.livestock_key_to_polity <- function(
  livestock_data,
  country_grid,
  years = NULL
) {
  needs_key <- is.data.frame(livestock_data) &&
    is.data.frame(country_grid) &&
    !rlang::has_name(livestock_data, "polity_code") &&
    rlang::has_name(livestock_data, "area_code") &&
    rlang::has_name(livestock_data, "year") &&
    rlang::has_name(country_grid, "polity_code") &&
    !rlang::has_name(country_grid, "area_code")
  if (!needs_key) {
    return(list(livestock_data = livestock_data, from_legacy_key = FALSE))
  }
  ls_in <- livestock_data
  if (
    !is.null(years) &&
      is.numeric(ls_in$year) &&
      all(is.finite(ls_in$year)) &&
      all(ls_in$year == trunc(ls_in$year))
  ) {
    ls_in <- dplyr::filter(ls_in, as.integer(.data$year) %in% as.integer(years))
  }
  if (nrow(ls_in) == 0L) {
    ls_in$polity_code <- character(0L)
    return(list(livestock_data = ls_in, from_legacy_key = TRUE))
  }
  u_pairs <- dplyr::distinct(ls_in, .data$area_code, .data$year)
  resolved <- .ensure_polity_key(u_pairs)
  idx <- match(
    paste(ls_in$area_code, ls_in$year, sep = "\r"),
    paste(resolved$area_code, resolved$year, sep = "\r")
  )
  ls_in$polity_code <- as.character(resolved$polity_code[idx])
  list(livestock_data = ls_in, from_legacy_key = TRUE)
}

# Reconcile native `polity_code` livestock targets with `country_grid` per year
# using upstream `whep::polities` and `whep::polity_containment` (whep#1812):
#   1. Terminal-year handback for dissolving polities (e.g. SUD-1956-2011 in
#      2011 reclaiming unclaimed SDN/SSD cells).
#   2. Lineage walk via `.polity_lineage_walk_codes()` (e.g. routed reporting
#      polities CYP-RA/ISR-RA/MAR-XESH and pre-1961 modern codes).
#   3. Policy-12 containment fallback for uncelled members onto their active
#      container in the grid (e.g. BDI/RWA -> RWB in 1961; SGP -> MYS in 1963-64).
# When `allow_unmatched` is TRUE (boundary-keyed legacy pin), warns and drops
# any remaining unmatched targets (only when the grid covers that year); native
# callers keep `.check_livestock_polity_grid()`'s strict abort.
.livestock_reconcile_polity <- function(
  livestock_data,
  country_grid,
  numeric_cols,
  allow_unmatched = FALSE
) {
  if (nrow(livestock_data) == 0L) {
    return(list(livestock_data = livestock_data, country_grid = country_grid))
  }
  all_years <- sort(unique(as.integer(livestock_data$year)))
  pol_tbl <- NULL
  remapped <- FALSE
  dropped_parts <- list()
  out_ls <- vector("list", length(all_years))

  for (i in seq_along(all_years)) {
    yr <- all_years[[i]]
    sub <- livestock_data[as.integer(livestock_data$year) == yr, , drop = FALSE]
    avail <- .filter_country_grid_year(country_grid, yr)
    avail_pols <- unique(as.character(avail$polity_code))
    if (length(avail_pols) == 0L) {
      out_ls[[i]] <- sub
      next
    }
    active_pols <- unique(as.character(sub$polity_code))
    miss <- setdiff(active_pols, avail_pols)
    if (length(miss) == 0L) {
      out_ls[[i]] <- sub
      next
    }
    if (is.null(pol_tbl)) {
      pol_tbl <- .polities_attr_table()
    }
    # 1. Terminal-year handback on country_grid
    reassigned <- .livestock_terminal_handback(
      miss,
      active_pols,
      avail_pols,
      country_grid,
      yr,
      all_years,
      pol_tbl
    )
    if (reassigned$changed) {
      country_grid <- reassigned$country_grid
      avail_pols <- unique(as.character(
        .filter_country_grid_year(country_grid, yr)$polity_code
      ))
      miss <- setdiff(active_pols, avail_pols)
    }
    # 2. Lineage walk (predecessors, sibling intervals, aggregates)
    if (length(miss) > 0L) {
      walked <- .polity_lineage_walk_codes(miss, yr, avail_pols, pol_tbl)
      hit <- !is.na(walked)
      if (any(hit)) {
        idx <- match(sub$polity_code, names(walked)[hit])
        sub$polity_code[!is.na(idx)] <- unname(walked[hit])[idx[!is.na(idx)]]
        remapped <- TRUE
        miss <- setdiff(unique(as.character(sub$polity_code)), avail_pols)
      }
    }
    # 3. Policy-12 containment fallback for uncelled members onto container
    if (length(miss) > 0L) {
      pc <- whep::polity_containment
      pc_yr <- pc[
        pc$start_year <= yr &
          yr < pc$end_year &
          pc$member_code %in% miss &
          pc$container_code %in% avail_pols,
        c("member_code", "container_code"),
        drop = FALSE
      ]
      if (nrow(pc_yr) > 0L) {
        pc_yr <- dplyr::distinct(pc_yr)
        unambig <- !duplicated(pc_yr$member_code) &
          !duplicated(pc_yr$member_code, fromLast = TRUE)
        pc_yr <- pc_yr[unambig, , drop = FALSE]
        if (nrow(pc_yr) > 0L) {
          idx <- match(sub$polity_code, pc_yr$member_code)
          sub$polity_code[!is.na(idx)] <- pc_yr$container_code[idx[!is.na(idx)]]
          remapped <- TRUE
          miss <- setdiff(unique(as.character(sub$polity_code)), avail_pols)
        }
      }
    }
    if (length(miss) > 0L && isTRUE(allow_unmatched)) {
      dropped_parts[[length(dropped_parts) + 1L]] <- sub[
        sub$polity_code %in% miss,
        ,
        drop = FALSE
      ]
      sub <- sub[!(sub$polity_code %in% miss), , drop = FALSE]
    }
    out_ls[[i]] <- sub
  }

  ls_out <- dplyr::bind_rows(out_ls)
  if (remapped && nrow(ls_out) > 0L) {
    ls_out <- ls_out |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(numeric_cols), ~ sum(.x, na.rm = TRUE)),
        .by = c("year", "polity_code", "species_group")
      )
  }
  if (length(dropped_parts) > 0L) {
    dropped <- dplyr::bind_rows(dropped_parts)
    codes <- sort(unique(as.character(dropped$polity_code)))
    lost_heads <- if (rlang::has_name(dropped, "heads")) {
      sum(dropped$heads, na.rm = TRUE)
    } else {
      NA_real_
    }
    n_codes <- length(codes)
    lost_n <- if (is.na(lost_heads)) 0 else round(lost_heads)
    cli::cli_warn(
      c(
        "!" = "{cli::qty(n_codes)}{n_codes} livestock polit{?y/ies}
               ({cli::qty(lost_n)}{lost_n} head{?s}) have no cell in
               {.arg country_grid} after lineage resolution and are dropped.",
        i = "Affected {.field polity_code}: {.val {cli::cli_vec(codes, list('vec-trunc' = 12))}}."
      ),
      class = "whep_livestock_unmatched_polity"
    )
  }
  list(livestock_data = ls_out, country_grid = country_grid)
}

.livestock_terminal_handback <- function(
  miss,
  active_pols,
  avail_pols,
  country_grid,
  yr,
  all_years,
  pol_tbl
) {
  pairs <- purrr::map(miss, function(code) {
    kids <- setdiff(
      intersect(.polity_direct_successors(code, pol_tbl), avail_pols),
      active_pols
    )
    if (length(kids) == 0L) {
      return(NULL)
    }
    tibble::tibble(from_code = kids, to_code = code)
  }) |>
    dplyr::bind_rows()
  if (nrow(pairs) == 0L) {
    return(list(country_grid = country_grid, changed = FALSE))
  }
  unambig <- !duplicated(pairs$from_code) &
    !duplicated(pairs$from_code, fromLast = TRUE)
  pairs <- pairs[unambig, , drop = FALSE]
  if (nrow(pairs) == 0L) {
    return(list(country_grid = country_grid, changed = FALSE))
  }
  grid <- country_grid
  has_year <- rlang::has_name(grid, "year")
  starts <- intersect(c("start_year", "valid_from", "from_year"), names(grid))
  ends <- intersect(c("end_year", "valid_to", "to_year"), names(grid))
  if (!has_year && length(starts) == 0L && length(all_years) > 1L) {
    grid <- tidyr::crossing(grid, year = all_years)
    has_year <- TRUE
  }
  if (has_year) {
    hit <- as.integer(grid$year) == yr & grid$polity_code %in% pairs$from_code
    idx <- match(grid$polity_code[hit], pairs$from_code)
    grid$polity_code[hit] <- pairs$to_code[idx]
  } else if (length(starts) == 1L && length(ends) == 1L) {
    sc <- starts[[1L]]
    ec <- ends[[1L]]
    for (k in seq_len(nrow(pairs))) {
      hit <- grid$polity_code == pairs$from_code[[k]] &
        grid[[sc]] <= yr &
        grid[[ec]] > yr
      if (!any(hit)) {
        next
      }
      rows <- grid[hit, , drop = FALSE]
      before <- rows[rows[[sc]] < yr, , drop = FALSE]
      before[[ec]] <- yr
      after <- rows[rows[[ec]] > yr + 1L, , drop = FALSE]
      after[[sc]] <- yr + 1L
      moved <- rows
      moved$polity_code <- pairs$to_code[[k]]
      moved[[sc]] <- yr
      moved[[ec]] <- yr + 1L
      grid <- dplyr::bind_rows(grid[!hit, , drop = FALSE], before, moved, after)
    }
  } else {
    hit <- grid$polity_code %in% pairs$from_code
    idx <- match(grid$polity_code[hit], pairs$from_code)
    grid$polity_code[hit] <- pairs$to_code[idx]
  }
  # Collapse border cells shared by two dissolving successors (e.g. SDN + SSD
  # both relabelled to SUD-1956-2011) by summing their cell shares.
  grid <- .livestock_collapse_grid(grid)
  list(country_grid = grid, changed = TRUE)
}

.livestock_collapse_grid <- function(grid) {
  time_cols <- intersect(
    c(
      "year",
      "start_year",
      "end_year",
      "valid_from",
      "valid_to",
      "from_year",
      "to_year"
    ),
    names(grid)
  )
  grp <- c("lon", "lat", "polity_code", time_cols)
  if (anyDuplicated(grid[grp]) == 0L) {
    return(grid)
  }
  sum_cols <- intersect(c("cell_area_frac", "land_area_ha"), names(grid))
  keep_first <- setdiff(names(grid), c(grp, sum_cols))
  grid |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(sum_cols), ~ sum(.x, na.rm = TRUE)),
      dplyr::across(dplyr::all_of(keep_first), dplyr::first),
      .by = dplyr::all_of(grp)
    )
}

.check_livestock_polity_keys <- function(national, grid, area_key) {
  native <- c(
    rlang::has_name(national, "polity_code"),
    rlang::has_name(grid, "polity_code")
  )
  if (!any(native)) {
    return(invisible(NULL))
  }
  if (!native[[1L]] && rlang::has_name(grid, "area_code")) {
    return(invisible(NULL))
  }
  if (!all(native)) {
    cli::cli_abort(
      "Both livestock data and grid must carry {.field polity_code}.",
      class = "whep_polity_key"
    )
  }
  if (!identical(area_key, "grid")) {
    cli::cli_abort(
      "Polity-native allocation cannot be folded to numeric area buckets.",
      class = "whep_polity_key"
    )
  }
  purrr::walk(list(national, grid), .check_crop_polity_column)
  .check_native_grid_time(grid)
  keys <- c("polity_code", "year", "species_group")
  .check_columns(national, keys, "livestock_data")
  if (
    !is.numeric(national$year) ||
      any(!is.finite(national$year)) ||
      any(national$year != trunc(national$year))
  ) {
    cli::cli_abort(
      "Native livestock data requires finite, nonmissing whole-number years.",
      class = "whep_polity_key"
    )
  }
  if (anyDuplicated(national[keys]) > 0L) {
    cli::cli_abort(
      "Livestock data repeats a polity, year and species group.",
      class = "whep_polity_key"
    )
  }
  invisible(NULL)
}

.check_livestock_polity_grid <- function(national, grid) {
  years <- sort(unique(as.integer(national$year)))
  missing <- purrr::map(years, function(yr) {
    wanted <- national |>
      dplyr::filter(as.integer(.data$year) == yr) |>
      dplyr::mutate(year = yr)
    available <- .filter_country_grid_year(grid, yr) |>
      dplyr::mutate(year = yr)
    if (anyDuplicated(available[c("polity_code", "lon", "lat")]) > 0L) {
      cli::cli_abort(
        "The grid repeats a polity cell in year {yr}.",
        class = "whep_polity_key"
      )
    }
    dplyr::anti_join(wanted, available, by = c("year", "polity_code"))
  }) |>
    dplyr::bind_rows()
  if (nrow(missing) > 0L) {
    codes <- unique(missing$polity_code)
    cli::cli_abort(
      c(
        "Livestock targets have no matching polity support in their year.",
        x = "{.val {codes}}.",
        i = "Resolve the source territory; lineage alone cannot reassign it."
      ),
      class = "whep_polity_support"
    )
  }
  invisible(NULL)
}

#' Validate inputs for build_gridded_livestock.
#' @noRd
.validate_livestock_inputs <- function(
  livestock_data,
  gridded_pasture,
  gridded_cropland,
  country_grid
) {
  geo_key <- .spatial_geo_key(livestock_data)
  .check_columns(
    livestock_data,
    c("year", geo_key, "species_group"),
    "livestock_data"
  )
  .check_columns(
    gridded_pasture,
    c("lon", "lat", "year", "pasture_ha", "rangeland_ha"),
    "gridded_pasture"
  )
  .check_columns(
    gridded_cropland,
    c("lon", "lat", "year", "cropland_ha"),
    "gridded_cropland"
  )
  .check_columns(
    country_grid,
    c("lon", "lat", geo_key),
    "country_grid"
  )
}

#' Filter year-keyed livestock inputs to the requested years.
#'
#' Warns if any requested year is absent from `livestock_data` and
#' filters all three year-keyed inputs accordingly.
#' @noRd
.filter_livestock_years <- function(
  years,
  livestock_data,
  gridded_pasture,
  gridded_cropland
) {
  available <- unique(as.integer(livestock_data$year))
  missing_years <- setdiff(years, available)
  if (length(missing_years) > 0L) {
    cli::cli_warn(c(
      "{length(missing_years)} requested year{?s} not found in \\
       {.arg livestock_data}:",
      "x" = "{.val {missing_years}}."
    ))
  }
  list(
    livestock_data = dplyr::filter(livestock_data, year %in% years),
    gridded_pasture = dplyr::filter(gridded_pasture, year %in% years),
    gridded_cropland = dplyr::filter(gridded_cropland, year %in% years)
  )
}

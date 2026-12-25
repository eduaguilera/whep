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
#' @param admin_shares Optional subnational livestock head-count table in the
#'   [admin_shares_schema()] shape (or the `shares` element of
#'   [resolve_admin_shares()]), carrying `indicator_used = "head_count"` and
#'   `species_group`. Used only when `level = 1L`; supplying `admin_shares`
#'   under the default `level = 0L` aborts with class
#'   `whep_livestock_level_mismatch`. When `level = 1L` and `admin_shares` is
#'   `NULL`, the `admin-shares` pin is read via [read_admin_shares()], unit
#'   identifiers are resolved with [resolve_admin_units()], and competing
#'   sources are resolved with [resolve_admin_shares()].
#' @param level Containment depth for livestock allocation: `0L` (default,
#'   national-only allocation, bit-for-bit identical to prior releases) or
#'   `1L` (opt-in subnational allocation constrained by `admin_shares` over a
#'   depth-1 `country_grid` carrying `level_polity_code`, as returned by
#'   [read_level_country_grid()] or [build_allocation_layer()]).
#' @param province_weight Which cell weights distribute each constrained
#'   province total within its own cells when `level = 1L`, validated with
#'   [rlang::arg_match()]:
#'   - `"species_proxy"` (default): follow each group's `spatial_proxy` from
#'     `species_proxy` / `inst/extdata/livestock_mapping.csv` (or GLW3 under
#'     `proxy_method = "glw3"`).
#'   - `"pasture_only"`: weight every constrained group's province cells by
#'     `pasture_ha + rangeland_ha` (plus optional `grass_productivity` and
#'     `manure_pattern`, or GLW3 masked by pasture + rangeland).
#'   - `"pasture_cropland"`: weight every constrained group's province cells by
#'     `pasture_ha + rangeland_ha + cropland_ha` (plus optional
#'     `manure_pattern`, or GLW3 masked by pasture + rangeland + cropland).
#'   Recorded per row in `method_livestock_spatial` when `level = 1L`.
#'
#' @return A tibble with gridded livestock data. Columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `polity_code` (native mode, with no `area_code` or bucket columns) or
#'     `area_code` plus `polity_area_code`, `reporting_polity_code`,
#'     `reporting_polity_name`, `reporting_polity_has_geometry` (legacy mode).
#'   - `level_polity_code`: Subnational unit polity code (`NA` for level-0
#'     containers in a mixed allocation layer), preserved when present in
#'     `country_grid` under `level = 1L`.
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
#'     no `glw_variant`). Constant within a `(year, species_group)` block at
#'     `level = 0L`.
#'   - `allocation_level`: Only when `level = 1L`; integer `1L` where
#'     subnational `admin_shares` constrained the `(polity, year,
#'     species_group)` total and `0L` where that group fell back to national
#'     weighting because no subnational share matched.
#'   - `method_livestock_spatial`: Only when `level = 1L`; `"national_proxy"`
#'     for `allocation_level = 0L` rows, or `"admin_shares_species_proxy"`,
#'     `"admin_shares_pasture_only"`, or `"admin_shares_pasture_cropland"` for
#'     `allocation_level = 1L` rows.
#'
#' @section Subnational depth-1 allocation:
#' Subnational allocation is opt-in via `level = 1L` so that the default
#' `level = 0L` reproduces existing published grids bit-for-bit. When
#' `level = 1L`, each `(polity, year, species_group)` total in
#' `livestock_data` is split across the subnational units of `country_grid`
#' according to `admin_shares` (`indicator_used == "head_count"`), and then
#' distributed within each unit's own cells using `province_weight`:
#'
#' - **Conservation**: national totals (`heads` and every additional numeric
#'   column) are conserved per `(polity, year, species_group)` by rescaling
#'   complete subnational reports to the national total, matching the crop
#'   path's convention in [allocate_level_crops()].
#' - **Partial coverage and shares-only sources**: valued reports with partial
#'   unit coverage allocate reported values against `max(admin_sum, heads)` and
#'   distribute any positive residual across non-reporting units by proxy
#'   weight. Consented shares-only sources (such as `admin-stats-latam`) apply
#'   reported unit shares directly and distribute `max(0, 1 - raw_share_sum)`
#'   across non-reporting units when the source itself reports less than 100%
#'   of the country.
#' - **Containment roll-up**: finer-depth share units absent from a depth-1
#'   grid (such as French Bas-Rhin and Haut-Rhin beneath `FRA-ALS-1919-2025`,
#'   or Chilean sub-regions beneath `CHL-OTR-1976-2025`) are rolled up one
#'   edge through [polity_containment] active in that year before matching.
#' - **Zero-weight provinces**: if a constrained unit with positive target
#'   share has zero proxy weight across all of its cells, its share is
#'   distributed over its own cells proportionally to `cell_area_frac` with a
#'   `whep_livestock_zero_weight_unit` warning so heads never leak across
#'   province borders or drop out of the national total.
#' - **Fallback provenance**: any `(polity, year, species_group)` whose
#'   container is held at level 0 in `country_grid` or has no matching
#'   subnational share row is allocated with national weighting and stamped
#'   `allocation_level = 0L` and `method_livestock_spatial = "national_proxy"`.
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
  polity_support = NULL,
  admin_shares = NULL,
  level = 0L,
  province_weight = c("species_proxy", "pasture_only", "pasture_cropland")
) {
  proxy_method <- rlang::arg_match(proxy_method)
  area_key <- rlang::arg_match(area_key)
  province_weight_given <- length(province_weight) == 1L
  province_weight <- rlang::arg_match(province_weight)
  level <- .check_livestock_level(level)
  .check_livestock_depth_args(
    level,
    admin_shares,
    province_weight,
    province_weight_given
  )
  livestock_data <- .promote_reporting_polity(livestock_data)
  country_grid <- .promote_reporting_polity(country_grid)
  keyed <- .livestock_key_to_polity(livestock_data, country_grid, years)
  livestock_data <- keyed$livestock_data
  from_legacy_key <- keyed$from_legacy_key
  .check_livestock_polity_keys(
    livestock_data,
    country_grid,
    area_key,
    allow_level = level >= 1L
  )
  native <- rlang::has_name(livestock_data, "polity_code") &&
    rlang::has_name(country_grid, "polity_code")
  geo_col <- if (native) "polity_code" else "area_code"
  if (native) {
    livestock_data <- dplyr::select(livestock_data, -dplyr::any_of("area_code"))
    country_grid <- dplyr::select(country_grid, -dplyr::any_of("area_code"))
  }
  .validate_livestock_inputs(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    geo_col = geo_col
  )
  country_grid <- .normalize_country_grid(country_grid)
  if (level >= 1L) {
    .check_livestock_depth_grid(country_grid)
  }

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
  key_cols <- c("year", geo_col, "species_group")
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
    .check_livestock_polity_grid(
      livestock_data,
      country_grid,
      allow_level = level >= 1L
    )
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
    livestock_data <- .spatial_encode_legacy(livestock_data)
  }

  if (is.null(species_proxy)) {
    species_proxy <- .default_species_proxy()
  }

  years <- sort(unique(livestock_data$year))
  groups <- sort(unique(livestock_data$species_group))

  proxy_types <- .livestock_proxy_types(species_proxy, groups)
  .check_livestock_proxy_inputs(proxy_method, glw_density, groups)

  prepared_shares <- if (level >= 1L) {
    .prep_livestock_admin_shares(
      admin_shares,
      native = native,
      years = years
    )
  } else {
    NULL
  }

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
      if (!native) {
        country_grid_yr <- .spatial_encode_legacy(country_grid_yr)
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
        numeric_cols = numeric_cols,
        native = native,
        level = level,
        admin_shares = prepared_shares,
        province_weight = province_weight
      )
    },
    .progress = length(years) > 5L
  ) |>
    dplyr::bind_rows()

  if (native) {
    return(tibble::as_tibble(result))
  }
  .spatial_decode_legacy(result) |>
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
    pasture_cropland = {
      p <- pasture_yr |>
        dplyr::transmute(lon, lat, p_wt = pasture_ha + rangeland_ha)
      c <- cropland_yr |>
        dplyr::transmute(lon, lat, c_wt = cropland_ha)
      dplyr::full_join(p, c, by = c("lon", "lat")) |>
        dplyr::mutate(
          p_wt = dplyr::if_else(is.na(p_wt), 0, p_wt),
          c_wt = dplyr::if_else(is.na(c_wt), 0, c_wt),
          weight = p_wt + c_wt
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
    mixed = ,
    pasture_cropland = {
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
  numeric_cols,
  native = TRUE,
  level = 0L,
  admin_shares = NULL,
  province_weight = "species_proxy"
) {
  groups <- unique(livestock_yr$species_group)

  if (level >= 1L) {
    return(.spatialize_livestock_year_d1(
      yr = yr,
      livestock_yr = livestock_yr,
      pasture_yr = pasture_yr,
      cropland_yr = cropland_yr,
      country_grid = country_grid,
      proxy_types = proxy_types,
      manure_pattern = manure_pattern,
      glw_density = glw_density,
      grass_productivity = grass_productivity,
      proxy_method = proxy_method,
      numeric_cols = numeric_cols,
      native = native,
      admin_shares = admin_shares,
      province_weight = province_weight
    ))
  }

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
      numeric_cols,
      native = native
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
  numeric_cols,
  native = TRUE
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

  .warn_unallocated_livestock(needed, grid, country_data, native = native)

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
.warn_unallocated_livestock <- function(
  needed,
  grid,
  country_data,
  native = TRUE
) {
  dropped <- setdiff(needed, unique(grid$polity_code))
  if (length(dropped) == 0L) {
    return(invisible(NULL))
  }
  lost_heads <- if (rlang::has_name(country_data, "heads")) {
    country_data |>
      dplyr::filter(.data$polity_code %in% dropped) |>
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
  geo_label <- if (isTRUE(native)) "polity_code" else "area_code"
  codes <- if (isTRUE(native)) sort(dropped) else sort(as.integer(dropped))
  cli::cli_warn(c(
    paste0(
      "{length(dropped)} countr{?y/ies} have national livestock totals ",
      "but no proxy grid cell",
      head_msg,
      ":"
    ),
    "x" = "{length(codes)} {geo_label}{cli::qty(length(codes))}{?s}: {.val {codes}}."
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
  unit_cols <- intersect("level_polity_code", names(grid))
  grp <- c("lon", "lat", "polity_code", unit_cols, time_cols)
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

.check_livestock_polity_col <- function(data, allow_level = FALSE) {
  code <- data$polity_code
  if (!is.character(code) || anyNA(code) || any(!nzchar(trimws(code)))) {
    cli::cli_abort(
      "{.field polity_code} must contain nonmissing, nonempty strings.",
      class = "whep_polity_key"
    )
  }
  if (!allow_level && rlang::has_name(data, "level_polity_code")) {
    cli::cli_abort(
      "Native polity livestock allocation accepts level-0 inputs unless \\
       {.code level = 1L} is requested.",
      class = "whep_polity_key"
    )
  }
  invisible(NULL)
}

.check_livestock_polity_keys <- function(
  national,
  grid,
  area_key,
  allow_level = FALSE
) {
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
  if (
    !native[[2L]] &&
      rlang::has_name(national, "area_code") &&
      rlang::has_name(grid, "area_code")
  ) {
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
  .check_livestock_polity_col(national, allow_level = FALSE)
  .check_livestock_polity_col(grid, allow_level = allow_level)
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

.check_livestock_polity_grid <- function(
  national,
  grid,
  allow_level = FALSE
) {
  years <- sort(unique(as.integer(national$year)))
  cell_keys <- if (allow_level && rlang::has_name(grid, "level_polity_code")) {
    c("polity_code", "level_polity_code", "lon", "lat")
  } else {
    c("polity_code", "lon", "lat")
  }
  missing <- purrr::map(years, function(yr) {
    wanted <- national |>
      dplyr::filter(as.integer(.data$year) == yr) |>
      dplyr::mutate(year = yr)
    available <- .filter_country_grid_year(grid, yr) |>
      dplyr::mutate(year = yr)
    if (anyDuplicated(available[cell_keys]) > 0L) {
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
  country_grid,
  geo_col = "polity_code"
) {
  .check_columns(
    livestock_data,
    c("year", geo_col, "species_group"),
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
    c("lon", "lat", geo_col),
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


# --- Private helpers : depth-1 subnational livestock allocation (#1339) ---

.check_livestock_level <- function(level) {
  if (is.null(level)) {
    return(0L)
  }
  ok <- is.numeric(level) &&
    length(level) == 1L &&
    is.finite(level) &&
    level == trunc(level) &&
    level %in% c(0, 1)
  if (!ok) {
    cli::cli_abort(
      c(
        "{.arg level} must be {.val {0L}} or {.val {1L}}.",
        "x" = "Got {.val {level}}."
      ),
      class = "whep_livestock_invalid_level"
    )
  }
  as.integer(level)
}

.check_livestock_depth_args <- function(
  level,
  admin_shares,
  province_weight,
  province_weight_given
) {
  if (level == 0L && !is.null(admin_shares)) {
    cli::cli_abort(
      c(
        "{.arg admin_shares} was supplied while {.code level = 0L}.",
        "i" = "Pass {.code level = 1L} with a depth-1 {.arg country_grid} to
               enable subnational livestock allocation."
      ),
      class = "whep_livestock_level_mismatch"
    )
  }
  if (
    level == 0L &&
      province_weight_given &&
      !identical(province_weight, "species_proxy")
  ) {
    cli::cli_warn(
      c(
        "{.arg province_weight} ({.val {province_weight}}) is ignored under
         {.code level = 0L}.",
        "i" = "Pass {.code level = 1L} to allocate at subnational depth."
      ),
      class = "whep_livestock_ignored_province_weight"
    )
  }
  invisible(NULL)
}

.check_livestock_depth_grid <- function(country_grid) {
  has_units <- rlang::has_name(country_grid, "level_polity_code") &&
    any(!is.na(country_grid$level_polity_code))
  if (!has_units) {
    cli::cli_abort(
      c(
        "{.arg country_grid} carries no subnational {.field level_polity_code}
         values for {.code level = 1L}.",
        "i" = "Build a depth-1 grid with {.fn read_level_country_grid} or
               {.fn build_allocation_layer}, or run with {.code level = 0L}."
      ),
      class = "whep_livestock_depth_grid"
    )
  }
  invisible(NULL)
}

.read_livestock_admin_shares <- function() {
  read <- read_admin_shares()
  if (nrow(read$shares) == 0L) {
    cli::cli_abort(
      c(
        "No {.val admin-shares} rows are available for {.code level = 1L}.",
        "i" = "Supply {.arg admin_shares} directly or register the
               {.val admin-shares} pin in {.field whep_inputs}."
      ),
      class = "whep_livestock_no_admin_shares"
    )
  }
  read$shares
}

.livestock_shares_proto <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    level_polity_code = character(),
    species_group = character(),
    value = numeric(),
    share_reported = numeric()
  )
}

.prep_livestock_admin_shares <- function(admin_shares, native, years) {
  if (is.null(admin_shares)) {
    admin_shares <- .read_livestock_admin_shares()
  }
  if (!is.data.frame(admin_shares)) {
    cli::cli_abort(
      "{.arg admin_shares} must be a data frame, not
       {.obj_type_friendly {admin_shares}}.",
      class = "whep_livestock_invalid_shares"
    )
  }
  rows <- tibble::as_tibble(admin_shares)
  if (nrow(rows) == 0L) {
    return(.livestock_shares_proto())
  }
  if (rlang::has_name(rows, "indicator_used")) {
    rows <- dplyr::filter(rows, .data$indicator_used == "head_count")
    if (nrow(rows) == 0L) {
      cli::cli_warn(
        c(
          "{.arg admin_shares} contains no {.val head_count} rows.",
          "i" = "All groups will fall back to level-0 national weighting."
        ),
        class = "whep_livestock_no_head_count"
      )
      return(.livestock_shares_proto())
    }
  }
  .check_columns(
    rows,
    c("year", "species_group", "level_polity_code"),
    "admin_shares"
  )
  has_val <- rlang::has_name(rows, "value")
  has_sh <- rlang::has_name(rows, "share")
  if (!has_val && !has_sh) {
    cli::cli_abort(
      "{.arg admin_shares} must carry at least one of {.field value} or
       {.field share}.",
      class = "whep_livestock_invalid_shares"
    )
  }
  if (
    !is.null(years) &&
      length(years) > 0L &&
      (!rlang::has_name(rows, "source") ||
        dplyr::n_distinct(rows$source) <= 1L)
  ) {
    rows <- dplyr::filter(rows, as.integer(.data$year) %in% as.integer(years))
    if (nrow(rows) == 0L) {
      return(.livestock_shares_proto())
    }
  }
  if (
    all(is.na(rows$level_polity_code)) &&
      all(rlang::has_name(rows, c("source", "source_native_id")))
  ) {
    rows <- .resolve_livestock_units(rows)
  }
  rows <- .resolve_livestock_sources(rows)
  rows <- .key_livestock_shares(rows, native = native)
  if (!is.null(years) && length(years) > 0L) {
    rows <- dplyr::filter(rows, as.integer(.data$year) %in% as.integer(years))
  }
  if (nrow(rows) == 0L) {
    return(.livestock_shares_proto())
  }
  rows <- tibble::tibble(
    year = as.integer(rows$year),
    polity_code = as.character(rows$polity_code),
    level_polity_code = as.character(rows$level_polity_code),
    species_group = as.character(rows$species_group),
    value = if (rlang::has_name(rows, "value")) {
      as.numeric(rows$value)
    } else {
      rep(NA_real_, nrow(rows))
    },
    share_reported = if (rlang::has_name(rows, "share")) {
      as.numeric(rows$share)
    } else {
      rep(NA_real_, nrow(rows))
    }
  )
  .check_livestock_shares_vals(rows)
  rows <- .drop_unresolved_ls_shares(rows)
  .check_livestock_shares_key(rows)
  rows
}

.resolve_livestock_units <- function(rows) {
  code_sys <- .admin_code_systems_for(rows$source)
  resolved <- resolve_admin_units(
    dplyr::rename(rows, source_native_unit_id = "source_native_id"),
    code_sys
  )
  resolved$rows |>
    dplyr::rename(source_native_id = "source_native_unit_id") |>
    dplyr::select(-"alias_source")
}

.resolve_livestock_sources <- function(rows) {
  key_geo <- if (rlang::has_name(rows, "polity_code")) {
    "polity_code"
  } else if (rlang::has_name(rows, "area_code")) {
    "area_code"
  } else {
    return(rows)
  }
  key_cols <- c("year", key_geo, "level_polity_code", "species_group")
  has_dups <- anyDuplicated(rows[key_cols]) > 0L
  if (!has_dups || !rlang::has_name(rows, "source")) {
    return(rows)
  }
  non_na <- dplyr::filter(rows, !is.na(.data$level_polity_code))
  if (nrow(non_na) == 0L) {
    return(rows)
  }
  same_source_dup <- anyDuplicated(non_na[c(key_cols, "source")]) > 0L
  schema_cols <- setdiff(
    names(admin_shares_prototype()),
    c("area_code", "species_group", "treatment_value")
  )
  can_resolve <- !same_source_dup &&
    all(rlang::has_name(non_na, schema_cols))
  if (!can_resolve) {
    return(rows)
  }
  resolve_admin_shares(non_na)$shares
}

.key_livestock_shares <- function(rows, native) {
  rows <- .promote_reporting_polity(rows)
  has_pol <- rlang::has_name(rows, "polity_code")
  has_area <- rlang::has_name(rows, "area_code")
  if (native) {
    if (has_pol) {
      return(rows)
    }
    if (!has_area) {
      cli::cli_abort(
        "{.arg admin_shares} must carry {.field polity_code} or
         {.field area_code}.",
        class = "whep_polity_key"
      )
    }
    pairs <- dplyr::distinct(rows, .data$area_code, .data$year)
    resolved <- .ensure_polity_key(pairs)
    idx <- match(
      paste(rows$area_code, rows$year, sep = "\r"),
      paste(resolved$area_code, resolved$year, sep = "\r")
    )
    rows$polity_code <- as.character(resolved$polity_code[idx])
    return(rows)
  }
  if (has_area) {
    return(.spatial_encode_legacy(rows))
  }
  cli::cli_abort(
    "Legacy {.field area_code} livestock allocation requires
     {.field area_code} on {.arg admin_shares}.",
    class = "whep_polity_key"
  )
}

.check_livestock_shares_vals <- function(rows) {
  bad_nonfin <- is.nan(rows$value) |
    is.infinite(rows$value) |
    is.nan(rows$share_reported) |
    is.infinite(rows$share_reported)
  if (any(bad_nonfin)) {
    cli::cli_abort(
      "{sum(bad_nonfin)} {.arg admin_shares} row{?s} carry non-finite
       {.field value} or {.field share}.",
      class = "whep_livestock_invalid_shares"
    )
  }
  bad_neg <- (!is.na(rows$value) & rows$value < 0) |
    (!is.na(rows$share_reported) & rows$share_reported < 0)
  if (any(bad_neg)) {
    cli::cli_abort(
      "{sum(bad_neg)} {.arg admin_shares} row{?s} carry negative
       {.field value} or {.field share}.",
      class = "whep_livestock_invalid_shares"
    )
  }
  neither <- is.na(rows$value) & is.na(rows$share_reported)
  if (any(neither)) {
    cli::cli_abort(
      "{sum(neither)} {.arg admin_shares} row{?s} carry neither
       {.field value} nor {.field share}.",
      class = "whep_livestock_invalid_shares"
    )
  }
  invisible(NULL)
}

.drop_unresolved_ls_shares <- function(rows) {
  miss <- is.na(rows$level_polity_code) |
    !nzchar(trimws(rows$level_polity_code))
  if (!any(miss)) {
    return(rows)
  }
  cli::cli_warn(
    c(
      "{sum(miss)} {.arg admin_shares} row{?s} carry no
       {.field level_polity_code} and are dropped.",
      "i" = "Resolve source-native unit identifiers with
             {.fn resolve_admin_units} before allocating."
    ),
    class = "whep_livestock_unresolved_shares"
  )
  rows[!miss, , drop = FALSE]
}

.check_livestock_shares_key <- function(rows) {
  keys <- c("year", "polity_code", "level_polity_code", "species_group")
  n_dup <- sum(duplicated(rows[keys]))
  if (n_dup > 0L) {
    cli::cli_abort(
      c(
        "{.arg admin_shares} has {n_dup} duplicate
         (year, polity, unit, species_group) row{?s}.",
        "i" = "Resolve competing sources first with {.fn resolve_admin_shares}."
      ),
      class = "whep_livestock_duplicate_shares"
    )
  }
  invisible(NULL)
}

.livestock_depth_proxy_type <- function(proxy_type, province_weight) {
  switch(
    province_weight,
    species_proxy = proxy_type,
    pasture_only = "pasture",
    pasture_cropland = "pasture_cropland"
  )
}

.livestock_spatial_method <- function(province_weight) {
  paste0("admin_shares_", province_weight)
}

.build_one_proxy_grid <- function(
  grp,
  proxy_type,
  pasture_yr,
  cropland_yr,
  country_grid,
  manure_pattern,
  glw_density,
  grass_productivity,
  proxy_method
) {
  if (proxy_method == "glw3") {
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
}

.spatialize_livestock_year_d1 <- function(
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
  numeric_cols,
  native,
  admin_shares,
  province_weight
) {
  groups <- unique(livestock_yr$species_group)
  shares_yr <- dplyr::filter(admin_shares, .data$year == yr)

  purrr::map(groups, \(grp) {
    grp_data <- dplyr::filter(livestock_yr, .data$species_group == grp)
    proxy_type <- proxy_types[[grp]]
    depth_type <- .livestock_depth_proxy_type(proxy_type, province_weight)

    proxy_l0 <- .build_one_proxy_grid(
      grp,
      proxy_type,
      pasture_yr,
      cropland_yr,
      country_grid,
      manure_pattern,
      glw_density,
      grass_productivity,
      proxy_method
    )
    proxy_l1 <- if (identical(depth_type, proxy_type)) {
      proxy_l0
    } else {
      .build_one_proxy_grid(
        grp,
        depth_type,
        pasture_yr,
        cropland_yr,
        country_grid,
        manure_pattern,
        glw_density,
        grass_productivity,
        proxy_method
      )
    }

    .allocate_livestock_depth(
      yr = yr,
      grp = grp,
      grp_data = grp_data,
      country_grid = country_grid,
      proxy_l0 = proxy_l0,
      proxy_l1 = proxy_l1,
      shares_grp = dplyr::filter(shares_yr, .data$species_group == grp),
      numeric_cols = numeric_cols,
      native = native,
      proxy_method = proxy_method,
      proxy_type = proxy_type,
      depth_type = depth_type,
      grass_productivity = grass_productivity,
      glw_density = glw_density,
      province_weight = province_weight
    )
  }) |>
    dplyr::bind_rows()
}

.sum_or_na <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

# Roll up depth-2 admin-share units (e.g. FRA-67/68 beneath FRA-ALS-1919-2025,
# CHL sub-regions beneath CHL-OTR-1976-2025) onto their active depth-1 parent
# in `country_grid` via `whep::polity_containment` before matching.
.rollup_livestock_units <- function(shares_grp, grid_units, yr) {
  if (nrow(shares_grp) == 0L || nrow(grid_units) == 0L) {
    return(shares_grp)
  }
  grid_keys <- paste(
    grid_units$polity_code,
    grid_units$level_polity_code,
    sep = "\r"
  )
  sh_keys <- paste(
    shares_grp$polity_code,
    shares_grp$level_polity_code,
    sep = "\r"
  )
  missing_idx <- which(!(sh_keys %in% grid_keys))
  if (length(missing_idx) == 0L) {
    return(shares_grp)
  }
  pc <- whep::polity_containment
  max_end <- max(pc$end_year, na.rm = TRUE)
  active <- pc$start_year <= yr &
    (yr < pc$end_year | (pc$end_year == max_end & yr == max_end))
  edges <- pc[
    active &
      pc$member_code %in% unique(shares_grp$level_polity_code[missing_idx]),
    c("member_code", "container_code"),
    drop = FALSE
  ]
  if (nrow(edges) == 0L) {
    return(shares_grp)
  }
  edges <- edges[!duplicated(edges), , drop = FALSE]
  unambig <- !duplicated(edges$member_code) &
    !duplicated(edges$member_code, fromLast = TRUE)
  edges <- edges[unambig, , drop = FALSE]
  if (nrow(edges) == 0L) {
    return(shares_grp)
  }
  mapped <- edges$container_code[match(
    shares_grp$level_polity_code[missing_idx],
    edges$member_code
  )]
  cand_keys <- paste(shares_grp$polity_code[missing_idx], mapped, sep = "\r")
  hit <- !is.na(mapped) & (cand_keys %in% grid_keys)
  if (!any(hit)) {
    return(shares_grp)
  }
  shares_grp$level_polity_code[missing_idx[hit]] <- mapped[hit]
  shares_grp |>
    dplyr::summarise(
      value = .sum_or_na(.data$value),
      share_reported = .sum_or_na(.data$share_reported),
      .by = c("year", "polity_code", "level_polity_code", "species_group")
    )
}

.warn_unmatched_ls_shares <- function(shares_grp, grid_units, yr, grp) {
  if (nrow(shares_grp) == 0L) {
    return(invisible(NULL))
  }
  grid_keys <- paste(
    grid_units$polity_code,
    grid_units$level_polity_code,
    sep = "\r"
  )
  sh_keys <- paste(
    shares_grp$polity_code,
    shares_grp$level_polity_code,
    sep = "\r"
  )
  orphan <- shares_grp[!(sh_keys %in% grid_keys), , drop = FALSE]
  if (nrow(orphan) == 0L) {
    return(invisible(NULL))
  }
  units <- sort(unique(orphan$level_polity_code))
  cli::cli_warn(
    c(
      "{nrow(orphan)} {.arg admin_shares} row{?s} for {.val {grp}} in {yr}
       name{?s/} subnational unit{?s} absent from {.arg country_grid}:",
      "x" = "{length(units)} unit{?s}: {.val {utils::head(units, 8L)}}."
    ),
    class = "whep_livestock_unmatched_shares"
  )
}

.allocate_livestock_depth <- function(
  yr,
  grp,
  grp_data,
  country_grid,
  proxy_l0,
  proxy_l1,
  shares_grp,
  numeric_cols,
  native,
  proxy_method,
  proxy_type,
  depth_type,
  grass_productivity,
  glw_density,
  province_weight
) {
  if (nrow(grp_data) == 0L) {
    return(tibble::tibble())
  }
  needed <- unique(grp_data$polity_code)
  grid_need <- dplyr::filter(country_grid, .data$polity_code %in% needed)
  grid_units <- grid_need |>
    dplyr::filter(!is.na(.data$level_polity_code)) |>
    dplyr::mutate(year = yr) |>
    dplyr::distinct(.data$year, .data$polity_code, .data$level_polity_code)

  shares_need <- dplyr::filter(shares_grp, .data$polity_code %in% needed)
  raw_share_totals <- if (nrow(shares_need) > 0L) {
    shares_need |>
      dplyr::summarise(
        raw_share_sum = sum(
          .data$share_reported[is.na(.data$value)],
          na.rm = TRUE
        ),
        .by = c("year", "polity_code", "species_group")
      )
  } else {
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      species_group = character(),
      raw_share_sum = numeric()
    )
  }

  shares_rolled <- .rollup_livestock_units(shares_need, grid_units, yr)
  .warn_unmatched_ls_shares(shares_rolled, grid_units, yr, grp)

  unit_plan <- .build_livestock_unit_shares(
    yr = yr,
    grp = grp,
    grp_data = grp_data,
    grid_need = grid_need,
    proxy_l1 = proxy_l1,
    shares_rolled = shares_rolled,
    raw_share_totals = raw_share_totals
  )

  d1_pols <- unique(unit_plan$polity_code[unit_plan$allocation_level == 1L])
  l0_data <- dplyr::filter(grp_data, !(.data$polity_code %in% d1_pols))
  d1_data <- dplyr::filter(grp_data, .data$polity_code %in% d1_pols)

  parts <- list()
  if (nrow(d1_data) > 0L) {
    d1_units <- dplyr::filter(unit_plan, .data$allocation_level == 1L)
    parts[[length(parts) + 1L]] <- .distribute_depth_group(
      yr = yr,
      grp = grp,
      grp_data = d1_data,
      unit_shares = d1_units,
      grid_need = dplyr::filter(grid_need, .data$polity_code %in% d1_pols),
      proxy_l1 = dplyr::filter(proxy_l1, .data$polity_code %in% d1_pols),
      numeric_cols = numeric_cols
    ) |>
      dplyr::mutate(
        year = yr,
        species_group = grp,
        .before = 1L
      ) |>
      dplyr::mutate(
        method_livestock_proxy = .livestock_proxy_method(
          proxy_method,
          depth_type,
          grass_productivity,
          glw_density
        ),
        allocation_level = 1L,
        method_livestock_spatial = .livestock_spatial_method(province_weight)
      )
  }

  if (nrow(l0_data) > 0L) {
    if (nrow(proxy_l0) == 0L) {
      .warn_empty_proxy_grid(grp, yr, proxy_method)
    } else {
      parts[[length(parts) + 1L]] <- .allocate_livestock_to_grid(
        l0_data,
        proxy_l0,
        numeric_cols,
        native = native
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
          ),
          allocation_level = 0L,
          method_livestock_spatial = "national_proxy"
        )
    }
  }

  dplyr::bind_rows(parts)
}

.build_livestock_unit_shares <- function(
  yr,
  grp,
  grp_data,
  grid_need,
  proxy_l1,
  shares_rolled,
  raw_share_totals
) {
  unit_cells <- grid_need |>
    dplyr::filter(!is.na(.data$level_polity_code)) |>
    dplyr::mutate(year = yr) |>
    dplyr::summarise(
      area_frac_sum = sum(.data$cell_area_frac),
      .by = c("year", "polity_code", "level_polity_code")
    )
  if (nrow(unit_cells) == 0L || nrow(shares_rolled) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      unit_share = numeric(),
      allocation_level = integer()
    ))
  }

  unit_wt <- if (
    nrow(proxy_l1) > 0L && rlang::has_name(proxy_l1, "level_polity_code")
  ) {
    proxy_l1 |>
      dplyr::filter(!is.na(.data$level_polity_code)) |>
      dplyr::mutate(year = yr) |>
      dplyr::summarise(
        proxy_weight = sum(.data$weight),
        .by = c("year", "polity_code", "level_polity_code")
      )
  } else {
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      proxy_weight = numeric()
    )
  }

  nat_heads <- grp_data |>
    dplyr::mutate(
      year = as.integer(.data$year),
      nat_heads = if (rlang::has_name(grp_data, "heads")) {
        as.numeric(.data$heads)
      } else {
        NA_real_
      }
    ) |>
    dplyr::select("year", "polity_code", "nat_heads")

  rows <- unit_cells |>
    dplyr::inner_join(nat_heads, by = c("year", "polity_code")) |>
    dplyr::left_join(
      unit_wt,
      by = c("year", "polity_code", "level_polity_code")
    ) |>
    dplyr::mutate(proxy_weight = dplyr::coalesce(.data$proxy_weight, 0)) |>
    dplyr::left_join(
      dplyr::select(
        shares_rolled,
        "year",
        "polity_code",
        "level_polity_code",
        "value",
        "share_reported"
      ),
      by = c("year", "polity_code", "level_polity_code"),
      na_matches = "never"
    ) |>
    dplyr::left_join(
      dplyr::select(raw_share_totals, "year", "polity_code", "raw_share_sum"),
      by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      reports_val = !is.na(.data$value),
      reports_sh = !is.na(.data$share_reported),
      reports = .data$reports_val | .data$reports_sh
    ) |>
    dplyr::mutate(
      n_units = dplyr::n(),
      n_reporting = sum(.data$reports),
      n_valued = sum(.data$reports_val),
      admin_sum = sum(.data$value[.data$reports_val]),
      matched_sh_sum = sum(.data$share_reported[
        .data$reports & !.data$reports_val
      ]),
      .by = c("year", "polity_code")
    ) |>
    dplyr::filter(.data$n_reporting > 0L)

  if (nrow(rows) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      unit_share = numeric(),
      allocation_level = integer()
    ))
  }

  rows <- rows |>
    dplyr::mutate(
      candidate = dplyr::if_else(
        .data$n_valued > 0L,
        !.data$reports_val,
        !.data$reports
      )
    ) |>
    dplyr::mutate(
      cand_wt = sum(.data$proxy_weight[.data$candidate]),
      cand_af = sum(.data$area_frac_sum[.data$candidate]),
      cand_decl = sum(
        .data$share_reported[.data$candidate & .data$reports_sh],
        na.rm = TRUE
      ),
      n_cand = sum(.data$candidate),
      n_cand_decl = sum(.data$candidate & .data$reports_sh),
      .by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      cand_share = dplyr::case_when(
        !.data$candidate ~ 0,
        .data$n_cand > 0L &
          .data$n_cand_decl == .data$n_cand &
          .data$cand_decl > 0 ~
          .data$share_reported / .data$cand_decl,
        .data$cand_wt > 0 ~ .data$proxy_weight / .data$cand_wt,
        .data$cand_af > 0 ~ .data$area_frac_sum / .data$cand_af,
        .default = 0
      ),
      basis = dplyr::case_when(
        .data$n_valued == 0L ~ "shares_only",
        .data$n_valued == .data$n_units ~ "valued_full",
        .default = "valued_partial"
      ),
      val_denom = dplyr::case_when(
        .data$basis == "valued_full" ~ .data$admin_sum,
        .data$basis == "valued_partial" ~
          pmax(
            .data$admin_sum,
            dplyr::if_else(
              !is.na(.data$nat_heads) & .data$nat_heads > 0,
              .data$nat_heads,
              .data$admin_sum
            )
          ),
        .default = NA_real_
      ),
      raw_resid = dplyr::case_when(
        .data$basis == "valued_partial" &
          !is.na(.data$val_denom) &
          .data$val_denom > 0 ~
          pmax(0, 1 - .data$admin_sum / .data$val_denom),
        .data$basis == "shares_only" & .data$n_cand > 0L ~
          dplyr::if_else(
            1 - dplyr::coalesce(.data$raw_share_sum, 1) > 1e-6,
            pmax(0, 1 - dplyr::coalesce(.data$raw_share_sum, 1)),
            0
          ),
        .default = 0
      ),
      zero_admin = dplyr::case_when(
        .data$basis == "shares_only" ~ .data$matched_sh_sum <= 0,
        .data$basis == "valued_full" ~ .data$admin_sum <= 0,
        .data$basis == "valued_partial" ~
          is.na(.data$val_denom) | .data$val_denom <= 0,
        .default = TRUE
      ),
      unit_share = dplyr::case_when(
        .data$zero_admin ~ 0,
        .data$basis == "valued_full" ~ .data$value / .data$admin_sum,
        .data$basis == "valued_partial" & .data$reports_val ~
          .data$value / .data$val_denom,
        .data$basis == "valued_partial" ~ .data$raw_resid * .data$cand_share,
        .data$basis == "shares_only" & .data$reports ~
          (1 - .data$raw_resid) * (.data$share_reported / .data$matched_sh_sum),
        .data$basis == "shares_only" ~ .data$raw_resid * .data$cand_share,
        .default = 0
      ),
      allocation_level = dplyr::if_else(.data$zero_admin, 0L, 1L)
    )

  zero_pos <- rows |>
    dplyr::filter(.data$zero_admin, dplyr::coalesce(.data$nat_heads, 1) > 0) |>
    dplyr::pull("polity_code") |>
    unique()
  if (length(zero_pos) > 0L) {
    .warn_zero_admin_sum(zero_pos, yr, grp)
  }

  dplyr::select(
    rows,
    "year",
    "polity_code",
    "level_polity_code",
    "unit_share",
    "allocation_level"
  )
}

.warn_zero_admin_sum <- function(polities, yr, grp) {
  cli::cli_warn(
    c(
      "{length(polities)} polit{?y/ies} report{?s/} all-zero subnational shares for
       {.val {grp}} in {yr} while national heads are positive:",
      "x" = "{.val {sort(polities)}}.",
      "i" = "Falling back to level-0 national weighting for those groups."
    ),
    class = "whep_livestock_zero_admin_sum"
  )
}

.warn_zero_weight_units <- function(units, yr, grp) {
  cli::cli_warn(
    c(
      "{length(units)} subnational unit{?s} carry positive head share for
       {.val {grp}} in {yr} but zero proxy weight across all cells:",
      "x" = "{.val {utils::head(sort(units), 8L)}}.",
      "i" = "Distributing each unit's share over its own cells proportionally
             to {.field cell_area_frac} to conserve national and provincial
             totals without cross-border leakage."
    ),
    class = "whep_livestock_zero_weight_unit"
  )
}

.distribute_depth_group <- function(
  yr,
  grp,
  grp_data,
  unit_shares,
  grid_need,
  proxy_l1,
  numeric_cols
) {
  keep_ids <- intersect(
    c("polycell_id", "cell_id", "polity_code", "level_polity_code"),
    names(grid_need)
  )
  base_cells <- grid_need |>
    dplyr::filter(!is.na(.data$level_polity_code)) |>
    dplyr::mutate(year = yr) |>
    dplyr::select(
      "year",
      dplyr::all_of(keep_ids),
      "lon",
      "lat",
      "cell_area_frac"
    )

  if (nrow(proxy_l1) > 0L) {
    wt_tbl <- proxy_l1 |>
      dplyr::mutate(year = yr) |>
      dplyr::select(
        "year",
        "polity_code",
        "level_polity_code",
        "lon",
        "lat",
        "weight"
      )
    cells <- base_cells |>
      dplyr::left_join(
        wt_tbl,
        by = c("year", "polity_code", "level_polity_code", "lon", "lat")
      ) |>
      dplyr::mutate(weight = dplyr::coalesce(.data$weight, 0))
  } else {
    cells <- dplyr::mutate(base_cells, weight = 0)
  }

  cells <- cells |>
    dplyr::inner_join(
      unit_shares,
      by = c("year", "polity_code", "level_polity_code")
    ) |>
    dplyr::mutate(
      unit_wt_sum = sum(.data$weight),
      unit_af_sum = sum(.data$cell_area_frac),
      .by = c("year", "polity_code", "level_polity_code")
    )

  zero_wt_units <- cells |>
    dplyr::filter(.data$unit_share > 0, .data$unit_wt_sum <= 0) |>
    dplyr::pull("level_polity_code") |>
    unique()
  if (length(zero_wt_units) > 0L) {
    .warn_zero_weight_units(zero_wt_units, yr, grp)
  }

  cells <- cells |>
    dplyr::mutate(
      within_share = dplyr::case_when(
        .data$unit_wt_sum > 0 ~ .data$weight / .data$unit_wt_sum,
        .data$unit_share > 0 & .data$unit_af_sum > 0 ~
          .data$cell_area_frac / .data$unit_af_sum,
        .default = 0
      ),
      share = .data$unit_share * .data$within_share
    ) |>
    dplyr::filter(
      .data$weight > 0 | (.data$unit_share > 0 & .data$unit_wt_sum <= 0)
    )

  join_cols <- grp_data |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    dplyr::select("year", "polity_code", dplyr::all_of(numeric_cols))

  cells <- cells |>
    dplyr::inner_join(join_cols, by = c("year", "polity_code"))

  .distribute_livestock_values(cells, numeric_cols)
}

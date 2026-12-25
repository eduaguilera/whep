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
  livestock_in <- livestock_data
  pasture_in <- gridded_pasture
  cropland_in <- gridded_cropland
  grid_in <- country_grid
  livestock_data <- .slp_ls_as_tibble(livestock_data)
  gridded_pasture <- .slp_ls_as_tibble(gridded_pasture)
  gridded_cropland <- .slp_ls_as_tibble(gridded_cropland)
  country_grid <- .slp_ls_as_tibble(country_grid)
  species_proxy <- .slp_ls_as_tibble(species_proxy)
  manure_pattern <- .slp_ls_as_tibble(manure_pattern)
  glw_density <- .slp_ls_as_tibble(glw_density)
  grass_productivity <- .slp_ls_as_tibble(grass_productivity)
  polity_support <- .slp_ls_as_tibble(polity_support)
  admin_shares <- .slp_ls_as_tibble(admin_shares)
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

  years <- sort(unique(as.integer(livestock_data$year)))
  ls_idx <- .slp_ls_year_index(livestock_data)
  grids_by_year <- NULL

  if (native) {
    grids_by_year <- .slp_ls_grids_by_year(country_grid, years, native = TRUE)
    reconciled <- .livestock_reconcile_polity(
      livestock_data,
      country_grid,
      numeric_cols,
      allow_unmatched = from_legacy_key,
      grids_by_year = grids_by_year,
      ls_idx = ls_idx
    )
    livestock_data <- reconciled$livestock_data
    country_grid <- reconciled$country_grid
    if (isTRUE(reconciled$changed)) {
      years <- sort(unique(as.integer(livestock_data$year)))
      ls_idx <- .slp_ls_year_index(livestock_data)
      grids_by_year <- .slp_ls_grids_by_year(country_grid, years, native = TRUE)
    }
    .check_livestock_polity_grid(
      livestock_data,
      country_grid,
      allow_level = level >= 1L,
      grids_by_year = grids_by_year,
      ls_idx = ls_idx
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
    years <- sort(unique(as.integer(livestock_data$year)))
    ls_idx <- .slp_ls_year_index(livestock_data)
    grids_by_year <- .slp_ls_grids_by_year(country_grid, years, native = FALSE)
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

  pasture_idx <- .slp_ls_year_index(gridded_pasture)
  cropland_idx <- .slp_ls_year_index(gridded_cropland)
  shares_idx <- if (!is.null(prepared_shares)) {
    .slp_ls_year_index(prepared_shares)
  } else {
    NULL
  }
  manure_prep <- if (!is.null(manure_pattern)) {
    .slp_ls_prep_layer(manure_pattern, "manure_intensity")
  } else {
    NULL
  }
  grass_prep <- if (!is.null(grass_productivity)) {
    .slp_ls_prep_layer(grass_productivity, "grass_npp")
  } else {
    NULL
  }
  glw_by_grp <- if (proxy_method == "glw3") {
    .slp_ls_split_glw(glw_density)
  } else {
    NULL
  }

  glw_label <- if (proxy_method == "glw3") {
    .glw_proxy_label(glw_density)
  } else {
    NULL
  }

  cli::cli_alert_info(
    "Spatializing {length(groups)} groups over {length(years)} years"
  )

  parts <- purrr::map(
    years,
    \(yr) {
      yr_key <- as.character(as.integer(yr))
      country_grid_yr <- grids_by_year[[yr_key]]
      if (is.null(country_grid_yr) || nrow(country_grid_yr) == 0L) {
        cli::cli_abort("No {.arg country_grid} rows valid for year {yr}.")
      }
      .spatialize_livestock_year(
        yr = yr,
        livestock_yr = .slp_ls_slice_year(livestock_data, ls_idx, yr_key),
        pasture_yr = .slp_ls_slice_year(gridded_pasture, pasture_idx, yr_key),
        cropland_yr = .slp_ls_slice_year(
          gridded_cropland,
          cropland_idx,
          yr_key
        ),
        country_grid = country_grid_yr,
        proxy_types = proxy_types,
        manure_pattern = manure_pattern,
        glw_density = glw_density,
        grass_productivity = grass_productivity,
        proxy_method = proxy_method,
        numeric_cols = numeric_cols,
        native = native,
        level = level,
        admin_shares = if (!is.null(prepared_shares)) {
          .slp_ls_slice_year(prepared_shares, shares_idx, yr_key)
        } else {
          NULL
        },
        province_weight = province_weight,
        manure_prep = manure_prep,
        grass_prep = grass_prep,
        glw_by_grp = glw_by_grp,
        glw_label = glw_label
      )
    },
    .progress = length(years) > 5L
  )
  result <- .slp_ls_bind_rows(parts)
  if (nrow(result) == 0L) {
    result <- .empty_livestock_result(
      livestock_data = livestock_data,
      country_grid = country_grid,
      numeric_cols = numeric_cols,
      native = native,
      level = level
    )
  }

  if (native) {
    return(whep_carry_access(
      .slp_ls_as_tibble(result),
      livestock_in,
      pasture_in,
      cropland_in,
      grid_in,
      species_proxy,
      manure_pattern,
      glw_density,
      grass_productivity,
      polity_support,
      admin_shares,
      prepared_shares
    ))
  }
  out <- .spatial_decode_legacy(result) |>
    .spatialize_apply_area_key(area_key, numeric_cols) |>
    .add_reporting_polity_columns()
  whep_carry_access(
    out,
    livestock_in,
    pasture_in,
    cropland_in,
    grid_in,
    species_proxy,
    manure_pattern,
    glw_density,
    grass_productivity,
    polity_support,
    admin_shares,
    prepared_shares
  )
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
  grass_productivity = NULL,
  manure_prep = NULL,
  grass_prep = NULL,
  cg_dt = NULL
) {
  lu_dt <- .slp_ls_build_lu(
    proxy_type,
    pasture_yr,
    cropland_yr,
    for_glw = FALSE
  )
  id_cols <- .compartment_id_cols(country_grid)
  keep_cg <- unique(c(id_cols, "lon", "lat", "cell_area_frac"))
  if (is.null(cg_dt)) {
    cg_dt <- data.table::as.data.table(.slp_ls_cols(country_grid, keep_cg))
  }

  if (nrow(lu_dt) == 0L || nrow(cg_dt) == 0L) {
    out_cols <- c(id_cols, "lon", "lat")
    out <- .slp_ls_cols(country_grid, out_cols)[0L, , drop = FALSE]
    out$weight <- numeric(0L)
    return(out)
  }

  joined <- cg_dt[
    lu_dt,
    on = c("lon", "lat"),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  w <- joined[["weight"]] * joined[["cell_area_frac"]]
  pos <- !is.na(w) & w > 0
  if (!all(pos)) {
    joined <- joined[pos]
    w <- w[pos]
  }
  data.table::set(joined, j = "weight", value = w)

  # Optionally weight grazers by grass productivity so animals follow grass
  # production, not just area (deserts get fewer than savannas). Uses the
  # exogenous natural-grass NPP to avoid the livestock -> lsuha -> NPP loop.
  if (
    !is.null(grass_productivity) && proxy_type %in% c("pasture", "rangeland")
  ) {
    g_prep <- grass_prep %||%
      .slp_ls_prep_layer(grass_productivity, "grass_npp")
    joined <- .slp_ls_attach_layer(joined, g_prep, "grass_npp")
    joined <- .check_proxy_layer_joined(
      joined,
      "grass_npp",
      "grass_productivity"
    )
    gn <- joined[["grass_npp"]]
    w <- joined[["weight"]]
    has_g <- !is.na(gn)
    if (any(has_g)) {
      w[has_g] <- w[has_g] * gn[has_g]
    }
    pos <- !is.na(w) & w > 0
    if (!all(pos)) {
      joined <- joined[pos]
      w <- w[pos]
    }
    data.table::set(joined, j = "weight", value = w)
    data.table::set(joined, j = "grass_npp", value = NULL)
  }

  # Optionally multiply by manure-intensity reference pattern
  if (!is.null(manure_pattern)) {
    m_prep <- manure_prep %||%
      .slp_ls_prep_layer(manure_pattern, "manure_intensity")
    joined <- .slp_ls_attach_layer(joined, m_prep, "manure_intensity")
    joined <- .check_proxy_layer_joined(
      joined,
      "manure_intensity",
      "manure_pattern"
    )
    mi <- joined[["manure_intensity"]]
    mi[is.na(mi)] <- 0
    max_intensity <- if (length(mi) > 0L) max(mi) else 0
    if (max_intensity > 0) {
      data.table::set(
        joined,
        j = "weight",
        value = joined[["weight"]] * (0.7 + 0.3 * mi / max_intensity)
      )
    }
  }

  out_cols <- c(id_cols, "lon", "lat", "weight")
  out <- joined[, out_cols, with = FALSE]
  .slp_ls_dt_to_tibble(out)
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
  if (nrow(grid) == 0L || any(!is.na(grid[[value_col]]))) {
    return(grid)
  }
  joined <- tibble::as_tibble(grid) |>
    dplyr::mutate(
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
  proxy_type,
  glw_grp = NULL,
  lu_dt = NULL,
  cg_dt = NULL,
  lu_cg_dt = NULL
) {
  id_cols <- .compartment_id_cols(country_grid)
  if (is.null(glw_grp)) {
    keep_g <- which(glw_density$species_group == group)
    glw_dt <- data.table::data.table(
      lon = glw_density$lon[keep_g],
      lat = glw_density$lat[keep_g],
      density = glw_density$density[keep_g]
    )
  } else {
    glw_dt <- glw_grp
  }

  if (is.null(lu_cg_dt)) {
    if (is.null(lu_dt)) {
      lu_dt <- .slp_ls_build_lu(
        proxy_type,
        pasture_yr,
        cropland_yr,
        for_glw = TRUE
      )
    }
    if (is.null(cg_dt)) {
      keep_cg <- unique(c(id_cols, "lon", "lat", "cell_area_frac"))
      cg_dt <- data.table::as.data.table(.slp_ls_cols(country_grid, keep_cg))
    }
    lu_cg_dt <- .slp_ls_glw_lu_cg(lu_dt, cg_dt)
  }

  if (nrow(glw_dt) == 0L || nrow(lu_cg_dt) == 0L) {
    out <- .slp_ls_cols(country_grid, c(id_cols, "lon", "lat"))[
      0L,
      ,
      drop = FALSE
    ]
    out$weight <- numeric(0L)
    return(out)
  }

  m2 <- lu_cg_dt[
    glw_dt,
    on = c("lon", "lat"),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  w <- m2[["density"]] * m2[["cell_area_frac"]]
  pos <- !is.na(w) & w > 0
  if (!all(pos)) {
    m2 <- m2[pos]
    w <- w[pos]
  }
  data.table::set(m2, j = "weight", value = w)
  out_cols <- c(id_cols, "lon", "lat", "weight")
  out <- m2[, out_cols, with = FALSE]
  .slp_ls_dt_to_tibble(out)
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
  province_weight = "species_proxy",
  manure_prep = NULL,
  grass_prep = NULL,
  glw_by_grp = NULL,
  glw_label = NULL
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
      province_weight = province_weight,
      manure_prep = manure_prep,
      grass_prep = grass_prep,
      glw_by_grp = glw_by_grp,
      glw_label = glw_label
    ))
  }

  id_cols <- .compartment_id_cols(country_grid)
  keep_cg <- unique(c(id_cols, "lon", "lat", "cell_area_frac"))
  cg_dt <- data.table::as.data.table(.slp_ls_cols(country_grid, keep_cg))
  grp_idx_map <- split(seq_len(nrow(livestock_yr)), livestock_yr$species_group)
  proxy_cache <- new.env(parent = emptyenv())
  lu_cache <- new.env(parent = emptyenv())

  parts <- purrr::map(groups, \(grp) {
    grp_data <- livestock_yr[grp_idx_map[[grp]], , drop = FALSE]
    proxy_type <- proxy_types[[grp]]

    proxy_grid <- if (proxy_method == "glw3") {
      lu_key <- if (proxy_type %in% c("pasture", "rangeland")) {
        "pasture"
      } else if (proxy_type %in% c("mixed", "pasture_cropland")) {
        "mixed"
      } else {
        proxy_type
      }
      if (!exists(lu_key, envir = lu_cache, inherits = FALSE)) {
        lu_dt <- .slp_ls_build_lu(
          proxy_type,
          pasture_yr,
          cropland_yr,
          for_glw = TRUE
        )
        assign(
          lu_key,
          .slp_ls_glw_lu_cg(lu_dt, cg_dt),
          envir = lu_cache
        )
      }
      .build_glw_proxy_grid(
        grp,
        glw_density,
        pasture_yr,
        cropland_yr,
        country_grid,
        proxy_type,
        glw_grp = if (!is.null(glw_by_grp)) glw_by_grp[[grp]] else NULL,
        lu_cg_dt = get(lu_key, envir = lu_cache, inherits = FALSE)
      )
    } else {
      if (!exists(proxy_type, envir = proxy_cache, inherits = FALSE)) {
        assign(
          proxy_type,
          .build_proxy_grid(
            proxy_type,
            pasture_yr,
            cropland_yr,
            country_grid,
            manure_pattern,
            grass_productivity,
            manure_prep = manure_prep,
            grass_prep = grass_prep,
            cg_dt = cg_dt
          ),
          envir = proxy_cache
        )
      }
      get(proxy_type, envir = proxy_cache, inherits = FALSE)
    }

    if (nrow(proxy_grid) == 0L) {
      .warn_empty_proxy_grid(grp, yr, proxy_method)
      return(tibble::tibble())
    }

    alloc <- .allocate_livestock_to_grid(
      grp_data,
      proxy_grid,
      numeric_cols,
      native = native
    )
    n_out <- nrow(alloc)
    pm_label <- if (proxy_method == "glw3" && !is.null(glw_label)) {
      glw_label
    } else {
      .livestock_proxy_method(
        proxy_method,
        proxy_type,
        grass_productivity,
        glw_density
      )
    }
    out_cols <- c(
      list(year = rep(yr, n_out), species_group = rep(grp, n_out)),
      as.list(alloc),
      list(method_livestock_proxy = rep(pm_label, n_out))
    )
    tibble::new_tibble(out_cols, nrow = n_out)
  })
  .slp_ls_bind_rows(parts)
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
  cd_pol <- country_data$polity_code
  needed <- unique(cd_pol)
  pg_pol <- proxy_grid$polity_code
  keep <- which(pg_pol %in% needed)

  if (length(keep) < nrow(proxy_grid)) {
    pg_sub_pol <- pg_pol[keep]
  } else {
    pg_sub_pol <- pg_pol
  }

  .warn_unallocated_livestock(
    needed,
    list(polity_code = pg_sub_pol),
    country_data,
    native = native
  )

  id_cols <- .compartment_id_cols(proxy_grid)
  if (length(keep) == 0L) {
    out_cols <- c(
      as.list(proxy_grid[0L, c(id_cols, "lon", "lat"), drop = FALSE]),
      stats::setNames(
        lapply(numeric_cols, \(col) country_data[[col]][0L] * numeric(0L)),
        numeric_cols
      )
    )
    return(tibble::new_tibble(out_cols, nrow = 0L))
  }

  w_k <- proxy_grid$weight[keep]
  grp_id <- match(pg_sub_pol, needed)
  w_tot <- .slp_ls_sum_by_int(w_k, grp_id, length(needed))
  w_row <- w_tot[grp_id]
  share <- data.table::fifelse(w_row > 0, w_k / w_row, 0)

  if (!anyDuplicated(cd_pol)) {
    cd_idx <- match(pg_sub_pol, cd_pol)
    out_cols <- vector("list", length(id_cols) + 2L + length(numeric_cols))
    names(out_cols) <- c(id_cols, "lon", "lat", numeric_cols)
    for (col in id_cols) {
      out_cols[[col]] <- proxy_grid[[col]][keep]
    }
    out_cols[["lon"]] <- proxy_grid[["lon"]][keep]
    out_cols[["lat"]] <- proxy_grid[["lat"]][keep]
    for (col in numeric_cols) {
      out_cols[[col]] <- country_data[[col]][cd_idx] * share
    }
    return(tibble::new_tibble(out_cols, nrow = length(keep)))
  }

  yr <- as.integer(country_data$year[[1L]])
  grid_dt <- data.table::as.data.table(
    .slp_ls_cols(proxy_grid, c(id_cols, "lon", "lat"))[keep, , drop = FALSE]
  )
  data.table::set(grid_dt, j = "year", value = rep(yr, length(keep)))
  data.table::set(grid_dt, j = "share", value = share)
  cd_dt <- data.table::as.data.table(
    .slp_ls_cols(country_data, c("polity_code", numeric_cols))
  )
  data.table::set(cd_dt, j = "year", value = as.integer(country_data$year))
  joined <- cd_dt[
    grid_dt,
    on = c("year", "polity_code"),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  .distribute_livestock_values(.slp_ls_dt_to_tibble(joined), numeric_cols)
}

.distribute_livestock_values <- function(grid, numeric_cols) {
  id_cols <- .compartment_id_cols(grid)
  out_names <- c(id_cols, "lon", "lat", numeric_cols)
  n_out <- nrow(grid)
  sh <- grid[["share"]]
  out_cols <- vector("list", length(out_names))
  names(out_cols) <- out_names
  for (col in c(id_cols, "lon", "lat")) {
    out_cols[[col]] <- grid[[col]]
  }
  for (col in numeric_cols) {
    out_cols[[col]] <- grid[[col]] * sh
  }
  tibble::new_tibble(out_cols, nrow = n_out)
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
  allow_unmatched = FALSE,
  grids_by_year = NULL,
  ls_idx = NULL
) {
  if (nrow(livestock_data) == 0L) {
    return(list(
      livestock_data = livestock_data,
      country_grid = country_grid,
      changed = FALSE
    ))
  }
  all_years <- sort(unique(as.integer(livestock_data$year)))
  if (is.null(ls_idx)) {
    ls_idx <- .slp_ls_year_index(livestock_data)
  }

  # Fast check: if every year's active polities are already present in the grid
  # (or grid is empty for that year), return inputs untouched with zero copies.
  needs_work <- FALSE
  avail_pols_by_yr <- vector("list", length(all_years))
  for (i in seq_along(all_years)) {
    yr <- all_years[[i]]
    yr_key <- as.character(yr)
    avail <- if (!is.null(grids_by_year)) {
      grids_by_year[[yr_key]]
    } else {
      .filter_country_grid_year(country_grid, yr)
    }
    ap <- if (is.null(avail) || nrow(avail) == 0L) {
      character()
    } else {
      unique(as.character(avail$polity_code))
    }
    avail_pols_by_yr[[i]] <- ap
    if (length(ap) == 0L) {
      next
    }
    rows_i <- ls_idx[[yr_key]]
    if (any(!(livestock_data$polity_code[rows_i] %in% ap))) {
      needs_work <- TRUE
    }
  }
  if (!needs_work) {
    return(list(
      livestock_data = livestock_data,
      country_grid = country_grid,
      changed = FALSE
    ))
  }

  pol_tbl <- NULL
  remapped <- FALSE
  grid_changed <- FALSE
  dropped_parts <- list()
  out_ls <- vector("list", length(all_years))

  for (i in seq_along(all_years)) {
    yr <- all_years[[i]]
    yr_key <- as.character(yr)
    sub <- livestock_data[ls_idx[[yr_key]], , drop = FALSE]
    avail_pols <- if (grid_changed) {
      unique(as.character(
        .filter_country_grid_year(country_grid, yr)$polity_code
      ))
    } else {
      avail_pols_by_yr[[i]]
    }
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
      grid_changed <- TRUE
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
  list(
    livestock_data = ls_out,
    country_grid = country_grid,
    changed = grid_changed || remapped || length(dropped_parts) > 0L
  )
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
  grid <- .slp_ls_as_tibble(grid)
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
  if (anyDuplicated(.slp_ls_cols(grid, grp)) == 0L) {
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
  if (vctrs::vec_duplicate_any(.slp_ls_cols(national, keys))) {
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
  allow_level = FALSE,
  grids_by_year = NULL,
  ls_idx = NULL
) {
  years <- sort(unique(as.integer(national$year)))
  cell_keys <- if (allow_level && rlang::has_name(grid, "level_polity_code")) {
    c("polity_code", "level_polity_code", "lon", "lat")
  } else {
    c("polity_code", "lon", "lat")
  }
  if (is.null(ls_idx)) {
    ls_idx <- .slp_ls_year_index(national)
  }
  checked_ptr <- list()
  missing_codes <- character()
  for (yr in years) {
    yr_key <- as.character(yr)
    wanted_pols <- unique(national$polity_code[ls_idx[[yr_key]]])
    available <- if (!is.null(grids_by_year)) {
      grids_by_year[[yr_key]]
    } else {
      .filter_country_grid_year(grid, yr)
    }
    # Skip redundant duplicate scan when identical grid slice was already checked
    already_ok <- any(vapply(
      checked_ptr,
      function(g) identical(g, available),
      logical(1L)
    ))
    if (!already_ok) {
      if (
        !is.null(available) &&
          nrow(available) > 1L &&
          vctrs::vec_duplicate_any(.slp_ls_cols(available, cell_keys))
      ) {
        cli::cli_abort(
          "The grid repeats a polity cell in year {yr}.",
          class = "whep_polity_key"
        )
      }
      checked_ptr[[length(checked_ptr) + 1L]] <- available
    }
    avail_pols <- if (is.null(available) || nrow(available) == 0L) {
      character()
    } else {
      unique(available$polity_code)
    }
    miss_yr <- wanted_pols[!(wanted_pols %in% avail_pols)]
    if (length(miss_yr) > 0L) {
      missing_codes <- c(missing_codes, miss_yr)
    }
  }
  if (length(missing_codes) > 0L) {
    codes <- unique(missing_codes)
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
  whep_carry_access(read$shares, read)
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
  raw_shares <- admin_shares
  rows <- .slp_ls_as_tibble(admin_shares)
  if (nrow(rows) == 0L) {
    return(whep_carry_access(.livestock_shares_proto(), raw_shares))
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
      return(whep_carry_access(.livestock_shares_proto(), raw_shares))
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
      return(whep_carry_access(.livestock_shares_proto(), raw_shares))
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
    return(whep_carry_access(.livestock_shares_proto(), raw_shares, rows))
  }
  rows_pre <- rows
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
  whep_carry_access(rows, raw_shares, rows_pre)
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
  has_dups <- vctrs::vec_duplicate_any(.slp_ls_cols(rows, key_cols))
  if (!has_dups || !rlang::has_name(rows, "source")) {
    return(rows)
  }
  non_na <- dplyr::filter(rows, !is.na(.data$level_polity_code))
  if (nrow(non_na) == 0L) {
    return(rows)
  }
  same_source_dup <- vctrs::vec_duplicate_any(
    .slp_ls_cols(non_na, c(key_cols, "source"))
  )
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
  key_df <- .slp_ls_cols(rows, keys)
  n_dup <- if (nrow(rows) <= 1L || !vctrs::vec_duplicate_any(key_df)) {
    0L
  } else {
    nrow(rows) - vctrs::vec_unique_count(key_df)
  }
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
  proxy_method,
  manure_prep = NULL,
  grass_prep = NULL,
  glw_by_grp = NULL,
  cg_dt = NULL,
  lu_cache = NULL
) {
  if (proxy_method == "glw3") {
    lu_cg_dt <- NULL
    if (!is.null(lu_cache)) {
      lu_key <- if (proxy_type %in% c("pasture", "rangeland")) {
        "pasture"
      } else if (proxy_type %in% c("mixed", "pasture_cropland")) {
        "mixed"
      } else {
        proxy_type
      }
      if (!exists(lu_key, envir = lu_cache, inherits = FALSE)) {
        lu_dt <- .slp_ls_build_lu(
          proxy_type,
          pasture_yr,
          cropland_yr,
          for_glw = TRUE
        )
        assign(
          lu_key,
          .slp_ls_glw_lu_cg(lu_dt, cg_dt),
          envir = lu_cache
        )
      }
      lu_cg_dt <- get(lu_key, envir = lu_cache, inherits = FALSE)
    }
    .build_glw_proxy_grid(
      grp,
      glw_density,
      pasture_yr,
      cropland_yr,
      country_grid,
      proxy_type,
      glw_grp = if (!is.null(glw_by_grp)) glw_by_grp[[grp]] else NULL,
      lu_cg_dt = lu_cg_dt,
      cg_dt = cg_dt
    )
  } else {
    .build_proxy_grid(
      proxy_type,
      pasture_yr,
      cropland_yr,
      country_grid,
      manure_pattern,
      grass_productivity,
      manure_prep = manure_prep,
      grass_prep = grass_prep,
      cg_dt = cg_dt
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
  province_weight,
  manure_prep = NULL,
  grass_prep = NULL,
  glw_by_grp = NULL,
  glw_label = NULL
) {
  groups <- unique(livestock_yr$species_group)
  yr_int <- as.integer(yr)
  shares_yr <- if (!is.null(admin_shares) && nrow(admin_shares) > 0L) {
    if (all(as.integer(admin_shares$year) == yr_int)) {
      admin_shares
    } else {
      admin_shares[as.integer(admin_shares$year) == yr_int, , drop = FALSE]
    }
  } else {
    admin_shares
  }

  id_cols <- .compartment_id_cols(country_grid)
  keep_cg <- unique(c(id_cols, "lon", "lat", "cell_area_frac"))
  cg_dt <- data.table::as.data.table(.slp_ls_cols(country_grid, keep_cg))
  grp_idx_map <- split(seq_len(nrow(livestock_yr)), livestock_yr$species_group)
  sh_idx_map <- if (!is.null(shares_yr) && nrow(shares_yr) > 0L) {
    split(seq_len(nrow(shares_yr)), shares_yr$species_group)
  } else {
    list()
  }

  # Precompute per-year depth-1 unit cell table, base cells, and containment
  # rollup edges once across all species groups.
  year_ctx <- .slp_ls_d1_year_ctx(country_grid, yr_int)
  proxy_cache <- new.env(parent = emptyenv())
  d1_wt_cache <- new.env(parent = emptyenv())
  lu_cache <- new.env(parent = emptyenv())

  parts <- purrr::map(groups, \(grp) {
    grp_data <- livestock_yr[grp_idx_map[[grp]], , drop = FALSE]
    proxy_type <- proxy_types[[grp]]
    depth_type <- .livestock_depth_proxy_type(proxy_type, province_weight)

    proxy_l0 <- .slp_ls_cached_proxy(
      grp = grp,
      ptype = proxy_type,
      pasture_yr = pasture_yr,
      cropland_yr = cropland_yr,
      country_grid = country_grid,
      manure_pattern = manure_pattern,
      glw_density = glw_density,
      grass_productivity = grass_productivity,
      proxy_method = proxy_method,
      manure_prep = manure_prep,
      grass_prep = grass_prep,
      glw_by_grp = glw_by_grp,
      cg_dt = cg_dt,
      proxy_cache = proxy_cache,
      lu_cache = lu_cache
    )
    proxy_l1 <- if (identical(depth_type, proxy_type)) {
      proxy_l0
    } else {
      .slp_ls_cached_proxy(
        grp = grp,
        ptype = depth_type,
        pasture_yr = pasture_yr,
        cropland_yr = cropland_yr,
        country_grid = country_grid,
        manure_pattern = manure_pattern,
        glw_density = glw_density,
        grass_productivity = grass_productivity,
        proxy_method = proxy_method,
        manure_prep = manure_prep,
        grass_prep = grass_prep,
        glw_by_grp = glw_by_grp,
        cg_dt = cg_dt,
        proxy_cache = proxy_cache,
        lu_cache = lu_cache
      )
    }

    d1_wt <- if (proxy_method != "glw3") {
      if (!exists(depth_type, envir = d1_wt_cache, inherits = FALSE)) {
        assign(
          depth_type,
          .slp_ls_d1_proxy_ctx(year_ctx, proxy_l1, yr_int),
          envir = d1_wt_cache
        )
      }
      get(depth_type, envir = d1_wt_cache, inherits = FALSE)
    } else {
      .slp_ls_d1_proxy_ctx(year_ctx, proxy_l1, yr_int)
    }

    sh_rows <- sh_idx_map[[grp]]
    shares_grp <- if (is.null(sh_rows)) {
      shares_yr[0L, , drop = FALSE]
    } else {
      shares_yr[sh_rows, , drop = FALSE]
    }

    .allocate_livestock_depth(
      yr = yr,
      grp = grp,
      grp_data = grp_data,
      country_grid = country_grid,
      proxy_l0 = proxy_l0,
      proxy_l1 = proxy_l1,
      shares_grp = shares_grp,
      numeric_cols = numeric_cols,
      native = native,
      proxy_method = proxy_method,
      proxy_type = proxy_type,
      depth_type = depth_type,
      grass_productivity = grass_productivity,
      glw_density = glw_density,
      province_weight = province_weight,
      year_ctx = year_ctx,
      d1_wt = d1_wt,
      glw_label = glw_label
    )
  })
  .slp_ls_bind_rows(parts)
}

# Roll up depth-2 admin-share units (e.g. FRA-67/68 beneath FRA-ALS-1919-2025,
# CHL sub-regions beneath CHL-OTR-1976-2025) onto their active depth-1 parent
# in `country_grid` via `whep::polity_containment` before matching.
.rollup_livestock_units <- function(
  shares_grp,
  grid_units,
  yr,
  grid_keys = NULL,
  pc_edges = NULL
) {
  if (nrow(shares_grp) == 0L || nrow(grid_units) == 0L) {
    return(shares_grp)
  }
  if (is.null(grid_keys)) {
    grid_keys <- paste(
      grid_units$polity_code,
      grid_units$level_polity_code,
      sep = "\r"
    )
  }
  sh_keys <- paste(
    shares_grp$polity_code,
    shares_grp$level_polity_code,
    sep = "\r"
  )
  missing_idx <- which(is.na(data.table::chmatch(sh_keys, grid_keys)))
  if (length(missing_idx) == 0L) {
    return(shares_grp)
  }
  edges <- if (!is.null(pc_edges)) {
    pc_edges
  } else {
    .slp_ls_active_pc_edges(yr)
  }
  if (nrow(edges) == 0L) {
    return(shares_grp)
  }
  mapped <- edges$container_code[data.table::chmatch(
    shares_grp$level_polity_code[missing_idx],
    edges$member_code
  )]
  cand_keys <- paste(shares_grp$polity_code[missing_idx], mapped, sep = "\r")
  hit <- !is.na(mapped) & !is.na(data.table::chmatch(cand_keys, grid_keys))
  if (!any(hit)) {
    return(shares_grp)
  }
  shares_grp$level_polity_code[missing_idx[hit]] <- mapped[hit]
  new_keys <- paste(
    shares_grp$year,
    shares_grp$polity_code,
    shares_grp$level_polity_code,
    shares_grp$species_group,
    sep = "\r"
  )
  u_keys <- unique(new_keys)
  if (length(u_keys) == length(new_keys)) {
    return(shares_grp)
  }
  g_id <- data.table::chmatch(new_keys, u_keys)
  first_pos <- data.table::chmatch(u_keys, new_keys)
  n_g <- length(u_keys)
  val <- shares_grp$value
  sh <- shares_grp$share_reported
  v_ok <- !is.na(val)
  s_ok <- !is.na(sh)
  v_z <- data.table::fifelse(v_ok, val, 0)
  s_z <- data.table::fifelse(s_ok, sh, 0)
  v_sum <- .slp_ls_sum_by_int(v_z, g_id, n_g)
  v_cnt <- tabulate(g_id[v_ok], nbins = n_g)
  s_sum <- .slp_ls_sum_by_int(s_z, g_id, n_g)
  s_cnt <- tabulate(g_id[s_ok], nbins = n_g)
  tibble::new_tibble(
    list(
      year = shares_grp$year[first_pos],
      polity_code = shares_grp$polity_code[first_pos],
      level_polity_code = shares_grp$level_polity_code[first_pos],
      species_group = shares_grp$species_group[first_pos],
      value = data.table::fifelse(v_cnt > 0L, v_sum, NA_real_),
      share_reported = data.table::fifelse(s_cnt > 0L, s_sum, NA_real_)
    ),
    nrow = n_g
  )
}

.warn_unmatched_ls_shares <- function(
  shares_grp,
  grid_units,
  yr,
  grp,
  grid_keys = NULL
) {
  if (nrow(shares_grp) == 0L) {
    return(invisible(NULL))
  }
  if (is.null(grid_keys)) {
    grid_keys <- paste(
      grid_units$polity_code,
      grid_units$level_polity_code,
      sep = "\r"
    )
  }
  sh_keys <- paste(
    shares_grp$polity_code,
    shares_grp$level_polity_code,
    sep = "\r"
  )
  miss <- is.na(data.table::chmatch(sh_keys, grid_keys))
  if (!any(miss)) {
    return(invisible(NULL))
  }
  n_orphan <- sum(miss)
  units <- sort(unique(shares_grp$level_polity_code[miss]))
  cli::cli_warn(
    c(
      "{n_orphan} {.arg admin_shares} row{?s} for {.val {grp}} in {yr}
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
  province_weight,
  year_ctx = NULL,
  d1_wt = NULL,
  glw_label = NULL
) {
  if (nrow(grp_data) == 0L) {
    return(tibble::tibble())
  }
  needed <- unique(grp_data$polity_code)
  yr_int <- as.integer(yr)

  if (is.null(year_ctx)) {
    year_ctx <- .slp_ls_d1_year_ctx(country_grid, yr_int)
  }
  uc_all <- year_ctx$unit_cells
  uc_keep <- uc_all$polity_code %in% needed
  unit_cells <- uc_all[uc_keep, , drop = FALSE]
  grid_keys <- year_ctx$unit_keys[uc_keep]

  shares_need <- if (nrow(shares_grp) > 0L) {
    shares_grp[shares_grp$polity_code %in% needed, , drop = FALSE]
  } else {
    shares_grp
  }

  raw_share_totals <- if (nrow(shares_need) > 0L) {
    u_pol_sh <- unique(shares_need$polity_code)
    p_id <- match(shares_need$polity_code, u_pol_sh)
    is_sh_only <- is.na(shares_need$value) & !is.na(shares_need$share_reported)
    sh_vals <- data.table::fifelse(is_sh_only, shares_need$share_reported, 0)
    raw_sums <- .slp_ls_sum_by_int(sh_vals, p_id, length(u_pol_sh))
    tibble::new_tibble(
      list(
        year = rep(yr_int, length(u_pol_sh)),
        polity_code = u_pol_sh,
        species_group = rep(grp, length(u_pol_sh)),
        raw_share_sum = raw_sums
      ),
      nrow = length(u_pol_sh)
    )
  } else {
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      species_group = character(),
      raw_share_sum = numeric()
    )
  }

  shares_rolled <- .rollup_livestock_units(
    shares_need,
    unit_cells,
    yr_int,
    grid_keys = grid_keys,
    pc_edges = year_ctx$pc_edges
  )
  .warn_unmatched_ls_shares(
    shares_rolled,
    unit_cells,
    yr_int,
    grp,
    grid_keys = grid_keys
  )

  unit_plan <- .build_livestock_unit_shares(
    yr = yr_int,
    grp = grp,
    grp_data = grp_data,
    grid_need = NULL,
    proxy_l1 = proxy_l1,
    shares_rolled = shares_rolled,
    raw_share_totals = raw_share_totals,
    unit_cells = unit_cells,
    unit_keys = grid_keys,
    unit_wt = if (!is.null(d1_wt)) d1_wt$unit_wt else NULL,
    unit_wt_keys = if (!is.null(d1_wt)) d1_wt$unit_wt_keys else NULL
  )

  d1_pols <- unique(unit_plan$polity_code[unit_plan$allocation_level == 1L])
  is_d1 <- grp_data$polity_code %in% d1_pols
  l0_data <- grp_data[!is_d1, , drop = FALSE]
  d1_data <- grp_data[is_d1, , drop = FALSE]

  parts <- list()
  if (nrow(d1_data) > 0L) {
    d1_units <- unit_plan[unit_plan$allocation_level == 1L, , drop = FALSE]
    d1_alloc <- .distribute_depth_group(
      yr = yr_int,
      grp = grp,
      grp_data = d1_data,
      unit_shares = d1_units,
      grid_need = if (is.null(d1_wt)) {
        country_grid[country_grid$polity_code %in% d1_pols, , drop = FALSE]
      } else {
        NULL
      },
      proxy_l1 = if (is.null(d1_wt)) {
        proxy_l1[proxy_l1$polity_code %in% d1_pols, , drop = FALSE]
      } else {
        NULL
      },
      numeric_cols = numeric_cols,
      base_cells_wt = if (!is.null(d1_wt)) d1_wt$base_cells_wt else NULL,
      base_unit_id = if (!is.null(d1_wt)) d1_wt$base_unit_id else NULL,
      base_u_keys = if (!is.null(d1_wt)) d1_wt$base_u_keys else NULL,
      d1_pols = d1_pols
    )
    n_d1 <- nrow(d1_alloc)
    d1_pm <- if (proxy_method == "glw3" && !is.null(glw_label)) {
      glw_label
    } else {
      .livestock_proxy_method(
        proxy_method,
        depth_type,
        grass_productivity,
        glw_density
      )
    }
    d1_cols <- c(
      list(year = rep(yr, n_d1), species_group = rep(grp, n_d1)),
      as.list(d1_alloc),
      list(
        method_livestock_proxy = rep(d1_pm, n_d1),
        allocation_level = rep(1L, n_d1),
        method_livestock_spatial = rep(
          .livestock_spatial_method(province_weight),
          n_d1
        )
      )
    )
    parts[[length(parts) + 1L]] <- tibble::new_tibble(d1_cols, nrow = n_d1)
  }

  if (nrow(l0_data) > 0L) {
    if (nrow(proxy_l0) == 0L) {
      .warn_empty_proxy_grid(grp, yr, proxy_method)
    } else {
      l0_alloc <- .allocate_livestock_to_grid(
        l0_data,
        proxy_l0,
        numeric_cols,
        native = native
      )
      n_l0 <- nrow(l0_alloc)
      l0_pm <- if (proxy_method == "glw3" && !is.null(glw_label)) {
        glw_label
      } else {
        .livestock_proxy_method(
          proxy_method,
          proxy_type,
          grass_productivity,
          glw_density
        )
      }
      l0_cols <- c(
        list(year = rep(yr, n_l0), species_group = rep(grp, n_l0)),
        as.list(l0_alloc),
        list(
          method_livestock_proxy = rep(l0_pm, n_l0),
          allocation_level = rep(0L, n_l0),
          method_livestock_spatial = rep("national_proxy", n_l0)
        )
      )
      parts[[length(parts) + 1L]] <- tibble::new_tibble(l0_cols, nrow = n_l0)
    }
  }

  .slp_ls_bind_rows(parts)
}

.build_livestock_unit_shares <- function(
  yr,
  grp,
  grp_data,
  grid_need,
  proxy_l1,
  shares_rolled,
  raw_share_totals,
  unit_cells = NULL,
  unit_keys = NULL,
  unit_wt = NULL,
  unit_wt_keys = NULL
) {
  if (is.null(unit_cells)) {
    non_na <- !is.na(grid_need$level_polity_code)
    if (!any(non_na)) {
      unit_cells <- tibble::tibble(
        year = integer(),
        polity_code = character(),
        level_polity_code = character(),
        area_frac_sum = numeric()
      )
    } else {
      uc_dt <- data.table::data.table(
        year = rep(as.integer(yr), sum(non_na)),
        polity_code = grid_need$polity_code[non_na],
        level_polity_code = grid_need$level_polity_code[non_na],
        area_frac_sum = grid_need$cell_area_frac[non_na]
      )
      uc_dt <- uc_dt[,
        lapply(.SD, sum),
        by = c("year", "polity_code", "level_polity_code"),
        .SDcols = "area_frac_sum"
      ]
      unit_cells <- .slp_ls_dt_to_tibble(uc_dt)
    }
  }
  if (nrow(unit_cells) == 0L || nrow(shares_rolled) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      unit_share = numeric(),
      allocation_level = integer()
    ))
  }

  # Match national heads (inner join on polity_code within this year)
  cd_pol <- grp_data$polity_code
  cd_idx <- match(unit_cells$polity_code, cd_pol)
  keep <- which(!is.na(cd_idx))
  if (length(keep) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      unit_share = numeric(),
      allocation_level = integer()
    ))
  }

  pol <- unit_cells$polity_code[keep]
  lpc <- unit_cells$level_polity_code[keep]
  af_sum <- unit_cells$area_frac_sum[keep]
  nat_heads <- if (rlang::has_name(grp_data, "heads")) {
    as.numeric(grp_data$heads)[cd_idx[keep]]
  } else {
    rep(NA_real_, length(keep))
  }
  row_keys <- if (!is.null(unit_keys)) {
    unit_keys[keep]
  } else {
    paste(pol, lpc, sep = "\r")
  }

  # Lookup proxy_weight per unit
  proxy_weight <- rep(0, length(keep))
  if (!is.null(unit_wt)) {
    if (nrow(unit_wt) > 0L) {
      wt_k <- unit_wt_keys %||%
        paste(unit_wt$polity_code, unit_wt$level_polity_code, sep = "\r")
      wt_idx <- data.table::chmatch(row_keys, wt_k)
      hit_wt <- !is.na(wt_idx)
      proxy_weight[hit_wt] <- unit_wt$proxy_weight[wt_idx[hit_wt]]
    }
  } else if (
    nrow(proxy_l1) > 0L && rlang::has_name(proxy_l1, "level_polity_code")
  ) {
    p_ok <- !is.na(proxy_l1$level_polity_code)
    if (any(p_ok)) {
      pw_dt <- data.table::data.table(
        year = rep(as.integer(yr), sum(p_ok)),
        polity_code = proxy_l1$polity_code[p_ok],
        level_polity_code = proxy_l1$level_polity_code[p_ok],
        proxy_weight = proxy_l1$weight[p_ok]
      )
      pw_dt <- pw_dt[,
        lapply(.SD, sum),
        by = c("year", "polity_code", "level_polity_code"),
        .SDcols = "proxy_weight"
      ]
      wt_k <- paste(pw_dt$polity_code, pw_dt$level_polity_code, sep = "\r")
      wt_idx <- data.table::chmatch(row_keys, wt_k)
      hit_wt <- !is.na(wt_idx)
      proxy_weight[hit_wt] <- pw_dt$proxy_weight[wt_idx[hit_wt]]
    }
  }

  # Lookup shares_rolled (na_matches = "never": row_keys has no NA lpc)
  sh_keys <- paste(
    shares_rolled$polity_code,
    shares_rolled$level_polity_code,
    sep = "\r"
  )
  sh_idx <- data.table::chmatch(row_keys, sh_keys)
  val <- rep(NA_real_, length(keep))
  sh_rep <- rep(NA_real_, length(keep))
  hit_sh <- !is.na(sh_idx)
  val[hit_sh] <- shares_rolled$value[sh_idx[hit_sh]]
  sh_rep[hit_sh] <- shares_rolled$share_reported[sh_idx[hit_sh]]

  # Lookup raw_share_sum per polity_code
  rst_idx <- match(pol, raw_share_totals$polity_code)
  raw_share_sum <- raw_share_totals$raw_share_sum[rst_idx]

  reports_val <- !is.na(val)
  reports_sh <- !is.na(sh_rep)
  reports <- reports_val | reports_sh

  # Group-level aggregates per polity_code (80-bit sum via split, zero DT overhead)
  u_pol <- unique(pol)
  g_id <- match(pol, u_pol)
  m_g <- length(u_pol)
  n_units_v <- tabulate(g_id, nbins = m_g)
  n_rep_v <- tabulate(g_id[reports], nbins = m_g)
  n_val_v <- tabulate(g_id[reports_val], nbins = m_g)
  adm_sum_v <- .slp_ls_sum_by_int(
    data.table::fifelse(reports_val, val, 0),
    g_id,
    m_g
  )
  msh_sum_v <- .slp_ls_sum_by_int(
    data.table::fifelse(reports & !reports_val, sh_rep, 0),
    g_id,
    m_g
  )

  has_rep <- n_rep_v[g_id] > 0L
  if (!any(has_rep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      unit_share = numeric(),
      allocation_level = integer()
    ))
  }

  # Restrict to reporting polities
  if (!all(has_rep)) {
    pol <- pol[has_rep]
    lpc <- lpc[has_rep]
    af_sum <- af_sum[has_rep]
    nat_heads <- nat_heads[has_rep]
    proxy_weight <- proxy_weight[has_rep]
    val <- val[has_rep]
    sh_rep <- sh_rep[has_rep]
    raw_share_sum <- raw_share_sum[has_rep]
    reports_val <- reports_val[has_rep]
    reports_sh <- reports_sh[has_rep]
    reports <- reports[has_rep]
    g_id <- g_id[has_rep]
  }

  n_units <- n_units_v[g_id]
  n_valued <- n_val_v[g_id]
  admin_sum <- adm_sum_v[g_id]
  matched_sh_sum <- msh_sum_v[g_id]

  candidate <- ifelse(n_valued > 0L, !reports_val, !reports)
  cand_sh_ok <- candidate & reports_sh
  cand_wt_v <- .slp_ls_sum_by_int(
    data.table::fifelse(candidate, proxy_weight, 0),
    g_id,
    m_g
  )
  cand_af_v <- .slp_ls_sum_by_int(
    data.table::fifelse(candidate, af_sum, 0),
    g_id,
    m_g
  )
  cand_decl_v <- .slp_ls_sum_by_int(
    data.table::fifelse(cand_sh_ok, sh_rep, 0),
    g_id,
    m_g
  )
  n_cand_v <- tabulate(g_id[candidate], nbins = m_g)
  n_cand_decl_v <- tabulate(g_id[cand_sh_ok], nbins = m_g)

  cand_wt <- cand_wt_v[g_id]
  cand_af <- cand_af_v[g_id]
  cand_decl <- cand_decl_v[g_id]
  n_cand <- n_cand_v[g_id]
  n_cand_decl <- n_cand_decl_v[g_id]

  n_r <- length(pol)
  cand_share <- numeric(n_r)
  c_use_decl <- candidate & n_cand > 0L & n_cand_decl == n_cand & cand_decl > 0
  c_use_wt <- candidate & !c_use_decl & cand_wt > 0
  c_use_af <- candidate & !c_use_decl & !c_use_wt & cand_af > 0
  cand_share[c_use_decl] <- sh_rep[c_use_decl] / cand_decl[c_use_decl]
  cand_share[c_use_wt] <- proxy_weight[c_use_wt] / cand_wt[c_use_wt]
  cand_share[c_use_af] <- af_sum[c_use_af] / cand_af[c_use_af]

  is_sh_only <- n_valued == 0L
  is_val_full <- !is_sh_only & n_valued == n_units
  is_val_part <- !is_sh_only & !is_val_full

  val_denom <- rep(NA_real_, n_r)
  val_denom[is_val_full] <- admin_sum[is_val_full]
  if (any(is_val_part)) {
    nh_p <- nat_heads[is_val_part]
    as_p <- admin_sum[is_val_part]
    val_denom[is_val_part] <- pmax(
      as_p,
      data.table::fifelse(!is.na(nh_p) & nh_p > 0, nh_p, as_p)
    )
  }

  raw_resid <- numeric(n_r)
  vp_ok <- is_val_part & !is.na(val_denom) & val_denom > 0
  if (any(vp_ok)) {
    raw_resid[vp_ok] <- pmax(0, 1 - admin_sum[vp_ok] / val_denom[vp_ok])
  }
  so_cand <- is_sh_only & n_cand > 0L
  if (any(so_cand)) {
    rss <- raw_share_sum[so_cand]
    rss[is.na(rss)] <- 1
    diff_s <- 1 - rss
    raw_resid[so_cand] <- data.table::fifelse(
      diff_s > 1e-6,
      pmax(0, diff_s),
      0
    )
  }

  zero_admin <- data.table::fifelse(
    is_sh_only,
    matched_sh_sum <= 0,
    data.table::fifelse(
      is_val_full,
      admin_sum <= 0,
      is.na(val_denom) | val_denom <= 0
    )
  )

  unit_share <- numeric(n_r)
  act <- !zero_admin
  i_vf <- act & is_val_full
  i_vpr <- act & is_val_part & reports_val
  i_vpc <- act & is_val_part & !reports_val
  i_sor <- act & is_sh_only & reports
  i_soc <- act & is_sh_only & !reports
  if (any(i_vf)) {
    unit_share[i_vf] <- val[i_vf] / admin_sum[i_vf]
  }
  if (any(i_vpr)) {
    unit_share[i_vpr] <- val[i_vpr] / val_denom[i_vpr]
  }
  if (any(i_vpc)) {
    unit_share[i_vpc] <- raw_resid[i_vpc] * cand_share[i_vpc]
  }
  if (any(i_sor)) {
    unit_share[i_sor] <- (1 - raw_resid[i_sor]) *
      (sh_rep[i_sor] / matched_sh_sum[i_sor])
  }
  if (any(i_soc)) {
    unit_share[i_soc] <- raw_resid[i_soc] * cand_share[i_soc]
  }

  alloc_lvl <- data.table::fifelse(zero_admin, 0L, 1L)
  nh_coal <- data.table::fifelse(is.na(nat_heads), 1, nat_heads)
  zero_pos <- unique(pol[zero_admin & nh_coal > 0])
  if (length(zero_pos) > 0L) {
    .warn_zero_admin_sum(zero_pos, yr, grp)
  }

  tibble::new_tibble(
    list(
      year = rep(as.integer(yr), n_r),
      polity_code = pol,
      level_polity_code = lpc,
      unit_share = unit_share,
      allocation_level = alloc_lvl
    ),
    nrow = n_r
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
  numeric_cols,
  base_cells_wt = NULL,
  base_unit_id = NULL,
  base_u_keys = NULL,
  d1_pols = NULL
) {
  if (is.null(base_cells_wt)) {
    yctx <- .slp_ls_d1_year_ctx(grid_need, as.integer(yr))
    d1_ctx <- .slp_ls_d1_proxy_ctx(yctx, proxy_l1, as.integer(yr))
    base_cells_wt <- d1_ctx$base_cells_wt
    base_unit_id <- d1_ctx$base_unit_id
    base_u_keys <- d1_ctx$base_u_keys
  }

  cells <- base_cells_wt
  u_keys <- paste(
    unit_shares$polity_code,
    unit_shares$level_polity_code,
    sep = "\r"
  )
  if (!is.null(base_unit_id) && !is.null(base_u_keys)) {
    sh_by_unit <- rep(NA_real_, length(base_u_keys))
    pos_u <- data.table::chmatch(u_keys, base_u_keys)
    valid_u <- !is.na(pos_u)
    sh_by_unit[pos_u[valid_u]] <- unit_shares$unit_share[valid_u]
    u_sh_all <- sh_by_unit[base_unit_id]
    in_u <- which(!is.na(u_sh_all))
    u_sh <- u_sh_all[in_u]
  } else {
    c_keys <- paste(cells$polity_code, cells$level_polity_code, sep = "\r")
    u_idx <- data.table::chmatch(c_keys, u_keys)
    in_u <- which(!is.na(u_idx))
    u_sh <- unit_shares$unit_share[u_idx[in_u]]
  }

  if (length(in_u) == 0L) {
    id_cols <- .compartment_id_cols(cells)
    out_cols <- c(
      as.list(cells[0L, c(id_cols, "lon", "lat"), drop = FALSE]),
      stats::setNames(
        lapply(numeric_cols, \(col) grp_data[[col]][0L] * numeric(0L)),
        numeric_cols
      )
    )
    return(tibble::new_tibble(out_cols, nrow = 0L))
  }

  wt <- cells$weight[in_u]
  wt_sum <- cells$unit_wt_sum[in_u]
  af <- cells$cell_area_frac[in_u]
  af_sum <- cells$unit_af_sum[in_u]

  zero_wt_mask <- u_sh > 0 & wt_sum <= 0
  if (any(zero_wt_mask)) {
    zero_wt_units <- unique(cells$level_polity_code[in_u[zero_wt_mask]])
    .warn_zero_weight_units(zero_wt_units, yr, grp)
  }

  keep_rel <- which(wt > 0 | zero_wt_mask)
  id_cols <- .compartment_id_cols(cells)
  if (length(keep_rel) == 0L) {
    out_cols <- c(
      as.list(cells[0L, c(id_cols, "lon", "lat"), drop = FALSE]),
      stats::setNames(
        lapply(numeric_cols, \(col) grp_data[[col]][0L] * numeric(0L)),
        numeric_cols
      )
    )
    return(tibble::new_tibble(out_cols, nrow = 0L))
  }

  rows <- in_u[keep_rel]
  wt_k <- wt[keep_rel]
  wt_sum_k <- wt_sum[keep_rel]
  af_k <- af[keep_rel]
  af_sum_k <- af_sum[keep_rel]
  u_sh_k <- u_sh[keep_rel]

  within_share <- numeric(length(rows))
  has_wt <- wt_sum_k > 0
  use_af <- !has_wt & u_sh_k > 0 & af_sum_k > 0
  within_share[has_wt] <- wt_k[has_wt] / wt_sum_k[has_wt]
  within_share[use_af] <- af_k[use_af] / af_sum_k[use_af]
  share <- u_sh_k * within_share

  pol_k <- cells$polity_code[rows]
  cd_idx <- match(pol_k, grp_data$polity_code)
  valid <- which(!is.na(cd_idx))
  if (length(valid) < length(rows)) {
    rows <- rows[valid]
    cd_idx <- cd_idx[valid]
    share <- share[valid]
  }

  out_names <- c(id_cols, "lon", "lat", numeric_cols)
  out_cols <- vector("list", length(out_names))
  names(out_cols) <- out_names
  for (col in c(id_cols, "lon", "lat")) {
    out_cols[[col]] <- cells[[col]][rows]
  }
  for (col in numeric_cols) {
    out_cols[[col]] <- grp_data[[col]][cd_idx] * share
  }
  tibble::new_tibble(out_cols, nrow = length(rows))
}

# --- Performance helpers (.slp_ls_*) ----------------------------------------

.slp_ls_year_index <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(list())
  }
  yr <- as.integer(df$year)
  u <- sort(unique(yr))
  g <- match(yr, u)
  f <- structure(g, levels = as.character(u), class = "factor")
  split.default(seq_len(nrow(df)), f)
}

.slp_ls_slice_year <- function(df, idx_map, yr_key) {
  rows <- idx_map[[yr_key]]
  if (is.null(rows)) {
    return(df[0L, , drop = FALSE])
  }
  df[rows, , drop = FALSE]
}

.slp_ls_sum_by_int <- function(x, grp, n_grp) {
  if (length(x) == 0L || n_grp == 0L) {
    return(numeric(n_grp))
  }
  f <- structure(grp, levels = as.character(seq_len(n_grp)), class = "factor")
  sp <- split.default(x, f)
  vapply(sp, sum, numeric(1L), USE.NAMES = FALSE)
}

.slp_ls_glw_lu_cg <- function(lu_dt, cg_dt) {
  if (nrow(lu_dt) == 0L || nrow(cg_dt) == 0L) {
    out <- cg_dt[0L]
    return(out)
  }
  lu_pos <- !is.na(lu_dt[["weight"]]) & lu_dt[["weight"]] > 0
  if (!all(lu_pos)) {
    lu_dt <- lu_dt[lu_pos]
  }
  if (nrow(lu_dt) == 0L) {
    return(cg_dt[0L])
  }
  xy_dt <- lu_dt[, c("lon", "lat"), with = FALSE]
  res <- cg_dt[
    xy_dt,
    on = c("lon", "lat"),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  data.table::setkeyv(res, c("lon", "lat"))
  res
}

.slp_ls_grids_by_year <- function(country_grid, years, native = TRUE) {
  time_cols <- c(
    "year",
    "start_year",
    "end_year",
    "valid_from",
    "valid_to",
    "from_year",
    "to_year"
  )
  yr_ints <- as.integer(years)
  yr_keys <- as.character(yr_ints)
  if (!any(time_cols %in% names(country_grid))) {
    g <- if (native) country_grid else .spatial_encode_legacy(country_grid)
    return(stats::setNames(rep(list(g), length(yr_keys)), yr_keys))
  }
  # Interval-only grids share identical slices across years in the same epoch
  # bucket, avoiding redundant per-year scans of the full grid.
  has_year <- rlang::has_name(country_grid, "year")
  starts <- intersect(
    c("valid_from", "start_year", "from_year"),
    names(country_grid)
  )
  ends <- intersect(
    c("valid_to", "end_year", "to_year"),
    names(country_grid)
  )
  if (!has_year && length(starts) == 1L && length(ends) == 1L) {
    sv <- country_grid[[starts[[1L]]]]
    ev <- country_grid[[ends[[1L]]]]
    breaks <- sort(unique(c(sv[!is.na(sv)], ev[!is.na(ev)])))
    max_ev <- if (any(!is.na(ev))) max(ev, na.rm = TRUE) else NA_real_
    bucket <- paste0(
      findInterval(yr_ints, breaks),
      "_",
      !is.na(max_ev) & yr_ints == max_ev
    )
    cache <- list()
    out <- vector("list", length(yr_ints))
    names(out) <- yr_keys
    for (i in seq_along(yr_ints)) {
      bk <- bucket[[i]]
      if (is.null(cache[[bk]])) {
        g <- .filter_country_grid_year(country_grid, yr_ints[[i]])
        if (!native && nrow(g) > 0L) {
          g <- .spatial_encode_legacy(g)
        }
        cache[[bk]] <- g
      }
      out[[i]] <- cache[[bk]]
    }
    return(out)
  }
  out <- vector("list", length(yr_ints))
  names(out) <- yr_keys
  for (i in seq_along(yr_ints)) {
    g <- .filter_country_grid_year(country_grid, yr_ints[[i]])
    if (!native && nrow(g) > 0L) {
      g <- .spatial_encode_legacy(g)
    }
    out[[i]] <- g
  }
  out
}

.slp_ls_prep_layer <- function(layer, val_col) {
  xy <- tibble::new_tibble(
    list(lon = layer$lon, lat = layer$lat),
    nrow = nrow(layer)
  )
  unique_xy <- nrow(layer) <= 1L || !vctrs::vec_duplicate_any(xy)
  dt <- if (!unique_xy) {
    d <- data.table::data.table(
      lon = layer$lon,
      lat = layer$lat,
      val = layer[[val_col]]
    )
    data.table::setnames(d, "val", val_col)
    d
  } else {
    NULL
  }
  list(xy = xy, vals = layer[[val_col]], dt = dt, unique_xy = unique_xy)
}

.slp_ls_attach_layer <- function(grid_dt, layer_prep, val_col) {
  n_g <- nrow(grid_dt)
  if (n_g == 0L) {
    data.table::set(grid_dt, j = val_col, value = numeric(0L))
    return(grid_dt)
  }
  if (length(layer_prep$vals) == 0L) {
    data.table::set(grid_dt, j = val_col, value = rep(NA_real_, n_g))
    return(grid_dt)
  }
  if (layer_prep$unique_xy) {
    g_xy <- tibble::new_tibble(
      list(lon = grid_dt[["lon"]], lat = grid_dt[["lat"]]),
      nrow = n_g
    )
    idx <- vctrs::vec_match(g_xy, layer_prep$xy)
    data.table::set(grid_dt, j = val_col, value = layer_prep$vals[idx])
    return(grid_dt)
  }
  layer_prep$dt[grid_dt, on = c("lon", "lat"), allow.cartesian = TRUE]
}

.slp_ls_split_glw <- function(glw_density) {
  if (is.null(glw_density) || nrow(glw_density) == 0L) {
    return(list())
  }
  idx_map <- split(seq_len(nrow(glw_density)), glw_density$species_group)
  lapply(idx_map, function(idx) {
    dt <- data.table::data.table(
      lon = glw_density$lon[idx],
      lat = glw_density$lat[idx],
      density = glw_density$density[idx]
    )
    dt
  })
}

.slp_ls_build_lu <- function(
  proxy_type,
  pasture_yr,
  cropland_yr,
  for_glw = FALSE
) {
  if (proxy_type == "pasture" || (for_glw && proxy_type == "rangeland")) {
    return(data.table::data.table(
      lon = pasture_yr$lon,
      lat = pasture_yr$lat,
      weight = pasture_yr$pasture_ha + pasture_yr$rangeland_ha
    ))
  }
  if (proxy_type == "rangeland") {
    return(data.table::data.table(
      lon = pasture_yr$lon,
      lat = pasture_yr$lat,
      weight = pasture_yr$rangeland_ha
    ))
  }
  if (proxy_type == "cropland") {
    return(data.table::data.table(
      lon = cropland_yr$lon,
      lat = cropland_yr$lat,
      weight = cropland_yr$cropland_ha
    ))
  }
  if (proxy_type %in% c("mixed", "pasture_cropland")) {
    p_wt <- pasture_yr$pasture_ha + pasture_yr$rangeland_ha
    c_wt <- cropland_yr$cropland_ha
    same_xy <- nrow(pasture_yr) == nrow(cropland_yr) &&
      identical(pasture_yr$lon, cropland_yr$lon) &&
      identical(pasture_yr$lat, cropland_yr$lat) &&
      !anyNA(pasture_yr$lon) &&
      !anyNA(pasture_yr$lat)
    if (same_xy) {
      p_wt[is.na(p_wt)] <- 0
      c_wt[is.na(c_wt)] <- 0
      w <- if (proxy_type == "mixed" && !for_glw) {
        0.5 * p_wt + 0.5 * c_wt
      } else {
        p_wt + c_wt
      }
      return(data.table::data.table(
        lon = pasture_yr$lon,
        lat = pasture_yr$lat,
        weight = w
      ))
    }
    p_dt <- data.table::data.table(
      lon = pasture_yr$lon,
      lat = pasture_yr$lat,
      p_wt = p_wt
    )
    c_dt <- data.table::data.table(
      lon = cropland_yr$lon,
      lat = cropland_yr$lat,
      c_wt = c_wt
    )
    m <- data.table::merge.data.table(
      p_dt,
      c_dt,
      by = c("lon", "lat"),
      all = TRUE,
      sort = FALSE
    )
    pv <- m[["p_wt"]]
    cv <- m[["c_wt"]]
    pv[is.na(pv)] <- 0
    cv[is.na(cv)] <- 0
    w <- if (proxy_type == "mixed" && !for_glw) {
      0.5 * pv + 0.5 * cv
    } else {
      pv + cv
    }
    return(data.table::data.table(
      lon = m[["lon"]],
      lat = m[["lat"]],
      weight = w
    ))
  }
  cli::cli_abort("Unknown proxy type: {.val {proxy_type}}")
}

.slp_ls_active_pc_edges <- function(yr) {
  pc <- whep::polity_containment
  max_end <- max(pc$end_year, na.rm = TRUE)
  active <- pc$start_year <= yr &
    (yr < pc$end_year | (pc$end_year == max_end & yr == max_end))
  edges <- pc[active, c("member_code", "container_code"), drop = FALSE]
  if (nrow(edges) == 0L) {
    return(edges)
  }
  edges <- edges[!duplicated(edges), , drop = FALSE]
  unambig <- !duplicated(edges$member_code) &
    !duplicated(edges$member_code, fromLast = TRUE)
  edges[unambig, , drop = FALSE]
}

.slp_ls_d1_year_ctx <- function(country_grid, yr) {
  keep_ids <- intersect(
    c("polycell_id", "cell_id", "polity_code", "level_polity_code"),
    names(country_grid)
  )
  non_na <- if (rlang::has_name(country_grid, "level_polity_code")) {
    !is.na(country_grid$level_polity_code)
  } else {
    rep(FALSE, nrow(country_grid))
  }
  base_cells <- country_grid[
    non_na,
    c(keep_ids, "lon", "lat", "cell_area_frac"),
    drop = FALSE
  ]
  if (nrow(base_cells) == 0L) {
    unit_cells <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      area_frac_sum = numeric()
    )
    return(list(
      base_cells = base_cells,
      unit_cells = unit_cells,
      unit_keys = character(),
      pc_edges = .slp_ls_active_pc_edges(yr)
    ))
  }
  bc_keys <- paste(
    base_cells$polity_code,
    base_cells$level_polity_code,
    sep = "\r"
  )
  u_keys <- unique(bc_keys)
  g_id <- data.table::chmatch(bc_keys, u_keys)
  first_pos <- data.table::chmatch(u_keys, bc_keys)
  af_sums <- .slp_ls_sum_by_int(
    base_cells$cell_area_frac,
    g_id,
    length(u_keys)
  )
  unit_cells <- tibble::new_tibble(
    list(
      year = rep(as.integer(yr), length(u_keys)),
      polity_code = base_cells$polity_code[first_pos],
      level_polity_code = base_cells$level_polity_code[first_pos],
      area_frac_sum = af_sums
    ),
    nrow = length(u_keys)
  )
  list(
    base_cells = base_cells,
    base_unit_keys = bc_keys,
    unit_cells = unit_cells,
    unit_keys = u_keys,
    pc_edges = .slp_ls_active_pc_edges(yr)
  )
}

.slp_ls_d1_proxy_ctx <- function(year_ctx, proxy_l1, yr) {
  base_cells <- year_ctx$base_cells
  n_b <- nrow(base_cells)
  if (n_b == 0L) {
    empty_wt <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      proxy_weight = numeric()
    )
    bc <- base_cells
    bc$weight <- numeric(0L)
    bc$unit_wt_sum <- numeric(0L)
    bc$unit_af_sum <- numeric(0L)
    return(list(
      unit_wt = empty_wt,
      unit_wt_keys = character(),
      base_cells_wt = bc,
      base_unit_id = integer(),
      base_u_keys = character()
    ))
  }

  has_p <- !is.null(proxy_l1) &&
    nrow(proxy_l1) > 0L &&
    rlang::has_name(proxy_l1, "level_polity_code")

  bc_keys <- year_ctx$base_unit_keys
  if (has_p) {
    key_cols <- c("polity_code", "level_polity_code", "lon", "lat")
    wt_keys_df <- proxy_l1[, key_cols, drop = FALSE]
    unique_wt <- nrow(proxy_l1) <= 1L || !vctrs::vec_duplicate_any(wt_keys_df)
    bc_dt <- data.table::as.data.table(base_cells)
    data.table::set(bc_dt, j = "year", value = rep(as.integer(yr), n_b))
    if (unique_wt) {
      idx <- vctrs::vec_match(base_cells[, key_cols, drop = FALSE], wt_keys_df)
      w <- proxy_l1$weight[idx]
      w[is.na(w)] <- 0
      data.table::set(bc_dt, j = "weight", value = w)
      cells_dt <- bc_dt
    } else {
      wt_dt <- data.table::data.table(
        year = rep(as.integer(yr), nrow(proxy_l1)),
        polity_code = proxy_l1$polity_code,
        level_polity_code = proxy_l1$level_polity_code,
        lon = proxy_l1$lon,
        lat = proxy_l1$lat,
        weight = proxy_l1$weight
      )
      cells_dt <- wt_dt[
        bc_dt,
        on = c("year", key_cols),
        allow.cartesian = TRUE
      ]
      w <- cells_dt[["weight"]]
      w[is.na(w)] <- 0
      data.table::set(cells_dt, j = "weight", value = w)
      bc_keys <- paste(
        cells_dt$polity_code,
        cells_dt$level_polity_code,
        sep = "\r"
      )
    }

    p_ok <- !is.na(proxy_l1$level_polity_code)
    if (any(p_ok)) {
      pk <- paste(
        proxy_l1$polity_code[p_ok],
        proxy_l1$level_polity_code[p_ok],
        sep = "\r"
      )
      u_pk <- unique(pk)
      p_gid <- data.table::chmatch(pk, u_pk)
      p_first <- data.table::chmatch(u_pk, pk)
      p_sums <- .slp_ls_sum_by_int(proxy_l1$weight[p_ok], p_gid, length(u_pk))
      unit_wt <- tibble::new_tibble(
        list(
          year = rep(as.integer(yr), length(u_pk)),
          polity_code = proxy_l1$polity_code[p_ok][p_first],
          level_polity_code = proxy_l1$level_polity_code[p_ok][p_first],
          proxy_weight = p_sums
        ),
        nrow = length(u_pk)
      )
      unit_wt_keys <- u_pk
    } else {
      unit_wt <- tibble::tibble(
        year = integer(),
        polity_code = character(),
        level_polity_code = character(),
        proxy_weight = numeric()
      )
      unit_wt_keys <- character()
    }
  } else {
    cells_dt <- data.table::as.data.table(base_cells)
    data.table::set(cells_dt, j = "year", value = rep(as.integer(yr), n_b))
    data.table::set(cells_dt, j = "weight", value = rep(0, n_b))
    unit_wt <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      proxy_weight = numeric()
    )
    unit_wt_keys <- character()
  }

  u_ck <- unique(bc_keys)
  c_gid <- data.table::chmatch(bc_keys, u_ck)
  n_ck <- length(u_ck)
  wt_sums <- .slp_ls_sum_by_int(cells_dt[["weight"]], c_gid, n_ck)
  af_sums <- .slp_ls_sum_by_int(cells_dt[["cell_area_frac"]], c_gid, n_ck)
  data.table::set(cells_dt, j = "unit_wt_sum", value = wt_sums[c_gid])
  data.table::set(cells_dt, j = "unit_af_sum", value = af_sums[c_gid])
  list(
    unit_wt = unit_wt,
    unit_wt_keys = unit_wt_keys,
    base_cells_wt = .slp_ls_dt_to_tibble(cells_dt),
    base_unit_id = c_gid,
    base_u_keys = u_ck
  )
}

.slp_ls_cached_proxy <- function(
  grp,
  ptype,
  pasture_yr,
  cropland_yr,
  country_grid,
  manure_pattern,
  glw_density,
  grass_productivity,
  proxy_method,
  manure_prep,
  grass_prep,
  glw_by_grp,
  cg_dt,
  proxy_cache,
  lu_cache
) {
  if (proxy_method != "glw3") {
    if (!exists(ptype, envir = proxy_cache, inherits = FALSE)) {
      assign(
        ptype,
        .build_one_proxy_grid(
          grp,
          ptype,
          pasture_yr,
          cropland_yr,
          country_grid,
          manure_pattern,
          glw_density,
          grass_productivity,
          proxy_method,
          manure_prep = manure_prep,
          grass_prep = grass_prep,
          glw_by_grp = glw_by_grp,
          cg_dt = cg_dt,
          lu_cache = lu_cache
        ),
        envir = proxy_cache
      )
    }
    return(get(ptype, envir = proxy_cache, inherits = FALSE))
  }
  .build_one_proxy_grid(
    grp,
    ptype,
    pasture_yr,
    cropland_yr,
    country_grid,
    manure_pattern,
    glw_density,
    grass_productivity,
    proxy_method,
    manure_prep = manure_prep,
    grass_prep = grass_prep,
    glw_by_grp = glw_by_grp,
    cg_dt = cg_dt,
    lu_cache = lu_cache
  )
}

.slp_ls_bind_rows <- function(parts) {
  if (length(parts) == 0L) {
    return(tibble::tibble())
  }
  non_empty <- vapply(parts, function(x) nrow(x) > 0L, logical(1L))
  if (!any(non_empty)) {
    return(dplyr::bind_rows(parts))
  }
  kept <- parts[non_empty]
  if (length(kept) == 1L) {
    return(.slp_ls_as_tibble(kept[[1L]]))
  }
  out <- data.table::rbindlist(kept, use.names = TRUE, fill = TRUE)
  .slp_ls_dt_to_tibble(out)
}

.slp_ls_as_tibble <- function(x) {
  if (is.null(x) || !is.data.frame(x)) {
    return(x)
  }
  if (data.table::is.data.table(x)) {
    xc <- data.table::copy(x)
    out <- tibble::new_tibble(
      .subset(xc, seq_along(xc)),
      nrow = nrow(xc)
    )
    return(whep_carry_access(out, x))
  }
  if (inherits(x, "tbl_df")) {
    return(x)
  }
  whep_carry_access(tibble::as_tibble(x), x)
}

.slp_ls_dt_to_tibble <- function(dt) {
  tibble::new_tibble(
    .subset(dt, seq_along(dt)),
    nrow = nrow(dt)
  )
}

.slp_ls_cols <- function(df, cols) {
  tibble::new_tibble(.subset(df, cols), nrow = nrow(df))
}

.empty_livestock_result <- function(
  livestock_data,
  country_grid,
  numeric_cols,
  native,
  level
) {
  id_cols <- .compartment_id_cols(country_grid)
  id_list <- lapply(id_cols, function(col) {
    if (!native && identical(col, "area_code")) {
      character(0L)
    } else {
      country_grid[[col]][0L]
    }
  })
  names(id_list) <- if (native) {
    id_cols
  } else {
    sub("^area_code$", "polity_code", id_cols)
  }
  num_list <- stats::setNames(
    rep(list(numeric(0L)), length(numeric_cols)),
    numeric_cols
  )
  cols <- c(
    list(
      year = livestock_data$year[0L],
      species_group = character(0L)
    ),
    id_list,
    list(
      lon = as.numeric(country_grid$lon[0L]),
      lat = as.numeric(country_grid$lat[0L])
    ),
    num_list,
    list(method_livestock_proxy = character(0L)),
    if (level >= 1L) {
      list(
        allocation_level = integer(0L),
        method_livestock_spatial = character(0L)
      )
    }
  )
  tibble::new_tibble(cols, nrow = 0L)
}

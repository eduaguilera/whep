# Historical gridded soil-organic-carbon balance (Module B, Task B2a-3). Ports
# the SOC trajectory of an earlier regional historical reconstruction (its
# equilibrium and year-by-year evolution steps) to the WHEP cell x polity
# grain. The selected SOC turnover model (calculate_soc_dynamics()) is run to
# steady state under the first-year per-land-use carbon inputs to set
# per-class equilibrium densities; each class then opens either at its own
# equilibrium (the default) or at the fraction-weighted cell mean of them, the
# source implementation's behaviour -- see `.cb_init_density()`, which records
# what that choice costs on each side; then stocks march forward year by year
# applying the model's annual mineralization-minus-input update and a
# land-use-change carbon transfer that conserves total cell carbon.
# Soil-organic-nitrogen change is derived from the annual carbon rate via the
# asymmetric soil C:N ratios.

#' Build the historical gridded soil-organic-carbon balance.
#'
#' @description
#' Reconstruct per-cell soil-organic-carbon stock trajectories: run the selected
#' turnover model to equilibrium under the earliest per-land-use carbon inputs,
#' open each land-use class at the stock \code{init} selects, march forward on
#' yearly per-cell per-land-use areas applying the model annual update plus a
#' carbon-conserving land-use-change transfer, and derive the
#' soil-organic-nitrogen change from the carbon rate via asymmetric soil
#' carbon-to-nitrogen ratios.
#'
#' @details
#' \code{polity_validity} governs this function's own output. The internal
#' \code{\link{get_soc_climate_drivers}} read it falls back on always keeps its
#' rows: the march needs a climate modifier for every cell-year it steps
#' through, so dropping driver rows for an anachronistic polity label would
#' break the trajectory rather than relabel it. The driver read therefore warns
#' on its own key space (whep#462) while this argument decides the fate of the
#' balance rows.
#'
#' @param model Turnover model: one of \code{"hsoc"} (default), \code{"rothc"},
#'   \code{"icbm"}, \code{"amg"}, \code{"century"} or \code{"lpjml"}. The
#'   choice sets the equilibrium target, and through the time constant
#'   \code{soc_eq / c_input} the speed the stock relaxes toward it; the
#'   transient itself is a single exponential for every model.
#' @param init How each land-use class's opening stock is set. Neither
#'   equilibrium option is the physical one and the default is **not** settled
#'   evidence; the measurements behind both sit on \code{.cb_init_density()} in
#'   the source.
#'   \code{"own_equilibrium"} (default) starts every class at the stock its own
#'   carbon input and climate support: it removes the opening transient the
#'   balance would otherwise report as soil nitrogen mineralization, at the
#'   cost of opening cropland at roughly a third of the carbon measured in
#'   those soils. \code{"cell_average"} starts every class in a cell at the
#'   fraction-weighted mean of the classes sharing it, the behaviour of the
#'   earlier regional historical reconstruction this balance is ported from:
#'   it opens cropland near its observed stock, as a proxy for the
#'   legacy carbon of the vegetation it replaced, at the cost of then draining
#'   that stock toward an equilibrium whep#799 puts several-fold too low.
#'   \code{"hwsd"} opens every class in a cell at the observed 0-30 cm topsoil
#'   SOC stock from \code{\link{read_hwsd_topsoil_soc}} (or
#'   \code{data$initial_soc} when pre-loaded). \code{"supplied"} opens from an
#'   explicitly supplied \code{data$initial_soc} table keyed by
#'   \code{(lon, lat)} (applied to every class in each cell) or
#'   \code{(lon, lat, land_use)} (per-class initial stock), carrying
#'   \code{stock_mgc_ha} or \code{soc_obs_mgc_ha}. Both observed/supplied
#'   options abort when any opening cell or class lacks a finite non-negative
#'   stock rather than zero-filling. Recorded in \code{method_soc_init}.
#' @param resolution \code{"grid"} (default, per cell and land-use class) or
#'   \code{"polity"} (aggregated to \code{area_code} conserving carbon mass).
#' @param years Optional integer vector of calendar years to keep. \code{NULL}
#'   (default) keeps every year the inputs cover, but reading the full LUH2 range
#'   (850-2015) is infeasible turnkey, so a subset is strongly recommended when
#'   the default readers are used. Threaded into every default reader
#'   (\code{\link{read_luh2_landuse}}, \code{\link{get_soc_climate_drivers}} and
#'   \code{\link{build_carbon_inputs}}); ignored for inputs supplied via
#'   \code{data}.
#' @inheritParams build_water_balance
#' @param data Named list of pre-loaded inputs. Every entry named below falls
#'   back to its reader when absent EXCEPT the two grazing entries at the end,
#'   which have no reader at all and must be supplied under the default
#'   \code{method_grazing = "whep"}; the entries that do fall back are
#'   \code{c_inputs} (per cell, land-use class and year, with
#'   \code{c_input_mgc_ha_yr} and \code{humified_fraction}); \code{land_use}
#'   (yearly per-cell per-class \code{lon}, \code{lat}, \code{area_code},
#'   \code{year}, \code{land_use}, \code{area_ha}); \code{climate} (either a
#'   precomputed per cell-year \code{climate_modifier}, applied to every
#'   land-use class alike, or the raw monthly drivers \code{temp_c} and
#'   \code{water_minus_pet_mm} keyed by \code{lon}, \code{lat},
#'   \code{area_code}, \code{year}, \code{month}, from which the selected
#'   model's native modifier is computed internally per land-use class: for the
#'   RothC/HSOC cover term the monthly vegetated soil-cover fraction is taken
#'   from the generic land-use curve \code{\link{soc_soil_cover_curve}} (a crop
#'   growth-stage canopy for cropland, sustained perennial cover for
#'   grassland/natural), so any \code{soil_cover} column supplied on the raw
#'   drivers is ignored); \code{clay} (per cell \code{clay_pct}); and an
#'   \code{natural_cover} (per cell and year, with \code{natural_cover}, the
#'   vegetated fraction of the natural stand, from
#'   \code{\link{read_lpjml_natural_cover}}); when supplied it replaces
#'   \code{\link{soc_soil_cover_curve}}'s constant for the NATURAL class only
#'   -- managed grassland has no measured cover to use and stays on the curve
#'   -- and when absent every class stays on the curve, which is the previous
#'   behaviour; \code{cropland_cover} (per cell, year and MONTH, from
#'   \code{\link{read_lpjml_crop_cover}}), which replaces the curve for the
#'   CROPLAND class with the cover its own crop calendar implies. The curve
#'   already gives cropland a season, but anchors it to the cell-year's
#'   warmest month: measured at 2010 the real crop mid-season falls there in
#'   only 5.2% of cropland cells and three or more months away in 51.0%, so
#'   the correction is one of timing rather than of annual mean (0.254 on the
#'   curve against 0.343 on the calendar); and an
#'   optional \code{equilibrium_climate} (the pre-industrial climatological
#'   normal, one representative monthly cycle per cell, used only for the
#'   equilibrium spin-up modifier while the forward march uses the year-specific
#'   drivers); and an optional \code{initial_soc} table (required under
#'   \code{init = "supplied"} and optionally pre-loaded under
#'   \code{init = "hwsd"}, ignored under \code{"own_equilibrium"} and
#'   \code{"cell_average"}), keyed by \code{(lon, lat)} or
#'   \code{(lon, lat, land_use)} with \code{stock_mgc_ha} or
#'   \code{soc_obs_mgc_ha} in Mg C per ha (0-30 cm topsoil). Two further
#'   entries are forwarded to
#'   \code{\link{build_carbon_inputs}} for the grassland grazing terms, and
#'   read only when \code{c_inputs} is not supplied:
#'   \code{livestock_intake} (the \code{\link{redistribute_feed}} result) and
#'   \code{excreta} (the \code{applied} stream of
#'   \code{\link{build_livestock_nutrient_flows}}). These are the two with no
#'   reader behind them -- \code{excreta} is a livestock-pipeline output, not a
#'   readable input -- so under the default \code{method_grazing = "whep"} a
#'   call that omits either is refused straight away, before any input is read.
#'   Pass \code{method_grazing = "lpjml"} to charge the grassland the model's
#'   own grazing and need neither. Two optional entries are forwarded to
#'   \code{\link{build_carbon_inputs}} for the rainfed/irrigated yield split
#'   of crop groups, also only when \code{c_inputs} is not supplied:
#'   \code{regime_ratio} (the \code{\link{build_regime_yield_ratio}} table;
#'   pass the one \code{\link{build_nitrogen_balance}} used so both chains
#'   apply one ratio) and \code{regime_production} (the
#'   \code{\link{get_primary_production}} table the national yields and the
#'   yield bounds come from). Each is built when absent. See *Reusing inputs
#'   across turnover models* below for passing pre-loaded \code{data$land_use},
#'   \code{data$climate} and \code{data$c_inputs} across multiple \code{model}
#'   calls and the memory trade-off on long spans.
#' @param crop_groups How cropland is resolved into land-use classes; see
#'   [build_carbon_inputs()]. `list()` (default) marches crop GROUPS --
#'   herbaceous crops pooled per irrigation regime, woody crops per species,
#'   rainfed and irrigated separate. Each cell-year's LUH2 cropland area is
#'   split over the groups in proportion to their crop-pattern area, so
#'   LUH2's total is kept (verified on a 2009-2010 run: 1442.8 Mha either
#'   way, with the global stock moving 0.01%). Herbaceous groups follow the
#'   annual crop cover (and the crop calendar); woody groups take a perennial
#'   cover of 0.85, an ASSUMED value with no sourced constant behind it yet.
#'   Soil cover is computed once per cover profile and joined to the classes,
#'   so the class count does not multiply the monthly climate table.
#'   `list(method = "none")` keeps the single `cropland` class the package
#'   used before. The default `regime = "yield_split"` builds the
#'   irrigated:rainfed yield ratio when `data$regime_ratio` is not supplied
#'   (and `c_inputs` is not), which needs SPAM2010 (downloaded into the user
#'   cache on first use, so the first run needs network), the
#'   `lpjml-crop-regime-yield` pin (or `WHEP_LPJML_RUN_DIR`) and the FAOSTAT
#'   production, fertiliser and land-use pins plus `luh2-areas`; see
#'   [build_carbon_inputs()]. `list(regime = "area_split")` needs none of
#'   them.
#' @param class_water How a cell's applied irrigation is shared among its
#'   land-use classes in the moisture term. `"cell"` (default) gives every
#'   class except natural land the cell-level water surplus, irrigation
#'   included, as before. `"regime"` concentrates the irrigation on the
#'   irrigated crop groups in proportion to their share of the cell and runs
#'   every other class on rain alone; the area-weighted mean over classes is
#'   the cell value either way. Needs `crop_groups`, because only groups
#'   carry a regime. Recorded in `method_class_water`.
#' @param density_basis Which crop area weights the per-crop carbon densities
#'   when they collapse to a class; see [build_carbon_inputs()].
#'   `"renormalised"` (default) uses the yearly FAOSTAT-renormalised cell area
#'   the densities were computed on; `"static"` keeps the crop-pattern
#'   weights the package used before. Only read when the carbon inputs are
#'   built here rather than supplied.
#' @param method_grazing Whose grazing removes carbon from grassland and
#'   returns it as excreta; see [build_grass_natural_carbon_inputs()].
#'   `"whep"` (default) charges the class WHEP's own grass intake and applied
#'   excreta, so it needs `data$livestock_intake` and `data$excreta` and
#'   aborts without them; `"lpjml"` uses the model's own livestock module and
#'   needs neither. Only read when the carbon inputs are built here rather
#'   than supplied through `data$c_inputs`.
#' @param method_som_cn Which published parameterisation sets the C:N at which
#'   soil organic matter forms from the carbon input that formed it,
#'   `CN_new = a - b / CN_input`, floored and then bounded by the IPCC 2019
#'   land-use range. `"justes_2009"` (default, a = 15.4, b = 76) is the refit
#'   on the larger combined dataset; `"nicolardot_2001"` (16.1, 123) is the
#'   original fit, and the citation HSOCN's own nitrogen submodel follows, so
#'   it is the parameterisation that puts WHEP and HSOCN on one basis;
#'   `"century"` (16, 120) is CENTURY/DayCent's shipped parameterisation.
#'   All three, each with its source, sample and floor, are in
#'   `inst/extdata/balances/som_marginal_cn.csv`. The choice sets the nitrogen
#'   of a carbon change and never the carbon: at an input C:N of 40 the three
#'   give a marginal C:N of 13.50, 13.03 and 13.00, so `son_change_kgn_ha`
#'   spans 3.8%; at a narrow (manure-like) input C:N of 12 they give 9.07,
#'   8.00 and 10.00, a 25% spread, and the widest anywhere is 29% at an input
#'   C:N of 15; above an input C:N of 70 they never differ by more than 1.9%.
#'   Recorded per row in `method_som_cn`, which instead reads
#'   `"land_use_default"` on a row whose input C:N is unknown and
#'   `"directional_ipcc_range"` when no input C:N is carried at all.
#' @param method_input_cn What a crop of unknown input C:N does to the C:N of
#'   the cropland class it sits in, and so to the C:N of the organic matter
#'   that input forms; see [build_carbon_inputs()]. `"known_crops"` (default)
#'   forms the class ratio from the crops that have one; `"require_all"`
#'   leaves it `NA`, which sends the class to the land-use default C:N.
#'   Only read when the carbon inputs are built here rather than supplied
#'   through `data$c_inputs`.
#' @param humified_weighting How `humified_fraction` is aggregated when
#'   multiple historical-polity fragments collapse onto a single fixed march
#'   cell in `.cb_align_pool_stage()` (whep#2002). `"area"` (default) retains
#'   the legacy area-weighted pooling (`sum(humified_fraction * w) / sum(w)`),
#'   held unchanged until validation review (Policy 18). `"c_mass"` weights
#'   `humified_fraction` by per-row carbon mass (`c_input_mgc_ha_yr * w`),
#'   strictly conserving total humified carbon input
#'   `sum(humified_fraction * c_input_mgc_ha_yr * w)` and falling back to the
#'   area-weighted mean only when total carbon mass is zero. Recorded in
#'   `method_humified_weighting`. Use [diagnose_humified_weighting()] to
#'   quantify the difference between both weightings on any alignment input.
#' @param block_years How many consecutive years are built at a time. The
#'   climate drivers and the land-use areas are read, the class table and its
#'   equilibria built, the stocks marched and the output tail run one block of
#'   years at a time, and each cell's soil state is carried across a block
#'   boundary exactly as the march carries it from one year to the next. The
#'   result is therefore identical, bit for bit, to building the whole span in
#'   one pass, whatever the value: only memory and run time move. Memory then
#'   grows with the block rather than with the span; see the section below.
#'   `Inf` builds the whole span as one block, which is the fastest and the
#'   largest. A block is cut from `years` when the land use is read, and from
#'   the years of `data$land_use` when it is supplied; with neither, the span
#'   is unknown before reading and the build runs as one block.
#' @param output_dir Optional path to a directory where each completed block is
#'   written as a Parquet file (\code{part_001.parquet}, ...) and immediately
#'   released from memory. When \code{NULL} (default), blocks are assembled and
#'   returned as a single in-memory tibble. Use \code{output_dir} for full-span
#'   \code{"grid"} runs so peak memory stays bounded by one block rather than
#'   growing with the number of years; read the result back lazily with
#'   \code{arrow::open_dataset(output_dir)}.
#' @param example If \code{TRUE}, return a small fixture instead of reading
#'   remote data. Defaults to \code{FALSE}.
#' @section Memory, and why the span is built in blocks:
#' Built in one pass, every stage holds the whole span at once, and two of them
#' hold many times the table they return: the monthly climate read peaks at
#' about 15 times its output and the output tail at 5 to 6 times its own
#' (whep#1287). `block_years` bounds both by the block instead. Measured on the
#' real grid as the process's peak committed memory, with the carbon inputs
#' supplied, and the output identical in every case:
#'
#' | span      | one pass | 10-year blocks | 3-year blocks | 2-year blocks |
#' |-----------|----------|----------------|---------------|---------------|
#' | 1961-1966 | 13.8 GB  | (one block)    | 12.4 GB       | 11.6 GB       |
#' | 1961-1972 | 18.5 GB  | 17.1 GB        | 13.6 GB       |               |
#'
#' The single pass grows by about 0.8 GB per year of span. A blocked build
#' grows only by what it must keep: the output (about 0.12 GB per year at
#' `"grid"`) and the carbon inputs (about 0.08 GB per year), which are read
#' once over the whole span because a year-scoped production and commodity
#' build returns different rows for the same years (whep#833, whep#834). From
#' 1961-1966 to 1961-1972 the 3-year build rose 1.20 GB, against 1.17 GB for
#' those two terms. Each year added to the block costs about 0.5 GB.
#'
#' Extrapolated linearly from these points to 1931-2023 (not measured there),
#' one pass would need about 80 GB, 10-year blocks about 33 GB and 3-year
#' blocks about 29 GB, while the span-wide carbon-input read that precedes
#' the blocks is extrapolated in whep#1287 to 45-55 GB. The default of 10
#' years keeps the blocks below that read, which is then the build's peak;
#' every block re-reads the static cell support, clay and climate series, at
#' 3 to 4 minutes a block, so 3-year blocks would cost about an hour more over
#' 1931-2023 to save about 4 GB that the carbon-input read has already spent.
#'
#' Nothing about the carbon itself is decided per block. The balance opens
#' from the first year it marches, and the year-less equilibrium-climate
#' normal is read only then; the check that every cell carries every year runs
#' across block boundaries; and each warning and message the class table and
#' the output tail raise is gathered over the blocks and raised once for the
#' whole span, as a single pass raises it. Messages the land-use and climate
#' readers raise about their own read are raised by each block's read.
#'
#' @section Reusing inputs across turnover models:
#' Every turnover model selectable via `model` (`"hsoc"`, `"rothc"`, `"icbm"`,
#' `"amg"`, `"century"`, `"lpjml"`) consumes the same model-independent inputs:
#' `data$land_use`, raw monthly `data$climate` (from which each model's native
#' climate modifier is derived internally per land-use class), `data$c_inputs`,
#' and any optional layers (`data$natural_cover`, `data$cropland_cover`,
#' `data$equilibrium_climate`, `data$initial_soc`). When running several models
#' back-to-back over a **windowed span** whose monthly climate table fits in
#' memory, read those inputs once and pass them through `data` so neither LUH2
#' (`states.nc`) nor the CRU/LPJmL climate drivers are re-read per model
#' (whep#353):
#'
#' ```r
#' years <- 2005:2010
#' land_use <- read_luh2_landuse(resolution = "grid", years = years)
#' cell_polity <- dplyr::distinct(land_use, lon, lat, polity_code)
#' clay <- whep_read_file("hwsd-clay-grid")
#' climate <- get_soc_climate_drivers(
#'   years = years,
#'   data = list(cell_polity = cell_polity, clay = clay)
#' )
#' c_inputs <- build_carbon_inputs(
#'   resolution = "grid",
#'   years = years,
#'   method_grazing = "lpjml"
#' )
#' shared <- list(
#'   land_use = land_use,
#'   climate = climate,
#'   c_inputs = c_inputs
#' )
#' models <- c("hsoc", "rothc", "icbm", "amg", "century")
#' balances <- purrr::map(
#'   purrr::set_names(models),
#'   \(m) {
#'     build_carbon_balance(
#'       model = m,
#'       data = shared,
#'       method_grazing = "lpjml"
#'     )
#'   }
#' )
#' ```
#'
#' Key details of this injection path:
#'
#' - **Shared spatial support**: deriving `cell_polity` directly from
#'   `land_use` guarantees that `data$land_use` and `data$climate` share the
#'   exact same cell-polity footprint.
#' - **Clay reuse**: [get_soc_climate_drivers()] already embeds `clay_pct` in
#'   its output, and `build_carbon_balance()` extracts per-cell clay from
#'   `data$climate` automatically; a separate `data$clay` entry is only needed
#'   when supplying a precomputed `climate_modifier` table without `clay_pct`.
#' - **Grazing and method stamps**: the snippet above uses
#'   `method_grazing = "lpjml"` so it is self-contained without livestock
#'   pipeline outputs. Under the default `method_grazing = "whep"`, supply
#'   `data = list(livestock_intake = ..., excreta = ...)` to
#'   [build_carbon_inputs()] once and omit `method_grazing = "lpjml"` on both
#'   calls. Passing matching `crop_groups`, `density_basis`, `method_grazing`
#'   and `method_input_cn` arguments to `build_carbon_balance()` keeps the
#'   output `method_*` columns aligned with how `c_inputs` was built.
#' - **Including `"lpjml"`**: the pinned `lpjml-soc-hydrology` artifact carries
#'   `swc_topsoil`, `prec_mm` and `irrig_mm` but no soil temperature, so
#'   `model = "lpjml"` aborts without `temp_soil_c`. Pass `run_dir` explicitly
#'   to [get_soc_climate_drivers()] when `"lpjml"` is part of the comparison.
#' - **Blocking still applies**: `build_carbon_balance()` partitions pre-loaded
#'   `data$c_inputs`, `data$land_use` and `data$climate` by `block_years`
#'   internally, keeping modifier evaluation and the output tail bounded by one
#'   block even when inputs are injected.
#'
#' **Long spans (post-whep#624 per-year architecture).** Do **not** pre-load
#' `data$climate` over a full-century span with [get_soc_climate_drivers()].
#' On a 1901-2022 span (~8.6e7 monthly rows), the exported driver table carries
#' four reporting-polity columns costing ~27 GB on top of the ~11.9 GB driver
#' values (whep#624), and holding every year in memory at once defeats both the
#' per-year driver assembly and the `block_years` memory bound (whep#1287). For
#' multi-model runs over long spans, pre-build and share `data$c_inputs` once
#' across models (about 0.08 GB per year and read span-wide anyway) alongside
#' any optional layers (`data$initial_soc`, `data$equilibrium_climate`,
#' `data$natural_cover`, `data$cropland_cover`), leave `data$land_use` and
#' `data$climate` unset while passing `years` so `build_carbon_balance()`
#' streams both per `block_years` block on one matched march support through
#' its internal per-year, un-decorated driver reader (backed by the cached
#' `lpjml-soc-hydrology` pin and cached LUH2 `states.nc`), and pass a per-model
#' `output_dir` when running at `"grid"` resolution.
#'
#' @section The land-use-change ledger closes on mass, not on density:
#' \code{luc_transfer_mgc_ha} is the carbon a class received (positive) or
#' gave up (negative) through land-use change, per hectare of the class's
#' CURRENT area. A class whose area falls to zero still gives up its whole
#' stock -- the balance carries the row at zero area and moves the carbon
#' into the growing classes -- but at zero hectares that outflow has no
#' per-hectare expression, so it is reported as 0 and
#' \code{sum(luc_transfer_mgc_ha * area_ha)} over a cell-year is then positive
#' by exactly the vanished stock. \code{luc_transfer_mgc} is the same
#' transfer as a signed mass in Mg C, on every row including the vanished
#' one, and sums to zero within every cell-year (and, at \code{"polity"}
#' resolution, is the summed mass). Check conservation on the mass column.
#'
#' @section Soil depth:
#' Every carbon and nitrogen density this function reports -- `stock_mgc_ha`,
#' `mineralization_mgc_ha`, `c_input_mgc_ha`, `luc_transfer_mgc_ha`,
#' `rate_mgc_ha` and `son_change_kgn_ha` -- is a **0-30 cm topsoil** quantity,
#' not a whole-profile one. The depth is a property of the model family, not a
#' free choice: HSOC comes from Aguilera et al. (2018), which states that "the
#' model was applied to the 0-30 cm layer of the soil"; the humification
#' fractions in [residue_humification] are that paper's Table 2; and the
#' RothC/HSOC climate modifier rescales RothC's own 0-23 cm maximum
#' topsoil-moisture-deficit expression to 30 cm
#' (`soc_rate_modifier_rothc(soil_depth_m = 0.3)`).
#'
#' Comparing this output against a whole-profile soil-carbon product is
#' therefore a category error. LPJmL's `soilc`, in particular, reports carbon
#' over its top 3 m and is roughly three times a topsoil stock; global
#' 0-30 cm references such as GSOCmap are the valid comparators. Stating this
#' is not pedantry -- an unstated depth convention is what made a chain of
#' contradictory diagnoses possible (whep#799).
#'
#' @section Spatial support:
#' Every default reader on the carbon path -- the land-use areas, the carbon
#' inputs, the climate drivers and the clay -- resolves its cell-to-polity table
#' through one polycell support ([read_polycell_support()]), read at a static
#' reference year. A cell shared between polities therefore delivers to each
#' only the land it holds there, and no reader can be left on a different
#' crosswalk: half the path on one footprint and half on another would surface
#' as an ordinary climate-coverage warning from the modifier join, not as an
#' error. Land the reporting vocabulary cannot key (no `area_code`) is reported
#' and dropped, never folded into another polity's.
#'
#' @section A polity total covers the modelled land, not the polity:
#' The climate drivers are on the LPJmL run's grid, a coarser land mask than
#' LUH2's, so land outside it has no climate modifier and leaves the balance.
#' A `"polity"` row is therefore an area-weighted mean over the hectares that
#' survived, and `modelled_land_frac` is the share of the polity-year's land
#' that did: read it before quoting a national stock or trend. It is **not** a
#' quality flag on the hectares that are there -- they are modelled exactly as
#' before -- and no value in this output changes because of it.
#'
#' Measured at 2010 against the pinned `lpjml-soc-hydrology` grid, which drops
#' 296.5 Mha of LUH2 land over 7,070 cell-polity compartments: global coverage
#' is **0.977**, 149 of 193 polities are below 1, 51 are below 0.9, and **12
#' carry no row at all** -- Antigua and Barbuda, Bahrain, Barbados, Dominica,
#' Grenada, Macao, Malta, Mauritius, Saint Kitts and Nevis, Saint Lucia,
#' Singapore and Tonga, whose land is entirely outside the grid. Worst of
#' those that survive: Cabo Verde 0.22, Rest of World 0.31, Vanuatu 0.32,
#' Bahamas 0.32, Cyprus 0.35, Somalia 0.72 (18.0 Mha), the Philippines 0.73
#' (7.7 Mha), Greece 0.76 (3.1 Mha). A warning names the polities that vanish,
#' because no column on the output can: they have no row to carry one.
#'
#' The land is reported rather than gap-filled, and that is a decision with
#' evidence behind it (whep#1166). The run grid holds 58,795 cells against CRU
#' TS's 67,420 land cells, and what it excludes is fractional-land coastal and
#' island cells: median land fraction 0.14, against 0.998 inside the grid.
#' CRU still carries temperature, PET and precipitation for 5,981 of the 6,847
#' cells that go -- 291.5 of the 296.5 Mha -- so a climate *could* be assembled
#' there without LPJmL. The carbon input could not: 261.4 of those 296.5 Mha
#' are natural (214.8) and grassland (46.6), whose input is the LPJmL net
#' carbon flux, and this package holds no second source for it. Filling the
#' climate alone would march 261.4 Mha on a zero-filled carbon input, draining
#' its whole opening stock -- the failure whep#1146 named, which today reaches
#' 0.212 ha globally. Filling the input as well means asserting a productivity
#' for land the model was never run on. Only a rerun on a land mask matching
#' LUH2's puts real carbon on those hectares.
#'
#' @section What this balance does not cover:
#' The balance runs on the LPJmL grid, because the climate drivers do. That
#' grid is a coarser land mask than LUH2's, so **not every LUH2 hectare is in
#' the output**. On the default readers at 2010, 7,079 cell-polity
#' compartments carrying 296.8 Mha of LUH2 land -- 30.4 Mha cropland, 46.6 Mha
#' grassland, 214.9 Mha natural, 4.8 Mha urban -- have no climate driver and
#' are dropped, with a warning naming the hectares and the worst-hit polities.
#' The loss is essentially a coastline, so it is negligible globally (1.4% of
#' grassland, 2.6% of natural land) and large for maritime polities: 31.6% of
#' Greece's grassland, 25.3% of the Philippines', 22.7% of Somalia's, 17.8% of
#' Indonesia's, 12.8% of the United Kingdom's, 12.5% of Italy's. A national
#' SOC total from this function is a total over the modelled hectares, not
#' over the polity.
#'
#' Dropped is not the same as marched at zero. A class with LUH2 area but no
#' carbon-input row IS kept, at zero input (that is what makes `urban` dilute
#' rather than deflate the cell), and whep#1146 read the coverage gap as that
#' case. It is not: measured against the `lpjml-grass-natural-net-c` pin and
#' the real climate table, every one of those 46.6 Mha of grassland is dropped
#' for want of a climate driver, and the grassland actually marching on a
#' zero-filled input is 0.212 ha globally at 2010. Both quantities are
#' reported at run time rather than left to be re-derived.
#'
#' The support is keyed on the unfolded [polity_area_crosswalk] `area_code`,
#' matching every national table the path joins to (Policies 2 & 3).
#'
#' @return A tibble keyed by \code{(lon, lat, area_code, land_use, year)} at
#'   \code{"grid"} resolution (or \code{(area_code, year)} at \code{"polity"}),
#'   with \code{stock_mgc_ha}, \code{mineralization_mgc_ha}, \code{c_input_mgc_ha},
#'   \code{luc_transfer_mgc_ha}, \code{luc_transfer_mgc}, \code{rate_mgc_ha},
#'   \code{son_change_kgn_ha},
#'   \code{area_ha}, and one column per method choice that moves a number:
#'   \code{method_soc}, \code{method_soc_init}, \code{method_class_water},
#'   \code{method_area_basis}, \code{method_grazing},
#'   \code{method_som_cn},
#'   \code{method_input_cn},
#'   \code{method_humified_weighting} and
#'   \code{method_crop_groups}. All of them survive the \code{"polity"}
#'   roll-up, which additionally carries \code{input_land_ha} (the land the
#'   land-use input gave that polity-year) and \code{modelled_land_frac}
#'   (\code{area_ha / input_land_ha}, the share of it the densities in the
#'   same row are a mean over); see the coverage section below. Plus the
#'   polity columns below, plus
#'   \code{reporting_polity_out_of_span} when
#'   \code{polity_validity = "flag"}. When \code{output_dir} is supplied,
#'   returns the character vector of written Parquet file paths instead of
#'   collecting all blocks in memory.
#' @inheritSection whep_polity_columns Polity columns
#' @source Aguilera, E., Guzman, G. I., Alvaro-Fuentes, J., Infante-Amate, J.,
#'   Garcia-Ruiz, R., Carranza-Gallego, G., Soto, D. & Gonzalez de Molina, M.
#'   (2018). A historical perspective on soil organic carbon in Mediterranean
#'   cropland (Spain, 1900-2008). *Science of the Total Environment*, 621,
#'   634-648. \doi{10.1016/j.scitotenv.2017.11.243}; land-use-change carbon
#'   transfer ported from an earlier regional historical reconstruction.
#' @export
#' @examples
#' build_carbon_balance(example = TRUE)
build_carbon_balance <- function(
  model = c("hsoc", "rothc", "icbm", "amg", "century", "lpjml"),
  init = c("own_equilibrium", "cell_average", "hwsd", "supplied"),
  resolution = c("grid", "polity"),
  polity_validity = c("keep", "flag", "drop"),
  data = list(),
  years = NULL,
  crop_groups = list(),
  class_water = c("cell", "regime"),
  density_basis = c("renormalised", "static"),
  method_grazing = c("whep", "lpjml"),
  method_som_cn = c("justes_2009", "nicolardot_2001", "century"),
  method_input_cn = c("known_crops", "require_all"),
  humified_weighting = c("area", "c_mass"),
  block_years = 10L,
  output_dir = NULL,
  example = FALSE
) {
  crop_groups <- .ci_group_config(crop_groups)
  class_water <- .cb_check_class_water(class_water, crop_groups)
  density_basis <- rlang::arg_match(density_basis)
  method_grazing <- rlang::arg_match(method_grazing)
  method_som_cn <- rlang::arg_match(method_som_cn)
  method_input_cn <- rlang::arg_match(method_input_cn)
  humified_weighting <- rlang::arg_match(humified_weighting)
  polity_validity <- rlang::arg_match(polity_validity)
  block_years <- .cb_check_block_years(block_years)
  output_dir <- .cb_check_output_dir(output_dir)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_carbon_balance(),
      polity_validity
    ))
  }
  model <- rlang::arg_match(model)
  init <- rlang::arg_match(init)
  resolution <- rlang::arg_match(resolution)
  .cb_check_init_inputs(data, init)
  .cb_check_grazing_inputs(data, method_grazing)
  opts <- list(
    model = model,
    init = init,
    resolution = resolution,
    polity_validity = polity_validity,
    method_som_cn = method_som_cn,
    humified_weighting = humified_weighting,
    crop_groups = crop_groups,
    class_water = class_water,
    output_dir = output_dir,
    methods = list(
      basis = density_basis,
      grazing = method_grazing,
      input_cn = method_input_cn
    ),
    progress = .cb_show_progress()
  )
  # Record multi-method choices (`method_som_cn` stamps in `.cb_derive_son()`).
  opts$stamps <- list(
    method_soc = opts$model,
    method_soc_init = opts$init,
    method_class_water = opts$class_water,
    method_area_basis = density_basis,
    method_grazing = method_grazing,
    method_input_cn = opts$methods$input_cn,
    method_humified_weighting = opts$humified_weighting,
    method_crop_groups = opts$crop_groups$method %||% "none"
  )
  blocks <- .cb_block_plan(data, years, block_years)
  data <- .cb_span_inputs(data, years, opts)
  .cb_run_blocks(blocks, data, opts)
}

# -- The span, built one block of years at a time (whep#1287) -----------------
#
# Every stage between the reads and the output is keyed by year or steps one
# year at a time, so the span decomposes into blocks with one carried term:
#
# * The monthly climate and the land use are read per block. Both readers
#   scope their read to the years they are asked for and never look across
#   years (`.socd_build()` reduces each year's months on their own, and its
#   soil water is the per-cell-year `.wb_swc_topsoil()`, not the year-lagged
#   `.wb_swc_change()`), so reading a block returns exactly the block's rows
#   of a span read. `test_carbon_balance_blocks.R` re-proves that for the
#   climate driver build.
# * The carbon inputs are NOT read per block. `get_primary_production()` and
#   `get_wide_cbs()` return different rows for the same years depending on the
#   window asked for (whep#833, whep#834; R/build_cache.R), so they are read
#   once over the span, as one pass reads them, and sliced.
# * The class table joins on (cell, year) and the equilibrium is row-wise, so
#   a block's class rows are the span's rows of those years, in the same
#   order.
# * The march carries two tables from one year to the next -- `state` (the
#   transferred stock with the cell's coordinates) and `prev` (last year's
#   rate, input and area) -- and replaces both from each year's own rows. A
#   block starts from where the previous one left them, which is exactly what
#   one pass does at that year.
# * The tail is keyed by year: the input C:N joins on (cell, class, year), the
#   soil-nitrogen ratio is chosen per (cell, year, class kind), the stamps are
#   constants, the polity roll-up sums per (area, year) and the polity
#   validity resolves (area, year) pairs.
#
# Three terms belong to the span rather than to a year, and are kept there:
# the opening stock (taken from the first year marched, so only the first
# block with rows initialises; the year-less equilibrium-climate normal is read
# only then), the check that every cell carries every year (run across block
# boundaries by carrying the previous block's cells), and the warnings and
# messages that describe the span (gathered per block and raised once).
# Output ORDER is span-level too: one pass sorts cells by their string key and
# then by year, so the blocks are interleaved back into that order at the end.

# `block_years` is a count of years: a positive whole number, or `Inf` for the
# whole span in one block.
.cb_check_block_years <- function(block_years) {
  ok <- is.numeric(block_years) &&
    length(block_years) == 1L &&
    !is.na(block_years) &&
    block_years >= 1 &&
    (is.infinite(block_years) || block_years == round(block_years))
  if (!ok) {
    cli::cli_abort(
      c(
        "{.arg block_years} must be a positive whole number of years, or
         {.code Inf} for the whole span in one block.",
        i = "Got {.val {format(block_years)}}."
      ),
      class = "whep_bad_block_years"
    )
  }
  block_years
}

.cb_check_output_dir <- function(output_dir) {
  if (is.null(output_dir)) {
    return(NULL)
  }
  ok <- is.character(output_dir) &&
    length(output_dir) == 1L &&
    !is.na(output_dir) &&
    nzchar(output_dir)
  if (!ok) {
    cli::cli_abort(
      "{.arg output_dir} must be {.code NULL} or a single non-empty directory
       path.",
      class = "whep_bad_output_dir"
    )
  }
  output_dir
}

# The blocks, in order, each with the years it slices the supplied inputs to
# and the years its readers are scoped to. One block keeps both exactly as a
# single pass has them -- no slicing, and the readers scoped to `years` as the
# caller gave it -- so `block_years = Inf` is the single pass.
.cb_block_plan <- function(data, years, block_years) {
  span <- .cb_plan_years(data$land_use, years)
  if (is.null(span) || length(span) <= block_years) {
    return(list(list(index = 1L, years = NULL, read = years)))
  }
  starts <- seq.int(1L, length(span), by = block_years)
  purrr::imap(starts, function(start, i) {
    block <- span[start:min(start + block_years - 1L, length(span))]
    list(index = i, years = block, read = block)
  })
}

# The years the balance marches, known before anything is read: those of a
# supplied land use, or the `years` its reader is scoped to. NULL -- one
# block -- when neither says, and when a supplied land use carries a year
# outside `years`: a single pass scopes the climate read to `years` there, and
# a block of years outside it would have nothing to read.
.cb_plan_years <- function(land_use, years) {
  if (is.null(land_use)) {
    return(if (is.null(years)) NULL else sort(unique(as.integer(years))))
  }
  span <- sort(unique(as.integer(land_use$year)))
  if (length(span) == 0L || (!is.null(years) && !all(span %in% years))) {
    return(NULL)
  }
  span
}

# The inputs resolved once over the whole span. The carbon inputs, because a
# year-scoped read changes their rows (see above). The clay, when the caller
# supplied the climate, because it is then taken from the whole supplied
# table, exactly as a single pass takes it; a climate read per block brings its
# own clay, and every cell a block models has a climate row, and so a clay
# row, in that block.
.cb_span_inputs <- function(data, years, opts) {
  access_src <- .cb_access_sentinel(data)
  if (opts$progress) {
    cli::cli_progress_step("Reading the carbon inputs over the whole span")
  }
  c_inputs <- data$c_inputs %||%
    .cb_read_c_inputs(data, years, opts$crop_groups, opts$methods)
  access_src <- .cb_access_sentinel(access_src, c_inputs)
  data$c_inputs <- c_inputs
  data <- .cb_normalize_span_data(data)
  data$c_inputs <- .cb_trim_c_inputs(data$c_inputs)
  if (
    !is.null(data$climate) && !rlang::has_name(data$climate, "climate_modifier")
  ) {
    .cb_check_climate_months(
      .cb_scope_climate_cells(data$climate, data$land_use),
      c("lon", "lat", "polity_code", "year")
    )
  }
  if (is.null(data$land_use) || is.null(data$climate)) {
    data$.march_overlap <- .cb_overlap_polities(data$c_inputs)
    data$.march_cache <- new.env(parent = emptyenv())
  }
  if (is.null(data$clay) && !is.null(data$climate)) {
    data$clay <- .cb_clay_from_climate(data$climate) %||% .cb_read_clay()
  }
  if (opts$init == "hwsd" && is.null(data$initial_soc)) {
    data$initial_soc <- .cb_read_hwsd_soc()
  }
  if (opts$init %in% c("hwsd", "supplied")) {
    label <- if (opts$init == "hwsd") "HWSD topsoil SOC" else "data$initial_soc"
    data$initial_soc <- .cb_validate_initial_soc(data$initial_soc, label)
  }
  data$.access_src <- .cb_access_sentinel(
    access_src,
    data$clay,
    data$initial_soc
  )
  if (opts$progress) {
    cli::cli_progress_done()
  }
  data
}

.cb_select_cols <- function(tbl, cols) {
  tibble::new_tibble(.subset(tbl, cols), nrow = nrow(tbl)) |>
    whep_carry_access(tbl)
}

.cb_dt_to_tibble <- function(dt, ...) {
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt)) |>
    whep_carry_access(dt, ...)
}

.cb_access_sentinel <- function(...) {
  marker <- whep_carry_access(tibble::tibble(), ...)
  if (identical(whep_data_access(marker), "restricted")) marker else NULL
}

.cb_scope_climate_cells <- function(climate, land_use) {
  if (
    !is.data.frame(climate) ||
      !is.data.frame(land_use) ||
      nrow(climate) == 0L ||
      !all(c("lon", "lat", "polity_code") %in% names(climate)) ||
      !all(c("lon", "lat", "polity_code") %in% names(land_use))
  ) {
    return(climate)
  }
  lu_ck <- unique(.cbp_cell_keys(
    land_use$lon,
    land_use$lat,
    land_use$polity_code
  ))
  cl_ck <- .cbp_cell_keys(climate$lon, climate$lat, climate$polity_code)
  keep <- cl_ck %in% lu_ck
  if (all(keep)) {
    return(climate)
  }
  whep_carry_access(vctrs::vec_slice(climate, keep), climate)
}

.cb_normalize_span_data <- function(data) {
  keys <- c("land_use", "c_inputs", "climate", "equilibrium_climate")
  present <- intersect(keys, names(data))
  for (nm in present) {
    tbl <- data[[nm]]
    if (is.data.frame(tbl)) {
      data[[nm]] <- .cb_to_polity_only(
        tbl,
        allow_static = nm == "equilibrium_climate"
      )
    }
  }
  data
}

# Boundary-1 single-table normaliser onto native `polity_code` (#1674).
# Resolves `(area_code, year)` via `.ensure_polity_key()` (or static `area_code`
# via `add_polity_code(..., year_column = NULL)` when `allow_static = TRUE`)
# and drops the legacy `area_code` column.
.cb_to_polity_only <- function(tbl, allow_static = FALSE) {
  if (!is.data.frame(tbl)) {
    return(tbl)
  }
  if (
    !rlang::has_name(tbl, "polity_code") &&
      !rlang::has_name(tbl, "reporting_polity_code") &&
      !rlang::has_name(tbl, "area_code")
  ) {
    return(tbl)
  }
  out <- if (
    .has_populated_polity_key(tbl, "polity_code") ||
      (nrow(tbl) == 0L && rlang::has_name(tbl, "polity_code"))
  ) {
    .validate_polity_key_vec(tbl$polity_code, "polity_code")
    tbl
  } else if (.has_populated_polity_key(tbl, "reporting_polity_code")) {
    .ensure_polity_key(tbl, year_col = NULL)
  } else if (rlang::has_name(tbl, "year")) {
    .ensure_polity_key(tbl)
  } else if (allow_static && rlang::has_name(tbl, "area_code")) {
    res <- tibble::as_tibble(tbl)
    if (nrow(res) == 0L) {
      res$polity_code <- character(0L)
    } else {
      u_ac <- unique(res$area_code)
      resolved <- add_polity_code(
        tibble::tibble(..whep_area = u_ac),
        code_column = "..whep_area",
        year_column = NULL,
        polity_code_column = "polity_code"
      )
      res$polity_code <- resolved$polity_code[match(res$area_code, u_ac)]
    }
    res
  } else {
    .ensure_polity_key(tbl, year_col = NULL)
  }
  dplyr::select(out, -dplyr::any_of("area_code")) |>
    whep_carry_access(tbl)
}

.cb_trim_c_inputs <- function(c_inputs) {
  if (is.null(c_inputs)) {
    return(NULL)
  }
  keep <- intersect(
    c(
      "lon",
      "lat",
      "polity_code",
      "reporting_polity_code",
      "year",
      "land_use",
      "c_input_mgc_ha_yr",
      "humified_fraction",
      "group_area_ha",
      "input_cn"
    ),
    names(c_inputs)
  )
  .cb_select_cols(c_inputs, keep)
}

.cb_run_blocks <- function(blocks, data, opts) {
  log <- .cb_report_log()
  on.exit(.cb_emit_reports(log), add = TRUE)
  if (!is.null(opts$output_dir)) {
    dir.create(opts$output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  access_src <- .cb_access_sentinel(data, data$.access_src)
  slices <- .cb_partition_span_data(data, blocks)
  data <- slices$data
  block_env <- slices$env

  run <- list(
    state = NULL,
    prev = NULL,
    carry = NULL,
    parts = list(),
    files = list(),
    access_src = access_src
  )
  for (block in blocks) {
    run <- .cb_run_block(run, block, data, block_env, opts, log)
  }
  rm(data, block_env, slices)
  .cb_check_blocks_marched(run)
  if (!is.null(opts$output_dir)) {
    return(unlist(run$files, use.names = FALSE))
  }
  access_src <- run$access_src
  store <- new.env(parent = emptyenv())
  store$parts <- run$parts
  rm(run)
  .cb_assemble(store, opts$resolution) |>
    whep_carry_access(access_src)
}

.cb_partition_span_data <- function(data, blocks) {
  env <- new.env(parent = emptyenv())
  if (length(blocks) <= 1L) {
    return(list(data = data, env = env))
  }
  for (nm in c("c_inputs", "land_use", "climate")) {
    tbl <- data[[nm]]
    if (is.null(tbl) || !rlang::has_name(tbl, "year")) {
      next
    }
    by_yr <- split(seq_len(nrow(tbl)), tbl$year)
    slot <- new.env(parent = emptyenv())
    for (block in blocks) {
      idx <- unlist(by_yr[as.character(block$years)], use.names = FALSE)
      sliced <- if (length(idx) == 0L) {
        vctrs::vec_slice(tbl, integer(0L))
      } else {
        vctrs::vec_slice(tbl, sort.int(idx))
      }
      slot[[as.character(block$index)]] <- whep_carry_access(sliced, tbl)
    }
    env[[nm]] <- slot
    data[[nm]] <- NULL
  }
  list(data = data, env = env)
}

# A span with no class rows at all marches nothing, and the single pass fails
# on it inside `.cb_march()` with a data.table error about missing columns;
# say what happened instead.
.cb_check_blocks_marched <- function(run) {
  if (length(run$parts) > 0L || length(run$files) > 0L) {
    return(invisible(run))
  }
  cli::cli_abort(
    c(
      "No land-use class survived to the soil-carbon march.",
      i = "Every class row of the span was dropped, or the inputs carry none;
           the warnings raised with this error say which."
    ),
    class = "whep_empty_carbon_march"
  )
}

# One block: read, build the class table, march from the carried state, run
# the tail. The inputs are released as soon as the class table is built and
# the opening stock (first block only) is taken from them, and the block's
# garbage is collected before the next block reads, because a read is where a
# block peaks.
.cb_run_block <- function(run, block, data, block_env, opts, log) {
  .cb_block_step(opts, block, "Reading land use and climate")
  inputs <- .cb_capture(.cb_block_inputs(data, block_env, block, opts))
  .cb_log_reports(log, "inputs", inputs$reports, block)
  run$access_src <- .cb_access_sentinel(run$access_src, inputs$value)
  .cb_block_step(opts, block, "Building the class table")
  built <- .cb_capture(
    .cb_block_classes(
      inputs$value,
      opts$model,
      humified_weighting = opts$humified_weighting
    )
  )
  .cb_log_reports(log, "classes", built$reports, block)
  inputs$value$climate <- NULL
  inputs$value$land_use <- NULL
  inputs$value$c_inputs <- NULL
  if (nrow(built$value$classes) > 0L) {
    .cb_block_step(opts, block, "Marching soil carbon")
    run <- .cb_march_into(run, built$value$classes, inputs$value, opts)
    inputs <- NULL
    if (
      rlang::has_name(run$rows, "input_cn") ||
        !rlang::has_name(built$value$classes, "input_cn")
    ) {
      built$value$classes <- NULL
    }
    tail <- .cb_capture(.cb_block_tail(run$rows, built$value, opts))
    .cb_log_reports(log, "tail", tail$reports, block)
    run$rows <- NULL
    if (!is.null(opts$output_dir)) {
      path <- .cb_write_block(tail$value, opts$output_dir, block$index)
      run$files <- c(run$files, list(path))
    } else {
      run$parts <- c(run$parts, list(tail$value))
    }
    tail <- NULL
  }
  if (opts$progress) {
    cli::cli_progress_done()
  }
  rm(inputs, built)
  .collect_garbage()
  run
}

.cb_write_block <- function(tbl, output_dir, index) {
  drop <- intersect(c(".cell_key", ".first_key"), names(tbl))
  if (length(drop) > 0L) {
    tbl <- .cb_select_cols(tbl, setdiff(names(tbl), drop))
  }
  path <- file.path(output_dir, sprintf("part_%03d.parquet", index))
  arrow::write_parquet(tbl, path)
  path
}

# The full collection after each block or pin release. It changes no value, only
# how much memory the next read starts from; it is its own function so that
# tests, which build spans of a few cells many times over, can mock it away.
.collect_garbage <- function() {
  invisible(gc(full = TRUE))
}

.cb_block_step <- function(opts, block, what) {
  if (!opts$progress) {
    return(invisible(NULL))
  }
  years <- if (is.null(block$years)) "the span" else range(block$years)
  cli::cli_progress_step("{what}: {paste(unique(years), collapse = '-')}")
}

# One block's inputs: the year-keyed inputs cut to the block's years, and the
# readers scoped to them. The cover layers and the equilibrium-climate normal
# pass through whole: the covers are joined on (cell, year), so rows of other
# years match nothing, and the normal has no year at all.
.cb_block_inputs <- function(data, block_env, block, opts) {
  d <- .cb_resolve_inputs(
    .cb_block_data(data, block_env, block),
    block$read,
    opts$crop_groups,
    opts$methods
  )
  d$class_water <- opts$class_water
  d
}

.cb_block_data <- function(data, block_env, block) {
  bkey <- as.character(block$index)
  for (nm in c("c_inputs", "land_use", "climate")) {
    slot <- block_env[[nm]]
    if (!is.null(slot) && exists(bkey, envir = slot, inherits = FALSE)) {
      data[[nm]] <- slot[[bkey]]
      rm(list = bkey, envir = slot)
    } else {
      data[[nm]] <- .cb_slice_years(data[[nm]], block$years)
    }
  }
  data
}

# Rows of `x` in `years`, in their original order. A table with no year, or a
# block that keeps every row, is returned as it is.
.cb_slice_years <- function(x, years) {
  if (is.null(x) || is.null(years) || !rlang::has_name(x, "year")) {
    return(x)
  }
  keep <- x$year %in% years
  if (all(keep)) {
    return(x)
  }
  whep_carry_access(vctrs::vec_slice(x, keep), x)
}

.cb_block_classes <- function(d, model, humified_weighting = "area") {
  classes <- .cb_class_table(
    d,
    model,
    humified_weighting = humified_weighting
  )
  # Read before the first dplyr verb: the coverage and march-rekey records ride
  # on attributes, which `.cb_attach_equilibrium()` would drop (whep#1166).
  coverage <- .cb_take_land_coverage(classes)
  rekey_map <- attr(classes, "whep_march_rekey")
  list(
    classes = .cb_attach_equilibrium(classes, model),
    coverage = coverage,
    rekey_map = rekey_map
  )
}

# Check the block's lattice against the blocks before it, open the pools if
# this is the first block with rows, march, and keep what the next block
# needs. The rows keep their cell key, which the tail carries through and the
# assembly sorts on.
.cb_march_into <- function(run, classes, d, opts) {
  .cb_check_march_years(classes, run$carry)
  if (is.null(run$state)) {
    if (opts$progress) {
      cli::cli_progress_step("Initialising soil-carbon pools")
    }
    opening <- .cb_initialise(classes, opts$model, d, opts$init)
    run$state <- .cb_march_state(opening)
  }
  step <- .cb_march_block(classes, run$state, run$prev)
  run$state <- step$state
  run$prev <- step$prev
  # What the next block's lattice check needs from this one: its cells and its
  # last year. A complete block carries every one of its cells in every one of
  # its years, so its cells are the span's cells.
  run$carry <- list(
    cells = dplyr::distinct(
      .cb_select_cols(classes, c("lon", "lat", "polity_code"))
    ),
    year = max(classes$year)
  )
  run$rows <- .cb_march_sort(step$rows, keep_key = TRUE)
  run
}

# The tail on one block's marched rows. At polity resolution the first cell
# key of each (area, year) in the block rides along, because the single pass
# orders its polity rows by where each (area, year) first appears in its
# cell-sorted march, and that is the block's first appearance too.
.cb_block_tail <- function(marched, built, opts) {
  out <- marched |>
    .cb_attach_input_cn(built$classes) |>
    .cb_derive_son(opts$method_som_cn)
  n_out <- nrow(out)
  for (nm in names(opts$stamps)) {
    out[[nm]] <- rep(opts$stamps[[nm]], n_out)
  }
  if (!is.null(built$rekey_map)) {
    out <- .cb_restore_year_polity(out, built$rekey_map)
  }
  firsts <- .cb_polity_firsts(out, opts$resolution)
  out <- .cb_finalise(out, opts$resolution, built$coverage)
  if (!is.null(opts$polity_validity)) {
    out <- .apply_polity_validity(out, opts$polity_validity, attach_flag = TRUE)
  }
  if (is.null(firsts)) {
    return(out)
  }
  dplyr::left_join(out, firsts, by = c("polity_code", "year"))
}

.cb_polity_firsts <- function(marched, resolution) {
  if (resolution != "polity") {
    return(NULL)
  }
  first <- vctrs::vec_unique_loc(
    .cb_select_cols(marched, c("polity_code", "year"))
  )
  tibble::tibble(
    year = marched$year[first],
    .first_key = marched$.cell_key[first],
    polity_code = marched$polity_code[first]
  )
}

# Bind the blocks and restore the single pass's order: cells by their string
# key, then year, then class at grid; (area, year) by first appearance in that
# order at polity. `setorderv()` sorts strings in C-locale order, as the
# march's own `setorder()` does, and is stable, so rows that tie keep the
# order their year's march produced.
.cb_assemble <- function(store, resolution) {
  key <- if (resolution == "grid") {
    c(".cell_key", "year", "land_use")
  } else {
    c(".first_key", "year")
  }
  out <- .cb_bind_parts(store)
  data.table::setDT(out)
  data.table::setorderv(out, key)
  out[, (key[[1L]]) := NULL]
  .cb_dt_to_tibble(out)
}

# Column by column, releasing each block's copy of a column once it is bound,
# so the peak is the output plus one column rather than twice the output.
.cb_bind_parts <- function(store) {
  cols <- names(store$parts[[1L]])
  same <- purrr::map_lgl(store$parts, \(p) identical(names(p), cols))
  if (!all(same)) {
    cli::cli_abort("The soil-carbon blocks returned different columns.")
  }
  store$parts <- lapply(store$parts, unclass)
  out <- lapply(cols, function(col) {
    bound <- vctrs::vec_c(!!!lapply(store$parts, `[[`, col))
    store$parts <- lapply(store$parts, `[[<-`, col, NULL)
    bound
  })
  names(out) <- cols
  out
}

# -- Warnings and messages that describe the span -----------------------------
#
# The class table and the tail report on what they drop or fill: land without
# a climate driver, land on a zero-filled input, grouped inputs that draw no
# area, polities with no modelled land, rows labelled with an anachronistic
# polity. Each report is a sum over the span, so a block raising its own would
# report its own years only, once per block. Each is therefore raised through
# a condition of class `whep_report` that carries its summary; the block
# driver catches and silences them, combines each kind's summaries over the
# blocks, and raises the combined one when every block is done. Called on
# their own, the helpers raise as they always did. A report with nothing to
# say still signals its summary (silently), because some combined figures --
# a polity's whole land, against which its lost share is reported -- need
# every block's share, not only the blocks that lost land.

# Run `expr`, catching and silencing the `whep_report` conditions it raises.
.cb_capture <- function(expr) {
  found <- list()
  value <- withCallingHandlers(
    expr,
    whep_report = function(cnd) {
      found[[length(found) + 1L]] <<- list(
        kind = cnd$report_kind,
        summary = cnd$report_summary,
        cnd = cnd
      )
      rlang::cnd_muffle(cnd)
    }
  )
  list(value = value, reports = found)
}

# The reports gathered so far, phase by phase. An environment, so that what
# the finished blocks gathered survives a later block's abort.
.cb_report_log <- function() {
  log <- new.env(parent = emptyenv())
  log$inputs <- list()
  log$classes <- list()
  log$tail <- list()
  log
}

.cb_log_reports <- function(log, phase, reports, block) {
  stamped <- lapply(reports, \(r) c(r, block = block$index))
  log[[phase]] <- c(log[[phase]], stamped)
  invisible(log)
}

# A report with nothing to say, signalled so a block driver can still count it.
.cb_signal_report <- function(kind, summary) {
  rlang::signal(
    "",
    class = "whep_report",
    report_kind = kind,
    report_summary = summary
  )
  invisible(NULL)
}

# Each report kind: how to combine its per-block summaries, and how to raise
# one. Listed in the order a single pass raises them.
.cb_report_kinds <- function() {
  list(
    cb_undrawn_groups = list(
      combine = .cb_combine_undrawn,
      emit = .cb_emit_undrawn
    ),
    cb_zero_input = list(
      combine = .cb_combine_area_summaries,
      emit = .cb_emit_zero_input
    ),
    # Lost polities before the climate gap: `.cb_attach_land_coverage()`
    # measures the coverage, and warns, before it forces the dropped table.
    cb_lost_polities = list(
      combine = \(s) dplyr::bind_rows(s),
      emit = .cb_emit_lost_polities
    ),
    cb_climate_gap = list(
      combine = .cb_combine_climate_gap,
      emit = .cb_emit_climate_gap
    ),
    polity_validity = list(
      combine = .combine_polity_validity,
      emit = .emit_polity_validity
    )
  )
}

# Raise what the blocks gathered: phase by phase in the order a single pass
# reaches them, and within a phase kind by kind in the order it raises them.
# A kind raised more than once within one block's phase has several sources
# whose summaries cannot be told apart, so each is raised as it came rather
# than merged; and a kind this file does not know how to combine is re-raised
# as it came, never dropped.
.cb_emit_reports <- function(log) {
  kinds <- .cb_report_kinds()
  purrr::walk(c("inputs", "classes", "tail"), function(phase) {
    items <- log[[phase]]
    present <- unique(purrr::map_chr(items, "kind"))
    order <- c(intersect(names(kinds), present), setdiff(present, names(kinds)))
    purrr::walk(order, function(kind) {
      .cb_emit_kind(purrr::keep(items, \(x) x$kind == kind), kinds[[kind]])
    })
  })
  invisible(NULL)
}

.cb_emit_kind <- function(items, spec) {
  if (is.null(spec)) {
    purrr::walk(items, \(x) rlang::cnd_signal(x$cnd))
    return(invisible(NULL))
  }
  summaries <- purrr::map(items, "summary")
  if (anyDuplicated(purrr::map_int(items, "block")) > 0L) {
    purrr::walk(summaries, spec$emit)
    return(invisible(NULL))
  }
  spec$emit(spec$combine(summaries))
}

# -- Input resolution ---------------------------------------------------------

.cb_check_init_inputs <- function(data, init) {
  if (!init %in% c("hwsd", "supplied")) {
    return(invisible(NULL))
  }
  if (init == "supplied" && is.null(data$initial_soc)) {
    cli::cli_abort(
      c(
        "{.code init = \"supplied\"} requires {.field data$initial_soc}.",
        i = "Supply a tibble keyed by {.field (lon, lat)} or
             {.field (lon, lat, land_use)} with {.field stock_mgc_ha} or
             {.field soc_obs_mgc_ha} (Mg C per ha, 0-30 cm topsoil)."
      ),
      class = "whep_carbon_init_missing",
      call = rlang::caller_env()
    )
  }
  if (!is.null(data$initial_soc)) {
    .cb_validate_initial_soc(
      data$initial_soc,
      source_label = "data$initial_soc",
      call = rlang::caller_env()
    )
  }
  invisible(NULL)
}

# Issue whep#1120. The default `method_grazing = "whep"` needs two inputs
# that have no reader to fall back on, and a gridded balance always builds a
# grassland class, so whether the call can succeed is decidable from `data`
# before a single raster is touched. Until this check existed the requirement was only
# enforced by `build_grass_natural_carbon_inputs()`, four call levels down and
# behind the whole cropland chain: the refusal was correct but arrived after
# 5m37s of reads it then threw away. Nothing about WHICH calls are accepted
# changes -- only when the rejected ones find out.
#
# Scoped exactly as `@param method_grazing` documents the choice: the method is
# read only when the carbon inputs are built here, so a caller-supplied
# `data$c_inputs` (which may have been assembled under either method, or none)
# is left alone.
.cb_check_grazing_inputs <- function(data, method_grazing) {
  if (!is.null(data$c_inputs) || !identical(method_grazing, "whep")) {
    return(invisible(NULL))
  }
  missing <- .gn_missing_grazing_inputs(data)
  if (length(missing) > 0) {
    # Report it against `build_carbon_balance()`, the call the user made, not
    # against this private guard.
    .gn_abort_missing_grazing(missing, call = rlang::caller_env())
  }
  invisible(NULL)
}

.cb_resolve_inputs <- function(
  data,
  years = NULL,
  crop_groups = list(),
  methods = list(basis = "renormalised", grazing = "whep")
) {
  c_inputs <- data$c_inputs %||%
    .cb_read_c_inputs(data, years, crop_groups, methods)
  c_inputs <- .cb_to_polity_only(c_inputs)
  need_lu <- is.null(data$land_use)
  need_cl <- is.null(data$climate)
  lu_has_cg <- need_lu && "country_grid" %in% names(formals(.cb_read_land_use))
  cl_fmls <- if (need_cl) names(formals(.cb_read_climate)) else character(0L)
  cl_has_cg <- need_cl && "country_grid" %in% cl_fmls
  cl_has_cache <- need_cl && "cache" %in% cl_fmls
  overlap <- if (lu_has_cg || cl_has_cg) {
    data$.march_overlap %||% .cb_overlap_polities(c_inputs)
  }
  march_cg <- if (!is.null(overlap)) {
    .cb_march_country_grid(overlap, cache = data$.march_cache)
  }
  land_use <- data$land_use %||%
    if (!is.null(march_cg) && lu_has_cg) {
      .cb_read_land_use(years, country_grid = march_cg)
    } else {
      .cb_read_land_use(years)
    }
  climate <- data$climate %||%
    if (!is.null(march_cg) && cl_has_cg && cl_has_cache) {
      .cb_read_climate(
        years,
        country_grid = march_cg,
        cache = data$.march_cache
      )
    } else if (!is.null(march_cg) && cl_has_cg) {
      .cb_read_climate(years, country_grid = march_cg)
    } else if (cl_has_cache && !is.null(data$.march_cache)) {
      .cb_read_climate(years, cache = data$.march_cache)
    } else {
      .cb_read_climate(years)
    }
  # get_soc_climate_drivers() carries clay_pct in its own output, so a
  # turnkey (or clay_pct-bearing) climate table supplies the per-cell clay
  # directly; only fall back to the standalone HWSD clay reader when the
  # climate table lacks it (the precomputed climate_modifier path).
  clay <- data$clay %||% .cb_clay_from_climate(climate) %||% .cb_read_clay()
  eq_climate <- if (is.data.frame(data$equilibrium_climate)) {
    .cb_to_polity_only(data$equilibrium_climate, allow_static = TRUE)
  }
  list(
    c_inputs = c_inputs,
    land_use = .cb_to_polity_only(land_use),
    climate = .cb_to_polity_only(climate),
    clay = clay,
    natural_cover = data$natural_cover,
    cropland_cover = data$cropland_cover,
    equilibrium_climate = eq_climate,
    initial_soc = data$initial_soc
  )
}

# Reuse the per-cell clay_pct the climate-driver table already carries, so the
# clay driving the turnover model and the clay driving the RothC/HSOC modifier
# come from one source. Returns NULL when the climate table has no clay_pct
# (the precomputed climate_modifier path), letting the caller fall back to the
# standalone HWSD clay reader.
.cb_clay_from_climate <- function(climate) {
  if (!rlang::has_name(climate, "clay_pct")) {
    return(NULL)
  }
  climate |>
    dplyr::select("lon", "lat", "clay_pct") |>
    dplyr::distinct()
}

# Join land-use areas, carbon inputs, the per-cell-year (and, for the raw-driver
# path, per-land-use) climate modifier and clay into one per-cell, per-land-use,
# per-year class table; add the cell-year land-use fraction. A land-use class
# with no carbon-input row (e.g. LUH2 `urban`, for which the input builders emit
# nothing) is kept as a zero-carbon class (`c_input` and `humified_fraction`
# coalesced to 0) rather than dropped, so `frac` still sums to 1 across the cell
# and that class's area share dilutes rather than deflates the cell equilibrium
# SOC. The climate modifier is either the precomputed `climate_modifier` column
# (back-compat, one value per cell-year, land-use-independent) or one derived
# from the raw monthly drivers via the selected model's native climate function,
# reduced PER LAND USE so the RothC/HSOC plant-cover term differs between
# cropland (crop growth-stage curve) and grassland/natural (perennial cover);
# see `.cb_climate_modifier_table()`. A cell-year with no modifier at all (no
# climate coverage) is dropped with a warning by `.cb_drop_uncovered_climate()`.
# Both silences are now quantified in hectares: `.cb_report_zero_input()` says
# how much land marches on a zero-filled input, and the climate warning says
# how much land leaves the balance entirely (whep#1146).
.cb_shallow_dt <- function(x) {
  data.table::setDT(as.list(x))
}

.cb_dt_left_join <- function(lhs, rhs, by) {
  extra <- setdiff(names(rhs), by)
  if (length(extra) == 0L) {
    return(lhs)
  }
  idx <- rhs[lhs, on = by, which = TRUE, allow.cartesian = TRUE]
  if (length(idx) == nrow(lhs)) {
    for (col in extra) {
      data.table::set(lhs, j = col, value = rhs[[col]][idx])
    }
    return(lhs)
  }
  merge(lhs, rhs, by = by, all.x = TRUE, sort = FALSE)
}

.cb_check_unique_keys <- function(tbl, keys, label) {
  if (!is.data.frame(tbl) || nrow(tbl) == 0L || !all(keys %in% names(tbl))) {
    return(invisible(tbl))
  }
  dt <- .cb_shallow_dt(.cb_select_cols(tbl, keys))
  if (anyDuplicated(dt, by = keys) > 0L) {
    cli::cli_abort(
      c(
        "{.code {label}} contains duplicate key rows on
         {.field ({paste(keys, collapse = ', ')})}.",
        i = "Duplicate keys break mass conservation and join uniqueness."
      ),
      class = "whep_carbon_duplicate_keys"
    )
  }
  invisible(tbl)
}

.cb_check_land_use_areas <- function(land_use) {
  if (
    !is.data.frame(land_use) ||
      nrow(land_use) == 0L ||
      !rlang::has_name(land_use, "area_ha")
  ) {
    return(invisible(land_use))
  }
  a <- land_use$area_ha
  bad <- !is.numeric(a) || any(!is.finite(a) | a < 0)
  if (bad) {
    n_bad <- if (is.numeric(a)) {
      sum(!is.finite(a) | a < 0)
    } else {
      nrow(land_use)
    }
    cli::cli_abort(
      "{.code data$land_use} {.field area_ha} has {n_bad} missing,
       non-finite, or negative value{?s}.",
      class = "whep_carbon_invalid_input"
    )
  }
  invisible(land_use)
}

.cb_safe_frac <- function(x) {
  tot <- sum(x)
  if (tot > 0) x / tot else rep(0, length(x))
}

.cb_class_table <- function(d, model, humified_weighting = "area") {
  clay <- d$clay
  .cb_check_land_use_areas(d$land_use)
  key5 <- c("lon", "lat", "polity_code", "year", "land_use")
  .cb_check_unique_keys(d$land_use, key5, "data$land_use")
  .cb_check_unique_keys(d$c_inputs, key5, "data$c_inputs")
  .cb_check_unique_keys(clay, c("lon", "lat"), "data$clay")
  aligned <- .cb_align_c_inputs_to_march(
    d$c_inputs,
    d$land_use,
    humified_weighting = humified_weighting
  )
  c_inputs <- aligned$c_inputs
  base_dt <- .cb_shallow_dt(.cb_split_cropland_groups(d$land_use, c_inputs))
  base_dt[,
    frac := .cb_safe_frac(area_ha),
    by = c("lon", "lat", "polity_code", "year")
  ]
  base_dt <- .cb_dt_left_join(
    base_dt,
    .cb_shallow_dt(c_inputs),
    c("lon", "lat", "polity_code", "year", "land_use")
  )
  .cb_report_zero_input(base_dt)
  for (col in c("c_input_mgc_ha_yr", "humified_fraction")) {
    val <- if (rlang::has_name(base_dt, col)) {
      data.table::fcoalesce(base_dt[[col]], 0)
    } else {
      rep(0, nrow(base_dt))
    }
    data.table::set(base_dt, j = col, value = val)
  }
  modifiers <- .cb_climate_modifier_table(
    .cb_scope_climate_cells(d$climate, base_dt),
    clay,
    model,
    base_dt$land_use,
    d$natural_cover,
    d$cropland_cover,
    class_water = .cb_class_water_spec(d$class_water, base_dt),
    expand = FALSE
  )
  base_dt <- .cb_shallow_dt(.cb_join_modifier(base_dt, modifiers))
  base_dt <- .cb_dt_left_join(base_dt, .cb_shallow_dt(clay), c("lon", "lat"))
  joined <- .cb_dt_to_tibble(base_dt)
  out <- joined |>
    .cb_drop_uncovered_climate() |>
    .cb_attach_land_coverage(joined, rekey_map = aligned$rekey_map)
  if (!is.null(aligned$rekey_map)) {
    attr(out, "whep_march_rekey") <- aligned$rekey_map
  }
  whep_carry_access(
    out,
    d$land_use,
    d$c_inputs,
    d$climate,
    clay,
    d$natural_cover,
    d$cropland_cover
  )
}

# -- Year-aware c_inputs <-> fixed march grid alignment (whep#1812) -----------

.cb_lu_class_key <- function(lu) {
  u <- unique(as.character(lu))
  f <- ifelse(.soc_is_cropland(u), "cropland", u)
  f[match(as.character(lu), u)]
}

# Map year-aware `c_inputs` (e.g. `F228-1945-1991` in 1990 -> `RUS-1991-2014`
# in 1992) onto `land_use`'s fixed march grid `(lon, lat, march_polity_code)`
# before the continuous SOC march, conserving 100% of C mass, humified C, N
# (input_cn), and crop-group area per physical cell. Fixed-grid inputs where
# every cell already matches `land_use` take the fast no-op path.
.cb_align_c_inputs_to_march <- function(
  c_inputs,
  land_use,
  humified_weighting = c("area", "c_mass")
) {
  humified_weighting <- rlang::arg_match(humified_weighting)
  if (
    !is.data.frame(c_inputs) ||
      !is.data.frame(land_use) ||
      nrow(c_inputs) == 0L ||
      nrow(land_use) == 0L ||
      !all(
        c("lon", "lat", "polity_code", "year", "land_use") %in% names(c_inputs)
      ) ||
      !all(
        c("lon", "lat", "polity_code", "year", "land_use", "area_ha") %in%
          names(land_use)
      )
  ) {
    return(list(c_inputs = c_inputs, rekey_map = NULL))
  }
  ci_ck <- .cb_lu_class_key(c_inputs$land_use)
  lu_ck <- .cb_lu_class_key(land_use$land_use)
  lu_dt <- data.table::data.table(
    lon = land_use$lon,
    lat = land_use$lat,
    polity_code = as.character(land_use$polity_code),
    year = as.integer(land_use$year),
    class_key = lu_ck,
    area_ha = as.numeric(land_use$area_ha)
  )
  lu_u <- unique(
    lu_dt[, c("lon", "lat", "polity_code", "year", "class_key"), with = FALSE]
  )
  ci_key <- data.table::data.table(
    lon = c_inputs$lon,
    lat = c_inputs$lat,
    polity_code = as.character(c_inputs$polity_code),
    year = as.integer(c_inputs$year),
    class_key = ci_ck
  )
  m_idx <- lu_u[
    ci_key,
    on = c("lon", "lat", "polity_code", "year", "class_key"),
    which = TRUE
  ]
  is_matched <- !is.na(m_idx)
  if (all(is_matched)) {
    return(list(c_inputs = c_inputs, rekey_map = NULL))
  }

  ci_matched <- vctrs::vec_slice(c_inputs, is_matched)
  ci_unmatched <- vctrs::vec_slice(c_inputs, !is_matched)
  ci_unmatched$.cb_ck <- ci_ck[!is_matched]

  matched_keys <- unique(ci_key[is_matched])
  unmatched_cells <- unique(
    ci_key[!is_matched, c("lon", "lat", "year", "class_key"), with = FALSE]
  )
  t_sub <- lu_dt[
    unmatched_cells,
    on = c("lon", "lat", "year", "class_key"),
    nomatch = NULL
  ]
  if (nrow(matched_keys) > 0L) {
    t_sub <- t_sub[
      !matched_keys,
      on = c("lon", "lat", "polity_code", "year", "class_key")
    ]
  }
  if (nrow(t_sub) == 0L) {
    return(list(c_inputs = c_inputs, rekey_map = NULL))
  }
  targets <- t_sub[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat", "polity_code", "year", "class_key"),
    .SDcols = "area_ha"
  ]
  data.table::setnames(targets, "area_ha", "target_ha")

  # Stage 2: 1-to-1 same-polity-family match on border cells with >= 2
  # unmatched input polities (e.g. RUS-1991-2014 & UKR-1991-2014 -> RUS-2014-2025
  # & UKR-2014-2025) so neighboring states never smear across a border cell.
  fam_res <- .cb_align_family_stage(ci_unmatched, targets)
  ci_fam <- fam_res$mapped
  ci_rem <- fam_res$rem_inputs
  targets_rem <- fam_res$rem_targets
  rekey_parts <- list(fam_res$rekey)

  # Stage 3: map remaining unmatched inputs onto remaining unmatched targets
  # on the same physical cell (1-to-many federation splits and many-to-1 merges).
  pool_res <- .cb_align_pool_stage(
    ci_rem,
    targets_rem,
    names(c_inputs),
    humified_weighting = humified_weighting
  )
  rekey_parts[[2L]] <- pool_res$rekey

  aligned_parts <- purrr::compact(list(
    ci_matched,
    ci_fam,
    pool_res$mapped,
    pool_res$unplaced
  ))
  ci_out <- dplyr::bind_rows(aligned_parts)
  ci_out <- .cb_select_cols(ci_out, names(c_inputs))
  rekey_nonempty <- purrr::compact(rekey_parts)
  rekey_raw <- if (length(rekey_nonempty) == 0L) {
    NULL
  } else {
    data.table::rbindlist(rekey_nonempty, use.names = TRUE) |>
      .cb_prune_noncrop_rekey(ci_matched)
  }
  rekey_map <- .cb_build_rekey_map(rekey_raw)
  list(c_inputs = tibble::as_tibble(ci_out), rekey_map = rekey_map)
}

# Resolve which overlap-layer polities (e.g. MAR-XESH, ISR-RA, CYP-RA) are
# active in `c_inputs` at the fixed march reference year, including pre-split
# historical predecessors of contained subnational footprints.
.cb_overlap_polities <- function(c_inputs, ref_year = .carbon_support_year()) {
  if (
    !is.data.frame(c_inputs) ||
      nrow(c_inputs) == 0L ||
      !rlang::has_name(c_inputs, "polity_code")
  ) {
    return(NULL)
  }
  codes <- unique(as.character(c_inputs$polity_code))
  codes <- codes[!is.na(codes) & nzchar(trimws(codes))]
  if (length(codes) == 0L) {
    return(NULL)
  }
  ref_yr <- as.integer(ref_year)
  pol <- .polities_attr_table()
  ov_pol <- pol[
    pol$polity_type %in%
      c("aggregate", "subnational") &
      !is.na(pol$start_year) &
      !is.na(pol$end_year) &
      pol$start_year <= ref_yr &
      (ref_yr < pol$end_year |
        (ref_yr == pol$end_year & pol$end_year == 2025L)),
    c("polity_code", "predecessor"),
    drop = FALSE
  ]
  if (nrow(ov_pol) == 0L) {
    return(NULL)
  }
  direct <- intersect(codes, ov_pol$polity_code)
  pc <- whep::polity_containment
  mem_ref <- unique(pc$member_code[
    pc$start_year <= ref_yr & ref_yr < pc$end_year
  ])
  ended <- pol$polity_code[
    pol$polity_code %in% codes & !is.na(pol$end_year) & pol$end_year <= ref_yr
  ]
  bridged <- character(0L)
  if (length(ended) > 0L) {
    sub_ov <- ov_pol[
      ov_pol$polity_code %in%
        mem_ref &
        !is.na(ov_pol$predecessor) &
        nzchar(ov_pol$predecessor),
      ,
      drop = FALSE
    ]
    if (nrow(sub_ov) > 0L) {
      preds <- stringr::str_split(sub_ov$predecessor, ";")
      hit <- vapply(
        preds,
        function(p) any(stringr::str_trim(p) %in% ended),
        logical(1L)
      )
      bridged <- unique(as.character(sub_ov$polity_code[hit]))
    }
  }
  out <- unique(c(direct, bridged))
  if (length(out) == 0L) NULL else out
}

# Build and cache the fixed-snapshot march support with active overlap polities
# replacing their gross partition containers.
.cb_march_country_grid <- function(overlap_polities, cache = NULL) {
  if (
    !is.null(cache) && exists("country_grid", envir = cache, inherits = FALSE)
  ) {
    return(cache$country_grid)
  }
  cg <- .carbon_cell_support(
    geographic_key = "polity",
    overlap_polities = overlap_polities
  ) |>
    dplyr::select(-dplyr::any_of("year"))
  if (!is.null(cache)) {
    cache$country_grid <- cg
  }
  cg
}

# Drop non-cropland rekey rows (e.g. static-snapshot grass/natural MAR-1979 ->
# MAR-XESH) whenever (march_polity_code, year) already has a single unambiguous
# cropland polity, so static container labels never revert an active footprint.
.cb_prune_noncrop_rekey <- function(rekey_raw, ci_matched) {
  if (!is.data.frame(rekey_raw) || nrow(rekey_raw) == 0L) {
    return(rekey_raw)
  }
  rk_dt <- .cb_shallow_dt(rekey_raw)
  is_crop_rk <- rk_dt[["class_key"]] == "cropland"
  if (all(is_crop_rk)) {
    return(rekey_raw)
  }
  parts <- list()
  if (is.data.frame(ci_matched) && nrow(ci_matched) > 0L) {
    ck <- .cb_lu_class_key(ci_matched$land_use)
    hit_c <- ck == "cropland"
    if (any(hit_c)) {
      pol_c <- as.character(ci_matched$polity_code[hit_c])
      parts[[length(parts) + 1L]] <- unique(data.table::data.table(
        march_polity_code = pol_c,
        year = as.integer(ci_matched$year[hit_c]),
        crop_polity = pol_c
      ))
    }
  }
  if (any(is_crop_rk)) {
    ac <- unique(data.table::data.table(
      march_polity_code = as.character(rk_dt[["march_polity_code"]][
        is_crop_rk
      ]),
      year = as.integer(rk_dt[["year"]][is_crop_rk]),
      crop_polity = as.character(rk_dt[["year_polity_code"]][is_crop_rk])
    ))
    parts[[length(parts) + 1L]] <- ac
  }
  if (length(parts) == 0L) {
    return(rekey_raw)
  }
  crop_pols <- unique(data.table::rbindlist(parts, use.names = TRUE))
  if (nrow(crop_pols) == 0L) {
    return(rekey_raw)
  }
  by_my <- c("march_polity_code", "year")
  keep_u <- !duplicated(crop_pols, by = by_my) &
    !duplicated(crop_pols, by = by_my, fromLast = TRUE)
  unique_crop <- crop_pols[keep_u]
  if (nrow(unique_crop) == 0L) {
    return(rekey_raw)
  }
  rk_my <- data.table::data.table(
    march_polity_code = as.character(rk_dt[["march_polity_code"]]),
    year = as.integer(rk_dt[["year"]])
  )
  idx <- unique_crop[rk_my, on = c("march_polity_code", "year"), which = TRUE]
  cp_v <- unique_crop[["crop_polity"]][idx]
  drop <- !is_crop_rk & !is.na(cp_v) & rk_dt[["year_polity_code"]] != cp_v
  if (!any(drop)) {
    return(rekey_raw)
  }
  vctrs::vec_slice(rekey_raw, !drop)
}

.cbp_polity_family <- function(codes) {
  if (length(codes) == 0L) {
    return(character(0L))
  }
  u <- unique(codes)
  f <- .polity_family(u)
  f[match(codes, u)]
}

.cb_align_family_stage <- function(ci_unmatched, targets) {
  u_in <- unique(data.table::data.table(
    lon = ci_unmatched$lon,
    lat = ci_unmatched$lat,
    year = as.integer(ci_unmatched$year),
    class_key = ci_unmatched$.cb_ck,
    year_polity_code = as.character(ci_unmatched$polity_code)
  ))
  u_cnt <- u_in[,
    list(.n_pol = .N),
    by = c("lon", "lat", "year", "class_key")
  ]
  multi <- u_cnt[
    u_cnt[[".n_pol"]] >= 2L,
    c("lon", "lat", "year", "class_key"),
    with = FALSE
  ]
  if (nrow(multi) == 0L) {
    return(list(
      mapped = NULL,
      rem_inputs = ci_unmatched,
      rem_targets = targets,
      rekey = NULL
    ))
  }
  in_fams <- u_in[
    multi,
    on = c("lon", "lat", "year", "class_key"),
    nomatch = NULL
  ]
  data.table::set(
    in_fams,
    j = ".fam",
    value = .cbp_polity_family(in_fams[["year_polity_code"]])
  )
  by_fam <- c("lon", "lat", "year", "class_key", ".fam")
  in_fams <- in_fams[
    !duplicated(in_fams, by = by_fam) &
      !duplicated(in_fams, by = by_fam, fromLast = TRUE)
  ]

  t_dt <- .cb_shallow_dt(targets)
  tgt_fams <- data.table::data.table(
    lon = t_dt[["lon"]],
    lat = t_dt[["lat"]],
    year = as.integer(t_dt[["year"]]),
    class_key = t_dt[["class_key"]],
    march_polity_code = as.character(t_dt[["polity_code"]])
  )
  data.table::set(
    tgt_fams,
    j = ".fam",
    value = .cbp_polity_family(tgt_fams[["march_polity_code"]])
  )
  tgt_fams <- tgt_fams[
    !duplicated(tgt_fams, by = by_fam) &
      !duplicated(tgt_fams, by = by_fam, fromLast = TRUE)
  ]

  pairs <- merge(
    in_fams,
    tgt_fams,
    by = c("lon", "lat", "year", "class_key", ".fam"),
    sort = FALSE
  )
  if (nrow(pairs) == 0L) {
    return(list(
      mapped = NULL,
      rem_inputs = ci_unmatched,
      rem_targets = targets,
      rekey = NULL
    ))
  }
  data.table::set(pairs, j = ".fam", value = NULL)

  ci_k <- data.table::data.table(
    lon = ci_unmatched$lon,
    lat = ci_unmatched$lat,
    year = as.integer(ci_unmatched$year),
    class_key = ci_unmatched$.cb_ck,
    year_polity_code = as.character(ci_unmatched$polity_code)
  )
  p_idx <- pairs[
    ci_k,
    on = c("lon", "lat", "year", "class_key", "year_polity_code"),
    which = TRUE
  ]
  hit <- !is.na(p_idx)
  mapped <- vctrs::vec_slice(ci_unmatched, hit)
  mapped$polity_code <- pairs[["march_polity_code"]][p_idx[hit]]
  mapped$.cb_ck <- NULL

  rem_inputs <- vctrs::vec_slice(ci_unmatched, !hit)
  p_tgt <- pairs[,
    c("lon", "lat", "year", "class_key", "march_polity_code"),
    with = FALSE
  ]
  data.table::setnames(p_tgt, "march_polity_code", "polity_code")
  rem_targets <- t_dt[
    !p_tgt,
    on = c("lon", "lat", "year", "class_key", "polity_code")
  ]
  data.table::set(pairs, j = "share", value = rep(1, nrow(pairs)))
  list(
    mapped = mapped,
    rem_inputs = rem_inputs,
    rem_targets = rem_targets,
    rekey = pairs
  )
}

.cb_align_pool_stage <- function(
  ci_rem,
  targets_rem,
  orig_cols,
  humified_weighting = c("area", "c_mass")
) {
  humified_weighting <- rlang::arg_match(humified_weighting)
  if (nrow(ci_rem) == 0L || nrow(targets_rem) == 0L) {
    unplaced <- if (nrow(ci_rem) > 0L) {
      u <- ci_rem
      u$.cb_ck <- NULL
      u
    }
    return(list(mapped = NULL, unplaced = unplaced, rekey = NULL))
  }
  t_dt <- .cb_shallow_dt(targets_rem)
  tgt_cells <- unique(
    t_dt[, c("lon", "lat", "year", "class_key"), with = FALSE]
  )
  ci_c4 <- data.table::data.table(
    lon = ci_rem$lon,
    lat = ci_rem$lat,
    year = as.integer(ci_rem$year),
    class_key = ci_rem$.cb_ck
  )
  has_tgt <- !is.na(
    tgt_cells[ci_c4, on = c("lon", "lat", "year", "class_key"), which = TRUE]
  )
  unplaced <- if (any(!has_tgt)) {
    u <- vctrs::vec_slice(ci_rem, !has_tgt)
    u$.cb_ck <- NULL
    u
  }
  if (!any(has_tgt)) {
    return(list(mapped = NULL, unplaced = unplaced, rekey = NULL))
  }
  hit_in <- vctrs::vec_slice(ci_rem, has_tgt)
  pool_in <- .cbp_pool_aggregate(
    hit_in,
    humified_weighting = humified_weighting
  )
  tgt_shares <- .cbp_pool_target_shares(t_dt)

  mapped <- tgt_shares[
    pool_in$pooled,
    on = c("lon", "lat", "year", "class_key"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (pool_in$has_ga) {
    data.table::set(
      mapped,
      j = "group_area_ha",
      value = mapped[["group_area_ha"]] * mapped[[".t_share"]]
    )
  }
  if (pool_in$has_rep) {
    data.table::set(
      mapped,
      j = "reporting_polity_code",
      value = mapped[["polity_code"]]
    )
  }
  miss_cols <- setdiff(orig_cols, names(mapped))
  for (col in miss_cols) {
    data.table::set(
      mapped,
      j = col,
      value = vctrs::vec_init(ci_rem[[col]], nrow(mapped))
    )
  }
  mapped <- .cb_dt_to_tibble(mapped[, orig_cols, with = FALSE])

  rk_tgt <- tgt_shares[,
    c("lon", "lat", "year", "class_key", "polity_code"),
    with = FALSE
  ]
  data.table::setnames(rk_tgt, "polity_code", "march_polity_code")
  rekey <- pool_in$in_shares[
    rk_tgt,
    on = c("lon", "lat", "year", "class_key"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  list(mapped = mapped, unplaced = unplaced, rekey = rekey)
}

# Single-pass GForce data.table aggregation for `.cb_align_pool_stage()`,
# skipping grouping on 1-row groups and collapsing multi-row groups in C.
.cbp_pool_aggregate <- function(hit_in, humified_weighting = "area") {
  n_hit <- nrow(hit_in)
  has_ga <- rlang::has_name(hit_in, "group_area_ha")
  has_cn <- rlang::has_name(hit_in, "input_cn")
  has_rep <- rlang::has_name(hit_in, "reporting_polity_code")

  w_raw <- if (has_ga) {
    data.table::fcoalesce(as.numeric(hit_in$group_area_ha), 0)
  } else {
    rep(1, n_hit)
  }
  c_in <- as.numeric(hit_in$c_input_mgc_ha_yr)
  hf <- as.numeric(hit_in$humified_fraction)
  ga_num <- if (has_ga) as.numeric(hit_in$group_area_ha) else NULL
  cn_num <- if (has_cn) as.numeric(hit_in$input_cn) else NULL
  h_dt <- data.table::data.table(
    lon = hit_in$lon,
    lat = hit_in$lat,
    year = as.integer(hit_in$year),
    class_key = hit_in$.cb_ck,
    land_use = hit_in$land_use,
    polity_code = as.character(hit_in$polity_code)
  )
  grp5 <- c("lon", "lat", "year", "class_key", "land_use")
  d1 <- duplicated(h_dt, by = grp5)
  has_dup <- any(d1)

  if (!has_dup) {
    w_vec <- data.table::fifelse(w_raw > 0, w_raw, 1)
    data.table::set(h_dt, j = ".w", value = w_vec)
    in_shares <- .cbp_pool_in_shares(h_dt)
    pooled <- .cbp_pool_single_rows(
      h_dt[, grp5, with = FALSE],
      c_in,
      hf,
      ga_num,
      cn_num,
      has_ga,
      has_cn,
      humified_weighting = humified_weighting
    )
    return(list(
      pooled = pooled,
      in_shares = in_shares,
      has_ga = has_ga,
      has_rep = has_rep
    ))
  }

  is_dup <- d1 | duplicated(h_dt, by = grp5, fromLast = TRUE)
  w_vec <- data.table::fifelse(w_raw > 0, w_raw, 1)
  dup_dt <- h_dt[is_dup]
  data.table::set(dup_dt, j = ".w_raw", value = w_raw[is_dup])
  w_sum_dt <- dup_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key", "land_use"),
    .SDcols = ".w_raw"
  ]
  w_idx <- w_sum_dt[
    dup_dt,
    on = c("lon", "lat", "year", "class_key", "land_use"),
    which = TRUE
  ]
  w_dup <- data.table::fifelse(
    w_sum_dt[[".w_raw"]][w_idx] > 0,
    w_raw[is_dup],
    1
  )
  w_vec[is_dup] <- w_dup
  data.table::set(h_dt, j = ".w", value = w_vec)
  in_shares <- .cbp_pool_in_shares(h_dt)

  pooled_dup <- .cbp_pool_multi_rows(
    dup_dt[, grp5, with = FALSE],
    w_dup,
    c_in[is_dup],
    hf[is_dup],
    if (has_ga) ga_num[is_dup] else NULL,
    if (has_cn) cn_num[is_dup] else NULL,
    has_ga,
    has_cn,
    humified_weighting = humified_weighting
  )
  if (all(is_dup)) {
    pooled <- pooled_dup
  } else {
    u_mask <- !is_dup
    pooled_u <- .cbp_pool_single_rows(
      h_dt[u_mask, grp5, with = FALSE],
      c_in[u_mask],
      hf[u_mask],
      if (has_ga) ga_num[u_mask] else NULL,
      if (has_cn) cn_num[u_mask] else NULL,
      has_ga,
      has_cn,
      humified_weighting = humified_weighting
    )
    pooled <- data.table::rbindlist(
      list(pooled_u, pooled_dup),
      use.names = TRUE
    )
  }
  list(
    pooled = pooled,
    in_shares = in_shares,
    has_ga = has_ga,
    has_rep = has_rep
  )
}

.cbp_pool_single_rows <- function(
  keys_dt,
  c_in,
  hf,
  ga_num,
  cn_num,
  has_ga,
  has_cn,
  humified_weighting = "area"
) {
  c_na <- is.na(c_in)
  c_new <- if (any(c_na)) {
    out_c <- c_in
    out_c[c_na] <- 0
    out_c
  } else {
    c_in
  }
  zero_na_hf <- if (identical(humified_weighting, "c_mass")) 0 else NaN
  hf_new <- if (anyNA(hf)) {
    pos_c <- !c_na & c_in > 0
    data.table::fifelse(
      pos_c,
      data.table::fifelse(is.na(hf), 0, hf),
      data.table::fifelse(is.na(hf), zero_na_hf, hf)
    )
  } else {
    hf
  }
  data.table::set(keys_dt, j = "c_input_mgc_ha_yr", value = c_new)
  data.table::set(keys_dt, j = "humified_fraction", value = hf_new)
  if (has_ga) {
    data.table::set(keys_dt, j = "group_area_ha", value = ga_num)
  }
  if (has_cn) {
    ok_cn <- .soc_cn_input_usable(cn_num) & is.finite(c_in) & c_in > 0
    cn_out <- rep(NA_real_, length(cn_num))
    if (any(ok_cn)) {
      cn_out[ok_cn] <- cn_num[ok_cn]
    }
    data.table::set(keys_dt, j = "input_cn", value = cn_out)
  }
  keys_dt
}

.cbp_pool_multi_rows <- function(
  work_dt,
  w_vec,
  c_in,
  hf,
  ga_num,
  cn_num,
  has_ga,
  has_cn,
  humified_weighting = "area"
) {
  grp5 <- c("lon", "lat", "year", "class_key", "land_use")
  cw <- c_in * w_vec
  hfw <- hf * w_vec
  use_cmass <- identical(humified_weighting, "c_mass")
  data.table::set(work_dt, j = ".w", value = w_vec)
  data.table::set(
    work_dt,
    j = ".cw",
    value = data.table::fifelse(is.na(cw), 0, cw)
  )
  data.table::set(
    work_dt,
    j = ".hfw",
    value = data.table::fifelse(is.na(hfw), 0, hfw)
  )
  data.table::set(
    work_dt,
    j = ".hf_v",
    value = data.table::fifelse(is.na(hf), 0, hf)
  )
  data.table::set(work_dt, j = ".hf_n", value = as.integer(!is.na(hf)))
  sd_cols <- c(".w", ".cw", ".hfw", ".hf_v", ".hf_n")
  if (use_cmass) {
    hcw <- hf * cw
    data.table::set(
      work_dt,
      j = ".hcw",
      value = data.table::fifelse(is.na(hcw), 0, hcw)
    )
    data.table::set(
      work_dt,
      j = ".w_hf",
      value = data.table::fifelse(is.na(hf), 0, w_vec)
    )
    sd_cols <- c(sd_cols, ".hcw", ".w_hf")
  }
  if (has_ga) {
    data.table::set(
      work_dt,
      j = ".ga_v",
      value = data.table::fifelse(is.na(ga_num), 0, ga_num)
    )
    data.table::set(work_dt, j = ".ga_n", value = as.integer(!is.na(ga_num)))
    sd_cols <- c(sd_cols, ".ga_v", ".ga_n")
  }
  if (has_cn) {
    ok_cn <- .soc_cn_input_usable(cn_num) & is.finite(c_in) & c_in > 0
    data.table::set(
      work_dt,
      j = ".c_n",
      value = data.table::fifelse(ok_cn, c_in * w_vec, 0)
    )
    data.table::set(
      work_dt,
      j = ".n_m",
      value = data.table::fifelse(ok_cn, c_in * w_vec / cn_num, 0)
    )
    sd_cols <- c(sd_cols, ".c_n", ".n_m")
  }
  agg <- work_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key", "land_use"),
    .SDcols = sd_cols
  ]
  c_mass <- agg[[".cw"]]
  w_sum <- agg[[".w"]]
  c_new <- data.table::fifelse(w_sum > 0, c_mass / w_sum, 0)
  hf_new <- if (use_cmass) {
    hf_area <- data.table::fifelse(
      agg[[".w_hf"]] > 0,
      agg[[".hfw"]] / agg[[".w_hf"]],
      0
    )
    data.table::fifelse(
      c_mass > 0,
      agg[[".hcw"]] / c_mass,
      hf_area
    )
  } else {
    hf_mean <- agg[[".hf_v"]] / agg[[".hf_n"]]
    data.table::fifelse(
      c_mass > 0,
      agg[[".hfw"]] * c_new / c_mass,
      hf_mean
    )
  }
  pooled <- agg[, grp5, with = FALSE]
  data.table::set(pooled, j = "c_input_mgc_ha_yr", value = c_new)
  data.table::set(pooled, j = "humified_fraction", value = hf_new)
  if (has_ga) {
    data.table::set(
      pooled,
      j = "group_area_ha",
      value = data.table::fifelse(agg[[".ga_n"]] > 0L, agg[[".ga_v"]], NA_real_)
    )
  }
  if (has_cn) {
    data.table::set(
      pooled,
      j = "input_cn",
      value = data.table::fifelse(
        agg[[".n_m"]] > 0,
        agg[[".c_n"]] / agg[[".n_m"]],
        NA_real_
      )
    )
  }
  pooled
}

.cbp_pool_in_shares <- function(h_dt) {
  u_pc <- unique(
    h_dt[, c("lon", "lat", "year", "class_key", "polity_code"), with = FALSE]
  )
  grp4 <- c("lon", "lat", "year", "class_key")
  if (anyDuplicated(u_pc, by = grp4) == 0L) {
    data.table::set(u_pc, j = "share", value = rep(1, nrow(u_pc)))
    data.table::setnames(u_pc, "polity_code", "year_polity_code")
    return(u_pc)
  }
  pol_w <- h_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key", "polity_code"),
    .SDcols = ".w"
  ]
  data.table::set(pol_w, j = ".one", value = rep(1L, nrow(pol_w)))
  pol_tot <- pol_w[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key"),
    .SDcols = c(".w", ".one")
  ]
  idx <- pol_tot[
    pol_w,
    on = c("lon", "lat", "year", "class_key"),
    which = TRUE
  ]
  tot_v <- pol_tot[[".w"]][idx]
  cnt_v <- pol_tot[[".one"]][idx]
  sh <- data.table::fifelse(tot_v > 0, pol_w[[".w"]] / tot_v, 1 / cnt_v)
  data.table::set(pol_w, j = "share", value = sh)
  data.table::set(pol_w, j = ".w", value = NULL)
  data.table::set(pol_w, j = ".one", value = NULL)
  data.table::setnames(pol_w, "polity_code", "year_polity_code")
  pol_w
}

.cbp_pool_target_shares <- function(t_dt) {
  t_w <- t_dt[,
    c("lon", "lat", "year", "class_key", "polity_code", "target_ha"),
    with = FALSE
  ]
  grp4 <- c("lon", "lat", "year", "class_key")
  d1 <- duplicated(t_w, by = grp4)
  if (!any(d1)) {
    data.table::set(t_w, j = ".t_share", value = rep(1, nrow(t_w)))
    return(t_w[,
      c("lon", "lat", "year", "class_key", "polity_code", ".t_share"),
      with = FALSE
    ])
  }
  is_dup <- d1 | duplicated(t_w, by = grp4, fromLast = TRUE)
  sh <- rep(1, nrow(t_w))
  sub <- t_w[is_dup]
  th <- as.numeric(sub[["target_ha"]])
  data.table::set(
    sub,
    j = ".th0",
    value = data.table::fifelse(is.na(th), 0, th)
  )
  data.table::set(sub, j = ".one", value = rep(1L, nrow(sub)))
  t_tot <- sub[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key"),
    .SDcols = c(".th0", ".one")
  ]
  ti <- t_tot[sub, on = c("lon", "lat", "year", "class_key"), which = TRUE]
  tot_ha <- t_tot[[".th0"]][ti]
  t_cnt <- t_tot[[".one"]][ti]
  sh[is_dup] <- data.table::fifelse(tot_ha > 0, th / tot_ha, 1 / t_cnt)
  data.table::set(t_w, j = ".t_share", value = sh)
  t_w[,
    c("lon", "lat", "year", "class_key", "polity_code", ".t_share"),
    with = FALSE
  ]
}

.cb_build_rekey_map <- function(rekey_raw) {
  if (!is.data.frame(rekey_raw) || nrow(rekey_raw) == 0L) {
    return(NULL)
  }
  rk_dt <- .cb_shallow_dt(rekey_raw)
  grp4 <- c("lon", "lat", "march_polity_code", "year")
  is_crop <- rk_dt[["class_key"]] == "cropland"
  crop_p <- if (any(is_crop)) {
    sub_c <- rk_dt[is_crop, c(grp4, "class_key"), with = FALSE]
    sub_c[!duplicated(sub_c, by = grp4)]
  }
  other_p <- if (any(!is_crop)) {
    sub_o <- rk_dt[!is_crop, c(grp4, "class_key"), with = FALSE]
    if (!is.null(crop_p) && nrow(crop_p) > 0L) {
      sub_o <- sub_o[
        !crop_p,
        on = c("lon", "lat", "march_polity_code", "year")
      ]
    }
    sub_o[!duplicated(sub_o, by = grp4)]
  }
  prio <- data.table::rbindlist(
    purrr::compact(list(crop_p, other_p)),
    use.names = TRUE
  )
  matched <- rk_dt[
    prio,
    on = c("lon", "lat", "march_polity_code", "year", "class_key"),
    nomatch = NULL
  ]
  cells <- matched[,
    lapply(.SD, sum),
    by = c("lon", "lat", "march_polity_code", "year", "year_polity_code"),
    .SDcols = "share"
  ]
  full_c <- cells[abs(cells[["share"]] - 1) < 1e-12]
  u_pol <- unique(
    full_c[, c("march_polity_code", "year", "year_polity_code"), with = FALSE]
  )
  by_my <- c("march_polity_code", "year")
  keep_p <- !duplicated(u_pol, by = by_my) &
    !duplicated(u_pol, by = by_my, fromLast = TRUE) &
    u_pol[["march_polity_code"]] != u_pol[["year_polity_code"]]
  polities <- u_pol[keep_p]
  list(
    cells = .ma_dt_to_tibble(cells),
    polities = .ma_dt_to_tibble(polities)
  )
}

# Apply `rekey_map` to a table carrying `(lon, lat, polity_code, year)` to
# attach `year_polity_code` and `share` (summing to 1 per march row).
.cb_apply_rekey_map <- function(tbl, rekey_map) {
  n_rows <- nrow(tbl)
  if (n_rows == 0L) {
    out <- tibble::as_tibble(tbl)
    out$share <- numeric(0L)
    return(out)
  }
  c_rk <- data.table::data.table(
    lon = rekey_map$cells$lon,
    lat = rekey_map$cells$lat,
    march_polity_code = as.character(rekey_map$cells$march_polity_code),
    year = as.integer(rekey_map$cells$year),
    year_polity_code = as.character(rekey_map$cells$year_polity_code),
    share = as.numeric(rekey_map$cells$share)
  )
  t_key <- data.table::data.table(
    lon = tbl$lon,
    lat = tbl$lat,
    march_polity_code = as.character(tbl$polity_code),
    year = as.integer(tbl$year)
  )
  by_cell <- c("lon", "lat", "march_polity_code", "year")
  is_one_to_one <- nrow(c_rk) == 0L || anyDuplicated(c_rk, by = by_cell) == 0L
  if (is_one_to_one) {
    return(.cbp_apply_rekey_1to1(tbl, t_key, c_rk, rekey_map$polities))
  }
  c_keys <- unique(c_rk[, by_cell, with = FALSE])
  in_cells <- !is.na(
    c_keys[
      t_key,
      on = c("lon", "lat", "march_polity_code", "year"),
      which = TRUE
    ]
  )
  part_cell <- if (any(in_cells)) {
    sub_dt <- .cb_shallow_dt(vctrs::vec_slice(tbl, in_cells))
    data.table::set(
      sub_dt,
      j = "polity_code",
      value = as.character(sub_dt[["polity_code"]])
    )
    data.table::set(sub_dt, j = "year", value = as.integer(sub_dt[["year"]]))
    data.table::setnames(sub_dt, "polity_code", "march_polity_code")
    joined <- c_rk[
      sub_dt,
      on = c("lon", "lat", "march_polity_code", "year"),
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    data.table::set(
      joined,
      j = "polity_code",
      value = joined[["year_polity_code"]]
    )
    data.table::set(joined, j = "march_polity_code", value = NULL)
    data.table::set(joined, j = "year_polity_code", value = NULL)
    joined[, c(names(tbl), "share"), with = FALSE]
  }
  part_other <- if (any(!in_cells)) {
    rem <- vctrs::vec_slice(tbl, !in_cells)
    rem <- .cbp_apply_polity_fallback(rem, tbl, rekey_map$polities)
    rem$share <- rep(1, nrow(rem))
    .cb_shallow_dt(rem)[, c(names(tbl), "share"), with = FALSE]
  }
  .ma_dt_to_tibble(
    data.table::rbindlist(
      purrr::compact(list(part_cell, part_other)),
      use.names = TRUE
    )
  )
}

# Zero-copy fast path when every march cell maps to at most one year polity.
.cbp_apply_rekey_1to1 <- function(tbl, t_key, c_rk, polities) {
  n_rows <- nrow(tbl)
  new_pol <- as.character(tbl$polity_code)
  new_share <- rep(1, n_rows)
  c_idx <- if (nrow(c_rk) > 0L) {
    c_rk[
      t_key,
      on = c("lon", "lat", "march_polity_code", "year"),
      which = TRUE
    ]
  } else {
    rep(NA_integer_, n_rows)
  }
  in_cells <- !is.na(c_idx)
  if (any(in_cells)) {
    new_pol[in_cells] <- c_rk[["year_polity_code"]][c_idx[in_cells]]
    new_share[in_cells] <- c_rk[["share"]][c_idx[in_cells]]
  }
  if (any(!in_cells) && is.data.frame(polities) && nrow(polities) > 0L) {
    other_pos <- which(!in_cells)
    p_dt <- data.table::data.table(
      march_polity_code = as.character(polities$march_polity_code),
      year = as.integer(polities$year),
      year_polity_code = as.character(polities$year_polity_code)
    )
    o_key <- t_key[other_pos, c("march_polity_code", "year"), with = FALSE]
    p_idx <- p_dt[o_key, on = c("march_polity_code", "year"), which = TRUE]
    hit_p <- !is.na(p_idx)
    if (any(hit_p)) {
      hit_rows <- other_pos[hit_p]
      rem <- tibble::tibble(
        lon = tbl$lon[hit_rows],
        lat = tbl$lat[hit_rows],
        polity_code = new_pol[hit_rows],
        year = as.integer(tbl$year[hit_rows]),
        year_polity_code = p_dt[["year_polity_code"]][p_idx[hit_p]]
      )
      rem <- .cb_guard_sibling_fallback(rem, tbl, polities)
      ok <- !is.na(rem$year_polity_code)
      if (any(ok)) {
        new_pol[hit_rows[ok]] <- rem$year_polity_code[ok]
      }
    }
  }
  out_list <- as.list(tbl)
  out_list$polity_code <- new_pol
  out_list$share <- new_share
  tibble::new_tibble(out_list, nrow = n_rows)
}

.cbp_apply_polity_fallback <- function(rem, tbl, polities) {
  if (nrow(rem) == 0L || !is.data.frame(polities) || nrow(polities) == 0L) {
    return(rem)
  }
  p_dt <- data.table::data.table(
    march_polity_code = as.character(polities$march_polity_code),
    year = as.integer(polities$year),
    year_polity_code = as.character(polities$year_polity_code)
  )
  r_key <- data.table::data.table(
    march_polity_code = as.character(rem$polity_code),
    year = as.integer(rem$year)
  )
  p_idx <- p_dt[r_key, on = c("march_polity_code", "year"), which = TRUE]
  hit_p <- !is.na(p_idx)
  if (!any(hit_p)) {
    return(rem)
  }
  hit_rows <- which(hit_p)
  sub <- tibble::tibble(
    lon = rem$lon[hit_rows],
    lat = rem$lat[hit_rows],
    polity_code = as.character(rem$polity_code[hit_rows]),
    year = as.integer(rem$year[hit_rows]),
    year_polity_code = p_dt[["year_polity_code"]][p_idx[hit_p]]
  )
  sub <- .cb_guard_sibling_fallback(sub, tbl, polities)
  ok <- !is.na(sub$year_polity_code)
  if (any(ok)) {
    rem$polity_code <- as.character(rem$polity_code)
    rem$polity_code[hit_rows[ok]] <- sub$year_polity_code[ok]
  }
  rem
}

# Do not apply a polity-level fallback from a gross container (e.g. MAR-1979)
# to a contained sub-footprint (MAR-XESH) on cells that already hold a sibling
# member of that container (ESH), preventing bleed across partition inputs.
.cb_guard_sibling_fallback <- function(rem, tbl, polities) {
  if (nrow(rem) == 0L || nrow(polities) == 0L) {
    return(rem)
  }
  pc <- whep::polity_containment
  cand <- polities |>
    dplyr::inner_join(
      pc,
      by = c(
        "march_polity_code" = "container_code",
        "year_polity_code" = "member_code"
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$start_year <= .data$year,
      .data$year < .data$end_year
    ) |>
    dplyr::distinct(.data$march_polity_code, .data$year, .data$year_polity_code)
  if (nrow(cand) == 0L) {
    return(rem)
  }
  sibs <- cand |>
    dplyr::inner_join(
      pc,
      by = c("march_polity_code" = "container_code"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$start_year <= .data$year,
      .data$year < .data$end_year,
      .data$member_code != .data$year_polity_code
    ) |>
    dplyr::distinct(
      .data$march_polity_code,
      .data$year,
      sibling = .data$member_code
    )
  if (nrow(sibs) == 0L) {
    return(rem)
  }
  t_u <- unique(data.table::data.table(
    lon = tbl$lon,
    lat = tbl$lat,
    polity_code = as.character(tbl$polity_code),
    year = as.integer(tbl$year)
  ))
  s_dt <- data.table::data.table(
    march_polity_code = as.character(sibs$march_polity_code),
    year = as.integer(sibs$year),
    polity_code = as.character(sibs$sibling)
  )
  blk <- unique(
    t_u[
      s_dt,
      on = c("polity_code", "year"),
      nomatch = NULL,
      allow.cartesian = TRUE
    ][, c("lon", "lat", "march_polity_code", "year"), with = FALSE]
  )
  if (nrow(blk) == 0L) {
    return(rem)
  }
  r_k <- data.table::data.table(
    lon = rem$lon,
    lat = rem$lat,
    march_polity_code = as.character(rem$polity_code),
    year = as.integer(rem$year)
  )
  is_blocked <- !is.na(
    blk[r_k, on = c("lon", "lat", "march_polity_code", "year"), which = TRUE]
  )
  rem$year_polity_code[is_blocked] <- NA_character_
  rem
}

.cbp_cell_keys <- function(lon, lat, polity_code) {
  if (length(lon) == 0L) {
    return(character(0L))
  }
  df <- tibble::tibble(lon = lon, lat = lat, polity_code = polity_code)
  loc <- vctrs::vec_unique_loc(df)
  ck <- paste(lon[loc], lat[loc], polity_code[loc], sep = "\r")
  ck[vctrs::vec_match(df, vctrs::vec_slice(df, loc))]
}

# Restore year-aware `polity_code` onto marched output rows after the
# continuous fixed-grid SOC march, conserving area, stocks, C inputs, LUC = 0,
# and SON change across any merged/split sub-cells (whep#1812).
.cb_restore_year_polity <- function(out, rekey_map) {
  if (is.null(rekey_map) || nrow(out) == 0L) {
    return(out)
  }
  has_ck <- rlang::has_name(out, ".cell_key")
  has_cn <- rlang::has_name(out, "input_cn")
  orig_cols <- names(out)

  mapped <- .cb_apply_rekey_map(out, rekey_map)
  sh <- mapped$share
  if (any(sh != 1)) {
    mapped$area_ha <- mapped$area_ha * sh
    if (rlang::has_name(mapped, "luc_transfer_mgc")) {
      mapped$luc_transfer_mgc <- mapped$luc_transfer_mgc * sh
    }
  }
  mapped$share <- NULL

  grp <- c("lon", "lat", "polity_code", "land_use", "year")
  dt <- .cb_shallow_dt(mapped)
  if (anyDuplicated(dt, by = grp) > 0L) {
    mapped <- .cb_collapse_dup_polity(
      dt,
      grp = grp,
      has_cn = has_cn,
      keep_order = !has_ck
    )
    dt <- .cb_shallow_dt(mapped)
  }
  if (has_ck) {
    ck <- .cbp_cell_keys(dt[["lon"]], dt[["lat"]], dt[["polity_code"]])
    data.table::set(dt, j = ".cell_key", value = ck)
    data.table::setorderv(dt, c(".cell_key", "year", "land_use"))
  }
  .ma_dt_to_tibble(dt[, orig_cols, with = FALSE])
}

# Collapse only duplicated `(lon, lat, polity_code, land_use, year)` groups via
# data.table weighted means and harmonic C:N, leaving unique rows untouched.
.cb_collapse_dup_polity <- function(dt, grp, has_cn, keep_order = FALSE) {
  n_rows <- nrow(dt)
  d1 <- duplicated(dt, by = grp)
  dup_keys <- unique(dt[d1, grp, with = FALSE])
  dup_idx <- dt[dup_keys, on = grp, which = TRUE]
  is_dup <- logical(n_rows)
  is_dup[dup_idx] <- TRUE

  uniq_dt <- dt[!is_dup]
  work <- dt[is_dup]
  if (keep_order) {
    uniq_ord <- which(!is_dup)
    dup_ord <- which(is_dup)
  }

  density_cols <- intersect(
    c(
      "stock_mgc_ha",
      "mineralization_mgc_ha",
      "c_input_mgc_ha",
      "luc_transfer_mgc_ha",
      "rate_mgc_ha",
      "son_change_kgn_ha"
    ),
    names(work)
  )
  sum_cols <- intersect(c("area_ha", "luc_transfer_mgc"), names(work))
  meta_cols <- setdiff(
    names(work),
    c(grp, density_cols, sum_cols, "input_cn", ".cell_key")
  )

  w_area <- work[["area_ha"]]
  w_names <- paste0(".w_", density_cols)
  for (i in seq_along(density_cols)) {
    data.table::set(
      work,
      j = w_names[[i]],
      value = work[[density_cols[[i]]]] * w_area
    )
  }
  if (has_cn) {
    cn_val <- work[["input_cn"]]
    ci_val <- work[["c_input_mgc_ha"]]
    ok <- .soc_cn_input_usable(cn_val) &
      is.finite(ci_val) &
      ci_val > 0 &
      is.finite(w_area) &
      w_area > 0
    data.table::set(
      work,
      j = ".c_n",
      value = data.table::fifelse(ok, ci_val * w_area, 0)
    )
    data.table::set(
      work,
      j = ".n_m",
      value = data.table::fifelse(ok, ci_val * w_area / cn_val, 0)
    )
  }

  sum_targets <- c(w_names, sum_cols, if (has_cn) c(".c_n", ".n_m"))
  agg_sum <- work[, lapply(.SD, sum), by = grp, .SDcols = sum_targets]

  w_tot <- agg_sum[["area_ha"]]
  for (i in seq_along(density_cols)) {
    num <- agg_sum[[w_names[[i]]]]
    data.table::set(
      agg_sum,
      j = density_cols[[i]],
      value = data.table::fifelse(w_tot == 0, 0, num / w_tot)
    )
    data.table::set(agg_sum, j = w_names[[i]], value = NULL)
  }
  if (has_cn) {
    c_n_sum <- agg_sum[[".c_n"]]
    n_m_sum <- agg_sum[[".n_m"]]
    data.table::set(
      agg_sum,
      j = "input_cn",
      value = data.table::fifelse(n_m_sum > 0, c_n_sum / n_m_sum, NA_real_)
    )
    data.table::set(agg_sum, j = ".c_n", value = NULL)
    data.table::set(agg_sum, j = ".n_m", value = NULL)
  }

  first_mask <- !duplicated(work, by = grp)
  for (col in meta_cols) {
    data.table::set(agg_sum, j = col, value = work[[col]][first_mask])
  }
  if (rlang::has_name(work, ".cell_key")) {
    data.table::set(agg_sum, j = ".cell_key", value = NA_character_)
  }

  cols <- names(dt)
  agg_sum <- agg_sum[, cols, with = FALSE]
  if (nrow(uniq_dt) == 0L) {
    out_dt <- agg_sum
  } else {
    out_dt <- data.table::rbindlist(list(uniq_dt, agg_sum), use.names = TRUE)
    if (keep_order) {
      ord <- order(c(uniq_ord, dup_ord[first_mask]), method = "radix")
      out_dt <- out_dt[ord]
    }
  }
  .ma_dt_to_tibble(out_dt)
}

.cb_attach_land_coverage <- function(kept, full, rekey_map = NULL) {
  mod_ha <- data.table::fifelse(is.na(full$climate_modifier), 0, full$area_ha)
  if (!is.null(rekey_map) && nrow(full) > 0L) {
    # Collapse across land-use classes per (lon, lat, polity_code, year) before
    # applying rekey_map: rekey_map is land-use-invariant, so this cuts rows
    # ~10-20x while preserving the exact cell-polity-year set and totals.
    cell_dt <- data.table::data.table(
      lon = full$lon,
      lat = full$lat,
      polity_code = full$polity_code,
      year = full$year,
      area_ha = full$area_ha,
      mod_ha = mod_ha
    )[,
      lapply(.SD, sum),
      by = c("lon", "lat", "polity_code", "year"),
      .SDcols = c("area_ha", "mod_ha")
    ]
    mapped <- .cb_apply_rekey_map(.ma_dt_to_tibble(cell_dt), rekey_map)
    sh <- mapped$share
    dt <- data.table::data.table(
      polity_code = mapped$polity_code,
      year = mapped$year,
      area_ha = mapped$area_ha * sh,
      mod_ha = mapped$mod_ha * sh
    )
  } else {
    dt <- data.table::data.table(
      polity_code = full$polity_code,
      year = full$year,
      area_ha = full$area_ha,
      mod_ha = mod_ha
    )
  }
  cov_dt <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = c("area_ha", "mod_ha")
  ]
  data.table::setnames(
    cov_dt,
    c("area_ha", "mod_ha"),
    c("input_land_ha", "modelled_land_ha")
  )
  coverage <- .ma_dt_to_tibble(cov_dt)
  coverage |>
    dplyr::filter(
      .data$modelled_land_ha <= 0,
      .data$input_land_ha > 0
    ) |>
    .cb_emit_lost_polities()
  attr(kept, "whep_land_coverage") <- coverage
  kept
}

# Read the coverage back off the class table, refusing a table that never
# carried it. dplyr verbs drop unknown attributes, so this is read immediately
# after `.cb_class_table()` and never after a pipe; aborting rather than
# defaulting to "fully covered" is what stops a later refactor from silently
# restoring the unreported drop this exists to expose.
.cb_take_land_coverage <- function(classes) {
  coverage <- attr(classes, "whep_land_coverage")
  if (is.null(coverage)) {
    cli::cli_abort(c(
      "The class table carries no land-coverage record.",
      i = "{.fn .cb_attach_land_coverage} sets it; read it before any
        {.pkg dplyr} verb, which drops unknown attributes."
    ))
  }
  coverage
}

# `lost` holds the polity-years with land but no modelled land. That is a
# property of each row, so the lost rows of several blocks bound together are
# the span's.
.cb_emit_lost_polities <- function(lost) {
  if (nrow(lost) == 0) {
    return(.cb_signal_report("cb_lost_polities", lost))
  }
  codes <- sort(unique(lost$polity_code), na.last = TRUE)
  n_lost <- length(codes)
  cli::cli_warn(
    c(
      "!" = "{n_lost} polit{?y/ies} hold{?s/} land in the land-use input but no
        modelled land at all, so {?it carries/they carry} no row in the output
        rather than a row reporting the loss.",
      i = "{cli::qty(n_lost)}Area code{?s}: {.val {cli::cli_vec(codes,
        list('vec-trunc' = 12))}}.",
      i = "A polity total that is absent is not a polity total that is zero;
        treat the output as a table of the polities that COULD be modelled."
    ),
    class = "whep_report",
    report_kind = "cb_lost_polities",
    report_summary = lost
  )
  invisible(NULL)
}

# Report the land that marches on a zero-filled carbon input, in hectares.
#
# whep#1146 claimed the 46.6 Mha of LUH2 grassland with no LPJmL grassland
# stand was being marched at zero carbon input. It is not: measured on
# `origin/main` at f9b23762 against the `lpjml-grass-natural-net-c` pin, LUH2
# v2h and the real `.cb_read_climate()` table, ALL 46.58 Mha of it sits in
# cell-polity compartments the climate drivers do not cover, so
# `.cb_drop_uncovered_climate()` removes it a few lines below. What actually
# reaches the march on a zero-filled grassland input is 0.212 ha globally at
# 2010 (0.75 ha at 1960, 0.16 ha at 2020) -- seven orders of magnitude smaller,
# and far too small to be worth a gap-filling estimator.
#
# That is measured, not guaranteed. A caller who injects a `data$climate`
# covering more cells than the LPJmL grid, or a regenerated pin with a
# different stand mask, would move hectares out of the drop below and into the
# zero fill without changing a line of code. So the zero fill is reported in
# hectares rather than assumed negligible: the number that refuted the issue is
# the number this message prints.
#
# `urban` is excluded because its zero is deliberate -- no input builder emits
# an urban row, and the class exists to dilute the cell, not to hold carbon.
.cb_report_zero_input <- function(base) {
  # Subset on the input first: a full-span class table runs to ~9e7 rows, and
  # lower-casing its whole `land_use` column to find the urban rows would cost
  # more than every other line of this message put together.
  gap <- if (rlang::has_name(base, "c_input_mgc_ha_yr")) {
    base[is.na(base$c_input_mgc_ha_yr), ]
  } else {
    base
  }
  gap <- gap[stringr::str_to_lower(gap$land_use) != "urban", ]
  if (nrow(gap) == 0L) {
    return(invisible(NULL))
  }
  .cb_emit_zero_input(.cb_area_summary(gap))
}

.cb_emit_zero_input <- function(summary) {
  n_rows <- summary$rows
  area <- .cb_area_per_year(summary)
  classes <- .cb_area_by_class(summary)
  cli::cli_inform(
    c(
      "i" = "{n_rows} class row{?s} carry no carbon-input row and march on a
             zero carbon input: {area} of LUH2 land per year ({classes}).",
      "i" = "Urban is excluded -- its zero is by design. Anything else here is a
             class the input builders did not reach (whep#1146)."
    ),
    class = "whep_report",
    report_kind = "cb_zero_input",
    report_summary = summary
  )
  invisible(NULL)
}

# The rows, years and hectares a land report is built from: the area summed
# over all of `x`, and per land-use class. Kept as sums, not per-year means,
# so the summaries of several blocks add up to the span's.
.cb_area_summary <- function(x) {
  list(
    rows = nrow(x),
    years = unique(x$year),
    total_ha = sum(x$area_ha, na.rm = TRUE),
    by_class = dplyr::summarise(
      x,
      ha = sum(.data$area_ha, na.rm = TRUE),
      .by = "land_use"
    )
  )
}

.cb_combine_area_summaries <- function(summaries) {
  list(
    rows = sum(purrr::map_int(summaries, "rows")),
    years = unique(unlist(purrr::map(summaries, "years"))),
    total_ha = sum(purrr::map_dbl(summaries, "total_ha")),
    by_class = purrr::map(summaries, "by_class") |>
      dplyr::bind_rows() |>
      dplyr::summarise(ha = sum(.data$ha), .by = "land_use")
  )
}

# Land area per year, formatted for a message. Per YEAR, so a multi-year table
# is not reported as the sum of its years, which would count the same hectare
# once per year.
.cb_area_per_year <- function(summary) {
  .cb_area_text(summary$total_ha / length(summary$years))
}

# Hectares below a megahectare and megahectares above it. The same two messages
# carry 296.8 Mha of dropped land and 0.2 ha of zero-filled land, and a single
# unit makes one of the two unreadable.
.cb_area_text <- function(ha) {
  if (ha >= 1e6) {
    return(paste(formatC(ha / 1e6, format = "fg", digits = 4), "Mha"))
  }
  paste(formatC(ha, format = "fg", digits = 4, big.mark = ","), "ha")
}

# "natural 215 Mha, grassland 46.6 Mha" -- per-year land area by land-use
# class, largest first, for a cli message.
.cb_area_by_class <- function(summary) {
  years <- length(summary$years)
  summary$by_class |>
    dplyr::mutate(ha = .data$ha / years) |>
    dplyr::arrange(dplyr::desc(.data$ha)) |>
    dplyr::mutate(
      txt = paste(.data$land_use, vapply(.data$ha, .cb_area_text, ""))
    ) |>
    dplyr::pull("txt") |>
    paste(collapse = ", ")
}

# Split each cell-year's LUH2 cropland area over the crop groups the carbon
# inputs carry, in proportion to their `group_area_ha`. LUH2 knows how much
# cropland a cell has, not which crops are on it; the inputs know the crop
# areas but on the crop-pattern basis, not LUH2's. Proportional splitting
# keeps LUH2's total. A cell-year with cropland but no grouped inputs keeps
# its plain `cropland` row (zero carbon, as today), so nothing is dropped.
# An ungrouped run is returned untouched.
.cb_group_share <- function(x) {
  tot <- sum(x, na.rm = TRUE)
  if (tot > 0) x / tot else rep(NA_real_, length(x))
}

.cb_split_cropland_groups <- function(land_use, c_inputs) {
  u_ci <- unique(c_inputs$land_use)
  is_crop_ci <- (.soc_is_cropland(u_ci) & u_ci != "cropland")[
    match(c_inputs$land_use, u_ci)
  ]
  if (!any(is_crop_ci) || !rlang::has_name(c_inputs, "group_area_ha")) {
    return(land_use)
  }
  keys <- c("lon", "lat", "polity_code", "year")
  ci_ro <- .cb_shallow_dt(c_inputs)
  g_dt <- ci_ro[is_crop_ci, c(keys, "land_use", "group_area_ha"), with = FALSE]
  g_dt[, group_share := .cb_group_share(group_area_ha), by = keys]

  u_lu <- unique(land_use$land_use)
  is_crop_lu <- .soc_is_cropland(u_lu)[match(land_use$land_use, u_lu)]
  lu_ro <- .cb_shallow_dt(land_use)
  crop_dt <- lu_ro[is_crop_lu]
  other_dt <- lu_ro[!is_crop_lu]

  if (anyDuplicated(crop_dt, by = keys) == 0L) {
    m <- crop_dt[g_dt, on = keys, which = TRUE]
    miss <- is.na(m)
    if (any(miss)) {
      undrawn <- g_dt[miss]
      .cb_emit_undrawn(list(
        rows = nrow(undrawn),
        cell_years = data.table::uniqueN(undrawn, by = keys),
        area_ha = sum(undrawn$group_area_ha, na.rm = TRUE)
      ))
    }
    ok <- !miss & is.finite(g_dt$group_share)
    if (any(ok)) {
      m_ok <- m[ok]
      split_dt <- crop_dt[m_ok]
      data.table::set(split_dt, j = "land_use", value = g_dt$land_use[ok])
      data.table::set(
        split_dt,
        j = "area_ha",
        value = split_dt$area_ha * g_dt$group_share[ok]
      )
      hit <- logical(nrow(crop_dt))
      hit[m_ok] <- TRUE
      unsplit_dt <- crop_dt[!hit]
    } else {
      split_dt <- crop_dt[0L]
      unsplit_dt <- crop_dt
    }
    out <- data.table::rbindlist(
      list(other_dt, split_dt, unsplit_dt),
      use.names = TRUE
    )
    return(.ma_dt_to_tibble(out))
  }

  shares <- g_dt[
    is.finite(group_share),
    c(keys, "land_use", "group_share"),
    with = FALSE
  ]
  .cb_inform_undrawn_groups(g_dt, crop_dt, keys)
  crop_no_lu <- crop_dt[, setdiff(names(crop_dt), "land_use"), with = FALSE]
  split_dt <- merge(
    crop_no_lu,
    shares,
    by = keys,
    allow.cartesian = TRUE,
    sort = FALSE
  )
  split_dt[, area_ha := area_ha * group_share]
  split_dt[, group_share := NULL]
  unsplit_dt <- crop_dt[!shares, on = keys]
  out <- data.table::rbindlist(
    list(other_dt, split_dt, unsplit_dt),
    use.names = TRUE
  )
  .ma_dt_to_tibble(out)
}

# Grouped inputs whose cell-year has NO LUH2 cropland row draw no area and
# carry no carbon into the march: the crop patterns say crops are there, the
# land-use layer says no cropland is. That is a real disagreement between
# two sources, so it is counted and reported rather than dropped silently.
.cb_inform_undrawn_groups <- function(groups, crop, keys) {
  g_dt <- .cb_shallow_dt(groups)
  c_dt <- .cb_shallow_dt(crop)
  undrawn <- g_dt[!c_dt, on = keys]
  if (nrow(undrawn) == 0L) {
    return(invisible(NULL))
  }
  .cb_emit_undrawn(list(
    rows = nrow(undrawn),
    cell_years = data.table::uniqueN(undrawn, by = keys),
    area_ha = sum(undrawn$group_area_ha, na.rm = TRUE)
  ))
}

# The cell-years are keyed by year, so no two blocks share one and the
# blocks' counts add up to the span's.
.cb_emit_undrawn <- function(summary) {
  n_rows <- summary$rows
  cells <- summary$cell_years
  mha <- summary$area_ha / 1e6
  cli::cli_inform(
    c(
      "i" = "{n_rows} grouped carbon-input row{?s} in {cells} cell-year{?s}
             ({format(mha, digits = 3)} Mha of crop-pattern area) fall where
             LUH2 has no cropland and draw no area: their carbon does not
             enter the march."
    ),
    class = "whep_report",
    report_kind = "cb_undrawn_groups",
    report_summary = summary
  )
  invisible(NULL)
}

.cb_combine_undrawn <- function(summaries) {
  list(
    rows = sum(purrr::map_int(summaries, "rows")),
    cell_years = sum(purrr::map_int(summaries, "cell_years")),
    area_ha = sum(purrr::map_dbl(summaries, "area_ha"))
  )
}

# Join the modifier table onto the class table. The raw-driver modifier table
# carries a `land_use` column (the modifier varies by class), so it is joined on
# the 5-key; the precomputed back-compat table has one modifier per cell-year,
# so it is joined on the 4-key and broadcast to every class.
.cb_join_modifier <- function(base, modifiers) {
  keys <- c("lon", "lat", "polity_code", "year")
  b_dt <- .cb_shallow_dt(base)
  m_dt <- .cb_shallow_dt(modifiers)
  if (
    rlang::has_name(m_dt, ".cover_key") &&
      rlang::has_name(m_dt, ".irrigated")
  ) {
    prof <- .cb_profile_of(b_dt$land_use)
    idx <- match(b_dt$land_use, prof$land_use)
    b_dt[, `:=`(
      .cover_key = prof$.cover_key[idx],
      .irrigated = prof$.irrigated[idx]
    )]
    b_dt[
      m_dt,
      climate_modifier := i.climate_modifier,
      on = c(keys, ".cover_key", ".irrigated")
    ]
    b_dt[, c(".cover_key", ".irrigated") := NULL]
    return(.ma_dt_to_tibble(b_dt))
  }
  join_keys <- if (rlang::has_name(m_dt, "land_use")) {
    c(keys, "land_use")
  } else {
    keys
  }
  b_dt[m_dt, climate_modifier := i.climate_modifier, on = join_keys]
  .ma_dt_to_tibble(b_dt)
}

# Drop cell-years that have land-use and carbon-input coverage but no climate
# modifier. An NA here means the cell-year is missing from the climate table
# entirely (a real climate-data gap), never a merely driverless cell: the
# per-model native modifier path returns a legitimate 1 when only the raw driver
# columns are absent (soc_dynamics.R:80-81). Such cells cannot be modelled, so
# warn and drop them (surfacing the coverage loss) rather than aborting the whole
# run on a small gap, or silently running SOC turnover at an unmodified neutral 1.
#
# It is not a small gap on the default readers, and the warning used to report
# only a cell-year COUNT, which is why it read as housekeeping. The climate
# drivers come from the LPJmL run's grid, and that grid is a coarser land mask
# than LUH2's: 7,079 cell-polity compartments carrying 296.8 Mha of LUH2 land at
# 2010 (cropland 30.4, grassland 46.6, natural 214.9, urban 4.8 Mha) have no
# driver and leave the soil-carbon balance altogether. The loss is a coastline,
# so it concentrates in maritime polities -- 31.6% of Greece's grassland, 25.3%
# of the Philippines', 22.7% of Somalia's, 17.8% of Indonesia's, 12.8% of the
# United Kingdom's. The message therefore reports hectares, classes and the
# worst-hit polities, so a reader of a national SOC trend sees what is missing
# from it (whep#1146). It is the same cell-set disagreement that whep#1011
# divides a polity total by.
.cb_drop_uncovered_climate <- function(classes) {
  keep <- !is.na(classes$climate_modifier)
  .cb_emit_climate_gap(.cb_climate_gap_summary(classes, keep))
  if (all(keep)) {
    return(classes)
  }
  classes[keep, ]
}

# What the climate-gap warning reports, as sums a block driver can add up.
# `by_area` holds every polity's whole land, not only the land it lost,
# because the warning reports the lost share of it; that is why a table with
# nothing dropped still yields a summary.
.cb_climate_gap_summary <- function(classes, keep) {
  missing <- classes[!keep, ]
  area_tbl <- data.table::data.table(
    polity_code = classes$polity_code,
    lost_ha = data.table::fifelse(keep, 0, classes$area_ha),
    all_ha = classes$area_ha
  )
  c(
    .cb_area_summary(missing),
    list(
      cells = dplyr::distinct(
        .cb_select_cols(missing, c("lon", "lat", "polity_code"))
      ),
      by_area = .cb_gap_by_area(area_tbl)
    )
  )
}

.cb_combine_climate_gap <- function(summaries) {
  cells <- purrr::map(summaries, "cells") |> dplyr::bind_rows()
  c(
    .cb_combine_area_summaries(summaries),
    list(
      cells = dplyr::distinct(cells),
      by_area = purrr::map(summaries, "by_area") |>
        dplyr::bind_rows() |>
        .cb_gap_by_area()
    )
  )
}

# The lost and the whole land of each polity, both taken in ONE pass rather
# than by joining a dropped-only total onto a full one, so the ledger this file
# keeps (`.territorial_join_baseline()`) gains no year-free territorial join
# for a message. Adding a kept row's zero leaves a floating sum unchanged, so
# this is the sum of the dropped hectares exactly.
.cb_gap_by_area <- function(x) {
  dt <- data.table::as.data.table(x)
  out <- dt[,
    .(
      lost_ha = sum(lost_ha, na.rm = TRUE),
      all_ha = sum(all_ha, na.rm = TRUE)
    ),
    by = "polity_code"
  ]
  .ma_dt_to_tibble(out)
}

# The climate-gap warning: how much LAND leaves the balance, not only how many
# cell-years do. `cli_warn()` interpolates in its OWN caller's frame, so the
# warning is raised here, where the pieces are bound, rather than assembled
# into a message vector for the caller to raise.
.cb_emit_climate_gap <- function(summary) {
  if (nrow(summary$cells) == 0L) {
    return(.cb_signal_report("cb_climate_gap", summary))
  }
  cells <- nrow(summary$cells)
  years <- length(summary$years)
  area <- .cb_area_per_year(summary)
  by_class <- .cb_area_by_class(summary)
  worst <- .cb_climate_gap_worst(summary$by_area, years)
  cli::cli_warn(
    c(
      "!" = "Dropped {cells} cell-polity compartment{?s} over {years} year{?s}
         with land-use/carbon-input coverage but no climate modifier: {area} of
         LUH2 land per year leaves the soil-carbon balance ({by_class}).",
      "i" = "Worst hit: {worst}.",
      "i" = "The climate drivers are on the LPJmL run's grid, a coarser land
         mask than LUH2's, so the loss is mostly coastline. This land is not
         modelled -- it is not marched at zero carbon input (whep#1146).",
      "i" = "Supply {.code data$climate} for these compartments to retain them."
    ),
    class = "whep_report",
    report_kind = "cb_climate_gap",
    report_summary = summary
  )
  invisible(NULL)
}

# The three polities losing the most land, each with the share of its own land
# that is lost -- a global percentage hides a polity that loses a third of its
# grassland.
.cb_climate_gap_worst <- function(by_area, years) {
  hit <- if (any(by_area$lost_ha > 0, na.rm = TRUE)) {
    dplyr::filter(by_area, .data$lost_ha > 0)
  } else {
    by_area
  }
  hit |>
    dplyr::slice_max(.data$lost_ha, n = 3L, with_ties = FALSE) |>
    dplyr::mutate(
      txt = sprintf(
        "area %s (%s, %.1f%% of its land)",
        as.character(.data$polity_code),
        vapply(.data$lost_ha / years, .cb_area_text, ""),
        100 * .data$lost_ha / .data$all_ha
      )
    ) |>
    dplyr::pull("txt") |>
    paste(collapse = ", ")
}

# -- Climate modifier resolution ----------------------------------------------

# Climate modifier the balance consumes. If `climate` already carries a
# `climate_modifier` column it is passed through unchanged (back-compat with the
# phase-2A injected path), one value per cell-year with no land-use dependence.
# Otherwise the raw monthly drivers are reduced to the selected model's native
# modifier PER (cell-year, land_use): each class's monthly `soil_cover` is
# attached first (see `.cb_attach_soil_cover()`), so the RothC/HSOC plant-cover
# term differs between cropland and perennial classes, then reduced via
# `.cb_year_climate_modifier()`. Models that do not consume `soil_cover` (ICBM,
# AMG, Century) get an identical modifier across classes. Clay is joined in
# because the RothC/HSOC modifier needs it.
.cb_climate_modifier_table <- function(
  climate,
  clay,
  model,
  land_use_classes,
  natural_cover = NULL,
  cropland_cover = NULL,
  class_water = NULL,
  expand = TRUE
) {
  keys <- c("lon", "lat", "polity_code", "year")
  if (rlang::has_name(climate, "climate_modifier")) {
    return(dplyr::distinct(
      dplyr::select(climate, dplyr::all_of(c(keys, "climate_modifier")))
    ))
  }
  .cb_check_climate_months(climate, keys)
  lu_unique <- unique(land_use_classes)
  groups <- if (!rlang::has_name(climate, "year") || nrow(climate) == 0L) {
    list(seq_len(nrow(climate)))
  } else {
    split(seq_len(nrow(climate)), climate$year)
  }
  single_chunk <- length(groups) == 1L
  parts <- lapply(groups, function(rows) {
    chunk <- if (single_chunk) climate else vctrs::vec_slice(climate, rows)
    .cb_chunk_modifier(
      chunk,
      clay,
      model,
      keys,
      lu_unique,
      natural_cover,
      cropland_cover,
      class_water,
      expand = expand
    )
  })
  .ma_dt_to_tibble(data.table::rbindlist(parts, use.names = TRUE))
}

# Refuse raw monthly drivers that are short a calendar month (whep#1073). The
# RothC/HSOC modifier is the MEAN over the months a cell-year carries, and the
# topsoil moisture deficit is a recurrence through them in order, so an absent
# month is neither an NA nor a zero: the modifier is simply computed over
# eleven months, is finite, and moves. If every cell-year is short the same
# month, the vectorised reducer even takes its fast path with `n_months = 11`,
# because a uniform shape is not ragged.
#
# `get_soc_climate_drivers()` already refuses this on its own read
# (`.socd_check_months()`), but `data$climate` bypasses that reader, so the
# assertion is repeated where the modifier is consumed. Abort, not warn:
# there is no partial-year modifier to fall back on, and a caller who injects
# drivers controls the fix. A table with no `month` column is not monthly and
# is not judged. Keys are narrowed to what the table carries, so a fixture
# without `area_code` is checked per cell-year.
.cb_check_climate_months <- function(climate, keys) {
  if (!rlang::has_name(climate, "month") || nrow(climate) == 0L) {
    return(invisible(climate))
  }
  by_cols <- keys[purrr::map_lgl(keys, \(k) rlang::has_name(climate, k))]
  m <- climate$month
  m_int <- suppressWarnings(as.integer(m))
  if (
    !anyNA(m) &&
      !anyNA(m_int) &&
      all(m >= 1L & m <= 12L & m == m_int) &&
      length(by_cols) > 0L
  ) {
    bits <- c(1L, 2L, 4L, 8L, 16L, 32L, 64L, 128L, 256L, 512L, 1024L, 2048L)
    chk_dt <- .cb_shallow_dt(.cb_select_cols(climate, by_cols))
    chk_dt[, .m_bit := bits[m_int]]
    res <- chk_dt[, .(.n = .N, .mask = sum(.m_bit)), by = by_cols]
    if (all(res$.n == 12L & res$.mask == 4095L)) {
      return(invisible(climate))
    }
  }
  dup_cols <- c(by_cols, "month")
  chk_tbl <- .cb_select_cols(climate, dup_cols)
  check_keys_complete(
    chk_tbl,
    list(month = seq_len(12L)),
    .by = by_cols,
    details = c(
      i = "The climate modifier is a mean over the months present, so a
           short year is a different number, not a missing one.",
      i = "Supply all twelve months in {.code data$climate}, or let
           {.fn get_soc_climate_drivers} read them."
    )
  )
  dup <- duplicated(chk_tbl)
  if (any(dup)) {
    cli::cli_abort(
      c(
        "{.code data$climate} repeats {sum(dup)} monthly row{?s} on
         {.field ({paste(dup_cols, collapse = ', ')})}.",
        i = "The climate modifier averages over monthly rows, so duplicate
             months skew the annual mean."
      ),
      class = "whep_duplicate_climate_months"
    )
  }
  invisible(climate)
}

# The modifier for one chunk of the monthly climate table.
.cb_chunk_modifier <- function(
  climate,
  clay,
  model,
  keys,
  land_use_classes,
  natural_cover = NULL,
  cropland_cover = NULL,
  class_water = NULL,
  expand = TRUE
) {
  fast_chunk <- .cb_rothc_chunk_fast(
    climate,
    clay,
    model,
    keys,
    land_use_classes,
    natural_cover,
    cropland_cover,
    class_water
  ) %||%
    .cb_other_model_chunk_fast(
      climate,
      model,
      keys,
      land_use_classes,
      natural_cover,
      cropland_cover
    )
  if (!is.null(fast_chunk)) {
    if (isTRUE(expand)) {
      return(.cb_expand_to_classes(fast_chunk, land_use_classes))
    }
    return(fast_chunk)
  }
  prepared <- climate |>
    .cb_join_clay(clay) |>
    .cb_arrange_by_month() |>
    .cb_attach_soil_cover(
      land_use_classes,
      natural_cover,
      cropland_cover,
      expand = FALSE
    ) |>
    .cb_attach_class_water(class_water) |>
    .cb_arrange_by_month()
  group_keys <- c(keys, ".cover_key", ".irrigated")

  fast <- .cb_rothc_modifier_vectorised(prepared, model, group_keys)
  reduced <- if (!is.null(fast)) {
    fast
  } else {
    prepared |>
      dplyr::summarise(
        climate_modifier = .cb_year_climate_modifier(
          model,
          dplyr::pick(dplyr::everything()),
          dplyr::first(.data$clay_pct)
        ),
        .by = dplyr::all_of(group_keys)
      )
  }
  if (isTRUE(expand)) {
    .cb_expand_to_classes(reduced, land_use_classes)
  } else {
    reduced
  }
}

.cb_rothc_chunk_fast <- function(
  climate,
  clay,
  model,
  keys,
  land_use_classes,
  natural_cover = NULL,
  cropland_cover = NULL,
  class_water = NULL
) {
  if (!model %in% c("hsoc", "rothc") || nrow(climate) == 0L) {
    return(NULL)
  }
  if (
    !all(c("temp_c", "water_minus_pet_mm", "month") %in% names(climate)) ||
      !all(keys %in% names(climate))
  ) {
    return(NULL)
  }
  profile_of <- .cb_profile_of(land_use_classes)
  profiles <- unique(
    data.table::as.data.table(profile_of)[, .(.cover_key, .irrigated)]
  )
  if (nrow(profiles) == 0L) {
    return(NULL)
  }

  has_yr <- rlang::has_name(climate, "year")
  has_nat <- has_yr && !is.null(natural_cover) && nrow(natural_cover) > 0L
  has_crop <- has_yr && !is.null(cropland_cover) && nrow(cropland_cover) > 0L
  nat_dt <- if (has_nat) .cb_prepare_natural_cover(natural_cover) else NULL
  crop_lookup <- if (has_crop) .cb_crop_cover_lookup(cropland_cover) else NULL

  dt <- .cb_shallow_dt(climate)
  if (!rlang::has_name(dt, "clay_pct")) {
    if (is.null(clay) || !rlang::has_name(clay, "clay_pct")) {
      return(NULL)
    }
    clay_dt <- .cb_shallow_dt(clay)
    if (anyDuplicated(clay_dt, by = c("lon", "lat")) > 0L) {
      return(NULL)
    }
    dt[clay_dt, clay_pct := i.clay_pct, on = c("lon", "lat")]
  }

  dt[, .grp := .GRP, by = keys]
  grp_counts <- tabulate(dt$.grp)
  if (length(grp_counts) == 0L || any(grp_counts != grp_counts[[1L]])) {
    return(NULL)
  }
  n_months <- grp_counts[[1L]]
  if (n_months < 1L) {
    return(NULL)
  }
  n_grp <- length(grp_counts)
  ord <- order(dt$.grp, dt$month, method = "radix")
  first_idx <- ord[seq.int(1L, length(ord), by = n_months)]
  counts <- dt[first_idx, keys, with = FALSE]

  temp <- matrix(dt$temp_c[ord], nrow = n_grp, ncol = n_months, byrow = TRUE)
  month_mat <- matrix(
    dt$month[ord],
    nrow = n_grp,
    ncol = n_months,
    byrow = TRUE
  )
  wmp <- matrix(
    dt$water_minus_pet_mm[ord],
    nrow = n_grp,
    ncol = n_months,
    byrow = TRUE
  )
  clay_vec <- dt$clay_pct[first_idx]

  a <- 47.91 / (1 + exp(106.06 / (temp + 18.27)))
  cold <- !is.na(temp) & temp <= -18.27
  if (any(cold)) {
    a[cold] <- 0
  }
  max_tsmd <- .soc_topsoil_depth_m() *
    100 *
    (-(20 + 1.3 * clay_vec - 0.01 * clay_vec^2)) /
    23
  .check_max_tsmd(max_tsmd)
  threshold <- 0.444 * max_tsmd

  ab_map <- .cb_rothc_ab_by_regime(
    dt,
    ord,
    counts,
    profiles,
    class_water,
    a,
    wmp,
    max_tsmd,
    threshold,
    n_grp,
    n_months
  )

  curve_vecs <- .cbp_cover_curve_vecs()
  mfp_idx <- NULL
  nat_vec <- if (has_nat) {
    tmp <- counts[, .(lon, lat, year)]
    tmp[nat_dt, nc_val := i.natural_cover, on = c("lon", "lat", "year")]
    tmp$nc_val
  } else {
    NULL
  }
  crop_dt <- if (has_crop) data.table::as.data.table(crop_lookup) else NULL
  grid_keys <- if (has_crop) dt[ord, .(lon, lat, year, month)] else NULL
  n_prof <- nrow(profiles)
  mod_list <- vector("list", n_prof)
  for (p in seq_len(n_prof)) {
    ck <- profiles$.cover_key[[p]]
    reg <- ab_map$profile_reg[[p]]
    ab <- ab_map$ab[[reg]]

    curve_k <- .cb_curve_key(ck)
    c_vec <- curve_vecs[[curve_k]] %||% numeric(12L)
    const_curve <- all(c_vec == c_vec[[1L]])
    if (const_curve) {
      cover <- c_vec[[1L]]
    } else {
      if (is.null(mfp_idx)) {
        mfp_idx <- .cb_mfp_index_matrix(temp, month_mat)
        if (is.null(mfp_idx)) {
          return(NULL)
        }
      }
      cover <- matrix(c_vec[mfp_idx], nrow = n_grp, ncol = n_months)
    }

    if (has_nat && tolower(ck) == "natural") {
      base_c <- if (length(cover) == 1L) rep(cover, n_grp) else cover
      if (length(base_c) == n_grp) {
        cover <- data.table::fifelse(!is.na(nat_vec), nat_vec, base_c)
      } else {
        ov <- !is.na(nat_vec)
        if (any(ov)) {
          cover[ov, ] <- nat_vec[ov]
        }
      }
    }

    if (has_crop) {
      cp <- .cb_cover_profile(ck)
      sub_crop <- crop_dt[.crop_profile == cp]
      if (nrow(sub_crop) > 0L) {
        if (length(cover) == 1L || is.null(dim(cover))) {
          cover <- matrix(cover, nrow = n_grp, ncol = n_months)
        }
        m_dt <- data.table::copy(grid_keys)
        m_dt[
          sub_crop,
          cc_val := i.cropland_cover,
          on = c("lon", "lat", "year", "month")
        ]
        cc_mat <- matrix(
          m_dt$cc_val,
          nrow = n_grp,
          ncol = n_months,
          byrow = TRUE
        )
        ov <- !is.na(cc_mat)
        if (any(ov)) {
          cover[ov] <- cc_mat[ov]
        }
      }
    }

    cover_factor <- 0.6 + 0.4 * (1 - cover)
    mod_list[[p]] <- rowMeans(ab * cover_factor, na.rm = TRUE)
  }

  out <- counts[rep.int(seq_len(n_grp), n_prof)]
  out[, `:=`(
    .cover_key = rep(profiles$.cover_key, each = n_grp),
    .irrigated = rep(profiles$.irrigated, each = n_grp),
    climate_modifier = unlist(mod_list, use.names = FALSE)
  )]
  .ma_dt_to_tibble(out)
}

.cbp_cover_curve_vecs <- function() {
  curve <- whep::soc_soil_cover_curve
  lu <- stringr::str_to_lower(curve$land_use)
  pos <- as.integer(curve$months_from_peak) + 6L
  cov <- curve$soil_cover
  classes <- unique(lu)
  out <- vector("list", length(classes))
  names(out) <- classes
  for (cl in classes) {
    v <- numeric(12L)
    idx <- which(lu == cl & pos >= 1L & pos <= 12L)
    v[pos[idx]] <- cov[idx]
    out[[cl]] <- v
  }
  out
}

.cb_rothc_b <- function(balance, max_tsmd, threshold) {
  n_grp <- nrow(balance)
  n_months <- ncol(balance)
  tsmd <- matrix(NA_real_, nrow = n_grp, ncol = n_months)
  tsmd[, 1L] <- pmax.int(pmin.int(balance[, 1L], 0), max_tsmd)
  if (n_months > 1L) {
    for (m in 2L:n_months) {
      tsmd[, m] <- pmax.int(
        pmin.int(tsmd[, m - 1L] + balance[, m], 0),
        max_tsmd
      )
    }
  }
  denom <- max_tsmd - threshold
  b <- 0.2 + 0.8 * (max_tsmd - tsmd) / denom
  wet <- !is.na(tsmd) & tsmd > threshold
  if (any(wet)) {
    b[wet] <- 1
  }
  low <- !is.na(b) & b < 0.2
  if (any(low)) {
    b[low] <- 0.2
  }
  b
}

.cb_rothc_ab_by_regime <- function(
  dt,
  ord,
  counts,
  profiles,
  class_water,
  a,
  wmp,
  max_tsmd,
  threshold,
  n_grp,
  n_months
) {
  has_water <- all(c("precip_mm", "pet_mm") %in% names(dt))
  is_nat <- tolower(profiles$.cover_key) == "natural"
  regime <- has_water &&
    !is.null(class_water) &&
    identical(class_water$method, "regime")

  if (!has_water) {
    return(list(
      ab = list(cell = a * .cb_rothc_b(wmp, max_tsmd, threshold)),
      profile_reg = rep("cell", nrow(profiles))
    ))
  }

  precip <- matrix(
    dt$precip_mm[ord],
    nrow = n_grp,
    ncol = n_months,
    byrow = TRUE
  )
  pet <- matrix(dt$pet_mm[ord], nrow = n_grp, ncol = n_months, byrow = TRUE)
  rain <- precip - pet

  if (!regime) {
    profile_reg <- ifelse(is_nat, "rain", "cell")
    needed <- unique(profile_reg)
    ab <- list()
    if ("cell" %in% needed) {
      ab$cell <- a * .cb_rothc_b(wmp, max_tsmd, threshold)
    }
    if ("rain" %in% needed) {
      ab$rain <- a * .cb_rothc_b(rain, max_tsmd, threshold)
    }
    return(list(ab = ab, profile_reg = profile_reg))
  }

  ifrac_keys <- intersect(
    intersect(c("lon", "lat", "polity_code", "year"), names(counts)),
    names(class_water$irrigated_frac)
  )
  if_dt <- data.table::as.data.table(class_water$irrigated_frac)[,
    .(.irrigated_frac = sum(irrigated_frac)),
    by = ifrac_keys
  ]
  tmp <- counts[, ifrac_keys, with = FALSE]
  tmp[if_dt, .irrigated_frac := i..irrigated_frac, on = ifrac_keys]
  ifrac <- data.table::fcoalesce(tmp$.irrigated_frac, 0)
  pos <- ifrac > 0

  profile_reg <- ifelse(
    is_nat,
    "rain",
    ifelse(profiles$.irrigated, "irrig", "non_irrig")
  )
  needed <- unique(profile_reg)
  ab <- list()
  if ("rain" %in% needed) {
    ab$rain <- a * .cb_rothc_b(rain, max_tsmd, threshold)
  }
  if ("non_irrig" %in% needed) {
    w_non <- wmp
    if (any(pos)) {
      w_non[pos, ] <- rain[pos, ]
    }
    ab$non_irrig <- a * .cb_rothc_b(w_non, max_tsmd, threshold)
  }
  if ("irrig" %in% needed) {
    w_irr <- wmp
    if (any(pos)) {
      w_irr[pos, ] <- rain[pos, ] + (wmp[pos, ] - rain[pos, ]) / ifrac[pos]
    }
    ab$irrig <- a * .cb_rothc_b(w_irr, max_tsmd, threshold)
  }
  list(ab = ab, profile_reg = profile_reg)
}

.cb_mfp_index_matrix <- function(temp_mat, month_mat) {
  t_work <- temp_mat
  if (anyNA(t_work)) {
    if (any(rowSums(is.na(t_work)) == ncol(t_work))) {
      return(NULL)
    }
    t_work[is.na(t_work)] <- -Inf
  }
  peak_col <- max.col(t_work, ties.method = "first")
  peak_m <- month_mat[cbind(seq_len(nrow(temp_mat)), peak_col)]
  raw <- as.integer(month_mat) - as.integer(peak_m)
  low <- raw < -5L
  if (any(low)) {
    raw[low] <- raw[low] + 12L
  }
  high <- raw > 6L
  if (any(high)) {
    raw[high] <- raw[high] - 12L
  }
  out <- raw + 6L
  dim(out) <- dim(month_mat)
  out
}

.cb_other_model_chunk_fast <- function(
  climate,
  model,
  keys,
  land_use_classes,
  natural_cover = NULL,
  cropland_cover = NULL
) {
  if (!model %in% c("icbm", "amg", "century", "lpjml") || nrow(climate) == 0L) {
    return(NULL)
  }
  drivers <- .soc_climate_drivers(model)
  if (!all(c(keys, "month", drivers) %in% names(climate))) {
    return(NULL)
  }
  profile_of <- .cb_profile_of(land_use_classes)
  profiles <- unique(
    data.table::as.data.table(profile_of)[, .(.cover_key, .irrigated)]
  )
  if (nrow(profiles) == 0L) {
    return(NULL)
  }

  dt <- .cb_shallow_dt(climate)
  dt[, .grp := .GRP, by = keys]
  grp_counts <- tabulate(dt$.grp)
  if (length(grp_counts) == 0L || any(grp_counts != grp_counts[[1L]])) {
    return(NULL)
  }
  n_months <- grp_counts[[1L]]
  if (n_months < 1L) {
    return(NULL)
  }
  n_grp <- length(grp_counts)
  ord <- order(dt$.grp, dt$month, method = "radix")
  first_idx <- ord[seq.int(1L, length(ord), by = n_months)]
  counts <- dt[first_idx, keys, with = FALSE]

  prod_vec <- switch(
    model,
    century = {
      t_f <- .century_temperature_factor(dt$temp_c[ord])
      w_f <- 1 / (1 + 30 * exp(-8.5 * (dt$precip_mm[ord] / dt$pet_mm[ord])))
      t_f * w_f
    },
    amg = {
      .amg_temperature_factor(dt$temp_c[ord]) *
        .amg_moisture_factor(dt$water_balance_mm[ord])
    },
    lpjml = {
      g <- .lpjml_temperature_factor(dt$temp_soil_c[ord])
      f <- .lpjml_moisture_factor(dt$theta[ord])
      pmin.int(pmax.int(g * f, 0), 1)
    },
    icbm = {
      tc <- dt$temp_c[ord]
      re_temp <- data.table::fifelse(
        tc < -3.78,
        0,
        (tc + 3.78)^2 / (30 + 3.78)^2
      )
      re_wat <- .icbm_moisture_factor(
        dt$theta[ord],
        dt$t_field[ord],
        dt$t_wilt[ord],
        dt$porosity[ord]
      )
      re_temp * re_wat / 0.1056855
    }
  )

  mod_mat <- matrix(prod_vec, nrow = n_grp, ncol = n_months, byrow = TRUE)
  mod <- rowMeans(mod_mat, na.rm = TRUE)
  n_prof <- nrow(profiles)
  out <- counts[rep.int(seq_len(n_grp), n_prof)]
  out[, `:=`(
    .cover_key = rep(profiles$.cover_key, each = n_grp),
    .irrigated = rep(profiles$.irrigated, each = n_grp),
    climate_modifier = rep.int(mod, n_prof)
  )]
  .ma_dt_to_tibble(out)
}

# The RothC/HSOC climate modifier for EVERY cell-year at once.
#
# The per-group path calls .cb_year_climate_modifier() once per
# (cell, year, land_use) -- ~1.2e6 groups over five years -- and each call
# allocates a list, dispatches rlang::has_name(), and runs purrr::accumulate()
# over twelve months. Profiling put ~20% of the march in tidyverse per-group
# machinery and ~9% in the accumulate, with no single line above 4.9%: the cost
# is dispatch, not arithmetic (#630).
#
# The topsoil-moisture-deficit recurrence is sequential over MONTHS but
# independent across CELLS, so the loop inverts: twelve vectorised steps over all
# groups, instead of ~1.2e6 twelve-step accumulations. The arithmetic below is
# the same as soc_rate_modifier_rothc() and .rothc_moisture_factor(), kept
# deliberately line-for-line comparable with them.
#
# Returns NULL -- deferring to the per-group path -- when this cannot be trusted:
# a non-RothC model, a missing driver, or ragged groups (unequal month counts),
# where the matrix reshape would silently misalign months across cells.
.cb_rothc_modifier_vectorised <- function(prepared, model, group_keys) {
  if (!model %in% c("hsoc", "rothc")) {
    return(NULL)
  }
  drivers <- c("temp_c", "water_minus_pet_mm", "clay_pct", "soil_cover")
  if (!all(purrr::map_lgl(drivers, \(d) rlang::has_name(prepared, d)))) {
    return(NULL)
  }
  if (!rlang::has_name(prepared, "month")) {
    return(NULL)
  }

  dt <- data.table::as.data.table(prepared)
  # Number the groups by FIRST APPEARANCE, and order by that rather than by the
  # key columns, so the output row order matches the per-group path exactly.
  # Sorted order would carry the same values, but it reaches the downstream
  # aggregates in a different sequence, and floating-point addition is not
  # associative: it perturbed mineralization/rate/son_change by ~1e-15 -- small,
  # but this change has to be a no-op, not nearly one.
  dt[, ".grp" := .GRP, by = group_keys]
  data.table::setorderv(dt, c(".grp", "month"))
  counts <- dt[, list(.n = .N), by = c(group_keys, ".grp")]
  data.table::setorderv(counts, ".grp")
  if (data.table::uniqueN(counts$.n) != 1L) {
    return(NULL)
  }
  n_months <- counts$.n[[1L]]
  if (n_months < 1L) {
    return(NULL)
  }

  # byrow: rows are groups, columns months, matching the sort above.
  temp <- .cb_month_matrix(dt$temp_c, n_months)
  balance <- .cb_month_matrix(dt$water_minus_pet_mm, n_months)
  cover <- .cb_month_matrix(dt$soil_cover, n_months)
  # clay is a per-group scalar; the per-group path takes dplyr::first().
  clay <- .cb_month_matrix(dt$clay_pct, n_months)[, 1L]

  a <- 47.91 / (1 + exp(106.06 / (temp + 18.27)))
  cold <- !is.na(temp) & temp <= -18.27
  if (any(cold)) {
    a[cold] <- 0
  }

  max_tsmd <- .soc_topsoil_depth_m() *
    100 *
    (-(20 + 1.3 * clay - 0.01 * clay^2)) /
    23
  .check_max_tsmd(max_tsmd)

  threshold <- 0.444 * max_tsmd
  b <- .cb_rothc_b(balance, max_tsmd, threshold)

  cover_factor <- 0.6 + 0.4 * (1 - cover)

  # Reduce with the same mean() the scalar path calls, NOT rowMeans(). mean()
  # accumulates in long double and applies a second-pass correction that
  # rowMeans() omits, so the two disagree by 1 ulp roughly once in 3e5 rows --
  # rare enough to survive a 200-group test, but with ~1.2e6 cell-years it hits,
  # and the march amplifies it to ~1e-15 in mineralization and ~1e-13 in
  # son_change. Replicating the correction in R does not help: R arithmetic is
  # double, not long double, and lands further away than rowMeans does. At ~3 s
  # per million groups against the ~200 s this function saves, calling the real
  # mean() is the cheap way to stay exact. Do not "optimise" this to rowMeans().
  products <- a * b * cover_factor
  modifier <- vapply(
    seq_len(nrow(products)),
    function(i) mean(products[i, ], na.rm = TRUE),
    numeric(1)
  )

  out <- counts[, group_keys, with = FALSE]
  out[, "climate_modifier" := modifier]
  # as.data.frame() first: as_tibble() on a data.table carries its
  # .internal.selfref pointer out as an attribute, which makes the result
  # compare unequal to the per-group path under all.equal() despite every
  # column being identical.
  tibble::as_tibble(as.data.frame(out))
}

.cb_month_matrix <- function(x, n_months) {
  matrix(x, ncol = n_months, byrow = TRUE)
}

# get_soc_climate_drivers() already embeds clay_pct in its own output (RothC/
# HSOC need it as a climate driver too); joining the separately-supplied `clay`
# on top would silently suffix both to clay_pct.x/clay_pct.y and break the
# .data$clay_pct read, so only join `clay` in when `climate` lacks it.
.cb_join_clay <- function(climate, clay) {
  if (rlang::has_name(climate, "clay_pct")) {
    climate
  } else {
    dplyr::left_join(climate, clay, by = c("lon", "lat"))
  }
}

# Cross the monthly climate rows with every land-use class present in the
# cell-year and attach each class's monthly vegetated soil-cover fraction. For
# cropland the fraction follows the generic crop growth-stage canopy curve
# (`whep::soc_soil_cover_curve`) aligned so the peak-canopy (mid-season) month is
# the cell-year's warmest month, with the remaining fallow/off-season months at
# a low bare-soil cover; grassland and natural carry a sustained perennial cover
# year-round. A class absent from the curve table (e.g. urban) defaults to bare
# soil (soil_cover 0), preserving the prior behaviour for those classes.
.cb_attach_soil_cover <- function(
  climate,
  land_use_classes,
  natural_cover = NULL,
  cropland_cover = NULL,
  expand = TRUE
) {
  profile_of <- .cb_profile_of(land_use_classes)
  # Crossed by MODIFIER KEY, not by class, and it STAYS that way until after
  # the modifier has been reduced (`.cb_expand_to_classes()` does the
  # expansion). The modifier depends on the class only through its cover
  # profile and whether it is irrigated, so 88 crop-group classes collapse to
  # about seven distinct keys. Expanding first and reducing after multiplied
  # the largest table in the balance ~12-fold and then discarded the surplus
  # at the join -- the comment here used to claim the saving the code did not
  # make, and a 2020 grid run spent 4.5 h of CPU without completing.
  by_cols <- intersect(c("lon", "lat", "polity_code", "year"), names(climate))
  base_clim <- dplyr::select(climate, -dplyr::any_of("soil_cover"))
  base_clim$months_from_peak <- .cb_months_from_peak_vec(base_clim, by_cols)
  base_clim |>
    tidyr::crossing(
      dplyr::distinct(dplyr::select(profile_of, ".cover_key", ".irrigated"))
    ) |>
    dplyr::mutate(.curve_key = .cb_curve_key(.data$.cover_key)) |>
    dplyr::left_join(
      whep::soc_soil_cover_curve |>
        dplyr::mutate(land_use = stringr::str_to_lower(.data$land_use)),
      by = c(".curve_key" = "land_use", "months_from_peak")
    ) |>
    dplyr::select(-".curve_key") |>
    dplyr::mutate(soil_cover = dplyr::coalesce(.data$soil_cover, 0)) |>
    .cb_apply_natural_cover(natural_cover, key = ".cover_key") |>
    .cb_apply_crop_cover(cropland_cover, key = ".cover_key") |>
    .cb_cover_expand(profile_of, expand)
}

.cb_months_from_peak_vec <- function(climate, by_cols) {
  n <- nrow(climate)
  if (n == 0L) {
    return(numeric(0L))
  }
  if (
    !rlang::has_name(climate, "temp_c") ||
      !rlang::has_name(climate, "month")
  ) {
    return(rep(NA_real_, n))
  }
  dt <- .cb_shallow_dt(
    .cb_select_cols(climate, c(by_cols, "month", "temp_c"))
  )
  dt[, .grp := .GRP, by = by_cols]
  counts <- tabulate(dt$.grp)
  if (
    length(counts) > 0L && all(counts == counts[[1L]]) && counts[[1L]] >= 1L
  ) {
    n_m <- counts[[1L]]
    n_g <- length(counts)
    ord <- order(dt$.grp, method = "radix")
    t_mat <- matrix(dt$temp_c[ord], nrow = n_g, ncol = n_m, byrow = TRUE)
    m_mat <- matrix(dt$month[ord], nrow = n_g, ncol = n_m, byrow = TRUE)
    idx_mat <- .cb_mfp_index_matrix(t_mat, m_mat)
    if (!is.null(idx_mat)) {
      mfp_ord <- as.double(as.vector(t(idx_mat)) - 6L)
      out <- numeric(n)
      out[ord] <- mfp_ord
      return(out)
    }
  }
  dt[, months_from_peak := .cb_months_from_peak(month, temp_c), by = by_cols]
  dt$months_from_peak
}

# `expand = TRUE` returns the per-CLASS rows this has always returned, which is
# what a caller wanting one row per class-month expects. The modifier chain
# passes FALSE and stays on the ~7 profile-regime keys until the reduction is
# done, which is the whole point of keying by profile in the first place.
.cb_cover_expand <- function(covered, profile_of, expand) {
  if (!isTRUE(expand)) {
    return(covered)
  }
  covered |>
    dplyr::inner_join(
      profile_of,
      by = c(".cover_key", ".irrigated"),
      relationship = "many-to-many"
    ) |>
    dplyr::select(-".cover_key", -".irrigated")
}

# Class -> (cover profile, irrigated) -- the only two things the climate
# modifier reads off a class. `.natural` is not a third: "natural" is its own
# cover profile, so the profile already carries it. Irrigation IS a third
# property because woody crop groups of BOTH regimes share the
# `woody_cropland` profile, so the profile alone cannot tell them apart.
.cb_profile_of <- function(land_use_classes) {
  classes <- unique(land_use_classes)
  tibble::tibble(
    land_use = classes,
    .cover_key = .cb_cover_profile(classes),
    .irrigated = .soc_is_irrigated_class(classes)
  )
}

# Expand a modifier that was reduced per (cell-year, cover profile, irrigated)
# out to the classes those keys stand for. Every class sharing a key gets the
# same modifier, which is exactly what computing it per class produced -- the
# modifier has no other class dependence.
.cb_expand_to_classes <- function(modifier, land_use_classes) {
  .cb_profile_of(land_use_classes) |>
    dplyr::inner_join(
      modifier,
      by = c(".cover_key", ".irrigated"),
      relationship = "many-to-many"
    ) |>
    dplyr::select(-".cover_key", -".irrigated")
}

# The soil-cover profile a class follows. Plain cropland follows the annual
# crop curve (and the pooled crop-calendar override); herbaceous crop groups
# follow it per irrigation regime (`cropland_rainfed`, `cropland_irrigated`),
# which only differs from plain cropland once a per-regime crop calendar is
# supplied; woody crop groups follow a perennial cover; grassland and natural
# keep their own rows. Anything else keeps its lowercase label and, absent
# from the curve, runs bare -- the previous behaviour for urban. Idempotent:
# a profile maps to itself, so a lookup can be keyed on it twice.
.cb_cover_profile <- function(land_use) {
  key <- stringr::str_to_lower(land_use)
  crop <- .soc_is_cropland(key)
  herb <- crop & stringr::str_detect(key, "_herbaceous$")
  woody <- crop & !herb & key != "cropland"
  dplyr::case_when(
    key %in% .cb_cover_profiles ~ key,
    woody ~ "woody_cropland",
    herb & stringr::str_starts(key, "cropland_irrigated_") ~
      "cropland_irrigated",
    herb ~ "cropland_rainfed",
    crop ~ "cropland",
    TRUE ~ key
  )
}

.cb_cover_profiles <- c(
  "cropland",
  "cropland_rainfed",
  "cropland_irrigated",
  "woody_cropland"
)

# The curve row a profile reads: the two regime profiles share cropland's.
.cb_curve_key <- function(profile) {
  dplyr::if_else(
    profile %in% c("cropland_rainfed", "cropland_irrigated"),
    "cropland",
    profile
  )
}

# Replace natural land's constant soil cover with the cover LPJmL grew.
#
# `soc_soil_cover_curve` gives natural land 0.85 in every month of every
# cell, so the RothC plant-retainment term 0.6 + 0.4 * (1 - cover) is a fixed
# 0.66 in the Sahel and in the Amazon alike. Measured against LPJmL foliar
# projective cover, that constant is close on the MEAN (0.858 in 1901 rising
# to 0.884 in 2023) and wrong in the DISTRIBUTION: the median natural cell is
# fully covered at 1.000 and the 5th percentile is bare at ~0.00, so 0.85 sits
# between two states that between them hold most of the land.
#
# The tail is what matters. In a near-bare cell the retainment factor goes
# 0.66 -> 1.00, decomposition runs half again as fast and equilibrium carbon
# falls about a third -- and those arid cells are exactly where the model is
# furthest from observation (tropical grass 3.05x, temperate grass 2.55x,
# against tundra at 1.88x). Global mean effect ~1.8%; per cell 0.66x to 1.10x.
#
# Managed grassland necessarily stays on the curve: `fpc.nc` carries the
# natural stand only, so there is no measured cover for it to use.
#
# A NULL layer leaves every class on the curve, which is the previous
# behaviour exactly.
# Replace cropland's curve cover with the cover its crop calendar implies.
#
# soc_soil_cover_curve gives cropland a real season, but anchors it to the
# cell-year's WARMEST month as a stand-in for peak canopy. Measured at 2010
# over 18,548 cropland cells, the area-weighted crop mid-season falls in the
# warmest month in 5.2% of them and three or more months away in 51.0%, a
# median absolute offset of three months. That is a timing error, not a level
# one -- the curve averages 0.254 cover against the calendar's 0.343 -- so it
# shows up as modelled canopy over real fallow rather than as a wrong annual
# mean.
#
# Keyed on month as well as year, unlike the natural override: the natural
# layer is one cover per cell-year, this one is twelve.
.cb_apply_crop_cover <- function(prepared, cropland_cover, key = "land_use") {
  if (
    is.null(cropland_cover) ||
      nrow(cropland_cover) == 0L ||
      !rlang::has_name(prepared, "year")
  ) {
    return(prepared)
  }
  lookup <- .cb_crop_cover_lookup(cropland_cover)
  prepared |>
    dplyr::mutate(.crop_profile = .cb_cover_profile(.data[[key]])) |>
    dplyr::left_join(
      lookup,
      by = c("lon", "lat", "year", "month", ".crop_profile")
    ) |>
    dplyr::mutate(
      soil_cover = dplyr::if_else(
        !is.na(.data$cropland_cover),
        .data$cropland_cover,
        .data$soil_cover
      )
    ) |>
    dplyr::select(-"cropland_cover", -".crop_profile")
}

# One cover per cell-month and annual-crop profile. A pooled layer (no
# `regime` column, the `read_lpjml_crop_cover()` default) serves plain
# cropland and both herbaceous regime profiles alike. A per-regime layer
# (`by = "regime"`) serves `cropland_rainfed` and `cropland_irrigated` from
# their own bands, and plain cropland from the two pooled by cropped area --
# the same number the pooled read would have given.
.cb_crop_cover_lookup <- function(cropland_cover) {
  annual <- setdiff(.cb_cover_profiles, "woody_cropland")
  if (!rlang::has_name(cropland_cover, "regime")) {
    .check_columns(
      cropland_cover,
      c("lon", "lat", "year", "month", "cropland_cover"),
      "data$cropland_cover"
    )
    pooled <- cropland_cover |>
      dplyr::select("lon", "lat", "year", "month", "cropland_cover") |>
      dplyr::distinct()
    return(tidyr::crossing(pooled, .crop_profile = annual))
  }
  .check_columns(
    cropland_cover,
    c(
      "lon",
      "lat",
      "year",
      "month",
      "regime",
      "cropped_frac",
      "cropland_cover"
    ),
    "data$cropland_cover"
  )
  unknown <- setdiff(unique(cropland_cover$regime), c("rainfed", "irrigated"))
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{.arg data$cropland_cover} carries unknown regime{?s} {.val {unknown}}.",
      i = "Expected {.val rainfed} and {.val irrigated}, as
           {.fn read_lpjml_crop_cover} with {.code by = \"regime\"} writes."
    ))
  }
  per_regime <- cropland_cover |>
    dplyr::select(
      "lon",
      "lat",
      "year",
      "month",
      "regime",
      "cropped_frac",
      "cropland_cover"
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(.crop_profile = paste0("cropland_", .data$regime))
  pooled <- per_regime |>
    dplyr::summarise(
      cropland_cover = {
        w_sum <- sum(.data$cropped_frac)
        if (is.finite(w_sum) && w_sum > 0) {
          stats::weighted.mean(.data$cropland_cover, .data$cropped_frac)
        } else {
          NA_real_
        }
      },
      .by = c("lon", "lat", "year", "month")
    ) |>
    dplyr::mutate(.crop_profile = "cropland")
  dplyr::bind_rows(
    dplyr::select(per_regime, -"regime", -"cropped_frac"),
    pooled
  )
}

.cb_prepare_natural_cover <- function(natural_cover) {
  .check_columns(
    natural_cover,
    c("lon", "lat", "year", "natural_cover"),
    "data$natural_cover"
  )
  nc <- dplyr::distinct(.cb_select_cols(
    natural_cover,
    c("lon", "lat", "year", "natural_cover")
  ))
  nc_dt <- .cb_shallow_dt(nc)
  if (anyDuplicated(nc_dt, by = c("lon", "lat", "year")) > 0L) {
    cli::cli_abort(
      c(
        "{.code data$natural_cover} has conflicting duplicate rows on
         {.field (lon, lat, year)}.",
        i = "Supply at most one {.field natural_cover} value per cell-year."
      ),
      class = "whep_carbon_duplicate_keys"
    )
  }
  nc_dt
}

.cb_apply_natural_cover <- function(prepared, natural_cover, key = "land_use") {
  if (
    is.null(natural_cover) ||
      nrow(natural_cover) == 0L ||
      !rlang::has_name(prepared, "year")
  ) {
    return(prepared)
  }
  nc_tbl <- .cb_dt_to_tibble(.cb_prepare_natural_cover(natural_cover))
  prepared |>
    dplyr::left_join(nc_tbl, by = c("lon", "lat", "year")) |>
    dplyr::mutate(
      soil_cover = dplyr::if_else(
        stringr::str_to_lower(.data[[key]]) == "natural" &
          !is.na(.data$natural_cover),
        .data$natural_cover,
        .data$soil_cover
      )
    ) |>
    dplyr::select(-"natural_cover")
}

# Put natural land back on its rainfed water balance.
#
# `water_minus_pet_mm` arrives from the drivers as a CELL-level surplus that
# already includes the cell's irrigation -- `(precip_mm + irrig_mm) - pet_mm`
# at R/water_balance.R:829 -- while this modifier table is built per land-use
# class. Leaving it untouched therefore waters the natural vegetation of every
# irrigated cell with water it never received, raising its moisture term and
# so its decomposition rate. Natural land is returned to `precip_mm - pet_mm`,
# which the driver table carries because `precip_mm` is precipitation alone
# (R/water_balance.R:156-157).
#
# Cropland and managed grassland keep the cell-level value: dividing the
# cell's irrigation between them, and between each one's rainfed and irrigated
# stands, needs a per-crop irrigation layer, and the LPJmL run exposes
# irrigation either monthly (`mirrig`, no crop dimension) or per crop
# (`cft_nir`, annual), never both.
#
# The moisture term is concave -- capped at 1 once the soil is wet -- so
# spreading a cell's irrigation evenly is not neutral: it overstates the mean
# response relative to concentrating it where the water actually goes.
#
# A climate table lacking `precip_mm`/`pet_mm` cannot separate rain from
# irrigation (the precomputed-`climate_modifier` path, or a caller supplying
# only the RothC drivers). It is passed through exactly as supplied rather
# than guessed at.
#
# `class_water = "regime"` (a spec from `.cb_class_water_spec()`) goes one step
# further once crop GROUPS are marched: the cell's applied irrigation, which
# the driver carries as a cell-mean depth, is concentrated on the irrigated
# groups in proportion to their share of the cell (`irrigated_frac`), and
# every other class -- rainfed groups, grassland, natural -- runs on rain
# alone. The area-weighted mean over classes still equals the cell value, so
# no water is created or lost; it is only put where it was applied. A
# cell-year with irrigation but no irrigated class (cropland that stayed
# unsplit) keeps the `"cell"` rule, so its irrigation is not dropped.
.cb_attach_class_water <- function(prepared, class_water = NULL) {
  # Keyed on the cover profile and the irrigation flag rather than on
  # `land_use`, because the rows are profile-keyed until the modifier has been
  # reduced. Both properties are exactly what the rule read off the class:
  # "natural" is its own profile, and `.irrigated` already travels with the
  # key (woody classes of both regimes share one profile, so it must).
  needed <- c("precip_mm", "pet_mm", "water_minus_pet_mm")
  keyed <- rlang::has_name(prepared, ".cover_key") &&
    rlang::has_name(prepared, ".irrigated")
  if (!keyed && !rlang::has_name(prepared, "land_use")) {
    return(prepared)
  }
  if (!all(purrr::map_lgl(needed, \(x) rlang::has_name(prepared, x)))) {
    return(prepared)
  }
  # Works on either keying. The modifier chain hands it profile-keyed rows;
  # a caller with per-class rows (and every existing test) gets the same rule
  # by deriving the two properties from the class.
  if (!keyed) {
    prepared <- dplyr::mutate(
      prepared,
      .cover_key = .cb_cover_profile(.data$land_use),
      .irrigated = .soc_is_irrigated_class(.data$land_use),
      .derived_keys = TRUE
    )
  }
  regime <- !is.null(class_water) && identical(class_water$method, "regime")
  out <- prepared |>
    .cb_join_irrigated_frac(if (regime) class_water$irrigated_frac) |>
    dplyr::mutate(
      .rain = .data$precip_mm - .data$pet_mm,
      .irrig = .data$water_minus_pet_mm - .data$.rain,
      .natural = stringr::str_to_lower(.data$.cover_key) == "natural",
      water_minus_pet_mm = dplyr::case_when(
        .data$.irrigated_frac > 0 & .data$.irrigated ~
          .data$.rain + .data$.irrig / .data$.irrigated_frac,
        .data$.irrigated_frac > 0 ~ .data$.rain,
        .data$.natural ~ .data$.rain,
        TRUE ~ .data$water_minus_pet_mm
      )
    ) |>
    dplyr::select(
      -".rain",
      -".irrig",
      -".natural",
      -".irrigated_frac"
    )
  if (rlang::has_name(out, ".derived_keys")) {
    out <- dplyr::select(out, -".derived_keys", -".cover_key", -".irrigated")
  }
  out
}

# Attach each cell-year's irrigated share of the cell as `.irrigated_frac`;
# zero everywhere when no spec is given (the `"cell"` rule) or where the
# cell-year has no irrigated class. Joined on whichever of the four keys the
# table carries, so the year-less equilibrium normal joins on the cell alone.
.cb_join_irrigated_frac <- function(prepared, irrigated_frac) {
  if (is.null(irrigated_frac)) {
    return(dplyr::mutate(prepared, .irrigated_frac = 0))
  }
  keys <- intersect(
    intersect(c("lon", "lat", "polity_code", "year"), names(prepared)),
    names(irrigated_frac)
  )
  share <- irrigated_frac |>
    dplyr::summarise(
      .irrigated_frac = sum(.data$irrigated_frac),
      .by = dplyr::all_of(keys)
    )
  prepared |>
    dplyr::left_join(share, by = keys) |>
    dplyr::mutate(.irrigated_frac = dplyr::coalesce(.data$.irrigated_frac, 0))
}

# The per-class water rule as a spec the modifier chain carries: the method
# and, for `"regime"`, each cell-year's irrigated share of the cell from the
# class table's area fractions. NULL for `"cell"`, the status quo.
.cb_class_water_spec <- function(method, classes) {
  if (is.null(method) || method != "regime") {
    return(NULL)
  }
  irrigated <- classes |>
    dplyr::filter(.soc_is_irrigated_class(.data$land_use)) |>
    dplyr::summarise(
      irrigated_frac = sum(.data$frac),
      .by = c("lon", "lat", "polity_code", "year")
    )
  list(method = "regime", irrigated_frac = irrigated)
}

# `"regime"` needs classes that can carry the irrigation; without crop groups
# there are none and the option would silently do nothing, so it is refused.
.cb_check_class_water <- function(class_water, crop_groups) {
  class_water <- rlang::arg_match(class_water, c("cell", "regime"))
  if (class_water == "regime" && identical(crop_groups$method, "none")) {
    cli::cli_abort(c(
      "{.arg class_water} = {.val regime} needs crop groups to carry the
       irrigation.",
      i = "Pass {.code crop_groups = list(method = \"rotation_groups\")},
           or keep {.arg class_water} = {.val cell}."
    ))
  }
  class_water
}
# Signed month offset of each month from the cell-year's warmest (peak-canopy)
# month, on a 12-month circle mapped to -5..6 (0 = the warmest month). Aligns
# the crop cover curve's mid-season peak to the growing-season temperature peak,
# which auto-handles both hemispheres from the temperature seasonality alone.
.cb_months_from_peak <- function(month, temp_c) {
  idx <- which.max(temp_c)
  if (length(idx) == 0L) {
    return(rep(NA_real_, length(month)))
  }
  peak <- month[idx]
  raw <- (month - peak) %% 12
  dplyr::if_else(raw <= 6, raw, raw - 12L)
}

# Order the monthly climate rows by month within each cell-year so the RothC
# topsoil-moisture-deficit accumulation sees January-to-December sequence.
.cb_arrange_by_month <- function(climate) {
  if (!rlang::has_name(climate, "month")) {
    return(climate)
  }
  if (rlang::has_name(climate, "year")) {
    dplyr::arrange(climate, .data$year, .data$month)
  } else {
    dplyr::arrange(climate, .data$month)
  }
}

# Reduce one cell-year's monthly raw climate drivers to the selected model's
# native climate rate modifier, reusing the same `.soc_climate_modifier()` path
# `calculate_soc_dynamics()` uses so the modifier always matches `model`. Monthly
# driver columns (e.g. temp_c, water_minus_pet_mm) ride in as vectors; the scalar
# covariates (clay_pct, and soil_cover defaulting to 0 = bare soil when absent)
# are supplied alongside. Returns 1 (neutral) when the required drivers are
# absent, mirroring `.soc_climate_modifier()`.
.cb_year_climate_modifier <- function(model, months, clay_pct) {
  drivers <- as.list(months)
  drivers$clay_pct <- clay_pct
  if (!rlang::has_name(months, "soil_cover")) {
    drivers$soil_cover <- 0
  }
  .soc_climate_modifier(model, drivers)
}

# -- Equilibrium + initialisation ---------------------------------------------

# Per-class equilibrium SOC density: run the selected model to steady state
# under each class's carbon input and climate. Reuses calculate_soc_dynamics();
# never reimplements the pool kinetics. One run per distinct input combination.
.cb_equilibrium <- function(model, classes) {
  keep_cols <- intersect(
    c(
      "land_use",
      "c_input_mgc_ha_yr",
      "humified_fraction",
      "climate_modifier",
      "clay_pct",
      "silt_pct"
    ),
    names(classes)
  )
  combos <- dplyr::distinct(classes, dplyr::across(dplyr::all_of(keep_cols)))
  .cb_check_eq_inputs(combos)
  # Models with a closed-form equilibrium compute it vectorised over the
  # distinct combinations rather than running a 5000-year spin-up per
  # combination. At global grain the near-continuous climate/clay values barely
  # dedupe, so the old per-combination trajectory dominated the whole run; the
  # closed form is the exact point that spin-up converges to (see #352).
  #
  # All six models have one wired now, so the spin-up below is unreachable in
  # production. It stays because it is the oracle `test_carbon_balance.R` runs
  # FIVE of the six closed forms against, which is what catches an edited rate
  # constant or pool structure quietly ceasing to be the fixed point of the
  # model's own kinetics -- an equality test on the formula alone cannot. The
  # fall-through stays for the next model added before its closed form is
  # derived.
  #
  # LPJmL is the sixth and is NOT checked this way: its slow pool e-folds in
  # 1,000 / response years, so a 5,000-year spin-up has not converged and
  # would fail the comparison for being the wrong oracle rather than for any
  # defect in the formula. It is guarded instead by the property that defines
  # an equilibrium -- that the trajectory started there stays there.
  #
  # The spin-up also stops being a usable oracle for the other five below a
  # climate modifier of roughly 0.3: at 5,000 years Century breaches its own
  # 1e-4 tolerance near cm 0.27 and ICBM its 1e-3 near cm 0.178, and in both
  # cases it is the trajectory that has not arrived, not the closed form that
  # is wrong. That regime is not exotic -- every closed form scales as
  # 1 / climate_modifier, so it is exactly where the equilibrium is largest,
  # and natural land sits in it.
  closed <- .cb_closed_form_equilibrium(model, combos)
  if (!is.null(closed)) {
    return(.cb_check_equilibrium(dplyr::mutate(combos, soc_eq_mgc_ha = closed)))
  }
  dplyr::mutate(
    combos,
    soc_eq_mgc_ha = purrr::pmap_dbl(
      list(
        .data$c_input_mgc_ha_yr,
        .data$humified_fraction,
        .data$climate_modifier,
        .data$clay_pct
      ),
      \(input, hf, cm, clay) .cb_steady_state(model, input, hf, cm, clay)
    )
  ) |>
    .cb_check_equilibrium()
}

# Every closed-form equilibrium is proportional to 1 / climate_modifier, and
# each model's modifier reaches exactly zero somewhere real: RothC/HSOC at or
# below -18.27 C, ICBM below -3.78 C, AMG below 0 C, Century at or above 45 C.
# A zero there yields Inf (or NaN at zero carbon input), which is not caught
# downstream -- `.cb_init_density()` spreads it over every land-use class in
# the cell through `sum(frac * soc_eq)`, and the march's `fifelse` then reads
# the Inf back as an effective rate of 0, so the cell accumulates carbon
# forever and mineralizes none. Failing here names the cells instead.
.cb_check_eq_inputs <- function(tbl) {
  if (nrow(tbl) == 0L) {
    return(invisible(tbl))
  }
  cm <- tbl$climate_modifier
  bad_cm <- !is.finite(cm) | cm <= 0
  if (any(bad_cm)) {
    cli::cli_abort(
      c(
        "Equilibrium soil carbon is not finite or valid for \\
        {sum(bad_cm)} row{?s}.",
        "i" = "The equilibrium scales as 1 / {.field climate_modifier}, which \\
          must be finite and strictly positive (got \\
          {.val {signif(min(cm[bad_cm]), 3)}} at the worst of them).",
        "x" = "A non-finite or non-positive climate modifier silently \\
          corrupts mineralization, so it is refused rather than marched."
      ),
      class = "whep_carbon_invalid_equilibrium"
    )
  }
  ci <- tbl$c_input_mgc_ha_yr
  bad_ci <- !is.finite(ci) | ci < 0
  if (any(bad_ci)) {
    cli::cli_abort(
      c(
        "Equilibrium soil carbon is not finite or is negative for \\
        {sum(bad_ci)} row{?s}.",
        "i" = "{.field c_input_mgc_ha_yr} must be finite and non-negative \\
          (got {.val {signif(min(ci[bad_ci]), 3)}} at the worst of them)."
      ),
      class = "whep_carbon_invalid_equilibrium"
    )
  }
  invisible(tbl)
}

.cb_check_equilibrium <- function(eq) {
  bad <- !is.finite(eq$soc_eq_mgc_ha) | eq$soc_eq_mgc_ha < 0
  if (!any(bad)) {
    return(eq)
  }
  cli::cli_abort(
    c(
      "Equilibrium soil carbon is not finite or is negative for \\
      {sum(bad)} row{?s}.",
      "i" = "The equilibrium scales as 1 / {.field climate_modifier}, which is \\
        {.val {signif(min(eq$climate_modifier[bad]), 3)}} at the worst of them.",
      "x" = "A non-finite or negative equilibrium silently becomes a cell that \\
        never mineralizes, so it is refused rather than marched."
    ),
    class = "whep_carbon_invalid_equilibrium"
  )
}

# Vectorised closed-form equilibrium SOC density for the models that have one,
# else NULL (caller falls back to the per-combination spin-up). Each formula is
# the fixed point of that model's dynamics under a constant carbon input and
# scalar climate modifier -- the exact stock its 5000-year spin-up relaxes to;
# climate_modifier scales the decomposition rates exactly as the model does.
.cb_closed_form_equilibrium <- function(model, combos) {
  input <- combos$c_input_mgc_ha_yr
  cm <- combos$climate_modifier
  switch(
    model,
    hsoc = .cb_hsoc_equilibrium(
      input,
      combos$humified_fraction,
      cm,
      combos$clay_pct
    ),
    icbm = .cb_icbm_equilibrium(input, cm),
    lpjml = .cb_lpjml_equilibrium(input, cm),
    amg = .cb_amg_equilibrium(input, cm),
    century = .cb_century_equilibrium(
      input,
      cm,
      combos$clay_pct,
      # Present only when the caller supplied a silt layer; NA falls back to
      # the tabulated placeholder inside .century_silt(). `has_name()` rather
      # than `$`: on a tibble a missing column WARNS rather than returning
      # NULL, so `%||%` would fire "Unknown or uninitialised column" on every
      # Century build that has no silt.
      if (rlang::has_name(combos, "silt_pct")) combos$silt_pct else NA
    ),
    rothc = .cb_rothc_equilibrium(
      input,
      cm,
      combos$clay_pct,
      combos$humified_fraction
    ),
    NULL
  )
}

# ICBM: young pool at input / k_y and old pool at h * input / k_o, both rates
# scaled by the climate modifier (see calculate_soc_icbm()). This is the true
# t -> infinity fixed point; it differs from the previous value by up to ~1e-4
# where the slow old pool had not fully converged in the 5000-year spin-up.
.cb_icbm_equilibrium <- function(input, climate_modifier) {
  k_young <- .soc_param("icbm", "young", "decomposition_rate") *
    climate_modifier
  k_old <- .soc_param("icbm", "old", "decomposition_rate") * climate_modifier
  h <- .soc_param("icbm", "transfer", "humification_coefficient")
  input / k_young + h * input / k_old
}

# LPJmL: the two mineral-soil pools at their fixed points. Of the litter
# carbon that DECOMPOSES, (1 - atmfrac) survives respiration and is split
# fastfrac / (1 - fastfrac) between pools decaying at k_fast and k_slow, both
# scaled by the response. Neither pool feeds the other and there is no inert
# term, so the total is just the two fixed points: the soil-bound input --
# the decomposed litter, less the share respired straight to the
# atmosphere -- divided between the pools, the fast share over its rate plus
# the slow share over its rate, all over the response. With the run's
# parameters that comes to 22.25 years.
#
# The distinction matters and this comment used to get it wrong. In LPJmL the
# fraction multiplies the flux LEAVING the litter pool, never the litterfall
# entering it; the two coincide only at litter steady state. Since this is an
# equilibrium expression, using it here is exact -- but the same wording was
# also on the trajectory function, where it is not, and it contradicted
# soc_turnover_params' own description of the parameter. The table was right.
#
# This is algebraically what LPJmL's own equilsoil() converges to once its
# per-layer c_shift weights are summed, because the layer weights are normalised
# to one and the decay rate cancels out of them (Schaphoff et al. 2018
# Eqs. 98-100). The slow pool takes 2% of the input and holds about 45% of the
# stock, which is why LPJmL solves this rather than spinning it up.
.cb_lpjml_equilibrium <- function(input, climate_modifier) {
  k_fast <- .cb_param("lpjml", "fast") * climate_modifier
  k_slow <- .cb_param("lpjml", "slow") * climate_modifier
  fast_share <- .soc_param("lpjml", "soil", "fast_fraction")
  soil_in <- input * (1 - .soc_param("lpjml", "litter", "atmosphere_fraction"))
  soil_in * fast_share / k_fast + soil_in * (1 - fast_share) / k_slow
}

# AMG: active pool at its steady state ca_ss = h * input / k (k scaled by the
# climate modifier); the total adds the inert stable share, giving
# ca_ss / (1 - f_iom) (see calculate_soc_amg()'s steady_state init).
.cb_amg_equilibrium <- function(input, climate_modifier) {
  k <- .soc_param("amg", "active", "decomposition_rate") * climate_modifier
  f_iom <- .soc_param("amg", "stable", "inert_fraction")
  (.amg_default_h() * input / k) / (1 - f_iom)
}

# Century: the 5-pool linear ODE (str, met, act, slw, pas) fixed point. The
# structural/metabolic pools sit at their inflow / rate; the active/slow/passive
# pools solve the 3-way transfer loop (act <-> slw <-> pas) analytically. This
# is the true t -> infinity steady state -- it differs from the previous
# 5000-year `deSolve` value where the very slow passive pool had not converged.
.cb_century_equilibrium <- function(
  input,
  climate_modifier,
  clay_pct,
  silt_pct = NA
) {
  p <- .cb_century_coefs(climate_modifier, clay_pct, silt_pct)
  out_str <- p$fs * input
  out_met <- p$fm * input
  denom <- 1 -
    p$a_slw_act * p$a_act_slw -
    p$a_pas_act * p$a_act_pas -
    p$a_pas_act * p$a_slw_pas * p$a_act_slw
  from_str_met <- p$a_str_act * out_str + p$a_met_act * out_met
  from_slw_loop <- (p$a_slw_act + p$a_pas_act * p$a_slw_pas) *
    p$a_str_slw *
    out_str
  out_act <- (from_str_met + from_slw_loop) / denom
  out_slw <- p$a_str_slw * out_str + p$a_act_slw * out_act
  out_pas <- p$a_act_pas * out_act + p$a_slw_pas * out_slw
  out_str /
    p$k_str +
    out_met / p$k_met +
    out_act / p$k_act +
    out_slw / p$k_slw +
    out_pas / p$k_pas
}

# Vectorised Century rates and inter-pool transfer fractions from the climate
# modifier and clay (mirrors .century_params/.century_texture/.century_rates/
# .century_transfers). fm/fs (metabolic/structural input split) depend only on
# the constant lignin:N ratio, so they are scalars.
.cb_century_coefs <- function(
  climate_modifier,
  clay_pct,
  silt_pct = NA
) {
  ls <- .soc_param("century", "defaults", "lignin_fraction")
  ln <- .soc_param("century", "defaults", "lignin_n_ratio")
  silt <- .century_silt(silt_pct)
  weeks <- .soc_param("century", "all", "weeks_per_year")
  base <- .soc_rates_named("century", "base_rate_weekly")
  txtr <- pmin(pmax(pmin(clay_pct, 100), 0) / 100 + silt / 100, 1)
  f_txtr <- .soc_param("century", "act", "texture_intercept") -
    .soc_param("century", "act", "texture_slope") * txtr
  es <- .soc_param("century", "act", "respiration_intercept") -
    .soc_param("century", "act", "respiration_texture_slope") * txtr
  fm <- .soc_param("century", "met", "metabolic_intercept") -
    .soc_param("century", "met", "metabolic_ln_slope") * ln
  a_act_pas <- .soc_param("century", "act_pas", "transfer_fraction")
  list(
    fm = fm,
    fs = 1 - fm,
    k_str = base[["str"]] * exp(-3 * ls) * weeks * climate_modifier,
    k_met = base[["met"]] * weeks * climate_modifier,
    k_act = base[["act"]] * f_txtr * weeks * climate_modifier,
    k_slw = base[["slw"]] * weeks * climate_modifier,
    k_pas = base[["pas"]] * weeks * climate_modifier,
    a_str_act = (1 - ls) *
      (1 - .soc_param("century", "str_act", "transfer_fraction_const")),
    a_str_slw = ls *
      (1 - .soc_param("century", "str_slw", "transfer_fraction_const")),
    a_met_act = 1 - .soc_param("century", "met_act", "transfer_fraction_const"),
    a_act_slw = 1 - es - a_act_pas,
    a_act_pas = a_act_pas,
    a_slw_act = .soc_param("century", "slw_act", "transfer_fraction"),
    a_slw_pas = .soc_param("century", "slw_pas", "transfer_fraction"),
    a_pas_act = 1 -
      .soc_param("century", "pas_act", "transfer_fraction_const")
  )
}

# RothC: exact fixed point of the monthly sub-step map (Coleman & Jenkinson
# 1996). DPM/RPM sit at their input over the per-sub-step decayed fraction; the
# BIO+HUM feedback closes because the total decomposition flux is
# (c_dpm + c_rpm) / (1 - frac_bio - frac_hum). The inert IOM pool is the Falloon
# (1998) function of the seed stock, matching calculate_soc_rothc(). Uses the
# same sub-step count as the run -- literally the same accessor,
# `.rothc_substeps()`, because two copies of the expression is exactly how
# they came to disagree: `x / 12` and `x * (1 / 12)` round differently, and
# over 49,991 modifiers in [0.001, 5] they split at cm = 4.8000000000000007
# for a 0.14% difference in the equilibrium.
.cb_rothc_equilibrium <- function(
  input,
  climate_modifier,
  clay_pct,
  humified_fraction
) {
  rates <- .soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  n_sub <- .rothc_substeps(rates, climate_modifier, 1 / 12)
  step_dt <- 1 / (12 * n_sub)
  ratio <- .soc_param("rothc", "input", "dpm_rpm_ratio")
  frac_dpm <- ratio / (1 + ratio)
  x <- 1.67 * (1.85 + 1.60 * exp(-0.0786 * clay_pct))
  frac_bio <- 0.46 / (x + 1)
  frac_hum <- 0.54 / (x + 1)
  c_dpm <- input / 12 * frac_dpm / n_sub
  c_rpm <- input / 12 * (1 - frac_dpm) / n_sub
  dpm <- c_dpm / .cb_rothc_decay_frac(rates[["dpm"]], climate_modifier, step_dt)
  rpm <- c_rpm / .cb_rothc_decay_frac(rates[["rpm"]], climate_modifier, step_dt)
  total_dec <- (c_dpm + c_rpm) / (1 - frac_bio - frac_hum)
  bio <- total_dec *
    frac_bio /
    .cb_rothc_decay_frac(rates[["bio"]], climate_modifier, step_dt)
  hum <- total_dec *
    frac_hum /
    .cb_rothc_decay_frac(rates[["hum"]], climate_modifier, step_dt)
  k_fresh <- .cb_param("hsoc", "fresh")
  k_humus <- .cb_param("hsoc", "humus")
  seed <- pmax(
    input *
      (1 - humified_fraction) /
      (k_fresh * climate_modifier) +
      input * humified_fraction / (k_humus * climate_modifier),
    1
  )
  dpm + rpm + bio + hum + 0.049 * seed^1.139
}

.cb_rothc_decay_frac <- function(rate, climate_modifier, step_dt) {
  1 - exp(-rate * climate_modifier * step_dt)
}

# Closed-form HSOC steady state, vectorised over its inputs. The active fresh
# and humus pools sit at their fixed points input_pool / (k_pool *
# climate_modifier); the inert (IOM) pool is the Falloon (1998) function
# 0.049 * active^1.139 of the seed active stock (floored at 1, matching
# `.cb_seed_stock()`). This is the exact stock the 5000-year HSOC spin-up
# relaxes to (the pool series starts at the fixed point and is flat), so it
# replaces a 5000-step trajectory per input combination with an O(1)
# expression.
.cb_hsoc_equilibrium <- function(
  input,
  humified_fraction,
  climate_modifier,
  clay_pct
) {
  k_fresh <- .cb_param("hsoc", "fresh")
  k_humus <- .cb_param("hsoc", "humus")
  hf <- .cb_hsoc_hf(humified_fraction, clay_pct)
  active <- input *
    (1 - hf) /
    (k_fresh * climate_modifier) +
    input * hf / (k_humus * climate_modifier)
  active + 0.049 * pmax(active, 1)^1.139
}

# Aguilera et al. (2018) Eq. 5-6: the tabulated humification coefficient of an
# input type is the value for a reference soil, and the effective coefficient is
# H = h * d, with d falling on coarse soils that stabilise less carbon. The
# denominator is RothC's own clay function -- the same `x` already used to split
# decomposition between BIO and HUM in `.cb_rothc_equilibrium()` and
# `.rothc_splits()` -- and the 3.51 numerator normalises d to 1 at RothC's
# Rothamsted reference of 23.4% clay. It runs 0.72 at 5% clay to 1.13 at 60%.
# Omitting it was invisible in a Spain-only validation, where the national mean
# clay of about 21.8% puts d at roughly 0.97, and it matters most on the coarse
# soils much natural land sits on.
.cb_texture_modifier <- function(clay_pct) {
  3.51 / (1.67 * (1.85 + 1.60 * exp(-0.0786 * clay_pct)))
}

# The effective HSOC humification fraction: the tabulated coefficient scaled by
# the texture modifier and capped, since a fraction of the carbon input cannot
# exceed all of it. Used by both the closed form and the spin-up it replaces,
# which must agree.
.cb_hsoc_hf <- function(humified_fraction, clay_pct) {
  pmin(humified_fraction * .cb_texture_modifier(clay_pct), 1)
}

# Attach the equilibrium density to every class-year row.
#
# A closed form is already vectorised over the whole column, so there is
# nothing to dedupe FOR: it is evaluated in place and no join happens at all.
# Measured at global grain (58,800 cells x 3 classes x 20 years = 3.5e6 rows,
# HSOC): 9.86 s through the dedupe-and-join path against 1.84 s in place, for
# identical values to 1e-12. The dedup was not merely a poor trade, it was
# free of any benefit -- `distinct()` returned 100.0% of the rows at every
# scale tried, including with a deliberately discretised humification
# fraction and climate rounded to two decimals, because `c_input_mgc_ha_yr`
# and `clay_pct` are near-unique per cell on their own (#394).
#
# The join it removes was also an exact float-equality match on
# `climate_modifier` and `clay_pct`, which is a fragile thing to key on and
# is now simply absent.
#
# The spin-up fall-through keeps the dedup, and genuinely wants it: there the
# cost is one 5000-year trajectory per distinct combination, not one
# vectorised expression.
.cb_attach_equilibrium <- function(classes, model) {
  .cb_check_eq_inputs(classes)
  closed <- .cb_closed_form_equilibrium(model, classes)
  if (!is.null(closed)) {
    return(.cb_check_equilibrium(
      dplyr::mutate(classes, soc_eq_mgc_ha = closed)
    ))
  }
  by_cols <- intersect(
    c(
      "land_use",
      "c_input_mgc_ha_yr",
      "humified_fraction",
      "climate_modifier",
      "clay_pct",
      "silt_pct"
    ),
    names(classes)
  )
  classes |>
    dplyr::left_join(.cb_equilibrium(model, classes), by = by_cols)
}

.cb_steady_state <- function(model, input, humified_fraction, cm, clay) {
  # HSOC's humification is texture-dependent (Aguilera Eq. 5-6); the other
  # models carry their own texture terms, so only HSOC's fraction is scaled.
  # Scaled HERE for the analytic seed only. `calculate_soc_hsoc()` applies
  # the same modifier itself from the `clay_pct` passed below, so the
  # fraction handed to it has to be the unscaled tabulated one or the
  # texture term lands twice.
  hf <- if (model == "hsoc") {
    .cb_hsoc_hf(humified_fraction, clay)
  } else {
    humified_fraction
  }
  seed <- .cb_seed_stock(model, input, hf, cm)
  args <- list(
    initial_soc_mgc_ha = seed,
    c_input_mgc_ha_yr = input,
    years = 5000L,
    clay_pct = clay,
    climate_modifier = cm
  )
  if (model == "hsoc") {
    args$humification_fraction <- humified_fraction
  }
  if (model == "amg") {
    # fixed_iom would split the arbitrary analytic `seed` by a fixed stable
    # fraction; there is no real measured total here to split, so the
    # from-scratch equilibrium must derive both pools from ca_ss/f_iom
    # instead (see .amg_init()'s steady_state branch).
    args$init_mode <- "steady_state"
  }
  traj <- calculate_soc_dynamics(model = model, data = args)
  # Every model reports the same `soc_total` on each of a year's pool rows
  # (#350), so no per-model branch is needed here.
  dplyr::last(dplyr::distinct(traj, .data$year, .data$soc_total)$soc_total)
}

# Seed the steady-state run with the analytic active equilibrium so the inert
# organic matter pool (a Falloon function of the initial stock) is consistent
# with the converged active stock. For HSOC the active equilibrium is the sum of
# the two pools' input/decay steady states; other models relax from a generic
# seed regardless, so the active HSOC form is a safe starting point.
.cb_seed_stock <- function(model, input, humified_fraction, cm) {
  k_fresh <- .cb_param("hsoc", "fresh")
  k_humus <- .cb_param("hsoc", "humus")
  fresh_eq <- input * (1 - humified_fraction) / (k_fresh * cm)
  humus_eq <- input * humified_fraction / (k_humus * cm)
  max(fresh_eq + humus_eq, 1)
}

.cb_param <- function(model_name, component_name) {
  whep::soc_turnover_params |>
    dplyr::filter(
      .data$model == model_name,
      .data$component == component_name,
      .data$parameter == "decomposition_rate"
    ) |>
    dplyr::pull(.data$value)
}

# Initialise each cell from the earliest year: every class starts at the
# cell-weighted-mean equilibrium density (SOC_init = sum_lu(frac_lu * soc_eq_lu)).
# The equilibrium (spin-up) modifier optionally comes from a distinct
# pre-industrial climatological normal (`d$equilibrium_climate`, RESOLVED F3),
# so the initial stock reflects the equilibrium climate while the forward march
# uses the year-specific modifier already carried in `soc_eq_mgc_ha`.
.cb_initialise <- function(classes, model, d, init) {
  if (nrow(classes) == 0L) {
    return(.cb_init_density(classes, init, d$initial_soc))
  }
  min_y <- min(classes$year)
  at_min <- classes$year == min_y
  if (all(at_min)) {
    first <- classes
  } else {
    key_dt <- data.table::data.table(
      lon = classes$lon,
      lat = classes$lat,
      polity_code = classes$polity_code,
      year = classes$year
    )
    key_dt[, .min_yr := min(year), by = c("lon", "lat", "polity_code")]
    first <- vctrs::vec_slice(classes, key_dt$year == key_dt$.min_yr)
  }
  if (init %in% c("own_equilibrium", "cell_average")) {
    first <- .cb_apply_equilibrium_climate(first, model, d)
  }
  .cb_init_density(first, init, d$initial_soc)
}

# Recompute the first-year per-class equilibrium densities under the
# equilibrium-climate normal when one is supplied, overwriting `soc_eq_mgc_ha`
# for the initialisation only. With no normal the first-year forward equilibrium
# is kept (the prior behaviour).
.cb_apply_equilibrium_climate <- function(first, model, d) {
  eq_climate <- d$equilibrium_climate
  if (is.null(eq_climate)) {
    return(first)
  }
  eq_mod <- .cb_equilibrium_modifier_table(
    eq_climate,
    d$clay,
    model,
    first$land_use,
    d$natural_cover,
    d$cropland_cover,
    class_water = .cb_class_water_spec(d$class_water, first)
  )
  joined <- dplyr::left_join(
    first,
    eq_mod,
    by = c("lon", "lat", "polity_code", "land_use")
  )
  joined |>
    dplyr::mutate(
      climate_modifier = dplyr::coalesce(
        .data$climate_modifier_eq,
        .data$climate_modifier
      )
    ) |>
    dplyr::select(-"climate_modifier_eq", -"soc_eq_mgc_ha") |>
    .cb_attach_equilibrium(model)
}

# Per-cell, per-land-use equilibrium-climate modifier from the pre-industrial
# normal. The normal carries the same monthly raw drivers as the forward climate
# but only one representative period per cell; each land-use class's monthly
# soil-cover is attached (as in the forward path) before reducing to one
# `climate_modifier_eq` per (lon, lat, polity_code, land_use).
.cb_equilibrium_modifier_table <- function(
  eq_climate,
  clay,
  model,
  land_use_classes,
  natural_cover = NULL,
  cropland_cover = NULL,
  class_water = NULL
) {
  if (rlang::has_name(eq_climate, "climate_modifier")) {
    if (rlang::has_name(eq_climate, "land_use")) {
      base <- dplyr::distinct(.cb_select_cols(
        eq_climate,
        c("lon", "lat", "polity_code", "land_use", "climate_modifier")
      ))
      names(base)[5L] <- "climate_modifier_eq"
      return(base)
    }
    base <- dplyr::distinct(.cb_select_cols(
      eq_climate,
      c("lon", "lat", "polity_code", "climate_modifier")
    ))
    names(base)[4L] <- "climate_modifier_eq"
    return(tidyr::crossing(base, land_use = unique(land_use_classes)))
  }
  if (
    !is.null(class_water) &&
      is.data.frame(class_water$irrigated_frac) &&
      rlang::has_name(class_water$irrigated_frac, "year")
  ) {
    class_water$irrigated_frac <- dplyr::select(
      class_water$irrigated_frac,
      -"year"
    )
  }
  has_yr <- rlang::has_name(eq_climate, "year")
  single_yr <- has_yr && length(unique(eq_climate$year)) <= 1L
  eq_keys <- if (single_yr) {
    c("lon", "lat", "polity_code", "year")
  } else {
    c("lon", "lat", "polity_code")
  }
  if (!has_yr || single_yr) {
    res <- .cb_chunk_modifier(
      eq_climate,
      clay,
      model,
      keys = eq_keys,
      land_use_classes = unique(land_use_classes),
      natural_cover = natural_cover,
      cropland_cover = cropland_cover,
      class_water = class_water,
      expand = TRUE
    )
    out <- .cb_select_cols(
      res,
      c("lon", "lat", "polity_code", "land_use", "climate_modifier")
    )
    names(out)[5L] <- "climate_modifier_eq"
    return(out)
  }
  cell_keys <- c("lon", "lat", "polity_code", "land_use")
  eq_climate |>
    .cb_join_clay(clay) |>
    .cb_arrange_by_month() |>
    .cb_attach_soil_cover(
      land_use_classes,
      natural_cover,
      cropland_cover
    ) |>
    .cb_attach_class_water(class_water) |>
    .cb_arrange_by_month() |>
    dplyr::summarise(
      climate_modifier_eq = .cb_year_climate_modifier(
        model,
        dplyr::pick(dplyr::everything()),
        dplyr::first(.data$clay_pct)
      ),
      .by = dplyr::all_of(cell_keys)
    )
}

# Initial SOC density per cell and class.
#
# This opening guess is a scientific CHOICE, and it is the single largest
# control on the soil-nitrogen mineralization this balance hands to the
# nitrogen balance. Two rationales for the default stood in this file pointing
# opposite ways, neither adjudicated (whep#1128). Both are kept below, because
# both are evidence; what follows them is a third benchmark that settles one
# of the two legs, and the verdict.
#
# POSITION A, open each class at its own equilibrium (`"own_equilibrium"`, the
# shipped default, whep#1058). A class opens on its own target and the march
# reports the trend its drivers imply. `"cell_average"` is defensible at the
# provincial grain it was written for, but carried to a 0.5-degree cell it
# means the lowest-input class starts wherever its neighbours' equilibria put
# it and drains toward its own for decades: with cropland's time constant
# `soc_eq / c_input` near 11 years, that transient is read out as soil nitrogen
# mineralization, and it accounted for about a third of the spurious flux
# reaching the nitrogen balance (312 against 211 Tg N; whep#792, whep#799).
#
# POSITION B, open at the fraction-weighted cell mean (`"cell_average"`, the
# source implementation's behaviour, `sum(frac * soc_eq)` over the classes
# sharing a cell).
# Real cropland carries legacy carbon from the vegetation it replaced, and
# LPJmL's own cropland sits at 6.1 times its own equilibrium (whep#799,
# measured by the maintainer). Opening every class at its own steady state
# asserts that legacy does not exist, so part of the mineralization Position A
# removes is real: breaking natural land to cropland does release soil nitrogen
# for decades.
#
# WHAT EACH COSTS, measured on one global 1980-2010 HSOC build on main,
# reported at 2010; the only thing varied is this function.
#
#                                        cell-average   own-equilibrium
#   cropland opening stock / own eq            5.06              1
#   cropland area opening above own eq        98.6%              0%
#   cropland carbon loss, Pg C/yr              2.47           1.67
#   cropland son_change, kg N/ha                210            128
#   non-item nitrogen stream, Tg N              309            209
#
# Halving that flux is not on its own an argument for Position A, because it
# also removes the stock. On the 1,675 cells LPJmL calls more than half
# cropland in 2010, at WHEP's own 0-30 cm depth (see the Soil depth section),
# the two openings against the LPJmL benchmark, in MgC/ha:
#
#                            benchmark   cell-average   own-equilibrium
#   opening stock                   --        70.5            25.4
#   LPJmL simulated               80.3        0.88            0.32
#   HWSD2 clean (>50% crp)*       61.1          --              --
#
# * The original whep#1128 table cited 92.8 MgC/ha (median 82.2) from HWSD2
# before PR #1923 fixed negative HWSD2 sentinel codes (-9 * -9 = +2,430
# MgC/ha) and overwritten component shares. Re-measured with clean HWSD2
# 0-30 cm SOC (whep#1525, post-#1923): global mean is 67.9 MgC/ha (median
# 51.1), and on the 4,020 cells with >50% cropland in 2010 mean is 61.1
# MgC/ha (median 58.4, area-weighted 57.6).
#
# THE OBSERVATIONAL ANCHOR is the new leg (whep#1128): until now both positions
# argued against LPJmL, another model. `read_hwsd_topsoil_soc()` exists to be
# exactly this benchmark and nothing had used it for this. Rebuilt from the
# HWSD2 archive the carbon balance already reads for clay -- D1 (0-20 cm) plus
# half of D2 (20-40 cm) to reach the modelled 0-30 cm, share-weighted over each
# map unit's components, measured bulk density -- clean observed topsoil carbon
# is 67.9 MgC/ha globally (median 51.1) and 61.1 MgC/ha (median 58.4) on >50%
# cropland cells (whep#1525, post-#1923). That still sits well above the
# own-equilibrium cropland opening, so the benchmark leg of Position B is not
# a model artifact: the own-equilibrium opening starts cropland well below the
# carbon those soils are measured to hold. (The observation is a map-unit
# property, not land-use resolved; on cells that are over half cropland it is
# dominated by cropland soils, not restricted to them.) The depth-invariant
# natural-to-cropland ratio says the same more sharply: 1.27 to 1.36 observed
# and 1.66 in LPJmL, against 5.2 under cell-average and 16.0 under
# own-equilibrium.
#
# Grassland goes the other way -- own-equilibrium matches LPJmL to 0.96 where
# cell-average overshoots to 1.45 -- and natural land is 2.7 to 3.0 times LPJmL
# under either, which is whep#799's defect and not this function's.
#
# THE VERDICT: UNRESOLVED, DEFAULT UNCHANGED, AND NOT BY INHERITANCE. The
# observation settles the stock leg and settles nothing about the flux leg,
# which has no independent target at all: 309 against 209 Tg N is two numbers
# and no measurement. And the two failures are one defect wearing two faces.
# The cropland equilibrium this model computes is several-fold below the carbon
# measured in cropland soils (whep#799), so Position A inherits that error as a
# wrong opening stock while Position B converts it into a wrong drain. Fix
# whep#799 and the two openings converge and the question dissolves; move the
# default before then and the only choice being made is which face of the same
# error to publish. Changing it is therefore whep#799's and whep#369's work,
# not a default flip.
#
# The physical answer is neither opening: it is a pre-industrial start
# (whep#369), where the march's own land-use-change transfer builds the legacy
# stock instead of an opening guess standing in for it. The two openings
# already converge as the span lengthens, which is that transfer doing part of
# the work: the non-item nitrogen stream is 309 against 209 Tg N over 1980-2010
# and 318 against 251 Tg N over 1950-2010, and the 2010 area-weighted cropland
# stock 74.9 against 44.3 and 79.2 against 60.4 MgC/ha.
.cb_init_density <- function(classes, init, initial_soc = NULL) {
  if (init %in% c("hwsd", "supplied")) {
    return(.cb_init_supplied(classes, initial_soc, init))
  }
  if (init != "cell_average") {
    return(tibble::tibble(
      lon = classes$lon,
      lat = classes$lat,
      polity_code = classes$polity_code,
      land_use = classes$land_use,
      stock_mgc_ha = classes$soc_eq_mgc_ha
    ))
  }
  dt <- data.table::data.table(
    lon = classes$lon,
    lat = classes$lat,
    polity_code = classes$polity_code,
    land_use = classes$land_use,
    prod = classes$frac * classes$soc_eq_mgc_ha
  )
  dt[, stock_mgc_ha := sum(prod), by = c("lon", "lat", "polity_code")]
  dt[, prod := NULL]
  data.table::setcolorder(
    dt,
    c("lon", "lat", "polity_code", "land_use", "stock_mgc_ha")
  )
  .ma_dt_to_tibble(dt)
}

# Validate and normalise an observed/supplied opening SOC table into
# (lon, lat, [land_use], stock_mgc_ha) at the system boundary.
.cb_validate_initial_soc <- function(
  tbl,
  source_label = "data$initial_soc",
  call = rlang::caller_env()
) {
  if (!is.data.frame(tbl) || nrow(tbl) == 0L) {
    cli::cli_abort(
      "{.arg {source_label}} must be a non-empty data frame.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  has_lu <- .cb_init_soc_check_keys(tbl, source_label, call)
  stock_col <- .cb_init_soc_stock_col(tbl, source_label, call)
  vals <- tbl[[stock_col]]
  if (!is.numeric(vals) || any(!is.finite(vals) | vals < 0)) {
    n_bad <- if (is.numeric(vals)) {
      sum(!is.finite(vals) | vals < 0)
    } else {
      nrow(tbl)
    }
    cli::cli_abort(
      "{.arg {source_label}} {.field {stock_col}} has {n_bad} non-finite or
       negative value{?s}.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  out <- tibble::tibble(
    lon = as.numeric(tbl$lon),
    lat = as.numeric(tbl$lat),
    stock_mgc_ha = as.numeric(vals)
  )
  if (has_lu) {
    out$land_use <- tbl$land_use
    out <- .cb_select_cols(out, c("lon", "lat", "land_use", "stock_mgc_ha"))
  }
  whep_carry_access(out, tbl)
}

.cb_init_soc_check_keys <- function(tbl, source_label, call) {
  missing_coords <- setdiff(c("lon", "lat"), names(tbl))
  if (length(missing_coords) > 0L) {
    cli::cli_abort(
      "{.arg {source_label}} lacks required column{?s}:
       {.field {missing_coords}}.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  bad_coords <- !is.numeric(tbl$lon) ||
    !is.numeric(tbl$lat) ||
    any(!is.finite(tbl$lon) | !is.finite(tbl$lat))
  if (bad_coords) {
    cli::cli_abort(
      "{.arg {source_label}} {.field lon} and {.field lat} must be finite
       numeric coordinates.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  has_lu <- rlang::has_name(tbl, "land_use")
  if (
    has_lu &&
      (!is.character(tbl$land_use) ||
        anyNA(tbl$land_use) ||
        any(!nzchar(tbl$land_use)))
  ) {
    cli::cli_abort(
      "{.arg {source_label}} {.field land_use} must be non-empty character
       values without {.val NA}.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  key_cols <- if (has_lu) c("lon", "lat", "land_use") else c("lon", "lat")
  dup <- duplicated(.cb_select_cols(tbl, key_cols))
  if (any(dup)) {
    cli::cli_abort(
      "{.arg {source_label}} repeats {sum(dup)} key row{?s} on
       {.field ({paste(key_cols, collapse = ', ')})}.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  has_lu
}

.cb_init_soc_stock_col <- function(tbl, source_label, call) {
  has_stock <- rlang::has_name(tbl, "stock_mgc_ha")
  has_obs <- rlang::has_name(tbl, "soc_obs_mgc_ha")
  if (!has_stock && !has_obs) {
    cli::cli_abort(
      "{.arg {source_label}} must carry {.field stock_mgc_ha} or
       {.field soc_obs_mgc_ha}.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  if (has_stock && has_obs) {
    cli::cli_abort(
      "{.arg {source_label}} carries both {.field stock_mgc_ha} and
       {.field soc_obs_mgc_ha}; supply only one.",
      class = "whep_carbon_init_invalid",
      call = call
    )
  }
  if (has_stock) "stock_mgc_ha" else "soc_obs_mgc_ha"
}

# Opening stocks from an observed (HWSD) or caller-supplied table, keyed by
# (lon, lat) or (lon, lat, land_use). Aborts on any uncovered opening cell or
# class rather than zero-filling.
.cb_init_supplied <- function(classes, initial_soc, init) {
  if (nrow(classes) == 0L) {
    return(tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      land_use = character(0L),
      stock_mgc_ha = numeric(0L)
    ))
  }
  if (is.null(initial_soc)) {
    if (init == "hwsd") {
      initial_soc <- .cb_read_hwsd_soc()
    } else {
      cli::cli_abort(
        "{.code init = \"supplied\"} requires {.field data$initial_soc}.",
        class = "whep_carbon_init_missing"
      )
    }
  }
  label <- if (init == "hwsd") "HWSD topsoil SOC" else "data$initial_soc"
  soc <- .cb_validate_initial_soc(initial_soc, source_label = label)
  key_tbl <- tibble::tibble(
    lon = classes$lon,
    lat = classes$lat,
    polity_code = classes$polity_code,
    land_use = classes$land_use
  )
  joined <- if (rlang::has_name(soc, "land_use")) {
    dplyr::left_join(
      key_tbl,
      soc,
      by = c("lon", "lat", "land_use"),
      relationship = "many-to-one"
    )
  } else {
    dplyr::left_join(
      key_tbl,
      soc,
      by = c("lon", "lat"),
      relationship = "many-to-one"
    )
  }
  missing <- is.na(joined$stock_mgc_ha)
  if (any(missing)) {
    n_miss <- sum(missing)
    n_cells <- nrow(unique(joined[missing, c("lon", "lat"), drop = FALSE]))
    first_bad <- which(missing)[[1L]]
    hint <- if (rlang::has_name(soc, "land_use")) {
      "Omit {.field land_use} from {.arg data$initial_soc} to apply one
       cell-level stock to every class in the cell (including crop groups)."
    } else {
      "Supply an observed SOC density for every opening cell before calling
       {.fn build_carbon_balance}."
    }
    cli::cli_abort(
      c(
        "Initial SOC is missing for {n_miss} opening class row{?s} across
         {n_cells} cell{?s}.",
        i = "First missing: lon {.val {joined$lon[first_bad]}},
             lat {.val {joined$lat[first_bad]}},
             land_use {.val {joined$land_use[first_bad]}}.",
        i = hint
      ),
      class = "whep_carbon_init_coverage"
    )
  }
  tibble::as_tibble(joined)
}

# -- Forward march ------------------------------------------------------------

# March every cell forward over its years, applying the model annual update then
# the land-use-change carbon transfer. Each cell is processed independently.
# Both tables are partitioned once by the cell key (an O(n) split) and the
# groups zipped, rather than re-filtering the whole table per cell (which was
# O(cells^2) and dominated the global run time). A cell absent from `init` gets
# an empty init slice, matching the previous per-cell zero-row filter.
.cb_march <- function(classes, init) {
  .cb_check_march_years(classes)
  .cb_march_block(classes, .cb_march_state(init), NULL)$rows |>
    .cb_march_sort()
}

# The march's opening state: the transferred stock per (cell_key, land_use),
# carried across years. lon/lat/geo_key ride along so a class whose row
# vanishes in a later year can be re-added at zero area (see
# .cb_keep_vanished()).
.cb_march_state <- function(init) {
  cell_cols <- c("lon", "lat", "polity_code")
  init_dt <- .cb_shallow_dt(init)
  cells <- unique(init_dt[, cell_cols, with = FALSE])
  ck <- paste(cells$lon, cells$lat, cells$polity_code, sep = "\r")
  idx <- cells[init_dt, on = cell_cols, which = TRUE]
  data.table::data.table(
    cell_key = ck[idx],
    land_use = init_dt$land_use,
    lon = init_dt$lon,
    lat = init_dt$lat,
    polity_code = init_dt$polity_code,
    prev_stock = init_dt$stock_mgc_ha
  )
}

# March the years of `classes` in order from `state` and `prev`, and return
# the rows with the state and prev the last year left. `prev` is NULL only
# for the span's first year, which takes no step and no transfer. Each year's
# step reads nothing but its own rows and these two tables, which is what
# lets a later block continue from where an earlier one stopped.
.cb_march_block <- function(classes, state, prev) {
  if (nrow(classes) == 0L) {
    empty_rows <- data.table::data.table(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      land_use = character(0L),
      year = integer(0L),
      area_ha = numeric(0L),
      stock_mgc_ha = numeric(0L),
      mineralization_mgc_ha = numeric(0L),
      c_input_mgc_ha = numeric(0L),
      luc_transfer_mgc_ha = numeric(0L),
      luc_transfer_mgc = numeric(0L),
      rate_mgc_ha = numeric(0L),
      cell_key = character(0L)
    )
    if (rlang::has_name(classes, "input_cn")) {
      data.table::set(empty_rows, j = "input_cn", value = numeric(0L))
    }
    return(list(rows = empty_rows, state = state, prev = prev))
  }
  cell_cols <- c("lon", "lat", "polity_code")
  dt <- .cb_shallow_dt(classes)
  dt[,
    eff_rate := data.table::fifelse(
      soc_eq_mgc_ha > 0,
      c_input_mgc_ha_yr / soc_eq_mgc_ha,
      0
    )
  ]
  cells <- unique(dt[, cell_cols, with = FALSE])
  if (!is.null(state) && nrow(state) > 0L) {
    cells <- unique(data.table::rbindlist(list(
      cells,
      state[, cell_cols, with = FALSE]
    )))
  }
  cells[, cell_key := paste(lon, lat, polity_code, sep = "\r")]
  data.table::setorder(cells, cell_key)
  cells[, cell_id := .I]
  cell_keys <- cells$cell_key

  lu_levels <- unique(c(
    dt$land_use,
    if (!is.null(state)) state$land_use,
    if (!is.null(prev)) prev$land_use
  ))
  n_lu <- length(lu_levels)
  n_cells <- nrow(cells)
  use_int_pair <- as.double(n_cells) * as.double(n_lu) < 2e9

  dt[cells, cell_id := i.cell_id, on = cell_cols]
  dt[, lu_id := match(land_use, lu_levels)]
  has_cn <- rlang::has_name(dt, "input_cn")
  pair_vec <- if (use_int_pair) {
    (dt[["cell_id"]] - 1L) * n_lu + dt[["lu_id"]]
  } else {
    as.double(dt[["cell_id"]] - 1L) *
      as.double(n_lu) +
      as.double(dt[["lu_id"]])
  }
  data.table::set(dt, j = "pair_id", value = pair_vec)
  keep_cols <- c(
    "cell_id",
    "lu_id",
    "pair_id",
    "lon",
    "lat",
    "polity_code",
    "land_use",
    "year",
    "area_ha",
    "c_input_mgc_ha_yr",
    "eff_rate"
  )
  if (has_cn) {
    keep_cols <- c(keep_cols, "input_cn")
  }
  dt <- dt[, keep_cols, with = FALSE]

  st_int <- .cb_march_encode_state(
    state,
    prev,
    cells,
    lu_levels,
    use_int_pair
  )
  by_year <- split(dt, by = "year", sorted = TRUE)
  out <- vector("list", length(by_year))
  # A loop, not a map: each year starts from the state the previous one left.
  for (i in seq_along(by_year)) {
    step <- .cb_march_year_int(
      by_year[[i]],
      st_int,
      lu_levels,
      use_int_pair,
      has_cn
    )
    st_int <- step$st
    out[[i]] <- step$rows
  }
  rows <- data.table::rbindlist(out)
  rows[, cell_key := cell_keys[cell_id]]
  rows[, cell_id := NULL]
  state_out <- data.table::data.table(
    cell_key = cell_keys[st_int$cell_id],
    land_use = lu_levels[st_int$lu_id],
    lon = st_int$lon,
    lat = st_int$lat,
    polity_code = st_int$polity_code,
    prev_stock = st_int$prev_stock
  )
  prev_out <- st_int[, .(
    cell_key = cell_keys[cell_id],
    land_use = lu_levels[lu_id],
    k_prev,
    input_prev,
    old_area
  )]
  list(rows = rows, state = state_out, prev = prev_out)
}

.cb_march_encode_state <- function(
  state,
  prev,
  cells,
  lu_levels,
  use_int
) {
  if (is.null(state) || nrow(state) == 0L) {
    return(NULL)
  }
  n_lu <- length(lu_levels)
  st <- data.table::data.table(
    cell_id = match(state$cell_key, cells$cell_key),
    lu_id = match(state$land_use, lu_levels),
    lon = state$lon,
    lat = state$lat,
    polity_code = state$polity_code,
    prev_stock = state$prev_stock
  )
  st[,
    pair_id := if (use_int) {
      (cell_id - 1L) * n_lu + lu_id
    } else {
      as.double(cell_id - 1L) * as.double(n_lu) + as.double(lu_id)
    }
  ]
  if (is.null(prev)) {
    st[, has_prev := FALSE]
  } else {
    p_cid <- match(prev$cell_key, cells$cell_key)
    p_lid <- match(prev$land_use, lu_levels)
    p_pid <- if (use_int) {
      (p_cid - 1L) * n_lu + p_lid
    } else {
      as.double(p_cid - 1L) * as.double(n_lu) + as.double(p_lid)
    }
    idx <- match(st$pair_id, p_pid)
    st[, `:=`(
      k_prev = data.table::fcoalesce(prev$k_prev[idx], 0),
      input_prev = data.table::fcoalesce(prev$input_prev[idx], 0),
      old_area = data.table::fcoalesce(prev$old_area[idx], 0),
      has_prev = TRUE
    )]
  }
  st
}

.cb_march_year_int <- function(
  cur,
  st,
  lu_levels,
  use_int,
  has_cn = FALSE
) {
  if (!rlang::has_name(cur, "pair_id")) {
    n_lu <- length(lu_levels)
    pair_vec <- if (use_int) {
      (cur[["cell_id"]] - 1L) * n_lu + cur[["lu_id"]]
    } else {
      as.double(cur[["cell_id"]] - 1L) *
        as.double(n_lu) +
        as.double(cur[["lu_id"]])
    }
    data.table::set(cur, j = "pair_id", value = pair_vec)
  }
  if (!is.null(st) && nrow(st) > 0L) {
    gone <- is.na(match(st$pair_id, cur$pair_id)) &
      !is.na(match(st$cell_id, cur$cell_id))
    if (any(gone)) {
      g <- st[gone]
      yr <- cur$year[[1L]]
      filler <- data.table::data.table(
        cell_id = g$cell_id,
        lu_id = g$lu_id,
        lon = g$lon,
        lat = g$lat,
        polity_code = g$polity_code,
        land_use = lu_levels[g$lu_id],
        year = yr,
        area_ha = 0,
        c_input_mgc_ha_yr = 0,
        eff_rate = 0,
        pair_id = g$pair_id
      )
      if (has_cn) {
        filler[, input_cn := NA_real_]
      }
      cur <- data.table::rbindlist(list(cur, filler), use.names = TRUE)
    }
  }
  if (is.null(st) || nrow(st) == 0L) {
    cur[, `:=`(prev_stock = 0, stepped = 0, old_area = area_ha)]
  } else {
    idx <- match(cur$pair_id, st$pair_id)
    ps <- st$prev_stock[idx]
    ps[is.na(ps)] <- 0
    if (!isTRUE(st$has_prev[[1L]])) {
      cur[, `:=`(prev_stock = ps, stepped = ps, old_area = area_ha)]
    } else {
      kp <- st$k_prev[idx]
      ip <- st$input_prev[idx]
      oa <- st$old_area[idx]
      kp[is.na(kp)] <- 0
      ip[is.na(ip)] <- 0
      oa[is.na(oa)] <- 0
      cur[, `:=`(
        prev_stock = ps,
        stepped = ps - ps * kp + ip,
        old_area = oa
      )]
    }
  }
  cur <- .cb_luc_all(cur, key_col = "cell_id")
  cur[, `:=`(
    mineralization = new_stock * eff_rate,
    luc = data.table::fifelse(area_ha > 0, mass_moved / area_ha, 0)
  )]
  next_st <- data.table::data.table(
    cell_id = cur$cell_id,
    lu_id = cur$lu_id,
    pair_id = cur$pair_id,
    lon = cur$lon,
    lat = cur$lat,
    polity_code = cur$polity_code,
    prev_stock = cur$new_stock,
    k_prev = cur$eff_rate,
    input_prev = cur$c_input_mgc_ha_yr,
    old_area = cur$area_ha,
    has_prev = TRUE
  )
  rows_dt <- data.table::data.table(
    lon = cur$lon,
    lat = cur$lat,
    polity_code = cur$polity_code,
    land_use = cur$land_use,
    year = cur$year,
    area_ha = cur$area_ha,
    stock_mgc_ha = cur$new_stock,
    mineralization_mgc_ha = cur$mineralization,
    c_input_mgc_ha = cur$c_input_mgc_ha_yr,
    luc_transfer_mgc_ha = cur$luc,
    luc_transfer_mgc = cur$mass_moved,
    rate_mgc_ha = cur$c_input_mgc_ha_yr - cur$mineralization,
    cell_id = cur$cell_id
  )
  row_order <- c(
    "lon",
    "lat",
    "polity_code",
    "land_use",
    "year",
    "area_ha",
    "stock_mgc_ha",
    "mineralization_mgc_ha",
    "c_input_mgc_ha",
    "luc_transfer_mgc_ha",
    "luc_transfer_mgc",
    "rate_mgc_ha",
    "cell_id"
  )
  if (has_cn) {
    rows_dt[, input_cn := cur$input_cn]
    row_order <- c(row_order, "input_cn")
  }
  data.table::setcolorder(rows_dt, row_order)
  list(
    rows = rows_dt,
    st = next_st
  )
}

.cb_luc_all <- function(d, key_col = "cell_key") {
  n <- nrow(d)
  if (n == 0L) {
    data.table::set(d, j = "new_stock", value = numeric(0L))
    data.table::set(d, j = "mass_moved", value = numeric(0L))
    return(d)
  }
  delta <- d$area_ha - d$old_area
  if (any(!is.finite(delta))) {
    cli::cli_abort(
      "{.field area_ha} and {.field old_area} must be finite in LUC transfer.",
      class = "whep_carbon_invalid_input"
    )
  }
  data.table::set(d, j = "area_change", value = delta)
  if (all(delta == 0)) {
    data.table::setorderv(d, key_col)
    data.table::set(d, j = "new_stock", value = d$stepped)
    data.table::set(d, j = "mass_moved", value = numeric(n))
    return(d)
  }
  ord_cols <- if (rlang::has_name(d, "land_use")) {
    c(key_col, "area_change", "land_use")
  } else {
    c(key_col, "area_change")
  }
  data.table::setorderv(d, ord_cols)

  cid <- d[[key_col]]
  area_ha <- d$area_ha
  old_area <- d$old_area
  stepped <- d$stepped
  delta <- d$area_change

  shrink_pos <- which(delta < 0 & stepped > 0)
  grow_pos <- which(delta > 0)
  shrink_area <- numeric(n)
  shrink_carbon <- numeric(n)
  if (length(shrink_pos) > 0L) {
    lost_a <- old_area[shrink_pos] - area_ha[shrink_pos]
    shrink_area[shrink_pos] <- lost_a
    shrink_carbon[shrink_pos] <- stepped[shrink_pos] * lost_a
  }
  gained <- numeric(n)
  if (length(grow_pos) > 0L) {
    gained[grow_pos] <- area_ha[grow_pos] - old_area[grow_pos]
  }

  is_new <- c(TRUE, cid[-1L] != cid[-n])
  g_idx <- cumsum(is_new)
  sums <- rowsum(cbind(shrink_area, shrink_carbon), g_idx, reorder = FALSE)
  pool_area <- sums[g_idx, 1L]
  pool_carbon <- sums[g_idx, 2L]
  dens <- numeric(n)
  pos_pool <- which(pool_area > 0)
  if (length(pos_pool) > 0L) {
    dens[pos_pool] <- pool_carbon[pos_pool] / pool_area[pos_pool]
  }

  cum_prev <- numeric(n)
  if (length(grow_pos) > 1L) {
    g_grow <- g_idx[grow_pos]
    dup_grow <- g_grow[-1L] == g_grow[-length(g_grow)]
    if (any(dup_grow)) {
      multi_g <- unique(g_grow[which(dup_grow) + 1L])
      in_multi <- grow_pos[g_grow %in% multi_g]
      mdt <- data.table::data.table(g = g_idx[in_multi], v = gained[in_multi])
      mdt[, cp := cumsum(v) - v, by = g]
      cum_prev[in_multi] <- mdt$cp
    }
  }

  remaining <- pool_area - cum_prev
  active_pos <- grow_pos[remaining[grow_pos] > 0]
  drawn_c <- numeric(n)
  if (length(active_pos) > 0L) {
    drawn_a <- pmin.int(gained[active_pos], remaining[active_pos])
    drawn_c[active_pos] <- dens[active_pos] * drawn_a
  }
  new_stock <- stepped
  if (length(grow_pos) > 0L) {
    new_stock[grow_pos] <- (stepped[grow_pos] *
      old_area[grow_pos] +
      drawn_c[grow_pos]) /
      area_ha[grow_pos]
  }
  mass_moved <- numeric(n)
  if (length(shrink_pos) > 0L) {
    mass_moved[shrink_pos] <- -shrink_carbon[shrink_pos]
  }
  if (length(active_pos) > 0L) {
    mass_moved[active_pos] <- drawn_c[active_pos]
  }

  data.table::set(d, j = "new_stock", value = new_stock)
  data.table::set(d, j = "mass_moved", value = mass_moved)
  d
}

# Match the previous per-cell order: cells by their string key, then year,
# then land_use (the old split()/arrange order). `keep_key` keeps the key, as
# `.cell_key`, for a block whose rows are interleaved with other blocks' later.
.cb_march_sort <- function(res, keep_key = FALSE) {
  data.table::setorder(res, cell_key, year, land_use)
  if (keep_key) {
    data.table::setnames(res, "cell_key", ".cell_key")
  } else {
    res[, cell_key := NULL]
  }
  .cb_dt_to_tibble(res)
}

# Refuse a march over an incomplete (cell, year) lattice (whep#1073). The march
# takes ONE annual step per distinct year it is given and carries each cell's
# stock in `state`, which is rebuilt from the cells present that year. So an
# absent row is neither an NA nor a zero, and it does two different kinds of
# damage, both finite and plausible:
#
# * a year missing from the whole table (`years = c(1901L, 1950L)`, or an
#   input that lacks one) is marched as a single annual step, so 49 years of
#   decay and input are booked as one;
# * a cell missing from some year inside the span drops out of `state` that
#   year (`.cb_keep_vanished()` refills vanished CLASSES, deliberately not
#   vanished CELLS), so when it returns its stock restarts from zero and its
#   whole carbon store is released as a one-year change. The same happens to a
#   cell that first appears after the start year.
#
# The expected lattice is therefore every cell times every calendar year from
# the table's first to its last. Abort, not warn: neither shape has a
# continuation that is right, and the SON change the nitrogen balance reads
# is derived from these same steps.
#
# `carry` extends the check across a block boundary: the previous block's
# cells are added at its last year, and the expected years start there. A
# cell new in this block then misses that year, a cell gone from it misses
# every year of the block, and a year missing between the blocks is missing
# for every cell -- so a span passes block by block exactly when it passes
# whole.
.cb_check_march_years <- function(classes, carry = NULL) {
  if (nrow(classes) == 0L) {
    return(invisible(classes))
  }
  cell_cols <- c("lon", "lat", "polity_code")
  keys <- .cb_select_cols(classes, c(cell_cols, "year"))
  first <- min(classes$year)
  if (!is.null(carry)) {
    .cb_check_block_order(first, carry$year)
    keys <- dplyr::bind_rows(
      keys,
      dplyr::mutate(carry$cells, year = carry$year)
    )
    first <- carry$year
  }
  check_keys_complete(
    keys,
    list(year = seq.int(first, max(classes$year))),
    .by = cell_cols,
    details = c(
      i = "The soil-carbon march takes one annual step per year present and
           carries each cell's stock from the previous year, so a missing year
           is booked as one step and a cell missing from a year restarts from
           zero carbon.",
      i = "Pass a contiguous {.arg years} span, and supply every cell for
           every year in {.code data$land_use}, {.code data$c_inputs} and
           {.code data$climate}."
    )
  )
  invisible(classes)
}

# A block must start after the last year the march has already stepped
# through. A block reaching back into it would march that year a second time
# from the state it already left, and the lattice check alone cannot see that:
# the repeated year is present for every cell.
.cb_check_block_order <- function(first, carried) {
  if (first > carried) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "A block of years starts at {first}, but the march has already stepped
       through {carried}.",
      i = "Blocks must be consecutive and disjoint; a year marched twice
           carries its own soil state forward onto itself."
    ),
    class = "whep_block_overlap"
  )
}

# March one cell forward year by year (the source implementation's SOC
# evolution step). State is a named density vector indexed by land-use class.
# The first year keeps the equilibrium-weighted initial stock unchanged; each
# later year advances the previous year's stock with the PREVIOUS year's rate
# and input (soc - soc*K[i-1] + Input[i-1]) then redistributes released carbon
# via the land-use-change buffer. Reported diagnostics for a year use that
# year's own post-transfer stock, rate and input.
.cb_march_cell <- function(cell, init) {
  years <- sort(unique(cell$year))
  # Split once by year (base) instead of a dplyr::filter per year -- the march
  # calls this once per cell, so the per-year data-mask overhead adds up.
  by_year <- split(cell, cell$year)
  state <- stats::setNames(init$stock_mgc_ha, init$land_use)
  out <- vector("list", length(years))
  for (i in seq_along(years)) {
    cur <- by_year[[as.character(years[i])]]
    prev <- if (i == 1L) {
      NULL
    } else {
      by_year[[as.character(years[i - 1L])]]
    }
    step <- .cb_year_step(cur, prev, state)
    out[[i]] <- step$rows
    state <- step$state
  }
  dplyr::bind_rows(out)
}

# One year of evolution for a cell. The first year (`prev` NULL) leaves the
# initial stock in place with no transfer; a later year advances each class's
# previous-year stock with the previous year's rate and input, then applies the
# carbon-conserving land-use-change transfer driven by the previous-to-current
# area change. A class absent from the previous year starts from zero stock and
# zero area (a newly appearing class carries no carbon; the source
# implementation guards the same NaN).
.cb_year_step <- function(cur, prev, state) {
  cur <- .cb_year_keep_vanished(cur, state)
  # Base radix order matches dplyr::arrange(land_use)'s C-locale ordering
  # without the per-call data-mask overhead (this runs once per cell-year).
  cur <- cur[order(cur$land_use, method = "radix"), , drop = FALSE]
  stepped <- .cb_advance_stock(cur, prev, state)
  old_area <- if (is.null(prev)) {
    cur$area_ha
  } else {
    .cb_lookup(stats::setNames(prev$area_ha, prev$land_use), cur$land_use)
  }
  transferred <- .cb_luc_transfer(
    tibble::tibble(
      land_use = cur$land_use,
      stock_mgc_ha = stepped,
      old_area_ha = old_area,
      new_area_ha = cur$area_ha
    )
  )
  rows <- .cb_year_rows(cur, transferred)
  list(
    rows = rows,
    state = stats::setNames(transferred$stock_mgc_ha, transferred$land_use)
  )
}

# The sequential twin of .cb_keep_vanished(): a class carried in `state` but
# absent from this year's rows re-enters at zero area, so its stock is
# released through the transfer instead of silently surviving in `state`
# (or, in the vectorised march, vanishing outright).
.cb_year_keep_vanished <- function(cur, state) {
  gone <- setdiff(names(state), cur$land_use)
  if (length(gone) == 0L || nrow(cur) == 0L) {
    return(cur)
  }
  filler <- cur[rep(1L, length(gone)), , drop = FALSE]
  filler$land_use <- gone
  zero <- intersect(
    c("area_ha", "c_input_mgc_ha_yr", "eff_rate", "frac", "soc_eq_mgc_ha"),
    names(filler)
  )
  filler[zero] <- 0
  dplyr::bind_rows(cur, filler)
}

# Per-class stock entering the current year's transfer. The first year passes
# the initial stock through unchanged; a later year applies the previous year's
# decay and input to the previous year's stock. A class with no previous-year
# stock (absent last year) enters at zero.
.cb_advance_stock <- function(cur, prev, state) {
  prev_stock <- .cb_lookup(state, cur$land_use)
  if (is.null(prev)) {
    return(prev_stock)
  }
  k_prev <- .cb_lookup(
    stats::setNames(.cb_effective_rate(prev), prev$land_use),
    cur$land_use
  )
  input_prev <- .cb_lookup(
    stats::setNames(prev$c_input_mgc_ha_yr, prev$land_use),
    cur$land_use
  )
  prev_stock - prev_stock * k_prev + input_prev
}

# Named lookup that maps classes absent from the source vector to 0 rather than
# propagating NA (the source implementation treats a class absent last year as
# zero stock).
.cb_lookup <- function(vec, land_use) {
  looked <- vec[land_use]
  dplyr::coalesce(unname(looked), 0)
}

# Effective annual decay rate making the stock relax to the model equilibrium
# (K = input / soc_eq), the source implementation's Miner = Stock * K form.
.cb_effective_rate <- function(yr) {
  eq <- yr$soc_eq_mgc_ha
  dplyr::if_else(eq > 0, yr$c_input_mgc_ha_yr / eq, 0)
}

# Assemble the per-class output rows for one cell-year. `transferred` is keyed
# by land_use (it was reordered by area change inside the transfer), so it is
# matched back to the year's class order. Mineralization, rate and input are the
# year's own diagnostics on its post-transfer stock, as in the source
# implementation. luc_transfer_mgc_ha is the buffer
# mass exchanged per current hectare (sums to zero across the cell).
.cb_year_rows <- function(cur, transferred) {
  idx <- match(cur$land_use, transferred$land_use)
  stock <- transferred$stock_mgc_ha[idx]
  mineralization <- stock * .cb_effective_rate(cur)
  tibble::tibble(
    lon = cur$lon,
    lat = cur$lat,
    polity_code = cur$polity_code,
    land_use = cur$land_use,
    year = cur$year,
    area_ha = cur$area_ha,
    stock_mgc_ha = stock,
    mineralization_mgc_ha = mineralization,
    c_input_mgc_ha = cur$c_input_mgc_ha_yr,
    luc_transfer_mgc_ha = dplyr::if_else(
      cur$area_ha > 0,
      transferred$mass_moved[idx] / cur$area_ha,
      0
    ),
    luc_transfer_mgc = transferred$mass_moved[idx],
    rate_mgc_ha = cur$c_input_mgc_ha_yr - mineralization
  )
}

# Land-use-change carbon transfer, as in the source implementation's SOC
# evolution step.
# Classes are processed by area change ascending (losses first): a shrinking
# class keeps its per-hectare density and releases the carbon on its abandoned
# hectares (density x lost area) into a shared cell buffer; a growing class
# draws carbon for its gained hectares from the buffer at the buffer's
# area-weighted density, re-averaging its density over its new total area. Total
# cell carbon (sum of density x area) is conserved.
.cb_luc_transfer <- function(before) {
  # Ordered by area_change ascending (shrinking classes first), matching the
  # previous data.table::setorder; base radix order is stable like setorder, so
  # ties keep input order. Operating on plain vectors avoids an
  # as.data.table()/as_tibble() round-trip on every cell-year (the march calls
  # this ~n_cells * n_years times).
  ord <- order(before$new_area_ha - before$old_area_ha, method = "radix")
  land_use <- before$land_use[ord]
  old_area <- before$old_area_ha[ord]
  new_area <- before$new_area_ha[ord]
  stocks <- before$stock_mgc_ha[ord]
  moved <- numeric(length(stocks))
  pool <- list(carbon = 0, area = 0)
  for (i in seq_along(stocks)) {
    res <- .cb_transfer_one(stocks[i], old_area[i], new_area[i], pool)
    stocks[i] <- res$stock
    moved[i] <- res$mass_moved
    pool <- res$pool
  }
  tibble::tibble(
    land_use = land_use,
    stock_mgc_ha = stocks,
    new_area_ha = new_area,
    mass_moved = moved
  )
}

# One class's transfer step: a loss deposits the carbon on its lost hectares
# into the buffer (density unchanged on remaining land); a gain draws carbon
# from the buffer at its area-weighted density and re-averages density over the
# new total area. `mass_moved` is the signed carbon mass exchanged with the
# buffer (negative leaving, positive arriving), so it sums to zero across the
# cell.
.cb_transfer_one <- function(stock, old_area, new_area, pool) {
  if (new_area < old_area && stock > 0) {
    lost_area <- old_area - new_area
    lost_c <- stock * lost_area
    pool$carbon <- pool$carbon + lost_c
    pool$area <- pool$area + lost_area
    list(stock = stock, mass_moved = -lost_c, pool = pool)
  } else if (new_area > old_area) {
    .cb_apply_gain(stock, old_area, new_area, pool)
  } else {
    list(stock = stock, mass_moved = 0, pool = pool)
  }
}

# A growing class draws carbon for its gained hectares from the buffer at the
# buffer density, then re-averages: new density = (existing carbon + drawn
# carbon) / new area, conserving total cell carbon.
.cb_apply_gain <- function(stock, old_area, new_area, pool) {
  gained_area <- new_area - old_area
  drawn_area <- min(gained_area, pool$area)
  # An empty buffer has no density. Guarding here rather than at the call site
  # keeps a grower that can draw nothing on the same path as one that can: it
  # re-averages what it already holds over its new area (drawn_c = 0) instead of
  # carrying its old density onto more hectares and manufacturing carbon.
  dens <- if (pool$area > 0) pool$carbon / pool$area else 0
  drawn_c <- dens * drawn_area
  list(
    stock = (stock * old_area + drawn_c) / new_area,
    mass_moved = drawn_c,
    pool = list(carbon = pool$carbon - drawn_c, area = pool$area - drawn_area)
  )
}

# -- Soil-organic-nitrogen change ---------------------------------------------

# Net carbon loss (rate < 0) mineralizes nitrogen at the cropland-class
# mineralization C:N (son_change > 0, a positive N-release flux into the mineral
# pool that Module C consumes as an N input); net gain immobilizes nitrogen at
# the sequestration C:N (son_change < 0). This is the N-release-flux convention
# (negated relative to the source implementation's delta-SON-stock sign) so
# downstream consumers add it directly. The asymmetric ratios come from
# whep::soil_cn_ratios (Conventional rows).
# Nitrogen from the soil-carbon change, using the ratio the cell's NET change
# selects and then applying it to each class row.
#
# Put the class's input C:N back on the marched rows.
#
# `.cb_march_year()` selects its columns explicitly, so anything not needed by
# the marching arithmetic is dropped -- correctly, since the loop is the hot
# path. The input C:N is needed only afterwards, by `.cb_derive_son()`, so it
# is rejoined here on the same key rather than threaded through the loop.
#
# Absent (no `input_cn` on the classes, e.g. grassland and natural land, whose
# builders carry no input nitrogen) it simply does not attach, and
# `.cb_derive_son()` then takes the directional path it always did.
.cb_attach_input_cn <- function(marched, classes) {
  if (
    !rlang::has_name(classes, "input_cn") ||
      rlang::has_name(marched, "input_cn")
  ) {
    return(marched)
  }
  key <- c("lon", "lat", "polity_code", "land_use", "year")
  m_dt <- .cb_shallow_dt(marched)
  c_dt <- .cb_shallow_dt(.cb_select_cols(classes, c(key, "input_cn")))
  c_dt <- unique(c_dt, by = key)
  m_dt[c_dt, input_cn := i.input_cn, on = key]
  .cb_dt_to_tibble(m_dt, marched, classes)
}

# The C:N at which soil organic matter is FORMED, as a saturating function of
# the C:N of the carbon input that formed it.
#
#     CN_new = a - b / CN_input,   floored, then bounded by land use
#
# WHY THIS SHAPE. Two independent derivations give it, and they agree to about
# 0.1 C:N units across the whole range:
#
#   * fitted to residue incubations. Nicolardot, Recous & Mary (2001) fitted
#     `R_b = a - b/R` to 27 mature crop residues (a = 16.1, b = 123, floor
#     7.8); Justes, Mary & Nicolardot (2009) refitted it on 43 residues
#     (a = 15.4 +/- 0.6, b = 76 +/- 13). Nicolardot (2001) is also the
#     citation HSOCN's own nitrogen submodel follows.
#   * implemented in a process model. CENTURY/DayCent's `agdrat` sets the C:N
#     of new SOM from surface litter as the same algebraic function of the
#     litter's N concentration, shipping (16, 10, 0.02), i.e. 16 - 120/CN_in
#     floored at 10.
#
# At CN_input 30 / 50 / 80 / 130 the CENTURY form gives 12.0 / 13.6 / 14.5 /
# 15.1 and Nicolardot gives 12.0 / 13.6 / 14.6 / 15.2.
#
# WHY IT IS DAMPED, which is the point. The relation saturates, so a large
# change in input quality makes a small change in the ratio of what forms.
# Manzoni et al. (2008 Science 321:684; 2010 Ecol. Monogr. 80:89) fit the
# critical litter ratio as input^0.75 over ~2,600 litterbag samplings from 21
# datasets, with falling carbon-use efficiency as the mechanism. That damping
# is why long-term MINERAL nitrogen barely moves soil C:N (no significant
# response over 479 Chinese cropland sites, Li & Li 2025; 13.9 vs 14.1 after
# 113 years at Bad Lauchstadt, Francioli et al. 2016) while ORGANIC amendments
# move it a lot (FYM 12.4 vs 14.1 unfertilised at the same site).
#
# MARGINAL, NOT BULK. This is the ratio of newly formed material, which is the
# quantity WHEP needs, because its coefficient multiplies the CHANGE in soil
# carbon. Bulk soil C:N is strongly buffered and barely moves -- Kirkby et al.
# (2016) changed input stoichiometry hard for five years and the stable pool's
# stock moved enormously while its ratio did not; 60 treatments across 20
# French long-term experiments span only 7.8-13.0. Those results are about the
# bulk and do not contradict this.
#
# BOUNDS. Clamped to the IPCC 2019 Vol.4 Ch.11 Eq 11.8 ranges per land use
# (cropland 8-15, non-cropland 10-30), and it returns the land-use DEFAULT
# when no input ratio is available, so a caller with no input nitrogen gets
# exactly the previous behaviour.
.cbp_cn_cache <- new.env(parent = emptyenv())

.som_marginal_cn_coefs <- function() {
  if (!exists("coefs", envir = .cbp_cn_cache, inherits = FALSE)) {
    .cbp_cn_cache$coefs <- system.file(
      "extdata",
      "balances",
      "som_marginal_cn.csv",
      package = "whep"
    ) |>
      utils::read.csv(stringsAsFactors = FALSE) |>
      tibble::as_tibble()
  }
  .cbp_cn_cache$coefs
}

.cbp_som_cn_bounds <- function() {
  if (!exists("bounds", envir = .cbp_cn_cache, inherits = FALSE)) {
    .cbp_cn_cache$bounds <- system.file(
      "extdata",
      "balances",
      "som_cn_bounds.csv",
      package = "whep"
    ) |>
      utils::read.csv(stringsAsFactors = FALSE) |>
      tibble::as_tibble()
  }
  .cbp_cn_cache$bounds
}

# Whether an input ratio carries information. Shared by the value and the
# provenance stamp so the two cannot disagree about which route ran.
.soc_cn_input_usable <- function(input_cn) {
  is.finite(input_cn) & input_cn > 0
}

.soc_marginal_cn <- function(
  input_cn,
  cropland_class,
  method = "justes_2009"
) {
  coefs <- .som_marginal_cn_coefs()
  row <- coefs[coefs$method == method, ]
  if (nrow(row) != 1L) {
    cli::cli_abort(
      "Unknown {.arg method} {.val {method}}. Use one of
       {.val {coefs$method}}."
    )
  }
  bounds <- .cbp_som_cn_bounds()
  idx <- match(cropland_class, bounds$cropland_class)
  if (anyNA(idx)) {
    cli::cli_abort(
      "No SOM C:N bounds for cropland class
       {.val {unique(cropland_class[is.na(idx)])}}."
    )
  }
  out <- bounds$cn_default[idx]
  u_pos <- which(.soc_cn_input_usable(input_cn))
  if (length(u_pos) > 0L) {
    lo_eff <- pmax.int(bounds$cn_min, row$floor)
    raw <- row$a - row$b / input_cn[u_pos]
    iu <- idx[u_pos]
    out[u_pos] <- pmin.int(pmax.int(raw, lo_eff[iu]), bounds$cn_max[iu])
  }
  out
}

# WHAT THE ASYMMETRY MEANS. It is not two process stoichiometries. Soil C:N is
# FLEXIBLE, and the pair brackets the bulk ratio to say how far it moves: a
# soil gaining carbon is heading to a WIDER ratio, one losing carbon to a
# NARROWER one. Cropland bulk is 10 with 11 on gain and 8 on loss;
# non-cropland bulk is 15 with 15 and 11. The value is therefore a statement
# about where THAT SOIL's ratio is going, which is a property of the cell, not
# of whichever crop group happens to sit on part of it -- and the dataset
# documents both as applying to the NET change for the same reason.
#
# The bounds are expert parameterisation from the source implementation's
# coefficient workbook and carry no citation (see `soil_cn_ratios`); sourcing
# them is open.
#
# Choosing per row instead broke that. Crop groups (the default since
# c4900fe0) split cropland into several rows, so a cell with one group losing
# carbon and another gaining it picked 8 for the first and 11 for the second:
# a cell whose net cropland carbon did not move still booked +125 kg N/ha of
# mineralization and -90.9 of sequestration, inflating BOTH sides of the
# nitrogen balance and leaving ~34 kg N/ha net where nothing had changed.
# Picking the ratio at cell grain and applying it per row keeps each group's
# own son_change -- the per-group detail is not lost -- while making the rows
# sum to exactly the cell's net, because the ratio is then a constant across
# the cell.
.cb_derive_son <- function(marched, method_som_cn = "justes_2009") {
  .check_columns(
    marched,
    c("lon", "lat", "year", "area_ha", "land_use", "rate_mgc_ha"),
    "marched"
  )
  out <- tibble::as_tibble(marched)
  cropland_class <- .cb_cropland_class(out$land_use)
  if (rlang::has_name(out, "input_cn")) {
    cn_used <- .soc_marginal_cn(out$input_cn, cropland_class, method_som_cn)
    usable <- .soc_cn_input_usable(out$input_cn)
    out$method_som_cn <- data.table::fifelse(
      usable,
      method_som_cn,
      "land_use_default"
    )
  } else {
    cn <- .cb_cn_lookup()
    idx <- match(cropland_class, cn$cropland_class)
    dt <- data.table::data.table(
      lon = out$lon,
      lat = out$lat,
      year = out$year,
      cropland_class = cropland_class,
      prod = out$rate_mgc_ha * out$area_ha
    )
    dt[,
      net_rate := sum(prod, na.rm = TRUE),
      by = c("lon", "lat", "year", "cropland_class")
    ]
    cn_used <- data.table::fifelse(
      dt$net_rate < 0,
      cn$cn_mineralization[idx],
      cn$cn_sequestration[idx]
    )
    out$method_som_cn <- rep("directional_ipcc_range", nrow(out))
  }
  out$son_change_kgn_ha <- -out$rate_mgc_ha * 1000 / cn_used
  out
}

# Classify any land-use label as Cropland vs NonCropland for the C:N lookup.
# Case-insensitive so the LUH2 reader's lowercase classes (cropland, grassland,
# natural, urban) resolve: only "cropland" maps to the Cropland C:N pair, every
# other class maps to NonCropland.
.cb_cropland_class <- function(land_use) {
  u <- unique(land_use)
  lbl <- data.table::fifelse(.soc_is_cropland(u), "Cropland", "NonCropland")
  lbl[match(land_use, u)]
}

# The asymmetric C:N pair per cropland class (Conventional management). Keyed by
# cropland_class so .cb_derive_son joins on the classified label, never on the
# raw land-use string.
#
# CONVENTIONAL IS HARDCODED ON PURPOSE, not pending a parameter (issue 809).
# `whep::soil_cn_ratios` also ships Organic rows, and nothing here can reach
# them. That is the intended state: this balance has no management dimension --
# it is global and gridded -- so an argument selecting management could only be
# set world-wide, and running the whole world as organic is not a meaningful
# request. The Organic rows are reference values for downstream consumers; see
# the `management` entry of ?soil_cn_ratios. `test_datasets_balances.R` pins
# both halves, so exposing management later has to be a deliberate edit.
.cb_cn_lookup <- function() {
  whep::soil_cn_ratios |>
    dplyr::filter(.data$management == "Conventional") |>
    dplyr::select(
      "cropland_class",
      "cn_mineralization",
      "cn_sequestration"
    )
}

# -- Finalisation -------------------------------------------------------------

# Grid output keeps the per-cell per-class rows; polity output aggregates to
# (area_code, year), area-weighting the per-hectare densities so total carbon
# mass (stock x area) is conserved.
.cb_finalise <- function(marched, resolution, coverage) {
  if (resolution == "grid") {
    return(whep_carry_access(tibble::as_tibble(marched), marched))
  }
  marched |>
    dplyr::summarise(
      stock_mgc_ha = .cb_wmean(.data$stock_mgc_ha, .data$area_ha),
      mineralization_mgc_ha = .cb_wmean(
        .data$mineralization_mgc_ha,
        .data$area_ha
      ),
      c_input_mgc_ha = .cb_wmean(.data$c_input_mgc_ha, .data$area_ha),
      luc_transfer_mgc_ha = .cb_wmean(.data$luc_transfer_mgc_ha, .data$area_ha),
      dplyr::across(dplyr::any_of("luc_transfer_mgc"), sum),
      rate_mgc_ha = .cb_wmean(.data$rate_mgc_ha, .data$area_ha),
      son_change_kgn_ha = .cb_wmean(.data$son_change_kgn_ha, .data$area_ha),
      # Every method column, not a hand-listed subset. `any_of()` drops a name
      # it does not find in silence, so a column omitted here simply never
      # reaches the polity output while @return still promises it --
      # `method_soc_init` was lost exactly that way. Selecting by prefix means
      # a new method column cannot be forgotten.
      dplyr::across(dplyr::starts_with("method_"), \(x) x[1]),
      area_ha = sum(.data$area_ha),
      .by = c("polity_code", "year")
    ) |>
    # Attach the polity-year coverage to the rolled-up output. `area_ha` is the
    # modelled land, `input_land_ha` the land the land-use input gave the
    # polity-year before the climate drop, and `modelled_land_frac` the ratio
    # the densities in the same row are a mean over. Keyed with `year`, so it
    # is not a year-free territorial join.
    dplyr::left_join(
      dplyr::select(coverage, "polity_code", "year", "input_land_ha"),
      by = c("polity_code", "year")
    ) |>
    dplyr::mutate(
      modelled_land_frac = dplyr::if_else(
        .data$input_land_ha > 0,
        .data$area_ha / .data$input_land_ha,
        NA_real_
      )
    ) |>
    tibble::as_tibble() |>
    whep_carry_access(marched, coverage)
}

.cb_wmean <- function(value, weight) {
  w_sum <- sum(weight)
  if (is.na(w_sum)) {
    return(NA_real_)
  }
  if (w_sum == 0) {
    return(0)
  }
  sum(value * weight) / w_sum
}

# -- Default input readers ----------------------------------------------------

# The per-(cell, land-use class, year) carbon-input layer, assembled from the
# cropland (build_soil_carbon_inputs), grassland and natural
# (build_grass_natural_carbon_inputs) builders by build_carbon_inputs(). Grid
# grain is required: .cb_class_table() joins c_inputs onto the land-use areas
# per cell.
#
# Only the grazing inputs and the regime split's ratio and production are
# forwarded from the balance's own `data`. The rest of that list is keyed for
# the balance (its own land-use, climate and cover layers), and handing it to
# the input builders wholesale would silently change which layer they read.
.cb_read_c_inputs <- function(
  data = list(),
  years = NULL,
  crop_groups = list(),
  methods = list(basis = "renormalised", grazing = "whep")
) {
  build_carbon_inputs(
    resolution = "grid",
    data = list(
      livestock_intake = data$livestock_intake,
      excreta = data$excreta,
      regime_ratio = data$regime_ratio,
      regime_production = data$regime_production
    ),
    years = years,
    crop_groups = crop_groups,
    density_basis = methods$basis,
    method_grazing = methods$grazing,
    method_input_cn = methods$input_cn %||% "known_crops"
  )
}

# Yearly per-cell per-class land-use areas from LUH2 v2h (read_luh2_landuse()
# emits lowercase cropland/grassland/natural/urban classes, matching the
# carbon-input builders).
.cb_read_land_use <- function(years = NULL, country_grid = NULL) {
  read_luh2_landuse(
    resolution = "grid",
    years = years,
    data = if (!is.null(country_grid)) list(country_grid = country_grid)
  )
}

# The per cell-year monthly climate drivers get_soc_climate_drivers() produces
# (temperature, water surplus, soil moisture and clay_pct), from which
# .cb_climate_modifier_table() derives the selected model's native modifier.
# get_soc_climate_drivers() requires the per-cell clay and cell-polity
# crosswalk, supplied here from HWSD and the spatialization country grid.
.cb_read_climate <- function(years = NULL, country_grid = NULL, cache = NULL) {
  cell_polity <- .cbp_cached_cell_polity(country_grid, cache)
  clay <- .cbp_cached_hwsd_clay(cell_polity, cache)
  hydraulic <- .cbp_cached_soil_hydraulic(cell_polity, cache)
  # .socd_build() rather than get_soc_climate_drivers(): the reporting polity
  # columns the exported reader attaches cost ~27 GB on the 8.6e7-row table a
  # full span produces, and nothing here reads them -- the climate modifier keys
  # on (lon, lat, polity_code, year, month), and this function's own output gets
  # its reporting columns added at the end regardless (#624).
  .socd_build(
    run_dir = NULL,
    years = years,
    polity_validity = "keep",
    # `.socd_build()` has no default for this and evaluates it, so omitting it
    # aborts the whole gridded build at the input stage with
    # "argument \"partial_year\" is missing". This call supplies it
    # explicitly (a7e2e0bb, "fix(soc): pass partial_year, without which the
    # gridded build cannot start"); nothing in the suite reaches this path,
    # because it reads pins and multi-GB rasters. `"abort"` is the choice
    # `.wb_method_choices()` lists first, so this is the default behaviour
    # made explicit, not a new one.
    partial_year = "abort",
    data = list(
      clay = clay,
      soil_hydraulic = hydraulic,
      cell_polity = cell_polity
    )
  )
}

.cbp_cached_cell_polity <- function(country_grid, cache) {
  if (
    !is.null(cache) && exists("cell_polity", envir = cache, inherits = FALSE)
  ) {
    return(cache$cell_polity)
  }
  sup <- country_grid %||% .carbon_cell_support(geographic_key = "polity")
  cols <- c("lon", "lat", "polity_code")
  cp <- dplyr::distinct(.cb_select_cols(sup, cols))
  if (!is.null(cache)) {
    cache$cell_polity <- cp
  }
  cp
}

.cbp_cached_hwsd_clay <- function(cell_polity, cache) {
  if (!is.null(cache) && exists("clay", envir = cache, inherits = FALSE)) {
    return(cache$clay)
  }
  clay <- .cb_hwsd_clay(cell_polity)
  if (!is.null(cache)) {
    cache$clay <- clay
  }
  clay
}

.cbp_cached_soil_hydraulic <- function(cell_polity, cache) {
  if (
    !is.null(cache) &&
      exists("soil_hydraulic", envir = cache, inherits = FALSE)
  ) {
    return(cache$soil_hydraulic)
  }
  hydraulic <- read_soil_hydraulic(data = list(cell_polity = cell_polity))
  if (!is.null(cache)) {
    cache$soil_hydraulic <- hydraulic
  }
  hydraulic
}

# Standalone per-cell clay reader (only reached when the resolved climate table
# carries no clay_pct); the HWSD clay cropped to the spatialization country grid.
.cb_read_clay <- function() {
  sup <- .carbon_cell_support(geographic_key = "polity")
  cols <- c("lon", "lat", "polity_code")
  .cb_hwsd_clay(dplyr::distinct(.cb_select_cols(sup, cols)))
}

# Observed 0-30 cm topsoil organic carbon from HWSD, used only when
# `init = "hwsd"` and `data$initial_soc` is not pre-loaded.
.cb_read_hwsd_soc <- function() {
  read_hwsd_topsoil_soc()
}

# Whether to print phase-progress feedback. Real runs (including non-interactive
# Rscript batch runs, which are the common way this multi-minute model is run)
# should show progress so the user is never left staring at a silent process;
# under testthat it is suppressed so the test log stays clean. The march bar
# (purrr `.progress`) is separately gated by cli's show-after delay, so it never
# renders for the fast test fixtures and needs no explicit guard.
.cb_show_progress <- function() {
  !identical(Sys.getenv("TESTTHAT"), "true")
}

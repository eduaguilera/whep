# Gridded soil water balance from LPJmL hydrology outputs.
#
# Closes the cell water budget, in mm/yr:
#   water input equals AET plus runoff plus drainage plus soil-water change,
# where AET is the sum of the three LPJmL evapotranspiration components
# (transpiration, evaporation, interception; there is no direct LPJmL AET, PET
# or temperature output) and water_input is precipitation plus irrigation.
# drainage_mm is LPJmL deep seepage (mseepage.nc): the deep-drainage term that
# soil-nitrogen leaching consumes downstream. runoff_mm is the water that leaves
# the cell as runoff WITHOUT passing through that seepage: it is NOT a leaching
# term, but it must appear in the budget for it to close. LPJmL's mrunoff.nc is
# total runoff and already contains the seepage (it recharges groundwater, whose
# outflow LPJmL adds to runoff), so runoff_mm is never mrunoff.nc itself: until
# whep#1530 it was, and the budget counted the seepage twice, missing closure by
# -19% (2009) and -21% (2010) of water input on the 6.1.1 run. See the header of
# R/lpjml_hydrology.R for the LPJmL source lines. A second resolution aggregates
# the grid to polity totals.
#
# CONFIRMED LPJmL FACTS are documented at the top of R/lpjml_hydrology.R; this
# file only combines the variables that reader returns.

#' Build a gridded soil water balance from LPJmL hydrology.
#'
#' @description
#' Combines LPJmL monthly hydrology outputs into an annual per-cell water
#' balance that closes as `water_input_mm = aet_mm + runoff_mm + drainage_mm +
#' soil_water_change_mm`. Actual evapotranspiration (`aet_mm`) is the sum of the
#' transpiration, evaporation and interception components (LPJmL has no direct
#' AET, PET or temperature output). Water input is precipitation plus
#' irrigation. `drainage_mm` is LPJmL deep seepage, the leaching driver
#' downstream; `runoff_mm` is the runoff that does not pass through that
#' seepage, which leaves the cell laterally and is not a leaching term but must
#' appear in the budget. LPJmL's own total runoff (`mrunoff.nc`) is not used as
#' `runoff_mm` directly, because it already contains the seepage: the seepage
#' recharges groundwater and LPJmL adds the groundwater outflow to runoff, so
#' adding seepage on top of it books that water twice. Drainage defaults to
#' native seepage; the `"residual"` method instead reconstructs it as
#' `water_input - aet - runoff - soil_water_change`, for use only when the
#' seepage file is absent. Evapotranspiration is split into a blue
#' (irrigation-sourced) and green (rain-sourced) part. The result is
#' returned per grid cell, or aggregated to polity totals when
#' `resolution = "polity"`.
#'
#' The output also exposes the footprint-relevant terms folded into the budget:
#' `prec_mm` (precipitation) and `irrig_mm` (applied irrigation, the gross
#' blue-water volume), which satisfy `water_input_mm = prec_mm + irrig_mm`;
#' `blue_consump_mm` and `green_consump_mm`, the LPJmL-native consumptive blue
#' and green water (the per-CFT `cft_consump_water_b` / `cft_consump_water_g`
#' cubes when supplied, summed over the bands `bands` selects, otherwise the
#' blue and green AET); and `cft_nir_mm`,
#' the net irrigation requirement (LPJmL `cft_nir`), the net blue-water demand,
#' summed to cell level when `data$cft_nir` is supplied and `NA` otherwise.
#' Potential evapotranspiration (`pet_mm`) comes from the CRU climate forcing
#' that drives the LPJmL run and is `NA` until that forcing is wired (see
#' `data$pet`); no PET formula is fabricated here.
#'
#' @param method Named list selecting the estimation method for each term:
#'   `aet` (`"components"`, the only method), `drainage` (`"seepage"` default,
#'   LPJmL native seepage, or `"residual"`, a seepage reconstruction from the
#'   budget residual usable only when the seepage file is absent), `runoff`
#'   (`"total_minus_seepage"` default, LPJmL total runoff less the seepage it
#'   already contains, or `"surface_lateral"`, the sum of LPJmL's surface and
#'   lateral runoff outputs; see *Runoff* below) and
#'   `blue_green` (`"cft_native"` default, per-crop blue/green consumptive
#'   water, or `"irrig_share"`, the irrigation share of water input). Members
#'   left out take their default. `"cft_native"` warns when the per-CFT cubes
#'   report consumptive blue water on a *rainfed* band, which no irrigation can
#'   supply: that is the signature of an LPJmL 6.x run without the green/blue
#'   fix, whose split is unusable (the numbers are still returned, so the
#'   warning changes nothing; `"irrig_share"` does not read those cubes).
#'
#'   `partial_year` is the one member that is a policy rather than a method:
#'   what to do when a cell-year does not carry all twelve months, so that
#'   summing it to an annual flux would return a total over eleven. `"abort"`
#'   (default) refuses, naming the absent cell-months; `"warn"` returns the
#'   short sums; `"drop"` excludes the incomplete cell-years, so the year is
#'   absent rather than wrong. It is stamped into `method_water` as
#'   `partial:<choice>` only when it is not the default, because `"abort"` and
#'   `"warn"` return byte-identical numbers and only `"drop"` removes rows a
#'   reader could not otherwise account for.
#'
#'   *Runoff.* The two `runoff` methods are two ways of removing the seepage
#'   from LPJmL's total runoff, and they differ in what else they keep.
#'   `"total_minus_seepage"` keeps every other runoff component LPJmL routes
#'   (surface, lateral, snow, TOPMODEL baseflow and the lateral-water
#'   overflow), and treats this year's seepage as this year's groundwater
#'   outflow. Where groundwater storage changes within the year that
#'   difference lands in `runoff_mm`, which can then be negative (2.1% of
#'   cells in 2009 and 2.2% in 2010 on the LPJmL 6.1.1 run). `"surface_lateral"`
#'   reads `mrunoff_surf.nc` and `mrunoff_lat.nc`, never negative, but LPJmL
#'   does not write its baseflow or overflow, so they fall out of the budget.
#'   On that run, summed over 58,795 cells, the budget residual is +3.6% (2009)
#'   and +1.3% (2010) of water input with `"total_minus_seepage"`, and +6.8%
#'   and +4.2% with `"surface_lateral"`, against -19.2% and -21.4% when the
#'   seepage was counted twice. `drainage = "residual"` requires
#'   `"surface_lateral"`: `"total_minus_seepage"` needs the seepage that the
#'   residual method exists to do without. Because it then also absorbs the
#'   baseflow and overflow, the residual exceeds seepage (by 30% in 2009 and
#'   19% in 2010 on that run).
#' @param resolution `"grid"` (per cell, default) or `"polity"` (aggregated to
#'   `year` and `area_code`).
#' @param bands Optional character vector of LPJmL crop-functional-type band
#'   names restricting which bands the per-CFT consumptive-water and net
#'   irrigation terms are summed over, e.g. `"rainfed grassland"` to charge a
#'   grazing footprint the grassland water alone. `NULL` (default) sums every
#'   band, the whole-cell total. Bands are matched on the `band_name` the file
#'   itself carries, so an unknown name aborts rather than silently returning
#'   the whole-cell total; the band index is never used, because which crop a
#'   given index denotes is a property of how the run was configured. Only
#'   `blue_consump_mm`, `green_consump_mm` and `cft_nir_mm` are per-CFT, so
#'   this leaves the water budget itself untouched: `aet_mm`, `runoff_mm`,
#'   `drainage_mm`, `soil_water_change_mm` and the blue/green AET split
#'   (`aet_blue_mm`, `aet_green_mm`) are whole-cell quantities and take the same
#'   values whatever `bands` asks for. The split in particular is computed from
#'   the all-band consumptive totals, never the selected ones, because the
#'   fraction of a cell's evapotranspiration that came from irrigation cannot
#'   depend on which crop the caller asked about.
#'
#'   `bands` is also the only route to per-crop water today: read the per-CFT
#'   cubes once into `data`, then call once per band. Nothing in WHEP consumes
#'   the per-crop numbers yet, and on an LPJmL 6.x run without the green/blue
#'   fix their blue/green split is unusable (see `method`), so treat a per-band
#'   blue-water series as provisional.
#' @param polity_validity What to do with a row whose `(area_code, year)`
#'   resolves to a polity that did not exist in that year (the cell-polity
#'   crosswalk has no year dimension, so an early-20th-century cell is labelled
#'   with its present-day territory). `"keep"` (default) keeps every row, which
#'   is the historical behaviour, and warns naming the rows, years and area
#'   codes involved. `"flag"` keeps them and adds the per-row logical
#'   `reporting_polity_out_of_span`, marking exactly which rows are stand-ins.
#'   `"drop"` removes them. All three warn; only `"drop"` changes the numbers.
#'   See [polity_coverage_gaps()], which reports the same rows for an
#'   already-built table.
#' @param data Optional named list of pre-loaded inputs to avoid NetCDF reads:
#'   hydrology tibbles `transp`, `evap`, `interc`, `prec`, `irrig`, `runoff`
#'   (LPJmL total runoff), `runoff_surf` and `runoff_lat` (read only for
#'   `runoff = "surface_lateral"`) and `seepage` (each `lon`, `lat`, `year`,
#'   `value`; annual-summed
#'   automatically when a `month` column is present), `swc` (`lon`, `lat`,
#'   `year`, `month`, `layer`, `value` fractional saturation), optional
#'   per-crop consumptive water `cft_consump_water_b` and `cft_consump_water_g`
#'   (each `lon`, `lat`, `year`, `value` mm/yr), an optional `cft_nir`
#'   net-irrigation-requirement input (`lon`, `lat`, `year`, `value` mm/yr,
#'   summed to cell level when supplied; exposed as `cft_nir_mm`, else `NA`)
#'   and a `cell_polity` crosswalk (`lon`, `lat`, `area_code`, `polity_frac`,
#'   `cell_area_ha`). Each falls back to [read_lpjml_hydrology()] when absent,
#'   except `cft_nir` (see Details), `pet` and the consumptive-water inputs.
#'   Read the latter with
#'   `read_lpjml_hydrology("cft_consump_water_g", monthly = FALSE)`, which
#'   names their CFT bands so `bands` can select among them.
#'
#'   Supplying any per-CFT cube also requires `stand_frac` (`lon`, `lat`,
#'   `year`, `band_name` or `band`, `value`), the per-CFT stand area
#'   fractions, read by default with
#'   `read_lpjml_hydrology("stand_frac", monthly = FALSE)`. Every per-CFT cube
#'   is a density per square metre of ITS OWN STAND, so its bands must be
#'   weighted by these fractions before they are summed to a cell. Without
#'   them the aggregation aborts rather than returning an unweighted sum,
#'   which is not a whole-cell total at all: it overstates by
#'   1 / (managed fraction of the cell).
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble. For `resolution = "grid"`: `lon`, `lat`, `area_code`,
#'   `year`, `water_input_mm`, `prec_mm`, `irrig_mm`, `pet_mm`, `aet_mm`,
#'   `aet_blue_mm`, `aet_green_mm`, `blue_consump_mm`, `green_consump_mm`,
#'   `cft_nir_mm`, `drainage_mm`, `runoff_mm`, `soil_water_change_mm` and
#'   `method_water`. For `resolution = "polity"`: the same terms aggregated to
#'   `year` and `area_code`. Both resolutions carry the polity columns below,
#'   plus `reporting_polity_out_of_span` when `polity_validity = "flag"`.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_water_balance(example = TRUE)
build_water_balance <- function(
  method = list(),
  resolution = c("grid", "polity"),
  polity_validity = c("keep", "flag", "drop"),
  data = list(),
  bands = NULL,
  example = FALSE
) {
  resolution <- rlang::arg_match(resolution)
  polity_validity <- rlang::arg_match(polity_validity)
  method <- .wb_resolve_method(method)
  if (isTRUE(example)) {
    return(.wb_example(method, resolution, polity_validity))
  }
  attached <- .wb_read_inputs(data, method, bands) |>
    .wb_compute_terms(method) |>
    .wb_blue_green(method) |>
    .wb_attach_polity(data)
  entered <- .nb_enter_polity(attached)
  entered$data |>
    .wb_finalise(method, resolution) |>
    .nb_exit_polity(entered) |>
    .balance_polity_tail(polity_validity) |>
    whep_carry_access(attached, data)
}

#' Assemble monthly SOC climate drivers from CRU climate and LPJmL hydrology.
#'
#' @description
#' Builds the monthly per-cell climate drivers the soil-organic-carbon
#' decomposition modifiers consume: air temperature, topsoil soil-water
#' saturation, monthly precipitation and potential evapotranspiration (the
#' Century modifier drivers), the monthly water-minus-potential-
#' evapotranspiration surplus (the RothC/HSOC driver), the annual water balance
#' (the AMG driver), the volumetric soil water content with its field-capacity,
#' wilting-point and porosity references (the ICBM moisture drivers) and clay
#' content. Air temperature comes from CRU TS 4.09 ([read_cru_climate()]
#' `"tmp"`, degrees Celsius); potential evapotranspiration from CRU `"pet"`
#' (mm/day), converted to a monthly total by multiplying by the days in the
#' month; the water input (precipitation plus irrigation) from the LPJmL run so
#' it is consistent with the hydrology that produced the soil water content; and
#' soil water content from LPJmL directly ([read_lpjml_hydrology()] `"swc"`,
#' topmost layer). The soil hydraulic references (field capacity, wilting point,
#' porosity) come from the dominant HWSD texture class of each cell via
#' [read_soil_hydraulic()], and the volumetric soil water content is
#' `theta = swc_topsoil * porosity` (the LPJmL fractional saturation scaled by
#' the cell porosity). Clay content is a soil-texture covariate supplied via
#' `data$clay`; the polity key comes from a cell-polity crosswalk
#' (`data$cell_polity`).
#'
#' @details
#' The monthly PET total is `pet_mm = pet_mm_day * days_in_month`; the monthly
#' water surplus is `water_minus_pet_mm = (precip_mm + irrig_mm) - pet_mm`; and
#' the annual water balance `water_balance_mm` is the per-cell-year sum of that
#' surplus, repeated across every month of the cell-year so it can drive the AMG
#' modifier that expects one annual scalar per cell-year. `precip_mm` carries
#' precipitation only (irrigation excluded), as the Century moisture factor
#' expects. The volumetric soil water content `theta = swc_topsoil * porosity`
#' varies by month with the LPJmL saturation, while its `t_field`, `t_wilt` and
#' `porosity` references are static per cell (the dominant HWSD texture class'
#' properties), together driving the ICBM piecewise moisture response. The water
#' input basis is recorded in `method_water_input` (`"lpjml_prec_irrig"`, LPJmL
#' precipitation plus irrigation). Air temperature (CRU) and the soil texture
#' products (clay, hydraulic properties) are not LPJmL outputs, hence the mixed
#' sources.
#'
#' The drivers cover the intersection of the CRU and LPJmL grids. CRU TS 4.09
#' masks as water 22 of the 58,795 cells the `lpjml-soc-hydrology` pin carries
#' (small islands, coasts and large lakes), so those cells are excluded; the
#' function reports the count every time it drops any (a message of class
#' `whep_socd_cell_shortfall`) and aborts (class `whep_socd_cell_loss`) when
#' more than 0.1% of the LPJmL cells in any year have no climate series.
#'
#' @param run_dir Path to the LPJmL run output directory. `NULL` (default) uses
#'   `WHEP_LPJML_RUN_DIR` when set, and the pinned `lpjml-soc-hydrology`
#'   artifact otherwise, so running LPJmL is not a prerequisite. That artifact
#'   holds only the three LPJmL monthly drivers (topsoil saturation,
#'   precipitation, irrigation); air temperature still comes from CRU and the
#'   texture products from HWSD, both downloadable, so neither is pinned.
#' @param years Optional integer vector of calendar years to keep. `NULL` keeps
#'   every year the inputs cover.
#' @inheritParams build_water_balance
#' @param partial_year What to do when a cell-year does not carry all twelve
#'   months by the time `water_balance_mm` is summed. A cell-month survives to
#'   that point only if CRU temperature, CRU PET, LPJmL precipitation and LPJmL
#'   irrigation all carry it, so an inner join can strip one and the annual
#'   surplus is then summed over eleven with nothing `NA` and no row visibly
#'   lost. `"abort"` (default) refuses, naming the absent cell-months; `"warn"`
#'   returns the short sums; `"drop"` excludes the affected cell-years.
#' @param data Optional named list of pre-loaded inputs, each falling back to
#'   its reader when absent: `temp` (CRU `tmp`, `lon`, `lat`, `year`, `month`,
#'   `value` degrees Celsius), `pet` (CRU `pet`, same schema, mm/day), `prec`
#'   and `irrig` (LPJmL monthly, `lon`, `lat`, `year`, `month`, `value` mm/month),
#'   `swc` ([read_lpjml_hydrology()] soil water content), `clay` (`lon`, `lat`,
#'   `clay_pct`, required), `cell_polity` (`lon`, `lat`, `area_code`, the polity
#'   crosswalk, required) and `soil_hydraulic` (`lon`, `lat`, `t_field`,
#'   `t_wilt`, `porosity`; falls back to [read_soil_hydraulic()], cropped to
#'   `cell_polity` when supplied).
#'
#'   `cell_polity` is used only to **label** each cell with an `area_code` and
#'   to restrict the grid to the cells it covers; no quantity here is ever
#'   multiplied by an area. It therefore decides this function's **footprint**,
#'   and callers that pass different crosswalks get different footprints from
#'   one function. The carbon path passes the polycell support
#'   ([build_polycell_support()], via [read_polycell_support()]); the water path
#'   still passes [build_cell_polity()] until it migrates, so the two footprints
#'   differ by the crosswalks' own difference until then.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `area_code`, `year`, `month`, `temp_c`,
#'   `swc_topsoil`, `precip_mm` and `pet_mm` (monthly, the Century modifier
#'   drivers), `water_minus_pet_mm` (the monthly RothC/HSOC surplus),
#'   `water_balance_mm` (the annual sum of `water_minus_pet_mm`, the AMG
#'   modifier driver, repeated across a cell-year's months), `clay_pct`,
#'   `theta`, `t_field`, `t_wilt` and `porosity` (the ICBM moisture drivers:
#'   the monthly volumetric soil water content and its static field-capacity,
#'   wilting-point and porosity references) and `method_water_input`, plus the
#'   polity columns below, plus `reporting_polity_out_of_span` when
#'   `polity_validity = "flag"`.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' get_soc_climate_drivers(example = TRUE)
get_soc_climate_drivers <- function(
  run_dir = NULL,
  years = NULL,
  polity_validity = c("keep", "flag", "drop"),
  partial_year = c("abort", "warn", "drop"),
  data = list(),
  example = FALSE
) {
  polity_validity <- rlang::arg_match(polity_validity)
  partial_year <- rlang::arg_match(partial_year)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_soc_climate_drivers(),
      polity_validity
    ))
  }
  out <- .socd_build(run_dir, years, polity_validity, partial_year, data)
  if (rlang::has_name(out, "polity_code")) {
    out_tbl <- tibble::as_tibble(out)
    if (polity_validity == "flag") {
      out_tbl <- .mark_polity_validity(out_tbl, .polity_validity_gaps(out_tbl))
    }
    return(whep_carry_access(out_tbl, out, data))
  }
  status <- if (polity_validity == "flag") "flag" else NULL
  .add_reporting_polity_columns(out, mapping_status = status) |>
    whep_carry_access(out, data)
}

# The monthly SOC climate drivers WITHOUT the reporting polity columns.
#
# Those four columns -- two of them character -- cost ~27 GB when attached to
# the 8.6e7-row table a 1901-2022 span produces, and build_carbon_balance()
# never reads them off this table: it keys the climate modifier on
# (lon, lat, area_code, year, month) and adds its own reporting columns to its
# own output. Polity validity itself still applies here, because it can drop
# rows. The exported wrapper above attaches the columns, so its contract is
# unchanged (#624).
.socd_build <- function(run_dir, years, polity_validity, partial_year, data) {
  pin <- .socd_pin_hydrology(data, run_dir, years)
  swc <- .wb_swc_topsoil(data, run_dir, years, pin)
  sources <- .socd_monthly_sources(data, run_dir, years, pin)
  pin_access <- if (identical(whep_data_access(pin), "restricted")) {
    whep_carry_access(tibble::tibble(), pin)
  } else {
    NULL
  }
  fast_base <- .socd_fast_base(swc, sources, partial_year, pin_access)
  monthly <- if (is.null(fast_base)) {
    .socd_monthly_from_sources(sources, pin_access, partial_year)
  } else {
    NULL
  }
  # The pin carries swc_topsoil, prec_mm and irrig_mm for every requested year --
  # ~12 GB at 1901-2022 -- and nothing below reads it, because swc and monthly
  # (or fast_base) are already derived from it. Left referenced it stays
  # resident through assembly, which is exactly where this read peaks. Releasing
  # `sources` here frees the four monthly source series too.
  rm(pin, sources)
  if (!is.null(fast_base)) {
    rm(swc)
  }
  .collect_garbage()
  clay <- .wb_require_input(data$clay, "clay", c("clay_pct"))
  polity <- .wb_normalize_cell_polity(data$cell_polity)
  hydraulic <- .socd_soil_hydraulic(data)
  soil_temp <- .socd_soil_temp(data, run_dir, years)
  out <- if (!is.null(fast_base)) {
    .socd_fast_assemble(fast_base, clay, polity, hydraulic, soil_temp)
  } else {
    .assemble_soc_drivers(swc, monthly, clay, polity, hydraulic, soil_temp)
  }
  .apply_polity_validity(out, polity_validity)
}

# ---- Private helpers --------------------------------------------------

# Allowed members per method, with the default (first element) the most
# rigorous. Members the caller omits take their default; bad values abort.
.wb_method_choices <- function() {
  list(
    aet = c("components"),
    drainage = c("seepage", "residual"),
    runoff = c("total_minus_seepage", "surface_lateral"),
    blue_green = c("cft_native", "irrig_share"),
    partial_year = c("abort", "warn", "drop")
  )
}

# Fill missing method members with their defaults and validate each choice.
.wb_resolve_method <- function(method) {
  if (!is.list(method) || is.data.frame(method)) {
    cli::cli_abort(
      "{.arg method} must be a named list of method choices.",
      class = "whep_wb_invalid_method"
    )
  }
  choices <- .wb_method_choices()
  if (length(method) > 0L) {
    nms <- names(method)
    if (is.null(nms) || any(is.na(nms) | !nzchar(nms))) {
      cli::cli_abort(
        "Every entry in {.arg method} must be named.",
        class = "whep_wb_invalid_method"
      )
    }
    unknown <- setdiff(nms, names(choices))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg method} entr{?y/ies}: {.field {unknown}}.",
          i = "Allowed keys are {.field {names(choices)}}."
        ),
        class = "whep_wb_invalid_method"
      )
    }
  }
  resolved <- purrr::imap(choices, function(allowed, key) {
    rlang::arg_match0(method[[key]] %||% allowed[[1]], allowed, arg_nm = key)
  })
  .wb_check_runoff_drainage(resolved)
  resolved
}

# Residual drainage exists for a run without the seepage file, and
# total_minus_seepage subtracts exactly that file, so the pair has no answer:
# the residual would cancel to input - aet - total runoff - storage change,
# whatever the seepage is. Refuse rather than pick a runoff for the caller.
.wb_check_runoff_drainage <- function(method) {
  if (method$drainage != "residual") {
    return(invisible(NULL))
  }
  if (method$runoff == "surface_lateral") {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.code drainage = \"residual\"} needs
       {.code runoff = \"surface_lateral\"}.",
      i = "{.code runoff = \"{method$runoff}\"} subtracts the seepage the
           residual method is meant to reconstruct.",
      i = "Pass {.code method = list(drainage = \"residual\",
           runoff = \"surface_lateral\")}."
    ),
    class = "whep_wb_runoff_drainage"
  )
}

# Read each hydrology flux (from data$<var> or the NetCDF reader), annual-sum
# it and join on the cell-year key into one wide tibble. The seepage term uses
# the reader's logical "drainage" var (mseepage.nc) but the data override key is
# `seepage`. The soil-water-change term is appended from the layered swc.
.wb_read_inputs <- function(data, method, bands = NULL) {
  flux_vars <- .wb_flux_vars(method)
  raw_fluxes <- purrr::imap(flux_vars, function(reader_var, name) {
    data[[name]] %||%
      read_lpjml_hydrology(
        reader_var,
        monthly = FALSE,
        partial_year = method$partial_year
      )
  })
  flux_parts <- .wbp_annual_flux_batch(raw_fluxes, method$partial_year)
  swc_raw <- data$swc %||% read_lpjml_hydrology("swc", monthly = TRUE)
  swc <- .wb_swc_change(swc_raw, method$partial_year)
  wide <- .wbp_inner_join_many(
    c(flux_parts, list(swc)),
    c("lon", "lat", "year")
  ) |>
    whep_carry_access(raw_fluxes, swc_raw)
  .wb_attach_cft_consump(wide, data, bands, method)
}

# The fluxes a method set reads: name -> reader logical var; data overrides use
# the name (e.g. data$seepage). The runoff method decides which runoff files are
# read; the seepage is read whenever drainage is native seepage, which is also
# every case total_minus_seepage is allowed (.wb_check_runoff_drainage()).
.wb_flux_vars <- function(method) {
  runoff <- switch(
    method$runoff,
    total_minus_seepage = c(runoff = "runoff"),
    surface_lateral = c(runoff_surf = "runoff_surf", runoff_lat = "runoff_lat")
  )
  seepage <- if (method$drainage == "seepage") c(seepage = "drainage")
  c(
    transp = "transp",
    evap = "evap",
    interc = "interc",
    prec = "prec",
    irrig = "irrig",
    runoff,
    seepage
  )
}

# Warn when the per-CFT consumptive-water cubes carry the LPJmL 6.x green/blue
# defect, which makes the cft_native split wrong (#710, #737): 6.x merged the
# green and blue infiltration routines into one call that keeps the irrigation
# branch's constant green influx fraction of 0, so infiltrating rain is booked
# as blue and the green fraction of soil water decays even on stands that are
# never irrigated. Fixed upstream in lbm364dl/LPJmL#3.
#
# Detected from the data, not from a version stamp: a run directory carries
# none, and runs from both model versions can sit side by side. A rainfed CFT
# band receives no irrigation, so its consumptive blue water must be ~0.
#
# Measured on year 2005 of three completed global runs, exactly as this helper
# computes it -- sum(blue) / (sum(blue) + sum(green)) over every rainfed band
# and cell of read_lpjml_hydrology()'s output, with no cftfrac weighting:
#   6.1.1 run without the fix (global_1901-2023_spinup_300_..._lpjml611) 0.899
#   6.1.1 run with the fix    (the same run, ..._socn_diag)              0.0199
#   5.9.7 run                 (global_1901-2023_spinup_200_our_inputs)   0.0002
# A correct run is not exactly zero -- a cell's soil water can carry over from
# a stand irrigated in an earlier year, and it is the "rainfed others" and rice
# bands that carry nearly all of the residue -- so `tol` sits between the two
# clusters at their geometric middle: 5x above the largest correct value and 9x
# below the defect. Weighting each band by cftfrac widens the gap (0.780 /
# 0.0029 / 0.0000), so the unweighted form used here is the conservative one.
# The check reads the inputs as supplied, before `bands` narrows them, so it
# sees every rainfed band even when the caller asked for one crop.
.wb_warn_rainfed_blue <- function(blue, green, tol = 0.10) {
  if (
    is.null(blue) ||
      is.null(green) ||
      !rlang::has_name(blue, "band_name") ||
      !rlang::has_name(green, "band_name")
  ) {
    return(invisible(NULL))
  }
  rf_b <- .wbp_is_rainfed(blue[["band_name"]])
  rf_g <- .wbp_is_rainfed(green[["band_name"]])
  if (!any(rf_b) || !any(rf_g)) {
    return(invisible(NULL))
  }
  tot_b <- sum(blue[["value"]][rf_b], na.rm = TRUE)
  tot_g <- sum(green[["value"]][rf_g], na.rm = TRUE)
  tot <- tot_b + tot_g
  if (!is.finite(tot) || tot <= 0) {
    if (is.infinite(tot_b) && tot_b > 0 && is.finite(tot_g)) {
      share <- 1
    } else {
      return(invisible(NULL))
    }
  } else {
    share <- tot_b / tot
  }
  if (!is.finite(share) || share <= tol) {
    return(invisible(NULL))
  }
  pct <- round(100 * share, 1)
  bands <- sort(unique(blue[["band_name"]][rf_b]))
  cli::cli_warn(
    c(
      "Rainfed CFT bands carry {.val {pct}}% of their consumptive water as
       blue, which is impossible: they receive no irrigation.",
      i = "These inputs come from an LPJmL 6.x run without the green/blue fix
           (lbm364dl/LPJmL#3), which books infiltrating rain as blue water.",
      i = "{.code blue_green = \"cft_native\"} is therefore wrong here. Use a
           run built with the fix, or
           {.code method = list(blue_green = \"irrig_share\")}, which does not
           read these cubes.",
      i = "Rainfed band{cli::qty(length(bands))}{?s} seen: {.val {bands}}."
    ),
    class = "whep_rainfed_blue_water"
  )
}

.wbp_is_rainfed <- function(band_name) {
  if (length(band_name) == 0L) {
    return(logical(0L))
  }
  u <- unique(band_name)
  rf <- !is.na(u) & startsWith(as.character(u), "rainfed")
  if (!any(rf)) {
    return(logical(length(band_name)))
  }
  rf[match(band_name, u)]
}

# Attach cell-level blue/green consumptive water and net irrigation requirement
# (mm/yr) from the per-CFT `cft_consump_water_b` / `cft_consump_water_g` /
# `cft_nir` inputs, summing the crop-band values per cell-year. Columns are NA
# when the corresponding per-CFT input is not supplied; the all-NA blue/green
# consumptive columns make the cft_native split fall back (see .wb_blue_green()).
# `bands` restricts which CFT bands are summed (see .wb_filter_bands()).
#
# Two blue/green pairs come out of here, and they are not interchangeable
# (#916). The `consump_*_mm` pair is band-restricted and is what the output
# reports: "the water of the crops you asked for". The `consump_*_all_mm` pair
# always totals every band and is the whole cell's, which is what the AET split
# must use -- aet_blue_mm / aet_green_mm are cell budget terms, so the fraction
# of the cell's AET that came from irrigation cannot depend on which crop the
# caller asked about. With `bands = NULL` the two pairs are the same column, so
# nothing is read or joined twice on the default path.
.wb_attach_cft_consump <- function(wide, data, bands = NULL, method = NULL) {
  if (identical(method$blue_green, "cft_native")) {
    .wb_warn_rainfed_blue(data$cft_consump_water_b, data$cft_consump_water_g)
  }
  stand_frac <- .wb_stand_frac(data)
  band_inputs <- list(
    consump_blue_mm = data$cft_consump_water_b,
    consump_green_mm = data$cft_consump_water_g,
    cft_nir_mm = data$cft_nir
  )
  out <- purrr::reduce2(
    purrr::map(band_inputs, .wb_filter_bands, bands = bands),
    names(band_inputs),
    .wb_join_cell_band,
    .init = wide,
    stand_frac = stand_frac
  )
  .wb_attach_cell_consump(out, data, bands, stand_frac) |>
    whep_carry_access(
      wide,
      stand_frac,
      data$cft_consump_water_b,
      data$cft_consump_water_g,
      data$cft_nir
    )
}

# Attach the all-band (whole-cell) blue/green consumptive totals the AET split
# uses. When no bands were selected these equal the reported columns, so they
# are copied rather than re-summed.
.wb_attach_cell_consump <- function(out, data, bands, stand_frac = NULL) {
  if (is.null(bands)) {
    return(dplyr::mutate(
      out,
      consump_blue_all_mm = consump_blue_mm,
      consump_green_all_mm = consump_green_mm
    ))
  }
  cell_inputs <- list(
    consump_blue_all_mm = data$cft_consump_water_b,
    consump_green_all_mm = data$cft_consump_water_g
  )
  purrr::reduce2(
    cell_inputs,
    names(cell_inputs),
    .wb_join_cell_band,
    .init = out,
    stand_frac = stand_frac
  )
}

# The per-CFT stand fractions, needed to weight every other per-CFT cube.
#
# Read only when a per-CFT input is actually present, so a caller who never
# asks for consumptive water or the net irrigation requirement still needs no
# run directory.
.wb_stand_frac <- function(data) {
  cubes <- list(
    data$cft_consump_water_b,
    data$cft_consump_water_g,
    data$cft_nir
  )
  cubes <- purrr::compact(cubes)
  if (length(cubes) == 0L) {
    return(NULL)
  }
  if (!is.null(data$stand_frac)) {
    return(data$stand_frac)
  }
  # Restricted to the years the supplied cubes actually cover. Unrestricted,
  # this read pulls all 274 years of cftfrac.nc into long form -- measured at
  # 40+ GB resident on 2026-09-01, when a test fixture that forgot to inject
  # stand_frac reached this fallback and exhausted the machine.
  years <- sort(unique(unlist(purrr::map(cubes, \(x) unique(x$year)))))
  read_lpjml_hydrology("stand_frac", years = years, monthly = FALSE)
}

# Keep only the named CFT bands of a per-CFT input before it is summed to the
# cell. `bands = NULL` keeps every band, the whole-cell total.
#
# Selection is by `band_name` ("rainfed grassland"), never by band index: the
# index is a property of how a run was configured, so a positional filter would
# keep charging band 14 even in a run whose band 14 is a different crop. An
# input without `band_name` therefore cannot be filtered, and asking to filter
# one is an error rather than a silent whole-cell total.
.wb_filter_bands <- function(raw, bands) {
  if (is.null(raw) || is.null(bands)) {
    return(raw)
  }
  if (!rlang::has_name(raw, "band_name")) {
    cli::cli_abort(c(
      "Cannot select CFT bands from an input without {.field band_name}.",
      i = "{.arg bands} was {.val {bands}}.",
      i = "Read the input with {.fun read_lpjml_hydrology}, which names the \\
           bands from the file, or drop {.arg bands} to total every band."
    ))
  }
  bname <- raw[["band_name"]]
  avail <- unique(bname)
  missing <- setdiff(bands, avail)
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "CFT band{?s} {.val {missing}} {?is/are} not in this input.",
      i = "Available: {.val {sort(avail)}}."
    ))
  }
  keep <- which(bname %in% bands)
  tibble::new_tibble(
    lapply(as.list(raw), `[`, keep),
    nrow = length(keep)
  )
}

# Join one per-CFT band input summed to cell-year as `out_col`, or add an all-NA
# column when the input is absent.
# cft_nir stays opt-in: read_lpjml_hydrology("cft_nir") now resolves (its map
# entry was corrected in 2026-08, having named a file no run ever wrote), but
# the cube is ~3 GB and nothing consumes cft_nir_mm yet, so reading it by
# default would cost every caller for an unused column. cft_nir_mm is NA unless
# `data$cft_nir` is supplied as a cell-year (or per-band) `lon`,`lat`,`year`,
# `value` tibble.
.wb_join_cell_band <- function(wide, raw, out_col, stand_frac = NULL) {
  summed <- .wb_cell_consump(raw, out_col, stand_frac)
  if (is.null(summed)) {
    n <- nrow(wide)
    cols <- as.list(wide)
    cols[[out_col]] <- rep(NA_real_, n)
    tibble::new_tibble(cols, nrow = n)
  } else {
    .wbp_left_join_dt(wide, summed, c("lon", "lat", "year"))
  }
}

# Sum a per-CFT consumptive-water input over its crop bands to a cell-year
# total named `out_col`. Returns NULL when the input is absent.
# Sum a per-CFT cube to a whole-cell density.
#
# Every per-CFT cube is a density per square metre of ITS OWN STAND, so the
# bands must be weighted by their stand fractions before they are added. A
# bare sum() was used here until 2026-09-01 and overstated all three columns
# by 1 / (managed fraction of the cell): a median 2.7x, 235x at the 95th
# percentile and up to 1000x on cells with a sliver of cropland. In aggregate
# it put consumptive blue+green water at 7.1 TIMES whole-cell
# evapotranspiration, which is impossible; weighted it is 0.28x, which is
# what cropland's share of global ET looks like.
.wb_cell_consump <- function(raw, out_col, stand_frac) {
  if (is.null(raw)) {
    return(NULL)
  }
  w <- .wb_weight_by_stand(raw, out_col, stand_frac)
  if (nrow(w) == 0L) {
    out <- tibble::tibble(
      lon = w[["lon"]][0L],
      lat = w[["lat"]][0L],
      year = w[["year"]][0L]
    )
    out[[out_col]] <- numeric(0L)
    return(out)
  }
  dt <- data.table::setDT(list(
    lon = w[["lon"]],
    lat = w[["lat"]],
    year = w[["year"]],
    value = w[["weighted"]]
  ))
  agg <- dt[, list(value = sum(value)), by = c("lon", "lat", "year")]
  out <- tibble::tibble(
    lon = agg[["lon"]],
    lat = agg[["lat"]],
    year = agg[["year"]]
  )
  out[[out_col]] <- agg[["value"]]
  out
}

# Attach each band's stand fraction and form the area-weighted contribution.
#
# Refuses rather than falling back to an unweighted sum: the unweighted number
# is not a worse estimate of a cell total, it is a different quantity with the
# wrong units, and it looks entirely plausible in isolation.
.wb_weight_by_stand <- function(raw, out_col, stand_frac) {
  if (is.null(stand_frac)) {
    cli::cli_abort(c(
      "No stand fractions available to weight {.field {out_col}}.",
      x = "Per-CFT cubes are per-STAND densities; summing them unweighted",
      x = "overstates a cell by 1 / its managed fraction.",
      i = "Supply {.code data$stand_frac}, or a {.arg run_dir} holding",
      i = "{.file cftfrac.nc}."
    ))
  }
  key <- .wb_band_key(raw, stand_frac)
  .check_columns(
    stand_frac,
    c("lon", "lat", "year", key, "value"),
    "data$stand_frac"
  )
  jkeys <- c("lon", "lat", "year", key)
  sf_slim <- tibble::new_tibble(
    stats::setNames(
      list(
        stand_frac[["lon"]],
        stand_frac[["lat"]],
        stand_frac[["year"]],
        stand_frac[[key]],
        stand_frac[["value"]]
      ),
      c(jkeys, "stand_frac")
    ),
    nrow = nrow(stand_frac)
  )
  joined <- .wbp_left_join_dt(raw, sf_slim, jkeys)
  .wb_check_stand_supplied(joined, out_col)
  .wb_check_stand_match(joined, out_col, key)
  cols <- as.list(joined)
  cols[["weighted"]] <- cols[["value"]] *
    data.table::fcoalesce(as.double(cols[["stand_frac"]]), 0)
  tibble::new_tibble(cols, nrow = nrow(joined))
}

# Refuse a vacuous or completely unmatched stand_frac on a cube carrying
# positive water. When every stand fraction is zero, `.wb_check_stand_match()`
# sees no NA and stays silent while `build_water_balance()` closes the budget
# with `aet_blue_mm = 0` stamped `bg:cft_native` (whep#1034). Partial
# mismatches and individual zero-area stands still pass here.
.wb_check_stand_supplied <- function(joined, out_col) {
  val <- joined[["value"]]
  sf <- joined[["stand_frac"]]
  n <- length(val)
  if (n == 0L) {
    return(joined)
  }
  k <- min(n, 256L)
  vh <- val[seq_len(k)]
  sfh <- sf[seq_len(k)]
  if (any(!is.na(vh) & vh > 0 & !is.na(sfh) & sfh != 0)) {
    check_inputs_supplied(
      tibble::tibble(stand_frac = 1),
      c(stand_frac = "stand_frac"),
      details = c(
        i = paste0(
          "No positive ",
          out_col,
          " row matched a positive {.field stand_frac}, so stand-weighted ",
          "water would collapse to zero everywhere."
        ),
        i = "Check that {.code data$stand_frac} shares the {.field lon},
             {.field lat}, {.field year} and band vocabulary of the per-CFT
             cube."
      )
    )
    return(joined)
  }
  pos_idx <- which(val > 0)
  if (length(pos_idx) == 0L) {
    return(joined)
  }
  pos <- tibble::tibble(stand_frac = sf[pos_idx])
  check_inputs_supplied(
    pos,
    c(stand_frac = "stand_frac"),
    details = c(
      i = paste0(
        "No positive ",
        out_col,
        " row matched a positive {.field stand_frac}, so stand-weighted ",
        "water would collapse to zero everywhere."
      ),
      i = "Check that {.code data$stand_frac} shares the {.field lon},
           {.field lat}, {.field year} and band vocabulary of the per-CFT
           cube."
    )
  )
  joined
}

# An UNMATCHED band is an input defect, never a real zero, so say so before
# the coalesce hides it.
#
# `read_lpjml_hydrology("stand_frac")` filters nothing, so cftfrac.nc supplies
# all 32 bands for every cell-year including the zero-area ones: a band with no
# stand genuinely present joins, carrying value 0. A row that fails to join
# therefore means the two sides disagree about coverage -- a stand_frac table
# restricted to fewer years, or band names that differ by whitespace -- and
# zero-filling it deletes that band's water silently. It cannot be caught
# downstream either: the result is 0 rather than NA, so `.wb_has_cft_consump()`
# still reports the split as usable and publishes `aet_blue_mm = 0`, a fully
# rainfed world that looks entirely plausible. This warns rather than aborts
# because a caller may legitimately supply a narrower cube than its weights,
# but it names what failed so the zero is never silent.
.wb_check_stand_match <- function(joined, out_col, key) {
  bad_idx <- which(is.na(joined[["stand_frac"]]) & joined[["value"]] > 0)
  if (length(bad_idx) == 0L) {
    return(joined)
  }
  bands <- sort(unique(as.character(joined[[key]][bad_idx])))
  yrs <- sort(unique(joined[["year"]][bad_idx]))
  n_bad <- length(bad_idx)
  cli::cli_warn(c(
    "!" = "{cli::qty(n_bad)}{n_bad} {out_col} row{?s} carry water but match
           no stand fraction, so that water is dropped.",
    i = "Unmatched {cli::qty(length(bands))}band{?s}:
         {.val {utils::head(bands, 5)}}.",
    i = "In {cli::qty(length(yrs))}year{?s} {.val {utils::head(yrs, 5)}}.",
    i = "An unmatched band is an input mismatch, not a zero-area stand: a
         zero-area band still appears in {.file cftfrac.nc} with value 0."
  ))
  joined
}

# Which column identifies a band on both sides.
#
# `band_name` when both carry it, because a band index means whatever the run
# was configured to mean. Falling back to `band` is safe only because both
# cubes come from the SAME run, which is the one case where the index is
# stable; a cube carrying neither cannot be weighted at all.
.wb_band_key <- function(raw, stand_frac) {
  if (.wb_both_have(raw, stand_frac, "band_name")) {
    return("band_name")
  }
  if (.wb_both_have(raw, stand_frac, "band")) {
    return("band")
  }
  cli::cli_abort(c(
    "Cannot tell which band each row belongs to.",
    i = "Weighting needs {.field band_name} (preferred) or {.field band} on",
    i = "both the per-CFT cube and {.code data$stand_frac}."
  ))
}

.wb_both_have <- function(x, y, col) {
  rlang::has_name(x, col) && rlang::has_name(y, col)
}

# Coerce one flux input to annual cell-year totals named `name`. Monthly inputs
# (a `month` column present) are summed over the 12 months; already-annual
# inputs are passed through after renaming `value`.
#
# The lattice check guards the injected-input path: a flux read through
# read_lpjml_hydrology(monthly = FALSE) arrives already annual and was checked
# there, but `data$<name>` is whatever the caller passed, and a caller who
# hands over eleven months gets an eleven-month year with no NA in it and no
# identity to notice (whep#1073).
.wb_annual_flux <- function(raw, name, partial_year = "abort") {
  if (!rlang::has_name(raw, "month")) {
    out <- tibble::tibble(
      lon = raw[["lon"]],
      lat = raw[["lat"]],
      year = raw[["year"]]
    )
    out[[name]] <- raw[["value"]]
    return(out)
  }
  if (nrow(raw) == 0L) {
    raw <- .wb_resolve_partial_flux(raw, name, partial_year)
    out <- tibble::tibble(
      lon = raw[["lon"]][0L],
      lat = raw[["lat"]][0L],
      year = raw[["year"]][0L]
    )
    out[[name]] <- raw[["value"]][0L]
    return(out)
  }
  m <- raw[["month"]]
  m_int <- if (is.integer(m)) m else suppressWarnings(as.integer(m))
  valid_m <- !is.na(m) & !is.na(m_int) & m_int >= 1L & m_int <= 12L & m == m_int
  if (all(valid_m)) {
    bits <- .wbp_month_bits(m_int)
    dt <- data.table::setDT(list(
      lon = raw[["lon"]],
      lat = raw[["lat"]],
      year = raw[["year"]],
      value = raw[["value"]],
      month = bits
    ))
    agg <- dt[,
      list(value = sum(value), month = sum(month), layer = .N),
      by = c("lon", "lat", "year")
    ]
    if (all(agg[["layer"]] == 12L & agg[["month"]] == 4095L)) {
      out <- tibble::tibble(
        lon = agg[["lon"]],
        lat = agg[["lat"]],
        year = agg[["year"]]
      )
      out[[name]] <- agg[["value"]]
      return(out)
    }
  }
  raw <- .wb_resolve_partial_flux(raw, name, partial_year)
  if (nrow(raw) == 0L) {
    out <- tibble::tibble(
      lon = raw[["lon"]][0L],
      lat = raw[["lat"]][0L],
      year = raw[["year"]][0L]
    )
    out[[name]] <- raw[["value"]][0L]
    return(out)
  }
  dt <- data.table::setDT(list(
    lon = raw[["lon"]],
    lat = raw[["lat"]],
    year = raw[["year"]],
    value = raw[["value"]]
  ))
  agg <- dt[, list(value = sum(value)), by = c("lon", "lat", "year")]
  out <- tibble::tibble(
    lon = agg[["lon"]],
    lat = agg[["lat"]],
    year = agg[["year"]]
  )
  out[[name]] <- agg[["value"]]
  out
}

# Apply the `partial_year` policy to a monthly flux the caller injected, using
# the same three-way lever the reader carries. "drop" removes the incomplete
# cell-years and says so, rather than short-summing them.
.wb_resolve_partial_flux <- function(raw, name, partial_year) {
  expected <- list(month = 1:12)
  by_cols <- c("lon", "lat", "year")
  if (identical(partial_year, "drop")) {
    gaps <- key_lattice_gaps(raw, expected, .by = by_cols)
    return(dplyr::anti_join(raw, dplyr::distinct(gaps[by_cols]), by = by_cols))
  }
  check_keys_complete(
    raw,
    expected,
    .by = by_cols,
    action = partial_year,
    details = c(
      i = "The injected {.field {name}} flux is summed to a cell-year total,
           so a cell-year short of a month returns a short annual flux and the
           water budget closes over it regardless.",
      i = "Supply twelve months per cell-year, or set
           {.code method = list(partial_year = \"drop\")}."
    )
  )
}

# Annual whole-profile soil-water change (mm): for each cell-year, the
# December-minus-prior-December change in column storage, falling back to
# December minus January in the first available year. Column storage sums all
# soil layers as fractional saturation times layer thickness times a porosity
# (water-holding) factor; thickness alone would imply porosity = 1.
#
# The expected lattice here is months 1 AND 12, not all twelve, because that is
# exactly what the code below reads: .wb_swc_column_state() takes min(month)
# and max(month) as the January and December states, so an absent December
# does not fail, it silently becomes November -- a whole month of storage
# change attributed to the wrong boundary, with no NA and no row lost
# (whep#1073). Months 2-11 are genuinely immaterial to this term and are not
# required, so a caller who legitimately supplies only the two boundary months
# is not refused.
.wb_swc_change <- function(swc, partial_year = "abort") {
  swc <- .wb_check_swc_boundary(swc, partial_year)
  m <- swc[["month"]]
  bounds_complete <- !identical(partial_year, "warn") &&
    nrow(swc) > 0L &&
    !anyNA(m) &&
    min(m) >= 1L &&
    max(m) <= 12L
  if (bounds_complete) {
    b_idx <- which(m == 1L | m == 12L)
    swc_in <- tibble::new_tibble(
      lapply(as.list(swc), `[`, b_idx),
      nrow = length(b_idx)
    )
    state <- .wb_swc_column_state(swc_in, bounds_complete = TRUE)
  } else {
    state <- .wb_swc_column_state(swc, bounds_complete = FALSE)
  }
  n <- nrow(state)
  if (n == 0L) {
    return(tibble::tibble(
      lon = state[["lon"]][0L],
      lat = state[["lat"]][0L],
      year = state[["year"]][0L],
      soil_water_change_mm = numeric(0L)
    ))
  }
  ord_y <- order(state[["year"]])
  lon_s <- state[["lon"]][ord_y]
  lat_s <- state[["lat"]][ord_y]
  yr_s <- state[["year"]][ord_y]
  jan_s <- state[["storage_jan_mm"]][ord_y]
  dec_s <- state[["storage_dec_mm"]][ord_y]
  if (n == 1L) {
    lag_dec <- NA_real_
  } else {
    g_ord <- order(lon_s, lat_s, method = "radix")
    glon <- lon_s[g_ord]
    glat <- lat_s[g_ord]
    gyr <- yr_s[g_ord]
    gdec <- dec_s[g_ord]
    same_lon <- (!is.na(glon[-1L]) &
      !is.na(glon[-n]) &
      glon[-1L] == glon[-n]) |
      (is.na(glon[-1L]) & is.na(glon[-n]))
    same_lat <- (!is.na(glat[-1L]) &
      !is.na(glat[-n]) &
      glat[-1L] == glat[-n]) |
      (is.na(glat[-1L]) & is.na(glat[-n]))
    same_yr <- !is.na(gyr[-1L]) & !is.na(gyr[-n]) & (gyr[-1L] == gyr[-n] + 1L)
    same <- c(FALSE, same_lon & same_lat & same_yr)
    lag_g <- c(NA_real_, gdec[-n])
    lag_g[!same] <- NA_real_
    lag_dec <- numeric(n)
    lag_dec[g_ord] <- lag_g
  }
  prev_dec <- data.table::fcoalesce(lag_dec, jan_s)
  tibble::tibble(
    lon = lon_s,
    lat = lat_s,
    year = yr_s,
    soil_water_change_mm = dec_s - prev_dec
  )
}

# Refuse (or, on "drop", remove) a cell-year-layer whose January or December
# soil-water state never arrived.
.wb_check_swc_boundary <- function(swc, partial_year) {
  if (nrow(swc) == 0L) {
    return(swc)
  }
  expected <- list(month = c(1L, 12L))
  by_cols <- c("lon", "lat", "year", "layer")
  m <- swc[["month"]]
  b_idx <- which(!is.na(m) & (m == 1L | m == 12L))
  n_b_rows <- length(b_idx)
  n_all_rows <- nrow(swc)
  if (n_b_rows > 0L) {
    b_m <- m[b_idx]
    b_dt <- data.table::setDT(list(
      lon = swc[["lon"]][b_idx],
      lat = swc[["lat"]][b_idx],
      year = swc[["year"]][b_idx],
      layer = swc[["layer"]][b_idx],
      month = data.table::fifelse(b_m == 1L, 1L, 2L)
    ))
    chk <- b_dt[,
      list(month = sum(month), value = .N),
      by = c("lon", "lat", "year", "layer")
    ]
    n_b_grp <- nrow(chk)
    all_pair <- all(chk[["value"]] == 2L & chk[["month"]] == 3L)
    if (all_pair) {
      if (n_b_rows == n_all_rows) {
        return(swc)
      }
      all_dt <- data.table::setDT(list(
        lon = swc[["lon"]],
        lat = swc[["lat"]],
        year = swc[["year"]],
        layer = swc[["layer"]]
      ))
      n_all_grp <- data.table::uniqueN(all_dt)
      if (n_b_grp == n_all_grp) {
        return(swc)
      }
    }
  }
  boundary <- tibble::new_tibble(
    lapply(as.list(swc), `[`, b_idx),
    nrow = n_b_rows
  )
  dropped_group <- n_b_rows < n_all_rows &&
    .lattice_n_distinct(boundary, by_cols) < .lattice_n_distinct(swc, by_cols)
  target <- if (dropped_group) swc else boundary
  if (identical(partial_year, "drop")) {
    gaps <- key_lattice_gaps(target, expected, .by = by_cols)
    cell_yr <- c("lon", "lat", "year")
    return(dplyr::anti_join(swc, dplyr::distinct(gaps[cell_yr]), by = cell_yr))
  }
  check_keys_complete(
    target,
    expected,
    .by = by_cols,
    action = partial_year,
    details = c(
      i = "{.fun .wb_swc_column_state} reads the January and December column
           states as {.code min(month)} and {.code max(month)}, so an absent
           December becomes November without any value going missing.",
      i = "Set {.code method = list(partial_year = \"drop\")} to exclude the
           affected cell-years instead."
    )
  )
  swc
}

# Per cell-year December and January column-storage states (mm), summing all
# layers as saturation * thickness * porosity. Layer thicknesses are the
# differences of the LPJmL layer-depth boundaries (mm).
.wb_swc_column_state <- function(swc, bounds_complete = FALSE) {
  if (nrow(swc) == 0L) {
    return(tibble::tibble(
      lon = swc[["lon"]][0L],
      lat = swc[["lat"]][0L],
      year = swc[["year"]][0L],
      storage_jan_mm = numeric(0L),
      storage_dec_mm = numeric(0L)
    ))
  }
  thickness <- .wb_layer_thickness_mm(swc)
  porosity <- .wb_soil_porosity_factor()
  m <- swc[["month"]]
  depth <- swc[["value"]] * thickness[as.integer(swc[["layer"]])] * porosity
  if (isTRUE(bounds_complete)) {
    is_jan <- m == 1L
    dt_b <- data.table::setDT(list(
      lon = swc[["lon"]],
      lat = swc[["lat"]],
      year = swc[["year"]],
      value = data.table::fifelse(is_jan, depth, 0),
      month = data.table::fifelse(is_jan, 0, depth)
    ))
    agg <- dt_b[,
      list(storage_jan_mm = sum(value), storage_dec_mm = sum(month)),
      by = c("lon", "lat", "year")
    ]
    return(tibble::tibble(
      lon = agg[["lon"]],
      lat = agg[["lat"]],
      year = agg[["year"]],
      storage_jan_mm = agg[["storage_jan_mm"]],
      storage_dec_mm = agg[["storage_dec_mm"]]
    ))
  }
  dt <- data.table::setDT(list(
    lon = swc[["lon"]],
    lat = swc[["lat"]],
    year = swc[["year"]],
    month = m
  ))
  mm <- dt[,
    list(min_m = min(month), max_m = max(month)),
    by = c("lon", "lat", "year")
  ]
  mm_keys <- data.table::setDT(list(
    lon = mm[["lon"]],
    lat = mm[["lat"]],
    year = mm[["year"]]
  ))
  idx <- mm_keys[dt, on = c("lon", "lat", "year"), which = TRUE]
  is_min <- m == mm[["min_m"]][idx]
  is_max <- m == mm[["max_m"]][idx]
  keep <- which(is_min | is_max)
  dt_b <- data.table::setDT(list(
    lon = swc[["lon"]][keep],
    lat = swc[["lat"]][keep],
    year = swc[["year"]][keep],
    value = data.table::fifelse(is_min[keep], depth[keep], 0),
    month = data.table::fifelse(is_max[keep], depth[keep], 0)
  ))
  agg <- dt_b[,
    list(storage_jan_mm = sum(value), storage_dec_mm = sum(month)),
    by = c("lon", "lat", "year")
  ]
  tibble::tibble(
    lon = agg[["lon"]],
    lat = agg[["lat"]],
    year = agg[["year"]],
    storage_jan_mm = agg[["storage_jan_mm"]],
    storage_dec_mm = agg[["storage_dec_mm"]]
  )
}

# LPJmL soil-layer thicknesses (mm) from the cumulative layer-depth boundaries
# 200/500/1000/2000/3000/13000 mm: 200, 300, 500, 1000, 1000, 10000.
.wb_layer_thickness_mm <- function(swc) {
  boundaries <- c(200, 500, 1000, 2000, 3000, 13000)
  lay <- swc[["layer"]]
  if (!is.numeric(lay)) {
    cli::cli_abort(
      "{.field swc$layer} must contain finite integer layer indices in
       1..{length(boundaries)}.",
      class = "whep_wb_invalid_layer"
    )
  }
  if (length(lay) == 0L) {
    return(numeric(0L))
  }
  bad <- !is.finite(lay) |
    lay < 1 |
    lay > length(boundaries) |
    lay != trunc(lay)
  if (any(bad)) {
    cli::cli_abort(
      c(
        "{.field swc$layer} must contain finite integer layer indices in
         1..{length(boundaries)}.",
        i = "LPJmL defines {length(boundaries)} soil layers with cumulative
             depths {boundaries} mm."
      ),
      class = "whep_wb_invalid_layer"
    )
  }
  n_layer <- as.integer(max(lay))
  diff(c(0, boundaries))[seq_len(n_layer)]
}

# Representative soil water-holding (porosity) factor converting fractional
# saturation to a water depth. 0.4 matches LPJmL swc_vol-derived layer depths
# for this run (topsoil 0.48 saturation * 200 mm * 0.4 ~ 38 mm vs ~36 mm from
# mswc_vol.nc); using thickness alone would imply porosity = 1.
.wb_soil_porosity_factor <- function() {
  0.4
}

# Combine components into the closing terms: AET sums transp, evap and interc;
# water input sums prec and irrig (also exposed as prec_mm and irrig_mm);
# runoff by method (.wb_runoff_mm()); drainage by method; pet placeholder (no
# LPJmL PET). The 4-term identity is water input equals aet plus runoff plus
# drainage plus soil-water change, and the additive identity
# water_input == prec + irrig holds.
.wb_compute_terms <- function(wide, method) {
  n <- nrow(wide)
  cols <- as.list(wide)
  aet <- cols[["transp"]] + cols[["evap"]] + cols[["interc"]]
  prec <- cols[["prec"]]
  irrig <- cols[["irrig"]]
  w_in <- prec + irrig
  runoff <- .wb_runoff_mm(wide, method)
  drainage <- if (method$drainage == "residual") {
    w_in - aet - runoff - cols[["soil_water_change_mm"]]
  } else {
    cols[["seepage"]]
  }
  cols[["aet_mm"]] <- aet
  cols[["prec_mm"]] <- prec
  cols[["irrig_mm"]] <- irrig
  cols[["water_input_mm"]] <- w_in
  cols[["runoff_mm"]] <- runoff
  cols[["pet_mm"]] <- rep(NA_real_, n)
  cols[["drainage_mm"]] <- drainage
  whep_carry_access(tibble::new_tibble(cols, nrow = n), wide)
}

# The runoff that does not pass through the seepage (whep#1530). LPJmL's total
# runoff already holds the seepage's groundwater outflow, so it is either
# netted of the seepage or rebuilt from the surface and lateral outputs, which
# never held it. Never the bare total: with drainage_mm = seepage beside it,
# that counts the seepage twice.
.wb_runoff_mm <- function(wide, method) {
  switch(
    method$runoff,
    total_minus_seepage = wide$runoff - wide$seepage,
    surface_lateral = wide$runoff_surf + wide$runoff_lat
  )
}

# Split AET into blue (irrigation-sourced) and green (rain-sourced) parts and
# record the realized method in `.bg_method`. cft_native uses the per-crop
# consumptive-water split when supplied; with no per-CFT data it warns and
# falls back to the irrigation share (recorded as bg:irrig_share_fallback, not a
# silent degrade). irrig_share always uses the irrigation share of water input.
.wb_blue_green <- function(terms, method) {
  use_cft <- method$blue_green == "cft_native" &&
    .wb_has_cft_consump(terms)
  if (method$blue_green == "cft_native" && !use_cft) {
    cli::cli_warn(c(
      "{.code blue_green = \"cft_native\"} requires per-CFT consumptive water.",
      i = "Supply {.code data$cft_consump_water_b} and
           {.code data$cft_consump_water_g}; falling back to the irrigation
           share for the blue/green split."
    ))
  }
  if (use_cft) {
    .wb_blue_green_cft(terms)
  } else {
    .wb_blue_green_irrig_share(terms, method)
  }
}

# TRUE when both per-CFT consumptive-water columns are present and non-missing
# for every row (so the cft_native split can be computed).
.wb_has_cft_consump <- function(terms) {
  rlang::has_name(terms, "consump_blue_mm") &&
    rlang::has_name(terms, "consump_green_mm") &&
    !anyNA(terms$consump_blue_mm) &&
    !anyNA(terms$consump_green_mm)
}

# Blue/green split from the per-CFT consumptive-water totals: the blue share is
# blue / (blue + green), applied to total AET. The share uses the ALL-band
# totals, because aet_mm is the whole cell's and a `bands`-restricted share
# would make the cell's blue AET depend on which crop was requested (#916).
# The band-restricted native consumptive-water mm are exposed directly as
# blue_consump_mm and green_consump_mm.
.wb_blue_green_cft <- function(terms) {
  n <- nrow(terms)
  cols <- as.list(terms)
  cb_all <- cols[["consump_blue_all_mm"]]
  cg_all <- cols[["consump_green_all_mm"]]
  total <- cb_all + cg_all
  blue_share <- data.table::fifelse(total > 0, cb_all / total, 0)
  aet <- cols[["aet_mm"]]
  cols[["aet_blue_mm"]] <- aet * blue_share
  cols[["aet_green_mm"]] <- aet * (1 - blue_share)
  cols[["blue_consump_mm"]] <- cols[["consump_blue_mm"]]
  cols[["green_consump_mm"]] <- cols[["consump_green_mm"]]
  cols[[".bg_method"]] <- rep("cft_native", n)
  whep_carry_access(tibble::new_tibble(cols, nrow = n), terms)
}

# Blue/green split from the irrigation share of water input. Labelled
# irrig_share when requested, or irrig_share_fallback when cft_native degraded.
# Without per-CFT consumptive water, blue_consump_mm and green_consump_mm fall
# back to the blue and green AET (the best available consumptive proxy).
.wb_blue_green_irrig_share <- function(terms, method) {
  n <- nrow(terms)
  cols <- as.list(terms)
  w_in <- cols[["water_input_mm"]]
  blue_share <- data.table::fifelse(w_in > 0, cols[["irrig"]] / w_in, 0)
  bg_method <- if (method$blue_green == "cft_native") {
    "irrig_share_fallback"
  } else {
    "irrig_share"
  }
  aet <- cols[["aet_mm"]]
  aet_blue <- aet * blue_share
  aet_green <- aet * (1 - blue_share)
  cols[["aet_blue_mm"]] <- aet_blue
  cols[["aet_green_mm"]] <- aet_green
  cols[["blue_consump_mm"]] <- aet_blue
  cols[["green_consump_mm"]] <- aet_green
  cols[[".bg_method"]] <- rep(bg_method, n)
  whep_carry_access(tibble::new_tibble(cols, nrow = n), terms)
}

# Attach polity key, polity_frac and cell_area_ha from the cell-polity crosswalk.
.wb_attach_polity <- function(terms, data) {
  crosswalk <- data$cell_polity
  if (is.null(crosswalk)) {
    cli::cli_abort(c(
      "No {.field cell_polity} crosswalk supplied.",
      i = "Pass {.code data$cell_polity} with {.field lon}, {.field lat},
           {.field polity_code}, {.field polity_frac}, {.field cell_area_ha}."
    ))
  }
  crosswalk <- .wb_normalize_cell_polity(
    crosswalk,
    c("polity_frac", "cell_area_ha")
  )
  .wb_warn_uncovered_cells(terms, crosswalk)
  .wbp_inner_join_dt(terms, crosswalk, c("lon", "lat")) |>
    .wb_drop_unsimulated() |>
    whep_carry_access(terms, crosswalk)
}

.wb_normalize_cell_polity <- function(cell_polity, extra_cols = character()) {
  if (is.null(cell_polity)) {
    return(.wb_require_input(
      cell_polity,
      "cell_polity",
      c("polity_code", extra_cols)
    ))
  }
  has_legacy <- rlang::has_name(cell_polity, "area_code")
  if (
    !has_legacy &&
      !rlang::has_name(cell_polity, "polity_code") &&
      .has_populated_polity_key(cell_polity, "reporting_polity_code")
  ) {
    cell_polity <- .ensure_polity_key(cell_polity, year_col = NULL)
  }
  geo_key <- if (has_legacy) "area_code" else "polity_code"
  .wb_require_input(cell_polity, "cell_polity", c(geo_key, extra_cols))
}

# Warn when simulated cells have no polity in the crosswalk (they are dropped by
# the join, so their water would silently vanish from the polity totals). Keyed
# on the water terms carrying a real (finite) drainage value.
.wb_warn_uncovered_cells <- function(terms, crosswalk) {
  fin <- which(is.finite(terms[["drainage_mm"]]))
  if (length(fin) == 0L) {
    return(invisible(NULL))
  }
  sim_dt <- unique(data.table::setDT(list(
    lon = as.double(terms[["lon"]][fin]),
    lat = as.double(terms[["lat"]][fin])
  )))
  if (nrow(crosswalk) == 0L) {
    n_miss <- nrow(sim_dt)
  } else {
    cw_dt <- data.table::setDT(list(
      lon = as.double(crosswalk[["lon"]]),
      lat = as.double(crosswalk[["lat"]])
    ))
    hit <- cw_dt[sim_dt, on = c("lon", "lat"), mult = "first", which = TRUE]
    n_miss <- sum(is.na(hit))
  }
  if (n_miss > 0L) {
    cli::cli_warn(c(
      "!" = "{n_miss} simulated cell{?s} ha{?s/ve} no polity in the
        cell_polity crosswalk and are dropped from the polity aggregation.",
      i = "Extend the crosswalk to cover the simulated grid to retain them."
    ))
  }
}

# Drop cell-polity rows that carry a polity label but no model data: crosswalk
# cells outside the simulated (LPJmL) grid join in with non-finite drainage, and
# passing that NaN downstream silently poisons leaching (see #381). Warn and
# drop rather than propagate the NaN or silently discard it.
.wb_drop_unsimulated <- function(joined) {
  fin <- is.finite(joined[["drainage_mm"]])
  if (all(fin)) {
    return(joined)
  }
  bad <- which(!fin)
  cells <- unique(data.table::setDT(list(
    lon = joined[["lon"]][bad],
    lat = joined[["lat"]][bad]
  )))
  cli::cli_warn(c(
    "!" = "Dropped {length(bad)} cell-polity row{?s}
      ({nrow(cells)} cell{?s}) with a polity label but no LPJmL model data
      (crosswalk cells outside the simulated grid).",
    i = "Restrict {.code data$cell_polity} to the simulated grid to avoid
      the non-finite drainage they would otherwise inject."
  ))
  keep <- which(fin)
  whep_carry_access(
    tibble::new_tibble(
      lapply(as.list(joined), `[`, keep),
      nrow = length(keep)
    ),
    joined
  )
}

# Stamp method_water (including the realized blue_green method), select the grid
# schema, and aggregate to polity if asked.
.wb_finalise <- function(terms, method, resolution) {
  n <- nrow(terms)
  bg_first <- if (n > 0L) terms[[".bg_method"]][[1L]] else NA_character_
  mw_label <- .wb_method_label(method, bg_first)
  cols <- as.list(terms)
  keep_cols <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "water_input_mm",
    "prec_mm",
    "irrig_mm",
    "pet_mm",
    "aet_mm",
    "aet_blue_mm",
    "aet_green_mm",
    "blue_consump_mm",
    "green_consump_mm",
    "cft_nir_mm",
    "drainage_mm",
    "runoff_mm",
    "soil_water_change_mm",
    "method_water",
    "polity_frac",
    "cell_area_ha"
  )
  cols[["method_water"]] <- rep(mw_label, n)
  grid <- whep_carry_access(
    tibble::new_tibble(cols[keep_cols], nrow = n),
    terms
  )
  if (resolution == "grid") {
    .wb_drop_polity_cols(grid)
  } else {
    .wb_aggregate_polity(grid)
  }
}

# Drop the aggregation-only helper columns from the grid output.
.wb_drop_polity_cols <- function(grid) {
  keep <- setdiff(names(grid), c("polity_frac", "cell_area_ha"))
  whep_carry_access(
    tibble::new_tibble(as.list(grid)[keep], nrow = nrow(grid)),
    grid
  )
}

# Aggregate the grid to (year, polity_code): depth columns area-weighted mean,
# weighting by the cell's polity-allocated land area (polity_frac*cell_area_ha).
.wb_aggregate_polity <- function(grid) {
  depth_cols <- c(
    "water_input_mm",
    "prec_mm",
    "irrig_mm",
    "pet_mm",
    "aet_mm",
    "aet_blue_mm",
    "aet_green_mm",
    "blue_consump_mm",
    "green_consump_mm",
    "cft_nir_mm",
    "drainage_mm",
    "runoff_mm",
    "soil_water_change_mm"
  )
  n <- nrow(grid)
  if (n == 0L) {
    out <- list(
      year = grid[["year"]][0L],
      polity_code = grid[["polity_code"]][0L]
    )
    for (col in depth_cols) {
      out[[col]] <- numeric(0L)
    }
    out[["method_water"]] <- character(0L)
    return(whep_carry_access(tibble::new_tibble(out, nrow = 0L), grid))
  }

  pf <- grid[["polity_frac"]]
  ca <- grid[["cell_area_ha"]]
  weight <- pf * ca
  keep <- is.finite(pf) &
    pf > 0 &
    is.finite(ca) &
    ca > 0 &
    is.finite(weight) &
    weight > 0
  keep_idx <- which(keep)
  w_all <- numeric(n)
  w_all[keep_idx] <- weight[keep_idx]

  dt_list <- list(
    year = grid[["year"]],
    polity_code = grid[["polity_code"]],
    .wbp_w_all = w_all
  )
  sum_cols <- ".wbp_w_all"
  col_mode <- stats::setNames(character(length(depth_cols)), depth_cols)
  for (col in depth_cols) {
    v <- grid[[col]]
    v_keep <- v[keep_idx]
    na_keep <- is.na(v_keep)
    if (length(keep_idx) == 0L || all(na_keep)) {
      col_mode[[col]] <- "all_na"
    } else if (!any(na_keep)) {
      col_mode[[col]] <- "shared"
      num <- numeric(n)
      num[keep_idx] <- v_keep * weight[keep_idx]
      num_nm <- paste0(".wbp_n_", col)
      dt_list[[num_nm]] <- num
      sum_cols <- c(sum_cols, num_nm)
    } else {
      col_mode[[col]] <- "partial"
      ok_idx <- keep_idx[!na_keep]
      num <- numeric(n)
      num[ok_idx] <- v[ok_idx] * weight[ok_idx]
      den <- numeric(n)
      den[ok_idx] <- weight[ok_idx]
      num_nm <- paste0(".wbp_n_", col)
      den_nm <- paste0(".wbp_d_", col)
      dt_list[[num_nm]] <- num
      dt_list[[den_nm]] <- den
      sum_cols <- c(sum_cols, num_nm, den_nm)
    }
  }

  dt <- data.table::setDT(dt_list)
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = sum_cols
  ]
  n_grp <- nrow(agg)
  w_all_sum <- agg[[".wbp_w_all"]]

  out <- list(
    year = agg[["year"]],
    polity_code = agg[["polity_code"]]
  )
  for (col in depth_cols) {
    mode <- col_mode[[col]]
    if (mode == "all_na") {
      out[[col]] <- rep(NA_real_, n_grp)
    } else {
      num_sum <- agg[[paste0(".wbp_n_", col)]]
      den_sum <- if (mode == "shared") {
        w_all_sum
      } else {
        agg[[paste0(".wbp_d_", col)]]
      }
      res <- num_sum / den_sum
      res[den_sum == 0] <- NA_real_
      out[[col]] <- res
    }
  }

  mw <- grid[["method_water"]]
  u_mw <- unique(mw)
  if (length(u_mw) == 1L) {
    out[["method_water"]] <- rep(u_mw, n_grp)
  } else {
    key_dt <- data.table::setDT(list(
      year = grid[["year"]],
      polity_code = grid[["polity_code"]]
    ))
    out[["method_water"]] <- mw[!duplicated(key_dt)]
  }
  whep_carry_access(tibble::new_tibble(out, nrow = n_grp), grid)
}

# Area-weighted mean that returns NA (never NaN) when no valid positive-weight
# entry remains, so an all-NA column (e.g. the pet_mm placeholder) or an
# all-zero-area polity aggregates to NA, not NaN. Invalid weights (e.g. a
# border cell with NA cell_area_ha) are dropped rather than poisoning the whole
# polity total; weighted.mean's na.rm filters only on col, never on weight.
.wb_weighted_mean <- function(col, weight) {
  keep <- is.finite(weight) & weight > 0
  col <- col[keep]
  weight <- weight[keep]
  if (length(col) == 0L || all(is.na(col))) {
    return(NA_real_)
  }
  stats::weighted.mean(col, weight, na.rm = TRUE)
}

# "aet:<aet>|drain:<drainage>|runoff:<runoff>|bg:<blue_green>" provenance label
# for the method_water column. `bg_realized` is the blue_green method actually
# used (cft_native, irrig_share, or irrig_share_fallback when cft_native
# degraded).
#
# partial_year appends "|partial:<choice>" ONLY when it is not the default.
# Unlike the other members it is a refusal policy rather than an estimation
# method: on "abort" and "warn" the numbers are byte-identical, so stamping the
# default would change a published provenance string for every caller and say
# nothing. On "drop" it is the one thing a reader cannot recover from the
# output -- a dropped cell-year and a cell-year the run never had look
# identical -- so that choice is recorded.
.wb_method_label <- function(method, bg_realized) {
  partial <- if (identical(method$partial_year, "abort")) {
    ""
  } else {
    paste0("|partial:", method$partial_year)
  }
  paste0(
    "aet:",
    method$aet,
    "|drain:",
    method$drainage,
    "|runoff:",
    method$runoff,
    "|bg:",
    bg_realized,
    partial
  )
}

# Example path: take the grid fixture, re-derive drainage when the residual
# method is chosen (keeping the 4-term budget closed exactly), re-stamp
# method_water, then aggregate to polity if requested. The fixture carries the
# cft_native blue/green split, so the realized bg method is cft_native.
.wb_example <- function(method, resolution, polity_validity = "keep") {
  grid <- .example_water_balance()
  if (method$drainage == "residual") {
    grid <- dplyr::mutate(
      grid,
      drainage_mm = water_input_mm -
        aet_mm -
        runoff_mm -
        soil_water_change_mm
    )
  }
  grid <- dplyr::mutate(
    grid,
    method_water = .wb_method_label(method, "cft_native")
  )
  out <- if (resolution == "grid") {
    .wb_drop_polity_cols(grid)
  } else {
    entered <- .nb_enter_polity(grid)
    .wb_aggregate_polity(entered$data) |>
      .nb_exit_polity(entered)
  }
  .resolve_polity_validity(out, polity_validity)
}

# Topsoil soil-water saturation per cell-month, from data$swc, the pinned
# artifact or the reader. `years` is forwarded so the reader slices the
# soil-water cube to the requested years instead of materialising the full
# multi-decade 4-D array. The pinned artifact already holds the topsoil layer
# only, so the layer filter below is a no-op on that path.
.wb_swc_topsoil <- function(data, run_dir, years, pin = NULL) {
  swc <- data$swc %||%
    .socd_pin_var(pin, "swc_topsoil") %||%
    read_lpjml_hydrology(
      "swc",
      run_dir = run_dir,
      years = years,
      monthly = TRUE
    )
  swc <- .filter_years_if_present(tibble::as_tibble(swc), years)
  if (nrow(swc) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        lon = swc[["lon"]][0L],
        lat = swc[["lat"]][0L],
        year = swc[["year"]][0L],
        month = swc[["month"]][0L],
        swc_topsoil = swc[["value"]][0L]
      ),
      swc,
      pin
    ))
  }
  if (rlang::has_name(swc, "layer")) {
    lay <- swc[["layer"]]
    fin <- is.finite(lay)
    idx <- if (any(fin)) which(fin & lay == min(lay[fin])) else integer(0L)
    return(whep_carry_access(
      tibble::new_tibble(
        list(
          lon = swc[["lon"]][idx],
          lat = swc[["lat"]][idx],
          year = swc[["year"]][idx],
          month = swc[["month"]][idx],
          swc_topsoil = swc[["value"]][idx]
        ),
        nrow = length(idx)
      ),
      swc,
      pin
    ))
  }
  whep_carry_access(
    tibble::new_tibble(
      list(
        lon = swc[["lon"]],
        lat = swc[["lat"]],
        year = swc[["year"]],
        month = swc[["month"]],
        swc_topsoil = swc[["value"]]
      ),
      nrow = nrow(swc)
    ),
    swc,
    pin
  )
}

# Abort if a required driver input is missing; otherwise check its columns.
.wb_require_input <- function(input, name, cols) {
  if (is.null(input)) {
    cli::cli_abort(c(
      "No {.field {name}} input supplied.",
      i = "Pass {.code data${name}} (see Details for its source TODO)."
    ))
  }
  .check_columns(input, c("lon", "lat", cols), name)
  tibble::as_tibble(input)
}

# Build the monthly climate part of the SOC drivers: CRU air temperature, the
# monthly water surplus water_minus_pet_mm = (LPJmL prec + irrig) - CRU
# pet[mm/day] * days_in_month, and the per-model driver columns the SOC
# decomposition modifiers consume: precip_mm and pet_mm (monthly, for Century)
# and water_balance_mm (the annual sum of water_minus_pet_mm, for AMG). Each
# source falls back to its reader when not injected.
.socd_monthly_climate <- function(
  data,
  run_dir,
  years,
  pin = NULL,
  partial_year = "abort"
) {
  sources <- .socd_monthly_sources(data, run_dir, years, pin)
  .socd_monthly_from_sources(sources, pin, partial_year)
}

.socd_monthly_from_sources <- function(
  sources,
  pin = NULL,
  partial_year = "abort"
) {
  groups <- purrr::map(sources, \(x) .wbp_split_year_idx(x[["year"]]))
  shared <- Reduce(intersect, purrr::map(groups, names))
  if (length(shared) == 0L) {
    yr_is_dbl <- any(vapply(
      sources,
      \(s) is.double(s[["year"]]),
      logical(1L)
    ))
    empty <- tibble::tibble(
      lon = sources$temp[["lon"]][0L],
      lat = sources$temp[["lat"]][0L],
      year = if (yr_is_dbl) numeric(0L) else integer(0L),
      month = sources$temp[["month"]][0L],
      temp_c = numeric(0L),
      precip_mm = numeric(0L),
      pet_mm = numeric(0L),
      water_minus_pet_mm = numeric(0L),
      water_balance_mm = numeric(0L),
      method_water_input = character(0L)
    )
    return(whep_carry_access(empty, sources, pin))
  }
  sf_list <- purrr::map(shared, \(year) {
    .socd_cell_shortfall(sources, groups, year)
  })
  sf_dt <- data.table::rbindlist(sf_list)
  .socd_report_cell_loss(
    tibble::new_tibble(as.list(sf_dt), nrow = nrow(sf_dt))
  )
  yr_is_dbl <- any(vapply(
    sources,
    \(s) is.double(s[["year"]]),
    logical(1L)
  ))
  parts <- purrr::map(
    shared,
    \(year) {
      .socd_monthly_year(sources, groups, year, partial_year, yr_is_dbl)
    }
  )
  if (length(parts) == 1L) {
    return(whep_carry_access(parts[[1L]], sources, pin))
  }
  bound <- data.table::rbindlist(parts)
  whep_carry_access(
    tibble::new_tibble(as.list(bound), nrow = nrow(bound)),
    sources,
    pin
  )
}

# Exact 0.5-degree cell index in 1..259200, or NULL if any coordinate lies off
# the standard (-179.75..179.75, -89.75..89.75) half-degree lattice.
.wbp_halfdeg_cell_id <- function(lon, lat) {
  n <- length(lon)
  if (n == 0L) {
    return(integer(0L))
  }
  if (!is.numeric(lon) || !is.numeric(lat)) {
    return(NULL)
  }
  lon2 <- lon * 2 + 359.5
  lat2 <- lat * 2 + 179.5
  li <- suppressWarnings(as.integer(lon2))
  lj <- suppressWarnings(as.integer(lat2))
  if (anyNA(li) || anyNA(lj)) {
    return(NULL)
  }
  if (min(li) < 0L || max(li) > 719L || min(lj) < 0L || max(lj) > 359L) {
    return(NULL)
  }
  if (any(li != lon2) || any(lj != lat2)) {
    return(NULL)
  }
  lj * 720L + li + 1L
}

# Validate whole-number finite year/month vectors for the dense grid fast path.
.socd_fast_int_vec <- function(x, min_val = NULL, max_val = NULL) {
  if (!is.numeric(x) || length(x) == 0L) {
    return(NULL)
  }
  if (is.integer(x)) {
    if (anyNA(x)) {
      return(NULL)
    }
    out <- x
  } else {
    if (any(!is.finite(x)) || any(x != trunc(x))) {
      return(NULL)
    }
    if (any(abs(x) > .Machine$integer.max)) {
      return(NULL)
    }
    out <- as.integer(x)
  }
  if (!is.null(min_val) && any(out < min_val)) {
    return(NULL)
  }
  if (!is.null(max_val) && any(out > max_val)) {
    return(NULL)
  }
  out
}

# Index one monthly source (`temp` or `pet`) onto compact dense slots
# `(mo - 1L) * n_cy + (yi - 1L) * n_act + act`. Returns a list with the dense
# row-index lookup (`seen`), filtered source indices (`in_idx`), and per-year
# cell presence (`has_cy`), or NULL if duplicate keys or unordered months occur.
.socd_fast_index_cru <- function(
  cid,
  yr,
  mo,
  act_map,
  y_min,
  y_max,
  y_lut,
  n_act,
  n_cy,
  n_slots,
  contig_yrs = FALSE,
  check_mo_order = FALSE
) {
  act <- act_map[cid]
  all_in_yr <- min(yr) >= y_min && max(yr) <= y_max
  if (all_in_yr && contig_yrs) {
    in_idx <- which(act > 0L)
    if (length(in_idx) == 0L) {
      return(NULL)
    }
    yi <- yr[in_idx] - y_min + 1L
  } else {
    in_idx <- if (all_in_yr) {
      which(act > 0L)
    } else {
      which(act > 0L & yr >= y_min & yr <= y_max)
    }
    if (length(in_idx) == 0L) {
      return(NULL)
    }
    yi <- y_lut[yr[in_idx] - y_min + 1L]
    if (any(yi == 0L)) {
      keep <- which(yi > 0L)
      if (length(keep) == 0L) {
        return(NULL)
      }
      in_idx <- in_idx[keep]
      yi <- yi[keep]
    }
  }
  act_k <- act[in_idx]
  mo_k <- mo[in_idx]
  if (check_mo_order && length(in_idx) > 1L) {
    # Fast O(N) C check when years and months are globally non-decreasing (CRU
    # layout); otherwise require contiguous year runs with non-decreasing months.
    if (is.unsorted(yi * 16L + mo_k)) {
      diff_y <- which(yi[-1L] != yi[-length(yi)])
      if (length(diff_y) > 0L) {
        yr_runs <- yi[c(1L, diff_y + 1L)]
        if (anyDuplicated(yr_runs) > 0L) {
          return(NULL)
        }
      }
      same_y <- yi[-1L] == yi[-length(yi)]
      if (any(same_y & (mo_k[-1L] < mo_k[-length(mo_k)]))) {
        return(NULL)
      }
    }
  }
  cy <- (yi - 1L) * n_act + act_k
  slot <- (mo_k - 1L) * n_cy + cy
  seen <- integer(n_slots)
  seq_k <- seq_along(slot)
  seen[slot] <- seq_k
  if (!all(seen[slot] == seq_k)) {
    return(NULL)
  }
  has_cy <- logical(n_cy)
  has_cy[cy] <- TRUE
  list(seen = seen, in_idx = in_idx, has_cy = has_cy)
}

# Dense 0.5-degree fast path for the monthly climate + swc inner join inside
# `.socd_build()`. Eliminates per-year slicing, 4-table unique() scans, and
# multi-million-row data.table bmerge joins while preserving exact `swc` row
# order, bit-for-bit floating-point sums, shortfall reports, and access marks.
# Returns NULL to fall back cleanly to the general path on any edge case.
.socd_fast_base <- function(swc, sources, partial_year, pin_access = NULL) {
  temp <- sources$temp
  pet <- sources$pet
  prec <- sources$prec
  irrig <- sources$irrig
  if (
    nrow(swc) == 0L ||
      nrow(temp) == 0L ||
      nrow(pet) == 0L ||
      nrow(prec) == 0L ||
      nrow(irrig) == 0L
  ) {
    return(NULL)
  }
  key4 <- c("lon", "lat", "year", "month")
  if (
    !.wbp_same_key_vecs(swc, prec, key4) ||
      !.wbp_same_key_vecs(prec, irrig, key4)
  ) {
    return(NULL)
  }
  pin_yr <- .socd_fast_int_vec(swc[["year"]], 1000L, 9999L)
  t_yr <- .socd_fast_int_vec(temp[["year"]], 1000L, 9999L)
  p_yr <- .socd_fast_int_vec(pet[["year"]], 1000L, 9999L)
  pin_mo <- .socd_fast_int_vec(swc[["month"]], 1L, 12L)
  t_mo <- .socd_fast_int_vec(temp[["month"]], 1L, 12L)
  p_mo <- .socd_fast_int_vec(pet[["month"]], 1L, 12L)
  if (
    is.null(pin_yr) ||
      is.null(t_yr) ||
      is.null(p_yr) ||
      is.null(pin_mo) ||
      is.null(t_mo) ||
      is.null(p_mo)
  ) {
    return(NULL)
  }
  shared_yrs <- sort(intersect(
    intersect(unique(t_yr), unique(p_yr)),
    unique(pin_yr)
  ))
  n_yrs <- length(shared_yrs)
  if (n_yrs == 0L) {
    return(NULL)
  }
  y_min <- shared_yrs[[1L]]
  y_max <- shared_yrs[[n_yrs]]
  if ((y_max - y_min + 1L) > 500L) {
    return(NULL)
  }
  cid_pin <- .wbp_halfdeg_cell_id(swc[["lon"]], swc[["lat"]])
  cid_t <- .wbp_halfdeg_cell_id(temp[["lon"]], temp[["lat"]])
  cid_p <- .wbp_halfdeg_cell_id(pet[["lon"]], pet[["lat"]])
  if (is.null(cid_pin) || is.null(cid_t) || is.null(cid_p)) {
    return(NULL)
  }
  y_lut <- integer(y_max - y_min + 1L)
  y_lut[shared_yrs - y_min + 1L] <- seq_len(n_yrs)
  pin_in <- which(pin_yr >= y_min & pin_yr <= y_max)
  pin_yi <- y_lut[pin_yr[pin_in] - y_min + 1L]
  pin_keep_y <- which(pin_yi > 0L)
  if (length(pin_keep_y) == 0L) {
    return(NULL)
  }
  pin_in <- pin_in[pin_keep_y]
  pin_yi <- pin_yi[pin_keep_y]
  cid_pin_in <- cid_pin[pin_in]
  pin_mo_in <- pin_mo[pin_in]

  n_grid <- 259200L
  has_pin_cell <- logical(n_grid)
  has_pin_cell[cid_pin_in] <- TRUE
  act_cells <- which(has_pin_cell)
  n_act <- length(act_cells)
  n_cy <- as.double(n_act) * as.double(n_yrs)
  n_slots_dbl <- 12 * n_cy
  if (n_act == 0L || n_slots_dbl > 1.5e8) {
    return(NULL)
  }
  n_cy <- as.integer(n_cy)
  n_slots <- as.integer(n_slots_dbl)
  act_map <- integer(n_grid)
  act_map[act_cells] <- seq_len(n_act)

  pin_act <- act_map[cid_pin_in]
  pin_cy <- (pin_yi - 1L) * n_act + pin_act
  pin_slot <- (pin_mo_in - 1L) * n_cy + pin_cy
  seen_pin <- integer(n_slots)
  seq_pin <- seq_along(pin_slot)
  seen_pin[pin_slot] <- seq_pin
  if (!all(seen_pin[pin_slot] == seq_pin)) {
    return(NULL)
  }
  rm(seen_pin)

  contig_yrs <- n_yrs == (y_max - y_min + 1L)
  idx_t_obj <- .socd_fast_index_cru(
    cid_t,
    t_yr,
    t_mo,
    act_map,
    y_min,
    y_max,
    y_lut,
    n_act,
    n_cy,
    n_slots,
    contig_yrs = contig_yrs,
    check_mo_order = TRUE
  )
  if (is.null(idx_t_obj)) {
    return(NULL)
  }
  idx_p_obj <- .socd_fast_index_cru(
    cid_p,
    p_yr,
    p_mo,
    act_map,
    y_min,
    y_max,
    y_lut,
    n_act,
    n_cy,
    n_slots,
    contig_yrs = contig_yrs,
    check_mo_order = FALSE
  )
  if (is.null(idx_p_obj)) {
    return(NULL)
  }

  # Shortfall diagnostics matching `.socd_cell_shortfall()` per shared year.
  has_r_cy <- logical(n_cy)
  has_r_cy[pin_cy] <- TRUE
  sf_n_grid <- integer(n_yrs)
  sf_n_lost <- integer(n_yrs)
  sf_temp <- integer(n_yrs)
  sf_pet <- integer(n_yrs)
  for (yi in seq_len(n_yrs)) {
    sl <- ((yi - 1L) * n_act + 1L):(yi * n_act)
    p_yr_mask <- has_r_cy[sl]
    mt <- p_yr_mask & !idx_t_obj$has_cy[sl]
    mp <- p_yr_mask & !idx_p_obj$has_cy[sl]
    sf_n_grid[[yi]] <- sum(p_yr_mask)
    sf_temp[[yi]] <- sum(mt)
    sf_pet[[yi]] <- sum(mp)
    sf_n_lost[[yi]] <- sum(mt | mp)
  }
  shortfall <- tibble::new_tibble(
    list(
      year = as.integer(shared_yrs),
      n_grid = sf_n_grid,
      n_lost = sf_n_lost,
      temp = sf_temp,
      pet = sf_pet,
      irrig = integer(n_yrs)
    ),
    nrow = n_yrs
  )
  # Preserve abort precedence if cell loss exceeds threshold.
  if (any(sf_n_lost > 0L)) {
    valid_g <- sf_n_grid > 0L
    max_share <- if (any(valid_g)) {
      max(sf_n_lost[valid_g] / sf_n_grid[valid_g])
    } else {
      0
    }
    if (max_share > .socd_max_cell_loss()) {
      .socd_report_cell_loss(shortfall)
    }
  }

  t_hit <- idx_t_obj$seen[pin_slot]
  p_hit <- idx_p_obj$seen[pin_slot]
  ok <- which(t_hit > 0L & p_hit > 0L)
  if (length(ok) == 0L) {
    return(NULL)
  }

  slot_ok <- pin_slot[ok]
  present_dense <- logical(n_slots)
  present_dense[slot_ok] <- TRUE

  pin_row <- pin_in[ok]
  t_row <- idx_t_obj$in_idx[t_hit[ok]]
  p_row <- idx_p_obj$in_idx[p_hit[ok]]
  rm(idx_t_obj, idx_p_obj)

  yr_ok <- pin_yr[pin_row]
  mo_ok <- pin_mo_in[ok]
  pet_mm <- pet[["pet_mm_day"]][p_row] * .days_in_month(yr_ok, mo_ok)
  wmp <- (prec[["precip_mm"]][pin_row] + irrig[["irrig_mm"]][pin_row]) - pet_mm

  wmp_dense <- rep(NA_real_, n_slots)
  wmp_dense[slot_ok] <- wmp

  base_off <- seq_len(n_cy)
  cnt_cy <- as.integer(present_dense[base_off])
  wb_cy <- wmp_dense[base_off]
  for (mm in 2L:12L) {
    sl <- base_off + (mm - 1L) * n_cy
    cnt_cy <- cnt_cy + as.integer(present_dense[sl])
    wb_cy <- wb_cy + wmp_dense[sl]
  }
  rm(present_dense, wmp_dense)
  if (!all(cnt_cy == 0L | cnt_cy == 12L)) {
    return(NULL)
  }
  # Guaranteed not to fall back past this point; emit shortfall info once.
  .socd_report_cell_loss(shortfall)

  yr_is_dbl <- is.double(swc[["year"]]) ||
    is.double(temp[["year"]]) ||
    is.double(pet[["year"]]) ||
    is.double(prec[["year"]]) ||
    is.double(irrig[["year"]])
  mo_is_dbl <- is.double(swc[["month"]]) ||
    is.double(temp[["month"]]) ||
    is.double(pet[["month"]]) ||
    is.double(prec[["month"]]) ||
    is.double(irrig[["month"]])
  n_ok <- length(ok)
  base_tbl <- tibble::new_tibble(
    list(
      lon = as.double(swc[["lon"]][pin_row]),
      lat = as.double(swc[["lat"]][pin_row]),
      year = if (yr_is_dbl) as.double(yr_ok) else as.integer(yr_ok),
      month = if (mo_is_dbl) as.double(mo_ok) else as.integer(mo_ok),
      swc_topsoil = swc[["swc_topsoil"]][pin_row],
      temp_c = temp[["temp_c"]][t_row],
      precip_mm = prec[["precip_mm"]][pin_row],
      pet_mm = pet_mm,
      water_minus_pet_mm = wmp,
      water_balance_mm = wb_cy[pin_cy[ok]],
      method_water_input = rep.int("lpjml_prec_irrig", n_ok)
    ),
    nrow = n_ok
  ) |>
    whep_carry_access(swc, sources, pin_access)

  list(
    base = base_tbl,
    act_map = act_map,
    act_ok = pin_act[ok],
    n_act = n_act
  )
}

# Expand `.socd_fast_base()` onto `polity`, `clay`, `hydraulic`, and optional
# `soil_temp` using direct cell-index CSR lookup instead of sorting millions of
# monthly rows. Falls back to `.assemble_soc_from_base()` for off-grid or
# non-unique soil layers.
.socd_fast_assemble <- function(
  fast_base,
  clay,
  polity,
  hydraulic,
  soil_temp = NULL
) {
  base <- fast_base$base
  pol_cols <- intersect(
    c("lon", "lat", "polity_code", "area_code"),
    names(polity)
  )
  clay_slim <- tibble::new_tibble(
    list(
      lon = clay[["lon"]],
      lat = clay[["lat"]],
      clay_pct = clay[["clay_pct"]]
    ),
    nrow = nrow(clay)
  )
  hyd_slim <- tibble::new_tibble(
    list(
      lon = hydraulic[["lon"]],
      lat = hydraulic[["lat"]],
      t_field = hydraulic[["t_field"]],
      t_wilt = hydraulic[["t_wilt"]],
      porosity = hydraulic[["porosity"]]
    ),
    nrow = nrow(hydraulic)
  )
  pol_slim <- tibble::new_tibble(
    as.list(polity)[pol_cols],
    nrow = nrow(polity)
  )
  st_slim <- if (!is.null(soil_temp)) {
    tibble::new_tibble(
      list(
        lon = soil_temp[["lon"]],
        lat = soil_temp[["lat"]],
        year = soil_temp[["year"]],
        month = soil_temp[["month"]],
        temp_soil_c = soil_temp[["temp_soil_c"]]
      ),
      nrow = nrow(soil_temp)
    )
  } else {
    NULL
  }

  st_done <- FALSE
  if (
    !is.null(st_slim) &&
      .wbp_keys_unique(st_slim, c("lon", "lat", "year", "month"))
  ) {
    base <- .wbp_left_join_dt(base, st_slim, c("lon", "lat", "year", "month"))
    st_done <- TRUE
  }
  cell_unique <- .wbp_keys_unique(clay_slim, c("lon", "lat")) &&
    .wbp_keys_unique(hyd_slim, c("lon", "lat"))
  pc_cid <- if (cell_unique && nrow(pol_slim) > 0L) {
    .wbp_halfdeg_cell_id(pol_slim[["lon"]], pol_slim[["lat"]])
  } else {
    NULL
  }
  if (cell_unique && !is.null(pc_cid)) {
    pol_cells <- pol_slim |>
      .wbp_left_join_dt(clay_slim, c("lon", "lat")) |>
      .wbp_left_join_dt(hyd_slim, c("lon", "lat"))
    pc_act <- fast_base$act_map[pc_cid]
    pc_in <- which(pc_act > 0L)
    if (length(pc_in) == 0L) {
      joined <- .wbp_inner_join_dt(base, pol_cells, c("lon", "lat"))
    } else {
      pc_act_in <- pc_act[pc_in]
      n_act <- fast_base$n_act
      cnt_pc <- tabulate(pc_act_in, nbins = n_act)
      ord_pc <- pc_in[order(pc_act_in)]
      pos_pc <- which(cnt_pc > 0L)
      off_pc <- integer(n_act)
      off_pc[pos_pc] <- cumsum(c(1L, cnt_pc[pos_pc[-length(pos_pc)]]))
      act_ok <- fast_base$act_ok
      row_mult <- cnt_pc[act_ok]
      keep_b <- which(row_mult > 0L)
      if (length(keep_b) == 0L) {
        joined <- .wbp_inner_join_dt(base, pol_cells, c("lon", "lat"))
      } else {
        mult_k <- row_mult[keep_b]
        b_idx <- rep.int(keep_b, mult_k)
        tot_out <- length(b_idx)
        grp_start <- cumsum(c(1L, mult_k[-length(mult_k)]))
        within_off <- seq_len(tot_out) - rep.int(grp_start, mult_k)
        pc_idx <- ord_pc[rep.int(off_pc[act_ok[keep_b]], mult_k) + within_off]
        base_cols <- as.list(base)
        j_list <- vector("list", length(base_cols))
        names(j_list) <- names(base_cols)
        for (nm in names(base_cols)) {
          j_list[[nm]] <- if (identical(nm, "method_water_input")) {
            rep.int("lpjml_prec_irrig", tot_out)
          } else {
            base_cols[[nm]][b_idx]
          }
        }
        for (col in setdiff(names(pol_cells), c("lon", "lat"))) {
          j_list[[col]] <- pol_cells[[col]][pc_idx]
        }
        j_list[["theta"]] <- j_list[["swc_topsoil"]] * j_list[["porosity"]]
        joined <- tibble::new_tibble(j_list, nrow = tot_out)
      }
    }
  } else if (cell_unique) {
    pol_cells <- pol_slim |>
      .wbp_left_join_dt(clay_slim, c("lon", "lat")) |>
      .wbp_left_join_dt(hyd_slim, c("lon", "lat"))
    joined <- .wbp_inner_join_dt(base, pol_cells, c("lon", "lat"))
    j_cols <- as.list(joined)
    j_cols[["theta"]] <- j_cols[["swc_topsoil"]] * j_cols[["porosity"]]
    joined <- tibble::new_tibble(j_cols, nrow = nrow(joined))
  } else {
    joined <- base |>
      .wbp_left_join_dt(clay_slim, c("lon", "lat")) |>
      .wbp_inner_join_dt(pol_slim, c("lon", "lat")) |>
      .wbp_left_join_dt(hyd_slim, c("lon", "lat"))
    j_cols <- as.list(joined)
    j_cols[["theta"]] <- j_cols[["swc_topsoil"]] * j_cols[["porosity"]]
    joined <- tibble::new_tibble(j_cols, nrow = nrow(joined))
  }
  if (!rlang::has_name(joined, "theta")) {
    j_cols <- as.list(joined)
    j_cols[["theta"]] <- j_cols[["swc_topsoil"]] * j_cols[["porosity"]]
    joined <- tibble::new_tibble(j_cols, nrow = nrow(joined))
  }
  entered <- .nb_enter_polity(joined)
  out <- entered$data
  if (!is.null(st_slim) && !st_done) {
    out <- .wbp_left_join_dt(out, st_slim, c("lon", "lat", "year", "month"))
  }
  .socd_check_assembled(out, soil_temp)
  keep <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "month",
    "temp_c",
    intersect("temp_soil_c", names(out)),
    "swc_topsoil",
    "precip_mm",
    "pet_mm",
    "water_minus_pet_mm",
    "water_balance_mm",
    "clay_pct",
    "theta",
    "t_field",
    "t_wilt",
    "porosity",
    "method_water_input"
  )
  tibble::new_tibble(as.list(out)[keep], nrow = nrow(out)) |>
    .nb_exit_polity(entered) |>
    whep_carry_access(base, clay, polity, hydraulic, soil_temp)
}

# The four monthly driver series, each renamed to the column it contributes.
.socd_monthly_sources <- function(data, run_dir, years, pin) {
  list(
    temp = dplyr::rename(.socd_read(data$temp, "tmp", years), temp_c = "value"),
    pet = dplyr::rename(
      .socd_read(data$pet, "pet", years),
      pet_mm_day = "value"
    ),
    prec = dplyr::rename(
      .socd_lpjml(
        data$prec %||% .socd_pin_var(pin, "prec_mm"),
        "prec",
        run_dir,
        years
      ),
      precip_mm = "value"
    ),
    irrig = dplyr::rename(
      .socd_lpjml(
        data$irrig %||% .socd_pin_var(pin, "irrig_mm"),
        "irrig",
        run_dir,
        years
      ),
      irrig_mm = "value"
    )
  )
}

# One year of the assembled monthly drivers.
#
# The four series are joined on (lon, lat, year, month) and the water balance
# sums within (lon, lat, year), so nothing crosses years and the assembly can be
# done a year at a time. Doing it whole instead joins four 8.6e7-row tables at
# 1901-2022, each join copying the result: the read peaks at 86.7 GB there, for
# an 11.9 GB result, and that peak alone is what a full-span
# build_carbon_balance() could not fit (#624).
.socd_monthly_year <- function(
  sources,
  groups,
  year,
  partial_year,
  yr_is_dbl = FALSE
) {
  t_sl <- .wbp_socd_slice(sources, groups, "temp", year, "temp_c")
  p_sl <- .wbp_socd_slice(sources, groups, "pet", year, "pet_mm_day")
  r_sl <- .wbp_socd_slice(sources, groups, "prec", year, "precip_mm")
  g_sl <- .wbp_socd_slice(sources, groups, "irrig", year, "irrig_mm")

  tp <- .wbp_inner_join_dt(t_sl, p_sl, c("lon", "lat", "month"))
  rg <- .wbp_inner_join_dt(r_sl, g_sl, c("lon", "lat", "month"))
  joined <- .wbp_inner_join_dt(tp, rg, c("lon", "lat", "month"))
  n_j <- nrow(joined)
  yr_val <- if (yr_is_dbl) as.double(year) else as.integer(year)
  if (n_j == 0L) {
    return(tibble::tibble(
      lon = joined[["lon"]][0L],
      lat = joined[["lat"]][0L],
      year = yr_val[0L],
      month = joined[["month"]][0L],
      temp_c = numeric(0L),
      precip_mm = numeric(0L),
      pet_mm = numeric(0L),
      water_minus_pet_mm = numeric(0L),
      water_balance_mm = numeric(0L),
      method_water_input = character(0L)
    ))
  }
  mo <- joined[["month"]]
  pet_mm <- joined[["pet_mm_day"]] * .days_in_month(yr_val, mo)
  wmp <- (joined[["precip_mm"]] + joined[["irrig_mm"]]) - pet_mm

  m_int <- if (is.integer(mo)) mo else suppressWarnings(as.integer(mo))
  valid_m <- !is.na(mo) &
    !is.na(m_int) &
    m_int >= 1L &
    m_int <= 12L &
    mo == m_int
  if (all(valid_m)) {
    chk_dt <- data.table::setDT(list(
      lon = joined[["lon"]],
      lat = joined[["lat"]],
      value = wmp,
      month = .wbp_month_bits(m_int)
    ))
    chk_dt[,
      c("water_balance_mm", "month", "layer") := list(
        sum(value),
        sum(month),
        .N
      ),
      by = c("lon", "lat")
    ]
    if (all(chk_dt[["layer"]] == 12L & chk_dt[["month"]] == 4095L)) {
      return(tibble::new_tibble(
        list(
          lon = joined[["lon"]],
          lat = joined[["lat"]],
          year = rep(yr_val, n_j),
          month = mo,
          temp_c = joined[["temp_c"]],
          precip_mm = joined[["precip_mm"]],
          pet_mm = pet_mm,
          water_minus_pet_mm = wmp,
          water_balance_mm = chk_dt[["water_balance_mm"]],
          method_water_input = rep("lpjml_prec_irrig", n_j)
        ),
        nrow = n_j
      ))
    }
  }

  monthly <- tibble::new_tibble(
    list(
      lon = joined[["lon"]],
      lat = joined[["lat"]],
      year = rep(yr_val, n_j),
      month = mo,
      temp_c = joined[["temp_c"]],
      precip_mm = joined[["precip_mm"]],
      pet_mm = pet_mm,
      water_minus_pet_mm = wmp,
      method_water_input = rep("lpjml_prec_irrig", n_j)
    ),
    nrow = n_j
  )
  monthly <- .socd_add_water_balance(monthly, partial_year)
  keep <- c(
    "lon",
    "lat",
    "year",
    "month",
    "temp_c",
    "precip_mm",
    "pet_mm",
    "water_minus_pet_mm",
    "water_balance_mm",
    "method_water_input"
  )
  tibble::new_tibble(as.list(monthly)[keep], nrow = nrow(monthly))
}

.wbp_socd_slice <- function(sources, groups, name, year, val_col) {
  src <- sources[[name]]
  idx <- groups[[name]][[year]]
  out <- list(
    lon = src[["lon"]][idx],
    lat = src[["lat"]][idx],
    month = src[["month"]][idx]
  )
  out[[val_col]] <- src[[val_col]][idx]
  tibble::new_tibble(out, nrow = length(idx))
}

# Which cells of the LPJmL grid a year's CRU temperature, CRU PET and LPJmL
# irrigation do not carry at all. The inner joins in .socd_monthly_year() drop
# such a cell whole, which the month-lattice check cannot see: it runs on what
# survived the joins, and a cell with no row left has no gap to report.
#
# The reference grid is LPJmL's (the precipitation series, which comes from
# the same pin or run as swc_topsoil): that is the grid the SOC chain is
# computed on, and CRU cells outside it are outside by design (whep#1166).
.socd_cell_shortfall <- function(sources, groups, year) {
  uniq_cells <- function(name) {
    src <- sources[[name]]
    idx <- groups[[name]][[year]]
    unique(data.table::setDT(list(
      lon = as.double(src[["lon"]][idx]),
      lat = as.double(src[["lat"]][idx])
    )))
  }
  prec_c <- uniq_cells("prec")
  n_grid <- nrow(prec_c)
  if (n_grid == 0L) {
    return(tibble::tibble(
      year = as.integer(year),
      n_grid = 0L,
      n_lost = 0L,
      temp = 0L,
      pet = 0L,
      irrig = 0L
    ))
  }
  miss_in <- function(target) {
    if (nrow(target) == 0L) {
      return(rep(TRUE, n_grid))
    }
    is.na(target[prec_c, on = c("lon", "lat"), mult = "first", which = TRUE])
  }
  miss_t <- miss_in(uniq_cells("temp"))
  miss_p <- miss_in(uniq_cells("pet"))
  miss_g <- miss_in(uniq_cells("irrig"))
  tibble::tibble(
    year = as.integer(year),
    n_grid = n_grid,
    n_lost = sum(miss_t | miss_p | miss_g),
    temp = sum(miss_t),
    pet = sum(miss_p),
    irrig = sum(miss_g)
  )
}

# Report the LPJmL cells the SOC climate drivers exclude for want of a CRU (or
# LPJmL irrigation) series, and abort when the share is beyond the expected.
#
# Measured on CRU TS 4.09 against the lpjml-soc-hydrology pin (1901, 2000 and
# 2023 alike): 22 of 58,795 LPJmL cells (0.037%) carry no CRU PET, 20 of them
# no CRU temperature either. They are small islands, coasts and large lakes --
# Lake Ladoga, the IJsselmeer, Svalbard, Franz Josef Land, Pacific atolls, the
# Philippine and Bahamian coasts -- that CRU masks as water and LPJmL keeps as
# land. The drivers cover the INTERSECTION of the two grids: CRU has no
# observation there, and filling one (e.g. from the nearest CRU cell) is a
# method choice nobody has made (whep#1095). 16 of the 22 fall inside the
# polycell support for 2000, holding 0.31 Mha of land (0.0024% of it).
#
# This is a count assertion, not a membership one, so the known shortfall
# reports and a change of grid or mask that loses far more fails loudly.
.socd_report_cell_loss <- function(shortfall) {
  if (nrow(shortfall) == 0L || all(shortfall$n_lost == 0L)) {
    return(invisible(shortfall))
  }
  valid <- is.finite(shortfall$n_grid) & shortfall$n_grid > 0L
  if (!any(valid)) {
    return(invisible(shortfall))
  }
  share <- ifelse(valid, shortfall$n_lost / shortfall$n_grid, 0)
  worst <- shortfall[which.max(share), ]
  pct <- signif(100 * max(share), 2)
  tol_pct <- 100 * .socd_max_cell_loss()
  bullets <- c(
    "{worst$n_lost} of {worst$n_grid} LPJmL grid cells ({pct}%, year
     {worst$year}) have no climate series and are excluded from the SOC
     climate drivers.",
    i = "Absent from CRU temperature: {worst$temp}; CRU PET: {worst$pet};
         LPJmL irrigation: {worst$irrig}.",
    i = "The drivers cover the intersection of the CRU and LPJmL grids; CRU
         masks some island, coastal and lake cells as water (whep#1095)."
  )
  if (max(share) > .socd_max_cell_loss()) {
    cli::cli_abort(
      c(bullets, x = "That exceeds the {tol_pct}% expected."),
      class = "whep_socd_cell_loss",
      shortfall = shortfall
    )
  }
  cli::cli_inform(
    bullets,
    class = "whep_socd_cell_shortfall",
    shortfall = shortfall
  )
  invisible(shortfall)
}

# Largest share of LPJmL cells the drivers may lose before aborting. A guard
# margin, not a coefficient -- it moves no number, only whether a build stops.
# 0.1% is ~2.7x the measured 0.037% (22 of 58,795 cells) so the known
# CRU/LPJmL mask disagreement passes while a real regression does not; the
# margin itself is assumed, unverified.
.socd_max_cell_loss <- function() {
  0.001
}

# Attach the annual water balance (mm): the per-cell-year sum of the monthly
# water_minus_pet_mm surplus (P + irrig - PET), joined back so every month of a
# cell-year carries that year's single annual scalar (the per-cell-year value
# soc_rate_modifier_amg expects). Keyed on (lon, lat, year): the annual balance
# of a grid cell is independent of which polity later claims it.
#
# This sum is reached through four inner joins on (lon, lat, year, month), so
# it is the site in this file most exposed to a missing row: a cell-month that
# CRU temperature has and LPJmL precipitation does not is dropped by the join,
# and the year's surplus is then summed over eleven months with nothing NA and
# no row visibly lost (whep#1073). The lattice check runs after the joins, on
# what survived them, which is the only place it can see the loss.
.socd_add_water_balance <- function(monthly, partial_year = "abort") {
  monthly <- .socd_check_months(monthly, partial_year)
  annual <- monthly |>
    dplyr::summarise(
      water_balance_mm = sum(water_minus_pet_mm),
      .by = c(lon, lat, year)
    )
  dplyr::inner_join(monthly, annual, by = c("lon", "lat", "year"))
}

# Refuse (or, on "drop", remove) a cell-year whose twelve monthly surpluses did
# not all survive the joins above.
.socd_check_months <- function(monthly, partial_year) {
  expected <- list(month = 1:12)
  by_cols <- c("lon", "lat", "year")
  if (identical(partial_year, "drop")) {
    gaps <- key_lattice_gaps(monthly, expected, .by = by_cols)
    return(dplyr::anti_join(
      monthly,
      dplyr::distinct(gaps[by_cols]),
      by = by_cols
    ))
  }
  check_keys_complete(
    monthly,
    expected,
    .by = by_cols,
    action = partial_year,
    details = c(
      i = "{.field water_balance_mm} is the annual sum of the monthly surplus,
           so a cell-year short of a month yields a smaller surplus that the
           AMG rate modifier consumes as if it were the year's.",
      i = "A cell-month reaches here only if CRU temperature, CRU PET, LPJmL
           precipitation and LPJmL irrigation all carry it; check which source
           is short before assuming the run is.",
      i = "Set {.code partial_year = \"drop\"} to exclude the affected
           cell-years instead."
    )
  )
}

# Read a CRU variable (temp or pet) from the injected tibble or read_cru_climate.
.socd_read <- function(input, var, years) {
  raw <- input %||% read_cru_climate(var, years = years)
  .check_columns(raw, c("lon", "lat", "year", "month", "value"), var)
  .filter_years_if_present(tibble::as_tibble(raw), years)
}

# Read an LPJmL monthly hydrology flux from the injected tibble or the reader.
.socd_hydro_alias <- function() {
  "lpjml-soc-hydrology"
}

# Whether the pinned artifact has to be fetched at all: kept separate from the
# fetch so the policy is testable without network access. Note the check is
# "were ALL THREE supplied", not "any": a caller who overrides only `prec` still
# needs a source for the other two.
.socd_needs_pin <- function(data, run_dir) {
  supplied <- !is.null(data$swc) &&
    !is.null(data$prec) &&
    !is.null(data$irrig)
  has_run <- !is.null(
    .resolve_whep_path(run_dir, "WHEP_LPJML_RUN_DIR", required = FALSE)
  )
  !supplied && !has_run
}

# The pin seam for the three LPJmL monthly drivers get_soc_climate_drivers()
# needs (topsoil saturation, precipitation, irrigation). Read ONCE here and
# handed to both consumers, so a call that falls back for all three fetches the
# artifact once rather than three times. Returns NULL -- meaning "no pin
# needed" -- whenever a run directory is available or every LPJmL var was
# supplied directly, so neither of those paths touches the network.
# Air temperature (CRU) and the soil texture products are NOT in this artifact:
# both come from downloadable third-party sources, so pinning them would freeze
# data a user can fetch themselves.
.socd_pin_hydrology <- function(data, run_dir, years) {
  if (!.socd_needs_pin(data, run_dir)) {
    return(NULL)
  }
  raw <- .read_lpjml_pin(.socd_hydro_alias(), years = years)
  .check_columns(
    raw,
    c("lon", "lat", "year", "month", "swc_topsoil", "prec_mm", "irrig_mm"),
    .socd_hydro_alias()
  )
  # `whep_read_file()` pushed `years` into the parquet and applied the exact
  # set, so filtering again here would be a no-op.
  tibble::as_tibble(raw)
}

# Pull one column out of the pinned monthly table as the (lon, lat, year,
# month, value) shape every monthly reader emits, so the pin is
# indistinguishable from a reader downstream.
.socd_pin_var <- function(pin, column) {
  if (is.null(pin)) {
    return(NULL)
  }
  tibble::new_tibble(
    list(
      lon = pin[["lon"]],
      lat = pin[["lat"]],
      year = pin[["year"]],
      month = pin[["month"]],
      value = pin[[column]]
    ),
    nrow = nrow(pin)
  ) |>
    whep_carry_access(pin)
}

.socd_lpjml <- function(input, var, run_dir, years) {
  raw <- input %||%
    read_lpjml_hydrology(
      var,
      run_dir = run_dir,
      years = years,
      monthly = TRUE
    )
  .check_columns(raw, c("lon", "lat", "year", "month", "value"), var)
  .filter_years_if_present(tibble::as_tibble(raw), years)
}

# Days in a calendar month, vectorised, honouring leap years.
.days_in_month <- function(year, month) {
  base <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
  mo <- as.integer(month)
  if (length(year) == 1L) {
    yr <- as.integer(year)
    leap_u <- (yr %% 4L == 0L & yr %% 100L != 0L) | (yr %% 400L == 0L)
    if (isTRUE(leap_u)) {
      base[2L] <- 29
    } else if (is.na(leap_u)) {
      base[2L] <- NA_real_
    }
    return(base[mo])
  }
  yr <- as.integer(year)
  u_yr <- unique(yr)
  if (length(u_yr) == 1L) {
    leap_u <- (u_yr %% 4L == 0L & u_yr %% 100L != 0L) | (u_yr %% 400L == 0L)
    if (isTRUE(leap_u)) {
      base[2L] <- 29
    } else if (is.na(leap_u)) {
      base[2L] <- NA_real_
    }
    return(base[mo])
  }
  leap <- (yr %% 4L == 0L & yr %% 100L != 0L) | (yr %% 400L == 0L)
  base[mo] + as.integer(mo == 2L & leap)
}

# Join topsoil soil water, the monthly CRU/LPJmL climate, clay, the polity key
# and the soil hydraulic properties into the monthly SOC driver schema.
# area_code comes from the cell-polity crosswalk (lon, lat); a border cell keeps
# every polity it overlaps. theta (volumetric soil water content, the ICBM
# moisture driver) is the LPJmL topsoil fractional saturation times the cell's
# derived porosity: theta = swc_topsoil * porosity.
.assemble_soc_drivers <- function(
  swc,
  monthly,
  clay,
  polity,
  hydraulic,
  soil_temp = NULL
) {
  pol_cols <- intersect(
    c("lon", "lat", "polity_code", "area_code"),
    names(polity)
  )
  clay_slim <- tibble::new_tibble(
    list(
      lon = clay[["lon"]],
      lat = clay[["lat"]],
      clay_pct = clay[["clay_pct"]]
    ),
    nrow = nrow(clay)
  )
  hyd_slim <- tibble::new_tibble(
    list(
      lon = hydraulic[["lon"]],
      lat = hydraulic[["lat"]],
      t_field = hydraulic[["t_field"]],
      t_wilt = hydraulic[["t_wilt"]],
      porosity = hydraulic[["porosity"]]
    ),
    nrow = nrow(hydraulic)
  )
  pol_slim <- tibble::new_tibble(
    as.list(polity)[pol_cols],
    nrow = nrow(polity)
  )
  st_slim <- if (!is.null(soil_temp)) {
    tibble::new_tibble(
      list(
        lon = soil_temp[["lon"]],
        lat = soil_temp[["lat"]],
        year = soil_temp[["year"]],
        month = soil_temp[["month"]],
        temp_soil_c = soil_temp[["temp_soil_c"]]
      ),
      nrow = nrow(soil_temp)
    )
  } else {
    NULL
  }

  st_done <- FALSE
  if (
    !is.null(st_slim) &&
      .wbp_same_key_vecs(
        as.list(swc),
        as.list(st_slim),
        c("lon", "lat", "year", "month")
      ) &&
      .wbp_keys_unique(st_slim, c("lon", "lat", "year", "month"))
  ) {
    swc_cols <- as.list(swc)
    swc_cols[["temp_soil_c"]] <- st_slim[["temp_soil_c"]]
    swc <- tibble::new_tibble(swc_cols, nrow = nrow(swc))
    st_done <- TRUE
  }

  base <- .wbp_inner_join_dt(
    swc,
    monthly,
    c("lon", "lat", "year", "month")
  )
  cell_unique <- .wbp_keys_unique(clay_slim, c("lon", "lat")) &&
    .wbp_keys_unique(hyd_slim, c("lon", "lat"))
  if (
    !is.null(st_slim) &&
      !st_done &&
      .wbp_keys_unique(st_slim, c("lon", "lat", "year", "month"))
  ) {
    base <- .wbp_left_join_dt(base, st_slim, c("lon", "lat", "year", "month"))
    st_done <- TRUE
  }
  if (cell_unique) {
    pol_cells <- pol_slim |>
      .wbp_left_join_dt(clay_slim, c("lon", "lat")) |>
      .wbp_left_join_dt(hyd_slim, c("lon", "lat"))
    joined <- .wbp_inner_join_dt(base, pol_cells, c("lon", "lat"))
  } else {
    joined <- base |>
      .wbp_left_join_dt(clay_slim, c("lon", "lat")) |>
      .wbp_inner_join_dt(pol_slim, c("lon", "lat")) |>
      .wbp_left_join_dt(hyd_slim, c("lon", "lat"))
  }
  j_cols <- as.list(joined)
  j_cols[["theta"]] <- j_cols[["swc_topsoil"]] * j_cols[["porosity"]]
  joined <- tibble::new_tibble(j_cols, nrow = nrow(joined))

  entered <- .nb_enter_polity(joined)
  out <- entered$data
  if (!is.null(st_slim) && !st_done) {
    out <- .wbp_left_join_dt(out, st_slim, c("lon", "lat", "year", "month"))
  }
  .socd_check_assembled(out, soil_temp)
  keep <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "month",
    "temp_c",
    intersect("temp_soil_c", names(out)),
    "swc_topsoil",
    "precip_mm",
    "pet_mm",
    "water_minus_pet_mm",
    "water_balance_mm",
    "clay_pct",
    "theta",
    "t_field",
    "t_wilt",
    "porosity",
    "method_water_input"
  )
  tibble::new_tibble(as.list(out)[keep], nrow = nrow(out)) |>
    .nb_exit_polity(entered) |>
    whep_carry_access(swc, monthly, clay, polity, hydraulic, soil_temp)
}

# Shifted or vacuous clay, soil_hydraulic or supplied soil_temp left-join to
# all-NA or all-zero columns while every climate row and month-lattice check
# still passes (whep#1034). Soil temperature is checked for join presence
# rather than non-zero values because 0 C is a real temperature.
.socd_check_assembled <- function(out, soil_temp) {
  if (nrow(out) == 0L) {
    return(invisible(NULL))
  }
  probe <- tibble::tibble(
    clay_pct = if (.wbp_has_nonzero(out[["clay_pct"]])) 1 else 0,
    t_field = if (.wbp_has_nonzero(out[["t_field"]])) 1 else 0,
    t_wilt = if (.wbp_has_nonzero(out[["t_wilt"]])) 1 else 0,
    porosity = if (.wbp_has_nonzero(out[["porosity"]])) 1 else 0
  )
  check_inputs_supplied(
    probe,
    c(
      clay = "clay_pct",
      t_field = "t_field",
      t_wilt = "t_wilt",
      porosity = "porosity"
    ),
    details = c(
      i = "Soil texture ({.field clay}) and hydraulic properties
           ({.field soil_hydraulic}) left-join onto the climate grid on
           {.field lon} and {.field lat}.",
      i = "Verify that both inputs use the same grid coordinates and carry
           positive physical values."
    )
  )
  if (!is.null(soil_temp) && nrow(soil_temp) > 0L) {
    has_st <- .wbp_has_non_na(out[["temp_soil_c"]])
    check_inputs_supplied(
      tibble::tibble(soil_temp_joined = if (has_st) 1 else 0),
      c(soil_temp = "soil_temp_joined"),
      details = c(
        i = "No supplied {.field soil_temp} row matched the assembled climate
             grid on {.field lon}, {.field lat}, {.field year} and
             {.field month}."
      )
    )
  }
  invisible(NULL)
}

# Soil temperature for the 0-30 cm carbon pool, depth-weighted across the two
# LPJmL layers that span it.
#
# Confirmed from this run's own configuration rather than assumed: LPJmL 6.1.1
# `soildepth` is [200, 300, 500, 1000, 1000, 10000] mm, so layer 1 is 0-20 cm
# and layer 2 is 20-50 cm. The pool takes all 20 cm of the first and the top
# 10 cm of the second, hence (2 * soiltemp1 + soiltemp2) / 3.
#
# Only reachable from a run directory. The `lpjml-soc-hydrology` pin carries
# swc_topsoil, prec_mm and irrig_mm and no soil temperature, so on the pinned
# path this returns NULL and `soc_rate_modifier_lpjml()`'s caller aborts rather
# than silently running at a neutral modifier (whep#1006). Wiring it into the
# pin means regenerating all four LPJmL-derived pins together.
.socd_soil_temp <- function(data, run_dir, years) {
  if (!is.null(data$soil_temp)) {
    .check_columns(
      data$soil_temp,
      c("lon", "lat", "year", "month", "temp_soil_c"),
      "data$soil_temp"
    )
    return(tibble::as_tibble(data$soil_temp))
  }
  # Read ONLY when the caller asked for a run explicitly. Falling back to
  # WHEP_LPJML_RUN_DIR here would make every caller that injected its own data
  # reach for NetCDF files anyway -- which is what happened: the test suite
  # injects `data` and passes no `run_dir`, but the env var is set on a
  # developer machine, so this read fired and the suite began reading multi-GB
  # rasters. AGENTS.md forbids exactly that ("the suite must never reach the
  # network or read a WHEP_* path"), and it stalled a gate run for 40 minutes
  # before anyone noticed.
  #
  # Nothing is lost by being explicit: soil temperature has one consumer,
  # `model = "lpjml"`, which aborts with an instruction when the driver is
  # absent rather than running climate-blind.
  if (is.null(run_dir)) {
    return(NULL)
  }
  layers <- purrr::map(
    c("soiltemp1", "soiltemp2"),
    \(v) {
      read_lpjml_hydrology(v, run_dir = run_dir, years = years, monthly = TRUE)
    }
  )
  # A reader yielding nothing for a layer means the run does not write it.
  # That is an absence, not a zero-temperature soil, so the whole driver is
  # absent and `model = "lpjml"` aborts rather than marching on half the depth
  # or on a fabricated temperature.
  if (any(purrr::map_lgl(layers, \(x) is.null(x) || nrow(x) == 0L))) {
    return(NULL)
  }
  l1 <- tibble::new_tibble(
    list(
      lon = layers[[1L]][["lon"]],
      lat = layers[[1L]][["lat"]],
      year = layers[[1L]][["year"]],
      month = layers[[1L]][["month"]],
      v1 = layers[[1L]][["value"]]
    ),
    nrow = nrow(layers[[1L]])
  )
  l2 <- tibble::new_tibble(
    list(
      lon = layers[[2L]][["lon"]],
      lat = layers[[2L]][["lat"]],
      year = layers[[2L]][["year"]],
      month = layers[[2L]][["month"]],
      v2 = layers[[2L]][["value"]]
    ),
    nrow = nrow(layers[[2L]])
  )
  joined <- .wbp_inner_join_dt(l1, l2, c("lon", "lat", "year", "month"))
  if (nrow(joined) == 0L) {
    return(NULL)
  }
  out <- tibble::new_tibble(
    list(
      lon = joined[["lon"]],
      lat = joined[["lat"]],
      year = joined[["year"]],
      month = joined[["month"]],
      temp_soil_c = joined[["v1"]] * (2 / 3) + joined[["v2"]] * (1 / 3)
    ),
    nrow = nrow(joined)
  )
  whep_carry_access(out, layers)
}

# Read (or accept via data$soil_hydraulic) the per-cell soil hydraulic
# properties (t_field, t_wilt, porosity) that feed the ICBM moisture driver,
# via the shared HWSD reader. The cell-polity crosswalk, when supplied, crops
# and gap-fills the HWSD raster to the region of interest.
.socd_soil_hydraulic <- function(data) {
  hydraulic <- data$soil_hydraulic %||%
    read_soil_hydraulic(data = list(cell_polity = data$cell_polity))
  .check_columns(
    hydraulic,
    c("lon", "lat", "t_field", "t_wilt", "porosity"),
    "soil_hydraulic"
  )
  tibble::as_tibble(hydraulic)
}

# ---- Internal data.table join and key helpers -------------------------------

.wbp_has_nonzero <- function(v) {
  if (is.null(v)) {
    return(FALSE)
  }
  n <- length(v)
  if (n == 0L) {
    return(FALSE)
  }
  k <- min(n, 256L)
  h <- v[seq_len(k)]
  if (any(!is.na(h) & h != 0)) {
    return(TRUE)
  }
  if (k == n) {
    return(FALSE)
  }
  any(!is.na(v) & v != 0)
}

.wbp_has_non_na <- function(v) {
  if (is.null(v)) {
    return(FALSE)
  }
  n <- length(v)
  if (n == 0L) {
    return(FALSE)
  }
  k <- min(n, 256L)
  if (any(!is.na(v[seq_len(k)]))) {
    return(TRUE)
  }
  if (k == n) {
    return(FALSE)
  }
  any(!is.na(v))
}

.wbp_annual_flux_batch <- function(raw_fluxes, partial_year) {
  nms <- names(raw_fluxes)
  first_raw <- raw_fluxes[[1L]]
  can_batch <- length(nms) >= 2L &&
    rlang::has_name(first_raw, "month") &&
    nrow(first_raw) > 0L
  if (can_batch) {
    ref_cols <- list(
      lon = first_raw[["lon"]],
      lat = first_raw[["lat"]],
      year = first_raw[["year"]],
      month = first_raw[["month"]]
    )
    m <- ref_cols[["month"]]
    m_int <- if (is.integer(m)) m else suppressWarnings(as.integer(m))
    valid_m <- !is.na(m) &
      !is.na(m_int) &
      m_int >= 1L &
      m_int <= 12L &
      m == m_int
    if (all(valid_m)) {
      key_cols <- c("lon", "lat", "year", "month")
      matched <- vapply(
        nms,
        function(nm) {
          df <- raw_fluxes[[nm]]
          rlang::has_name(df, "month") &&
            .wbp_same_key_vecs(ref_cols, as.list(df), key_cols)
        },
        logical(1L)
      )
      batch_nms <- nms[matched]
      if (length(batch_nms) >= 2L) {
        n_r <- nrow(first_raw)
        dt_list <- list(
          lon = ref_cols[["lon"]],
          lat = ref_cols[["lat"]],
          year = ref_cols[["year"]]
        )
        for (nm in batch_nms) {
          dt_list[[nm]] <- raw_fluxes[[nm]][["value"]]
        }
        dt_list[[".wbp_bit"]] <- .wbp_month_bits(m_int)
        dt_list[[".wbp_one"]] <- rep(1L, n_r)
        dt <- data.table::setDT(dt_list)
        sd_cols <- c(batch_nms, ".wbp_bit", ".wbp_one")
        agg <- dt[,
          lapply(.SD, sum),
          by = c("lon", "lat", "year"),
          .SDcols = sd_cols
        ]
        if (all(agg[[".wbp_one"]] == 12L & agg[[".wbp_bit"]] == 4095L)) {
          keep_cols <- c("lon", "lat", "year", batch_nms)
          batch_tbl <- tibble::new_tibble(
            as.list(agg)[keep_cols],
            nrow = nrow(agg)
          )
          rest_nms <- nms[!matched]
          if (length(rest_nms) == 0L) {
            return(list(batch_tbl))
          }
          rest_parts <- purrr::map(rest_nms, function(nm) {
            .wb_annual_flux(raw_fluxes[[nm]], nm, partial_year)
          })
          return(c(list(batch_tbl), rest_parts))
        }
      }
    }
  }
  unname(purrr::imap(raw_fluxes, function(raw, nm) {
    .wb_annual_flux(raw, nm, partial_year)
  }))
}

.wbp_month_bits <- function(m_int) {
  c(1L, 2L, 4L, 8L, 16L, 32L, 64L, 128L, 256L, 512L, 1024L, 2048L)[m_int]
}

.wbp_split_year_idx <- function(yr) {
  n <- length(yr)
  if (n == 0L) {
    return(list())
  }
  u <- unique(yr)
  if (length(u) == 1L) {
    return(stats::setNames(list(seq_len(n)), as.character(u)))
  }
  u <- sort(u)
  stats::setNames(split(seq_len(n), match(yr, u)), as.character(u))
}

.wbp_keys_unique <- function(df, by_cols) {
  if (nrow(df) <= 1L) {
    return(TRUE)
  }
  dt <- data.table::setDT(
    stats::setNames(lapply(by_cols, function(k) df[[k]]), by_cols)
  )
  anyDuplicated(dt) == 0L
}

.wbp_align_keys <- function(l_cols, r_cols, by_cols) {
  for (k in by_cols) {
    lk <- l_cols[[k]]
    rk <- r_cols[[k]]
    if (typeof(lk) != typeof(rk)) {
      if (is.numeric(lk) && is.numeric(rk)) {
        l_cols[[k]] <- as.double(lk)
        r_cols[[k]] <- as.double(rk)
      } else {
        l_cols[[k]] <- as.character(lk)
        r_cols[[k]] <- as.character(rk)
      }
    }
  }
  list(l = l_cols, r = r_cols)
}

.wbp_same_key_vecs <- function(l_cols, r_cols, by_cols) {
  n_l <- length(l_cols[[by_cols[[1L]]]])
  n_r <- length(r_cols[[by_cols[[1L]]]])
  if (n_l != n_r) {
    return(FALSE)
  }
  for (k in by_cols) {
    if (!identical(l_cols[[k]], r_cols[[k]])) {
      return(FALSE)
    }
  }
  TRUE
}

.wbp_inner_join_many <- function(tables, by_cols) {
  if (length(tables) == 1L) {
    return(tibble::as_tibble(tables[[1L]]))
  }
  acc <- tables[[1L]]
  acc_uniq <- NULL
  for (i in seq.int(2L, length(tables))) {
    res <- .wbp_inner_join_step(acc, tables[[i]], by_cols, acc_uniq)
    acc <- res$data
    acc_uniq <- res$unique
  }
  acc
}

.wbp_inner_join_dt <- function(lhs, rhs, by_cols) {
  .wbp_inner_join_step(lhs, rhs, by_cols, acc_uniq = NULL)$data
}

.wbp_inner_join_step <- function(lhs, rhs, by_cols, acc_uniq = NULL) {
  val_cols <- setdiff(names(rhs), by_cols)
  if (any(val_cols %in% names(lhs))) {
    out <- dplyr::inner_join(lhs, rhs, by = by_cols)
    return(list(data = out, unique = FALSE))
  }
  n_l <- nrow(lhs)
  n_r <- nrow(rhs)
  l_cols <- as.list(lhs)
  r_cols <- as.list(rhs)
  aligned <- .wbp_align_keys(l_cols, r_cols, by_cols)
  l_cols <- aligned$l
  r_cols <- aligned$r

  if (n_l == 0L || n_r == 0L) {
    out <- lapply(l_cols, function(v) v[0L])
    for (vc in val_cols) {
      out[[vc]] <- r_cols[[vc]][0L]
    }
    return(list(data = tibble::new_tibble(out, nrow = 0L), unique = TRUE))
  }

  if (.wbp_same_key_vecs(l_cols, r_cols, by_cols)) {
    if (is.null(acc_uniq)) {
      acc_uniq <- .wbp_keys_unique(lhs, by_cols)
    }
    if (isTRUE(acc_uniq)) {
      for (vc in val_cols) {
        l_cols[[vc]] <- r_cols[[vc]]
      }
      return(list(data = tibble::new_tibble(l_cols, nrow = n_l), unique = TRUE))
    }
  }

  rhs_dt <- data.table::setDT(
    stats::setNames(
      c(lapply(by_cols, function(k) r_cols[[k]]), list(seq_len(n_r))),
      c(by_cols, ".wbp_ri")
    )
  )
  lhs_dt <- data.table::setDT(
    stats::setNames(
      c(lapply(by_cols, function(k) l_cols[[k]]), list(seq_len(n_l))),
      c(by_cols, ".wbp_li")
    )
  )
  m <- rhs_dt[lhs_dt, on = by_cols, nomatch = NULL, allow.cartesian = TRUE]
  li <- m[[".wbp_li"]]
  ri <- m[[".wbp_ri"]]
  if (length(li) == n_l && identical(li, seq_len(n_l))) {
    for (vc in val_cols) {
      l_cols[[vc]] <- r_cols[[vc]][ri]
    }
    return(list(
      data = tibble::new_tibble(l_cols, nrow = n_l),
      unique = acc_uniq
    ))
  }
  out <- lapply(l_cols, `[`, li)
  for (vc in val_cols) {
    out[[vc]] <- r_cols[[vc]][ri]
  }
  list(data = tibble::new_tibble(out, nrow = length(li)), unique = NULL)
}

.wbp_left_join_dt <- function(lhs, rhs, by_cols) {
  val_cols <- setdiff(names(rhs), by_cols)
  if (any(val_cols %in% names(lhs))) {
    return(dplyr::left_join(lhs, rhs, by = by_cols))
  }
  n_l <- nrow(lhs)
  n_r <- nrow(rhs)
  l_cols <- as.list(lhs)
  r_cols <- as.list(rhs)
  aligned <- .wbp_align_keys(l_cols, r_cols, by_cols)
  l_cols <- aligned$l
  r_cols <- aligned$r

  if (n_l == 0L) {
    for (vc in val_cols) {
      l_cols[[vc]] <- r_cols[[vc]][0L]
    }
    return(tibble::new_tibble(l_cols, nrow = 0L))
  }
  if (n_r == 0L) {
    na_idx <- rep(NA_integer_, n_l)
    for (vc in val_cols) {
      l_cols[[vc]] <- r_cols[[vc]][na_idx]
    }
    return(tibble::new_tibble(l_cols, nrow = n_l))
  }

  if (
    .wbp_same_key_vecs(l_cols, r_cols, by_cols) &&
      .wbp_keys_unique(rhs, by_cols)
  ) {
    for (vc in val_cols) {
      l_cols[[vc]] <- r_cols[[vc]]
    }
    return(tibble::new_tibble(l_cols, nrow = n_l))
  }

  rhs_dt <- data.table::setDT(
    stats::setNames(
      c(lapply(by_cols, function(k) r_cols[[k]]), list(seq_len(n_r))),
      c(by_cols, ".wbp_ri")
    )
  )
  lhs_dt <- data.table::setDT(
    stats::setNames(
      c(lapply(by_cols, function(k) l_cols[[k]]), list(seq_len(n_l))),
      c(by_cols, ".wbp_li")
    )
  )
  m <- rhs_dt[lhs_dt, on = by_cols, allow.cartesian = TRUE]
  li <- m[[".wbp_li"]]
  ri <- m[[".wbp_ri"]]
  if (length(li) == n_l && identical(li, seq_len(n_l))) {
    for (vc in val_cols) {
      l_cols[[vc]] <- r_cols[[vc]][ri]
    }
    return(tibble::new_tibble(l_cols, nrow = n_l))
  }
  out <- lapply(l_cols, `[`, li)
  for (vc in val_cols) {
    out[[vc]] <- r_cols[[vc]][ri]
  }
  tibble::new_tibble(out, nrow = length(li))
}

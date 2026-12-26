# Generalized LPJmL hydrology NetCDF reader.
#
# CONFIRMED LPJmL FACTS (run inspected; do not re-guess):
# - Gridded NetCDF lon[720] x lat[277] x time, 0.5 deg, monthly. The FIRST
#   year is read from each file's own time axis ("days since YYYY-M-D",
#   noleap) and never assumed: it was assumed to be 1901 until 2026-08-30,
#   which silently relabels every year of the 1750-2023 run by 151.
# - The LAST year is a property of the run, not of this reader, so it is read
#   from the file's own time dimension and never assumed. WHEP's runs end in
#   different years and sit side by side in one LPJmL_runs/ folder: the
#   5.9.7 grassland-livestock-fix run stops at 2009, the 5.9.7 and 6.1.1
#   1901-2023 runs carry 123 years (monthly time len 1476 = 123*12). The
#   current reference run is global_1901-2023_spinup_300_our_inputs_lpjml611
#   (LPJmL 6.1.1, the run the four LPJmL-derived pins came from, #558), whose
#   mprec.nc reports firstyear 1901, lastyear 2023, nyear 123.
#   Requesting a year the run does not have is caught by
#   .hydro_check_coverage() with the coverage it does have, instead of the
#   bare NetCDF "Start+count exceeds dimension bound" the raw read gave (#598).
# - The in-file variable name differs from the filename:
#     mseepage.nc holds var "seepage" (drainage, mm/month, 1 band)
#     mtransp.nc -> "transp", mevap.nc -> "evap", minterc.nc -> "interc"
#       (AET = transp + evap + interc; there is NO aet, NO pet, NO temperature
#       output)
#     mprec.nc -> "prec", mrain.nc -> "rain", mirrig.nc -> "irrig",
#       mrunoff.nc -> "runoff", mdischarge.nc -> "discharge"
#     mrunoff.nc is TOTAL runoff, and it already contains the seepage:
#       src/soil/infil_perc.c books SEEPAGE into the groundwater store
#       (ground_st, ground_st_am) and src/lpj/update_daily_cell.c adds that
#       store's outflow (gw_out_total) to drunoff before writing RUNOFF. On
#       the 6.1.1 run, runoff minus surface, lateral and snow runoff
#       correlates 0.97 with seepage cell by cell (2009, 2010; whep#1530).
#     mrunoff_surf.nc -> "runoff_surf" and mrunoff_lat.nc -> "runoff_lat"
#       (surface and lateral soil runoff, mm/month). Neither holds seepage,
#       TOPMODEL baseflow (rsub_top), snow runoff or the lateral-water
#       overflow, all of which mrunoff.nc does hold. Same names in 5.9.7 and
#       6.1.1.
#     mswc.nc -> "SWC" (4-D lon x lat x layer[6] x time, fractional saturation
#       0-1; layers at 200/500/1000/2000/3000/13000 mm).
#     cft_nir.nc -> "nir" (net irrigation requirement, mm/yr, per-CFT band
#       dimension; the blue-water net-demand BW_net analogue). NOT "mcft_nir.nc"
#       holding "cft_nir" monthly, as this map claimed until 2026-08: no WHEP
#       run has ever written that file. Checked every run under
#       LPJmL_runs/ (nine runs, 5.9.7 and 6.1.1 alike): all write cft_nir.nc,
#       var "nir", nstep 1, 32 bands. The wrong entry never surfaced because
#       nothing calls this variable yet (see the TODO in R/water_balance.R).
#     cft_consump_water_b.nc holds var "consump_water_b", and
#       cft_consump_water_g.nc holds "consump_water_g" (consumptive blue and
#       green water, mm/yr, per-CFT band). Inspected in a completed 6.1.1
#       run: these are ANNUAL outputs (nstep 1, timestep 1, units mm/yr), not
#       monthly, so their time axis is one step per year, not twelve.
# - The per-CFT cubes carry 32 bands, named in the file's NamePFT variable:
#   bands 1-16 rainfed, 17-32 irrigated, in the same crop order; "rainfed
#   grassland" is band 14 and "irrigated grassland" band 30. Select bands by
#   name (band_name) rather than by index, so a run configured with a different
#   band set fails loudly instead of silently charging the wrong crop.
# - Monthly time index for year y, month m = (y - first_year) * 12 + m; annual
#   variables index simply as y - first_year + 1.
# - Local dev run dir is read from Sys.getenv("WHEP_LPJML_RUN_DIR"); never
#   hardcode an absolute path in committed code.

#' Read an LPJmL hydrology variable into a tidy tibble.
#'
#' @description
#' Reads one monthly LPJmL hydrology output (drainage, evapotranspiration
#' components, precipitation, irrigation, runoff, discharge or soil water
#' content) from a finished run's NetCDF files and returns it in tidy long
#' form. The logical `var` name is mapped to the on-disk file and in-file
#' variable name, so callers need not know the LPJmL naming quirks. The
#' synthetic `"aet"` variable sums the three actual-evapotranspiration
#' components (transpiration, evaporation, interception).
#'
#' @param var Logical variable name, one of `"drainage"`, `"transp"`,
#'   `"evap"`, `"interc"`, `"aet"`, `"prec"`, `"rain"`, `"irrig"`, `"runoff"`
#'   (total runoff, which already contains the groundwater outflow the
#'   `"drainage"` seepage feeds), `"runoff_surf"` and `"runoff_lat"` (surface
#'   and lateral soil runoff, which do not),
#'   `"discharge"`, `"swc"`, `"pet"` (potential evapotranspiration),
#'   `"soiltemp1"` and `"soiltemp2"` (soil temperature by layer),
#'   `"stand_frac"` (per-CFT stand area fraction, from `cftfrac.nc`: the
#'   weight every other per-CFT cube needs before it can be summed to a
#'   cell),
#'   `"cft_nir"` (per-CFT net irrigation requirement), `"cft_airrig_month"`
#'   (per-CFT APPLIED irrigation by month) or the per-CFT
#'   consumptive-water cubes `"cft_consump_water_b"` (blue) and
#'   `"cft_consump_water_g"` (green). The per-CFT variables keep their `band`
#'   dimension, and carry `band_name` when the file names its bands.
#'
#'   `"pet"` and the two soil temperatures exist because the SOC drivers take
#'   both from CRU instead, mixing two models' quantities in one expression;
#'   see the note at `.hydro_var_map()`. Nothing consumes them yet.
#' @section Per-CFT cubes are per-STAND densities:
#' Every per-CFT variable is a density per square metre of ITS OWN CROP'S
#' STAND, not of the gridcell. Summing the bands therefore does NOT give a
#' cell total, and comparing that sum against a whole-cell cube overstates it
#' badly: on the 2026-09-01 run, `"cft_airrig_month"` summed raw across bands
#' is **122.8 times** `"irrig"` (from `mirrig.nc`) for July 2010. Weight each
#' band by its `cftfrac` stand fraction first and the same comparison closes
#' to **0.999**, and to 1.000-1.001 cell by cell on the most irrigated cells.
#'
#' So: multiply by the stand fraction before aggregating over bands, over
#' cells, or against anything crop-less. The reader returns the model's own
#' units and does not do this for you, because which weighting is wanted
#' depends on the question -- a per-hectare-of-crop intensity keeps the
#' per-stand value, a cell or catchment total does not.
#'
#' @section Rainfed rice carries applied water:
#' `"cft_airrig_month"` and `"cft_nir"` both book water on the *rainfed* rice
#' band -- 36% of the stand-weighted applied total at July 2010. That is
#' LPJmL's paddy management rather than a defect: flooded rice receives water
#' whether or not the stand is classed as irrigated. Filtering to bands whose
#' name starts with `"irrigated"` therefore drops real water.
#'
#' @param run_dir Path to the LPJmL run output directory. Defaults to
#'   `Sys.getenv("WHEP_LPJML_RUN_DIR")`. When neither is set, `"drainage"`
#'   is read from the `lpjml-seepage` pin (see *Pinned deep seepage*); every
#'   other variable needs a run.
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   keeps every year present in the file. A requested year the run does not
#'   have aborts, naming the coverage it does have: LPJmL runs ending in
#'   different years sit side by side in one folder, so the coverage is a
#'   property of `run_dir`, never an assumption of this reader.
#' @param first_year First calendar year of the run's monthly time axis.
#'   `NULL` (default) reads it from each file's own `time` axis. The
#'   last year is not an argument — it is read from the file's own time
#'   dimension.
#' @param monthly If `TRUE`, return one row per cell-month; if `FALSE`,
#'   aggregate the 12 months of each year per cell (flux variables summed,
#'   soil water content averaged). Immaterial for the annual per-CFT
#'   consumptive-water variables, which LPJmL writes one step per year: they
#'   carry no `month` column either way, and aggregating them groups rows that
#'   are already one per cell-year-band.
#' @param agg Annual aggregation for `monthly = FALSE`, `"sum"` (flux default)
#'   or `"mean"` (soil-water default).
#' @param partial_year What to do when `monthly = FALSE` and a cell-year does
#'   not carry all twelve months, so that aggregating it would silently return
#'   a total over eleven. `"abort"` (default) refuses, naming the absent
#'   cell-months; `"warn"` returns the short aggregate anyway; `"drop"` removes
#'   the incomplete cell-years and reports how many went, so the year is
#'   *absent* rather than wrong. Immaterial for the annual per-CFT variables,
#'   which carry no `month`. See *Partial years* below.
#' @param data Optional pre-read tibble (`lon`, `lat`, `year`, `month`,
#'   `value`, plus `layer` for `"swc"` or `band` for `"cft_nir"`) used in
#'   place of reading NetCDF, for testing.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @section Partial years:
#' An LPJmL monthly output grows one time step at a time, so a run that was
#' interrupted, or is still writing, leaves a final year with fewer than twelve
#' steps. Aggregating that year sums **eleven** months and says nothing: no
#' value is `NA`, the row count is unchanged (one row per cell-year either
#' way), and every downstream total and identity goes on balancing over the
#' eleven. Reproduced on a real 24-month run truncated to 23 with
#' `ncks -d time,0,22`: the second year's summed deep seepage fell 3.05% over
#' 500 land cells (98,478 to 95,477 mm), with an identical 3,392-row output and
#' no `NA` in any land cell (whep#1073).
#'
#' The refusal lives here, at the reader, because this is where the absence is
#' created; once the short annual total is downstream it is indistinguishable
#' from a measurement. `years = ` was already safe -- the coverage check counts
#' only whole years, so requesting a partial one aborts -- and `partial_year`
#' closes the `years = NULL` whole-file read that it does not cover.
#'
#' @section Pinned deep seepage:
#' `"drainage"` (LPJmL deep seepage, `mseepage.nc`) is the one variable that
#' does not need a local run. Without `run_dir` or `WHEP_LPJML_RUN_DIR` it is
#' read from the `lpjml-seepage` pin: annual seepage (mm per year, the twelve
#' monthly values summed, as `monthly = FALSE` does from a run) per land cell
#' and year, 1850-2023, built from WHEP's reference LPJmL 6.1.1 run by
#' `.hydro_seepage_layer()`, so the pinned and run-derived values are the same
#' numbers. The pin's rows carry the run's `lpjml_version`, `lpjml_git_hash`
#' and `lpjml_run`; the reader returns the same columns as from a run. The pin
#' is annual, so `monthly = TRUE` (and `agg = "mean"`) still needs a run.
#'
#' Seepage is a whole-cell quantity: LPJmL has no per-crop or per-water-regime
#' seepage, so the irrigated and rainfed land of a cell share one value. Join
#' it on `lon`, `lat` and `year`.
#'
#' @return A tibble with columns `lon`, `lat`, `year`, `value` (plus `month`
#'   for the monthly variables when `monthly = TRUE`, `layer` for `"swc"`, and
#'   `band` plus `band_name` for the per-CFT variables). The annual per-CFT
#'   consumptive-water variables never carry `month`.
#' @export
#' @examples
#' read_lpjml_hydrology(example = TRUE)
read_lpjml_hydrology <- function(
  var = c(
    "drainage",
    "transp",
    "evap",
    "interc",
    "aet",
    "prec",
    "rain",
    "irrig",
    "runoff",
    "runoff_surf",
    "runoff_lat",
    "discharge",
    "swc",
    "pet",
    "soiltemp1",
    "soiltemp2",
    "stand_frac",
    "cft_nir",
    "cft_airrig_month",
    "cft_consump_water_b",
    "cft_consump_water_g"
  ),
  run_dir = NULL,
  years = NULL,
  first_year = NULL,
  monthly = TRUE,
  agg = c("sum", "mean"),
  partial_year = c("abort", "warn", "drop"),
  data = NULL,
  example = FALSE
) {
  if (example) {
    return(.example_lpjml_hydrology())
  }
  var <- rlang::arg_match(var)
  agg <- if (var == "swc" && missing(agg)) "mean" else rlang::arg_match(agg)
  partial_year <- rlang::arg_match(partial_year)
  if (is.null(data) && .hydro_reads_seepage_pin(var, run_dir)) {
    return(.hydro_read_seepage_pin(years, monthly, agg))
  }
  long <- if (!is.null(data)) {
    .hydro_prepare_data(data)
  } else {
    .read_hydro_cube(var, .resolve_run_dir(run_dir), first_year, years)
  }
  long <- .hydro_name_band(long, var)
  .hydro_check_band_spread(long, var)
  long <- .filter_years_if_present(long, years)
  if (monthly) {
    return(long)
  }
  .hydro_annual_pipeline(long, var, agg, partial_year)
}

# `pet` and `soiltemp1`/`soiltemp2` are here because the SOC drivers have been
# taking both from CRU instead, and both are inconsistent with the LPJmL water
# and carbon beside them:
#
#   PET  CRU ships a Penman-Monteith PET at FIXED stomatal resistance, so it
#        carries no CO2 response, while the precipitation it is differenced
#        against comes from a CO2-aware LPJmL run. Over the historical period
#        that is an inconsistency of order 3-5% in the RothC/HSOC moisture
#        term. R/water_balance.R:459 recorded this as "pet placeholder (no
#        LPJmL PET)", which was true of an earlier delivery and is not now.
#
#   soil A soil decomposition modifier driven by AIR temperature is a choice
#        made when nothing else was available. Soil temperature damps and lags
#        the air signal, most in the cold and snow-covered cells where the
#        modifier collapses toward zero and the equilibrium diverges (#365).
#
# Reading them does not by itself change any published number: nothing
# consumes them yet, and the pinned driver path cannot until the pin carries
# them. Wiring them in is a science decision and is deliberately separate.
# Logical name -> (file, in-file variable, time steps per year) for each LPJmL
# `cft_airrig_month` is the only cube that is BOTH monthly and per-CFT, and it
# is why whep#916 was filed. Before it, applied irrigation was available either
# monthly with no crop dimension (`irrig`, from mirrig.nc) or per crop with no
# month (`cft_airrig`, `cft_nir`), so the water a crop received could not be
# placed on that crop at the time it received it -- which a per-crop water
# footprint needs, and which the soil-moisture term needs to charge irrigation
# to the months the crop was actually in the ground. First written 2026-08-27;
# its in-file variable is `irrig`, the same name mirrig.nc uses for the
# crop-less monthly cube.
#
# hydrology output. `steps_per_year` is 12 for the monthly outputs and 1 for the
# annual per-CFT consumptive-water cubes (see the header facts).
.hydro_var_map <- function() {
  tibble::tribble(
    ~var, ~file, ~netcdf_var, ~steps_per_year,
    "drainage", "mseepage.nc", "seepage", 12L,
    "transp", "mtransp.nc", "transp", 12L,
    "evap", "mevap.nc", "evap", 12L,
    "interc", "minterc.nc", "interc", 12L,
    "prec", "mprec.nc", "prec", 12L,
    "rain", "mrain.nc", "rain", 12L,
    "irrig", "mirrig.nc", "irrig", 12L,
    "runoff", "mrunoff.nc", "runoff", 12L,
    "runoff_surf", "mrunoff_surf.nc", "runoff_surf", 12L,
    "runoff_lat", "mrunoff_lat.nc", "runoff_lat", 12L,
    "discharge", "mdischarge.nc", "discharge", 12L,
    "swc", "mswc.nc", "SWC", 12L,
    "pet", "pet.nc", "PET", 12L,
    "soiltemp1", "soiltemp1.nc", "soiltemp1", 12L,
    "soiltemp2", "soiltemp2.nc", "soiltemp2", 12L,
    "stand_frac", "cftfrac.nc", "CFTfrac", 1L,
    "cft_airrig_month", "cft_airrig_month.nc", "irrig", 12L,
    "cft_nir", "cft_nir.nc", "nir", 1L,
    "cft_consump_water_b", "cft_consump_water_b.nc", "consump_water_b", 1L,
    "cft_consump_water_g", "cft_consump_water_g.nc", "consump_water_g", 1L
  )
}

# The logical variables whose third dimension is a per-CFT band rather than a
# soil layer.
.hydro_band_vars <- function() {
  c(
    "stand_frac",
    "cft_nir",
    "cft_airrig_month",
    "cft_consump_water_b",
    "cft_consump_water_g"
  )
}

# Time steps per year for a logical variable; 12 (monthly) unless mapped
# otherwise. The synthetic "aet" is built from monthly components.
.hydro_steps_per_year <- function(var) {
  if (var == "aet") {
    return(12L)
  }
  spec <- .hydro_var_map()
  spec$steps_per_year[[match(var, spec$var)]]
}

# LPJmL 6.x renames some output variables to their CF short names, so the name
# a file actually carries depends on the model version that wrote it. Known
# renames, keyed by the 5.x name this package's map records: in `mprec.nc`, the
# variable 5.x calls `prec` is named `pr` in 6.x.
#
# Only `prec` is affected among the variables read here; the other nine are
# byte-identical in name between 5.9.7 and 6.1.1, verified against completed
# runs of both.
.hydro_var_aliases <- function() {
  list(
    prec = "pr",
    nir = "cft_nir",
    consump_water_b = "cft_consump_water_b",
    consump_water_g = "cft_consump_water_g"
  )
}

# The in-file name for a mapped variable, tolerating the 6.x renames.
#
# Resolved per file rather than per version because there is no version stamp to
# branch on: a run directory is just NetCDF files, and both versions' output can
# sit side by side on one machine. Checking what the file contains works for
# either without asking the caller which model wrote it.
#
# An unresolvable name lists what the file does contain, so the next rename
# costs one run to diagnose rather than a hunt -- the failure it replaces was
# `argument is of length zero` from `nc$var[[netcdf_var]]$ndims`, which names
# neither the variable nor the file.
.hydro_resolve_var <- function(nc, netcdf_var, path) {
  present <- names(nc$var)
  if (netcdf_var %in% present) {
    return(netcdf_var)
  }
  alias <- intersect(.hydro_var_aliases()[[netcdf_var]], present)
  if (length(alias) > 0L) {
    return(alias[[1L]])
  }
  cli::cli_abort(c(
    "Variable {.field {netcdf_var}} not found in {.file {path}}.",
    i = "The file contains: {.field {present}}.",
    i = "If LPJmL renamed it, add the new name to {.fun .hydro_var_aliases}."
  ))
}

# -- Pinned deep seepage (whep#1528) -------------------------------------------
#
# Deep seepage is the leaching driver (`drainage_mm`) of the nitrogen balance's
# Meisinger method and the drainage term of build_water_balance(). It is
# WHEP-derived from WHEP's own LPJmL run, so by the package's data-source rule
# it is a pin: `lpjml-seepage`, built by the whep_inputs project's
# regenerate_whep_lpjml_pins() from the same run as the other LPJmL crop pins
# (global_1750-2023_spinup_300_our_inputs_lpjml611_preindustrial_v2, LPJmL
# 6.1.1, git e6e6c42b). A run directory, when given or set, always wins: the
# pin is read only when there is no run, never swapped in for a named one.

.hydro_seepage_alias <- function() {
  "lpjml-seepage"
}

.hydro_seepage_vintage_cols <- function() {
  c("lpjml_version", "lpjml_git_hash", "lpjml_run")
}

# TRUE when "drainage" has no run to read and must come from the pin.
.hydro_reads_seepage_pin <- function(var, run_dir) {
  var == "drainage" &&
    is.null(run_dir) &&
    is.null(.resolve_whep_path(NULL, "WHEP_LPJML_RUN_DIR", required = FALSE))
}

# The pinned annual seepage, in the reader's annual output shape.
.hydro_read_seepage_pin <- function(years, monthly, agg) {
  alias <- .hydro_seepage_alias()
  if (monthly || agg != "sum") {
    cli::cli_abort(
      c(
        "The pinned deep seepage ({.val {alias}}) is an
         annual sum.",
        i = "Use {.code monthly = FALSE} with the default {.code agg = \"sum\"},
             or pass {.arg run_dir} (or set {.envvar WHEP_LPJML_RUN_DIR}) for
             monthly values."
      ),
      class = "whep_lpjml_seepage_pin_annual"
    )
  }
  raw_pin <- .read_lpjml_pin(alias, years = years)
  pin <- tibble::new_tibble(as.list(raw_pin), nrow = nrow(raw_pin)) |>
    whep_carry_access(raw_pin)
  .check_columns(
    pin,
    c("lon", "lat", "year", "seepage_mm", .hydro_seepage_vintage_cols()),
    alias
  )
  .hydro_check_pin_coverage(pin, years)
  check_inputs_supplied(pin, "seepage_mm")
  pin |>
    .filter_years_if_present(years) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      year = as.integer(.data$year),
      value = .data$seepage_mm
    )
}

# A requested year the pin does not carry would otherwise vanish from the
# result without a word, so it aborts naming the missing years, as
# .hydro_check_coverage() does for a run.
.hydro_check_pin_coverage <- function(pin, years) {
  outside <- setdiff(as.integer(years), unique(as.integer(pin$year)))
  if (length(outside) == 0L) {
    return(invisible(NULL))
  }
  alias <- .hydro_seepage_alias()
  cli::cli_abort(
    c(
      "{cli::qty(length(outside))}{length(outside)} requested year{?s} outside
       the pinned deep seepage's coverage.",
      i = "{.val {alias}} has no rows for {.val {outside}}. It starts in 1850,
           where WHEP's series start.",
      i = "Pass {.arg run_dir} (or set {.envvar WHEP_LPJML_RUN_DIR}) to read
           a run that covers them."
    ),
    class = "whep_lpjml_seepage_pin_coverage"
  )
}

# The pin seam: the `lpjml-seepage` artifact built from one finished run.
# Annual deep seepage per land cell and year (mm/yr, the reader's own annual
# sum, refusing partial years), plus the run's vintage from mseepage.nc's
# global attributes. whep_inputs calls this, so the pinned and run-derived
# values cannot drift apart. Built a year at a time by the caller: a year of
# the monthly cube is 2.4e6 cell-months.
.hydro_seepage_layer <- function(run_dir, years = NULL) {
  vintage <- .hydro_run_vintage(run_dir, "mseepage.nc")
  read_lpjml_hydrology(
    "drainage",
    run_dir = run_dir,
    years = years,
    monthly = FALSE
  ) |>
    dplyr::filter(is.finite(.data$value)) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      year = as.integer(.data$year),
      seepage_mm = .data$value,
      lpjml_version = vintage$lpjml_version,
      lpjml_git_hash = vintage$lpjml_git_hash,
      lpjml_run = vintage$lpjml_run
    )
}

# The run's vintage from mseepage.nc's global attributes, with the helpers the
# irrigation-depth pin stamps its rows with (R/lpjml_irrig_depth.R), so both
# pins name a run the same way. A file with no `source` attribute is refused.
.hydro_run_vintage <- function(run_dir, file) {
  attrs <- .lid_file_attrs(file.path(run_dir, file))
  tibble::tibble(
    lpjml_version = attrs$source,
    lpjml_git_hash = attrs$GIT_hash,
    lpjml_run = .lid_run_label(run_dir, attrs$history)
  )
}

# Resolve the run directory from the argument, else the environment variable.
.resolve_run_dir <- function(run_dir) {
  # Only "drainage" has a pin (`lpjml-seepage`, read before this is
  # reached); every other variable needs the run itself.
  .resolve_whep_path(
    run_dir,
    "WHEP_LPJML_RUN_DIR",
    label = "LPJmL run directory",
    arg = "run_dir"
  )
}

# The calendar year of a file's first time step, taken from the file itself.
#
# Every LPJmL output stamps its time axis as "days since YYYY-M-D" on a noleap
# calendar, so a run's start year is a property of the artifact and never has
# to be assumed. It used to be assumed, and the assumption was 1901 -- which
# silently relabels every year of the 1750-2023 run by 151, with no error and
# no visible symptom downstream. Returns NULL when the units carry no
# reference date, so the caller can say so rather than guess.
.lpjml_first_year <- function(nc) {
  units <- nc$dim$time$units %||% ""
  ref <- stringr::str_match(units, "since\\s+(\\d{3,4})-")[, 2]
  vals <- nc$dim$time$vals
  if (is.na(ref) || length(vals) == 0L || !is.finite(vals[1])) {
    return(NULL)
  }
  as.integer(ref) + as.integer(floor(vals[1] / 365))
}

# An explicit `first_year` always wins; otherwise the file is asked. A file
# that cannot answer aborts rather than falling back to a year that happens
# to be right for one run and wrong by 151 for another.
.lpjml_resolve_first_year <- function(nc, first_year, what = "this file") {
  if (!is.null(first_year)) {
    return(as.integer(first_year))
  }
  derived <- .lpjml_first_year(nc)
  if (is.null(derived)) {
    cli::cli_abort(c(
      "Cannot tell which year {what} starts in.",
      i = "Its {.field time} axis carries no {.val since YYYY-} reference.",
      i = "Pass {.arg first_year} explicitly."
    ))
  }
  derived
}

# Refuse a per-CFT cube whose values all sit on ONE band.
#
# `cft_airrig_month` as written on 2026-08-27 does exactly that: every crop's
# applied irrigation is accumulated into band 29, `irrigated others`, in every
# month of every year. It is provably wrong rather than merely surprising --
# `cft_nir` from the same run splits across 14 of 32 bands and `cftfrac` gives
# 13 irrigated bands real area, so the crops exist and are irrigated -- and the
# single band carries 3.3 times the crop-less `mirrig` total for the same
# month, which is what summing every crop into one slot looks like.
#
# This aborts rather than warns because the whole point of a per-CFT cube is
# the split: a footprint or a moisture term built on it would charge every
# crop's water to one crop, and nothing downstream could detect that.
.hydro_check_band_spread <- function(long, var) {
  if (!var %in% .hydro_band_vars() || !rlang::has_name(long, "band")) {
    return(invisible(long))
  }
  val <- long$value
  live_mask <- is.finite(val) & val > 0
  bands <- unique(long$band[live_mask])
  if (length(bands) != 1L || length(unique(long$band)) < 2L) {
    return(invisible(long))
  }
  name <- if (rlang::has_name(long, "band_name")) {
    unique(long$band_name[live_mask])[[1L]]
  } else {
    NA_character_
  }
  cli::cli_abort(c(
    "{.val {var}} puts every value on a single band, {.val {name}}.",
    x = "A per-crop cube whose water is all on one crop is not per-crop.",
    i = "Known defect in the 2026-08-27 run: compare {.val cft_nir}, which
         splits across 14 of 32 bands on the same run.",
    i = "Do not work around this by summing over bands; the split is the
         quantity. The run has to be redone (whep#916)."
  ))
}

# Read one logical hydrology variable into a long tibble. The synthetic "aet"
# sums its three actual-evapotranspiration components per cell-month. `years`
# (when supplied) is forwarded so only the covering NetCDF time slice is read
# (see .read_hydro_one()).
.read_hydro_cube <- function(var, run_dir, first_year, years = NULL) {
  rlang::check_installed("ncdf4")
  if (var == "aet") {
    return(.read_aet_cube(run_dir, first_year, years))
  }
  spec <- .hydro_var_map()[.hydro_var_map()$var == var, ]
  .read_hydro_one(
    file.path(run_dir, spec$file),
    spec$netcdf_var,
    first_year,
    years,
    spec$steps_per_year
  )
}

# Sum transpiration + evaporation + interception into actual evapotranspiration.
.read_aet_cube <- function(run_dir, first_year, years = NULL) {
  components <- c("transp", "evap", "interc")
  spec <- .hydro_var_map()
  parts <- purrr::map(components, function(component) {
    row <- spec[spec$var == component, ]
    .read_hydro_one(
      file.path(run_dir, row$file),
      row$netcdf_var,
      first_year,
      years,
      row$steps_per_year
    )
  })
  dt <- data.table::rbindlist(parts)
  agg <- dt[, .(value = sum(value)), by = .(lon, lat, year, month)]
  tibble::new_tibble(as.list(agg), nrow = nrow(agg))
}

# Read a single LPJmL monthly NetCDF (3-D, or 4-D for soil water content) into
# a long tibble: lon, lat, year, month, value (plus layer when 4-D).
#
# When `years` is supplied, only the contiguous NetCDF time slice covering
# min(years):max(years) is fetched via ncvar_get(start=, count=), instead of
# reading the entire (multi-decade, potentially 4-D) cube into memory. This is
# a partial optimization for the common single-year/contiguous-range case: a
# non-contiguous `years` vector (e.g. c(1920, 1950)) still over-fetches the
# full 1920:1950 range at the NetCDF level, and .filter_years_if_present()
# (called by the caller after this returns) narrows it down to the exact
# requested years as a post-hoc safety net -- a deliberate, acceptable scope
# boundary, not a full general solution.
.read_hydro_one <- function(
  path,
  netcdf_var,
  first_year,
  years = NULL,
  steps_per_year = 12L
) {
  if (!file.exists(path)) {
    cli::cli_abort("LPJmL hydrology file not found: {.file {path}}.")
  }
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  netcdf_var <- .hydro_resolve_var(nc, netcdf_var, path)
  first_year <- .lpjml_resolve_first_year(nc, first_year, basename(path))
  .hydro_check_coverage(nc, first_year, years, path, steps_per_year)
  .check_lpjml_axes(nc, netcdf_var)
  if (!is.null(years) && length(years) == 0L) {
    return(.hydro_empty_long(nc, netcdf_var, steps_per_year))
  }
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  slice <- .hydro_time_slice(
    nc,
    netcdf_var,
    first_year,
    years,
    steps_per_year
  )
  # collapse_degen = FALSE keeps length-1 dimensions. Without it, slicing a
  # single year out of an annual per-CFT cube drops the time axis, leaving a
  # 3-D slab whose band dimension the decoder would read as time -- silently
  # scrambling crop bands into years. Monthly cubes never hit this (a one-year
  # slice is still 12 steps), which is why it only surfaced with annual data.
  slab <- if (is.null(slice)) {
    ncdf4::ncvar_get(nc, netcdf_var, collapse_degen = FALSE)
  } else {
    ncdf4::ncvar_get(
      nc,
      netcdf_var,
      start = slice$start,
      count = slice$count,
      collapse_degen = FALSE
    )
  }
  n_time <- if (is.null(slice)) nc$dim[["time"]]$len else slice$n_steps
  slab_first_year <- if (is.null(slice)) first_year else slice$slab_first_year
  dt <- .hydro_slab_to_long(
    slab,
    lon,
    lat,
    n_time,
    slab_first_year,
    steps_per_year
  )
  out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
  .hydro_attach_band_names(out, nc)
}

# Attach the file's own band names to a per-CFT cube, so callers select a band
# by name ("rainfed grassland") instead of by a positional index that a
# differently configured run would silently redefine. Runs here at the raw
# decoder's `layer` name, before .hydro_name_band() renames it to `band`.
# Files without the NamePFT variable (every non-CFT output, soil water content
# included) pass through unchanged.
.hydro_attach_band_names <- function(long, nc) {
  if (!rlang::has_name(long, "layer") || !("NamePFT" %in% names(nc$var))) {
    return(long)
  }
  names_pft <- as.character(ncdf4::ncvar_get(nc, "NamePFT"))
  long$band_name <- names_pft[long$layer]
  long
}

# Abort unless every requested year lies on the file's own time axis.
#
# The run's last year is a property of the run, not of the reader, and WHEP's
# LPJmL runs end in 2009, 2018 and 2023 side by side in one folder, selected by
# whichever path WHEP_LPJML_RUN_DIR happens to hold. Without this check an
# out-of-coverage year reaches ncdf4 as an out-of-bounds start=/count= and
# fails as "NetCDF: Start+count exceeds dimension bound", naming neither the
# run, the coverage it does have, nor the years at fault (#598). Reading the
# span from the time dimension is also why no `lastyear` constant lives in this
# file: there is nothing to go stale.
.hydro_check_coverage <- function(
  nc,
  first_year,
  years,
  path,
  steps_per_year = 12L
) {
  if (is.null(years)) {
    return(invisible(NULL))
  }
  n_steps <- nc$dim[["time"]]$len
  available <- first_year + seq_len(n_steps %/% steps_per_year) - 1L
  outside <- setdiff(as.integer(years), available)
  if (length(outside) == 0L) {
    return(invisible(NULL))
  }
  span <- if (length(available) == 0L) {
    "no complete years"
  } else {
    paste0(min(available), "-", max(available))
  }
  cli::cli_abort(c(
    "{length(outside)} requested year{?s} outside the run's coverage.",
    i = "{.file {basename(path)}} covers {span} ({n_steps} time steps at
         {steps_per_year} per year from {.val {first_year}}).",
    i = "Outside: {.val {outside}}.",
    i = "Check {.arg first_year} and which LPJmL run {.arg run_dir} (or
         {.envvar WHEP_LPJML_RUN_DIR}) points at."
  ))
}

# Compute the ncvar_get() start=/count= slice covering min(years):max(years),
# plus the adjusted "first year" of the resulting slab (needed so
# .hydro_slab_to_long() decodes year/month correctly for a slab that no
# longer starts at the file's own first_year). Returns NULL when years is
# NULL (caller then falls back to the full, unsliced read).
.hydro_time_slice <- function(
  nc,
  netcdf_var,
  first_year,
  years,
  steps_per_year = 12L
) {
  if (is.null(years)) {
    return(NULL)
  }
  slab_first_year <- min(years)
  last_year <- max(years)
  time_start <- (slab_first_year - first_year) * steps_per_year + 1L
  n_steps <- (last_year - slab_first_year + 1L) * steps_per_year
  ndims <- nc$var[[netcdf_var]]$ndims
  if (ndims == 4L) {
    start <- c(1, 1, 1, time_start)
    count <- c(-1, -1, -1, n_steps)
  } else {
    start <- c(1, 1, time_start)
    count <- c(-1, -1, n_steps)
  }
  list(
    start = start,
    count = count,
    n_steps = n_steps,
    slab_first_year = slab_first_year
  )
}

# Reshape a (lon, lat, [layer,] time) array into a long data.table with the
# time axis decomposed into calendar year and, for monthly cubes, month.
# Annual cubes (steps_per_year = 1) carry one step per year and so get no
# month column: there is no month to report, and inventing one would let a
# caller sum twelve copies of an annual mm/yr value.
.hydro_slab_to_long <- function(
  slab,
  lon,
  lat,
  n_time,
  first_year,
  steps_per_year = 12L
) {
  has_layer <- length(dim(slab)) == 4L
  n_layer <- if (has_layer) as.integer(dim(slab)[[3L]]) else 1L
  n_lon <- length(lon)
  n_lat <- length(lat)
  n_cell <- n_lon * n_lat
  n_slices <- n_layer * as.integer(n_time)
  land_idx <- which(.hydro_land_cells(slab))
  n_land <- length(land_idx)
  n_out <- n_land * n_slices

  land_lon <- lon[((land_idx - 1L) %% n_lon) + 1L]
  land_lat <- lat[((land_idx - 1L) %/% n_lon) + 1L]
  if (n_land == 0L || n_slices == 0L) {
    val <- vector(typeof(slab), 0L)
  } else if (n_land == n_cell) {
    val <- as.vector(slab)
  } else {
    val <- vector(typeof(slab), n_out)
    pos <- seq_len(n_land)
    for (k in seq_len(n_slices)) {
      src_off <- as.numeric(k - 1L) * n_cell
      dst_off <- (k - 1L) * n_land
      val[dst_off + pos] <- slab[src_off + land_idx]
    }
  }

  t_seq <- seq_len(n_time)
  yr_per_t <- first_year + (t_seq - 1L) %/% steps_per_year
  cols <- list(
    lon = rep.int(land_lon, n_slices),
    lat = rep.int(land_lat, n_slices),
    year = rep(yr_per_t, each = n_land * n_layer)
  )
  if (steps_per_year != 1L) {
    mo_per_t <- ((t_seq - 1L) %% steps_per_year) + 1L
    cols$month <- rep(mo_per_t, each = n_land * n_layer)
  }
  if (has_layer) {
    cols$layer <- rep.int(rep(seq_len(n_layer), each = n_land), n_time)
  }
  cols$value <- val
  data.table::setDT(cols)
}

# Which (lon, lat) cells hold any value. ncdf4 turns the file's
# missing_value/_FillValue (-1e32 in LPJmL output, which is *finite*) into NA,
# so a cell that is NA at every time step and layer is ocean or ice. Dropping
# them gives the same land-only cell population read_cru_climate() returns,
# instead of ~140k fill-valued ocean cells that downstream joins count as
# missing climate (#1305). Cells with only some NA steps are kept.
.hydro_land_cells <- function(slab) {
  d <- dim(slab)
  n_cell <- as.integer(d[[1L]] * d[[2L]])
  n_slices <- as.integer(length(slab) %/% n_cell)
  if (n_cell == 0L || n_slices == 0L) {
    return(logical(n_cell))
  }
  land <- !is.na(slab[seq_len(n_cell)])
  if (n_slices == 1L || all(land)) {
    return(land)
  }
  rem <- which(!land)
  for (k in seq.int(2L, n_slices)) {
    offset <- as.numeric(k - 1L) * n_cell
    found <- !is.na(slab[offset + rem])
    if (any(found)) {
      land[rem[found]] <- TRUE
      rem <- rem[!found]
      if (length(rem) == 0L) {
        break
      }
    }
  }
  land
}

# The generic 4-D decoder calls the third dimension `layer`, which is correct
# for SWC but not for the per-CFT cft_nir cube. Give that dimension its public
# `band` name before returning or aggregating; injected data already using
# `band` passes through unchanged.
.hydro_name_band <- function(long, var) {
  if (
    var %in%
      .hydro_band_vars() &&
      rlang::has_name(long, "layer") &&
      !rlang::has_name(long, "band")
  ) {
    nms <- names(long)
    nms[nms == "layer"] <- "band"
    names(long) <- nms
    return(long)
  }
  long
}

.hydro_prepare_data <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  .check_columns(data, c("lon", "lat", "year", "value"), "data")
  out <- tibble::new_tibble(as.list(data), nrow = nrow(data))
  whep_carry_access(out, data)
}

.hydro_empty_long <- function(nc, netcdf_var, steps_per_year) {
  cols <- list(
    lon = numeric(),
    lat = numeric(),
    year = integer()
  )
  if (steps_per_year != 1L) {
    cols$month <- integer()
  }
  if (nc$var[[netcdf_var]]$ndims == 4L) {
    cols$layer <- integer()
  }
  cols$value <- numeric()
  if (nc$var[[netcdf_var]]$ndims == 4L && ("NamePFT" %in% names(nc$var))) {
    cols$band_name <- character()
  }
  tibble::new_tibble(cols, nrow = 0L)
}

.hydro_empty_annual <- function(long, group_cols) {
  cols <- lapply(as.list(long)[c(group_cols, "value")], `[`, 0L)
  out <- tibble::new_tibble(cols, nrow = 0L)
  whep_carry_access(out, long)
}

.hydro_check_valid_months <- function(m) {
  if (!is.numeric(m)) {
    cli::cli_abort(
      "{.field month} must be numeric integer months 1..12.",
      class = "whep_lpjml_invalid_month"
    )
  }
  valid <- !is.na(m) & is.finite(m) & m >= 1 & m <= 12 & m == floor(m)
  if (!all(valid)) {
    n_bad <- sum(!valid)
    cli::cli_abort(
      c(
        "{n_bad} row{?s} ha{?s/ve} invalid or missing {.field month}
         value{?s}.",
        i = "{.field month} must hold integer values 1..12 before annual
             aggregation."
      ),
      class = "whep_lpjml_invalid_month"
    )
  }
  invisible(NULL)
}

# Fast completeness check against months 1..12 per group. Returns NULL when
# the tabulation lattice would exceed memory guard, signalling fallback to
# key_lattice_gaps().
.hydro_month_completeness <- function(long, by_cols) {
  n <- nrow(long)
  if (n == 0L) {
    return(list(complete = TRUE, gid = integer(), m_per_grp = integer()))
  }
  m <- long$month
  .hydro_check_valid_months(m)
  gid <- vctrs::vec_group_id(long[by_cols])
  n_grp <- max(gid)
  if (as.numeric(n_grp) * 12 > 5e7) {
    if (vctrs::vec_duplicate_any(long[c(by_cols, "month")])) {
      cli::cli_abort(
        c(
          "Duplicate cell-month keys found before annual aggregation.",
          i = "Each ({paste(by_cols, collapse = ', ')}, month) must appear at
               most once."
        ),
        class = "whep_lpjml_duplicate_month"
      )
    }
    return(NULL)
  }
  k <- (gid - 1L) * 12L + as.integer(m)
  counts <- tabulate(k, nbins = 12L * n_grp)
  if (any(counts > 1L)) {
    n_dup <- sum(counts > 1L)
    cli::cli_abort(
      c(
        "{n_dup} duplicate cell-month key{?s} found before annual aggregation.",
        i = "Each ({paste(by_cols, collapse = ', ')}, month) must appear at
             most once."
      ),
      class = "whep_lpjml_duplicate_month"
    )
  }
  present <- counts > 0L
  if (all(present)) {
    return(list(complete = TRUE, gid = gid, m_per_grp = rep.int(12L, n_grp)))
  }
  m_per_grp <- as.integer(colSums(matrix(present, nrow = 12L, ncol = n_grp)))
  list(complete = FALSE, gid = gid, m_per_grp = m_per_grp)
}

# Apply the `partial_year` policy before the annual aggregation below sums a
# cell-year that has fewer than twelve months in it.
#
# The check is against the calendar lattice 1..12 per (lon, lat, year) rather
# than against anything the rows themselves say, because the rows say nothing:
# an absent month is an absent ROW, not an NA, so no na.rm choice, no
# conservation identity and no row count can see it (whep#1073). Grouped on the
# third dimension too where there is one, since a layer or band is a separate
# series with its own twelve months.
#
# Skipped for the variables LPJmL writes one step per year, which have no
# calendar-month lattice to be short of: a real read of one carries no `month`
# column, and asserting 1..12 over an injected fixture that adds one would
# refuse a shape the variable never has on disk.
.hydro_resolve_partial_years <- function(long, var, partial_year) {
  monthly_var <- .hydro_steps_per_year(var) == 12L
  if (!monthly_var || !rlang::has_name(long, "month")) {
    return(long)
  }
  by_cols <- .hydro_annual_groups(long)
  if (identical(partial_year, "drop")) {
    return(.hydro_drop_partial_years(long, by_cols))
  }
  chk <- .hydro_month_completeness(long, by_cols)
  if (!is.null(chk) && isTRUE(chk$complete)) {
    return(long)
  }
  check_keys_complete(
    long,
    list(month = 1:12),
    .by = by_cols,
    action = if (identical(partial_year, "abort")) "abort" else "warn",
    details = c(
      i = "{.field {var}} is aggregated to annual totals, so a cell-year with
           fewer than twelve months returns a short sum that nothing
           downstream can tell from a complete one.",
      i = "An LPJmL monthly output grows one step at a time: an interrupted or
           still-running simulation leaves its last year partial.",
      i = "Pass {.code partial_year = \"drop\"} to aggregate only the complete
           cell-years, or {.code partial_year = \"warn\"} to accept the short
           sums."
    )
  )
}

# Drop the cell-years that cannot be summed, and say how many went. A silent
# drop would be the same defect wearing the opposite sign.
.hydro_drop_partial_years <- function(long, by_cols) {
  chk <- .hydro_month_completeness(long, by_cols)
  if (!is.null(chk)) {
    if (isTRUE(chk$complete)) {
      return(long)
    }
    inc_grp <- chk$m_per_grp < 12L
    n_inc <- sum(inc_grp)
    n_gaps <- sum(12L - chk$m_per_grp[inc_grp])
    cli::cli_inform(c(
      "!" = "Dropped {n_inc} incomplete cell-year{?s}
             ({n_gaps} absent cell-month{?s}) before annual aggregation.",
      i = "{.code partial_year = \"drop\"}: the year is absent rather than
           summed over fewer than twelve months."
    ))
    out <- vctrs::vec_slice(long, !inc_grp[chk$gid])
    return(whep_carry_access(out, long))
  }
  gaps <- key_lattice_gaps(long, list(month = 1:12), .by = by_cols)
  if (nrow(gaps) == 0L) {
    return(long)
  }
  incomplete <- dplyr::distinct(gaps[by_cols])
  cli::cli_inform(c(
    "!" = "Dropped {nrow(incomplete)} incomplete cell-year{?s}
           ({nrow(gaps)} absent cell-month{?s}) before annual aggregation.",
    i = "{.code partial_year = \"drop\"}: the year is absent rather than
         summed over fewer than twelve months."
  ))
  dplyr::anti_join(long, incomplete, by = by_cols)
}

# The cell-year grouping the annual aggregation reduces to, third dimension
# included: a layer or band is its own series and needs its own twelve months.
.hydro_annual_groups <- function(long) {
  c(
    "lon",
    "lat",
    "year",
    intersect(c("layer", "band", "band_name"), names(long))
  )
}

.hydro_annual_pipeline <- function(long, var, agg, partial_year) {
  monthly_var <- .hydro_steps_per_year(var) == 12L
  if (!monthly_var || !rlang::has_name(long, "month")) {
    return(.aggregate_hydro_annual(long, var, agg))
  }
  by_cols <- .hydro_annual_groups(long)
  if (nrow(long) == 0L) {
    return(.hydro_empty_annual(long, by_cols))
  }
  chk <- .hydro_month_completeness(long, by_cols)
  if (is.null(chk)) {
    long <- .hydro_resolve_partial_years(long, var, partial_year)
    return(.aggregate_hydro_annual(long, var, agg))
  }
  if (identical(partial_year, "drop")) {
    if (!isTRUE(chk$complete)) {
      inc_grp <- chk$m_per_grp < 12L
      n_inc <- sum(inc_grp)
      n_gaps <- sum(12L - chk$m_per_grp[inc_grp])
      cli::cli_inform(c(
        "!" = "Dropped {n_inc} incomplete cell-year{?s}
               ({n_gaps} absent cell-month{?s}) before annual aggregation.",
        i = "{.code partial_year = \"drop\"}: the year is absent rather than
             summed over fewer than twelve months."
      ))
      keep_rows <- !inc_grp[chk$gid]
      if (!any(keep_rows)) {
        return(.hydro_empty_annual(long, by_cols))
      }
      return(.hydro_agg_by_gid(
        long,
        by_cols,
        agg,
        gid = chk$gid[keep_rows],
        rows = which(keep_rows)
      ))
    }
    return(.hydro_agg_by_gid(long, by_cols, agg, gid = chk$gid, rows = NULL))
  }
  if (!isTRUE(chk$complete)) {
    check_keys_complete(
      long,
      list(month = 1:12),
      .by = by_cols,
      action = if (identical(partial_year, "abort")) "abort" else "warn",
      details = c(
        i = "{.field {var}} is aggregated to annual totals, so a cell-year with
             fewer than twelve months returns a short sum that nothing
             downstream can tell from a complete one.",
        i = "An LPJmL monthly output grows one step at a time: an interrupted or
             still-running simulation leaves its last year partial.",
        i = "Pass {.code partial_year = \"drop\"} to aggregate only the complete
             cell-years, or {.code partial_year = \"warn\"} to accept the short
             sums."
      )
    )
  }
  .hydro_agg_by_gid(long, by_cols, agg, gid = chk$gid, rows = NULL)
}

.hydro_agg_by_gid <- function(long, group_cols, agg, gid, rows) {
  vals <- if (is.null(rows)) long$value else long$value[rows]
  dt <- data.table::data.table(.gid = gid, value = vals)
  agg_dt <- if (agg == "mean") {
    dt[, lapply(.SD, mean), by = ".gid", .SDcols = "value"]
  } else {
    dt[, lapply(.SD, sum), by = ".gid", .SDcols = "value"]
  }
  first_local <- match(agg_dt$.gid, gid)
  first_orig <- if (is.null(rows)) first_local else rows[first_local]
  out_cols <- c(
    lapply(as.list(long)[group_cols], `[`, first_orig),
    list(value = agg_dt$value)
  )
  out <- tibble::new_tibble(out_cols, nrow = nrow(agg_dt))
  whep_carry_access(out, long)
}

# Aggregate the 12 monthly values of each year per cell and third-dimension
# member (`layer` for SWC, `band` for cft_nir): flux variables sum, soil water
# content means.
.aggregate_hydro_annual <- function(long, var, agg) {
  group_cols <- .hydro_annual_groups(long)
  if (nrow(long) == 0L) {
    return(.hydro_empty_annual(long, group_cols))
  }
  gid <- vctrs::vec_group_id(long[group_cols])
  .hydro_agg_by_gid(long, group_cols, agg, gid, rows = NULL)
}

# Toy fixture for the runnable example (one cell, two months of drainage).
.example_lpjml_hydrology <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~value,
    -179.75, 0.25, 1901L, 1L, 1.2,
    -179.75, 0.25, 1901L, 2L, 0.8
  )
}

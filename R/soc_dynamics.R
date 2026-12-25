# Soil-organic-carbon dynamics selector (Module B, Task B5). A single entry
# point that dispatches to one of the five SOC turnover models in
# R/soc_models.R, computing each model's native annual climate modifier from
# the climate drivers supplied in `data` (via the matching R/soc_climate.R
# function) when those drivers are present; otherwise an already-computed
# `data$climate_modifier` is honoured verbatim (e.g. a caller that derived the
# modifier itself, such as the carbon-balance equilibrium spin-up), falling
# back to a neutral 1 only when neither is present. The chosen model is
# recorded in a method_soc column.
#
# The five models have structurally different pool sets (HSOC fresh/humus/iom,
# RothC dpm/rpm/bio/hum/iom, ICBM y/o, AMG ca/cs, Century str/met/act/slw/pas),
# so each returns its own wide trajectory. The selector reshapes whichever one
# ran to a single long schema -- year, pool, stock_mgc_ha, soc_total,
# method_soc -- so that the model-specific part lives in the values of `pool`
# rather than in the column names. That is the only shape identical across all
# five: a wide selector output could only agree on `year` and `soc_total`, and a
# caller wanting pools would still have to branch on the model (#350). It also
# means the per-model runs of a sensitivity analysis stack with a plain
# dplyr::bind_rows() instead of producing a ragged frame of mutually exclusive
# pool columns.

#' Simulate soil organic carbon dynamics with a selectable model.
#'
#' @description
#' Run one of the five soil-organic-carbon turnover models (HSOC, RothC, ICBM,
#' AMG or Century) through a single interface. When climate drivers are present
#' in \code{data} (for example \code{temp_c}), the selected model's native
#' annual climate rate modifier is computed from the matching climate function
#' and passed in; otherwise the model runs with a neutral modifier of 1. The
#' chosen model is stamped into a \code{method_soc} column on the output.
#'
#' @param model SOC model to run: one of \code{"hsoc"}, \code{"rothc"},
#'   \code{"icbm"}, \code{"amg"}, \code{"century"} or \code{"lpjml"}.
#'   Defaults to the most detailed pool structure available, \code{"hsoc"}.
#' @param data Named list of model arguments. Always carries
#'   \code{initial_soc_mgc_ha}, \code{c_input_mgc_ha_yr} and \code{years};
#'   may also carry \code{clay_pct} and model-specific arguments (for example
#'   \code{c_input_type} and \code{init_mode} for AMG). Climate drivers, when
#'   present, are read from the same list to build the climate modifier
#'   (see \code{\link{soc_rate_modifier_rothc}} and siblings for the per-model
#'   driver names). If the drivers are absent but \code{data$climate_modifier}
#'   already holds a value, that value is used instead of recomputing it;
#'   only when neither is available does the model run with a neutral
#'   modifier of 1.
#' @param example If \code{TRUE}, return a small hardcoded example tibble
#'   instead of running the model.
#' @return A tibble in the same long schema for every model, one row per year
#'   and pool: \code{year}, \code{pool} (the running model's native pool name),
#'   \code{stock_mgc_ha} (that pool's stock), \code{soc_total} (the year's total
#'   over all pools, repeated on each pool row) and \code{method_soc} (the
#'   model that ran). Long rather than wide because the five models have
#'   different pool sets, so only a long shape can carry the pool detail under
#'   identical column names; total-only callers read
#'   \code{dplyr::distinct(out, year, soc_total)} without branching on the
#'   model. The per-model functions such as
#'   \code{\link{calculate_soc_hsoc}} still return their native wide
#'   trajectory.
#' @source Model bodies and climate functions as cited in
#'   \code{\link{calculate_soc_hsoc}} and \code{\link{soc_rate_modifier_rothc}}.
#' @export
#' @examples
#' calculate_soc_dynamics(
#'   model = "icbm",
#'   data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 5)
#' )
calculate_soc_dynamics <- function(
  model = c("hsoc", "rothc", "icbm", "amg", "century", "lpjml"),
  data = list(),
  example = FALSE
) {
  if (example) {
    return(.example_soc_dynamics())
  }
  if (missing(model)) {
    model <- "hsoc"
  } else if (
    !is.character(model) ||
      length(model) != 1L ||
      !(model %in% c("hsoc", "rothc", "icbm", "amg", "century", "lpjml"))
  ) {
    model <- rlang::arg_match(model)
  }
  climate_modifier <- .soc_climate_modifier(model, data)
  .soc_dispatch(model, data, climate_modifier) |>
    .soc_pools_long(method_soc = model)
}

# -- Uniform output schema ----------------------------------------------------

# Reshape any model's native wide trajectory (year, its own pool columns,
# soc_total) to the uniform long schema. Everything that is neither `year` nor
# `soc_total` is a pool stock, so this needs no per-model column list.
.soc_pools_long <- function(traj, method_soc = NULL) {
  traj_names <- names(traj)
  pool_cols <- traj_names[!(traj_names %in% c("year", "soc_total"))]
  n <- nrow(traj)
  k <- length(pool_cols)
  n_out <- n * k
  if (n_out == 0L) {
    out_list <- list(
      year = traj[["year"]][0L],
      pool = character(0L),
      stock_mgc_ha = numeric(0L),
      soc_total = traj[["soc_total"]][0L]
    )
    if (!is.null(method_soc)) {
      out_list[["method_soc"]] <- character(0L)
    }
    return(whep_carry_access(tibble::new_tibble(out_list, nrow = 0L), traj))
  }
  mat <- matrix(
    unlist(
      lapply(pool_cols, \(nm) traj[[nm]]),
      use.names = FALSE
    ),
    nrow = n,
    ncol = k
  )
  out_list <- list(
    year = rep(traj[["year"]], each = k),
    pool = rep(pool_cols, times = n),
    stock_mgc_ha = as.vector(t(mat)),
    soc_total = rep(traj[["soc_total"]], each = k)
  )
  if (!is.null(method_soc)) {
    out_list[["method_soc"]] <- rep(method_soc, n_out)
  }
  whep_carry_access(tibble::new_tibble(out_list, nrow = n_out), traj)
}

# -- Dispatch -----------------------------------------------------------------

.soc_dispatch <- function(model, data, climate_modifier) {
  data[["climate_modifier"]] <- climate_modifier
  fn <- switch(
    model,
    hsoc = calculate_soc_hsoc,
    rothc = calculate_soc_rothc,
    icbm = calculate_soc_icbm,
    amg = calculate_soc_amg,
    century = calculate_soc_century,
    lpjml = calculate_soc_lpjml
  )
  args <- data[intersect(names(data), names(formals(fn)))]
  do.call(fn, args)
}

# -- Climate modifier ---------------------------------------------------------

.soc_climate_modifier <- function(model, data) {
  drivers <- .soc_climate_drivers(model)
  data_names <- names(data)
  if (!all(drivers %in% data_names)) {
    .soc_refuse_neutral(model, drivers, data)
    .soc_refuse_partial_drivers(model, drivers, data)
    return(data[["climate_modifier"]] %||% 1)
  }
  fn <- switch(
    model,
    hsoc = soc_rate_modifier_rothc,
    rothc = soc_rate_modifier_rothc,
    icbm = soc_rate_modifier_icbm,
    amg = soc_rate_modifier_amg,
    century = soc_rate_modifier_century,
    lpjml = soc_rate_modifier_lpjml
  )
  do.call(fn, data[drivers])
}

# Refuse to run the LPJmL model at a neutral modifier.
#
# A missing driver resolving to 1 is a reasonable default for a model whose
# climate response is an optional refinement. It is not reasonable for this
# one: LPJmL's decomposition IS its temperature and moisture response, so a
# neutral modifier does not degrade the model, it deletes it -- silently, on
# every production path, because `get_soc_climate_drivers()` emitted no
# `temp_soil_c` at all until whep#1006 and the pinned path still does not.
# The package's own rule is that methods are alternatives, never silent
# fallbacks.
#
# The other five models keep the permissive behaviour, because for them the
# modifier genuinely is a refinement on top of a rate that stands without it.
.soc_refuse_neutral <- function(model, drivers, data) {
  if (!identical(model, "lpjml") || !is.null(data[["climate_modifier"]])) {
    return(invisible(NULL))
  }
  missing <- drivers[!(drivers %in% names(data))]
  cli::cli_abort(c(
    "{.val lpjml} needs {.field {missing}} and would otherwise run at a
     neutral climate modifier, which is not a coarser answer but no climate
     response at all.",
    i = "{.fn get_soc_climate_drivers} emits {.field temp_soil_c} only from a
         run directory: the {.val lpjml-soc-hydrology} pin carries
         {.field swc_topsoil}, {.field prec_mm} and {.field irrig_mm} and no
         soil temperature.",
    i = "Pass {.arg run_dir} to {.fn get_soc_climate_drivers} explicitly --
         the env var alone does not trigger the read, so that an offline
         caller is never made to open a raster -- or supply
         {.code data$climate_modifier} to say you meant neutral."
  ))
}

# Refuse a climate that arrived in part.
#
# Running at a neutral 1 when NO climate was supplied is the documented
# behaviour of the five non-LPJmL models, and stays so. Running at a neutral 1
# when SOME of it was supplied is not a choice anyone made: a driver renamed
# or dropped upstream (a `mprec.nc` that says `pr` where it said `prec`) takes
# the whole modifier with it, and every SOC stock then decomposes at its
# unmodified base rate. Nothing downstream can see it: a modifier of 1 is a
# legitimate value, the trajectory is finite and non-negative, and its carbon
# still balances, because mass balance holds at any rate (whep#1034). A
# time-varying driver being present is what tells the two cases apart; the
# soil covariates do not, because `clay_pct` is also a texture argument of
# every model, and a caller passing it for texture has supplied no climate.
# An explicit `data$climate_modifier` is honoured as before.
.soc_refuse_partial_drivers <- function(model, drivers, data) {
  if (!is.null(data[["climate_modifier"]])) {
    return(invisible(NULL))
  }
  data_names <- names(data)
  climate <- setdiff(drivers, .soc_soil_covariates())
  if (!any(climate %in% data_names)) {
    return(invisible(NULL))
  }
  missing <- drivers[!(drivers %in% data_names)]
  got <- intersect(drivers, data_names)
  .signal_absent_inputs(
    missing,
    "abort",
    c(
      i = cli::format_inline(
        "{.val {model}} got part of its climate drivers ({.field {got}}) and
         would otherwise run at a neutral climate modifier of 1."
      ),
      i = "Supply every driver, or pass {.code data$climate_modifier} to say
           which modifier you meant."
    )
  )
}

# Per-cell soil constants, not climate: their presence says nothing about
# whether a climate was supplied.
.soc_soil_covariates <- function() {
  c("clay_pct", "soil_cover", "t_field", "t_wilt", "porosity")
}

.soc_climate_drivers <- function(model) {
  switch(
    model,
    hsoc = ,
    rothc = c("temp_c", "water_minus_pet_mm", "clay_pct", "soil_cover"),
    icbm = c("temp_c", "theta", "t_field", "t_wilt", "porosity"),
    amg = c("temp_c", "water_balance_mm"),
    century = c("temp_c", "precip_mm", "pet_mm"),
    # LPJmL drives its response with SOIL temperature and the soil's degree
    # of saturation. `get_soc_climate_drivers()` now emits `temp_soil_c` from
    # a run directory as the depth-weighted 0-30 cm blend of LPJmL layers 1
    # and 2, matching the carbon pool. Substituting AIR temperature would be a
    # choice, not a fallback (whep#799), so it is not done; when the driver is
    # absent the model aborts rather than running neutral.
    lpjml = c("temp_soil_c", "theta")
  )
}

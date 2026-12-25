# Soil-organic-carbon turnover model functions (Module B, Task B4). Five
# per-year SOC simulators sharing a common call contract: HSOC (Spain two-pool
# equilibrium plus dynamic evolution), RothC (five-pool monthly Euler), ICBM
# (analytical two-pool), AMG (analytical active plus stable pool) and Century
# (five-pool ODE). Rate constants and structural fractions are read from
# whep::soc_turnover_params, never inlined. Climate response enters through a
# single annual climate_modifier scalar (the per-model native climate functions
# in R/soc_climate.R produce it). Equations transcribed verbatim from the
# verified porting spec (plans/ref-module-b-soc-models-spec.md).

#' Simulate soil organic carbon with the HSOC two-pool model.
#'
#' @description
#' Annual HSOC trajectory (as in an earlier regional historical reconstruction):
#' a fresh and a humus decomposing pool plus an inert organic matter pool. The
#' inert pool is the Falloon (1998) function of initial carbon and, as in that
#' paper, is a component of the measured stock rather than an addition to it, so
#' the two decomposing pools open on the remainder
#' \code{initial_soc_mgc_ha - iom}, split between them in the proportion of
#' their steady states \code{input_pool / k_pool}. Each year a pool stock loses
#' first-order decomposition and gains its carbon input, so the trajectory
#' relaxes from the supplied stock toward that steady state. Land-use-change
#' carbon transfer is deferred to a later phase (single land use here).
#'
#' @param initial_soc_mgc_ha Initial soil organic carbon stock (Mg C per ha).
#'   The trajectory starts here: year 0 of the returned tibble reports this
#'   stock, as it does for the four sibling models.
#' @param c_input_mgc_ha_yr Annual carbon input (Mg C per ha per year).
#' @param years Number of years to simulate.
#' @param clay_pct Soil clay content (percent). Scales
#'   \code{humification_fraction} by the Aguilera et al. (2018) Eq. 5-6
#'   texture modifier, which runs 0.72 at 5% clay to 1.13 at 60% and is 1
#'   at RothC's Rothamsted reference of 23.4%: coarse soils stabilise less
#'   of the same carbon input. \code{NA}, the default, means no texture
#'   information was supplied and applies no texture adjustment. The
#'   gridded balance always supplies clay, so this function and
#'   \code{build_carbon_balance(model = "hsoc")} now return the same stock
#'   for the same inputs.
#' @param climate_modifier Annual climate rate modifier (dimensionless).
#' @param humification_fraction Fraction of carbon input humified into the
#'   humus pool (the remainder feeds the fresh pool).
#' @return A tibble with one row per year: \code{year}, \code{fresh},
#'   \code{humus}, \code{iom} and \code{soc_total}.
#' @source Coleman, K. & Jenkinson, D. S. (1996).
#'   \doi{10.1007/978-3-642-61094-3_17}; inert organic matter:
#'   Falloon, P. et al. (1998). \doi{10.1016/S0038-0717(97)00256-3}.
#' @export
#' @examples
#' calculate_soc_hsoc(
#'   initial_soc_mgc_ha = 50,
#'   c_input_mgc_ha_yr = 2,
#'   years = 5
#' )
calculate_soc_hsoc <- function(
  initial_soc_mgc_ha,
  c_input_mgc_ha_yr,
  years,
  clay_pct = NA,
  climate_modifier = 1,
  humification_fraction = 0.3
) {
  .soc_validate_years(years)
  .soc_validate_climate_mod(climate_modifier)
  # The effective humification coefficient is the tabulated one scaled by
  # soil texture. `.cb_hsoc_hf()` is shared with the closed-form
  # equilibrium in R/carbon_balance.R rather than duplicated here,
  # because the two have to agree exactly -- the closed form is what the
  # production build evaluates and this spin-up is the oracle it is
  # checked against.
  hf <- if (is.na(clay_pct)) {
    pmin(humification_fraction, 1)
  } else {
    .cb_hsoc_hf(humification_fraction, clay_pct)
  }
  iom <- 0.049 * initial_soc_mgc_ha^1.139
  humus_in <- c_input_mgc_ha_yr * hf
  fresh_in <- c_input_mgc_ha_yr - humus_in
  inputs <- c(fresh = fresh_in, humus = humus_in)
  rates <- c(
    fresh = .soc_param("hsoc", "fresh", "decomposition_rate"),
    humus = .soc_param("hsoc", "humus", "decomposition_rate")
  )
  start <- .hsoc_init_pools(max(initial_soc_mgc_ha - iom, 0), inputs, rates)
  .hsoc_evolve(inputs, rates, climate_modifier, years, iom, start)
}

#' Simulate soil organic carbon with the RothC five-pool model.
#'
#' @description
#' Annual RothC trajectory integrated by monthly Euler steps. Active carbon is
#' partitioned into decomposable plant material, resistant plant material,
#' microbial biomass and humified organic matter, plus a Falloon (1998) inert
#' pool. Decomposed carbon is split between biomass and humus by a clay-texture
#' function.
#'
#' @param initial_soc_mgc_ha Initial soil organic carbon stock (Mg C per ha).
#' @param c_input_mgc_ha_yr Annual carbon input (Mg C per ha per year).
#' @param years Number of years to simulate.
#' @param clay_pct Soil clay content (percent).
#' @param climate_modifier Annual climate rate modifier (dimensionless),
#'   applied to every monthly decomposition step.
#' @return A tibble with one row per year: \code{year}, \code{dpm}, \code{rpm},
#'   \code{bio}, \code{hum}, \code{iom} and \code{soc_total}.
#' @source Coleman, K. & Jenkinson, D. S. (1996).
#'   \doi{10.1007/978-3-642-61094-3_17}; inert organic matter:
#'   Falloon, P. et al. (1998). \doi{10.1016/S0038-0717(97)00256-3}.
#' @export
#' @examples
#' calculate_soc_rothc(
#'   initial_soc_mgc_ha = 50,
#'   c_input_mgc_ha_yr = 2,
#'   years = 5,
#'   clay_pct = 20
#' )
calculate_soc_rothc <- function(
  initial_soc_mgc_ha,
  c_input_mgc_ha_yr,
  years,
  clay_pct = NA,
  climate_modifier = 1
) {
  .soc_validate_years(years)
  .soc_validate_climate_mod(climate_modifier)
  iom <- 0.049 * initial_soc_mgc_ha^1.139
  pools <- .rothc_init_pools(initial_soc_mgc_ha - iom)
  splits <- .rothc_splits(clay_pct)
  rates <- .soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  .rothc_run_annual(
    pools,
    rates,
    splits,
    c_input_mgc_ha_yr,
    climate_modifier,
    years,
    iom
  )
}

#' Simulate soil organic carbon with the ICBM two-pool model.
#'
#' @description
#' Analytical ICBM trajectory: a young and an old pool with a closed-form
#' solution evaluated at integer years. A degenerate branch handles the case
#' where the two effective rate constants coincide.
#'
#' @param initial_soc_mgc_ha Initial soil organic carbon stock (Mg C per ha).
#' @param c_input_mgc_ha_yr Annual carbon input (Mg C per ha per year).
#' @param years Number of years to simulate.
#' @param clay_pct Soil clay content (percent); unused, kept for contract.
#' @param climate_modifier Annual climate rate modifier (dimensionless),
#'   scaling both pool decomposition rates.
#' @return A tibble with one row per year: \code{year}, \code{y}, \code{o} and
#'   \code{soc_total}.
#' @source Andren, O. & Katterer, T. (1997).
#'   \doi{10.1890/1051-0761(1997)007[1226:ITICBM]2.0.CO;2}.
#' @export
#' @examples
#' calculate_soc_icbm(
#'   initial_soc_mgc_ha = 50,
#'   c_input_mgc_ha_yr = 2,
#'   years = 5
#' )
calculate_soc_icbm <- function(
  initial_soc_mgc_ha,
  c_input_mgc_ha_yr,
  years,
  clay_pct = NA,
  climate_modifier = 1
) {
  .soc_validate_years(years)
  .soc_validate_climate_mod(climate_modifier)
  k_y <- .soc_param("icbm", "young", "decomposition_rate") * climate_modifier
  k_o <- .soc_param("icbm", "old", "decomposition_rate") * climate_modifier
  h <- .soc_param("icbm", "transfer", "humification_coefficient")
  .icbm_trajectory(initial_soc_mgc_ha, c_input_mgc_ha_yr, years, k_y, k_o, h)
}

#' Simulate soil organic carbon with the AMG model.
#'
#' @description
#' Analytical AMG trajectory: an active decomposing pool and an inert stable
#' pool. The humification coefficient is selected from the carbon input type
#' via \code{whep::amg_h_by_input_type} (default 0.15). The active pool relaxes
#' to its steady state \code{h * input / k}; the stable pool is constant.
#'
#' @param initial_soc_mgc_ha Initial soil organic carbon stock (Mg C per ha).
#' @param c_input_mgc_ha_yr Annual carbon input (Mg C per ha per year).
#' @param years Number of years to simulate.
#' @param clay_pct Soil clay content (percent); unused, kept for contract.
#' @param climate_modifier Annual climate rate modifier (dimensionless),
#'   scaling the active-pool decomposition rate.
#' @param c_input_type Carbon input type label used to look up the
#'   humification coefficient.
#' @param init_mode Initial pool split. \code{"fixed_iom"} splits the supplied
#'   initial stock by the published stable fraction. \code{"steady_state"}
#'   ignores the supplied stock and starts from the analytical equilibrium
#'   \code{ca_ss / (1 - f_iom)} (active pool at its steady state
#'   \code{ca_ss = h * input / k}, stable pool the matching inert share).
#' @return A tibble with one row per year: \code{year}, \code{ca}, \code{cs}
#'   and \code{soc_total}.
#' @source Saffih-Hdadi, K. & Mary, B. (2008).
#'   \doi{10.1016/j.soilbio.2007.08.022}.
#' @export
#' @examples
#' calculate_soc_amg(
#'   initial_soc_mgc_ha = 50,
#'   c_input_mgc_ha_yr = 2,
#'   years = 5
#' )
calculate_soc_amg <- function(
  initial_soc_mgc_ha,
  c_input_mgc_ha_yr,
  years,
  clay_pct = NA,
  climate_modifier = 1,
  c_input_type = NA,
  init_mode = c("fixed_iom", "steady_state")
) {
  .soc_validate_years(years)
  .soc_validate_climate_mod(climate_modifier)
  init_mode <- rlang::arg_match(init_mode)
  k <- .soc_param("amg", "active", "decomposition_rate") * climate_modifier
  f_iom <- .soc_param("amg", "stable", "inert_fraction")
  h <- .amg_h(c_input_type)
  .amg_trajectory(
    list(soc0 = initial_soc_mgc_ha, input = c_input_mgc_ha_yr, years = years),
    list(k = k, h = h, f_iom = f_iom, init_mode = init_mode)
  )
}

#' Simulate soil organic carbon with the Century five-pool model.
#'
#' @description
#' Annual Century trajectory integrated with \code{deSolve::lsoda}. Carbon
#' flows through structural and metabolic litter and active, slow and passive
#' soil organic matter pools, with texture-dependent rates and inter-pool
#' transfer fractions.
#'
#' @param initial_soc_mgc_ha Initial soil organic carbon stock (Mg C per ha).
#' @param c_input_mgc_ha_yr Annual carbon input (Mg C per ha per year).
#' @param years Number of years to simulate.
#' @param clay_pct Soil clay content (percent).
#' @param climate_modifier Annual climate rate modifier (dimensionless),
#'   scaling every pool decomposition rate.
#' @param silt_pct Soil silt content (percent). \code{NA}, the default, falls
#'   back to \link{soc_turnover_params}' \code{century,defaults,silt_pct},
#'   which is SoilR's function-signature default of 45 rather than a
#'   measurement. Both of Century's texture terms are functions of clay PLUS
#'   silt -- the active-pool multiplier
#'   \code{fTxtr = 1 - 0.75 * (clay + silt)} and its respired fraction
#'   \code{Es = 0.85 - 0.68 * (clay + silt)} -- so silt is as load-bearing as
#'   clay. HWSD's share-weighted global mean is 28.2%, not 45%.
#' @return A tibble with one row per year: \code{year}, \code{str},
#'   \code{met}, \code{act}, \code{slw}, \code{pas} and \code{soc_total}.
#' @source Parton, W. J. et al. (1987).
#'   \doi{10.2136/sssaj1987.03615995005100050015x}; SoilR implementation:
#'   Sierra, C. A. et al. (2012). \doi{10.5194/gmd-5-1045-2012}.
#' @export
#' @examples
#' calculate_soc_century(
#'   initial_soc_mgc_ha = 50,
#'   c_input_mgc_ha_yr = 2,
#'   years = 5,
#'   clay_pct = 20
#' )
calculate_soc_century <- function(
  initial_soc_mgc_ha,
  c_input_mgc_ha_yr,
  years,
  clay_pct = NA,
  climate_modifier = 1,
  silt_pct = NA
) {
  rlang::check_installed("deSolve")
  .soc_validate_years(years)
  .soc_validate_climate_mod(climate_modifier)
  params <- .century_params(clay_pct, climate_modifier, silt_pct)
  state <- .century_init(initial_soc_mgc_ha)
  .century_solve(state, params, c_input_mgc_ha_yr, years)
}

#' Simulate soil organic carbon with the LPJmL two-pool soil model.
#'
#' @description
#' Annual trajectory of LPJmL's soil carbon submodel: a fast and a slow
#' mineral-soil pool, each losing first-order decomposition and gaining a share
#' of the carbon that survives litter respiration. Of the litter carbon that
#' DECOMPOSES, \code{atmosphere_fraction} is respired straight to the
#' atmosphere and the remainder is split \code{fast_fraction} to the fast pool
#' and the rest to the slow pool. Neither soil pool transfers to the other and
#' there is no inert pool, so soil respiration leaves the system entirely.
#'
#' @section What the atmospheric fraction applies to:
#' In LPJmL the fraction multiplies the flux LEAVING the litter pool by
#' decomposition, not the litterfall entering it. The two are equal only when
#' the litter pool is at steady state, and litterfall is strictly the larger
#' wherever litter burns or undergoes methanogenesis. WHEP has no litter pool,
#' so this function applies the fraction to the carbon input it is given and is
#' therefore a steady-state reading of that chain. Over a transient the
#' approximation is good for leaf and fine-root litter, which transit in one
#' to three years, and poor for woody litter, whose 10-26 year transit is
#' comparable to the 22.25-year soil-bound residence itself.
#'
#' Earlier wording here said the fraction applied to carbon "entering the
#' litter layer", which contradicted \code{\link{soc_turnover_params}}'s own
#' description of it ("Share of decomposed litter respired straight to the
#' atmosphere"). The parameter table was right.
#'
#' This applies LPJmL's kinetics to the carbon input WHEP supplies, exactly as
#' \code{\link{calculate_soc_rothc}} applies RothC's. It is **not** a
#' reproduction of LPJmL's own soil carbon stock, which is reported over
#' 0-300 cm and distributed down the profile; the stock returned here is
#' over the same layer as WHEP's other models. The litter pool is excluded, as
#' it is from LPJmL's own \code{soilc} output.
#'
#' That vertical distribution is not a rooting-depth function, as this page
#' previously said: LPJmL sums leaf, woody and belowground decomposition into
#' one flux before applying the layer weights, so surface litter is carried
#' down too, and Schaphoff et al. (2018) attribute the weights to cryoturbation
#' and bioturbation.
#'
#' @param initial_soc_mgc_ha Initial soil organic carbon stock (Mg C per ha),
#'   split between the two pools by their steady-state proportions.
#' @param c_input_mgc_ha_yr Annual carbon input to the litter layer
#'   (Mg C per ha per year), before the atmospheric respiration share.
#' @param years Number of years to simulate.
#' @param clay_pct Soil clay content (percent); unused, kept for contract.
#' @param climate_modifier Annual decomposition response (dimensionless),
#'   scaling both pool rates. See \code{\link{soc_rate_modifier_lpjml}}.
#' @return A tibble with one row per year: \code{year}, \code{fast},
#'   \code{slow} and \code{soc_total}.
#' @source Schaphoff, S., von Bloh, W., Rammig, A., Thonicke, K., Biemans, H.,
#'   Forkel, M., ... Waha, K. (2018). LPJmL4 - a dynamic global vegetation model
#'   with managed land - Part 1: Model description. *Geoscientific Model
#'   Development*, 11, 1343-1375. \doi{10.5194/gmd-11-1343-2018}, Sect. 2.5 and
#'   Eqs. 90-100. Rate constants and fractions are taken from the WHEP LPJmL
#'   6.1.1 run configuration, which differs from the published values for
#'   \code{atmosphere_fraction}, \code{fast_fraction} and the fast-pool rate;
#'   see \code{\link{soc_turnover_params}}.
#' @export
#' @examples
#' calculate_soc_lpjml(
#'   initial_soc_mgc_ha = 50,
#'   c_input_mgc_ha_yr = 2,
#'   years = 5
#' )
calculate_soc_lpjml <- function(
  initial_soc_mgc_ha,
  c_input_mgc_ha_yr,
  years,
  clay_pct = NA,
  climate_modifier = 1
) {
  .soc_validate_years(years)
  .soc_validate_climate_mod(climate_modifier)
  soil_in <- c_input_mgc_ha_yr *
    (1 - .soc_param("lpjml", "litter", "atmosphere_fraction"))
  fast_share <- .soc_param("lpjml", "soil", "fast_fraction")
  inputs <- c(fast = soil_in * fast_share, slow = soil_in * (1 - fast_share))
  rates <- c(
    fast = .soc_param("lpjml", "fast", "decomposition_rate"),
    slow = .soc_param("lpjml", "slow", "decomposition_rate")
  )
  start <- .lpjml_init_pools(max(initial_soc_mgc_ha, 0), inputs, rates)
  .lpjml_evolve(inputs, rates, climate_modifier, years, start)
}

# -- Shared parameter accessors -----------------------------------------------

.soc_validate_years <- function(years, call = rlang::caller_env()) {
  ok <- is.numeric(years) &&
    length(years) == 1L &&
    !is.na(years) &&
    is.finite(years) &&
    years >= 0 &&
    years == trunc(years)
  if (!ok) {
    cli::cli_abort(
      "{.arg years} must be a single finite non-negative whole number.",
      class = "whep_soc_invalid_input",
      call = call
    )
  }
  invisible(years)
}

.soc_validate_climate_mod <- function(
  climate_modifier,
  call = rlang::caller_env()
) {
  ok <- is.numeric(climate_modifier) &&
    length(climate_modifier) == 1L &&
    !is.na(climate_modifier) &&
    is.finite(climate_modifier) &&
    climate_modifier >= 0
  if (!ok) {
    cli::cli_abort(
      "{.arg climate_modifier} must be a single finite non-negative number.",
      class = "whep_soc_invalid_input",
      call = call
    )
  }
  invisible(climate_modifier)
}

.soc_param_cache <- new.env(parent = emptyenv())
.amg_h_cache <- new.env(parent = emptyenv())

.soc_ensure_param_cache <- function() {
  tbl <- whep::soc_turnover_params
  if (identical(.soc_param_cache$src, tbl)) {
    return(.soc_param_cache)
  }
  vals <- as.numeric(tbl$value)
  m <- as.character(tbl$model)
  comp <- as.character(tbl$component)
  par <- as.character(tbl$parameter)
  by_key <- split(vals, paste(m, comp, par, sep = "\r"))
  key_env <- list2env(by_key, hash = TRUE, parent = emptyenv())
  mp_idx <- split(seq_along(vals), paste(m, par, sep = "\r"))
  named_list <- lapply(mp_idx, function(ii) stats::setNames(vals[ii], comp[ii]))
  named_env <- list2env(named_list, hash = TRUE, parent = emptyenv())
  .soc_param_cache$src <- tbl
  .soc_param_cache$key_env <- key_env
  .soc_param_cache$named_env <- named_env
  .soc_param_cache
}

.soc_param <- function(model_name, component_name, parameter_name) {
  env <- .soc_ensure_param_cache()$key_env
  val <- env[[paste(model_name, component_name, parameter_name, sep = "\r")]]
  if (is.null(val)) numeric(0L) else val
}

.soc_rates <- function(model_name, components) {
  named <- .soc_rates_named(model_name, "decomposition_rate")
  stats::setNames(unname(named[components]), components)
}

# -- LPJmL helpers ------------------------------------------------------------

# Split the opening stock between the two pools in the proportion of their
# steady states input_pool / k_pool. The response scales both rates equally so
# it cancels, which keeps the split defined at climate_modifier = 0. With no
# carbon input at all the stock opens wholly in the slow pool, which is the only
# one that can still be holding legacy carbon.
.lpjml_init_pools <- function(stock, inputs, rates) {
  weights <- inputs / rates[names(inputs)]
  if (sum(weights) <= 0) {
    return(c(fast = 0, slow = stock))
  }
  stock * weights / sum(weights)
}

.lpjml_evolve <- function(inputs, rates, climate_modifier, years, start) {
  yr <- 0:years
  fast <- .hsoc_pool_stocks(
    start[["fast"]],
    inputs[["fast"]],
    rates[["fast"]] * climate_modifier,
    years
  )
  slow <- .hsoc_pool_stocks(
    start[["slow"]],
    inputs[["slow"]],
    rates[["slow"]] * climate_modifier,
    years
  )
  tibble::new_tibble(
    list(year = yr, fast = fast, slow = slow, soc_total = fast + slow),
    nrow = length(yr)
  )
}

# -- HSOC helpers -------------------------------------------------------------

.hsoc_evolve <- function(inputs, rates, climate_modifier, years, iom, start) {
  yr <- 0:years
  n_rows <- length(yr)
  fresh <- .hsoc_pool_stocks(
    start[["fresh"]],
    inputs[["fresh"]],
    rates[["fresh"]] * climate_modifier,
    years
  )
  humus <- .hsoc_pool_stocks(
    start[["humus"]],
    inputs[["humus"]],
    rates[["humus"]] * climate_modifier,
    years
  )
  iom_vec <- rep(as.double(iom), n_rows)
  tibble::new_tibble(
    list(
      year = yr,
      fresh = fresh,
      humus = humus,
      iom = iom_vec,
      soc_total = fresh + humus + iom_vec
    ),
    nrow = n_rows
  )
}

# Open the two decomposing pools on the non-inert part of the measured stock,
# shared in the proportion of their steady states input_pool / k_pool. The
# climate modifier scales both rates equally so it cancels from the proportion,
# which keeps the split defined at climate_modifier = 0. A soil receiving no
# carbon at all has no labile fraction to speak of, so its whole legacy stock
# opens in the humus pool.
.hsoc_init_pools <- function(active, inputs, rates) {
  weights <- inputs / rates[names(inputs)]
  if (sum(weights) <= 0) {
    return(c(fresh = 0, humus = active))
  }
  active * weights / sum(weights)
}

.hsoc_pool_stocks <- function(stock_0, input, decay, years) {
  # Closed form of the linear recurrence stock_{t+1} = stock_t (1 - decay) +
  # input, evaluated at 0:years. Replaces an O(years) purrr::accumulate loop
  # (5000 steps per input combination in the carbon-balance spin-up) with an
  # O(1) vectorised expression. Started at the fixed point input / decay the
  # series is flat; started anywhere else it relaxes onto it geometrically.
  yr <- 0:years
  if (decay == 0) {
    return(stock_0 + input * yr)
  }
  input / decay + (stock_0 - input / decay) * (1 - decay)^yr
}

# -- RothC helpers ------------------------------------------------------------

.rothc_init_pools <- function(active) {
  fracs <- .soc_rates_named("rothc", "init_active_fraction")
  list(
    dpm = active * fracs[["dpm"]],
    rpm = active * fracs[["rpm"]],
    bio = active * fracs[["bio"]],
    hum = active * fracs[["hum"]]
  )
}

.soc_rates_named <- function(model_name, parameter_name) {
  env <- .soc_ensure_param_cache()$named_env
  val <- env[[paste(model_name, parameter_name, sep = "\r")]]
  if (is.null(val)) stats::setNames(numeric(0L), character(0L)) else val
}

.rothc_splits <- function(clay_pct) {
  ratio <- .soc_param("rothc", "input", "dpm_rpm_ratio")
  frac_dpm <- ratio / (1 + ratio)
  x <- 1.67 * (1.85 + 1.60 * exp(-0.0786 * clay_pct))
  list(
    frac_dpm = frac_dpm,
    frac_rpm = 1 - frac_dpm,
    frac_bio = 0.46 / (x + 0.46 + 0.54),
    frac_hum = 0.54 / (x + 0.46 + 0.54)
  )
}

# Compose the affine substep s_{k+1} = mat %*% s_k + vec exactly `steps` times
# via binary exponentiation (O(log(steps)) 4x4 multiplies).
.rothc_affine_power <- function(mat, vec, steps) {
  res_m <- diag(4)
  res_b <- numeric(4L)
  cur_m <- mat
  cur_b <- vec
  k <- as.integer(steps)
  while (k > 0L) {
    if (bitwAnd(k, 1L) == 1L) {
      res_b <- as.numeric(cur_m %*% res_b) + cur_b
      res_m <- cur_m %*% res_m
    }
    k <- bitwShiftR(k, 1L)
    if (k > 0L) {
      cur_b <- as.numeric(cur_m %*% cur_b) + cur_b
      cur_m <- cur_m %*% cur_m
    }
  }
  list(mat = res_m, vec = res_b)
}

# Exact annual RothC march: composes 12 * n_sub analytical-decay substeps into
# one 4x4 annual affine operator, avoiding 12 * years * n_sub list allocations.
.rothc_run_annual <- function(
  pools,
  rates,
  splits,
  input,
  climate_modifier,
  years,
  iom
) {
  yr <- 0:years
  n_rows <- length(yr)
  dpm <- numeric(n_rows)
  rpm <- numeric(n_rows)
  bio <- numeric(n_rows)
  hum <- numeric(n_rows)
  d <- pools$dpm
  r <- pools$rpm
  b <- pools$bio
  h <- pools$hum
  dpm[1L] <- d
  rpm[1L] <- r
  bio[1L] <- b
  hum[1L] <- h

  n_yr <- n_rows - 1L
  if (n_yr > 0L) {
    dt <- 1 / 12
    n_sub <- .rothc_substeps(rates, climate_modifier, dt)
    dt_sub <- dt / n_sub
    f1 <- 1 - exp(-rates[["dpm"]] * climate_modifier * dt_sub)
    f2 <- 1 - exp(-rates[["rpm"]] * climate_modifier * dt_sub)
    f3 <- 1 - exp(-rates[["bio"]] * climate_modifier * dt_sub)
    f4 <- 1 - exp(-rates[["hum"]] * climate_modifier * dt_sub)
    fb <- splits$frac_bio
    fh <- splits$frac_hum
    mat <- matrix(
      c(
        1 - f1,
        0,
        fb * f1,
        fh * f1,
        0,
        1 - f2,
        fb * f2,
        fh * f2,
        0,
        0,
        1 - f3 + fb * f3,
        fh * f3,
        0,
        0,
        fb * f4,
        1 - f4 + fh * f4
      ),
      nrow = 4L,
      ncol = 4L
    )
    vec <- c(
      input / 12 * splits$frac_dpm / n_sub,
      input / 12 * splits$frac_rpm / n_sub,
      0,
      0
    )
    ann <- .rothc_affine_power(mat, vec, 12L * n_sub)
    am <- ann$mat
    ab <- ann$vec
    m11 <- am[1L, 1L]
    m22 <- am[2L, 2L]
    m31 <- am[3L, 1L]
    m32 <- am[3L, 2L]
    m33 <- am[3L, 3L]
    m34 <- am[3L, 4L]
    m41 <- am[4L, 1L]
    m42 <- am[4L, 2L]
    m43 <- am[4L, 3L]
    m44 <- am[4L, 4L]
    b1 <- ab[1L]
    b2 <- ab[2L]
    b3 <- ab[3L]
    b4 <- ab[4L]
    for (i in seq_len(n_yr)) {
      d_next <- m11 * d + b1
      r_next <- m22 * r + b2
      b_next <- m31 * d + m32 * r + m33 * b + m34 * h + b3
      h_next <- m41 * d + m42 * r + m43 * b + m44 * h + b4
      d <- d_next
      r <- r_next
      b <- b_next
      h <- h_next
      idx <- i + 1L
      dpm[idx] <- d
      rpm[idx] <- r
      bio[idx] <- b
      hum[idx] <- h
    }
  }

  iom_vec <- rep(as.double(iom), n_rows)
  tibble::new_tibble(
    list(
      year = yr,
      dpm = dpm,
      rpm = rpm,
      bio = bio,
      hum = hum,
      iom = iom_vec,
      soc_total = dpm + rpm + bio + hum + iom_vec
    ),
    nrow = n_rows
  )
}

# Sub-step count within each month. `pmax`, not `max`: the RothC closed-form
# equilibrium calls this vectorised over every distinct climate modifier in
# the grid, and it is the SAME accessor so the two cannot drift apart. With a
# scalar `abc` it is identical to `max`.
# Sub-step count within each month. The analytical exp() decay is
# unconditionally stable, so sub-stepping is no longer needed for stability; it
# only refines the within-month coupling between decomposition and the carbon
# inputs added each sub-step (finer for fast pools under warm/wet climate).
.rothc_substeps <- function(rates, abc, dt) {
  pmax(1L, as.integer(ceiling(max(rates) * abc * dt)))
}

# -- ICBM helpers -------------------------------------------------------------

.icbm_trajectory <- function(soc0, input, years, k_y, k_o, h) {
  y_ss <- if (k_y > 0) input / k_y else 0
  o_ss <- if (k_o > 0) h * input / k_o else 0
  y_frac <- if (k_o > 0 && k_y > 0) 1 / (1 + h * k_y / k_o) else 0
  y_0 <- y_frac * soc0
  o_0 <- max(soc0 - y_0, 0)
  t <- seq(0, years)
  # At zero decomposition the usual steady-state form divides by zero. The
  # young-pool ODE then reduces exactly to dY/dt = input, so incoming carbon
  # accumulates linearly instead of disappearing from the trajectory.
  y_t <- if (k_y > 0) {
    y_ss + (y_0 - y_ss) * exp(-k_y * t)
  } else {
    y_0 + input * t
  }
  o_t <- .icbm_old_series(t, o_ss, o_0, y_ss, y_0, k_y, k_o, h)
  tibble::new_tibble(
    list(year = t, y = y_t, o = o_t, soc_total = y_t + o_t),
    nrow = length(t)
  )
}

.icbm_old_series <- function(t, o_ss, o_0, y_ss, y_0, k_y, k_o, h) {
  if (abs(k_o - k_y) < 1e-8) {
    a <- o_0 - o_ss
    return(
      o_ss + a * exp(-k_o * t) + h * k_y * (y_0 - y_ss) * t * exp(-k_y * t)
    )
  }
  a <- h * k_y * (y_0 - y_ss) / (k_o - k_y)
  o_ss + (o_0 - o_ss - a) * exp(-k_o * t) + a * exp(-k_y * t)
}

# -- AMG helpers --------------------------------------------------------------

.amg_ensure_h_cache <- function() {
  tbl <- whep::amg_h_by_input_type
  if (identical(.amg_h_cache$src, tbl)) {
    return(.amg_h_cache)
  }
  def_h <- as.numeric(tbl$h[tbl$input_type == "default"])
  pat_mask <- !is.na(tbl$pattern)
  ord <- order(tbl$match_order[pat_mask])
  .amg_h_cache$src <- tbl
  .amg_h_cache$default_h <- def_h
  .amg_h_cache$patterns <- as.character(tbl$pattern[pat_mask])[ord]
  .amg_h_cache$h_vals <- as.numeric(tbl$h[pat_mask])[ord]
  .amg_h_cache
}

.amg_h <- function(c_input_type) {
  if (is.null(c_input_type)) {
    return(.amg_default_h())
  }
  if (
    length(c_input_type) != 1L ||
      (!is.na(c_input_type) && !is.character(c_input_type))
  ) {
    cli::cli_abort(
      "{.arg c_input_type} must be `NULL` or a single character value.",
      class = "whep_soc_invalid_input"
    )
  }
  if (is.na(c_input_type)) {
    return(.amg_default_h())
  }
  cache <- .amg_ensure_h_cache()
  label <- stringr::str_to_lower(c_input_type)
  hit <- which(stringr::str_detect(label, cache$patterns))
  if (length(hit) == 0L) cache$default_h else cache$h_vals[[hit[[1L]]]]
}

.amg_default_h <- function() {
  .amg_ensure_h_cache()$default_h
}

.amg_trajectory <- function(inputs, params) {
  ca_ss <- if (params$k > 0) params$h * inputs$input / params$k else 0
  init <- .amg_init(inputs$soc0, ca_ss, params$f_iom, params$init_mode)
  t <- seq(0, inputs$years)
  n_rows <- length(t)
  # With no decomposition the active-pool ODE is dCa/dt = h * input. Its
  # zero-rate limit is linear accumulation, not the constant stock produced by
  # substituting k = 0 into the steady-state expression.
  ca_t <- if (params$k > 0) {
    ca_ss + (init$ca0 - ca_ss) * exp(-params$k * t)
  } else {
    init$ca0 + params$h * inputs$input * t
  }
  cs_vec <- rep(as.double(init$cs0), n_rows)
  tibble::new_tibble(
    list(year = t, ca = ca_t, cs = cs_vec, soc_total = ca_t + cs_vec),
    nrow = n_rows
  )
}

.amg_init <- function(soc0, ca_ss, f_iom, init_mode) {
  if (init_mode == "fixed_iom") {
    return(list(cs0 = f_iom * soc0, ca0 = (1 - f_iom) * soc0))
  }
  if (f_iom >= 1) {
    cli::cli_abort(
      "AMG stable fraction {.arg f_iom} = {f_iom} must be < 1 for the \\
      steady-state spin-up (equilibrium total is ca_ss / (1 - f_iom))."
    )
  }
  list(cs0 = ca_ss * f_iom / (1 - f_iom), ca0 = ca_ss)
}

# -- Century helpers ----------------------------------------------------------

# Measured silt when supplied, otherwise the tabulated default.
#
# That default is 45, SoilR CenturyModel's function-signature value, not a
# soil property (whep#345). WHEP already overrides SoilR's companion
# `clay = 0.2` with real per-cell HWSD clay, so leaving silt on the
# placeholder made one of the two texture terms measured and the other
# assumed. HWSD's share-weighted global mean silt is 28.2%.
.century_silt <- function(silt_pct) {
  tabulated <- .soc_param("century", "defaults", "silt_pct")
  if (length(silt_pct) == 1L) {
    return(if (is.na(silt_pct)) tabulated else as.numeric(silt_pct))
  }
  out <- as.numeric(silt_pct)
  out[is.na(out)] <- tabulated
  out
}

.century_params <- function(clay_pct, xi, silt_pct = NA) {
  ls <- .soc_param("century", "defaults", "lignin_fraction")
  ln <- .soc_param("century", "defaults", "lignin_n_ratio")
  silt_pct <- .century_silt(silt_pct)
  texture <- .century_texture(clay_pct, silt_pct, ls, ln)
  c(
    .century_rates(ls, texture$f_txtr, xi),
    texture,
    .century_transfers(ls, texture$es)
  )
}

.century_texture <- function(clay_pct, silt_pct, ls, ln) {
  # Silt + clay is a single soil fraction and cannot exceed 1; cap the sum so
  # the downstream es / f_txtr terms stay non-negative on clay-rich soils.
  txtr <- min(
    max(min(clay_pct, 100), 0) / 100 + max(min(silt_pct, 100), 0) / 100,
    1
  )
  f_txtr <- .soc_param("century", "act", "texture_intercept") -
    .soc_param("century", "act", "texture_slope") * txtr
  es <- .soc_param("century", "act", "respiration_intercept") -
    .soc_param("century", "act", "respiration_texture_slope") * txtr
  fm <- .soc_param("century", "met", "metabolic_intercept") -
    .soc_param("century", "met", "metabolic_ln_slope") * ln
  list(f_txtr = f_txtr, es = es, fm = fm, fs = 1 - fm, ls = ls)
}

.century_rates <- function(ls, f_txtr, xi) {
  weeks <- .soc_param("century", "all", "weeks_per_year")
  base <- .soc_rates_named("century", "base_rate_weekly")
  list(
    k_str = base[["str"]] * exp(-3 * ls) * weeks * xi,
    k_met = base[["met"]] * weeks * xi,
    k_act = base[["act"]] * f_txtr * weeks * xi,
    k_slw = base[["slw"]] * weeks * xi,
    k_pas = base[["pas"]] * weeks * xi
  )
}

.century_transfers <- function(ls, es) {
  a_act_pas <- .soc_param("century", "act_pas", "transfer_fraction")
  list(
    a_str_act = (1 - ls) *
      (1 - .soc_param("century", "str_act", "transfer_fraction_const")),
    a_str_slw = ls *
      (1 - .soc_param("century", "str_slw", "transfer_fraction_const")),
    a_met_act = 1 - .soc_param("century", "met_act", "transfer_fraction_const"),
    a_act_slw = 1 - es - a_act_pas,
    a_act_pas = a_act_pas,
    a_slw_act = .soc_param("century", "slw_act", "transfer_fraction"),
    a_slw_pas = .soc_param("century", "slw_pas", "transfer_fraction"),
    a_pas_act = 1 - .soc_param("century", "pas_act", "transfer_fraction_const")
  )
}

.century_init <- function(soc0) {
  inits <- .soc_rates_named("century", "init_fraction")
  c(
    str = 0,
    met = 0,
    act = inits[["act"]] * soc0,
    slw = inits[["slw"]] * soc0,
    pas = inits[["pas"]] * soc0
  )
}

.century_rhs <- function(t, state, params) {
  out_str <- params[[1L]] * state[[1L]]
  out_met <- params[[2L]] * state[[2L]]
  out_act <- params[[3L]] * state[[3L]]
  out_slw <- params[[4L]] * state[[4L]]
  out_pas <- params[[5L]] * state[[5L]]
  in_act <- params[[6L]] *
    out_str +
    params[[8L]] * out_met +
    params[[11L]] * out_slw +
    params[[13L]] * out_pas
  in_slw <- params[[7L]] * out_str + params[[9L]] * out_act
  in_pas <- params[[10L]] * out_act + params[[12L]] * out_slw
  list(c(
    params[[14L]] - out_str,
    params[[15L]] - out_met,
    in_act - out_act,
    in_slw - out_slw,
    in_pas - out_pas
  ))
}

.century_solve <- function(state, params, input, years) {
  str0 <- as.double(state[["str"]])
  met0 <- as.double(state[["met"]])
  act0 <- as.double(state[["act"]])
  slw0 <- as.double(state[["slw"]])
  pas0 <- as.double(state[["pas"]])
  if (years == 0) {
    return(tibble::new_tibble(
      list(
        year = 0,
        str = str0,
        met = met0,
        act = act0,
        slw = slw0,
        pas = pas0,
        soc_total = str0 + met0 + act0 + slw0 + pas0
      ),
      nrow = 1L
    ))
  }
  p_vec <- c(
    params$k_str,
    params$k_met,
    params$k_act,
    params$k_slw,
    params$k_pas,
    params$a_str_act,
    params$a_str_slw,
    params$a_met_act,
    params$a_act_slw,
    params$a_act_pas,
    params$a_slw_act,
    params$a_slw_pas,
    params$a_pas_act,
    params$fs * input,
    params$fm * input
  )
  if (anyNA(p_vec) || anyNA(state)) {
    n_rows <- as.integer(years) + 1L
    na_tail <- rep(NA_real_, n_rows - 1L)
    return(tibble::new_tibble(
      list(
        year = as.double(seq.int(0L, as.integer(years))),
        str = c(str0, na_tail),
        met = c(met0, na_tail),
        act = c(act0, na_tail),
        slw = c(slw0, na_tail),
        pas = c(pas0, na_tail),
        soc_total = c(str0 + met0 + act0 + slw0 + pas0, na_tail)
      ),
      nrow = n_rows
    ))
  }
  sol <- deSolve::lsoda(
    y = state,
    times = seq(0, years),
    func = .century_rhs,
    parms = p_vec
  )
  str_v <- as.double(sol[, 2L])
  met_v <- as.double(sol[, 3L])
  act_v <- as.double(sol[, 4L])
  slw_v <- as.double(sol[, 5L])
  pas_v <- as.double(sol[, 6L])
  tibble::new_tibble(
    list(
      year = as.double(sol[, 1L]),
      str = str_v,
      met = met_v,
      act = act_v,
      slw = slw_v,
      pas = pas_v,
      soc_total = str_v + met_v + act_v + slw_v + pas_v
    ),
    nrow = nrow(sol)
  )
}

# Per-model native soil-organic-carbon climate rate modifiers (Module B, Task
# B3). Each soil-carbon turnover model carries its own published temperature
# and moisture response; these are deliberately NOT a shared climate scalar.
# Equations and parameters transcribed verbatim from the verified porting spec
# (plans/ref-module-b-soc-climate-spec.md); two sign/normalization
# reconstructions are flagged inline (AMG bT sign, ICBM 30-degree anchor).

# The topsoil layer every soil-carbon quantity in this package is defined over,
# in metres. It is load-bearing rather than cosmetic: RothC's published maximum
# topsoil-moisture-deficit expression is calibrated for its own 0-23 cm layer,
# and the `* soil_depth_m * 100 / 23` factor below IS the rescaling to this
# depth (at 0.23 it reproduces the published value exactly). Kept as one
# accessor because the vectorised production path in `.cb_climate_modifier_*()`
# reimplements the same expression, and the two drifting apart would change the
# decomposition rate of every cell without changing any documented default.
.soc_topsoil_depth_m <- function() {
  0.3
}

#' Compute the RothC and HSOC annual climate rate modifier.
#'
#' @description
#' Annual a*b*c rate-modifying factor of the RothC / HSOC soil-carbon model:
#' the temperature factor a, the topsoil-moisture-deficit factor b, and the
#' plant-cover factor c, averaged over the supplied monthly series. The same
#' function modifies HSOC decomposition.
#'
#' @param temp_c Numeric monthly air temperature series (degrees Celsius).
#' @param water_minus_pet_mm Numeric monthly water surplus series
#'   (precipitation minus potential evapotranspiration, mm), used to
#'   accumulate the topsoil moisture deficit.
#' @param clay_pct Soil clay content (percent).
#' @param soil_cover Vegetated soil-cover fraction (0 bare, 1 fully covered);
#'   a scalar or monthly series.
#' @param soil_depth_m Topsoil depth over which the moisture deficit is
#'   accumulated (metres). Defaults to 0.3, the layer every soil-carbon stock
#'   in this package is defined over; RothC's published expression is
#'   calibrated on its own 0-23 cm layer and is rescaled to this depth.
#' @return The annual mean of the monthly a*b*c product (a single numeric).
#' @source Coleman, K. & Jenkinson, D. S. (1996). RothC-26.3: a model for the
#'   turnover of carbon in soil. \doi{10.1007/978-3-642-61094-3_17}. Moisture
#'   deficit and cover terms as implemented in an earlier regional historical
#'   SOC reconstruction.
#' @export
#' @examples
#' soc_rate_modifier_rothc(
#'   temp_c = c(1.2, 7.8, 15.0),
#'   water_minus_pet_mm = c(-10, 5, 20),
#'   clay_pct = 20,
#'   soil_cover = 0
#' )
soc_rate_modifier_rothc <- function(
  temp_c,
  water_minus_pet_mm,
  clay_pct,
  soil_cover,
  soil_depth_m = .soc_topsoil_depth_m()
) {
  .check_soc_depth(soil_depth_m)
  scalar_clay <- is.numeric(clay_pct) && length(clay_pct) == 1L
  args <- .soc_recycle_inputs(
    temp_c = temp_c,
    water_minus_pet_mm = water_minus_pet_mm,
    clay_pct = clay_pct,
    soil_cover = soil_cover
  )
  temp_c <- args$temp_c
  water_minus_pet_mm <- args$water_minus_pet_mm
  clay_eff <- if (scalar_clay) clay_pct else args$clay_pct
  soil_cover <- args$soil_cover
  # The RothC response is undefined at -18.27 C and only applies above that
  # lower bound. Evaluating the expression below the vertical asymptote wraps
  # it back to values near 47.91 instead of zero decomposition.
  a <- dplyr::if_else(
    temp_c <= -18.27,
    0,
    47.91 / (1 + exp(106.06 / (temp_c + 18.27)))
  )
  # Max topsoil-moisture deficit, matching the source implementation's
  # modifying factors: canonical RothC-26.3 additionally divides this by a
  # bare-soil factor (1.8 bare / 1.0 covered), but the source implementation
  # omits it and folds cover into the c factor below, so we match it.
  max_tsmd <- soil_depth_m *
    100 *
    (-(20 + 1.3 * clay_eff - 0.01 * clay_eff^2)) /
    23
  b <- .rothc_moisture_factor(water_minus_pet_mm, max_tsmd)
  cover_factor <- 0.6 + 0.4 * (1 - soil_cover)
  mean(a * b * cover_factor, na.rm = TRUE)
}

#' Compute the ICBM annual climate rate modifier.
#'
#' @description
#' Annual ICBM re_clim rate-modifying factor: a Ratkowsky-type temperature
#' response and a piecewise volumetric-moisture response, multiplied and
#' rescaled to the Swedish Ultuna reference site, averaged over the supplied
#' series.
#'
#' @param temp_c Numeric soil (or air-proxy) temperature series (degrees
#'   Celsius).
#' @param theta Numeric volumetric soil water content series (fraction).
#' @param t_field Field-capacity volumetric water content (fraction).
#' @param t_wilt Wilting-point volumetric water content (fraction).
#' @param porosity Soil porosity (fraction).
#' @return The annual mean of the monthly re_clim values (a single numeric).
#' @source Katterer, T., Reichstein, M., Andren, O. & Lomander, A. (1998).
#'   Temperature dependence of organic matter decomposition.
#'   \doi{10.1007/s003740050430}. Normalization and piecewise moisture form as
#'   implemented in the canonical reclim package.
#' @export
#' @examples
#' soc_rate_modifier_icbm(
#'   temp_c = c(5, 15, 25),
#'   theta = c(0.20, 0.25, 0.30),
#'   t_field = 0.30,
#'   t_wilt = 0.10,
#'   porosity = 0.45
#' )
soc_rate_modifier_icbm <- function(temp_c, theta, t_field, t_wilt, porosity) {
  args <- .soc_recycle_inputs(
    temp_c = temp_c,
    theta = theta,
    t_field = t_field,
    t_wilt = t_wilt,
    porosity = porosity
  )
  temp_c <- args$temp_c
  # Flag: the (T - Tmin)^2 / (30 - Tmin)^2 normalization (=1 at 30 C) is taken
  # from the reclim implementation, not the printed Katterer (1998) equation;
  # the test asserts re_temp == 1 at temp_c == 30.
  re_temp <- dplyr::if_else(
    temp_c < -3.78,
    0,
    (temp_c - (-3.78))^2 / (30 - (-3.78))^2
  )
  re_wat <- .icbm_moisture_factor(
    args$theta,
    args$t_field,
    args$t_wilt,
    args$porosity
  )
  mean(re_temp * re_wat / 0.1056855, na.rm = TRUE)
}

#' Compute the AMG (AMGv2) annual climate rate modifier.
#'
#' @description
#' Annual AMGv2 climate rate-modifying factor: the logistic temperature
#' function f(T) normalized to 1 at the 15 degree reference and the logistic
#' moisture function f(H) of the annual water balance, multiplied and averaged
#' over the supplied series.
#'
#' @param temp_c Numeric mean annual air temperature series (degrees Celsius).
#' @param water_balance_mm Numeric annual water balance series (precipitation
#'   plus irrigation minus potential evapotranspiration, mm).
#' @return The annual mean of the f(T) * f(H) product (a single numeric).
#' @source Clivot, H., Mouny, J.-C., Duparque, A., Dinh, J.-L., Denoroy, P.,
#'   ... Mary, B. (2019). Modeling soil organic carbon evolution in long-term
#'   arable experiments with AMG model. \doi{10.1016/j.envsoft.2019.04.004};
#'   temperature form from Saffih-Hdadi, K. & Mary, B. (2008).
#'   \doi{10.1016/j.soilbio.2007.08.022}.
#' @export
#' @examples
#' soc_rate_modifier_amg(
#'   temp_c = c(8, 15, 22),
#'   water_balance_mm = c(-100, 0, 200)
#' )
soc_rate_modifier_amg <- function(temp_c, water_balance_mm) {
  args <- .soc_recycle_inputs(
    temp_c = temp_c,
    water_balance_mm = water_balance_mm
  )
  f_t <- .amg_temperature_factor(args$temp_c)
  f_h <- .amg_moisture_factor(args$water_balance_mm)
  mean(f_t * f_h, na.rm = TRUE)
}

#' Compute the Century DEFAC annual climate rate modifier.
#'
#' @description
#' Annual Century DEFAC rate-modifying factor: the original monthly-Century
#' Poisson temperature factor (which is 1 at the 35 degree optimum) and the
#' precipitation-over-evapotranspiration logistic moisture factor, multiplied
#' and averaged over the supplied series.
#'
#' Both terms are SoilR's, and so is their pairing. Sierra et al. (2012)
#' Table 1 lists two Century temperature functions: \code{fT.Century1},
#' attributed to Burke et al. (2003), and \code{fT.Century2}, attributed to
#' Adair et al. (2008), which is the same expression multiplied by 3.439.
#' This function implements \code{fT.Century1}, which carries no such
#' prefactor; the moisture term is \code{fW.Century} verbatim; and
#' \code{fT.Century1 * fW.Century} is exactly the climate decomposition index
#' Sierra et al. compute in their own Sect. 4.4. The rate constants this
#' modifier scales are SoilR's Century defaults as well
#' (\code{whep::soc_turnover_params}: 0.094, 0.35, 0.14, 0.0038 and 0.00013
#' per week for the structural, metabolic, active, slow and passive pools),
#' so rates and modifier come from one implementation rather than two.
#'
#' What that does NOT establish is the calibration basis of the weekly rates
#' themselves: whether Parton et al. (1987) publishes them as the maxima
#' reached at DEFAC = 1. If they are not, every Century stock is biased high.
#' That question needs the paper and is open as whep#345.
#'
#' @param temp_c Numeric monthly air (or soil-surface) temperature series
#'   (degrees Celsius).
#' @param precip_mm Numeric monthly precipitation series (mm).
#' @param pet_mm Numeric monthly potential evapotranspiration series (mm).
#' @return The annual mean of the temperature-by-moisture product (a single
#'   numeric).
#' @source Parton, W. J., Schimel, D. S., Cole, C. V. & Ojima, D. S. (1987).
#'   \doi{10.2136/sssaj1987.03615995005100050015x}; SoilR implementation:
#'   Sierra, C. A., Mueller, M. & Trumbore, S. E. (2012).
#'   \doi{10.5194/gmd-5-1045-2012}. Temperature function
#'   (\code{fT.Century1}): Burke, I., Kaye, J., Bird, S., Hall, S.,
#'   McCulley, R. & Sommerville, G. (2003). Evaluating and testing models of
#'   terrestrial biogeochemistry: the role of temperature in controlling
#'   decomposition. In *Models in Ecosystem Science*, Princeton University
#'   Press. The 3.439-scaled variant \code{fT.Century2}, which this function
#'   does NOT implement: Adair, E., Parton, W., Del Grosso, S., Silver, W.,
#'   Harmon, M., Hall, S., Burke, I. & Hart, S. (2008).
#'   \doi{10.1111/j.1365-2486.2008.01674.x}.
#' @export
#' @examples
#' soc_rate_modifier_century(
#'   temp_c = c(15, 25, 35),
#'   precip_mm = c(40, 60, 80),
#'   pet_mm = c(50, 70, 90)
#' )
soc_rate_modifier_century <- function(temp_c, precip_mm, pet_mm) {
  args <- .soc_recycle_inputs(
    temp_c = temp_c,
    precip_mm = precip_mm,
    pet_mm = pet_mm
  )
  t_factor <- .century_temperature_factor(args$temp_c)
  w_factor <- 1 / (1 + 30 * exp(-8.5 * (args$precip_mm / args$pet_mm)))
  mean(t_factor * w_factor, na.rm = TRUE)
}

#' Compute the LPJmL annual decomposition response.
#'
#' @description
#' Annual mean of LPJmL's per-time-step decomposition response: a modified
#' Arrhenius temperature function after Lloyd and Taylor (1994), multiplied by a
#' cubic function of the soil's degree of saturation, and **capped at 1**.
#'
#' Three properties matter when reading the result. The temperature term is
#' normalised so that it is exactly 1 at 10 degrees Celsius, which is what the
#' "at 10 degrees" in LPJmL's rate constants refers to. The moisture term is not
#' normalised at all and peaks at 0.937. And the cap is imposed by LPJmL's
#' source rather than by its published equations: it binds from about 10.7
#' degrees at optimal moisture, so every warm, well-watered cell returns exactly
#' 1 and the fast pool cannot turn over faster than its nominal rate. The cap is
#' applied per time step, before averaging, because capping the mean is a
#' different function.
#'
#' @param temp_soil_c Numeric soil temperature series (degrees Celsius). LPJmL
#'   drives this with per-layer **soil** temperature, not air temperature; the
#'   two differ in both damping and lag, so supplying air temperature is a
#'   substitution the caller is making, not a detail.
#' @param theta Numeric series of the soil's degree of saturation (0-1), as
#'   LPJmL's fractional soil water content reports it. Use it raw; it is already
#'   a saturation fraction, not a volumetric content needing a porosity divisor.
#' @return The annual mean of the capped temperature-by-moisture product (a
#'   single numeric).
#' @source Schaphoff, S. et al. (2018). LPJmL4 - a dynamic global vegetation
#'   model with managed land - Part 1: Model description. *Geoscientific Model
#'   Development*, 11, 1343-1375. \doi{10.5194/gmd-11-1343-2018}, Eq. 45
#'   (temperature) and Eq. 96 (moisture); temperature form after Lloyd, J. &
#'   Taylor, J. A. (1994). \doi{10.2307/2389824}. The cap at 1 is in LPJmL's
#'   source (\code{src/soil/littersom.c}) and not in the published equations.
#' @export
#' @examples
#' soc_rate_modifier_lpjml(
#'   temp_soil_c = c(2, 12, 22),
#'   theta = c(0.3, 0.5, 0.6)
#' )
soc_rate_modifier_lpjml <- function(temp_soil_c, theta) {
  args <- .soc_recycle_inputs(
    temp_soil_c = temp_soil_c,
    theta = theta
  )
  g <- .lpjml_temperature_factor(args$temp_soil_c)
  f <- .lpjml_moisture_factor(args$theta)
  mean(pmin(pmax(g * f, 0), 1), na.rm = TRUE)
}

# -- Private helpers ----------------------------------------------------------

.soc_recycle_inputs <- function(...) {
  args <- list(...)
  bad <- !vapply(args, is.numeric, logical(1L))
  if (any(bad)) {
    cli::cli_abort(
      "SOC climate inputs must be numeric: {.arg {names(args)[bad]}}.",
      class = "whep_soc_climate_input"
    )
  }
  tryCatch(
    do.call(vctrs::vec_recycle_common, args),
    error = function(err) {
      cli::cli_abort(
        "SOC climate inputs must have equal length or length 1.",
        class = "whep_soc_climate_input",
        parent = err
      )
    }
  )
}

.check_soc_depth <- function(soil_depth_m) {
  valid <- is.numeric(soil_depth_m) &&
    length(soil_depth_m) == 1L &&
    is.finite(soil_depth_m) &&
    soil_depth_m > 0
  if (!isTRUE(valid)) {
    cli::cli_abort(
      "{.arg soil_depth_m} must be a single finite positive number.",
      class = "whep_soc_climate_input"
    )
  }
}

.check_max_tsmd <- function(max_tsmd) {
  if (!is.numeric(max_tsmd)) {
    cli::cli_abort(
      "{.arg max_tsmd} must be numeric.",
      class = "whep_soc_climate_input"
    )
  }
  present <- max_tsmd[!is.na(max_tsmd)]
  if (any(is.nan(max_tsmd)) || any(!is.finite(present) | present >= 0)) {
    cli::cli_abort(
      "{.arg max_tsmd} must be finite and strictly negative.",
      class = "whep_soc_climate_input"
    )
  }
}

.rothc_moisture_factor <- function(water_minus_pet_mm, max_tsmd) {
  .check_max_tsmd(max_tsmd)
  scalar_floor <- is.numeric(max_tsmd) && length(max_tsmd) == 1L
  args <- .soc_recycle_inputs(
    water_minus_pet_mm = water_minus_pet_mm,
    max_tsmd = max_tsmd
  )
  wmp <- args$water_minus_pet_mm
  floor_eff <- if (scalar_floor) max_tsmd else args$max_tsmd
  if (length(wmp) == 0L) {
    return(numeric(0L))
  }
  tsmd <- .rothc_accumulate_tsmd(wmp, floor_eff)
  threshold <- 0.444 * floor_eff
  b <- dplyr::if_else(
    tsmd > threshold,
    1,
    0.2 + 0.8 * (floor_eff - tsmd) / (floor_eff - threshold)
  )
  pmax(b, 0.2)
}

.rothc_accumulate_tsmd <- function(water_minus_pet_mm, max_tsmd) {
  scalar_floor <- is.numeric(max_tsmd) && length(max_tsmd) == 1L
  args <- .soc_recycle_inputs(
    water_minus_pet_mm = water_minus_pet_mm,
    max_tsmd = max_tsmd
  )
  wmp <- args$water_minus_pet_mm
  if (length(wmp) == 0L) {
    return(numeric(0L))
  }
  # Running monthly topsoil moisture deficit (mm, <= 0): start at min(P-PET, 0)
  # then carry the previous month's deficit forward, floored at max_tsmd (the
  # most negative attainable deficit).
  if (scalar_floor) {
    init <- min(wmp[[1L]], 0)
    return(purrr::accumulate(
      wmp[-1L],
      \(prev, balance) max(min(prev + balance, 0), max_tsmd),
      .init = max(init, max_tsmd)
    ))
  }
  floors <- args$max_tsmd
  init <- max(min(wmp[[1L]], 0), floors[[1L]])
  purrr::accumulate2(
    wmp[-1L],
    floors[-1L],
    \(prev, balance, floor_i) max(min(prev + balance, 0), floor_i),
    .init = init
  )
}

.check_icbm_t_wilt <- function(t_wilt) {
  if (!is.numeric(t_wilt)) {
    cli::cli_abort(
      "{.arg t_wilt} must be numeric.",
      class = "whep_soc_climate_input"
    )
  }
  present <- t_wilt[!is.na(t_wilt) | is.nan(t_wilt)]
  if (any(!is.finite(present) | present <= 0)) {
    cli::cli_abort(
      "{.arg t_wilt} must be finite and strictly positive.",
      class = "whep_soc_climate_input"
    )
  }
}

.icbm_moisture_factor <- function(theta, t_field, t_wilt, porosity) {
  .check_icbm_t_wilt(t_wilt)
  args <- .soc_recycle_inputs(
    theta = theta,
    t_field = t_field,
    t_wilt = t_wilt,
    porosity = porosity
  )
  theta <- args$theta
  t_field <- args$t_field
  t_wilt <- args$t_wilt
  porosity <- args$porosity
  if (length(theta) == 0L) {
    return(numeric(0L))
  }
  rs <- 0.5
  topt <- 0.2 + 1.26 * t_field^2.03
  tth <- 0.0965 * log(t_wilt) + 0.3
  lo <- pmin.int(topt, t_field)
  hi <- pmax.int(topt, t_field)
  re_wat <- data.table::fcase(
    theta < tth ,                          0 ,
    theta < lo  , (theta - tth) / (lo - tth) ,
    theta <= hi ,                          1 ,
    default = 1 - (1 - rs) * (theta - hi) / (porosity - hi)
  )
  pmax.int(pmin.int(re_wat, 1), 0)
}

.amg_temperature_factor <- function(temp_c) {
  # Flag: the AMGv2 SI text-layer dropped the unary minus signs inside exp();
  # the bT exponent sign is reconstructed POSITIVE so that f(T) == 1 at the
  # stated T_Ref = 15 C normalization. The test asserts f_t == 1 at 15 C.
  a_t <- 25
  c_t <- 0.120
  t_ref <- 15
  b_t <- (a_t - 1) * exp(c_t * t_ref)
  dplyr::if_else(temp_c < 0, 0, a_t / (1 + b_t * exp(-c_t * temp_c)))
}

.amg_moisture_factor <- function(water_balance_mm) {
  a_h <- 0.03
  b_h <- 5.247
  1 / (1 + a_h * exp(-b_h * water_balance_mm / 1000))
}

# SoilR's `fT.Century1` (Burke et al. 2003). It needs no normalising constant:
# writing r for the ratio below, d(log f)/dr = 0.2 * (1/r - r^1.62), which
# vanishes only at r = 1, so the factor peaks at exactly 1.000 at t_opt. The
# 3.439 prefactor belongs to the sibling `fT.Century2` (Adair et al. 2008) and
# is not a coefficient dropped from this one (whep#345).
.century_temperature_factor <- function(temp_c) {
  t_max <- 45
  t_opt <- 35
  # DEFAC has no temperature response above t_max. Without this lower clamp,
  # temperatures above 45 C raise a negative ratio to a fractional power and
  # produce NaN.
  ratio <- pmax((t_max - temp_c) / (t_max - t_opt), 0)
  out <- ratio^0.2 * exp((0.2 / 2.63) * (1 - ratio^2.63))
  dplyr::if_else(is.infinite(temp_c) & temp_c < 0, 0, out)
}

# LPJmL's modified Arrhenius temperature response (Schaphoff et al. 2018 Eq. 45,
# src/soil/temp_response.c). The 10 added to temp_response is what makes g(10)
# exactly 1. Above 40 degrees the response is held flat and below -15 it is
# zero, both as the source does; the expression itself is unbounded above and
# reaches 4.26 at 30 degrees.
.lpjml_temperature_factor <- function(temp_soil_c) {
  dplyr::if_else(
    temp_soil_c < -15,
    0,
    exp(308.56 * (1 / 56.02 - 1 / (pmin(temp_soil_c, 40) + 46.02)))
  )
}

# Cubic in the degree of saturation (Schaphoff et al. 2018 Eq. 96, constants
# from include/soil.h). Not normalised: it peaks at 0.937 near saturation 0.64
# and falls to 0.040 dry and 0.023 waterlogged.
.lpjml_moisture_factor <- function(theta) {
  0.04021601 -
    5.00505434 * theta^3 +
    4.26937932 * theta^2 +
    0.71890122 * theta
}

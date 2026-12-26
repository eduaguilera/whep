# MANNER process-based ammonia-volatilisation model (Module C, Task C4),
# ported from the MANNER implementation of an earlier regional historical
# reconstruction.
#
# This module is a PURE, TESTABLE function: it takes driver values as
# arguments and returns an NH3-N loss. It does not read any gridded
# NetCDF/raster itself and does not need population/deposition/HYDE data.
# Wiring real gridded drivers (windspeed, soil pH, application technique by
# era) into this function is out of scope for this task; a later task
# (Module C's N-input assembly) supplies those.

#' Estimate ammonia-N volatilisation with the MANNER process-based model.
#'
#' @description
#' Ports the MANNER (Nicholson et al. 2013) process-based ammonia
#' volatilisation model. Dispatches on `fertiliser` to one of two
#' independent paths: a synthetic-fertiliser path (`"Urea"`, `"AN"`,
#' `"CAN"`, `"AS"`) driven by soil pH, application rate, rainfall and
#' temperature, and an organic-manure path (`"cattle_slurry"`,
#' `"pig_slurry"`, `"FYM"`, `"poultry_manure"`, `"urban"`) driven by
#' rainfall, temperature, wind speed, application technique, system
#' (arable/grassland) and incorporation delay.
#'
#' @details
#' The organic path's `inorganic_n_fraction` lookup ([manure_inorganic_n]) maps
#' `manure_type` to its ammoniacal `manure_stream` (`"Liquid"` for
#' `"cattle_slurry"`/`"pig_slurry"`, `"Solid"` for `"FYM"`/`"poultry_manure"`)
#' and reads that stream's fraction for the actual `species` driver supplied by
#' the caller. This matches the source implementation, which maps every species'
#' solid stream to the FYM MANNER class yet looks the inorganic-N fraction up
#' per real species. When `species` is omitted it falls back to the manure
#' type's default species (Cattle for `"cattle_slurry"`/`"FYM"`, Pigs for
#' `"pig_slurry"`, Poultry for `"poultry_manure"`). `"urban"` bypasses this
#' lookup entirely: it fixes `inorganic_n_fraction = 0.5` regardless of species,
#' matching the source implementation. For the AG availability and incorporation
#' factors, `"urban"` maps to the FYM manure class, as the source coefficient
#' table does, including the 0.4 Org_ef correction.
#'
#' The synthetic path's temperature factor (Misselbrook et al. 2004,
#' doi:10.1079/SUM2004280) is an exponential scaled on UK monthly
#' temperatures. It is capped at 1, as the UK ammonia inventory that runs
#' this model caps it (Misselbrook et al. 2015, Inventory of Ammonia
#' Emissions from UK Agriculture 2014). Without the cap, warm application
#' months returned emission factors above 1. With it, `ef` never exceeds the
#' fertiliser's `max_nh3` in [manner_params].
#'
#' Two forms of that factor exist. Urea always takes the absolute form,
#' `exp(0.1386 (temp_c - 8.4)) / 3`; CAN always takes the anomaly form,
#' `exp(0.2197225 (temp_c - temp_c_annual_mean)) / 3`. AN and AS depend on
#' `temp_method`:
#' * `"misselbrook_2004"` (default): AN takes the anomaly form on every soil,
#'   and AS takes the anomaly form on non-calcareous soils and the absolute
#'   form on calcareous soils (`soil_ph > 7`). This is the assignment of
#'   Misselbrook et al. (2004, p. 367): eq. 3 (anomaly) "for AN and other N
#'   to all soils and AS/DAP to non-calcareous soils", eq. 4 (absolute) "for
#'   urea and UAN to all soils and AS/DAP to calcareous soils". The UK
#'   inventory agrees for AS, which it treats on calcareous soils "as for
#'   urea" (Misselbrook et al. 2015, notes to Table A11).
#' * `"source_port"`: the forms of the regional implementation this model was
#'   ported from. AN takes the absolute form, and AS takes the anomaly form on
#'   every soil.
#'
#' @param n_applied_t Numeric, nitrogen applied (t).
#' @param fertiliser One of `"Urea"`, `"AN"`, `"CAN"`, `"AS"` (synthetic
#'   path) or `"cattle_slurry"`, `"pig_slurry"`, `"FYM"`,
#'   `"poultry_manure"`, `"urban"` (organic path).
#' @param drivers A named list of driver values. Synthetic path: `soil_ph`
#'   (numeric soil pH), `rate_kg_ha` (numeric N application rate, kg N/ha),
#'   `rainfall_mm` (numeric period precipitation, mm), `irrigated`
#'   (logical), `temp_c` (numeric application-period temperature, deg C),
#'   `temp_c_annual_mean` (numeric annual mean temperature, deg C; not
#'   used for Urea). Organic path: `rainfall_mm`, `irrigated`,
#'   `windspeed_ms` (numeric wind speed, m/s), `technique` (one of the six
#'   [manner_params] `technique` keys), `system` (`"Arable"` or
#'   `"Grassland"`), `temp_c`, `incorporation_delay_h` (numeric hours
#'   between surface application and soil incorporation, or `Inf`/`NA` for
#'   no incorporation), `species` (optional; one of the eight
#'   [manure_inorganic_n] species, used only to look up
#'   `inorganic_n_fraction`; when omitted it falls back to the manure type's
#'   default species, and it is ignored entirely for `"urban"`).
#' @param example If `TRUE`, return a small fixture instead of computing
#'   from drivers. Defaults to `FALSE`.
#' @param temp_method Synthetic path only: which temperature-equation form AN
#'   and AS use, `"misselbrook_2004"` (default) or `"source_port"`. See
#'   Details.
#' @return A tibble with `n_applied_t`, `ef` (realised emission factor),
#'   `nh3_n_t` and `method_manner`. The synthetic path also returns
#'   `method_manner_temp`, the `temp_method` used.
#' @export
#' @examples
#' calculate_manner_nh3(example = TRUE)
calculate_manner_nh3 <- function(
  n_applied_t = NULL,
  fertiliser = NULL,
  drivers = list(),
  example = FALSE,
  temp_method = c("misselbrook_2004", "source_port")
) {
  if (isTRUE(example)) {
    return(.example_manner_nh3())
  }
  if (missing(temp_method)) {
    temp_method <- "misselbrook_2004"
  } else if (
    !is.character(temp_method) ||
      length(temp_method) != 1L ||
      !(temp_method == "misselbrook_2004" || temp_method == "source_port")
  ) {
    temp_method <- rlang::arg_match(temp_method)
  }
  if (
    is.character(fertiliser) &&
      length(fertiliser) == 1L &&
      !is.na(fertiliser) &&
      (fertiliser == "Urea" ||
        fertiliser == "AN" ||
        fertiliser == "CAN" ||
        fertiliser == "AS")
  ) {
    .manner_synthetic(n_applied_t, fertiliser, drivers, temp_method)
  } else if (
    is.character(fertiliser) &&
      length(fertiliser) == 1L &&
      !is.na(fertiliser) &&
      (fertiliser == "cattle_slurry" ||
        fertiliser == "pig_slurry" ||
        fertiliser == "FYM" ||
        fertiliser == "poultry_manure" ||
        fertiliser == "urban")
  ) {
    .manner_organic(n_applied_t, fertiliser, drivers)
  } else {
    cli::cli_abort(c(
      "Unknown {.arg fertiliser} value {.val {fertiliser}}.",
      i = "Synthetic: {.val Urea}, {.val AN}, {.val CAN}, {.val AS}.",
      i = paste0(
        "Organic: {.val cattle_slurry}, {.val pig_slurry}, {.val FYM}, ",
        "{.val poultry_manure}, {.val urban}."
      )
    ))
  }
}

#' Estimate ammonia-N volatilisation with MANNER's gross-default technique
#' and incorporation-delay blend.
#'
#' @description
#' A thin wrapper around [calculate_manner_nh3()]'s organic-manure path that
#' fills in `technique` and `incorporation_delay_h` from
#' [manner_default_technique_mix] instead of requiring them as caller-
#' supplied drivers. It calls [calculate_manner_nh3()] once per row of
#' [manner_default_technique_mix] and combines the results into a single
#' share-weighted emission factor. Use this only where real per-cell/per-era
#' application-technique survey data does not exist (see Details).
#'
#' @details
#' [manner_default_technique_mix] is a deliberate, permanent gross-
#' assumption default, not a region/era-specific survey. It fixes
#' `technique = "Broadcast"` on every row, matching the production MANNER run
#' of the earlier regional historical reconstruction this model is ported
#' from, which itself applies the Broadcast application-technique factor
#' unconditionally to its whole national run, with no region/era
#' variation.
#' For incorporation delay, it blends four of
#' [manner_incorporation_factor]'s `delay_bin` categories in equal 25%
#' shares: 25% of applied nitrogen assumed never incorporated
#' (`incorporation_delay_h = NA`, matching how [calculate_manner_nh3()]
#' treats a missing delay as `"No incorporation"`), 25% incorporated within
#' 2 hours (`incorporation_delay_h = 2`), 25% within 12-24 hours
#' (`incorporation_delay_h = 24`) and 25% within 1-2 days
#' (`incorporation_delay_h = 48`). Only `ef` and `nh3_n_t` are
#' share-weighted across the four blend calls; `n_applied_t` is carried
#' through as-is, not re-weighted, since the full `n_applied_t` is assumed
#' split across the four incorporation-delay scenarios rather than
#' quadruplicated.
#'
#' @param n_applied_t Numeric, nitrogen applied (t).
#' @param fertiliser One of `"cattle_slurry"`, `"pig_slurry"`, `"FYM"`,
#'   `"poultry_manure"`, `"urban"` (the [calculate_manner_nh3()]
#'   organic-manure path; the gross default only applies there).
#' @param drivers A named list of driver values, as in
#'   [calculate_manner_nh3()]'s organic path, EXCEPT `technique` and
#'   `incorporation_delay_h` are neither required nor used (they come from
#'   [manner_default_technique_mix] instead).
#' @param example If `TRUE`, return a small fixture instead of computing
#'   from drivers. Defaults to `FALSE`.
#' @return A tibble with `n_applied_t`, `ef` (share-weighted realised
#'   emission factor), `nh3_n_t` and `method_manner`.
#' @export
#' @examples
#' calculate_manner_nh3_default(example = TRUE)
calculate_manner_nh3_default <- function(
  n_applied_t = NULL,
  fertiliser = NULL,
  drivers = list(),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_manner_nh3_default())
  }
  .manner_default_valid_fert(fertiliser)
  tbl <- .manner_get_tables()
  manure_key <- if (fertiliser == "urban") "FYM" else fertiliser
  ag <- .manner_ag(manure_key, drivers)
  rain_cls <- .manner_rainfall_class(drivers$rainfall_mm, drivers$irrigated)
  wind_cls <- .manner_windspeed_class(drivers$windspeed_ms)
  rain_wet <- tbl$rainfall_wet[[rain_cls]]
  wind_fac <- tbl$windspeed[[wind_cls]]
  sys_fac <- .manner_system_factor(drivers$system)
  mix <- tbl$default_mix[[manure_key]]
  ef_i <- ((((rain_wet * ag) * mix$tech) * wind_fac) * sys_fac) * mix$inc
  if (manure_key == "FYM") {
    ef_i <- ef_i * 0.4
  }
  inorg <- .manner_inorganic_n_fraction(fertiliser, drivers$species)
  ef <- sum(ef_i * mix$shares)
  nh3_n_t <- ef * n_applied_t * inorg
  if (length(n_applied_t) == 1L && length(ef) == 1L && length(nh3_n_t) == 1L) {
    return(tibble::new_tibble(
      list(
        n_applied_t = n_applied_t,
        ef = ef,
        nh3_n_t = nh3_n_t,
        method_manner = tbl$method_def[[fertiliser]]
      ),
      nrow = 1L
    ))
  }
  tibble::tibble(
    n_applied_t = n_applied_t,
    ef = ef,
    nh3_n_t = nh3_n_t,
    method_manner = tbl$method_def[[fertiliser]]
  )
}

# ---- Private helpers: cached lookup tables -----------------------------

.manner_cache <- new.env(parent = emptyenv())

.manner_get_tables <- function() {
  tbl <- .manner_cache$tables
  if (!is.null(tbl)) {
    return(tbl)
  }
  tbl <- .manner_build_tables()
  .manner_cache$tables <- tbl
  tbl
}

.manner_cat_vec <- function(params, cat_name) {
  sub <- params[params$category == cat_name, , drop = FALSE]
  stats::setNames(as.numeric(sub$factor), sub$key)
}

.manner_build_tables <- function() {
  params <- whep::manner_params
  ph_rows <- params[params$category == "ph", , drop = FALSE]
  ph_list <- lapply(
    split(ph_rows, ph_rows$key),
    \(df) stats::setNames(as.numeric(df$factor), df$sub_key)
  )

  rate_df <- whep::manner_rate_factor
  rate_list <- lapply(split(rate_df, rate_df$fertiliser), \(df) {
    lapply(
      split(df, df$soil_type),
      \(s) stats::setNames(as.numeric(s$factor), s$rate_bin)
    )
  })

  rain_df <- whep::manner_rain_factor
  rain_list <- lapply(split(rain_df, rain_df$fertiliser), \(df) {
    lapply(
      split(df, df$ph_class),
      \(s) stats::setNames(as.numeric(s$factor), s$rainfall_class)
    )
  })

  inc_df <- whep::manner_incorporation_factor
  inc_list <- lapply(split(inc_df, inc_df$manure_type), \(df) {
    no_inc <- as.numeric(df$factor[df$delay_bin == "No incorporation"])
    fin <- df[!is.na(df$delay_hours), , drop = FALSE]
    ord <- order(fin$delay_hours)
    list(
      no_inc = no_inc,
      hours = as.numeric(fin$delay_hours[ord]),
      factors = as.numeric(fin$factor[ord])
    )
  })

  inorg_df <- whep::manure_inorganic_n
  inorg_list <- lapply(
    split(inorg_df, inorg_df$manure_stream),
    \(df) stats::setNames(as.numeric(df$inorganic_n_fraction), df$species)
  )

  tech_vec <- .manner_cat_vec(params, "technique")
  mix_df <- whep::manner_default_technique_mix
  mix_tech <- unname(tech_vec[mix_df$technique])
  mix_shares <- as.numeric(mix_df$share)
  mix_delays <- mix_df$incorporation_delay_h
  default_mix <- lapply(names(inc_list), \(mk) {
    entry <- inc_list[[mk]]
    inc_vals <- vapply(
      mix_delays,
      \(d) .manner_inc_from_entry(entry, d),
      numeric(1L)
    )
    list(tech = mix_tech, inc = inc_vals, shares = mix_shares)
  })
  names(default_mix) <- names(inc_list)

  synth_keys <- c("Urea", "AN", "CAN", "AS")
  org_keys <- c("cattle_slurry", "pig_slurry", "FYM", "poultry_manure", "urban")
  inc_cat <- .manner_cat_vec(params, "incorporation")

  list(
    ph = ph_list,
    max_nh3 = .manner_cat_vec(params, "max_nh3"),
    taller_crop = inc_cat[["TallerCrop"]],
    rainfall_wet = .manner_cat_vec(params, "rainfall_wet"),
    technique = tech_vec,
    windspeed = .manner_cat_vec(params, "windspeed"),
    rate = rate_list,
    rain = rain_list,
    inc = inc_list,
    inorg = inorg_list,
    default_mix = default_mix,
    method_synth = stats::setNames(
      paste0("manner_synthetic_", synth_keys),
      synth_keys
    ),
    method_org = stats::setNames(
      paste0("manner_organic_", org_keys),
      org_keys
    ),
    method_def = stats::setNames(
      paste0("manner_default_", org_keys),
      org_keys
    )
  )
}

.manner_inc_from_entry <- function(entry, incorporation_delay_h) {
  valid_na <- length(incorporation_delay_h) == 1L &&
    (is.numeric(incorporation_delay_h) || is.logical(incorporation_delay_h)) &&
    is.na(incorporation_delay_h) &&
    !is.nan(incorporation_delay_h)
  is_pos_inf <- is.numeric(incorporation_delay_h) &&
    length(incorporation_delay_h) == 1L &&
    !is.na(incorporation_delay_h) &&
    incorporation_delay_h == Inf
  if (valid_na || is_pos_inf) {
    return(entry$no_inc)
  }
  if (
    !is.numeric(incorporation_delay_h) ||
      length(incorporation_delay_h) != 1L ||
      !is.finite(incorporation_delay_h) ||
      incorporation_delay_h < 0
  ) {
    cli::cli_abort(c(
      "Missing or invalid {.field incorporation_delay_h} value {.val {incorporation_delay_h}}.",
      i = paste0(
        "Supply a nonnegative numeric delay in hours, {.val Inf}, ",
        "or {.val NA} for no incorporation."
      )
    ))
  }
  hrs <- entry$hours
  pos <- which(hrs >= incorporation_delay_h)
  if (length(pos) == 0L) {
    return(entry$factors[[length(hrs)]])
  }
  entry$factors[[pos[[1L]]]]
}

.manner_lookup_factor <- function(vec, key, field) {
  if (
    !is.character(key) ||
      length(key) != 1L ||
      is.na(key) ||
      !key %in% names(vec)
  ) {
    cli::cli_abort(c(
      "Unknown or missing {.field {field}} value {.val {key}}.",
      i = "Expected one of {.val {names(vec)}}."
    ))
  }
  vec[[key]]
}

# ---- Private helpers: synthetic-fertiliser path -----------------------

# Synthetic path: ef = ph * rate * max_nh3 * land_use * rain * temp.
.manner_synthetic <- function(n_applied_t, fertiliser, drivers, temp_method) {
  tbl <- .manner_get_tables()
  ph_class <- .manner_ph_class(drivers$soil_ph)
  soil_type <- if (ph_class == "other pH") "calcareous" else "non-calcareous"
  rate_bin <- .manner_rate_bin(drivers$rate_kg_ha)
  rain_cls <- .manner_rainfall_class(drivers$rainfall_mm, drivers$irrigated)
  ef <- tbl$ph[[fertiliser]][[ph_class]] *
    tbl$rate[[fertiliser]][[soil_type]][[rate_bin]] *
    tbl$max_nh3[[fertiliser]] *
    tbl$taller_crop *
    tbl$rain[[fertiliser]][[ph_class]][[rain_cls]] *
    .manner_synth_temp_factor(fertiliser, ph_class, drivers, temp_method)
  if (length(n_applied_t) == 1L && length(ef) == 1L) {
    return(tibble::new_tibble(
      list(
        n_applied_t = n_applied_t,
        ef = ef,
        nh3_n_t = ef * n_applied_t,
        method_manner = tbl$method_synth[[fertiliser]],
        method_manner_temp = temp_method
      ),
      nrow = 1L
    ))
  }
  tibble::tibble(
    n_applied_t = n_applied_t,
    ef = ef,
    nh3_n_t = ef * n_applied_t,
    method_manner = tbl$method_synth[[fertiliser]],
    method_manner_temp = temp_method
  )
}

# pH class shared by ph_factor, rate_factor's soil-type axis and
# rain_factor: soil_ph <= 7 -> "pH<7" (also "non-calcareous" for the rate
# table), otherwise "other pH" (also "calcareous").
.manner_ph_class <- function(soil_ph) {
  if (!is.numeric(soil_ph) || length(soil_ph) != 1L || !is.finite(soil_ph)) {
    cli::cli_abort(c(
      "Missing or invalid {.field soil_ph} value {.val {soil_ph}}.",
      i = "Supply a single finite numeric {.field soil_ph}."
    ))
  }
  if (soil_ph <= 7) "pH<7" else "other pH"
}

# Application-rate bin (kg N/ha), read top-to-bottom against decreasing
# thresholds.
.manner_rate_bin <- function(rate_kg_ha) {
  if (length(rate_kg_ha) == 1L) {
    if (is.na(rate_kg_ha)) {
      return("0-30")
    }
    if (rate_kg_ha > 200) {
      return(">200")
    }
    if (rate_kg_ha > 180) {
      return("180-200")
    }
    if (rate_kg_ha > 150) {
      return("150-180")
    }
    if (rate_kg_ha > 120) {
      return("120-150")
    }
    if (rate_kg_ha > 90) {
      return("90-120")
    }
    if (rate_kg_ha > 60) {
      return("60-90")
    }
    if (rate_kg_ha > 30) {
      return("30-60")
    }
    return("0-30")
  }
  data.table::fcase(
    rate_kg_ha > 200 ,
    ">200"           ,
    rate_kg_ha > 180 ,
    "180-200"        ,
    rate_kg_ha > 150 ,
    "150-180"        ,
    rate_kg_ha > 120 ,
    "120-150"        ,
    rate_kg_ha > 90  ,
    "90-120"         ,
    rate_kg_ha > 60  ,
    "60-90"          ,
    rate_kg_ha > 30  ,
    "30-60"          ,
    default = "0-30"
  )
}

# Temperature factor: an absolute form against a fixed reference
# (8.4 deg C) or an anomaly form against the cell/region annual mean
# temperature; .manner_temp_absolute() picks which (whep#1370).
# Capped at 1 (whep#1333): the exponential was scaled on UK monthly
# temperatures (Misselbrook et al. 2004, doi:10.1079/SUM2004280) and grows
# without bound outside them, returning ef above 1 at warm temperatures. The
# UK ammonia inventory, which runs this model, applies the modifier "with the
# maximum value constrained to 1" (Misselbrook et al. 2015, "Inventory of
# Ammonia Emissions from UK Agriculture 2014", Defra contract SCF0102,
# notes to Table A11, https://uk-air.defra.gov.uk/reports/cat07/1605231002_nh3inv2014_Final_20112015.pdf).
# With every other synthetic factor at or below 1, ef stays at or below
# max_nh3.
.manner_synth_temp_factor <- function(
  fertiliser,
  ph_class,
  drivers,
  temp_method = "misselbrook_2004"
) {
  tc <- drivers$temp_c
  if (is.null(tc) || length(tc) == 0L || !is.numeric(tc)) {
    cli::cli_abort(c(
      "Missing or invalid {.field temp_c} for {.val {fertiliser}}.",
      i = "Supply numeric {.field temp_c} in {.arg drivers}."
    ))
  }
  raw <- if (.manner_temp_absolute(fertiliser, ph_class, temp_method)) {
    exp(0.1386 * (tc - 8.4)) / 3
  } else {
    tca <- drivers$temp_c_annual_mean
    if (is.null(tca) || length(tca) == 0L || !is.numeric(tca)) {
      cli::cli_abort(c(
        "Missing or invalid {.field temp_c_annual_mean} for {.val {fertiliser}}.",
        i = "Supply numeric {.field temp_c_annual_mean} in {.arg drivers} for anomaly-form fertilisers."
      ))
    }
    exp(0.2197225 * (tc - tca)) / 3
  }
  if (length(raw) == 1L && !is.na(raw)) {
    return(if (raw > 1) 1 else raw)
  }
  pmin(1, raw)
}

# Whether a fertiliser takes the absolute temperature form. Misselbrook et
# al. (2004, doi:10.1111/j.1475-2743.2004.tb00385.x, p. 367, read from the
# paper): eq. 4 (absolute) is "for urea and UAN to all soils and AS/DAP to
# calcareous soils"; eq. 3 (anomaly) is "for AN and other N to all soils and
# AS/DAP to non-calcareous soils". CAN counts as AN. The paper prints the
# eq. 3 slope as 0.21972225; 0.2197225 is ln(3) / 5, the "factor of
# approximately 3 for every 5 deg C" its text gives. "source_port" keeps
# the ported implementation: absolute for Urea and AN (whep#1370).
.manner_temp_absolute <- function(fertiliser, ph_class, temp_method) {
  if (temp_method == "source_port") {
    return(fertiliser == "Urea" || fertiliser == "AN")
  }
  fertiliser == "Urea" || (fertiliser == "AS" && ph_class == "other pH")
}

# ---- Private helpers: organic-manure path ------------------------------

# Organic path: Org_ef = rain_wet * AG * technique * windspeed * system *
# incorporation, with a 0.4 correction for the FYM manure class (FYM and
# urban, which maps to FYM); nh3_n_t also scales by the inorganic
# (ammoniacal) nitrogen fraction of the applied manure.
.manner_organic <- function(n_applied_t, fertiliser, drivers) {
  tbl <- .manner_get_tables()
  manure_key <- if (fertiliser == "urban") "FYM" else fertiliser
  ag <- .manner_ag(manure_key, drivers)
  rain_cls <- .manner_rainfall_class(drivers$rainfall_mm, drivers$irrigated)
  wind_cls <- .manner_windspeed_class(drivers$windspeed_ms)
  ef_raw <- tbl$rainfall_wet[[rain_cls]] *
    ag *
    .manner_lookup_factor(tbl$technique, drivers$technique, "technique") *
    tbl$windspeed[[wind_cls]] *
    .manner_system_factor(drivers$system) *
    .manner_inc_from_entry(tbl$inc[[manure_key]], drivers$incorporation_delay_h)
  ef <- if (manure_key == "FYM") ef_raw * 0.4 else ef_raw
  inorg <- .manner_inorganic_n_fraction(fertiliser, drivers$species)
  nh3_n_t <- ef * n_applied_t * inorg
  if (length(n_applied_t) == 1L && length(ef) == 1L && length(nh3_n_t) == 1L) {
    return(tibble::new_tibble(
      list(
        n_applied_t = n_applied_t,
        ef = ef,
        nh3_n_t = nh3_n_t,
        method_manner = tbl$method_org[[fertiliser]]
      ),
      nrow = 1L
    ))
  }
  tibble::tibble(
    n_applied_t = n_applied_t,
    ef = ef,
    nh3_n_t = nh3_n_t,
    method_manner = tbl$method_org[[fertiliser]]
  )
}

.manner_manure_coef <- c(
  cattle_slurry = 0.324,
  pig_slurry = 0.255,
  FYM = 0.683,
  poultry_manure = 0.523
)

.manner_dm_factor <- c(
  cattle_slurry = ((8.3 * 6) + 50.2) / 100,
  pig_slurry = ((8.3 * 5) + 50.2) / 100,
  FYM = ((8.3 * 6) + 50.2) / 100,
  poultry_manure = ((8.3 * 6) + 50.2) / 100
)

# AG = climate-and-manure-adjusted ammoniacal availability: AE (clamped
# climate factor) * manure_coef * dm_factor.
.manner_ag <- function(manure_key, drivers) {
  ae <- .manner_climate_factor_ae(drivers$rainfall_mm, drivers$temp_c)
  ae * .manner_manure_coef[[manure_key]] * .manner_dm_factor[[manure_key]]
}

# Climate factor AE, precipitation-banded, clamped to [0.6, 1.5].
.manner_climate_factor_ae <- function(precip_mm_period, temp_c) {
  if (length(precip_mm_period) == 1L && length(temp_c) == 1L) {
    raw <- if (is.na(precip_mm_period)) {
      0.0431 * temp_c + 1.5936
    } else if (precip_mm_period > 120) {
      0.0030 * temp_c + 0.3248
    } else if (precip_mm_period > 90) {
      0.0043 * temp_c + 0.4641
    } else if (precip_mm_period > 60) {
      0.0062 * temp_c + 0.6629
    } else if (precip_mm_period > 30) {
      0.0236 * temp_c + 0.8745
    } else if (precip_mm_period > 15) {
      0.0319 * temp_c + 1.1806
    } else {
      0.0431 * temp_c + 1.5936
    }
    if (is.na(raw)) {
      return(raw)
    }
    if (raw < 0.6) {
      return(0.6)
    }
    if (raw > 1.5) {
      return(1.5)
    }
    return(raw)
  }
  raw <- data.table::fcase(
    precip_mm_period > 120   ,
    0.0030 * temp_c + 0.3248 ,
    precip_mm_period > 90    ,
    0.0043 * temp_c + 0.4641 ,
    precip_mm_period > 60    ,
    0.0062 * temp_c + 0.6629 ,
    precip_mm_period > 30    ,
    0.0236 * temp_c + 0.8745 ,
    precip_mm_period > 15    ,
    0.0319 * temp_c + 1.1806 ,
    default = 0.0431 * temp_c + 1.5936
  )
  pmin(1.5, pmax(0.6, raw))
}

# Arable is drier/faster-drying than grassland (lower NH3 loss).
.manner_system_factor <- function(system) {
  if (identical(system, "Arable")) {
    return(0.85)
  }
  if (identical(system, "Grassland")) {
    return(1.15)
  }
  cli::cli_abort(c(
    "Unexpected or missing {.field system} value {.val {system}}.",
    i = "Expected {.val Arable} or {.val Grassland}."
  ))
}

.manner_stream_map <- c(
  cattle_slurry = "Liquid",
  pig_slurry = "Liquid",
  FYM = "Solid",
  poultry_manure = "Solid"
)

.manner_default_species <- c(
  cattle_slurry = "Cattle",
  pig_slurry = "Pigs",
  FYM = "Cattle",
  poultry_manure = "Poultry"
)

# Inorganic (ammoniacal) nitrogen fraction: "urban" is a fixed 0.5 override (as
# in the source implementation), independent of species; every other manure type
# looks up manure_inorganic_n at its ammoniacal stream (Liquid for the slurries,
# Solid for FYM/poultry) for the ACTUAL applied species. The source
# implementation maps every species' solid stream
# (Sheep/Horses/Goats/Donkeys_mules/Rabbits) to the FYM MANNER class but looks
# Manure_inorganic_N up per real species, so the caller-supplied species drives
# the fraction. species is NULL only when a direct caller omits it; then it
# falls back to the manure type's default species (Cattle slurry/FYM, Pigs
# slurry, Poultry manure) per the documented calculate_manner_nh3 Details
# mapping.
.manner_inorganic_n_fraction <- function(fertiliser, species) {
  if (fertiliser == "urban") {
    return(0.5)
  }
  if (is.null(species) || (length(species) == 1L && is.na(species))) {
    species <- .manner_default_species[[fertiliser]]
  }
  .manner_lookup_factor(
    .manner_get_tables()$inorg[[.manner_stream_map[[fertiliser]]]],
    species,
    "species"
  )
}

# ---- Private helpers: shared classification / lookup -------------------

# days_rain / wetness / rain_level classification shared by both paths.
.manner_rainfall_class <- function(rainfall_mm, irrigated) {
  if (length(rainfall_mm) == 1L && length(irrigated) <= 1L) {
    days_rain <- if (isTRUE(irrigated)) {
      30
    } else if (is.na(rainfall_mm)) {
      NA_real_
    } else {
      val <- rainfall_mm / 100 * 15
      if (val > 15) 15 else val
    }
    wet_idx <- if (is.na(days_rain)) {
      1L
    } else if (days_rain > 11) {
      3L
    } else if (days_rain > 5) {
      2L
    } else {
      1L
    }
    rain_idx <- if (is.na(rainfall_mm)) {
      0L
    } else if (rainfall_mm > 110) {
      6L
    } else if (rainfall_mm > 50) {
      3L
    } else {
      0L
    }
    return(.manner_rain_classes[[rain_idx + wet_idx]])
  }
  if (is.null(irrigated)) {
    irrigated <- FALSE
  }
  n_r <- length(rainfall_mm)
  n_i <- length(irrigated)
  if (n_r == 0L && n_i <= 1L) {
    return(character(0L))
  }
  if (n_r != n_i && n_r != 1L && n_i != 1L) {
    cli::cli_abort(c(
      "{.arg rainfall_mm} and {.arg irrigated} must have compatible lengths.",
      i = "Got lengths {n_r} and {n_i}."
    ))
  }
  if (n_r == 0L || n_i == 0L) {
    return(character(0L))
  }
  if (n_r == 1L && n_i > 1L) {
    rainfall_mm <- rep_len(rainfall_mm, n_i)
  } else if (n_i == 1L && n_r > 1L) {
    irrigated <- rep_len(irrigated, n_r)
  }
  is_irr <- !is.na(irrigated) & as.logical(irrigated)
  days_rain <- dplyr::if_else(
    is_irr,
    30,
    pmin(rainfall_mm / 100 * 15, 15)
  )
  wetness <- data.table::fcase(
    days_rain > 11 ,
    "wet"          ,
    days_rain > 5  ,
    "moderate"     ,
    default = "dry"
  )
  rain_level <- data.table::fcase(
    rainfall_mm > 110 ,
    "heavyrain"       ,
    rainfall_mm > 50  ,
    "lightrain"       ,
    default = "norain"
  )
  paste0(rain_level, wetness)
}

.manner_rain_classes <- c(
  "noraindry",
  "norainmoderate",
  "norainwet",
  "lightraindry",
  "lightrainmoderate",
  "lightrainwet",
  "heavyraindry",
  "heavyrainmoderate",
  "heavyrainwet"
)

.manner_windspeed_class <- function(windspeed_ms) {
  if (length(windspeed_ms) == 1L) {
    if (is.na(windspeed_ms)) {
      return("nowind")
    }
    if (windspeed_ms > 8) {
      return("strongwind")
    }
    if (windspeed_ms > 4) {
      return("moderawind")
    }
    return("nowind")
  }
  data.table::fcase(
    windspeed_ms > 8 ,
    "strongwind"     ,
    windspeed_ms > 4 ,
    "moderawind"     ,
    default = "nowind"
  )
}

# Toy fixture for a runnable example (one synthetic-fertiliser call).
.example_manner_nh3 <- function() {
  tibble::tribble(
    ~n_applied_t, ~ef,         ~nh3_n_t,   ~method_manner,          ~method_manner_temp,
    10,           0.033284475, 0.33284475, "manner_synthetic_Urea", "misselbrook_2004"
  )
}

# ---- Private helpers: calculate_manner_nh3_default ---------------------

# calculate_manner_nh3_default() only wraps calculate_manner_nh3()'s
# organic-manure path (technique/incorporation_delay_h are meaningless for
# synthetic fertiliser), so it validates against the organic keys only.
.manner_default_valid_fert <- function(fertiliser) {
  if (
    is.character(fertiliser) &&
      length(fertiliser) == 1L &&
      !is.na(fertiliser) &&
      (fertiliser == "cattle_slurry" ||
        fertiliser == "pig_slurry" ||
        fertiliser == "FYM" ||
        fertiliser == "poultry_manure" ||
        fertiliser == "urban")
  ) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "Unknown {.arg fertiliser} value {.val {fertiliser}}.",
    i = paste0(
      "Organic: {.val cattle_slurry}, {.val pig_slurry}, {.val FYM}, ",
      "{.val poultry_manure}, {.val urban}."
    )
  ))
}

# Toy fixture for a runnable example (one organic-manure default-blend call).
.example_manner_nh3_default <- function() {
  tibble::tribble(
    ~n_applied_t, ~ef, ~nh3_n_t, ~method_manner,
    10, 0.2189861, 1.313917, "manner_default_cattle_slurry"
  )
}

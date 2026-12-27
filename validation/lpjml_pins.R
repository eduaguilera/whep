# Guards the four WHEP input pins that carry LPJmL model output, so a pin swap
# cannot change published numbers silently.
#
# WHY THIS EXISTS
#
# Repointing these pins from LPJmL 5.9.7 to 6.1.1 raised natural-land carbon
# input ~31% -- a change that moves every downstream SOC number -- and
# `validate_all.R` ran clean straight through it. It had to: every variable it
# sweeps reads FAOSTAT, GAEZ, MapSPAM or USDA PSD, and none reads an LPJmL pin
# (see the note at the top of `variables.R`). So the largest input change of the
# migration was invisible to the harness. See #559.
#
# WHAT THIS IS, AND IS NOT
#
# It is NOT an external validation: there is no independent observational
# product for "LPJmL's grass NPP", so nothing here can say the model is right.
# It is a CONTRACT and REGRESSION check, in three tiers, cheapest first:
#
#   1. CONTRACT   required columns, row count and year span -- the cheapest
#                 signal that a pin is not the layer its consumers expect.
#   2. INVARIANT  physical impossibility, not expectation: a fractional
#                 saturation outside [0, 1], a negative carbon density, a
#                 monthly rainfall above any observed value. These hold for any
#                 model version, so they never need updating and they catch the
#                 corruptions that a row count cannot.
#   3. BASELINE   recorded magnitudes in `gt_lpjml_pins.json`, compared with a
#                 tolerance. This is the tier that makes a pin swap loud: it
#                 fails by design when the pins change, and the failure is the
#                 signal to look at what moved and then re-record.
#
# Tier 3 is deliberately a tripwire rather than a truth claim. Re-record it with
# `--record` when a pin change is intended and understood, and say in the commit
# why the numbers moved.
#
# Usage:
#   Rscript validation/lpjml_pins.R            # check against the baseline
#   Rscript validation/lpjml_pins.R --record   # rewrite the baseline
#
# Magnitudes use a fixed year window (see COMPARE_YEARS) so the check is fast
# and deterministic; row counts and schema cover the whole pin.

# Only the `Rscript` entry point loads the package. When this file is sourced
# instead -- by `validate_all.R`, or by the test that exercises the comparison
# below without touching a pin -- the caller has already loaded it, and a
# `load_all()` from inside a testthat run would reload the package under
# itself. Same `sys.nframe()` idiom as the `main()` guard at the foot of the
# file.
if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".", quiet = TRUE)
    library(dplyr)
  })
}

BASELINE_PATH <- "validation/gt_lpjml_pins.json"

# One decade is enough to detect a magnitude shift, and reading the full span of
# the hydrology pin would mean 86.8e6 rows for no extra information.
COMPARE_YEARS <- 2000:2010

# Fractional tolerance on a recorded mean before it is flagged.
#
# Tiny on purpose. These are deterministic model outputs, not measurements:
# re-reading the same pin gives the same number, so the tolerance has to absorb
# only floating-point summation order, not sampling noise. A loose tolerance
# defeats the whole tier -- at 2% the real 5.9.7 -> 6.1.1 hydrology shift (1.7%)
# slipped through undetected while the larger carbon shifts were caught, which
# is exactly the silent pass this script exists to prevent.
MAGNITUDE_TOL <- 1e-5

# The four pins, their required columns, and the value column each is judged on.
#
# `bounds` are IMPOSSIBILITY limits, not expected ranges. swc_topsoil is a
# fractional saturation so it cannot leave [0, 1]. The carbon densities cannot
# be negative, and their ceilings sit far above any real value (tropical forest
# NPP is ~15-25 Mg C/ha/yr, so 100 is absurd rather than merely high). Monthly
# precipitation has been observed near 2500 mm, so 10000 is unreachable. A
# violation is corruption, not a model difference.
PIN_SPECS <- list(
  list(
    alias = "lpjml-grass-availability",
    columns = c("lon", "lat", "year", "grass_npp_gc_m2", "grass_avail_dm_t_ha"),
    value = "grass_avail_dm_t_ha",
    bounds = list(grass_avail_dm_t_ha = c(0, 100), grass_npp_gc_m2 = c(0, 5000))
  ),
  list(
    alias = "lpjml-grass-productivity",
    columns = c("lon", "lat", "year", "grass_npp"),
    value = "grass_npp",
    bounds = list(grass_npp = c(0, 5000))
  ),
  # net_c_mgc_ha_yr is required, not optional: since the grazing split
  # npp_c_mgc_ha_yr is the WHOLE grassland production and this column is what
  # LPJmL's own grazing left of it. A pin carrying only the first is a
  # pre-split pin whose column means the other thing, which is why WHEP
  # refuses it rather than reading it either way.
  list(
    alias = "lpjml-grass-natural-net-c",
    columns = c(
      "lon",
      "lat",
      "year",
      "land_use",
      "npp_c_mgc_ha_yr",
      "net_c_mgc_ha_yr"
    ),
    value = "npp_c_mgc_ha_yr",
    bounds = list(npp_c_mgc_ha_yr = c(0, 100), net_c_mgc_ha_yr = c(0, 100))
  ),
  list(
    alias = "lpjml-soc-hydrology",
    columns = c(
      "lon",
      "lat",
      "year",
      "month",
      "swc_topsoil",
      "prec_mm",
      "irrig_mm"
    ),
    value = "swc_topsoil",
    bounds = list(
      swc_topsoil = c(0, 1),
      prec_mm = c(0, 10000),
      irrig_mm = c(0, 10000)
    )
  )
)

main <- function() {
  record <- "--record" %in% commandArgs(trailingOnly = TRUE)
  observed <- lapply(PIN_SPECS, measure_pin)
  names(observed) <- vapply(PIN_SPECS, function(s) s$alias, character(1))

  if (record) {
    write_baseline(observed)
    return(invisible(NULL))
  }
  report(observed, read_baseline())
}

# ---- Measuring -------------------------------------------------------------

# Everything this check needs from one pin.
#
# Read through whep_read_file() rather than off a path, because the point is to
# check what WHEP would actually load -- the registry version included -- not a
# file that happens to be on disk. That costs a full read of the 86.8e6-row
# hydrology pin, which is the price of using the supported interface instead of
# reaching into the pins cache layout.
measure_pin <- function(spec) {
  data <- whep::whep_read_file(spec$alias, type = "parquet") |>
    tibble::as_tibble()

  missing <- setdiff(spec$columns, names(data))
  if (length(missing) > 0L) {
    return(list(
      alias = spec$alias,
      fatal = sprintf("missing columns: %s", paste(missing, collapse = ", ")),
      n_rows = nrow(data)
    ))
  }

  info <- list(num_rows = nrow(data))
  window <- dplyr::filter(data, .data$year %in% COMPARE_YEARS)
  values <- window[[spec$value]]
  values <- values[is.finite(values)]

  list(
    alias = spec$alias,
    fatal = NULL,
    n_rows = info$num_rows,
    first_year = if (nrow(data) > 0L) min(data$year) else NA_integer_,
    last_year = if (nrow(data) > 0L) max(data$year) else NA_integer_,
    n_window = length(values),
    mean = if (length(values) > 0L) mean(values) else NA_real_,
    median = if (length(values) > 0L) stats::median(values) else NA_real_,
    violations = bound_violations(window, spec$bounds)
  )
}

# Rows outside the impossibility limits, per column. Counted rather than
# stopped at the first one: how many and in which column is what tells you
# whether it is one bad cell or a broken layer.
bound_violations <- function(data, bounds) {
  out <- lapply(names(bounds), function(column) {
    limit <- bounds[[column]]
    values <- data[[column]]
    finite <- values[is.finite(values)]
    tibble::tibble(
      column = column,
      below = sum(finite < limit[[1L]]),
      above = sum(finite > limit[[2L]]),
      n_missing = sum(!is.finite(values)),
      n_finite = length(finite)
    )
  })
  dplyr::bind_rows(out)
}

# ---- Baseline --------------------------------------------------------------

read_baseline <- function(path = BASELINE_PATH) {
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "No baseline at {.path {path}}.",
      i = "Record one with {.code Rscript validation/lpjml_pins.R --record}."
    ))
  }
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

write_baseline <- function(observed, path = BASELINE_PATH) {
  payload <- list(
    note = paste(
      "Recorded magnitudes for the LPJmL-derived pins. A mismatch is not",
      "automatically a fault: it is the intended alarm when the pins are",
      "repointed at a different LPJmL run. Re-record deliberately and say in",
      "the commit message why the numbers moved."
    ),
    # Record every year in the window explicitly rather than range(COMPARE_YEARS):
    # writing [2000, 2010] looks like a 2-year set rather than 2000:2010 and led
    # a hand edit to average only the two endpoints.
    compare_years = I(as.integer(COMPARE_YEARS)),
    pins = lapply(observed, function(o) {
      list(
        n_rows = o$n_rows,
        first_year = o$first_year,
        last_year = o$last_year,
        mean = o$mean,
        median = o$median
      )
    })
  )
  # digits = 12, because the default rounds to 4 decimals and that alone would
  # cap detectable change at ~1e-4 regardless of the tolerance above.
  jsonlite::write_json(
    payload,
    path,
    auto_unbox = TRUE,
    pretty = TRUE,
    digits = 12
  )
  cli::cli_alert_success(
    "Recorded {length(observed)} pins to {.path {path}}."
  )
}

# ---- Reporting -------------------------------------------------------------

report <- function(observed, baseline) {
  cli::cli_h1("LPJmL-derived pin checks")
  years_prob <- compare_years_problem(baseline)
  rows <- lapply(observed, function(o) {
    check_one(o, baseline$pins[[o$alias]], years_problem = years_prob)
  })
  table <- dplyr::bind_rows(rows)
  print(as.data.frame(table), row.names = FALSE)
  emit_metric(table)

  failed <- dplyr::filter(table, .data$verdict != "ok")
  cat("\n")
  if (nrow(failed) == 0L) {
    cli::cli_alert_success(
      "All {nrow(table)} pins match contract, invariants and baseline."
    )
    return(invisible(NULL))
  }
  cli::cli_alert_danger("{nrow(failed)} of {nrow(table)} pins deviate:")
  for (i in seq_len(nrow(failed))) {
    cli::cli_alert_warning("{failed$pin[[i]]}: {failed$detail[[i]]}")
  }
  cli::cli_alert_info(
    "If the pins were repointed on purpose, re-record with
     {.code Rscript validation/lpjml_pins.R --record}."
  )
  invisible(NULL)
}

# One machine-readable line, in the shape `stability.R` and
# `nourishment_axis.R` already emit, so `validate_all.R` can fold this check
# into the scorecard without parsing the cli table above.
#
# `schema` counts the pins whose columns are not what their consumers expect
# plus the ones absent from the baseline; `impossible` counts the pins holding
# a physically impossible value. Both are kept apart from `deviating`, which
# is the ordinary "the model moved" signal.
emit_metric <- function(table) {
  cat(sprintf(
    "METRIC pins_checked=%d pins_ok=%d deviating=%d schema=%d impossible=%d
",
    nrow(table),
    sum(table$verdict == "ok"),
    sum(table$verdict == "DEVIATES"),
    sum(table$verdict %in% c("SCHEMA", "NEW")),
    sum(grepl("IMPOSSIBLE VALUES", table$detail, fixed = TRUE))
  ))
}

check_one <- function(observed, expected, years_problem = character()) {
  base <- tibble::tibble(pin = observed$alias, n_rows = observed$n_rows)

  if (!is.null(observed$fatal)) {
    return(dplyr::mutate(base, verdict = "SCHEMA", detail = observed$fatal))
  }
  if (is.null(expected)) {
    return(dplyr::mutate(
      base,
      verdict = "NEW",
      detail = "not in the baseline; record it"
    ))
  }

  problems <- c(
    years_problem,
    row_problem(observed, expected),
    span_problem(observed, expected),
    invariant_problem(observed),
    magnitude_problem(observed, expected)
  )
  dplyr::mutate(
    base,
    verdict = if (length(problems) == 0L) "ok" else "DEVIATES",
    detail = if (length(problems) == 0L) {
      sprintf("mean %.4g", observed$mean)
    } else {
      paste(problems, collapse = "; ")
    }
  )
}

compare_years_problem <- function(baseline, compare_years = COMPARE_YEARS) {
  vals <- baseline$compare_years
  if (is.list(vals)) {
    ok_elem <- vapply(
      vals,
      function(x) {
        is.numeric(x) &&
          length(x) == 1L &&
          is.finite(x) &&
          x == floor(x)
      },
      logical(1)
    )
    if (length(vals) == 0L || !all(ok_elem)) {
      return("baseline compare_years missing or non-integer")
    }
    recorded <- as.integer(unlist(vals, use.names = FALSE))
  } else if (
    is.numeric(vals) &&
      length(vals) > 0L &&
      all(is.finite(vals)) &&
      all(vals == floor(vals))
  ) {
    recorded <- as.integer(vals)
  } else {
    return("baseline compare_years missing or non-integer")
  }

  expected <- as.integer(compare_years)
  if (identical(recorded, expected)) {
    return(character())
  }
  exp_txt <- if (
    length(expected) > 0L &&
      identical(expected, seq.int(min(expected), max(expected)))
  ) {
    sprintf("%d:%d", min(expected), max(expected))
  } else {
    paste(expected, collapse = ",")
  }
  sprintf(
    "baseline compare_years (%d years: %s) != COMPARE_YEARS (%d years: %s)",
    length(recorded),
    paste(recorded, collapse = ","),
    length(expected),
    exp_txt
  )
}

row_problem <- function(observed, expected) {
  obs_n <- suppressWarnings(as.numeric(observed$n_rows))
  exp_n <- suppressWarnings(as.numeric(expected$n_rows))
  if (
    length(obs_n) != 1L ||
      !is.finite(obs_n) ||
      length(exp_n) != 1L ||
      !is.finite(exp_n)
  ) {
    obs_txt <- if (length(obs_n) == 1L) format(obs_n) else "missing"
    exp_txt <- if (length(exp_n) == 1L) format(exp_n) else "missing"
    return(sprintf("rows %s vs recorded %s", obs_txt, exp_txt))
  }
  if (identical(obs_n, exp_n)) {
    return(character())
  }
  sprintf("rows %.0f vs recorded %.0f", obs_n, exp_n)
}

.fmt_scalar_or_missing <- function(v) {
  if (length(v) == 1L) format(v) else "missing"
}

span_problem <- function(observed, expected) {
  obs_a <- suppressWarnings(as.numeric(observed$first_year))
  obs_b <- suppressWarnings(as.numeric(observed$last_year))
  exp_a <- suppressWarnings(as.numeric(expected$first_year))
  exp_b <- suppressWarnings(as.numeric(expected$last_year))
  if (
    length(obs_a) != 1L ||
      length(obs_b) != 1L ||
      length(exp_a) != 1L ||
      length(exp_b) != 1L ||
      !all(is.finite(c(obs_a, obs_b, exp_a, exp_b)))
  ) {
    return(sprintf(
      "span %s-%s vs recorded %s-%s",
      .fmt_scalar_or_missing(obs_a),
      .fmt_scalar_or_missing(obs_b),
      .fmt_scalar_or_missing(exp_a),
      .fmt_scalar_or_missing(exp_b)
    ))
  }
  if (identical(obs_a, exp_a) && identical(obs_b, exp_b)) {
    return(character())
  }
  sprintf(
    "span %.0f-%.0f vs recorded %.0f-%.0f",
    obs_a,
    obs_b,
    exp_a,
    exp_b
  )
}

# Impossibility violations are reported separately from baseline drift, because
# they mean something different: drift is a changed model, a violation is a
# broken layer.
invariant_problem <- function(observed) {
  v <- observed$violations
  bad <- dplyr::filter(v, .data$below > 0 | .data$above > 0)
  parts <- character()
  if (nrow(bad) > 0L) {
    parts <- c(
      parts,
      sprintf("%s %d below/%d above", bad$column, bad$below, bad$above)
    )
  }
  if ("n_finite" %in% names(v)) {
    all_miss <- dplyr::filter(v, .data$n_finite == 0L & .data$n_missing > 0L)
    if (nrow(all_miss) > 0L) {
      parts <- c(
        parts,
        sprintf(
          "%s all %d values non-finite",
          all_miss$column,
          all_miss$n_missing
        )
      )
    }
  }
  if (length(parts) == 0L) {
    return(character())
  }
  sprintf("IMPOSSIBLE VALUES: %s", paste(parts, collapse = ", "))
}

magnitude_problem <- function(observed, expected) {
  obs_m <- suppressWarnings(as.numeric(observed$mean))
  exp_m <- suppressWarnings(as.numeric(expected$mean))
  if (
    length(obs_m) != 1L ||
      !is.finite(obs_m) ||
      length(exp_m) != 1L ||
      !is.finite(exp_m)
  ) {
    obs_txt <- if (length(obs_m) == 1L) format(obs_m) else "missing"
    exp_txt <- if (length(exp_m) == 1L) format(exp_m) else "missing"
    return(sprintf("mean %s vs recorded %s", obs_txt, exp_txt))
  }
  if (exp_m == 0) {
    if (abs(obs_m) <= MAGNITUDE_TOL) {
      return(character())
    }
    return(sprintf("mean %.4g vs recorded 0", obs_m))
  }
  ratio <- obs_m / exp_m
  if (abs(ratio - 1) <= MAGNITUDE_TOL) {
    return(character())
  }
  sprintf(
    "mean %.4g vs recorded %.4g (%.3fx)",
    obs_m,
    exp_m,
    ratio
  )
}

if (sys.nframe() == 0L) {
  main()
}

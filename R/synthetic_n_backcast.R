# Pre-1961 national synthetic nitrogen backcast using Smil (2001) global
# Haber-Bosch anchors scaled by each polity's 1961-1965 FAOSTAT share
# (whep#1827, whep#1303).
#
# Single package source of truth shared by build_regime_yield_ratio()
# (.ryr_smil_backcast() in R/regime_yield_ratio.R) and the opt-in pre-1961
# nitrogen-balance driver path (WHEP_NBD_PRE1961_SYNTH = "smil_2001").

#' Backcast pre-1961 national synthetic nitrogen using Smil (2001)
#'
#' @description
#' Extends national agricultural synthetic-nitrogen use (tonnes N) before the
#' 1961 start of FAOSTAT `faostat-fertilizer-nutrients` by scaling the
#' linearly interpolated Smil (2001) global Haber-Bosch series
#' ([smil_2001_synthetic_n_global], spanning 1913-2000) by each polity's mean
#' share over `anchor_years` (default `1961:1965`). Years before the first
#' Smil anchor (1913, first commercial Haber-Bosch synthesis at BASF Oppau)
#' receive zero synthetic nitrogen (`"zero_pre_haber_bosch"`), years from
#' 1913 through `min(anchor_years) - 1` receive the Smil backcast
#' (`"smil_2001_backcast"`), and years at or after `min(anchor_years)` keep
#' the observed FAOSTAT values unchanged (`"faostat"`).
#'
#' Two share divisors are selectable via `share_divisor` (whep#1303):
#' - `"smil_window"` (default): divides each polity's `anchor_years` mean
#'   FAOSTAT N by the mean of `smil_global` linearly interpolated across its
#'   full anchor span (`1913:2000`), so the 1960 anchor (10,500 kt N) enters
#'   the `1961:1965` interpolation (mean 15.6 Mt N, not the 1965 anchor of
#'   19.0 Mt N). This matches [build_regime_yield_ratio()] and
#'   `prepare_nitrogen_inputs()` (whep#1303, #1361). Whenever the anchor
#'   polities' `anchor_years` means sum to the Smil `anchor_years` mean, each
#'   backcast year sums identically to the Smil global series; on full FAOSTAT
#'   agricultural use (~95% of Smil total industrial synthesis) it preserves
#'   that agricultural share.
#' - `"faostat_window"`: divides each polity's `anchor_years` mean by the sum
#'   of all anchor polities' means so polity shares sum to exactly `1` and
#'   `sum(synthetic_n_t)` equals the interpolated Smil global total in every
#'   backcast year regardless of industrial-use differences.
#'
#' @param faostat_synth Optional FAOSTAT synthetic-nitrogen table: either the
#'   raw `faostat-fertilizer-nutrients` pin (`Year`, `Area Code`, `Element`,
#'   `Item`, `Value`), a native `polity_code`-keyed tibble (`year`,
#'   `polity_code`, `synthetic_n_t` or `Value`), or a legacy `area_code`-keyed
#'   tibble (`year`, `area_code`, `synthetic_n_t`). When `NULL` (default),
#'   reads `whep_read_file("faostat-fertilizer-nutrients")`.
#' @param years Optional integer vector of calendar years to return. When
#'   `NULL` (default), returns the full `1913:1960` Smil backcast plus every
#'   observed year at or after `min(anchor_years)` present in `faostat_synth`.
#' @param smil_global Optional global synthetic-N anchor table carrying `year`
#'   and `global_kt_n` (kilotonnes N) or `global_t` (tonnes N). Defaults to
#'   [smil_2001_synthetic_n_global].
#' @param anchor_years Integer vector of FAOSTAT years whose per-polity mean
#'   sets each polity's share. Defaults to `1961L:1965L`.
#' @param share_divisor Denominator for each polity's `anchor_years` share:
#'   `"smil_window"` (default, interpolated Smil global mean over
#'   `anchor_years`, preserving whep#1303) or `"faostat_window"` (sum of
#'   polity means over `anchor_years`, enforcing exact Smil global closure).
#' @param example If `TRUE`, return a small self-contained fixture without
#'   reading pins. Defaults to `FALSE`.
#'
#' @return A tibble sorted by `year` and `polity_code` with columns:
#'   - `year`: integer calendar year.
#'   - `polity_code`: WHEP polity identifier.
#'   - `synthetic_n_t`: national synthetic nitrogen use in tonnes N.
#'   - `method_synthetic_n`: provenance label (`"faostat"`,
#'     `"smil_2001_backcast"`, or `"zero_pre_haber_bosch"`).
#'
#'   Plus the reporting polity metadata columns below.
#'
#' @inheritSection whep_polity_columns Polity columns
#' @source Smil, V. (2001) *Enriching the Earth: Fritz Haber, Carl Bosch, and
#'   the Transformation of World Food Production*, MIT Press, Tables 5.2 and
#'   5.3. FAOSTAT Fertilizers by Nutrient (`faostat-fertilizer-nutrients`).
#' @export
#' @examples
#' backcast_synthetic_n_smil(example = TRUE)
backcast_synthetic_n_smil <- function(
  faostat_synth = NULL,
  years = NULL,
  smil_global = NULL,
  anchor_years = 1961L:1965L,
  share_divisor = c("smil_window", "faostat_window"),
  example = FALSE
) {
  share_divisor <- rlang::arg_match(share_divisor)
  if (isTRUE(example)) {
    return(.example_synthetic_n_backcast())
  }
  anchor_years <- .snb_check_anchor_years(anchor_years)
  smil <- .snb_check_smil(smil_global %||% whep::smil_2001_synthetic_n_global)
  raw_fert <- faostat_synth %||% whep_read_file("faostat-fertilizer-nutrients")
  faostat <- .snb_normalize_faostat(raw_fert)
  first_smil <- min(smil$year)
  first_anchor <- min(anchor_years)
  req_years <- if (is.null(years)) {
    sort(unique(c(
      if (first_smil < first_anchor) {
        seq.int(first_smil, first_anchor - 1L)
      } else {
        integer()
      },
      faostat$year[faostat$year >= first_anchor]
    )))
  } else {
    .snb_check_years(years)
  }

  obs_years <- req_years[req_years >= first_anchor]
  smil_years <- req_years[req_years >= first_smil & req_years < first_anchor]
  pre_years <- req_years[req_years < first_smil]

  parts <- list()
  if (length(obs_years) > 0L) {
    keep_obs <- faostat[["year"]] %in% obs_years
    n_obs <- sum(keep_obs)
    parts$faostat <- data.table::data.table(
      year = faostat[["year"]][keep_obs],
      polity_code = faostat[["polity_code"]][keep_obs],
      synthetic_n_t = faostat[["synthetic_n_t"]][keep_obs],
      method_synthetic_n = rep("faostat", n_obs)
    )
  }
  shares <- NULL
  if (length(smil_years) > 0L) {
    smil_yearly <- .snb_interpolate_smil(smil, anchor_years, smil_years)
    shares <- .snb_anchor_shares(
      faostat,
      anchor_years,
      smil_yearly,
      share_divisor
    )
    parts$smil <- .snb_backcast_years(smil_yearly, smil_years, shares)
  }
  if (length(pre_years) > 0L) {
    pre_polities <- .snb_pre_polities(faostat, anchor_years, shares)
    parts$pre <- .snb_pre_haber_bosch(pre_years, pre_polities)
  }

  out <- if (length(parts) == 0L) {
    .snb_empty()
  } else {
    dt_out <- data.table::rbindlist(parts, use.names = TRUE)
    data.table::setorderv(dt_out, c("year", "polity_code"), na.last = TRUE)
    cols <- c("year", "polity_code", "synthetic_n_t", "method_synthetic_n")
    tibble::new_tibble(as.list(dt_out)[cols], nrow = nrow(dt_out))
  }
  out <- out |>
    .attach_polity_code_metadata(role = "reporting")
  meta_cols <- c(
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
  col_order <- c(
    "year",
    "polity_code",
    meta_cols,
    setdiff(names(out), c("year", "polity_code", meta_cols))
  )
  out <- out[, col_order, drop = FALSE]
  whep_carry_access(out, raw_fert, smil_global)
}

# ---- Private helpers ----------------------------------------------------

.snb_first_smil_year <- function() {
  min(as.integer(whep::smil_2001_synthetic_n_global$year))
}

.snb_empty <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    synthetic_n_t = numeric(),
    method_synthetic_n = character()
  )
}

.snb_check_years <- function(years) {
  ok <- is.numeric(years) &&
    length(years) > 0L &&
    !anyNA(years) &&
    all(is.finite(years)) &&
    all(years == trunc(years)) &&
    all(abs(years) <= .Machine$integer.max)
  if (!ok) {
    cli::cli_abort(
      "{.arg years} must be a non-empty vector of whole calendar years.",
      class = "whep_synthetic_n_backcast_years"
    )
  }
  sort(unique(as.integer(years)))
}

.snb_check_anchor_years <- function(anchor_years) {
  ok <- is.numeric(anchor_years) &&
    length(anchor_years) > 0L &&
    !anyNA(anchor_years) &&
    all(is.finite(anchor_years)) &&
    all(anchor_years == trunc(anchor_years)) &&
    all(abs(anchor_years) <= .Machine$integer.max)
  if (!ok) {
    cli::cli_abort(
      "{.arg anchor_years} must be a non-empty vector of whole calendar years.",
      class = "whep_synthetic_n_backcast_anchor"
    )
  }
  sort(unique(as.integer(anchor_years)))
}

.snb_check_smil <- function(smil_global) {
  if (!is.data.frame(smil_global) || nrow(smil_global) == 0L) {
    cli::cli_abort(
      "{.arg smil_global} must be a non-empty data frame.",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  if (!rlang::has_name(smil_global, "year")) {
    cli::cli_abort(
      "{.arg smil_global} must carry column {.field year}.",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  has_kt <- rlang::has_name(smil_global, "global_kt_n")
  has_t <- rlang::has_name(smil_global, "global_t")
  if (!has_kt && !has_t) {
    cli::cli_abort(
      "{.arg smil_global} must carry {.field global_kt_n} or
       {.field global_t}.",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  raw_yr <- smil_global$year
  raw_val <- if (has_t) {
    smil_global$global_t
  } else {
    smil_global$global_kt_n
  }
  yr_ok <- is.numeric(raw_yr) &&
    !anyNA(raw_yr) &&
    all(is.finite(raw_yr)) &&
    all(raw_yr == trunc(raw_yr)) &&
    all(abs(raw_yr) <= .Machine$integer.max)
  val_ok <- is.numeric(raw_val) &&
    !anyNA(raw_val) &&
    all(is.finite(raw_val)) &&
    all(raw_val >= 0)
  if (!yr_ok || !val_ok) {
    cli::cli_abort(
      "{.arg smil_global} must have unique whole years and finite non-negative
       values.",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  out <- tibble::tibble(
    year = as.integer(raw_yr),
    global_t = if (has_t) {
      as.numeric(raw_val)
    } else {
      as.numeric(raw_val) * 1000
    }
  ) |>
    dplyr::arrange(.data$year)
  if (anyDuplicated(out$year) > 0L) {
    cli::cli_abort(
      "{.arg smil_global} must have unique whole years and finite non-negative
       values.",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  out
}

# Boundary-1 normalisation of `faostat_synth` onto native
# `(year, polity_code, synthetic_n_t)`.
.snb_normalize_faostat <- function(faostat_synth) {
  if (!is.data.frame(faostat_synth)) {
    cli::cli_abort(
      "{.arg faostat_synth} must be a data frame.",
      class = "whep_synthetic_n_backcast_input"
    )
  }
  is_raw_pin <- rlang::has_name(faostat_synth, "Area Code") ||
    (rlang::has_name(faostat_synth, "Element") &&
      rlang::has_name(faostat_synth, "Item"))
  if (is_raw_pin) {
    res <- .synthetic_n_polity(.snb_sanitize_raw_pin(faostat_synth))
    if (nrow(res) > 0L && any(!is.finite(res[["synthetic_n_t"]]))) {
      res <- res[is.finite(res[["synthetic_n_t"]]), , drop = FALSE]
    }
    return(whep_carry_access(res, faostat_synth))
  }
  yr_col <- if (rlang::has_name(faostat_synth, "year")) {
    "year"
  } else if (rlang::has_name(faostat_synth, "Year")) {
    "Year"
  } else {
    cli::cli_abort(
      "{.arg faostat_synth} is missing column {.field year}.",
      class = "whep_synthetic_n_backcast_input"
    )
  }
  val_col <- intersect(
    c("synthetic_n_t", "n_t", "Value"),
    names(faostat_synth)
  )
  if (length(val_col) == 0L) {
    cli::cli_abort(
      "{.arg faostat_synth} must carry {.field synthetic_n_t}, {.field n_t},
       or {.field Value}.",
      class = "whep_synthetic_n_backcast_input"
    )
  }
  src <- if (data.table::is.data.table(faostat_synth)) {
    data.table::copy(faostat_synth)
  } else {
    faostat_synth
  }
  if (!rlang::has_name(src, "polity_code")) {
    src <- dplyr::mutate(src, year = as.integer(.data[[yr_col]])) |>
      .ensure_polity_key(year_col = "year")
    yr_vec <- src[["year"]]
  } else {
    yr_vec <- as.integer(src[[yr_col]])
  }
  pol_vec <- as.character(src[["polity_code"]])
  val_vec <- as.numeric(src[[val_col[[1L]]]])
  keep <- !is.na(yr_vec) &
    !is.na(pol_vec) &
    !is.na(val_vec) &
    is.finite(val_vec) &
    val_vec >= 0

  if (!any(keep)) {
    empty <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      synthetic_n_t = double()
    )
    return(whep_carry_access(empty, faostat_synth))
  }

  dt <- data.table::data.table(
    year = yr_vec[keep],
    polity_code = pol_vec[keep],
    synthetic_n_t = val_vec[keep]
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "synthetic_n_t"
  ]
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, faostat_synth)
}

.snb_sanitize_raw_pin <- function(df) {
  val_cols <- intersect(c("Value", "synthetic_n_t"), names(df))
  needs_fix <- vapply(
    val_cols,
    function(col) {
      v <- df[[col]]
      is.numeric(v) && any(is.infinite(v))
    },
    logical(1L)
  )
  if (!any(needs_fix)) {
    return(df)
  }
  out <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    df
  }
  for (col in val_cols[needs_fix]) {
    v <- as.double(out[[col]])
    v[!is.finite(v)] <- NA_real_
    if (data.table::is.data.table(out)) {
      data.table::set(out, j = col, value = v)
    } else {
      out[[col]] <- v
    }
  }
  out
}

# Linearly interpolate Smil global anchors across the full Smil year span so
# every anchor (including 1960 and 1965) enters the 1961-1965 window mean
# (15.6 Mt, whep#1303).
.snb_interpolate_smil <- function(smil, anchor_years, smil_years) {
  span_max <- max(smil$year)
  span_min <- min(smil$year)
  if (max(smil_years) > span_max) {
    cli::cli_abort(
      "Requested backcast years exceed the last {.arg smil_global} anchor
       ({span_max}).",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  if (min(anchor_years) < span_min || max(anchor_years) > span_max) {
    cli::cli_abort(
      "{.arg anchor_years} ({min(anchor_years)}-{max(anchor_years)}) must fall
       within the {.arg smil_global} span ({span_min}-{span_max}).",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  all_years <- seq.int(span_min, span_max)
  vals <- if (nrow(smil) == 1L) {
    rep(as.numeric(smil$global_t), length(all_years))
  } else {
    stats::approx(
      x = smil$year,
      y = smil$global_t,
      xout = all_years,
      rule = 2
    )$y
  }
  tibble::new_tibble(
    list(year = all_years, global_t = vals),
    nrow = length(all_years)
  )
}

.snb_anchor_shares <- function(
  faostat,
  anchor_years,
  smil_yearly,
  share_divisor
) {
  keep <- faostat[["year"]] %in% anchor_years & faostat[["synthetic_n_t"]] > 0
  if (!any(keep)) {
    cli::cli_abort(
      c(
        "No positive synthetic N rows in {.arg faostat_synth} during
         {.arg anchor_years} ({min(anchor_years)}-{max(anchor_years)}).",
        i = "Pass the unfiltered FAOSTAT table covering {min(anchor_years)}-
             {max(anchor_years)} so polity shares can be anchored."
      ),
      class = "whep_synthetic_n_backcast_anchor"
    )
  }
  pol_means <- tibble::new_tibble(
    list(
      polity_code = faostat[["polity_code"]][keep],
      synthetic_n_t = faostat[["synthetic_n_t"]][keep]
    ),
    nrow = sum(keep)
  ) |>
    dplyr::summarise(
      country_mean_t = mean(.data$synthetic_n_t),
      .by = "polity_code"
    )
  divisor <- if (identical(share_divisor, "smil_window")) {
    mean(smil_yearly$global_t[smil_yearly$year %in% anchor_years])
  } else {
    sum(pol_means[["country_mean_t"]])
  }
  if (!is.finite(divisor) || divisor <= 0) {
    cli::cli_abort(
      "Anchor-window share divisor must be positive and finite.",
      class = "whep_synthetic_n_backcast_smil"
    )
  }
  tibble::new_tibble(
    list(
      polity_code = pol_means[["polity_code"]],
      share = pol_means[["country_mean_t"]] / divisor
    ),
    nrow = nrow(pol_means)
  )
}

.snb_backcast_years <- function(smil_yearly, smil_years, shares) {
  keep <- smil_yearly[["year"]] %in% smil_years
  yr_vec <- as.integer(smil_yearly[["year"]][keep])
  g_vec <- smil_yearly[["global_t"]][keep]
  n_y <- length(yr_vec)
  n_p <- nrow(shares)
  n_tot <- n_y * n_p
  tibble::new_tibble(
    list(
      year = rep(yr_vec, each = n_p),
      polity_code = rep(shares[["polity_code"]], times = n_y),
      synthetic_n_t = rep(g_vec, each = n_p) *
        rep(shares[["share"]], times = n_y),
      method_synthetic_n = rep("smil_2001_backcast", n_tot)
    ),
    nrow = n_tot
  )
}

.snb_pre_polities <- function(faostat, anchor_years, shares) {
  if (!is.null(shares) && nrow(shares) > 0L) {
    return(sort(unique(shares$polity_code)))
  }
  keep <- faostat[["year"]] %in% anchor_years & faostat[["synthetic_n_t"]] > 0
  anchored <- unique(faostat[["polity_code"]][keep])
  if (length(anchored) > 0L) {
    return(sort(anchored))
  }
  sort(unique(faostat$polity_code))
}

.snb_pre_haber_bosch <- function(pre_years, polities) {
  if (length(polities) == 0L) {
    return(.snb_empty())
  }
  n_y <- length(pre_years)
  n_p <- length(polities)
  n_tot <- n_y * n_p
  tibble::new_tibble(
    list(
      year = rep(as.integer(pre_years), each = n_p),
      polity_code = rep(as.character(polities), times = n_y),
      synthetic_n_t = rep(0, n_tot),
      method_synthetic_n = rep("zero_pre_haber_bosch", n_tot)
    ),
    nrow = n_tot
  )
}

.example_synthetic_n_backcast <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t, ~method_synthetic_n,
    1910L, "ESP-1800-2025", 0,              "zero_pre_haber_bosch",
    1950L, "ESP-1800-2025", 81540,          "smil_2001_backcast",
    1961L, "ESP-1800-2025", 327200,         "faostat",
    1910L, "FRA-1919-2025", 0,              "zero_pre_haber_bosch",
    1950L, "FRA-1919-2025", 174960,         "smil_2001_backcast",
    1961L, "FRA-1919-2025", 624700,         "faostat"
  ) |>
    .attach_polity_code_metadata(role = "reporting") |>
    dplyr::relocate(
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      .after = "polity_code"
    )
}

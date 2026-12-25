# Nourishment normalization for the SJOS-N "just" axis (Module 3, Task 3.3).
# Maps a per-capita nourishment supply onto the Global Intake_normalization
# score and classifies it Under / Adequate / Over. Protein is the SJOS-N
# nourishment axis (default value_col = protein_g_cap_day, thresholds from
# whep::nourishment_thresholds: floor 62.1, ceiling 85.05 g/cap/day).
#
# PROTEIN AND ENERGY ARE NOT INTERCHANGEABLE HERE, and this file used to imply
# they were. The arithmetic is shared, the bases are not:
#
#   - The energy bounds (2300 / 2900 kcal/cap/day) carry no source at all. They
#     are labelled `inherited_unsourced` in the shipped table, as are the
#     protein ceiling (63) and the 1.35 factor behind both protein bounds. Only
#     the protein floor is cited (whep#753).
#   - WHEP's own energy column is GROSS combustion energy while a dietary
#     kcal/cap/day threshold is metabolisable energy, so passing
#     `energy_kcal_cap_day` from build_food_supply() through these bounds
#     compares two different quantities.
#
# So the energy path is available for a caller who supplies their own
# metabolisable series and their own bounds; it is not a second axis WHEP
# publishes, and nothing in the package uses it.

#' Normalize and classify per-capita nourishment.
#'
#' @description
#' Adds a piecewise-normalized nourishment score `value_norm` and its
#' Under / Adequate / Over class `nourish`. The normalization (the Global
#' `Intake_normalization`) is `value / floor` below the floor, `1 + value /
#' ceiling` above the ceiling and `1 + (value - floor) / (ceiling - floor)` in
#' between, so the score is below 1 under the floor, exactly 1 at the floor,
#' between 1 and 2 across the adequate band and 2 or above at or past the
#' ceiling. The class is `"Under"` when `value_norm < 1`, `"Adequate"` when
#' `value_norm < 2` and `"Over"` otherwise. Protein is the SJOS-N nourishment
#' axis, so the defaults are the protein floor and ceiling (62.1 and 85.05
#' g/cap/day) from [nourishment_thresholds].
#'
#' Of those two defaults only the underlying 46 g/cap/day floor is sourced
#' (WHO/FAO/UNU TRS 935 Table 46, the safe intake of a 55 kg adult, itself a
#' 97.5th-percentile individual level rather than a population one). The 63
#' ceiling and the 1.35 factor that lifts both to a supply basis carry no
#' source; `nourishment_thresholds$provenance` says so per row.
#' [build_nourishment_band()] is the sourced replacement for both bounds and is
#' not wired in here yet.
#'
#' Passing `value_col = energy_kcal_cap_day` runs the same arithmetic on a
#' different quantity and is **not** a second WHEP axis: the packaged energy
#' bounds are unsourced, and WHEP's energy column is gross combustion energy
#' where a dietary threshold is metabolisable. Supply your own bounds and your
#' own metabolisable series if you want that comparison.
#'
#' @param x A tibble carrying the per-capita nourishment column named by
#'   `value_col` (for example a [build_food_supply()] output).
#' @param value_col The unquoted nourishment column to normalize. Defaults to
#'   `protein_g_cap_day`.
#' @param thresholds Either a named `floor`/`ceiling` pair applied to every row
#'   (a named numeric vector or list), or a **data frame of per-polity-year
#'   bounds** keyed by `year` and `polity_code` with either
#'   `floor_g_cap_day`/`ceiling_g_cap_day` or `floor`/`ceiling` — so a
#'   [build_nourishment_band()] output passes straight through. A row that
#'   matches no band is classified `NA` and named in a warning, never silently
#'   given the flat default. When `NULL` (default) the flat protein bounds from
#'   [nourishment_thresholds] are used.
#' @return `x` with `value_norm` (numeric score) and `nourish` (`"Under"`,
#'   `"Adequate"` or `"Over"`) added.
#' @export
#' @examples
#' normalize_nourishment(
#'   tibble::tribble(
#'     ~polity_code,    ~protein_g_cap_day,
#'     "AUS-1901-2025", 30,
#'     "BWA-1966-2025", 70,
#'     "ESP-1800-2025", 100
#'   )
#' )
normalize_nourishment <- function(
  x,
  value_col = protein_g_cap_day,
  thresholds = NULL
) {
  quo <- rlang::enquo(value_col)
  val <- if (
    rlang::quo_is_symbol(quo) && rlang::has_name(x, rlang::as_name(quo))
  ) {
    x[[rlang::as_name(quo)]]
  } else {
    rlang::eval_tidy(quo, data = x)
  }
  if (is.data.frame(thresholds)) {
    matched <- .nourish_match_bounds(x, thresholds)
    v_norm <- .nourish_normalize(val, matched$floor, matched$ceiling)
    out <- matched$base
    out[["value_norm"]] <- v_norm
    out[["nourish"]] <- .nourish_classify(v_norm)
    return(whep_carry_access(out, x, thresholds))
  }
  bounds <- .nourish_bounds(thresholds)
  v_norm <- .nourish_normalize(val, bounds$floor, bounds$ceiling)
  out <- if (data.table::is.data.table(x)) data.table::copy(x) else x
  out[["value_norm"]] <- v_norm
  out[["nourish"]] <- .nourish_classify(v_norm)
  whep_carry_access(out, x)
}

# ---- Private helpers -------------------------------------------------------

# Resolve the floor / ceiling, defaulting to the protein bounds from
# whep::nourishment_thresholds when the caller supplies none.
.nourish_bounds <- function(thresholds) {
  thresholds <- thresholds %||% .nourish_protein_bounds()
  if (
    !rlang::has_name(thresholds, "floor") ||
      !rlang::has_name(thresholds, "ceiling")
  ) {
    cli::cli_abort(c(
      "{.arg thresholds} must be named with {.field floor} and
       {.field ceiling}.",
      "i" = "Received name{?s}: {.val {names(thresholds)}}."
    ))
  }
  list(floor = thresholds[["floor"]], ceiling = thresholds[["ceiling"]])
}

# Shared Boundary-1/2 territorial key normalisers kept solely for unmigrated
# external callers (`R/protein_requirement.R`, `R/protein_quality.R`, #1674).
.nourish_boundary_enter <- function(df, required_cols, arg) {
  .check_columns(df, required_cols, arg)
  has_area <- rlang::has_name(df, "area_code")
  legacy <- has_area && !.has_populated_polity_key(df, "polity_code")
  fast_legacy <- legacy &&
    !.has_populated_polity_key(df, "reporting_polity_code") &&
    rlang::has_name(df, "year")
  if (fast_legacy) {
    n <- nrow(df)
    if (n == 0L) {
      resolved <- tibble::as_tibble(
        if (data.table::is.data.table(df)) data.table::copy(df) else df
      )
      resolved$polity_code <- character(0L)
      area_map <- tibble::new_tibble(
        list(
          year = resolved$year[0L],
          polity_code = character(0L),
          area_code = resolved$area_code[0L]
        ),
        nrow = 0L
      )
      return(list(
        data = whep_carry_access(resolved, df),
        legacy = TRUE,
        map = area_map
      ))
    }
    yr <- df[["year"]]
    ac <- df[["area_code"]]
    key <- .nourish_pair_key(ac, yr)
    u_key <- unique(key)
    first_pos <- match(u_key, key)
    u_tbl <- tibble::new_tibble(
      list(year = yr[first_pos], area_code = ac[first_pos]),
      nrow = length(u_key)
    )
    u_res <- .ensure_polity_key(u_tbl)
    u_pol <- u_res$polity_code
    if (anyNA(u_pol)) {
      u_ac <- u_res$area_code
      missing <- is.na(u_pol) & !is.na(u_ac)
      u_pol[missing] <- paste0("UNMAPPED_AREA_", as.integer(u_ac[missing]))
    }
    area_map <- tibble::new_tibble(
      list(
        year = u_res$year,
        polity_code = u_pol,
        area_code = u_res$area_code
      ),
      nrow = length(u_key)
    )
    base_df <- if (data.table::is.data.table(df)) data.table::copy(df) else df
    cols <- as.list(base_df)
    cols$polity_code <- u_pol[match(key, u_key)]
    resolved <- whep_carry_access(tibble::new_tibble(cols, nrow = n), df)
    return(list(data = resolved, legacy = TRUE, map = area_map))
  }

  resolved <- .ensure_polity_key(df)
  if (has_area && anyNA(resolved$polity_code)) {
    if (data.table::is.data.table(resolved)) {
      resolved <- data.table::copy(resolved)
    }
    codes <- resolved[["area_code"]]
    missing <- is.na(resolved$polity_code) & !is.na(codes)
    resolved$polity_code[missing] <- paste0(
      "UNMAPPED_AREA_",
      as.integer(codes[missing])
    )
  }
  area_map <- if (legacy) {
    dplyr::distinct(resolved, .data$year, .data$polity_code, .data$area_code)
  } else {
    NULL
  }
  list(data = whep_carry_access(resolved, df), legacy = legacy, map = area_map)
}

.nourish_boundary_exit <- function(out, boundary) {
  if (!isTRUE(boundary$legacy)) {
    return(whep_carry_access(.add_reporting_polity_columns(out), out))
  }
  res <- out |>
    dplyr::left_join(
      boundary$map,
      by = c("year", "polity_code"),
      relationship = "many-to-one"
    ) |>
    dplyr::select(-"polity_code") |>
    dplyr::relocate("area_code", .after = "year") |>
    .add_reporting_polity_columns()
  whep_carry_access(res, out)
}

.nourish_pair_key <- function(a, b) {
  u_a <- unique(a)
  u_b <- unique(b)
  n_b <- length(u_b)
  if (as.double(length(u_a)) * as.double(n_b) <= 2e9) {
    return((match(a, u_a) - 1L) * n_b + match(b, u_b))
  }
  paste(a, b, sep = "\r")
}

.nourish_ensure_polity <- function(df, arg) {
  .check_columns(df, "year", arg)
  if (
    !.has_populated_polity_key(df, "polity_code") &&
      !.has_populated_polity_key(df, "reporting_polity_code") &&
      rlang::has_name(df, "area_code") &&
      nrow(df) > 100L
  ) {
    yr <- df[["year"]]
    ac <- df[["area_code"]]
    key <- .nourish_pair_key(ac, yr)
    u_key <- unique(key)
    if (length(u_key) < nrow(df)) {
      first_pos <- match(u_key, key)
      u_tbl <- tibble::new_tibble(
        list(year = yr[first_pos], area_code = ac[first_pos]),
        nrow = length(u_key)
      )
      u_pol <- .ensure_polity_key(u_tbl)$polity_code
      base_df <- if (data.table::is.data.table(df)) {
        data.table::copy(df)
      } else {
        df
      }
      cols <- as.list(base_df)
      cols$polity_code <- u_pol[match(key, u_key)]
      return(whep_carry_access(tibble::new_tibble(cols, nrow = nrow(df)), df))
    }
  }
  .ensure_polity_key(df)
}

.nourish_check_unique <- function(bounds, arg) {
  n <- nrow(bounds)
  if (n <= 1L) {
    return(invisible())
  }
  key <- .nourish_pair_key(bounds$polity_code, bounds$year)
  extra <- n - length(unique(key))
  if (extra == 0L) {
    return(invisible())
  }
  cli::cli_abort(c(
    "{.field {arg}} must be one row per {.field year} and {.field polity_code}.",
    "x" = "Found {extra} duplicate key{?s} in {n} row{?s}.",
    "i" = "An item or element dimension left in the table multiplies every
           per-capita figure it joins to."
  ))
}

.nourish_match_bounds <- function(x, thresholds) {
  bounds <- .nourish_band_columns(thresholds)
  # A band carrying two rows for one polity-year would not error here: it
  # would DUPLICATE the polity, once per candidate band, and every headcount
  # and class downstream would count it twice. build_nourishment_band() output
  # is unique by construction, but this argument takes any data frame, so the
  # same guard the band applies to its own inputs applies here.
  .nourish_check_unique(bounds, "thresholds")
  x_had_polity <- rlang::has_name(x, "polity_code")
  x_keyed <- .nourish_ensure_polity(x, "x")

  # Match (year, polity_code) against unique bounds without copying all
  # columns of x through a dplyr join.
  x_yr <- x_keyed$year
  x_pol <- x_keyed$polity_code
  b_yr <- bounds$year
  b_pol <- bounds$polity_code
  u_yr <- unique(b_yr)
  u_pol <- unique(b_pol)
  n_yr <- length(u_yr)
  n_grid <- as.double(length(u_pol)) * as.double(n_yr)
  if (nrow(bounds) == 0L || nrow(x_keyed) == 0L) {
    m_idx <- rep(NA_integer_, nrow(x_keyed))
  } else if (n_grid <= 5e6) {
    b_k <- (data.table::chmatch(b_pol, u_pol) - 1L) * n_yr + match(b_yr, u_yr)
    lut <- integer(as.integer(n_grid))
    lut[b_k] <- seq_len(nrow(bounds))
    xp <- data.table::chmatch(x_pol, u_pol, nomatch = 0L)
    xy <- match(x_yr, u_yr, nomatch = 0L)
    m_idx <- rep(NA_integer_, length(x_yr))
    hit_rows <- which(xp > 0L & xy > 0L)
    if (length(hit_rows) > 0L) {
      m_hit <- lut[(xp[hit_rows] - 1L) * n_yr + xy[hit_rows]]
      ok_h <- m_hit > 0L
      if (any(ok_h)) {
        m_idx[hit_rows[ok_h]] <- m_hit[ok_h]
      }
    }
  } else {
    m_idx <- match(
      paste(x_pol, x_yr, sep = "\r"),
      paste(b_pol, b_yr, sep = "\r")
    )
  }
  fl <- bounds$.nourish_floor[m_idx]
  ce <- bounds$.nourish_ceiling[m_idx]
  .nourish_warn_unbanded_vecs(x_pol, fl, ce)

  base <- if (data.table::is.data.table(x_keyed)) {
    data.table::copy(x_keyed)
  } else {
    x_keyed
  }
  if (!x_had_polity && rlang::has_name(base, "polity_code")) {
    base[["polity_code"]] <- NULL
  }
  list(base = base, floor = fl, ceiling = ce)
}

# A per-polity-year band instead of one scalar pair. The arithmetic below is
# already vectorised, so the only work is joining the bounds onto the rows on
# `(year, polity_code)` and refusing to let a row that finds none pass as if
# it had.
.nourish_join_bounds <- function(x, thresholds) {
  matched <- .nourish_match_bounds(x, thresholds)
  out <- matched$base
  out[[".nourish_floor"]] <- matched$floor
  out[[".nourish_ceiling"]] <- matched$ceiling
  whep_carry_access(out, x, thresholds)
}

# The band's own column names, or the short pair, so a caller can pass a
# build_nourishment_band() output straight through.
.nourish_band_columns <- function(thresholds) {
  keyed <- .nourish_ensure_polity(thresholds, "thresholds")
  pairs <- list(
    c("floor_g_cap_day", "ceiling_g_cap_day"),
    c("floor", "ceiling")
  )
  for (nm in pairs) {
    if (all(rlang::has_name(keyed, nm))) {
      return(tibble::new_tibble(
        list(
          year = keyed$year,
          polity_code = keyed$polity_code,
          .nourish_floor = keyed[[nm[1]]],
          .nourish_ceiling = keyed[[nm[2]]]
        ),
        nrow = nrow(keyed)
      ))
    }
  }
  cli::cli_abort(c(
    "A data-frame {.arg thresholds} needs a floor and a ceiling column.",
    i = "Expected {.field floor_g_cap_day}/{.field ceiling_g_cap_day} or
         {.field floor}/{.field ceiling}."
  ))
}

# A row with no band gets NA, not the flat default. Silently falling back would
# mix two threshold vintages inside one classification.
#
# EITHER bound missing is enough. A row matched to a band whose ceiling is NA
# also scores NA, and testing only the floor would let that one through
# unreported -- the country would simply vanish from the classification.
.nourish_warn_unbanded_vecs <- function(polity_code, fl, ce) {
  miss <- is.na(fl) | is.na(ce)
  if (!any(miss)) {
    return(invisible())
  }
  n_miss <- sum(miss)
  polities <- unique(polity_code[miss])
  cli::cli_warn(c(
    "!" = "{n_miss} row{?s} have no threshold band, so their
           {.field nourish} class is {.val {NA}}.",
    "i" = "Polity code{cli::qty(length(polities))}{?s}: {polities}."
  ))
}

.nourish_warn_unbanded <- function(joined) {
  .nourish_warn_unbanded_vecs(
    joined$polity_code,
    joined$.nourish_floor,
    joined$.nourish_ceiling
  )
}

# The default protein floor (62.1) and ceiling (85.05) g/cap/day, read from the
# packaged nourishment thresholds.
.nourish_protein_bounds <- function() {
  nt <- whep::nourishment_thresholds
  is_prot <- nt$metric == "protein"
  floor_val <- nt$value[is_prot & nt$bound == "floor"]
  ceiling_val <- nt$value[is_prot & nt$bound == "ceiling"]
  c(floor = floor_val, ceiling = ceiling_val)
}

# Piecewise Intake_normalization: below the floor scales toward 1, the adequate
# band maps linearly onto [1, 2], and above the ceiling grows past 2.
.nourish_normalize <- function(value, floor_val, ceiling_val) {
  n <- length(value)
  if (n == 0L) {
    return(numeric(0L))
  }
  scalar_bounds <- length(floor_val) == 1L && length(ceiling_val) == 1L
  if (!anyNA(floor_val) && !anyNA(ceiling_val)) {
    out <- 1 + (value - floor_val) / (ceiling_val - floor_val)
    ib <- which(value < floor_val)
    if (length(ib) > 0L) {
      out[ib] <- if (scalar_bounds) {
        value[ib] / floor_val
      } else {
        value[ib] / floor_val[ib]
      }
    }
    ia <- which(value > ceiling_val)
    if (length(ia) > 0L) {
      out[ia] <- if (scalar_bounds) {
        1 + value[ia] / ceiling_val
      } else {
        1 + value[ia] / ceiling_val[ia]
      }
    }
    return(out)
  }
  out <- rep(NA_real_, n)
  below <- !is.na(value) & !is.na(floor_val) & value < floor_val
  above <- !below & !is.na(value) & !is.na(ceiling_val) & value > ceiling_val
  mid <- !below &
    !above &
    !is.na(value) &
    !is.na(floor_val) &
    !is.na(ceiling_val)
  if (scalar_bounds) {
    if (any(below)) {
      out[below] <- value[below] / floor_val
    }
    if (any(above)) {
      out[above] <- 1 + value[above] / ceiling_val
    }
    if (any(mid)) {
      out[mid] <- 1 + (value[mid] - floor_val) / (ceiling_val - floor_val)
    }
  } else {
    if (length(floor_val) == 1L) {
      floor_val <- rep(floor_val, n)
    }
    if (length(ceiling_val) == 1L) {
      ceiling_val <- rep(ceiling_val, n)
    }
    if (any(below)) {
      out[below] <- value[below] / floor_val[below]
    }
    if (any(above)) {
      out[above] <- 1 + value[above] / ceiling_val[above]
    }
    if (any(mid)) {
      out[mid] <- 1 +
        (value[mid] - floor_val[mid]) / (ceiling_val[mid] - floor_val[mid])
    }
  }
  out
}

# Under below a score of 1, Adequate below 2, Over at or above 2.
.nourish_classify <- function(value_norm) {
  n <- length(value_norm)
  if (n == 0L) {
    return(character(0L))
  }
  out <- rep("Over", n)
  i_adeq <- which(value_norm < 2)
  if (length(i_adeq) > 0L) {
    out[i_adeq] <- "Adequate"
  }
  i_under <- which(value_norm < 1)
  if (length(i_under) > 0L) {
    out[i_under] <- "Under"
  }
  i_na <- which(is.na(value_norm))
  if (length(i_na) > 0L) {
    out[i_na] <- NA_character_
  }
  out
}

# Probabilistic state-space pre-1962 back-casting and uncertainty propagation
# for `build_primary_production()`.
#
# Covariate choices follow empirical 20- and 40-year FAOSTAT holdout benchmarks
# (Policy 7) and pre-1961 historical calibration against `international-yields`
# (Policy 10):
#   - Crops (ha, tonnes): LUH2 Cropland (population fallback)
#   - Granivores (pigs, poultry heads): population (agriland fallback)
#   - Grazers (cattle, sheep, goats, etc.): geometric mean of agriland and pop
#   - Livestock yields (t_head, t_LU): damped GDPpc^0.25 (pop^0.25 fallback;
#     ssm_local fallback when neither covariate is available)
#   - Crop yields (t_ha): `international-yields` (pop^0.50 fallback)
#
# Pre-1961 anchors use flag-weighted observation SDs from
# `default_flag_reliability()` combined with de-trended single-year anomaly
# down-weighting over the 1961-1965 anchor window (Policy 8), while keeping
# all observed values untouched (`denoise_observed = FALSE`).

#' Diagnose pre-1961 "Meat nes" (1166) back-cast exposure and collapse signals
#'
#' @description
#' Quantifies per-polity pre-1961 land- and population-proxy back-cast exposure
#' for FAOSTAT item `1166` ("Meat nes") and screens for post-1986 commercial
#' whaling moratorium collapse signals (`whep#1538`). Under FAO (1994,
#' *Definition and Classification of Commodities*, chapter 17, p. 92), item
#' `1166` includes marine mammals alongside terrestrial minor meats, so in
#' whaling countries such as Japan its 1961 anchor is mostly whale meat
#' (Shapiro 1965, *The Fisheries of Japan*, US Fish and Wildlife Service
#' Circular 233, Table 8, p. 13).
#'
#' For each polity present for `item_code`, the helper reports the 1961 anchor,
#' the 1961-1965 peak, the post-1986 moratorium median (`1987:2000`), the
#' collapse ratios relative to 1961 and to the 1961-1965 peak, and the total
#' `1850:1960` proxy back-cast mass and row count. When a `source` column is
#' present, only proxy back-cast rows (labels matching
#' `build_primary_production()`'s `"legacy"` and `"ssm_proxy"` back-cast
#' suffixes) are counted toward pre-1961 back-cast exposure, so observed
#' historical rows are excluded. When `source` is absent, all finite
#' `1850:1960` rows are counted.
#'
#' The default `collapse_ratio_threshold = 0.25` (a drop of at least 75 percent
#' from the 1961 anchor or the 1961-1965 peak into `1987:2000`) is an assumed,
#' unverified screening heuristic, not a sourced marine-share estimator.
#' Non-mutating diagnostic; alters no published production value.
#'
#' @param production Data frame, tibble, or `data.table` of production rows
#'   with columns `year`, `item_prod_code`, `value`, and a territorial key
#'   (`polity_code`, `reporting_polity_code`, or `area_code`). When a `unit`
#'   column is present and contains `"tonnes"`, rows are filtered to `"tonnes"`
#'   so head counts are never mixed into mass totals; otherwise mixed units
#'   abort. An optional `source` column separates proxy back-cast rows from
#'   observed pre-1961 rows.
#' @param item_code Integer scalar. FAOSTAT production item code to diagnose.
#'   Default `1166L` ("Meat nes").
#' @param collapse_ratio_threshold Numeric scalar in `(0, 1]`. Polities with
#'   positive pre-moratorium output above `min_anchor_value`, at least one
#'   observation in `1987:2000`, and either `collapse_ratio` or
#'   `peak_collapse_ratio` at or below this threshold receive
#'   `moratorium_collapse_flag = TRUE`. Assumed, unverified screening
#'   threshold; default `0.25`.
#' @param min_anchor_value Non-negative numeric scalar. Minimum `anchor_1961`
#'   or `peak_1961_1965` required before a polity can be flagged, in the same
#'   units as `production$value`. Default `0`.
#'
#' @return A tibble ordered by descending `moratorium_collapse_flag`,
#'   descending `pre_1961_backcast_mass`, descending `anchor_1961`, and
#'   `polity_code`, with columns:
#'   - `polity_code`: year-aware reporting polity code.
#'   - `anchor_1961`: total value in `1961` (`NA` when `1961` is absent).
#'   - `peak_1961_1965`: maximum annual value across `1961:1965`.
#'   - `post_1986_median`: median annual value across `1987:2000`.
#'   - `n_post_1986`: integer count of years observed in `1987:2000`.
#'   - `collapse_ratio`: `post_1986_median / anchor_1961` when `anchor_1961 >
#'     0`, else `NA`.
#'   - `peak_collapse_ratio`: `post_1986_median / peak_1961_1965` when
#'     `peak_1961_1965 > 0`, else `NA`.
#'   - `pre_1961_backcast_mass`: summed `1850:1960` proxy back-cast mass.
#'   - `pre_1961_backcast_rows`: integer count of `1850:1960` proxy back-cast
#'     rows.
#'   - `moratorium_collapse_flag`: logical screening flag for a post-1986
#'     collapse signal.
#'
#'   Carries a `summary` attribute (`attr(x, "summary")`) listing global polity
#'   counts, flagged counts, total and flagged pre-1961 back-cast mass, and the
#'   flagged share of total pre-1961 back-cast mass.
#'
#' @export
#'
#' @examples
#' prod_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
#'   1959L, "JPN-1952-2025", 1166L,           "tonnes", 165,    "LUH2_agriland",
#'   1960L, "JPN-1952-2025", 1166L,           "tonnes", 175,    "LUH2_agriland",
#'   1961L, "JPN-1952-2025", 1166L,           "tonnes", 179,    "FAOSTAT_prod",
#'   1965L, "JPN-1952-2025", 1166L,           "tonnes", 218,    "FAOSTAT_prod",
#'   1987L, "JPN-1952-2025", 1166L,           "tonnes", 5,      "FAOSTAT_prod",
#'   2000L, "JPN-1952-2025", 1166L,           "tonnes", 3,      "FAOSTAT_prod",
#'   1960L, "FRA-1919-2025", 1166L,           "tonnes", 135,    "LUH2_agriland",
#'   1961L, "FRA-1919-2025", 1166L,           "tonnes", 140,    "FAOSTAT_prod",
#'   1987L, "FRA-1919-2025", 1166L,           "tonnes", 178,    "FAOSTAT_prod"
#' )
#' diag <- diagnose_meat_nes_backcast(prod_ex)
#' diag[, c("polity_code", "collapse_ratio", "moratorium_collapse_flag")]
diagnose_meat_nes_backcast <- function(
  production,
  item_code = 1166L,
  collapse_ratio_threshold = 0.25,
  min_anchor_value = 0
) {
  item_code <- .validate_meat_nes_diag(
    production,
    item_code = item_code,
    collapse_ratio_threshold = collapse_ratio_threshold,
    min_anchor_value = min_anchor_value
  )
  pol_df <- .ensure_polity_key(production)
  code_int <- suppressWarnings(as.integer(pol_df[["item_prod_code"]]))
  yr_int <- suppressWarnings(as.integer(pol_df[["year"]]))
  val_num <- suppressWarnings(as.numeric(pol_df[["value"]]))
  pol_chr <- as.character(pol_df[["polity_code"]])

  keep <- !is.na(code_int) &
    code_int == item_code &
    !is.na(pol_chr) &
    nzchar(pol_chr) &
    !is.na(yr_int) &
    is.finite(val_num)
  if (!any(keep)) {
    return(whep_carry_access(
      .meat_nes_diag_empty(
        item_code = item_code,
        collapse_ratio_threshold = collapse_ratio_threshold,
        min_anchor_value = min_anchor_value
      ),
      production
    ))
  }

  keep <- .meat_nes_filter_units(pol_df, keep)
  if (!any(keep)) {
    return(whep_carry_access(
      .meat_nes_diag_empty(
        item_code = item_code,
        collapse_ratio_threshold = collapse_ratio_threshold,
        min_anchor_value = min_anchor_value
      ),
      production
    ))
  }

  sub_pol <- pol_chr[keep]
  sub_yr <- yr_int[keep]
  sub_val <- val_num[keep]
  in_pre <- sub_yr >= 1850L & sub_yr <= 1960L
  is_pre_backcast <- if (rlang::has_name(pol_df, "source")) {
    in_pre & .is_meat_nes_proxy_source(pol_df[["source"]][keep])
  } else {
    in_pre
  }

  out <- .meat_nes_diag_summarise(
    pol_chr = sub_pol,
    yr_int = sub_yr,
    val_num = sub_val,
    is_pre_backcast = is_pre_backcast,
    collapse_ratio_threshold = collapse_ratio_threshold,
    min_anchor_value = min_anchor_value
  )
  attr(out, "summary") <- .meat_nes_diag_summary(
    out,
    item_code = item_code,
    collapse_ratio_threshold = collapse_ratio_threshold,
    min_anchor_value = min_anchor_value
  )
  whep_carry_access(out, production)
}

.is_meat_nes_proxy_source <- function(source) {
  src <- dplyr::coalesce(as.character(source), "")
  stringr::str_ends(src, "_agriland") |
    stringr::str_ends(src, "_agriland_pop") |
    src %in% c("SSM_pop", "historical_SSM_pop")
}

.validate_meat_nes_diag <- function(
  production,
  item_code,
  collapse_ratio_threshold,
  min_anchor_value
) {
  if (!is.data.frame(production)) {
    cli::cli_abort(
      "{.arg production} must be a data frame.",
      class = "whep_error_meat_nes_diag_input"
    )
  }
  req_cols <- c("year", "item_prod_code", "value")
  missing_cols <- req_cols[!rlang::has_name(production, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg production} is missing required column{?s}: \\
       {.field {missing_cols}}.",
      class = "whep_error_meat_nes_diag_input"
    )
  }
  if (
    !is.numeric(item_code) ||
      length(item_code) != 1L ||
      !is.finite(item_code) ||
      abs(item_code) > .Machine$integer.max ||
      item_code != trunc(item_code)
  ) {
    cli::cli_abort(
      "{.arg item_code} must be a single finite integer.",
      class = "whep_error_meat_nes_diag_input"
    )
  }
  if (
    !is.numeric(collapse_ratio_threshold) ||
      length(collapse_ratio_threshold) != 1L ||
      !is.finite(collapse_ratio_threshold) ||
      collapse_ratio_threshold <= 0 ||
      collapse_ratio_threshold > 1
  ) {
    cli::cli_abort(
      "{.arg collapse_ratio_threshold} must be a finite number in (0, 1].",
      class = "whep_error_meat_nes_diag_input"
    )
  }
  if (
    !is.numeric(min_anchor_value) ||
      length(min_anchor_value) != 1L ||
      !is.finite(min_anchor_value) ||
      min_anchor_value < 0
  ) {
    cli::cli_abort(
      "{.arg min_anchor_value} must be a single non-negative finite number.",
      class = "whep_error_meat_nes_diag_input"
    )
  }
  as.integer(item_code)
}

.meat_nes_filter_units <- function(pol_df, keep) {
  if (!rlang::has_name(pol_df, "unit")) {
    return(keep)
  }
  u_chr <- as.character(pol_df[["unit"]])
  if ("tonnes" %in% u_chr[keep]) {
    return(keep & (u_chr %in% "tonnes"))
  }
  .abort_if_units_mixed(pol_df[keep, , drop = FALSE], "production")
  keep
}

.meat_nes_diag_summarise <- function(
  pol_chr,
  yr_int,
  val_num,
  is_pre_backcast,
  collapse_ratio_threshold,
  min_anchor_value
) {
  ann_key <- paste(pol_chr, yr_int, sep = "\x1f")
  ann_sum <- rowsum(val_num, ann_key, reorder = FALSE)[, 1L]
  ann_first <- match(names(ann_sum), ann_key)
  ann_pol <- pol_chr[ann_first]
  ann_yr <- yr_int[ann_first]

  pols <- unique(pol_chr)
  n_pol <- length(pols)

  idx_1961 <- ann_yr == 1961L
  anchor_1961 <- rep(NA_real_, n_pol)
  anchor_1961[match(ann_pol[idx_1961], pols)] <- unname(ann_sum[idx_1961])

  idx_peak <- ann_yr >= 1961L & ann_yr <= 1965L
  peak_1961_1965 <- rep(NA_real_, n_pol)
  if (any(idx_peak)) {
    pk_split <- split(unname(ann_sum[idx_peak]), ann_pol[idx_peak])
    pk_vals <- vapply(pk_split, max, numeric(1L))
    peak_1961_1965[match(names(pk_vals), pols)] <- pk_vals
  }

  idx_post <- ann_yr >= 1987L & ann_yr <= 2000L
  post_1986_median <- rep(NA_real_, n_pol)
  n_post_1986 <- integer(n_pol)
  if (any(idx_post)) {
    post_split <- split(unname(ann_sum[idx_post]), ann_pol[idx_post])
    post_med <- vapply(post_split, stats::median, numeric(1L))
    post_n <- lengths(post_split)
    m_post <- match(names(post_med), pols)
    post_1986_median[m_post] <- post_med
    n_post_1986[m_post] <- as.integer(post_n)
  }

  pre_mass <- numeric(n_pol)
  pre_rows <- integer(n_pol)
  if (any(is_pre_backcast)) {
    pre_pol <- pol_chr[is_pre_backcast]
    pre_sum <- rowsum(val_num[is_pre_backcast], pre_pol, reorder = FALSE)[, 1L]
    pre_mass[match(names(pre_sum), pols)] <- unname(pre_sum)
    pre_rows <- as.integer(tabulate(match(pre_pol, pols), nbins = n_pol))
  }

  collapse_ratio <- dplyr::if_else(
    !is.na(anchor_1961) & anchor_1961 > 0 & !is.na(post_1986_median),
    post_1986_median / anchor_1961,
    NA_real_
  )
  peak_collapse_ratio <- dplyr::if_else(
    !is.na(peak_1961_1965) & peak_1961_1965 > 0 & !is.na(post_1986_median),
    post_1986_median / peak_1961_1965,
    NA_real_
  )
  has_anchor <- (!is.na(anchor_1961) & anchor_1961 > min_anchor_value) |
    (!is.na(peak_1961_1965) & peak_1961_1965 > min_anchor_value)
  hit_ratio <- (!is.na(collapse_ratio) &
    collapse_ratio <= collapse_ratio_threshold) |
    (!is.na(peak_collapse_ratio) &
      peak_collapse_ratio <= collapse_ratio_threshold)
  collapse_flag <- has_anchor & (n_post_1986 > 0L) & hit_ratio

  ord <- order(
    !collapse_flag,
    -pre_mass,
    -dplyr::coalesce(anchor_1961, -Inf),
    pols
  )
  tibble::tibble(
    polity_code = pols[ord],
    anchor_1961 = anchor_1961[ord],
    peak_1961_1965 = peak_1961_1965[ord],
    post_1986_median = post_1986_median[ord],
    n_post_1986 = n_post_1986[ord],
    collapse_ratio = collapse_ratio[ord],
    peak_collapse_ratio = peak_collapse_ratio[ord],
    pre_1961_backcast_mass = pre_mass[ord],
    pre_1961_backcast_rows = pre_rows[ord],
    moratorium_collapse_flag = collapse_flag[ord]
  )
}

.meat_nes_diag_empty <- function(
  item_code,
  collapse_ratio_threshold,
  min_anchor_value
) {
  out <- tibble::tibble(
    polity_code = character(),
    anchor_1961 = numeric(),
    peak_1961_1965 = numeric(),
    post_1986_median = numeric(),
    n_post_1986 = integer(),
    collapse_ratio = numeric(),
    peak_collapse_ratio = numeric(),
    pre_1961_backcast_mass = numeric(),
    pre_1961_backcast_rows = integer(),
    moratorium_collapse_flag = logical()
  )
  attr(out, "summary") <- .meat_nes_diag_summary(
    out,
    item_code = item_code,
    collapse_ratio_threshold = collapse_ratio_threshold,
    min_anchor_value = min_anchor_value
  )
  out
}

.meat_nes_diag_summary <- function(
  tbl,
  item_code,
  collapse_ratio_threshold,
  min_anchor_value
) {
  flagged <- tbl$moratorium_collapse_flag
  total_pre <- sum(tbl$pre_1961_backcast_mass)
  flagged_pre <- sum(tbl$pre_1961_backcast_mass[flagged])
  list(
    item_code = as.integer(item_code),
    collapse_ratio_threshold = as.numeric(collapse_ratio_threshold),
    min_anchor_value = as.numeric(min_anchor_value),
    n_polities = nrow(tbl),
    n_flagged = as.integer(sum(flagged)),
    total_pre_1961_backcast_mass = total_pre,
    flagged_pre_1961_backcast_mass = flagged_pre,
    flagged_share_of_backcast = if (total_pre > 0) {
      flagged_pre / total_pre
    } else {
      NA_real_
    },
    total_anchor_1961 = sum(tbl$anchor_1961, na.rm = TRUE),
    flagged_anchor_1961 = sum(tbl$anchor_1961[flagged], na.rm = TRUE)
  )
}

.ssm_backcast_sd_scale <- function() {
  tibble::tibble(
    gap_position = c("backward", "interior", "forward"),
    scale_factor = c(2.0, 1.53, 2.0)
  )
}

.granivore_anim_codes <- function() {
  ac <- whep::animals_codes
  gran <- ac[!is.na(ac$Graniv_grazers) & ac$Graniv_grazers == "Granivores", ]
  unique(stats::na.omit(as.numeric(c(gran$Item_Code, gran$item_cbs_code))))
}

# Assign dense integer group ids via C radix hashing without pasting millions
# of composite strings into R's global CHARSXP pool (whep#777).
.bc_group_id <- function(dt, cols) {
  if (nrow(dt) == 0L) {
    return(integer(0L))
  }
  sub <- data.table::setDT(as.list(dt)[cols])
  sub[, (".bc_gid") := .GRP, by = cols][[".bc_gid"]]
}

# Dense boolean series eligibility on 1..k_max integer group ids (zero hashing).
.bc_has_both_masks <- function(gid, k_max, mask_a, mask_b) {
  if (length(gid) == 0L || k_max <= 0L) {
    return(logical(length(gid)))
  }
  a <- logical(k_max)
  b <- logical(k_max)
  if (any(mask_a)) {
    a[gid[mask_a]] <- TRUE
  }
  if (any(mask_b)) {
    b[gid[mask_b]] <- TRUE
  }
  (a & b)[gid]
}

.bc_median3 <- function(a, b, c) {
  lo <- pmin(a, b)
  hi <- pmax(a, b)
  pmax(lo, pmin(hi, c))
}

.bc_median4 <- function(a, b, c, d) {
  lo1 <- pmin(a, b)
  hi1 <- pmax(a, b)
  lo2 <- pmin(c, d)
  hi2 <- pmax(c, d)
  (pmax(lo1, lo2) + pmin(hi1, hi2)) / 2
}

# Bose-Nelson 6-element sorting network; bit-exact with stats::median().
.bc_median6 <- function(x1, x2, x3, x4, x5, x6) {
  a <- pmin(x1, x2)
  b <- pmax(x1, x2)
  x1 <- a
  x2 <- b
  a <- pmin(x3, x4)
  b <- pmax(x3, x4)
  x3 <- a
  x4 <- b
  a <- pmin(x5, x6)
  b <- pmax(x5, x6)
  x5 <- a
  x6 <- b
  a <- pmin(x1, x3)
  b <- pmax(x1, x3)
  x1 <- a
  x3 <- b
  a <- pmin(x2, x4)
  b <- pmax(x2, x4)
  x2 <- a
  x4 <- b
  a <- pmin(x1, x5)
  b <- pmax(x1, x5)
  x1 <- a
  x5 <- b
  a <- pmin(x3, x5)
  b <- pmax(x3, x5)
  x3 <- a
  x5 <- b
  a <- pmin(x2, x6)
  b <- pmax(x2, x6)
  x2 <- a
  x6 <- b
  a <- pmin(x4, x6)
  b <- pmax(x4, x6)
  x4 <- a
  x6 <- b
  a <- pmin(x2, x3)
  b <- pmax(x2, x3)
  x2 <- a
  x3 <- b
  a <- pmin(x4, x5)
  b <- pmax(x4, x5)
  x4 <- a
  x5 <- b
  a <- pmin(x3, x4)
  b <- pmax(x3, x4)
  (a + b) / 2
}

# Typed first-match lookup without pasting multi-column composite strings.
.bc_typed_match <- function(lhs, rhs, join_cols) {
  if (nrow(lhs) == 0L || nrow(rhs) == 0L) {
    return(rep(NA_integer_, nrow(lhs)))
  }
  q <- data.table::setDT(as.list(lhs)[join_cols])
  r <- data.table::setDT(as.list(rhs)[join_cols])
  for (col in join_cols) {
    qv <- q[[col]]
    rv <- r[[col]]
    if (is.factor(qv) || is.factor(rv)) {
      if (!is.character(qv)) {
        data.table::set(q, j = col, value = as.character(qv))
      }
      if (!is.character(rv)) {
        data.table::set(r, j = col, value = as.character(rv))
      }
    } else if (typeof(qv) != typeof(rv)) {
      if (is.numeric(qv) && is.numeric(rv)) {
        if (is.double(qv) && is.integer(rv)) {
          data.table::set(r, j = col, value = as.double(rv))
        } else if (is.integer(qv) && is.double(rv)) {
          data.table::set(q, j = col, value = as.double(qv))
        }
      } else {
        data.table::set(q, j = col, value = as.character(qv))
        data.table::set(r, j = col, value = as.character(rv))
      }
    }
  }
  r[q, on = join_cols, which = TRUE, mult = "first"]
}

.read_backcast_covariates <- function(
  years,
  land_areas = NULL,
  federation_land = "none"
) {
  raw <- tryCatch(
    .read_input("gdp-population", years = years, year_col = "Year"),
    error = function(e) NULL
  )
  if (is.null(raw) || nrow(raw) == 0L) {
    return(NULL)
  }
  .build_backcast_pop_wide(
    raw,
    land_areas = land_areas,
    federation_land = federation_land
  )
}

.build_backcast_pop_wide <- function(
  pop_raw,
  land_areas = NULL,
  federation_land = "none"
) {
  dt <- data.table::as.data.table(pop_raw)
  req <- c("Year", "area_code", "pop")
  if (!all(req %in% names(dt))) {
    return(NULL)
  }
  has_gdppc <- "GDPpc" %in% names(dt)
  yr_vec <- as.integer(dt[["Year"]])
  iso_vec <- as.character(dt[["area_code"]])
  pop_vec <- as.numeric(dt[["pop"]])
  gdp_vec <- if (has_gdppc) {
    as.numeric(dt[["GDPpc"]])
  } else {
    rep(NA_real_, nrow(dt))
  }

  keep <- !is.na(yr_vec) &
    !is.na(iso_vec) &
    nzchar(iso_vec) &
    is.finite(pop_vec) &
    pop_vec > 0
  if (!any(keep)) {
    return(NULL)
  }

  dt_iso <- data.table::data.table(
    year = yr_vec[keep],
    iso3c = iso_vec[keep],
    pop = pop_vec[keep],
    gdppc = gdp_vec[keep]
  )
  years <- sort(unique(dt_iso[["year"]]))

  direct_bridge <- .backcast_direct_bridge(years, land_areas = land_areas)
  direct_out <- .aggregate_pop_by_bridge(dt_iso, direct_bridge)

  # Policy 10: prefer native BLX/CSK/SUN/YUG rows present in `gdp-population`;
  # fall back to successor-union aggregation only for (year, polity_code) pairs
  # lacking a native row.
  fed_out <- NULL
  has_land_geo <- !is.null(land_areas) &&
    "iso3c" %in% names(land_areas) &&
    any(c("polity_code", "area_code") %in% names(land_areas))
  if (identical(federation_land, "successor_union") && has_land_geo) {
    fed <- .federation_land_bridge(data.table::as.data.table(land_areas))
    if (nrow(fed) > 0L) {
      n_fed <- nrow(fed)
      fed_yr <- rep(years, each = n_fed)
      fed_base_pol <- rep(
        as.character(fed[["polity_code"]]),
        times = length(years)
      )
      fed_yr_pol <- .prod_resolve_polity_vec(
        rep(as.integer(fed[["area_code"]]), times = length(years)),
        fed_yr,
        fallback_retired = TRUE
      )
      fed_bridge <- data.table::data.table(
        iso3c = rep(as.character(fed[["iso3c"]]), times = length(years)),
        year = fed_yr,
        polity_code = data.table::fcoalesce(fed_yr_pol, fed_base_pol)
      )
      fed_bridge <- unique(fed_bridge[!is.na(polity_code)])
      fed_out <- .aggregate_pop_by_bridge(dt_iso, fed_bridge)
      if (!is.null(fed_out) && !is.null(direct_out) && nrow(direct_out) > 0L) {
        direct_keys <- paste(
          direct_out[["year"]],
          direct_out[["polity_code"]],
          sep = "\x1f"
        )
        fed_keys <- paste(
          fed_out[["year"]],
          fed_out[["polity_code"]],
          sep = "\x1f"
        )
        fed_out <- fed_out[!(fed_keys %in% direct_keys)]
      }
    }
  }

  parts <- list(direct_out, fed_out)
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(NULL)
  }
  out <- data.table::rbindlist(parts, use.names = TRUE)
  out <- .prod_attach_legacy_col(out)
  whep_carry_access(out[], pop_raw, land_areas)
}

.backcast_direct_bridge <- function(years, land_areas = NULL) {
  parts <- list()
  if (
    !is.null(land_areas) &&
      "iso3c" %in% names(land_areas) &&
      any(c("polity_code", "area_code") %in% names(land_areas))
  ) {
    la <- .prod_ensure_polity(data.table::as.data.table(land_areas))
    iso <- as.character(la[["iso3c"]])
    pc <- as.character(la[["polity_code"]])
    ok <- !is.na(iso) & nzchar(iso) & !is.na(pc) & nzchar(pc)
    if (any(ok)) {
      if ("year" %in% names(la)) {
        la_yr <- as.integer(la[["year"]])
        ok <- ok & !is.na(la_yr) & (la_yr %in% years)
        if (any(ok)) {
          parts[[length(parts) + 1L]] <- unique(data.table::data.table(
            iso3c = iso[ok],
            year = la_yr[ok],
            polity_code = pc[ok]
          ))
        }
      } else {
        pairs <- unique(data.table::data.table(
          iso3c = iso[ok],
          polity_code = pc[ok]
        ))
        parts[[length(parts) + 1L]] <- data.table::data.table(
          iso3c = rep(pairs[["iso3c"]], times = length(years)),
          year = rep(years, each = nrow(pairs)),
          polity_code = rep(pairs[["polity_code"]], times = length(years))
        )
      }
    }
  }

  # Policy 11 / #1718: year-aware ISO3 -> polity_code bridge from
  # `whep::polity_area_crosswalk`.
  cw_bridge <- .iso3_year_polity_bridge(
    years = years,
    include_unmapped = TRUE,
    collapse_pre_split = TRUE
  )
  cw_bridge <- cw_bridge[!is.na(polity_code)]
  if (nrow(cw_bridge) > 0L) {
    cw_bridge <- unique(data.table::data.table(
      iso3c = as.character(cw_bridge[["iso3c"]]),
      year = as.integer(cw_bridge[["year"]]),
      polity_code = as.character(cw_bridge[["polity_code"]])
    ))
    if (length(parts) > 0L) {
      covered <- paste(
        parts[[1L]][["iso3c"]],
        parts[[1L]][["year"]],
        sep = "\x1f"
      )
      cw_keys <- paste(cw_bridge[["iso3c"]], cw_bridge[["year"]], sep = "\x1f")
      cw_bridge <- cw_bridge[!(cw_keys %in% covered)]
    }
    if (nrow(cw_bridge) > 0L) {
      parts[[length(parts) + 1L]] <- cw_bridge
    }
  }

  if (length(parts) == 0L) {
    return(data.table::data.table(
      iso3c = character(0),
      year = integer(0),
      polity_code = character(0)
    ))
  }
  unique(data.table::rbindlist(parts, use.names = TRUE))
}

.aggregate_pop_by_bridge <- function(dt_iso, bridge) {
  if (is.null(bridge) || nrow(bridge) == 0L || nrow(dt_iso) == 0L) {
    return(NULL)
  }
  joined <- merge(
    dt_iso,
    bridge,
    by = c("iso3c", "year"),
    allow.cartesian = TRUE,
    sort = FALSE
  )
  if (nrow(joined) == 0L) {
    return(NULL)
  }
  joined_pop <- joined[["pop"]]
  joined_gdp <- joined[["gdppc"]]
  ok_gdp <- is.finite(joined_gdp) &
    joined_gdp > 0 &
    is.finite(joined_pop) &
    joined_pop > 0
  data.table::set(
    joined,
    j = "..gdp_num",
    value = ifelse(ok_gdp, joined_gdp * joined_pop, 0)
  )
  data.table::set(
    joined,
    j = "..gdp_den",
    value = ifelse(ok_gdp, joined_pop, 0)
  )

  out <- joined[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code"),
    .SDcols = c("pop", "..gdp_num", "..gdp_den")
  ]
  pop_sum <- out[["pop"]]
  pop_sum[pop_sum <= 0] <- NA_real_
  gdp_den <- out[["..gdp_den"]]
  gdp_w <- ifelse(gdp_den > 0, out[["..gdp_num"]] / gdp_den, NA_real_)
  gdp_w[!is.finite(gdp_w) | gdp_w <= 0] <- NA_real_

  data.table::data.table(
    year = as.integer(out[["year"]]),
    polity_code = as.character(out[["polity_code"]]),
    pop = pop_sum,
    gdppc = gdp_w
  )
}

.theil_sen_slope <- function(x, y) {
  n <- length(x)
  if (n < 2L) {
    return(0)
  }
  idx_i <- rep(seq_len(n - 1L), times = rev(seq_len(n - 1L)))
  idx_j <- sequence(rev(seq_len(n - 1L)), from = seq.int(2L, n))
  dx <- x[idx_j] - x[idx_i]
  ok <- !is.na(dx) & dx != 0
  if (!any(ok)) {
    return(0)
  }
  stats::median((y[idx_j[ok]] - y[idx_i[ok]]) / dx[ok])
}

.yield_flag_lookup <- function(df) {
  if (!("fao_flag" %in% names(df))) {
    return(NULL)
  }
  dt <- .prod_ensure_polity(
    if (data.table::is.data.table(df)) df else data.table::setDT(as.list(df)),
    .copy = FALSE
  )
  flg <- as.character(dt[["fao_flag"]])
  unt <- as.character(dt[["unit"]])
  keep <- (unt %in% c("tonnes", "t")) & !is.na(flg) & nzchar(flg)
  if (!any(keep)) {
    return(NULL)
  }
  keep_i <- which(keep)
  flg_k <- flg[keep_i]
  vocab <- unique(flg_k)
  fid <- data.table::chmatch(flg_k, vocab)
  sub <- data.table::data.table(
    year = as.integer(dt[["year"]][keep_i]),
    polity_code = as.character(dt[["polity_code"]][keep_i]),
    item_prod_code = dt[["item_prod_code"]][keep_i],
    .f_id = fid
  )
  j_call <- call(
    "list",
    .f_lo = call("min", as.name(".f_id")),
    .f_hi = call("max", as.name(".f_id"))
  )
  out <- sub[, eval(j_call), by = c("year", "polity_code", "item_prod_code")]
  out <- out[out[[".f_lo"]] == out[[".f_hi"]]]
  data.table::set(out, j = "fao_flag", value = vocab[out[[".f_lo"]]])
  data.table::set(out, j = c(".f_lo", ".f_hi"), value = NULL)
  whep_carry_access(out, df)
}

.bc_dedup_flag_lookup <- function(fl_dt, fl_keys) {
  flg_v <- as.character(fl_dt[["fao_flag"]])
  ok_f <- which(!is.na(flg_v) & nzchar(flg_v))
  if (length(ok_f) == 0L) {
    return(NULL)
  }
  flg_k <- flg_v[ok_f]
  vocab <- unique(flg_k)
  fl_sub <- data.table::setDT(lapply(as.list(fl_dt)[fl_keys], `[`, ok_f))
  data.table::set(
    fl_sub,
    j = ".f_id",
    value = data.table::chmatch(flg_k, vocab)
  )
  j_fl <- call(
    "list",
    .f_lo = call("min", as.name(".f_id")),
    .f_hi = call("max", as.name(".f_id"))
  )
  out <- fl_sub[, eval(j_fl), by = fl_keys]
  out <- out[out[[".f_lo"]] == out[[".f_hi"]]]
  data.table::set(out, j = "fao_flag", value = vocab[out[[".f_lo"]]])
  data.table::set(out, j = c(".f_lo", ".f_hi"), value = NULL)
  out
}

# Policy 8: Flag-weighted + de-trended robust pre-1961 anchor observation SD.
# Maps FAOSTAT flags through `default_flag_reliability()` and inflates `obs_sd`
# on the first observed anchor year in `anchor_window` (1961-1965) when it is a
# single-year outlier relative to BOTH the Theil-Sen de-trended level and the
# flat median of the remaining anchor years. Genuine monotonic trends do not
# trigger inflation, and series with pre-1961 `historical_*` anchors stay
# untouched.
.compute_robust_anchor_sd <- function(
  dt,
  group_cols,
  value_col,
  proxy_col = NULL,
  beta_col = NULL,
  flag_col = NULL,
  anchor_window = 1961L:1965L,
  k_thresh = 3.0,
  min_dev = 0.08,
  sd_mult = 2.0
) {
  n <- nrow(dt)
  if (n == 0L) {
    return(numeric(0))
  }

  out_sd <- rep(0.03, n)
  if (!is.null(flag_col) && flag_col %in% names(dt)) {
    rel <- default_flag_reliability()
    flgs <- as.character(dt[[flag_col]])
    mapped <- as.numeric(rel$obs_sd_log[match(flgs, as.character(rel$flag))])
    mapped[is.na(mapped)] <- 0.20
    out_sd <- mapped
  }

  yr <- as.integer(dt[["year"]])
  val <- as.numeric(dt[[value_col]])
  pos_val <- is.finite(val) & val > 0

  win_lo <- min(anchor_window)
  win_hi <- max(anchor_window)

  if (!is.null(proxy_col) && proxy_col %in% names(dt)) {
    px <- as.numeric(dt[[proxy_col]])
    ok_px <- is.finite(px) & px > 0
    beta_v <- if (!is.null(beta_col) && beta_col %in% names(dt)) {
      bv <- as.numeric(dt[[beta_col]])
      bv[!is.finite(bv)] <- 1.0
      bv
    } else {
      rep(1.0, n)
    }
  } else {
    px <- rep(1.0, n)
    ok_px <- rep(TRUE, n)
    beta_v <- rep(0.0, n)
  }

  in_win <- pos_val & ok_px & !is.na(yr) & yr >= win_lo & yr <= win_hi
  if (!any(in_win)) {
    return(pmax(out_sd, 1e-4))
  }

  # Restrict group-id hashing to rows that can participate in `has_pre` or
  # `in_win` instead of hashing multi-million-row missing pre-1961 panels.
  rel_idx <- which(pos_val & !is.na(yr) & yr <= win_hi)
  dt_rel <- data.table::setDT(lapply(as.list(dt)[group_cols], `[`, rel_idx))
  skey_rel <- .bc_group_id(dt_rel, group_cols)
  rm(dt_rel)
  k_rel <- max(skey_rel)

  is_pre_rel <- yr[rel_idx] < win_lo
  has_pre_lut <- logical(k_rel)
  if (any(is_pre_rel)) {
    has_pre_lut[skey_rel[is_pre_rel]] <- TRUE
  }
  cand_rel <- which(in_win[rel_idx] & !has_pre_lut[skey_rel])
  if (length(cand_rel) == 0L) {
    return(pmax(out_sd, 1e-4))
  }

  cand_idx <- rel_idx[cand_rel]
  skey_cand <- skey_rel[cand_rel]
  yr_cand <- yr[cand_idx]
  z_cand <- log(val[cand_idx]) - beta_v[cand_idx] * log(px[cand_idx])

  ord <- order(skey_cand, yr_cand, method = "radix")
  cand_idx <- cand_idx[ord]
  skey_cand <- skey_cand[ord]
  yr_cand <- yr_cand[ord]
  z_cand <- z_cand[ord]

  nc <- length(cand_idx)
  starts <- c(1L, which(skey_cand[-1L] != skey_cand[-nc]) + 1L)
  ends <- c(starts[-1L] - 1L, nc)
  lens <- ends - starts + 1L
  big <- which(lens >= 4L)
  if (length(big) == 0L) {
    return(pmax(out_sd, 1e-4))
  }

  starts <- starts[big]
  lens <- lens[big]
  fallback_pos <- integer(0L)

  # Vectorized bit-exact fast path for 4-year anchor groups (3 rest points).
  g4 <- which(lens == 4L)
  if (length(g4) > 0L) {
    s4 <- starts[g4]
    y1 <- yr_cand[s4]
    y2 <- yr_cand[s4 + 1L]
    y3 <- yr_cand[s4 + 2L]
    y4 <- yr_cand[s4 + 3L]
    strict4 <- (y2 > y1) & (y3 > y2) & (y4 > y3)
    if (any(!strict4)) {
      fallback_pos <- c(fallback_pos, g4[!strict4])
      s4 <- s4[strict4]
      y1 <- y1[strict4]
      y2 <- y2[strict4]
      y3 <- y3[strict4]
      y4 <- y4[strict4]
    }
    if (length(s4) > 0L) {
      z1 <- z_cand[s4]
      z2 <- z_cand[s4 + 1L]
      z3 <- z_cand[s4 + 2L]
      z4 <- z_cand[s4 + 3L]
      sl <- .bc_median3(
        (z3 - z2) / (y3 - y2),
        (z4 - z2) / (y4 - y2),
        (z4 - z3) / (y4 - y3)
      )
      sl_cap <- pmax(-0.15, pmin(0.15, sl))
      d2 <- y2 - y1
      d3 <- y3 - y1
      d4 <- y4 - y1
      z_hat_trend <- .bc_median3(
        z2 - sl_cap * d2,
        z3 - sl_cap * d3,
        z4 - sl_cap * d4
      )
      z_hat_level <- .bc_median3(z2, z3, z4)
      dev_eff <- pmin(abs(z1 - z_hat_trend), abs(z1 - z_hat_level))
      sc <- pmax(
        0.025,
        1.4826 *
          .bc_median3(
            abs(z2 - (z_hat_trend + sl_cap * d2)),
            abs(z3 - (z_hat_trend + sl_cap * d3)),
            abs(z4 - (z_hat_trend + sl_cap * d4))
          )
      )
      hit4 <- is.finite(dev_eff) & dev_eff > pmax(min_dev, k_thresh * sc)
      if (any(hit4)) {
        ri <- cand_idx[s4[hit4]]
        out_sd[ri] <- sqrt(out_sd[ri]^2 + (sd_mult * dev_eff[hit4])^2)
      }
    }
  }

  # Vectorized bit-exact fast path for 5-year anchor groups (4 rest points).
  g5 <- which(lens == 5L)
  if (length(g5) > 0L) {
    s5 <- starts[g5]
    y1 <- yr_cand[s5]
    y2 <- yr_cand[s5 + 1L]
    y3 <- yr_cand[s5 + 2L]
    y4 <- yr_cand[s5 + 3L]
    y5 <- yr_cand[s5 + 4L]
    strict5 <- (y2 > y1) & (y3 > y2) & (y4 > y3) & (y5 > y4)
    if (any(!strict5)) {
      fallback_pos <- c(fallback_pos, g5[!strict5])
      s5 <- s5[strict5]
      y1 <- y1[strict5]
      y2 <- y2[strict5]
      y3 <- y3[strict5]
      y4 <- y4[strict5]
      y5 <- y5[strict5]
    }
    if (length(s5) > 0L) {
      z1 <- z_cand[s5]
      z2 <- z_cand[s5 + 1L]
      z3 <- z_cand[s5 + 2L]
      z4 <- z_cand[s5 + 3L]
      z5 <- z_cand[s5 + 4L]
      sl <- .bc_median6(
        (z3 - z2) / (y3 - y2),
        (z4 - z2) / (y4 - y2),
        (z5 - z2) / (y5 - y2),
        (z4 - z3) / (y4 - y3),
        (z5 - z3) / (y5 - y3),
        (z5 - z4) / (y5 - y4)
      )
      sl_cap <- pmax(-0.15, pmin(0.15, sl))
      d2 <- y2 - y1
      d3 <- y3 - y1
      d4 <- y4 - y1
      d5 <- y5 - y1
      z_hat_trend <- .bc_median4(
        z2 - sl_cap * d2,
        z3 - sl_cap * d3,
        z4 - sl_cap * d4,
        z5 - sl_cap * d5
      )
      z_hat_level <- .bc_median4(z2, z3, z4, z5)
      dev_eff <- pmin(abs(z1 - z_hat_trend), abs(z1 - z_hat_level))
      sc <- pmax(
        0.025,
        1.4826 *
          .bc_median4(
            abs(z2 - (z_hat_trend + sl_cap * d2)),
            abs(z3 - (z_hat_trend + sl_cap * d3)),
            abs(z4 - (z_hat_trend + sl_cap * d4)),
            abs(z5 - (z_hat_trend + sl_cap * d5))
          )
      )
      hit5 <- is.finite(dev_eff) & dev_eff > pmax(min_dev, k_thresh * sc)
      if (any(hit5)) {
        ri <- cand_idx[s5[hit5]]
        out_sd[ri] <- sqrt(out_sd[ri]^2 + (sd_mult * dev_eff[hit5])^2)
      }
    }
  }

  # Scalar fallback for groups with >5 rows or duplicate anchor years.
  fallback_pos <- c(fallback_pos, which(lens > 5L))
  for (fp in fallback_pos) {
    idx_g <- seq.int(starts[[fp]], starts[[fp]] + lens[[fp]] - 1L)
    yrs_g <- yr_cand[idx_g]
    z_g <- z_cand[idx_g]
    yrs_rest <- yrs_g[-1L]
    z_rest <- z_g[-1L]
    sl <- .theil_sen_slope(yrs_rest, z_rest)
    sl_cap <- max(-0.15, min(0.15, sl))
    z_hat_trend <- stats::median(z_rest - sl_cap * (yrs_rest - yrs_g[[1L]]))
    z_hat_level <- stats::median(z_rest)
    dev_eff <- min(abs(z_g[[1L]] - z_hat_trend), abs(z_g[[1L]] - z_hat_level))
    resid_rest <- z_rest - (z_hat_trend + sl_cap * (yrs_rest - yrs_g[[1L]]))
    sc <- max(0.025, 1.4826 * stats::median(abs(resid_rest)))
    if (is.finite(dev_eff) && dev_eff > max(min_dev, k_thresh * sc)) {
      row_i <- cand_idx[[idx_g[[1L]]]]
      out_sd[[row_i]] <- sqrt(out_sd[[row_i]]^2 + (sd_mult * dev_eff)^2)
    }
  }

  pmax(out_sd, 1e-4)
}

.fill_pre_faostat_ssm <- function(
  df,
  land_wide,
  pop_wide = NULL,
  join_keys = c("year", "polity_code"),
  land_label = "LUH2"
) {
  land_wide_in <- land_wide
  ctx <- .prod_enter_polity(df, drop_legacy = TRUE, .copy = FALSE)
  if ("area_code" %in% join_keys) {
    join_keys[join_keys == "area_code"] <- "polity_code"
  }
  if ("polity_code" %in% join_keys) {
    land_wide <- .prod_enter_polity(
      land_wide,
      drop_legacy = TRUE,
      .copy = FALSE
    )$dt
  }

  id_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "land_use",
    "live_anim",
    "live_anim_code",
    "unit"
  )
  livestock_units <- c("t_head", "t_LU")
  fill_cols <- setdiff(id_cols, c("live_anim", "live_anim_code"))

  df_dt <- ctx$dt
  ctx$dt <- NULL
  yr_all <- df_dt[["year"]]
  pre_years <- sort(unique(yr_all[!is.na(yr_all) & yr_all < 1962]))

  anchor_end <- 1975L
  base_keep <- !is.na(yr_all) &
    yr_all <= anchor_end &
    !is.na(df_dt[["area"]]) &
    !is.na(df_dt[["polity_code"]]) &
    !is.na(df_dt[["item_prod"]]) &
    !is.na(df_dt[["item_prod_code"]]) &
    !is.na(df_dt[["unit"]])

  pre_base <- df_dt[base_keep & yr_all < 1962]
  data.table::set(
    pre_base,
    j = ".observed_value",
    value = !is.na(pre_base[["value"]])
  )
  data.table::set(
    pre_base,
    j = ".observed_source",
    value = pre_base[["source"]]
  )

  if (nrow(pre_base) == 0L || length(pre_years) == 0L) {
    out <- tibble::as_tibble(df_dt)
    if (!rlang::has_name(out, ".backcast_sd_log")) {
      out$.backcast_sd_log <- NA_real_
    }
    return(whep_carry_access(
      .prod_exit_polity(out, ctx, keep_polity = TRUE),
      df,
      land_wide_in,
      pop_wide
    ))
  }

  post <- df_dt[!is.na(yr_all) & yr_all > 1961]
  data.table::set(post, j = ".backcast_sd_log", value = NA_real_)
  post_anchor <- df_dt[base_keep & yr_all >= 1962 & yr_all <= anchor_end]
  rm(df_dt, yr_all, base_keep)

  pre <- .complete_year_nesting_dt(
    pre_base,
    id_cols = id_cols,
    years = pre_years
  ) |>
    .label_completed_rows(id_cols)
  rm(pre_base)

  data.table::set(
    post_anchor,
    j = ".observed_value",
    value = !is.na(post_anchor[["value"]])
  )
  data.table::set(
    post_anchor,
    j = ".observed_source",
    value = post_anchor[["source"]]
  )

  if (nrow(post_anchor) > 0L) {
    pre_keys <- unique(pre[, id_cols, with = FALSE])
    hit_pa <- pre_keys[
      post_anchor[, id_cols, with = FALSE],
      on = id_cols,
      which = TRUE
    ]
    post_anchor <- post_anchor[!is.na(hit_pa)]
    rm(pre_keys, hit_pa)
  }

  panel <- data.table::rbindlist(
    list(pre, post_anchor),
    use.names = TRUE,
    fill = TRUE
  )
  rm(pre, post_anchor)
  lw_dt <- if (data.table::is.data.table(land_wide)) {
    land_wide
  } else {
    data.table::setDT(as.list(land_wide))
  }
  lw_val_cols <- setdiff(names(lw_dt), join_keys)
  if (
    length(lw_val_cols) > 0L &&
      anyDuplicated(lw_dt, by = join_keys) == 0L &&
      !any(lw_val_cols %in% names(panel))
  ) {
    hit_lw <- .bc_typed_match(panel, lw_dt, join_keys)
    for (col in lw_val_cols) {
      data.table::set(panel, j = col, value = lw_dt[[col]][hit_lw])
    }
    rm(hit_lw)
  } else {
    panel <- merge(
      panel,
      lw_dt,
      by = join_keys,
      all.x = TRUE,
      sort = FALSE
    )
  }
  pre_cols <- intersect(
    c(join_keys, "unit", "area", "land_use", "Cropland", "agriland"),
    names(panel)
  )
  pre_idx <- which(panel[["year"]] < 1962L)
  pre_warn <- data.table::setDT(lapply(as.list(panel)[pre_cols], `[`, pre_idx))
  .warn_unmatched_land(
    pre_warn,
    land_wide,
    join_keys,
    livestock_units
  )
  rm(pre_warn, pre_idx)

  if (!is.null(pop_wide) && "polity_code" %in% join_keys) {
    pw <- .prod_ensure_polity(
      if (data.table::is.data.table(pop_wide)) {
        pop_wide
      } else {
        data.table::setDT(as.list(pop_wide))
      },
      .copy = FALSE
    )
    pw_join <- data.table::data.table(
      year = as.integer(pw[["year"]]),
      polity_code = as.character(pw[["polity_code"]]),
      pop = as.numeric(pw[["pop"]]),
      gdppc = as.numeric(pw[["gdppc"]])
    )
    pw_join <- unique(
      pw_join[!is.na(polity_code)],
      by = c("year", "polity_code")
    )
    hit_pw <- .bc_typed_match(panel, pw_join, c("year", "polity_code"))
    data.table::set(panel, j = "pop", value = pw_join[["pop"]][hit_pw])
    data.table::set(panel, j = "gdppc", value = pw_join[["gdppc"]][hit_pw])
    rm(pw, pw_join, hit_pw)
  } else {
    data.table::set(panel, j = "pop", value = rep(NA_real_, nrow(panel)))
    data.table::set(panel, j = "gdppc", value = rep(NA_real_, nrow(panel)))
  }

  obs_src_v <- panel[[".observed_source"]]
  obs_idx <- which(
    (panel[[".observed_value"]] %in% TRUE) & !is.na(obs_src_v)
  )
  hist_hit <- obs_idx[startsWith(
    as.character(obs_src_v[obs_idx]),
    "historical_"
  )]
  if (length(hist_hit) > 0L) {
    id_key <- .bc_group_id(panel, id_cols)
    k_id <- max(id_key)
    hist_lut <- logical(k_id)
    hist_lut[id_key[hist_hit]] <- TRUE
    data.table::set(panel, j = ".historical_anchor", value = hist_lut[id_key])
    rm(id_key, hist_lut)
  } else {
    data.table::set(
      panel,
      j = ".historical_anchor",
      value = logical(nrow(panel))
    )
  }
  rm(obs_src_v, obs_idx, hist_hit)

  fill_key <- .bc_group_id(panel, fill_cols)
  k_fill <- max(fill_key)
  panel <- .assign_ssm_backcast_proxies(
    panel,
    fill_cols,
    livestock_units,
    land_label,
    fkey = fill_key
  )

  px_vec <- panel[["..proxy"]]
  yr_vec <- panel[["year"]]
  ok_px <- is.finite(px_vec) & px_vec > 0
  can_proxy_vec <- .bc_has_both_masks(
    fill_key,
    k_fill,
    ok_px & yr_vec < 1962L,
    ok_px & yr_vec >= 1961L
  )
  liv_y_lut <- logical(k_fill)
  liv_y_rows <- panel[["unit"]] %in% livestock_units
  if (any(liv_y_rows)) {
    liv_y_lut[fill_key[liv_y_rows]] <- TRUE
  }
  is_liv_y_vec <- liv_y_lut[fill_key]
  rm(fill_key, px_vec, yr_vec, ok_px, liv_y_lut, liv_y_rows)

  val_filled <- panel[["value"]]
  sd_filled <- rep(NA_real_, nrow(panel))
  ssm_src <- panel[["..ssm_source"]]
  flag_nm <- if ("fao_flag" %in% names(panel)) "fao_flag" else NULL

  # Pass only the minimal columns `impute_whep_panel()` needs and scatter
  # results back into `panel` by row index so metadata columns are never copied
  # twice across multi-million-row panels (whep#777).
  proxy_idx <- which(can_proxy_vec)
  if (length(proxy_idx) > 0L) {
    slim_cols <- unique(c(
      fill_cols,
      "year",
      "value",
      "..proxy",
      "..proxy_beta",
      flag_nm
    ))
    proxy_in <- data.table::setDT(lapply(
      as.list(panel)[slim_cols],
      function(x) x[proxy_idx]
    ))
    data.table::set(proxy_in, j = "..row_id", value = proxy_idx)
    data.table::set(
      proxy_in,
      j = "..anchor_obs_sd",
      value = .compute_robust_anchor_sd(
        proxy_in,
        group_cols = fill_cols,
        value_col = "value",
        proxy_col = "..proxy",
        beta_col = "..proxy_beta",
        flag_col = flag_nm
      )
    )
    imp_res <- impute_whep_panel(
      proxy_in,
      value_col = value,
      time_col = year,
      .by = fill_cols,
      method = "ssm_proxy",
      options = list(
        proxy_col = "..proxy",
        proxy_beta_col = "..proxy_beta",
        obs_sd_col = "..anchor_obs_sd",
        sd_scale = .ssm_backcast_sd_scale(),
        denoise_observed = FALSE
      )
    )
    rm(proxy_in)
    rid <- imp_res[["..row_id"]]
    val_filled[rid] <- imp_res[["value"]]
    sd_filled[rid] <- imp_res[["sd_log"]]
    rm(imp_res, rid)
  }

  local_idx <- which(!can_proxy_vec & is_liv_y_vec)
  if (length(local_idx) > 0L) {
    slim_cols <- unique(c(fill_cols, "year", "value", flag_nm))
    local_in <- data.table::setDT(lapply(
      as.list(panel)[slim_cols],
      function(x) x[local_idx]
    ))
    data.table::set(local_in, j = "..row_id", value = local_idx)
    data.table::set(
      local_in,
      j = "..anchor_obs_sd",
      value = .compute_robust_anchor_sd(
        local_in,
        group_cols = fill_cols,
        value_col = "value",
        proxy_col = NULL,
        flag_col = flag_nm
      )
    )
    imp_res_l <- impute_whep_panel(
      local_in,
      value_col = value,
      time_col = year,
      .by = fill_cols,
      method = "ssm_local",
      options = list(
        obs_sd_col = "..anchor_obs_sd",
        sd_scale = .ssm_backcast_sd_scale(),
        denoise_observed = FALSE
      )
    )
    rm(local_in)
    rid <- imp_res_l[["..row_id"]]
    val_filled[rid] <- imp_res_l[["value"]]
    sd_filled[rid] <- imp_res_l[["sd_log"]]
    ssm_src[local_idx] <- "SSM_local_yield"
    rm(imp_res_l, rid)
  }
  rm(can_proxy_vec, is_liv_y_vec, proxy_idx, local_idx)

  pre_mask <- panel[["year"]] < 1962L
  pre_out <- panel[pre_mask]
  rm(panel)

  obs_flag <- pre_out[[".observed_value"]] %in% TRUE
  obs_src <- pre_out[[".observed_source"]]
  hist_anc <- pre_out[[".historical_anchor"]] %in% TRUE
  ssm_src_pre <- ssm_src[pre_mask]
  val_filled_pre <- val_filled[pre_mask]
  sd_final <- sd_filled[pre_mask]
  rm(ssm_src, val_filled, sd_filled, pre_mask)

  val_final <- data.table::fifelse(
    obs_flag,
    pre_out[["value"]],
    val_filled_pre
  )
  src_final <- data.table::fifelse(
    obs_flag & !is.na(obs_src),
    obs_src,
    data.table::fifelse(
      !is.na(val_final) & hist_anc,
      paste0("historical_", ssm_src_pre),
      data.table::fifelse(!is.na(val_final), ssm_src_pre, NA_character_)
    )
  )
  sd_final[obs_flag] <- NA_real_

  data.table::set(pre_out, j = "value", value = val_final)
  data.table::set(pre_out, j = "source", value = src_final)
  data.table::set(pre_out, j = ".backcast_sd_log", value = sd_final)
  rm(
    obs_flag,
    obs_src,
    hist_anc,
    ssm_src_pre,
    val_filled_pre,
    val_final,
    src_final,
    sd_final
  )

  drop_cols <- intersect(
    c(
      ".observed_value",
      ".observed_source",
      ".historical_anchor",
      ".land_label",
      "pop",
      "gdppc",
      "..proxy",
      "..proxy_beta",
      "..ssm_source",
      ".val_filled"
    ),
    names(pre_out)
  )
  if (length(drop_cols) > 0L) {
    data.table::set(pre_out, j = drop_cols, value = NULL)
  }

  out_dt <- data.table::rbindlist(
    list(pre_out, post),
    use.names = TRUE,
    fill = TRUE
  )
  rm(pre_out, post)
  whep_carry_access(
    .prod_exit_polity(out_dt, ctx, keep_polity = TRUE, .copy = FALSE),
    df,
    land_wide_in,
    pop_wide
  )
}

.assign_ssm_backcast_proxies <- function(
  panel,
  fill_cols,
  livestock_units,
  land_label,
  fkey = NULL
) {
  gran_codes <- .granivore_anim_codes()
  anim_code <- dplyr::coalesce(
    suppressWarnings(as.numeric(panel[["live_anim_code"]])),
    suppressWarnings(as.numeric(panel[["item_prod_code"]]))
  )
  is_gran <- !is.na(anim_code) & (anim_code %in% gran_codes)
  is_liv_yield <- panel[["unit"]] %in% livestock_units
  is_crop <- !is_liv_yield & (panel[["land_use"]] %in% "Cropland")
  is_liv_stock <- !is_liv_yield &
    !is_crop &
    (panel[["unit"]] %in% c("heads", "LU"))
  is_liv_tonnes <- !is_liv_yield & !is_crop & !is_liv_stock

  row_label <- if (rlang::has_name(panel, ".land_label")) {
    dplyr::coalesce(panel[[".land_label"]], land_label)
  } else {
    rep(land_label, nrow(panel))
  }

  crop_v <- panel[["Cropland"]]
  agri_v <- panel[["agriland"]]
  pop_v <- panel[["pop"]]
  gdp_v <- panel[["gdppc"]]
  yr_v <- panel[["year"]]

  ok_crop <- is.finite(crop_v) & crop_v > 0
  ok_agri <- is.finite(agri_v) & agri_v > 0
  ok_pop <- is.finite(pop_v) & pop_v > 0
  ok_gdp <- is.finite(gdp_v) & gdp_v > 0

  if (is.null(fkey)) {
    fkey <- .bc_group_id(panel, fill_cols)
  }
  k_max <- if (length(fkey) > 0L) max(fkey) else 0L
  pre_mask <- yr_v < 1962L
  anc_mask <- yr_v >= 1961L

  has_crop <- .bc_has_both_masks(
    fkey,
    k_max,
    ok_crop & pre_mask,
    ok_crop & anc_mask
  )
  has_agri <- .bc_has_both_masks(
    fkey,
    k_max,
    ok_agri & pre_mask,
    ok_agri & anc_mask
  )
  has_pop <- .bc_has_both_masks(
    fkey,
    k_max,
    ok_pop & pre_mask,
    ok_pop & anc_mask
  )
  has_gdp <- .bc_has_both_masks(
    fkey,
    k_max,
    ok_gdp & pre_mask,
    ok_gdp & anc_mask
  )

  n <- nrow(panel)
  stock_px <- rep(NA_real_, n)
  stock_src <- rep(NA_character_, n)

  has_var_label <- rlang::has_name(panel, ".land_label") &&
    length(unique(row_label)) > 1L
  lbl_scalar <- if (!has_var_label && n > 0L) row_label[[1L]] else land_label

  is_liv_main <- is_liv_stock | is_liv_tonnes

  idx_gran_pop <- is_liv_main & is_gran & has_pop
  stock_px[idx_gran_pop] <- pop_v[idx_gran_pop]
  stock_src[idx_gran_pop] <- "SSM_pop"

  idx_gran_agri <- is_liv_main & is_gran & !has_pop & has_agri
  stock_px[idx_gran_agri] <- agri_v[idx_gran_agri]
  stock_src[idx_gran_agri] <- if (has_var_label) {
    paste0(row_label[idx_gran_agri], "_SSM_agriland")
  } else {
    paste0(lbl_scalar, "_SSM_agriland")
  }

  idx_graz_both <- is_liv_main & !is_gran & has_agri & has_pop
  stock_px[idx_graz_both] <- sqrt(agri_v[idx_graz_both] * pop_v[idx_graz_both])
  stock_src[idx_graz_both] <- if (has_var_label) {
    paste0(row_label[idx_graz_both], "_SSM_agriland_pop")
  } else {
    paste0(lbl_scalar, "_SSM_agriland_pop")
  }

  idx_graz_agri <- is_liv_main & !is_gran & has_agri & !has_pop
  stock_px[idx_graz_agri] <- agri_v[idx_graz_agri]
  stock_src[idx_graz_agri] <- if (has_var_label) {
    paste0(row_label[idx_graz_agri], "_SSM_agriland")
  } else {
    paste0(lbl_scalar, "_SSM_agriland")
  }

  idx_graz_pop <- is_liv_main & !is_gran & !has_agri & has_pop
  stock_px[idx_graz_pop] <- pop_v[idx_graz_pop]
  stock_src[idx_graz_pop] <- "SSM_pop"

  yield_px <- rep(NA_real_, n)
  yield_px[has_gdp] <- gdp_v[has_gdp]
  yield_px[!has_gdp & has_pop] <- pop_v[!has_gdp & has_pop]

  proxy_vec <- rep(NA_real_, n)
  beta_vec <- rep(1.0, n)
  src_vec <- rep(NA_character_, n)

  idx_c_land <- is_crop & has_crop
  proxy_vec[idx_c_land] <- crop_v[idx_c_land]
  src_vec[idx_c_land] <- if (has_var_label) {
    paste0(row_label[idx_c_land], "_SSM_cropland")
  } else {
    paste0(lbl_scalar, "_SSM_cropland")
  }

  idx_c_pop <- is_crop & !has_crop & has_pop
  proxy_vec[idx_c_pop] <- pop_v[idx_c_pop]
  src_vec[idx_c_pop] <- "SSM_pop"

  proxy_vec[is_liv_stock] <- stock_px[is_liv_stock]
  src_vec[is_liv_stock] <- stock_src[is_liv_stock]

  has_yp_lt <- is_liv_tonnes & is.finite(yield_px) & yield_px > 0
  proxy_vec[is_liv_tonnes] <- stock_px[is_liv_tonnes]
  proxy_vec[has_yp_lt] <- stock_px[has_yp_lt] * (yield_px[has_yp_lt]^0.25)
  src_vec[is_liv_tonnes] <- stock_src[is_liv_tonnes]

  idx_ly_gdp <- is_liv_yield & has_gdp
  proxy_vec[idx_ly_gdp] <- gdp_v[idx_ly_gdp]
  beta_vec[idx_ly_gdp] <- 0.25
  src_vec[idx_ly_gdp] <- "SSM_gdppc_yield"

  idx_ly_pop <- is_liv_yield & !has_gdp & has_pop
  proxy_vec[idx_ly_pop] <- pop_v[idx_ly_pop]
  beta_vec[idx_ly_pop] <- 0.25
  src_vec[idx_ly_pop] <- "SSM_pop_yield"

  data.table::set(panel, j = "..proxy", value = proxy_vec)
  data.table::set(panel, j = "..proxy_beta", value = beta_vec)
  data.table::set(panel, j = "..ssm_source", value = src_vec)
  panel
}

.backcast_crop_yields_ssm <- function(
  wide,
  pop_wide = NULL,
  flag_lookup = NULL,
  .copy = TRUE
) {
  wide_in <- wide
  ctx <- .prod_enter_polity(wide, drop_legacy = FALSE, .copy = .copy)
  wide <- ctx$dt
  ctx$dt <- NULL
  by_cols <- c("polity_code", "item_prod_code")

  data.table::set(wide, j = ".sd_log_t_ha", value = rep(NA_real_, nrow(wide)))
  need_mask <- wide[["year"]] < 1961L &
    is.na(wide[["t_ha"]]) &
    !is.na(wide[["ha"]]) &
    wide[["ha"]] > 0
  if (!any(need_mask)) {
    return(whep_carry_access(
      .prod_exit_polity(
        wide,
        ctx,
        keep_polity = ctx$had_polity,
        .copy = FALSE
      ),
      wide_in,
      pop_wide,
      flag_lookup
    ))
  }
  w_key <- .bc_group_id(wide, by_cols)
  need_lut <- logical(max(w_key))
  need_lut[w_key[need_mask]] <- TRUE

  sub_cols <- intersect(
    c("year", "polity_code", "item_prod_code", "t_ha", "yield"),
    names(wide)
  )
  sub_idx <- which(need_lut[w_key] & wide[["year"]] <= 1975L)
  sub <- data.table::setDT(lapply(
    as.list(wide)[sub_cols],
    function(x) x[sub_idx]
  ))
  rm(w_key, need_mask, need_lut, sub_idx)

  if (!is.null(pop_wide)) {
    pw <- .prod_ensure_polity(
      if (data.table::is.data.table(pop_wide)) {
        pop_wide
      } else {
        data.table::setDT(as.list(pop_wide))
      },
      .copy = FALSE
    )
    pw_join <- data.table::data.table(
      year = as.integer(pw[["year"]]),
      polity_code = as.character(pw[["polity_code"]]),
      ..pop_y = as.numeric(pw[["pop"]])
    )
    pw_join <- unique(
      pw_join[!is.na(polity_code)],
      by = c("year", "polity_code")
    )
    hit_pw <- .bc_typed_match(sub, pw_join, c("year", "polity_code"))
    data.table::set(sub, j = "..pop_y", value = pw_join[["..pop_y"]][hit_pw])
    rm(pw, pw_join, hit_pw)
  } else {
    data.table::set(sub, j = "..pop_y", value = rep(NA_real_, nrow(sub)))
  }

  skey <- .bc_group_id(sub, by_cols)
  k_s <- max(skey)
  yr_s <- sub[["year"]]
  iy_v <- as.numeric(sub[["yield"]])
  pop_v <- as.numeric(sub[["..pop_y"]])
  ok_iy <- is.finite(iy_v) & iy_v > 0
  ok_pop <- is.finite(pop_v) & pop_v > 0

  has_iy <- .bc_has_both_masks(
    skey,
    k_s,
    ok_iy & yr_s < 1961L,
    ok_iy & yr_s >= 1961L
  )
  has_pop <- .bc_has_both_masks(
    skey,
    k_s,
    ok_pop & yr_s < 1961L,
    ok_pop & yr_s >= 1961L
  )
  y_proxy <- ifelse(has_iy, iy_v, ifelse(has_pop, pop_v, NA_real_))
  y_beta <- ifelse(has_iy, 1.0, 0.5)
  rm(skey, yr_s, iy_v, pop_v, ok_iy, ok_pop, has_iy, has_pop)

  data.table::set(sub, j = "..y_proxy", value = y_proxy)
  data.table::set(sub, j = "..y_beta", value = y_beta)
  rm(y_proxy, y_beta)

  # Keep rows <= 1961 plus post-1961 rows where the chosen yield proxy is
  # active. For `international-yields` (which ends at 1961 and is already
  # synchronized to FAOSTAT 1961), dropping inactive 1962-1975 rows prevents a
  # zero-drift pull from 1962; for `pop^0.50` fallback (active through 1975),
  # all 1961-1975 rows enter robust multi-year anchoring.
  keep_sub <- sub[["year"]] <= 1961L |
    (is.finite(sub[["..y_proxy"]]) & sub[["..y_proxy"]] > 0)
  sub <- sub[keep_sub]
  rm(keep_sub)

  j_agg <- call(
    "list",
    t_ha = call("mean", as.name("t_ha"), na.rm = TRUE),
    ..y_proxy = call("mean", as.name("..y_proxy"), na.rm = TRUE),
    ..y_beta = call("[", as.name("..y_beta"), 1L)
  )
  sub_agg <- sub[, eval(j_agg), by = c("polity_code", "item_prod_code", "year")]
  rm(sub)
  tha_v <- sub_agg[["t_ha"]]
  tha_v[is.nan(tha_v)] <- NA_real_
  data.table::set(sub_agg, j = "t_ha", value = tha_v)
  yp_v <- sub_agg[["..y_proxy"]]
  yp_v[is.nan(yp_v)] <- NA_real_
  data.table::set(sub_agg, j = "..y_proxy", value = yp_v)

  flag_nm <- NULL
  if (!is.null(flag_lookup) && nrow(flag_lookup) > 0L) {
    fl_dt <- .prod_ensure_polity(
      if (data.table::is.data.table(flag_lookup)) {
        flag_lookup
      } else {
        data.table::setDT(as.list(flag_lookup))
      },
      .copy = FALSE
    )
    fl_keys <- c("year", "polity_code", "item_prod_code")
    if (all(c(fl_keys, "fao_flag") %in% names(fl_dt))) {
      fl_lu <- if (anyDuplicated(fl_dt, by = fl_keys) == 0L) {
        fl_dt
      } else {
        .bc_dedup_flag_lookup(fl_dt, fl_keys)
      }
      if (!is.null(fl_lu) && nrow(fl_lu) > 0L) {
        hit_fl <- .bc_typed_match(sub_agg, fl_lu, fl_keys)
        data.table::set(
          sub_agg,
          j = "fao_flag",
          value = fl_lu[["fao_flag"]][hit_fl]
        )
      } else {
        data.table::set(
          sub_agg,
          j = "fao_flag",
          value = rep(NA_character_, nrow(sub_agg))
        )
      }
      flag_nm <- "fao_flag"
    }
    rm(fl_dt)
  }

  data.table::set(
    sub_agg,
    j = "..anchor_obs_sd",
    value = .compute_robust_anchor_sd(
      sub_agg,
      group_cols = by_cols,
      value_col = "t_ha",
      proxy_col = "..y_proxy",
      beta_col = "..y_beta",
      flag_col = flag_nm
    )
  )

  imp <- impute_whep_panel(
    sub_agg,
    value_col = t_ha,
    time_col = year,
    .by = by_cols,
    method = "ssm_proxy",
    options = list(
      proxy_col = "..y_proxy",
      proxy_beta_col = "..y_beta",
      obs_sd_col = "..anchor_obs_sd",
      sd_scale = .ssm_backcast_sd_scale(),
      denoise_observed = FALSE
    )
  )
  rm(sub_agg)
  imp_dt <- data.table::setDT(as.list(imp)[c(
    "polity_code",
    "item_prod_code",
    "year",
    "t_ha",
    "sd_log"
  )])
  rm(imp)
  ok_imp <- imp_dt[["year"]] < 1961L &
    is.finite(imp_dt[["t_ha"]]) &
    imp_dt[["t_ha"]] > 0
  imp_dt <- imp_dt[ok_imp]

  if (nrow(imp_dt) > 0L) {
    join_cols <- c("polity_code", "item_prod_code", "year")
    imp_dt <- unique(imp_dt, by = join_cols)
    miss_idx <- which(is.na(wide[["t_ha"]]) & wide[["year"]] < 1961L)
    if (length(miss_idx) > 0L) {
      q_dt <- data.table::setDT(lapply(
        as.list(wide)[join_cols],
        function(x) x[miss_idx]
      ))
      if (is.double(q_dt[["year"]]) && is.integer(imp_dt[["year"]])) {
        data.table::set(
          imp_dt,
          j = "year",
          value = as.double(imp_dt[["year"]])
        )
      } else if (is.integer(q_dt[["year"]]) && is.double(imp_dt[["year"]])) {
        data.table::set(
          imp_dt,
          j = "year",
          value = as.integer(imp_dt[["year"]])
        )
      }
      hit <- imp_dt[q_dt, on = join_cols, which = TRUE]
      ok_h <- !is.na(hit)
      if (any(ok_h)) {
        fill_i <- miss_idx[ok_h]
        t_vec <- wide[["t_ha"]]
        s_vec <- wide[[".sd_log_t_ha"]]
        t_vec[fill_i] <- imp_dt[["t_ha"]][hit[ok_h]]
        s_vec[fill_i] <- imp_dt[["sd_log"]][hit[ok_h]]
        data.table::set(wide, j = "t_ha", value = t_vec)
        data.table::set(wide, j = ".sd_log_t_ha", value = s_vec)
      }
    }
  }
  whep_carry_access(
    .prod_exit_polity(
      wide,
      ctx,
      keep_polity = ctx$had_polity,
      .copy = FALSE
    ),
    wide_in,
    pop_wide,
    flag_lookup
  )
}

.production_uncertainty_lookup <- function(prod_long, wide_with_y_sd = NULL) {
  by_cols <- .production_flag_key()
  dt <- .prod_ensure_polity(
    if (data.table::is.data.table(prod_long)) {
      prod_long
    } else {
      data.table::setDT(as.list(prod_long))
    },
    .copy = FALSE
  )
  if (!(".backcast_sd_log" %in% names(dt))) {
    return(whep_carry_access(
      data.table::data.table(),
      prod_long,
      wide_with_y_sd
    ))
  }
  bc_v <- dt[[".backcast_sd_log"]]
  ok_bc <- which(is.finite(bc_v) & bc_v >= 0)
  dt_ok <- data.table::setDT(lapply(
    as.list(dt)[c(by_cols, ".backcast_sd_log")],
    `[`,
    ok_bc
  ))
  j_bc <- call(
    "list",
    .sd_log = call("mean", as.name(".backcast_sd_log"), na.rm = TRUE)
  )
  base_sd <- dt_ok[, eval(j_bc), by = by_cols]
  rm(dt_ok)
  data.table::set(base_sd, j = "unit", value = as.character(base_sd[["unit"]]))

  if (
    is.null(wide_with_y_sd) ||
      !(".sd_log_t_ha" %in% names(wide_with_y_sd))
  ) {
    return(whep_carry_access(base_sd, prod_long, wide_with_y_sd))
  }

  w <- .prod_ensure_polity(
    if (data.table::is.data.table(wide_with_y_sd)) {
      wide_with_y_sd
    } else {
      data.table::setDT(as.list(wide_with_y_sd))
    },
    .copy = FALSE
  )
  y_sd_v <- w[[".sd_log_t_ha"]]
  ok_y <- which(is.finite(y_sd_v) & y_sd_v >= 0)
  key_meta <- setdiff(by_cols, "unit")
  y_rows <- data.table::setDT(lapply(as.list(w)[key_meta], `[`, ok_y))
  data.table::set(y_rows, j = "unit", value = rep("t_ha", length(ok_y)))
  data.table::set(y_rows, j = ".sd_log", value = y_sd_v[ok_y])

  j_ha <- call("list", .sd_ha = call("mean", as.name(".sd_log"), na.rm = TRUE))
  j_ysd <- call("list", .sd_y = call("mean", as.name(".sd_log"), na.rm = TRUE))
  key3 <- c("year", "polity_code", "item_prod_code")

  ha_sub <- base_sd[base_sd[["unit"]] == "ha"]
  ha_sd <- ha_sub[, eval(j_ha), by = key3]
  y_sd_key <- y_rows[, eval(j_ysd), by = key3]

  wt_idx <- which(
    w[["year"]] < 1961L & !is.na(w[["ha"]]) & !is.na(w[["tonnes"]])
  )
  prop_dt <- data.table::setDT(lapply(as.list(w)[key_meta], `[`, wt_idx))
  hit_ha <- .bc_typed_match(prop_dt, ha_sd, key3)
  hit_ysd <- .bc_typed_match(prop_dt, y_sd_key, key3)
  sd_ha_v <- ha_sd[[".sd_ha"]][hit_ha]
  sd_y_v <- y_sd_key[[".sd_y"]][hit_ysd]
  sd_t_v <- ifelse(
    is.finite(sd_ha_v) & is.finite(sd_y_v),
    sqrt(sd_ha_v^2 + sd_y_v^2),
    dplyr::coalesce(sd_ha_v, sd_y_v)
  )
  ok_t <- which(is.finite(sd_t_v))
  t_rows <- data.table::setDT(lapply(as.list(prop_dt)[key_meta], `[`, ok_t))
  data.table::set(t_rows, j = "unit", value = rep("tonnes", length(ok_t)))
  data.table::set(t_rows, j = ".sd_log", value = sd_t_v[ok_t])

  all_sd <- data.table::rbindlist(
    list(
      base_sd[!(base_sd[["unit"]] == "t_ha" & base_sd[["year"]] < 1961L)],
      y_rows
    ),
    use.names = TRUE,
    fill = TRUE
  )
  if (nrow(t_rows) > 0L) {
    is_pre_t <- all_sd[["unit"]] == "tonnes" & all_sd[["year"]] < 1961L
    all_sd <- data.table::rbindlist(
      list(all_sd[!is_pre_t], t_rows, all_sd[is_pre_t]),
      use.names = TRUE,
      fill = TRUE
    )
  }
  out_cols <- c(by_cols, ".sd_log")
  if (anyDuplicated(all_sd, by = by_cols) > 0L) {
    all_sd <- all_sd[!duplicated(all_sd, by = by_cols), out_cols, with = FALSE]
  } else {
    all_sd <- all_sd[, out_cols, with = FALSE]
  }
  whep_carry_access(all_sd, prod_long, wide_with_y_sd)
}

.attach_production_uncertainty <- function(df, unc_lookup) {
  ctx <- .prod_enter_polity(
    df,
    drop_legacy = FALSE,
    .copy = data.table::is.data.table(df)
  )
  dt <- ctx$dt
  n_dt <- nrow(dt)
  data.table::set(dt, j = ".backcast_sd_log", value = rep(NA_real_, n_dt))
  if (n_dt == 0L || is.null(unc_lookup) || nrow(unc_lookup) == 0L) {
    return(whep_carry_access(
      .prod_exit_polity(
        dt,
        ctx,
        keep_polity = ctx$had_polity,
        .copy = FALSE
      ),
      df,
      unc_lookup
    ))
  }
  ul <- .prod_ensure_polity(
    if (data.table::is.data.table(unc_lookup)) {
      unc_lookup
    } else {
      data.table::setDT(as.list(unc_lookup))
    },
    .copy = FALSE
  )
  u_units <- unique(as.character(ul[["unit"]]))
  u_yr <- ul[["year"]]
  yr_dt <- dt[["year"]]
  cand_i <- if (all(is.na(u_yr))) {
    integer(0L)
  } else {
    which(
      (as.character(dt[["unit"]]) %in% u_units) &
        !is.na(yr_dt) &
        yr_dt >= min(u_yr, na.rm = TRUE) &
        yr_dt <= max(u_yr, na.rm = TRUE)
    )
  }
  if (length(cand_i) == 0L) {
    return(whep_carry_access(
      .prod_exit_polity(
        dt,
        ctx,
        keep_polity = ctx$had_polity,
        .copy = FALSE
      ),
      df,
      unc_lookup
    ))
  }
  join_cols <- .production_flag_key()
  q_dt <- if (length(cand_i) == n_dt) {
    data.table::setDT(as.list(dt)[join_cols])
  } else {
    data.table::setDT(lapply(as.list(dt)[join_cols], `[`, cand_i))
  }
  idx <- .bc_typed_match(q_dt, ul, join_cols)
  hit <- which(!is.na(idx))
  if (length(hit) > 0L) {
    sd_vec <- dt[[".backcast_sd_log"]]
    sd_vec[cand_i[hit]] <- ul[[".sd_log"]][idx[hit]]
    data.table::set(dt, j = ".backcast_sd_log", value = sd_vec)
  }
  whep_carry_access(
    .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity, .copy = FALSE),
    df,
    unc_lookup
  )
}

.finalise_prod_uncertainty <- function(df, level = 0.90) {
  if (
    !is.numeric(level) ||
      length(level) != 1L ||
      !is.finite(level) ||
      level <= 0 ||
      level >= 1
  ) {
    cli::cli_abort(
      "{.arg level} must be a single finite number in (0, 1).",
      class = "whep_error_invalid_argument"
    )
  }
  out <- if (data.table::is.data.table(df)) {
    tmp <- data.table::copy(df)
    data.table::setDF(tmp)
    attr(tmp, ".internal.selfref") <- NULL
    tibble::as_tibble(tmp)
  } else {
    tmp <- tibble::as_tibble(df)
    attr(tmp, ".internal.selfref") <- NULL
    tmp
  }
  if (nrow(out) == 0L) {
    out$imputation_status <- character(0L)
    out$value_sd_log <- double(0L)
    out$value_lower <- double(0L)
    out$value_upper <- double(0L)
    out$.backcast_sd_log <- NULL
    return(whep_carry_access(out, df))
  }
  src <- as.character(out$source)
  flg <- as.character(out$fao_flag)
  unt <- as.character(out$unit)
  val <- as.numeric(out$value)

  u_src <- unique(src)
  u_na <- is.na(u_src)
  u_chr <- dplyr::coalesce(u_src, "")
  u_obs <- !u_na &
    (u_chr %in%
      c("FAOSTAT_prod", "EuropeAgriDB") |
      startsWith(u_chr, "historical_"))
  u_imp <- !u_na &
    (startsWith(u_chr, "LUH2_cropland") |
      startsWith(u_chr, "LUH2_agriland") |
      startsWith(u_chr, "LUH2_polity_") |
      startsWith(u_chr, "LUH2_SSM_") |
      u_chr == "LUH2_grassland_held" |
      startsWith(u_chr, "SSM_") |
      startsWith(u_chr, "historical_LUH2_") |
      startsWith(u_chr, "historical_SSM_") |
      u_chr == "historical_fill_linear" |
      startsWith(u_chr, "fill_linear") |
      startsWith(u_chr, "imputed_") |
      startsWith(u_chr, "DM_yield_estimate") |
      u_chr == "Estimated")
  u_grass <- !u_na & u_chr == "LUH2_grassland"

  src_idx <- data.table::chmatch(src, u_src)
  is_obs_src <- !is.na(flg) | u_obs[src_idx]
  is_imp_src <- u_imp[src_idx]
  is_derived_unit <- unt %in%
    c("t_ha", "t_LU", "t_head", "LU", "heads", "slaughtered_heads") |
    u_grass[src_idx]

  imp_status <- ifelse(
    is_imp_src,
    "imputed",
    ifelse(
      !is.na(flg),
      "observed",
      ifelse(
        is_derived_unit,
        "derived",
        ifelse(is_obs_src, "observed", "derived")
      )
    )
  )

  rel <- default_flag_reliability()
  flag_sd <- as.numeric(
    rel$obs_sd_log[data.table::chmatch(flg, as.character(rel$flag))]
  )

  bc_sd <- if (".backcast_sd_log" %in% names(out)) {
    as.numeric(out$.backcast_sd_log)
  } else {
    rep(NA_real_, nrow(out))
  }

  sd_log <- dplyr::coalesce(bc_sd, flag_sd)
  sd_log[is.na(sd_log) & imp_status == "observed"] <- 0.15

  z <- stats::qnorm(0.5 + level / 2)
  has_pos <- is.finite(val) & val > 0 & is.finite(sd_log) & sd_log >= 0
  is_zero <- is.finite(val) & val == 0

  lower <- rep(NA_real_, nrow(out))
  upper <- rep(NA_real_, nrow(out))
  lower[has_pos] <- val[has_pos] * exp(-z * sd_log[has_pos])
  upper[has_pos] <- val[has_pos] * exp(z * sd_log[has_pos])
  lower[is_zero] <- 0
  upper[is_zero] <- 0
  sd_log[is_zero] <- 0

  out$imputation_status <- imp_status
  out$value_sd_log <- sd_log
  out$value_lower <- lower
  out$value_upper <- upper
  out$.backcast_sd_log <- NULL
  whep_carry_access(out, df)
}

# Post-1961 state-space panel gapfilling (Policies 7 & 8) ---------------------
#
# Replaces post-1961 linear interpolation and flat carry-forward in fodder
# area, livestock stocks, and country yields when the caller selects
# `gapfill_method %in% c("ssm_peer", "ssm_proxy", "ssm_local")`.
#
# Observed values are never overwritten (`denoise_observed = FALSE`, Policy 8).
# Regional peer groups come natively from `whep::polity_regions$region` keyed
# on `polity_code` (Policy 3). Returns the input data.table updated in place
# (or copied when `.copy = TRUE`) with `source_<value_col>` and optional
# `.backcast_sd_log` uncertainty populated on imputed rows.
.prod_gapfill_panel_dt <- function(
  dt,
  value_col,
  by_cols,
  item_col,
  gapfill_method = c("ssm_peer", "ssm_proxy", "ssm_local"),
  proxy_col = NULL
) {
  gapfill_method <- rlang::arg_match(gapfill_method)
  src_col <- paste0("source_", value_col)
  work <- data.table::copy(data.table::as.data.table(dt))
  n <- nrow(work)
  if (n == 0L) {
    data.table::set(work, j = src_col, value = character(0L))
    return(whep_carry_access(work, dt))
  }

  orig_val <- as.numeric(work[[value_col]])
  obs_mask <- !is.na(orig_val)
  data.table::set(
    work,
    j = src_col,
    value = ifelse(obs_mask, "Original", NA_character_)
  )
  if (!(".backcast_sd_log" %in% names(work))) {
    data.table::set(work, j = ".backcast_sd_log", value = NA_real_)
  }
  if (all(obs_mask) || !any(is.finite(orig_val) & orig_val > 0)) {
    return(whep_carry_access(work, dt))
  }

  pr <- whep::polity_regions
  pol_vec <- as.character(work[["polity_code"]])
  reg_vec <- as.character(
    pr[["region"]][data.table::chmatch(
      pol_vec,
      as.character(pr[["polity_code"]])
    )]
  )
  reg_vec[is.na(reg_vec) | !nzchar(reg_vec)] <- "Other"
  data.table::set(work, j = "..gf_region", value = reg_vec)
  data.table::set(work, j = "..gf_row_id", value = seq_len(n))

  use_proxy <- identical(gapfill_method, "ssm_proxy") &&
    !is.null(proxy_col) &&
    proxy_col %in% names(work) &&
    any(
      is.finite(as.numeric(work[[proxy_col]])) &
        as.numeric(work[[proxy_col]]) > 0
    )

  eff_method <- if (identical(gapfill_method, "ssm_proxy") && !use_proxy) {
    "ssm_peer"
  } else {
    gapfill_method
  }
  peer_cols <- unique(c("..gf_region", item_col))
  opts <- list(denoise_observed = FALSE)
  if (identical(eff_method, "ssm_peer")) {
    opts$peer_by <- peer_cols
  } else if (identical(eff_method, "ssm_proxy")) {
    opts$proxy_col <- proxy_col
    opts$proxy_beta <- "eb"
    opts$peer_by <- peer_cols
  }

  # Only pass rows with finite year and non-NA polity_code belonging to series
  # that have at least one positive anchor and at least one missing value.
  yr_num <- suppressWarnings(as.numeric(work[["year"]]))
  valid_row <- is.finite(yr_num) & !is.na(work[["polity_code"]])
  skey <- .bc_group_id(work, by_cols)
  k_s <- max(skey)
  has_pos_lut <- logical(k_s)
  pos_valid <- valid_row & is.finite(orig_val) & orig_val > 0
  if (any(pos_valid)) {
    has_pos_lut[skey[pos_valid]] <- TRUE
  }
  has_na_lut <- logical(k_s)
  na_valid <- valid_row & !obs_mask
  if (any(na_valid)) {
    has_na_lut[skey[na_valid]] <- TRUE
  }
  elig_lut <- has_pos_lut & has_na_lut
  if (!any(elig_lut)) {
    data.table::set(work, j = c("..gf_region", "..gf_row_id"), value = NULL)
    return(whep_carry_access(work, dt))
  }

  if (identical(eff_method, "ssm_local")) {
    elig_idx <- which(valid_row & elig_lut[skey])
  } else {
    # Include complete peer series in the same `(region, item)` peer group so
    # `ssm_peer` and `ssm_proxy` learn the full regional trajectory from peers
    # that have no gaps of their own (Policy 8 still keeps their values fixed).
    pkey <- .bc_group_id(work, peer_cols)
    pg_lut <- logical(max(pkey))
    pg_lut[pkey[valid_row & elig_lut[skey]]] <- TRUE
    elig_idx <- which(valid_row & has_pos_lut[skey] & pg_lut[pkey])
  }
  sub_cols <- unique(c(
    "..gf_row_id",
    "year",
    by_cols,
    peer_cols,
    value_col,
    if (use_proxy) proxy_col else character(0L)
  ))
  sub_dt <- work[elig_idx, sub_cols, with = FALSE]
  data.table::set(sub_dt, j = "year", value = yr_num[elig_idx])
  val_sym <- rlang::sym(value_col)
  imp <- rlang::eval_tidy(rlang::expr(impute_whep_panel(
    sub_dt,
    value_col = !!val_sym,
    time_col = year,
    .by = by_cols,
    method = eff_method,
    options = opts
  )))
  imp_dt <- data.table::as.data.table(imp)
  row_ids <- as.integer(imp_dt[["..gf_row_id"]])
  imp_val <- as.numeric(imp_dt[[value_col]])
  imp_sd <- as.numeric(imp_dt[["sd_log"]])

  fill_hit <- !obs_mask[row_ids] & is.finite(imp_val) & imp_val >= 0
  if (any(fill_hit)) {
    target_rows <- row_ids[fill_hit]
    new_vals <- orig_val
    new_vals[target_rows] <- imp_val[fill_hit]
    data.table::set(work, j = value_col, value = new_vals)

    src_label <- paste0("SSM_", sub("^ssm_", "", eff_method))
    new_src <- work[[src_col]]
    new_src[target_rows] <- src_label
    data.table::set(work, j = src_col, value = new_src)

    sd_out <- as.numeric(work[[".backcast_sd_log"]])
    sd_out[target_rows] <- dplyr::coalesce(
      imp_sd[fill_hit],
      sd_out[target_rows]
    )
    data.table::set(work, j = ".backcast_sd_log", value = sd_out)
  }

  data.table::set(work, j = c("..gf_region", "..gf_row_id"), value = NULL)
  whep_carry_access(work, dt)
}

# Collect post-1961 state-space `sd_log` from fodder/livestock (`primary_raw`)
# and yield (`yield_all`) stages and attach it onto `prod_long` before
# `.production_uncertainty_lookup()` runs. Never overwrites pre-existing
# `.backcast_sd_log` or attaches imputed uncertainty onto observed rows.
.merge_post1961_uncertainty <- function(prod_long, primary_raw, yield_all) {
  ctx <- .prod_enter_polity(prod_long, drop_legacy = FALSE)
  dt <- ctx$dt
  if (!(".backcast_sd_log" %in% names(dt))) {
    data.table::set(dt, j = ".backcast_sd_log", value = NA_real_)
  }
  pieces <- list()

  if (!is.null(primary_raw) && ".backcast_sd_log" %in% names(primary_raw)) {
    pr <- .prod_ensure_polity(data.table::as.data.table(primary_raw))
    sd_p <- as.numeric(pr[[".backcast_sd_log"]])
    ok_p <- is.finite(sd_p) & sd_p >= 0
    if (any(ok_p)) {
      sub_p <- pr[
        ok_p,
        c("year", "polity_code", "item_prod_code", "unit", ".backcast_sd_log"),
        with = FALSE
      ]
      u_p <- as.character(sub_p[["unit"]])
      u_p[u_p == "t"] <- "tonnes"
      data.table::set(sub_p, j = "unit", value = u_p)
      data.table::set(
        sub_p,
        j = ".sd_log",
        value = as.numeric(sub_p[[".backcast_sd_log"]])
      )
      data.table::set(sub_p, j = ".backcast_sd_log", value = NULL)
      pieces[[length(pieces) + 1L]] <- sub_p
    }
  }

  if (!is.null(yield_all) && ".backcast_sd_log" %in% names(yield_all)) {
    ya <- .prod_ensure_polity(data.table::as.data.table(yield_all))
    sd_y <- as.numeric(ya[[".backcast_sd_log"]])
    ok_y <- is.finite(sd_y) & sd_y >= 0
    if (any(ok_y)) {
      ya_ok <- ya[ok_y]
      key_y <- c("year", "polity_code", "item_prod_code")
      y_dt <- ya_ok[, c(key_y, "unit"), with = FALSE]
      data.table::set(y_dt, j = "unit", value = as.character(y_dt[["unit"]]))
      data.table::set(
        y_dt,
        j = ".sd_log",
        value = as.numeric(ya_ok[[".backcast_sd_log"]])
      )
      pieces[[length(pieces) + 1L]] <- y_dt

      imp_t <- is.na(ya_ok[["t"]]) & !is.na(ya_ok[["fu"]])
      if (any(imp_t)) {
        t_dt <- ya_ok[imp_t, key_y, with = FALSE]
        data.table::set(t_dt, j = "unit", value = "tonnes")
        data.table::set(
          t_dt,
          j = ".sd_log",
          value = as.numeric(ya_ok[[".backcast_sd_log"]][imp_t])
        )
        pieces[[length(pieces) + 1L]] <- t_dt
      }

      imp_ha <- as.character(ya_ok[["unit"]]) == "t_ha" &
        is.na(ya_ok[["fu"]]) &
        !is.na(ya_ok[["t"]])
      if (any(imp_ha)) {
        h_dt <- ya_ok[imp_ha, key_y, with = FALSE]
        data.table::set(h_dt, j = "unit", value = "ha")
        data.table::set(
          h_dt,
          j = ".sd_log",
          value = as.numeric(ya_ok[[".backcast_sd_log"]][imp_ha])
        )
        pieces[[length(pieces) + 1L]] <- h_dt
      }
    }
  }

  if (length(pieces) == 0L) {
    return(whep_carry_access(
      .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity),
      prod_long,
      primary_raw,
      yield_all
    ))
  }
  key_cols <- c("year", "polity_code", "item_prod_code", "unit")
  lut <- data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
  j_sd <- call(
    "list",
    .sd_log = call("mean", as.name(".sd_log"), na.rm = TRUE)
  )
  lut <- lut[, eval(j_sd), by = key_cols]
  idx <- .bc_typed_match(dt, lut, key_cols)
  src <- as.character(dt[["source"]])
  is_obs_only <- !is.na(src) &
    src %in% c("FAOSTAT_prod", "EuropeAgriDB") &
    !(as.character(dt[["unit"]]) %in% c("t_ha", "t_LU", "t_head"))
  fill_row <- !is.na(idx) & is.na(dt[[".backcast_sd_log"]]) & !is_obs_only
  if (any(fill_row)) {
    sd_vec <- as.numeric(dt[[".backcast_sd_log"]])
    sd_vec[fill_row] <- lut[[".sd_log"]][idx[fill_row]]
    data.table::set(dt, j = ".backcast_sd_log", value = sd_vec)
  }
  whep_carry_access(
    .prod_exit_polity(dt, ctx, keep_polity = ctx$had_polity),
    prod_long,
    primary_raw,
    yield_all
  )
}

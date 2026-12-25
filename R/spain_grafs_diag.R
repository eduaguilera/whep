# Spain GRAFS input coherence diagnostics (#1621) -----------------------------
#
# Pure mechanical diagnostics for the Spain GRAFS crop/NPP/N-balance pin family
# (`crop_area_npp_ygpitr_no_fallow`, `npp_ygpit`, `n_balance_ygpit_all`).
# These helpers never mutate data or alter published values; they detect:
#   1. Co-product provincial divergence (e.g. Cotton fiber vs Cottonseed),
#      including unchanged-national-total geographic permutations and missing
#      co-product coverage.
#   2. Combined co-product area double-counting against a parent area anchor.
#   3. Category-average fallback clones (distinct crops sharing near-identical
#      provincial area distributions, e.g. Cotton fiber cloned onto Crack
#      willow).
#   4. Stale carryover plateaus (e.g. MissingLab flatlines across years).
#   5. Cross-pin parity across crop, NPP, and N-balance inputs so a single pin
#      cannot be replaced out of sync with its dependent family.

.spain_coprod_coherence <- function(
  crop_df,
  crop_a = "Cotton fiber",
  crop_b = "Cottonseed",
  max_tvd = 0.05,
  max_ratio_spread = 2.0
) {
  .spain_require_cols(
    crop_df,
    c("Year", "Province_name", "Name_biomass", "Prod_ygpit_Mg", "Area_ygpit_ha")
  )
  .spain_check_nonneg_num(max_tvd, "max_tvd")
  .spain_check_pos_num(max_ratio_spread, "max_ratio_spread")

  agg <- .spain_product_agg(crop_df) |>
    dplyr::filter(.data$Name_biomass %in% c(crop_a, crop_b))

  if (nrow(agg) == 0L) {
    return(whep_carry_access(.spain_empty_coprod_tbl(), crop_df))
  }

  years <- sort(unique(agg$year))
  if (length(years) == 0L) {
    return(whep_carry_access(.spain_empty_coprod_tbl(), crop_df))
  }

  out <- purrr::map(
    years,
    .spain_coprod_year_row,
    agg = agg,
    crop_a = crop_a,
    crop_b = crop_b,
    max_tvd = max_tvd,
    max_ratio_spread = max_ratio_spread
  ) |>
    dplyr::bind_rows()
  whep_carry_access(out, crop_df)
}

.spain_area_double_count <- function(
  crop_df,
  parent_area_df,
  crops = c("Cotton fiber", "Cottonseed"),
  max_ratio = 1.35
) {
  .spain_require_cols(
    crop_df,
    c("Year", "Province_name", "Name_biomass", "Area_ygpit_ha")
  )
  .spain_require_cols(parent_area_df, c("year", "parent_area_ha"))
  .spain_check_pos_num(max_ratio, "max_ratio")

  agg <- .spain_product_agg(crop_df, require_prod = FALSE) |>
    dplyr::filter(.data$Name_biomass %in% crops) |>
    dplyr::summarise(
      combined_area_ha = sum(.data$area_ha, na.rm = TRUE),
      n_crops_present = dplyr::n_distinct(.data$Name_biomass[
        .data$area_ha > 0
      ]),
      .by = "year"
    )

  if (nrow(agg) == 0L) {
    empty <- tibble::tibble(
      year = integer(),
      combined_area_ha = double(),
      parent_area_ha = double(),
      area_ratio = double(),
      n_crops_present = integer(),
      missing_ref = logical(),
      flag_double_counted = logical()
    )
    return(whep_carry_access(empty, crop_df, parent_area_df))
  }

  ref <- parent_area_df |>
    dplyr::transmute(
      year = as.integer(.data$year),
      parent_area_ha = as.numeric(.data$parent_area_ha)
    ) |>
    dplyr::summarise(
      parent_area_ha = sum(.data$parent_area_ha, na.rm = TRUE),
      .by = "year"
    )

  out <- agg |>
    dplyr::left_join(ref, by = "year") |>
    dplyr::mutate(
      missing_ref = is.na(.data$parent_area_ha) | .data$parent_area_ha <= 0,
      area_ratio = dplyr::if_else(
        .data$missing_ref,
        NA_real_,
        .data$combined_area_ha / .data$parent_area_ha
      ),
      flag_double_counted = .data$missing_ref | (.data$area_ratio > max_ratio)
    ) |>
    dplyr::arrange(.data$year) |>
    dplyr::select(
      "year",
      "combined_area_ha",
      "parent_area_ha",
      "area_ratio",
      "n_crops_present",
      "missing_ref",
      "flag_double_counted"
    )
  whep_carry_access(out, crop_df, parent_area_df)
}

.spain_clone_fallback_scan <- function(
  crop_df,
  year_target,
  max_tvd = 0.05,
  min_area_ha = 500
) {
  .spain_require_cols(
    crop_df,
    c("Year", "Province_name", "Name_biomass", "Area_ygpit_ha")
  )
  .spain_check_nonneg_num(max_tvd, "max_tvd")
  .spain_check_nonneg_num(min_area_ha, "min_area_ha")

  yr <- as.integer(year_target)
  agg <- .spain_product_agg(crop_df, require_prod = FALSE) |>
    dplyr::filter(
      .data$year == yr,
      !is.na(.data$Province_name),
      !is.na(.data$Name_biomass)
    ) |>
    dplyr::mutate(
      tot_area_ha = sum(.data$area_ha, na.rm = TRUE),
      .by = c("year", "Name_biomass")
    ) |>
    dplyr::filter(.data$tot_area_ha >= min_area_ha, .data$tot_area_ha > 0) |>
    dplyr::mutate(share_area = .data$area_ha / .data$tot_area_ha)

  crops <- sort(unique(agg$Name_biomass))
  if (length(crops) < 2L) {
    return(whep_carry_access(.spain_empty_clone_tbl(), crop_df))
  }

  provs <- sort(unique(agg$Province_name))
  share_mat <- matrix(
    0,
    nrow = length(provs),
    ncol = length(crops),
    dimnames = list(provs, crops)
  )
  row_idx <- match(agg$Province_name, provs)
  col_idx <- match(agg$Name_biomass, crops)
  share_mat[cbind(row_idx, col_idx)] <- agg$share_area

  tot_lookup <- agg |>
    dplyr::distinct(.data$Name_biomass, .data$tot_area_ha)
  tot_vec <- stats::setNames(tot_lookup$tot_area_ha, tot_lookup$Name_biomass)

  pairs <- utils::combn(length(crops), 2L, simplify = FALSE)
  rows <- purrr::map(
    pairs,
    .spain_clone_pair_row,
    share_mat = share_mat,
    tot_vec = tot_vec,
    year_target = yr,
    max_tvd = max_tvd
  ) |>
    dplyr::bind_rows()

  if (nrow(rows) == 0L) {
    return(whep_carry_access(.spain_empty_clone_tbl(), crop_df))
  }
  out <- dplyr::arrange(rows, .data$tvd_area, .data$crop_a, .data$crop_b)
  whep_carry_access(out, crop_df)
}

.spain_carryover_flatlines <- function(
  crop_df,
  min_run = 5L,
  rel_tol = 0.002,
  min_prod_t = 10
) {
  .spain_require_cols(
    crop_df,
    c("Year", "Province_name", "Name_biomass", "Prod_ygpit_Mg")
  )
  .spain_check_pos_num(min_run, "min_run")
  .spain_check_nonneg_num(rel_tol, "rel_tol")
  .spain_check_nonneg_num(min_prod_t, "min_prod_t")

  nat <- .spain_product_agg(crop_df, require_area = FALSE) |>
    dplyr::summarise(
      prod_t = sum(.data$prod_t, na.rm = TRUE),
      .by = c("year", "Name_biomass")
    ) |>
    dplyr::arrange(.data$Name_biomass, .data$year)

  if (nrow(nat) == 0L) {
    return(whep_carry_access(.spain_empty_flatline_tbl(), crop_df))
  }

  crops <- sort(unique(nat$Name_biomass))
  if (length(crops) == 0L) {
    return(whep_carry_access(.spain_empty_flatline_tbl(), crop_df))
  }

  out <- purrr::map(
    crops,
    .spain_flat_run_stats,
    nat = nat,
    min_run = as.integer(min_run),
    rel_tol = rel_tol,
    min_prod_t = min_prod_t
  ) |>
    dplyr::bind_rows() |>
    dplyr::filter(.data$flag_flatline) |>
    dplyr::arrange(dplyr::desc(.data$max_flat_run), .data$Name_biomass)
  whep_carry_access(out, crop_df)
}

.spain_pin_family_parity <- function(
  crop_df,
  npp_df,
  nbal_df,
  crops = c("Cotton fiber", "Cottonseed"),
  tol = 1e-6
) {
  .spain_require_cols(
    crop_df,
    c("Year", "Province_name", "Name_biomass", "Prod_ygpit_Mg")
  )
  .spain_require_cols(
    npp_df,
    c(
      "Year",
      "Province_name",
      "Name_biomass",
      "Area_ygpit_ha",
      "Prod_ygpit_Mg",
      "Prod_MgN"
    )
  )
  .spain_require_cols(
    nbal_df,
    c("Year", "Province_name", "Name_biomass", "Area_ygpit_ha", "Prod_MgN")
  )
  .spain_check_nonneg_num(tol, "tol")

  c_agg <- .spain_product_agg(crop_df, require_area = FALSE) |>
    dplyr::filter(.data$Name_biomass %in% crops) |>
    dplyr::rename(crop_prod_t = "prod_t")

  n_agg <- npp_df |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      Province_name = as.character(.data$Province_name),
      Name_biomass = as.character(.data$Name_biomass),
      npp_area_ha = as.numeric(.data$Area_ygpit_ha),
      npp_prod_t = as.numeric(.data$Prod_ygpit_Mg),
      npp_prod_n = as.numeric(.data$Prod_MgN)
    ) |>
    dplyr::filter(.data$Name_biomass %in% crops) |>
    dplyr::summarise(
      npp_area_ha = sum(.data$npp_area_ha, na.rm = TRUE),
      npp_prod_t = sum(.data$npp_prod_t, na.rm = TRUE),
      npp_prod_n = sum(.data$npp_prod_n, na.rm = TRUE),
      .by = c("year", "Province_name", "Name_biomass")
    )

  b_agg <- nbal_df |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      Province_name = as.character(.data$Province_name),
      Name_biomass = as.character(.data$Name_biomass),
      nbal_area_ha = as.numeric(.data$Area_ygpit_ha),
      nbal_prod_n = as.numeric(.data$Prod_MgN)
    ) |>
    dplyr::filter(.data$Name_biomass %in% crops) |>
    dplyr::summarise(
      nbal_area_ha = sum(.data$nbal_area_ha, na.rm = TRUE),
      nbal_prod_n = sum(.data$nbal_prod_n, na.rm = TRUE),
      .by = c("year", "Province_name", "Name_biomass")
    )

  joined <- c_agg |>
    dplyr::full_join(n_agg, by = c("year", "Province_name", "Name_biomass")) |>
    dplyr::full_join(b_agg, by = c("year", "Province_name", "Name_biomass"))

  if (nrow(joined) == 0L) {
    return(whep_carry_access(
      .spain_empty_parity_tbl(),
      crop_df,
      npp_df,
      nbal_df
    ))
  }

  out <- joined |>
    dplyr::mutate(
      missing_in_crop = is.na(.data$crop_prod_t),
      missing_in_npp = is.na(.data$npp_prod_t),
      missing_in_nbal = is.na(.data$nbal_prod_n),
      diff_prod_t = abs(
        tidyr::replace_na(.data$crop_prod_t, 0) -
          tidyr::replace_na(.data$npp_prod_t, 0)
      ),
      diff_prod_n = abs(
        tidyr::replace_na(.data$npp_prod_n, 0) -
          tidyr::replace_na(.data$nbal_prod_n, 0)
      ),
      diff_area_ha = abs(
        tidyr::replace_na(.data$npp_area_ha, 0) -
          tidyr::replace_na(.data$nbal_area_ha, 0)
      ),
      flag_mismatch = .data$missing_in_crop |
        .data$missing_in_npp |
        .data$missing_in_nbal |
        (.data$diff_prod_t > tol) |
        (.data$diff_prod_n > tol) |
        (.data$diff_area_ha > tol)
    ) |>
    dplyr::arrange(.data$year, .data$Name_biomass, .data$Province_name)
  whep_carry_access(out, crop_df, npp_df, nbal_df)
}

# Private helpers --------------------------------------------------------------

.spain_require_cols <- function(df, cols) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg df} must be a data frame or tibble.",
      class = "whep_spain_diag_schema"
    )
  }
  missing <- cols[!rlang::has_name(df, cols)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing required column{?s}: {.field {missing}}.",
      class = "whep_spain_diag_schema"
    )
  }
  invisible(df)
}

.spain_check_nonneg_num <- function(x, arg_name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a single non-negative finite number.",
      class = "whep_spain_diag_arg"
    )
  }
  invisible(x)
}

.spain_check_pos_num <- function(x, arg_name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a single positive finite number.",
      class = "whep_spain_diag_arg"
    )
  }
  invisible(x)
}

.spain_product_agg <- function(
  crop_df,
  require_prod = TRUE,
  require_area = TRUE
) {
  df <- crop_df
  if (rlang::has_name(df, "Product_residue")) {
    df <- dplyr::filter(df, .data$Product_residue == "Product")
  }
  df |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      Province_name = as.character(.data$Province_name),
      Name_biomass = as.character(.data$Name_biomass),
      prod_t = if (require_prod) as.numeric(.data$Prod_ygpit_Mg) else 0,
      area_ha = if (require_area) as.numeric(.data$Area_ygpit_ha) else 0
    ) |>
    dplyr::summarise(
      prod_t = sum(.data$prod_t, na.rm = TRUE),
      area_ha = sum(.data$area_ha, na.rm = TRUE),
      .by = c("year", "Province_name", "Name_biomass")
    )
}

.spain_coprod_year_row <- function(
  yr,
  agg,
  crop_a,
  crop_b,
  max_tvd,
  max_ratio_spread
) {
  sub <- dplyr::filter(agg, .data$year == yr, !is.na(.data$Province_name))
  provs <- sort(unique(sub$Province_name))
  pa <- stats::setNames(rep(0, length(provs)), provs)
  pb <- pa
  aa <- pa
  ab <- pa

  da <- dplyr::filter(sub, .data$Name_biomass == crop_a)
  db <- dplyr::filter(sub, .data$Name_biomass == crop_b)
  pa[da$Province_name] <- da$prod_t
  aa[da$Province_name] <- da$area_ha
  pb[db$Province_name] <- db$prod_t
  ab[db$Province_name] <- db$area_ha

  tot_pa <- sum(pa)
  tot_pb <- sum(pb)
  tot_aa <- sum(aa)
  tot_ab <- sum(ab)
  missing_coprod <- xor(tot_pa > 0, tot_pb > 0) || xor(tot_aa > 0, tot_ab > 0)

  sa <- if (tot_pa > 0) pa / tot_pa else pa
  sb <- if (tot_pb > 0) pb / tot_pb else pb
  saa <- if (tot_aa > 0) aa / tot_aa else aa
  sab <- if (tot_ab > 0) ab / tot_ab else ab

  tvd_prod <- if (tot_pa > 0 && tot_pb > 0) {
    0.5 * sum(abs(sa - sb))
  } else {
    NA_real_
  }
  tvd_area <- if (tot_aa > 0 && tot_ab > 0) {
    0.5 * sum(abs(saa - sab))
  } else {
    NA_real_
  }

  both_pos <- pa > 0 & pb > 0
  ratios <- if (any(both_pos)) pb[both_pos] / pa[both_pos] else numeric()
  min_r <- if (length(ratios) > 0L) min(ratios) else NA_real_
  max_r <- if (length(ratios) > 0L) max(ratios) else NA_real_
  spread <- if (is.finite(min_r) && min_r > 0) max_r / min_r else NA_real_

  flag <- missing_coprod ||
    (!is.na(tvd_prod) && tvd_prod > max_tvd) ||
    (!is.na(tvd_area) && tvd_area > max_tvd) ||
    (!is.na(spread) && spread > max_ratio_spread)

  tibble::tibble(
    year = as.integer(yr),
    crop_a = crop_a,
    crop_b = crop_b,
    prod_a_t = tot_pa,
    prod_b_t = tot_pb,
    area_a_ha = tot_aa,
    area_b_ha = tot_ab,
    tvd_prod = tvd_prod,
    tvd_area = tvd_area,
    top_prov_a = if (tot_pa > 0) names(which.max(sa)) else NA_character_,
    top_share_a = if (tot_pa > 0) max(sa) else NA_real_,
    top_prov_b = if (tot_pb > 0) names(which.max(sb)) else NA_character_,
    top_share_b = if (tot_pb > 0) max(sb) else NA_real_,
    min_prod_ratio = min_r,
    max_prod_ratio = max_r,
    ratio_spread = spread,
    missing_coprod = missing_coprod,
    flag_incoherent = flag
  )
}

.spain_clone_pair_row <- function(
  idx,
  share_mat,
  tot_vec,
  year_target,
  max_tvd
) {
  i <- idx[1L]
  j <- idx[2L]
  vi <- share_mat[, i]
  vj <- share_mat[, j]
  tvd <- 0.5 * sum(abs(vi - vj))
  if (tvd > max_tvd) {
    return(NULL)
  }
  ca <- colnames(share_mat)[i]
  cb <- colnames(share_mat)[j]
  tibble::tibble(
    year = as.integer(year_target),
    crop_a = ca,
    crop_b = cb,
    area_a_ha = unname(tot_vec[ca]),
    area_b_ha = unname(tot_vec[cb]),
    tvd_area = tvd,
    cor_area = suppressWarnings(stats::cor(vi, vj)),
    top_prov_a = rownames(share_mat)[which.max(vi)],
    top_share_a = max(vi)
  )
}

.spain_flat_run_stats <- function(crop, nat, min_run, rel_tol, min_prod_t) {
  sub <- dplyr::filter(nat, .data$Name_biomass == crop, !is.na(.data$year)) |>
    dplyr::arrange(.data$year)
  p <- sub$prod_t
  yrs <- sub$year
  if (length(p) < 2L) {
    return(tibble::tibble(
      Name_biomass = crop,
      max_flat_run = 0L,
      run_start_year = NA_integer_,
      run_end_year = NA_integer_,
      plateau_prod_t = NA_real_,
      flag_flatline = FALSE
    ))
  }
  rel_diff <- abs(diff(p)) / pmax(abs(p[-1L]), 1e-9)
  is_flat <- (rel_diff < rel_tol) &
    (p[-1L] >= min_prod_t) &
    (diff(yrs) == 1L)
  is_flat <- !is.na(is_flat) & is_flat
  rl <- rle(is_flat)
  if (!any(rl$values, na.rm = TRUE)) {
    return(tibble::tibble(
      Name_biomass = crop,
      max_flat_run = 0L,
      run_start_year = NA_integer_,
      run_end_year = NA_integer_,
      plateau_prod_t = NA_real_,
      flag_flatline = FALSE
    ))
  }
  ends <- cumsum(rl$lengths)
  starts <- ends - rl$lengths + 1L
  true_idx <- which(rl$values)
  best <- true_idx[which.max(rl$lengths[true_idx])]
  run_len <- as.integer(rl$lengths[best] + 1L)
  s_idx <- starts[best]
  e_idx <- ends[best] + 1L
  tibble::tibble(
    Name_biomass = crop,
    max_flat_run = run_len,
    run_start_year = as.integer(yrs[s_idx]),
    run_end_year = as.integer(yrs[e_idx]),
    plateau_prod_t = stats::median(p[s_idx:e_idx]),
    flag_flatline = run_len >= min_run
  )
}

.spain_empty_coprod_tbl <- function() {
  tibble::tibble(
    year = integer(),
    crop_a = character(),
    crop_b = character(),
    prod_a_t = double(),
    prod_b_t = double(),
    area_a_ha = double(),
    area_b_ha = double(),
    tvd_prod = double(),
    tvd_area = double(),
    top_prov_a = character(),
    top_share_a = double(),
    top_prov_b = character(),
    top_share_b = double(),
    min_prod_ratio = double(),
    max_prod_ratio = double(),
    ratio_spread = double(),
    missing_coprod = logical(),
    flag_incoherent = logical()
  )
}

.spain_empty_clone_tbl <- function() {
  tibble::tibble(
    year = integer(),
    crop_a = character(),
    crop_b = character(),
    area_a_ha = double(),
    area_b_ha = double(),
    tvd_area = double(),
    cor_area = double(),
    top_prov_a = character(),
    top_share_a = double()
  )
}

.spain_empty_flatline_tbl <- function() {
  tibble::tibble(
    Name_biomass = character(),
    max_flat_run = integer(),
    run_start_year = integer(),
    run_end_year = integer(),
    plateau_prod_t = double(),
    flag_flatline = logical()
  )
}

.spain_empty_parity_tbl <- function() {
  tibble::tibble(
    year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    crop_prod_t = double(),
    npp_area_ha = double(),
    npp_prod_t = double(),
    npp_prod_n = double(),
    nbal_area_ha = double(),
    nbal_prod_n = double(),
    missing_in_crop = logical(),
    missing_in_npp = logical(),
    missing_in_nbal = logical(),
    diff_prod_t = double(),
    diff_prod_n = double(),
    diff_area_ha = double(),
    flag_mismatch = logical()
  )
}

#' Estimate symbiotic biological nitrogen fixation by crop legumes.
#'
#' Estimates symbiotic BNF from leguminous crops via two methods (an NPP-based
#' estimate and the Anglade product-based estimate). Environmental modifiers
#' (nitrogen inhibition, temperature, water) are applied only when their driver
#' columns are present in `x`; an absent driver leaves that modifier at 1.
#'
#' @param x A tibble with `item_prod_code`, `crop_npp_n_t` and `product_n_t`.
#'   Optional driver columns activate the modifiers: `n_synth_kg_ha` /
#'   `n_org_kg_ha` (nitrogen inhibition), `temp_c` (temperature),
#'   `water_input_mm` (or `precip_mm` + `irrig_mm`) and `pet_mm` (water).
#' @param symbiotic_params Named list overriding the symbiotic-BNF parameters
#'   `k_n_synth`, `k_n_org`, `t_opt`, `t_sigma`, `ai_threshold`.
#' @return The input tibble with the environmental factors, `ndfa_adj`,
#'   `crop_bnf_t` (NPP method), `crop_bnf_anglade_t` (Anglade method) and the
#'   per-product ratios `bnf_product_ratio_npp` / `bnf_product_ratio_anglade`.
#' @export
#' @examples
#' calculate_crop_bnf(
#'   tibble::tibble(item_prod_code = "176", crop_npp_n_t = 10, product_n_t = 5)
#' )
calculate_crop_bnf <- function(x, symbiotic_params = list()) {
  .bnf_validate_input(
    x,
    c("item_prod_code", "crop_npp_n_t", "product_n_t"),
    "calculate_crop_bnf"
  )
  p <- .bnf_symbiotic_params(symbiotic_params)
  x |>
    .bnf_ensure_env_cols() |>
    .bnf_join_params() |>
    .bnf_crop_factors(p) |>
    .bnf_crop_estimates()
}

#' Estimate symbiotic biological nitrogen fixation by weeds and cover crops.
#'
#' Estimates symbiotic BNF from leguminous weeds and seeded cover crops. The
#' legume fraction is a weighted average of spontaneous weeds and seeded cover
#' crops. Environmental modifiers activate only when their driver columns are
#' present.
#'
#' @param x A tibble with `weed_npp_n_t`, `land_use`, `legumes_seeded` and
#'   `seeded_cover_crop_share`. Optional `legumes_spontaneous` overrides the
#'   land-use default; the same environmental driver columns as
#'   [calculate_crop_bnf()] are supported.
#' @param symbiotic_params Named list overriding the symbiotic-BNF parameters
#'   (see [calculate_crop_bnf()]).
#' @return The input tibble with `weed_ndfa_ref`, `weed_ndfa`, `weed_leg_share`,
#'   `f_env_weed` and `weed_bnf_t`.
#' @export
#' @examples
#' calculate_weed_bnf(
#'   tibble::tibble(
#'     weed_npp_n_t = 10, land_use = "Cropland",
#'     legumes_seeded = 0, seeded_cover_crop_share = 0
#'   )
#' )
calculate_weed_bnf <- function(x, symbiotic_params = list()) {
  .bnf_validate_input(
    x,
    c("weed_npp_n_t", "land_use", "legumes_seeded", "seeded_cover_crop_share"),
    "calculate_weed_bnf"
  )
  p <- .bnf_symbiotic_params(symbiotic_params)
  x |>
    .bnf_ensure_env_cols() |>
    .bnf_weed_spont_legumes() |>
    .bnf_weed_estimates(p)
}

#' Estimate non-symbiotic biological nitrogen fixation.
#'
#' Estimates free-living and associative BNF in agricultural soils from a base
#' rate (crop-specific from `bnf`, or a default) scaled by environmental
#' modifiers for nitrogen, temperature, water, soil organic matter, pH and clay.
#' Each modifier activates only when its driver column is present.
#'
#' @param x A tibble with `area_ha`. Optional `nonsymbiotic_base_kg_ha` (or
#'   `item_prod_code` to join the crop-specific base rate), plus the nitrogen,
#'   temperature, water and soil (`som_pct`, `soil_ph`, `clay_pct`) drivers.
#' @param nonsymbiotic_params Named list overriding `nsbnf_default_kg_ha`,
#'   `k_n_synth`, `k_n_org`, `t_opt`, `t_sigma`, `ai_threshold`.
#' @param soil_params Named list overriding `k_som`, `som_ref`, `ph_opt`,
#'   `ph_sigma`, `k_clay`, `clay_ref`.
#' @return The input tibble with `nonsymbiotic_base_kg_ha`, the six
#'   `f_*_nonsymbiotic` modifiers, `f_env_nonsymbiotic` and `nonsymbiotic_bnf_t`.
#' @export
#' @examples
#' calculate_nonsymbiotic_bnf(tibble::tibble(area_ha = 40))
calculate_nonsymbiotic_bnf <- function(
  x,
  nonsymbiotic_params = list(),
  soil_params = list()
) {
  .bnf_validate_input(x, "area_ha", "calculate_nonsymbiotic_bnf")
  ns <- .bnf_nonsymbiotic_params(nonsymbiotic_params)
  soil <- .bnf_soil_params(soil_params)
  x |>
    .bnf_ensure_env_cols() |>
    .bnf_ensure_base_rate() |>
    .bnf_nonsymbiotic_estimates(ns, soil)
}

#' Estimate total biological nitrogen fixation.
#'
#' Sums the three BNF components: symbiotic crop legumes, symbiotic weeds/cover
#' crops, and non-symbiotic free-living fixation, by running
#' [calculate_crop_bnf()], [calculate_weed_bnf()] and
#' [calculate_nonsymbiotic_bnf()]. When a `climate_type` column is present, the
#' climate-specific parameters from `bnf_climate_params` override the relevant
#' defaults per climate type. Rows with a missing or unlisted climate type keep
#' the defaults.
#'
#' The weed component uses the `weed_npp_n_t` already present in `x`. In the
#' standard crop-NPP chain this is non-zero only when
#' [calculate_crop_npp_components()] has been run, or when callers supply weed
#' NPP directly; [calculate_npp_carbon_nitrogen()] treats missing weed biomass as
#' zero.
#'
#' @param x A tibble carrying the required columns of all three component
#'   functions, optionally with a `climate_type` column.
#' @param symbiotic_params,nonsymbiotic_params,soil_params Named lists passed to
#'   the component functions (see those functions).
#' @return The input tibble with all component columns plus `fert_type` (`"BNF"`)
#'   and `bnf_t` (total BNF).
#' @export
#' @examples
#' calculate_bnf(
#'   tibble::tibble(
#'     item_prod_code = "176", crop_npp_n_t = 10, product_n_t = 5,
#'     weed_npp_n_t = 4, land_use = "Cropland", legumes_seeded = 0,
#'     seeded_cover_crop_share = 0, area_ha = 40
#'   )
#' )
calculate_bnf <- function(
  x,
  symbiotic_params = list(),
  nonsymbiotic_params = list(),
  soil_params = list()
) {
  # Without rows there is no climate to split by.
  if (rlang::has_name(x, "climate_type") && nrow(x) > 0) {
    return(.bnf_by_climate(
      x,
      symbiotic_params,
      nonsymbiotic_params,
      soil_params
    ))
  }
  .bnf_combine_components(
    x,
    symbiotic_params,
    nonsymbiotic_params,
    soil_params
  )
}

#' Summarise biological nitrogen fixation results.
#'
#' Aggregates the per-row BNF components into group totals, shares and mean
#' modifiers.
#'
#' @param x A tibble with `crop_bnf_t`, `weed_bnf_t`, `nonsymbiotic_bnf_t` and
#'   `bnf_t` (the output of [calculate_bnf()]).
#' @param group_by Character vector of grouping columns (default
#'   `"item_prod_code"`); use `NULL` for an overall summary.
#' @return A tibble with per-group counts, BNF totals, component percentages and
#'   mean environmental factors.
#' @export
#' @examples
#' tibble::tibble(
#'   item_prod_code = "176", crop_npp_n_t = 10, product_n_t = 5,
#'   weed_npp_n_t = 4, land_use = "Cropland", legumes_seeded = 0,
#'   seeded_cover_crop_share = 0, area_ha = 40
#' ) |>
#'   calculate_bnf() |>
#'   summarize_bnf()
summarize_bnf <- function(x, group_by = "item_prod_code") {
  .bnf_validate_input(
    x,
    c("crop_bnf_t", "weed_bnf_t", "nonsymbiotic_bnf_t", "bnf_t"),
    "summarize_bnf"
  )
  groups <- intersect(group_by, names(x))
  .bnfp_summarize_dt(x, groups)
}

# ---- Private helpers --------------------------------------------------

.bnf_symbiotic_params <- function(p) {
  utils::modifyList(
    list(
      k_n_synth = 0.0035,
      k_n_org = 0.0018,
      t_opt = 22,
      t_sigma = 12,
      ai_threshold = 0.45
    ),
    p
  )
}

.bnf_validate_input <- function(x, required, fn) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{fn}: input must be a data frame.")
  }
  missing <- required[!required %in% names(x)]
  if (length(missing) > 0L) {
    cli::cli_abort("{fn}: missing required column{?s} {.field {missing}}.")
  }
  if (nrow(x) == 0L) {
    cli::cli_warn("{fn}: input has zero rows.")
  }
  invisible(x)
}

.bnf_ensure_env_cols <- function(x) {
  n <- nrow(x)
  cols <- as.list(x)
  nms <- names(cols)
  if (!"n_synth_kg_ha" %in% nms) {
    cols[["n_synth_kg_ha"]] <- rep(0, n)
  }
  if (!"n_org_kg_ha" %in% nms) {
    cols[["n_org_kg_ha"]] <- rep(0, n)
  }
  if (!"temp_c" %in% nms) {
    cols[["temp_c"]] <- rep(NA_real_, n)
  }
  if (!"pet_mm" %in% nms) {
    cols[["pet_mm"]] <- rep(NA_real_, n)
  }
  if (!"som_pct" %in% nms) {
    cols[["som_pct"]] <- rep(NA_real_, n)
  }
  if (!"soil_ph" %in% nms) {
    cols[["soil_ph"]] <- rep(NA_real_, n)
  }
  if (!"clay_pct" %in% nms) {
    cols[["clay_pct"]] <- rep(NA_real_, n)
  }
  if (!"water_input_mm" %in% nms) {
    if (!"precip_mm" %in% nms) {
      cols[["water_input_mm"]] <- rep(NA_real_, n)
    } else {
      irrig <- if ("irrig_mm" %in% nms) cols[["irrig_mm"]] else 0
      cols[["water_input_mm"]] <- cols[["precip_mm"]] + irrig
    }
  }
  tibble::new_tibble(cols, nrow = n)
}

.bnfp_param_lookup <- function() {
  names_bnf <- whep::whep_coef_table("names_bnf")
  bnf <- whep::whep_coef_table("bnf")
  idx <- match(names_bnf[["name_bnf"]], bnf[["name_bnf"]])
  list(
    item_prod_code = as.character(names_bnf[["item_prod_code"]]),
    name_bnf = names_bnf[["name_bnf"]],
    ndfa = bnf[["ndfa"]][idx],
    n_harvest_index = bnf[["n_harvest_index"]][idx],
    below_ground_n_ratio = bnf[["below_ground_n_ratio"]][idx],
    nonsymbiotic_base_kg_ha = bnf[["nonsymbiotic_base_kg_ha"]][idx],
    leguminous_share = bnf[["leguminous_share"]][idx]
  )
}

.bnf_join_params <- function(x) {
  nms <- names(x)
  if (all(c("ndfa", "nonsymbiotic_base_kg_ha") %in% nms)) {
    return(x)
  }
  params <- .bnfp_param_lookup()
  add_cols <- c(
    "name_bnf",
    "ndfa",
    "n_harvest_index",
    "below_ground_n_ratio",
    "nonsymbiotic_base_kg_ha",
    "leguminous_share"
  )
  if (any(add_cols %in% nms) || anyDuplicated(params$item_prod_code) > 0L) {
    params_tbl <- tibble::new_tibble(
      params,
      nrow = length(params$item_prod_code)
    )
    return(
      x |>
        dplyr::mutate(item_prod_code = as.character(item_prod_code)) |>
        dplyr::left_join(params_tbl, by = "item_prod_code")
    )
  }
  n <- nrow(x)
  cols <- as.list(x)
  code_chr <- as.character(cols[["item_prod_code"]])
  cols[["item_prod_code"]] <- code_chr
  idx <- match(code_chr, params$item_prod_code)
  for (col in add_cols) {
    cols[[col]] <- params[[col]][idx]
  }
  tibble::new_tibble(cols, nrow = n)
}

.bnf_f_n_symbiotic <- function(
  n_synth,
  n_org,
  k_synth = 0.0035,
  k_org = 0.0018
) {
  exp(-k_synth * n_synth - k_org * n_org)
}

.bnf_f_n_nonsymbiotic <- function(
  n_synth,
  n_org,
  k_synth = 0.005,
  k_org = 0.0025
) {
  exp(-k_synth * n_synth - k_org * n_org)
}

.bnf_f_temperature <- function(temp_c, t_opt = 22, sigma = 12) {
  sigma_eff <- data.table::fifelse(temp_c <= t_opt, sigma, sigma * 0.5)
  exp(-((temp_c - t_opt)^2) / (2 * sigma_eff^2))
}

.bnf_f_water <- function(water_mm, pet_mm, ai_threshold = 0.45, floor = 0.35) {
  ai <- data.table::fifelse(pet_mm > 0, water_mm / pet_mm, 1)
  ai_cap <- data.table::fifelse(ai < ai_threshold, ai, ai_threshold)
  val <- floor + (1 - floor) * ai_cap / ai_threshold
  data.table::fifelse(val < 1, val, 1)
}

.bnf_f_som <- function(som_pct, k_som = 2.0, som_ref = 2.5) {
  (som_pct / (som_pct + k_som)) / (som_ref / (som_ref + k_som))
}

.bnf_f_ph <- function(ph, ph_opt = 6.8, sigma = 1.5) {
  exp(-((ph - ph_opt)^2) / (2 * sigma^2))
}

.bnf_f_clay <- function(clay_pct, k_clay = 20, clay_ref = 25) {
  (clay_pct / (clay_pct + k_clay)) / (clay_ref / (clay_ref + k_clay))
}

.bnf_dampen_product <- function(...) {
  factors <- list(...)
  n <- length(factors)
  if (n == 0L) {
    return(1)
  }
  # Soft-dampen the product (exponent 2/n, deliberately NOT the geometric mean's
  # 1/n) so several moderate stresses do not collapse the combined factor toward
  # zero. Calibrated against Keuter et al. (2014) and Ladha et al. (2022).
  Reduce(`*`, factors)^(2 / n)
}

.bnfp_temp_factor <- function(temp_c, t_opt, t_sigma) {
  n <- length(temp_c)
  if (n == 0L) {
    return(numeric(0L))
  }
  if (!anyNA(temp_c)) {
    return(.bnf_f_temperature(temp_c, t_opt, t_sigma))
  }
  na_mask <- is.na(temp_c)
  if (all(na_mask)) {
    return(rep(1, n))
  }
  out <- .bnf_f_temperature(temp_c, t_opt, t_sigma)
  out[na_mask] <- 1
  out
}

.bnfp_water_factor <- function(water_mm, pet_mm, ai_threshold) {
  n <- length(water_mm)
  if (n == 0L) {
    return(numeric(0L))
  }
  if (all(is.na(water_mm)) || all(is.na(pet_mm))) {
    return(rep(1, n))
  }
  ok <- !is.na(water_mm) & !is.na(pet_mm) & pet_mm > 0
  if (!any(ok)) {
    return(rep(1, n))
  }
  if (all(ok)) {
    ai <- water_mm / pet_mm
    ai_cap <- data.table::fifelse(ai < ai_threshold, ai, ai_threshold)
    val <- 0.35 + 0.65 * ai_cap / ai_threshold
    return(data.table::fifelse(val < 1, val, 1))
  }
  out <- rep(1, n)
  idx <- which(ok)
  ai <- water_mm[idx] / pet_mm[idx]
  thr <- if (length(ai_threshold) == 1L) ai_threshold else ai_threshold[idx]
  ai_cap <- data.table::fifelse(ai < thr, ai, thr)
  val <- 0.35 + 0.65 * ai_cap / thr
  out[idx] <- data.table::fifelse(val < 1, val, 1)
  out
}

.bnfp_optional_factor <- function(driver, fn) {
  n <- length(driver)
  if (n == 0L) {
    return(numeric(0L))
  }
  if (!anyNA(driver)) {
    return(fn(driver))
  }
  na_mask <- is.na(driver)
  if (all(na_mask)) {
    return(rep(1, n))
  }
  out <- fn(driver)
  out[na_mask] <- 1
  out
}

.bnfp_min_cap <- function(x, cap) {
  data.table::fifelse(x < cap, x, cap)
}

.bnf_crop_factors <- function(x, p) {
  n <- nrow(x)
  cols <- as.list(x)
  n_synth <- cols[["n_synth_kg_ha"]]
  n_org <- cols[["n_org_kg_ha"]]
  ndfa <- cols[["ndfa"]]

  f_n <- .bnf_f_n_symbiotic(n_synth, n_org, p$k_n_synth, p$k_n_org)
  f_t <- .bnfp_temp_factor(cols[["temp_c"]], p$t_opt, p$t_sigma)
  f_w <- .bnfp_water_factor(
    cols[["water_input_mm"]],
    cols[["pet_mm"]],
    p$ai_threshold
  )
  f_env <- (f_n * f_t * f_w)^(2 / 3)
  ndfa_adj <- .bnfp_min_cap(ndfa * f_env, ndfa)
  if (anyNA(ndfa)) {
    ndfa_adj[is.na(ndfa)] <- NA_real_
  }

  cols[["n_total_kg_ha"]] <- n_synth + n_org
  cols[["f_nitrogen_symbiotic"]] <- f_n
  cols[["f_temperature_symbiotic"]] <- f_t
  cols[["f_water_symbiotic"]] <- f_w
  cols[["f_env_symbiotic"]] <- f_env
  cols[["ndfa_adj"]] <- ndfa_adj
  tibble::new_tibble(cols, nrow = n)
}

.bnf_combine_components <- function(x, sp, nsp, soil) {
  if (nrow(x) == 0L) {
    return(
      x |>
        calculate_crop_bnf(symbiotic_params = sp) |>
        calculate_weed_bnf(symbiotic_params = sp) |>
        calculate_nonsymbiotic_bnf(
          nonsymbiotic_params = nsp,
          soil_params = soil
        ) |>
        dplyr::mutate(
          fert_type = "BNF",
          bnf_t = crop_bnf_t + weed_bnf_t + nonsymbiotic_bnf_t
        )
    )
  }
  .bnfp_validate_all(x)
  .bnfp_combine_fast(
    x,
    .bnf_symbiotic_params(sp),
    .bnf_nonsymbiotic_params(nsp),
    .bnf_soil_params(soil)
  )
}

.bnf_by_climate <- function(x, sp, nsp, soil) {
  .bnfp_validate_all(x)
  sp0 <- .bnf_symbiotic_params(sp)
  nsp0 <- .bnf_nonsymbiotic_params(nsp)
  soil0 <- .bnf_soil_params(soil)

  clim <- whep::whep_coef_table("bnf_climate_params")
  ct <- x[["climate_type"]]
  idx <- match(ct, clim[["climate_type"]])
  if (anyNA(ct)) {
    idx[is.na(ct)] <- NA_integer_
  }
  hit <- which(!is.na(idx))
  if (length(hit) > 0L) {
    n <- nrow(x)
    m <- idx[hit]
    same_ai <- identical(sp0$ai_threshold, nsp0$ai_threshold)
    sp0$t_sigma <- .bnfp_override_vec(sp0$t_sigma, n, hit, clim$t_sigma_symb[m])
    sp0$ai_threshold <- .bnfp_override_vec(
      sp0$ai_threshold,
      n,
      hit,
      clim$ai_threshold[m]
    )
    nsp0$t_sigma <- .bnfp_override_vec(nsp0$t_sigma, n, hit, clim$t_sigma_ns[m])
    nsp0$ai_threshold <- if (same_ai) {
      sp0$ai_threshold
    } else {
      .bnfp_override_vec(nsp0$ai_threshold, n, hit, clim$ai_threshold[m])
    }
    soil0$ph_opt <- .bnfp_override_vec(soil0$ph_opt, n, hit, clim$ph_opt[m])
    soil0$ph_sigma <- .bnfp_override_vec(
      soil0$ph_sigma,
      n,
      hit,
      clim$ph_sigma[m]
    )
    soil0$som_ref <- .bnfp_override_vec(soil0$som_ref, n, hit, clim$som_ref[m])
  }
  .bnfp_combine_fast(x, sp0, nsp0, soil0)
}

.bnfp_override_vec <- function(default_val, n, hit, replacement) {
  out <- rep(as.double(default_val), n)
  out[hit] <- as.double(replacement)
  out
}

.bnfp_validate_all <- function(x) {
  .bnf_validate_input(
    x,
    c("item_prod_code", "crop_npp_n_t", "product_n_t"),
    "calculate_crop_bnf"
  )
  .bnf_validate_input(
    x,
    c("weed_npp_n_t", "land_use", "legumes_seeded", "seeded_cover_crop_share"),
    "calculate_weed_bnf"
  )
  .bnf_validate_input(x, "area_ha", "calculate_nonsymbiotic_bnf")
  invisible(x)
}

.bnfp_combine_fast <- function(x, sp, nsp, soil) {
  x <- x |>
    .bnf_ensure_env_cols() |>
    .bnf_join_params() |>
    .bnf_crop_factors(sp) |>
    .bnf_crop_estimates()

  n <- nrow(x)
  cols <- as.list(x)
  is_crop <- .bnf_is_cropland(cols[["land_use"]])
  if (!"legumes_spontaneous" %in% names(cols)) {
    legs <- whep::whep_coef_table("legs_spontweeds")
    cropland <- legs$legumes_spontaneous[legs$land_use == "Cropland"]
    other <- legs$legumes_spontaneous[legs$land_use == "Other"]
    cols[["legumes_spontaneous"]] <- data.table::fifelse(
      is_crop,
      cropland,
      other
    )
  }
  cols <- .bnfp_weed_cols(
    cols,
    sp,
    is_crop,
    f_env_weed = cols[["f_env_symbiotic"]]
  )
  f_w_reuse <- if (identical(sp$ai_threshold, nsp$ai_threshold)) {
    cols[["f_water_symbiotic"]]
  } else {
    NULL
  }
  cols <- .bnfp_nonsymbiotic_cols(cols, nsp, soil, f_water_reuse = f_w_reuse)
  cols[["fert_type"]] <- rep("BNF", n)
  cols[["bnf_t"]] <- cols[["crop_bnf_t"]] +
    cols[["weed_bnf_t"]] +
    cols[["nonsymbiotic_bnf_t"]]
  tibble::new_tibble(cols, nrow = n)
}

.bnfp_summarize_dt <- function(x, groups) {
  n_row <- nrow(x)
  nms <- names(x)
  ndfa_v <- if ("ndfa_adj" %in% nms) x[["ndfa_adj"]] else rep(NA_real_, n_row)
  fsym_v <- if ("f_env_symbiotic" %in% nms) {
    x[["f_env_symbiotic"]]
  } else {
    rep(NA_real_, n_row)
  }
  fns_v <- if ("f_env_nonsymbiotic" %in% nms) {
    x[["f_env_nonsymbiotic"]]
  } else {
    rep(NA_real_, n_row)
  }
  leg_v <- if ("legume_category" %in% nms) {
    as.character(x[["legume_category"]])
  } else if ("name_bnf" %in% nms) {
    pure_legs <- whep::whep_coef_table("pure_legs")
    pure_legs[["legume_category"]][match(
      x[["name_bnf"]],
      pure_legs[["name_bnf"]]
    )]
  } else {
    rep(NA_character_, n_row)
  }

  if (n_row == 0L) {
    return(.bnfp_summarize_empty(x, groups))
  }

  lc_levels <- unique(leg_v[!is.na(leg_v)])
  lc_int <- if (length(lc_levels) == 0L) {
    rep(0L, n_row)
  } else {
    data.table::fcoalesce(match(leg_v, lc_levels), 0L)
  }

  if (length(groups) == 0L) {
    lc_min <- min(lc_int)
    lc_max <- max(lc_int)
    lc_out <- if (lc_min == lc_max && lc_min > 0L) {
      lc_levels[[lc_min]]
    } else {
      NA_character_
    }
    tot_crop <- sum(x[["crop_bnf_t"]], na.rm = TRUE)
    tot_weed <- sum(x[["weed_bnf_t"]], na.rm = TRUE)
    tot_ns <- sum(x[["nonsymbiotic_bnf_t"]], na.rm = TRUE)
    tot_bnf <- sum(x[["bnf_t"]], na.rm = TRUE)
    return(tibble::tibble(
      n = as.integer(n_row),
      legume_category = lc_out,
      total_crop_bnf_t = tot_crop,
      total_weed_bnf_t = tot_weed,
      total_nonsymbiotic_bnf_t = tot_ns,
      total_bnf_t = tot_bnf,
      mean_ndfa_adj = .mean_or_na(ndfa_v),
      mean_f_env_symbiotic = .mean_or_na(fsym_v),
      mean_f_env_nonsymbiotic = .mean_or_na(fns_v),
      pct_crop_bnf = if (tot_bnf > 0) 100 * tot_crop / tot_bnf else NA_real_,
      pct_weed_bnf = if (tot_bnf > 0) 100 * tot_weed / tot_bnf else NA_real_,
      pct_nonsymbiotic_bnf = if (tot_bnf > 0) {
        100 * tot_ns / tot_bnf
      } else {
        NA_real_
      }
    ))
  }

  g_names <- paste0(".bnfp_g", seq_along(groups))
  dt_list <- stats::setNames(lapply(groups, function(g) x[[g]]), g_names)
  dt_list[["legume_category"]] <- lc_int
  dt_list[["crop_bnf_t"]] <- x[["crop_bnf_t"]]
  dt_list[["weed_bnf_t"]] <- x[["weed_bnf_t"]]
  dt_list[["nonsymbiotic_bnf_t"]] <- x[["nonsymbiotic_bnf_t"]]
  dt_list[["bnf_t"]] <- x[["bnf_t"]]
  dt_list[["ndfa_adj"]] <- ndfa_v
  dt_list[["f_env_symbiotic"]] <- fsym_v
  dt_list[["f_env_nonsymbiotic"]] <- fns_v
  dt <- data.table::setDT(dt_list)

  agg <- dt[,
    list(
      n = .N,
      lc_min = min(legume_category),
      lc_max = max(legume_category),
      total_crop_bnf_t = sum(crop_bnf_t, na.rm = TRUE),
      total_weed_bnf_t = sum(weed_bnf_t, na.rm = TRUE),
      total_nonsymbiotic_bnf_t = sum(nonsymbiotic_bnf_t, na.rm = TRUE),
      total_bnf_t = sum(bnf_t, na.rm = TRUE),
      mean_ndfa_adj = mean(ndfa_adj, na.rm = TRUE),
      mean_f_env_symbiotic = mean(f_env_symbiotic, na.rm = TRUE),
      mean_f_env_nonsymbiotic = mean(f_env_nonsymbiotic, na.rm = TRUE)
    ),
    keyby = g_names
  ]

  has_na_key <- any(vapply(g_names, function(g) anyNA(agg[[g]]), logical(1L)))
  if (has_na_key) {
    data.table::setorderv(agg, g_names, na.last = TRUE)
  }

  n_grp <- nrow(agg)
  lc_min <- agg[["lc_min"]]
  lc_max <- agg[["lc_max"]]
  lc_out <- rep(NA_character_, n_grp)
  if (length(lc_levels) > 0L) {
    uniq_hit <- which(lc_min == lc_max & lc_min > 0L)
    if (length(uniq_hit) > 0L) {
      lc_out[uniq_hit] <- lc_levels[lc_min[uniq_hit]]
    }
  }

  mean_ndfa <- agg[["mean_ndfa_adj"]]
  mean_ndfa[is.nan(mean_ndfa)] <- NA_real_
  mean_fsym <- agg[["mean_f_env_symbiotic"]]
  mean_fsym[is.nan(mean_fsym)] <- NA_real_
  mean_fns <- agg[["mean_f_env_nonsymbiotic"]]
  mean_fns[is.nan(mean_fns)] <- NA_real_

  tot_crop <- agg[["total_crop_bnf_t"]]
  tot_weed <- agg[["total_weed_bnf_t"]]
  tot_ns <- agg[["total_nonsymbiotic_bnf_t"]]
  tot_bnf <- agg[["total_bnf_t"]]
  pos_tot <- tot_bnf > 0

  out_list <- stats::setNames(lapply(g_names, function(g) agg[[g]]), groups)
  out_list[["n"]] <- agg[["n"]]
  out_list[["legume_category"]] <- lc_out
  out_list[["total_crop_bnf_t"]] <- tot_crop
  out_list[["total_weed_bnf_t"]] <- tot_weed
  out_list[["total_nonsymbiotic_bnf_t"]] <- tot_ns
  out_list[["total_bnf_t"]] <- tot_bnf
  out_list[["mean_ndfa_adj"]] <- mean_ndfa
  out_list[["mean_f_env_symbiotic"]] <- mean_fsym
  out_list[["mean_f_env_nonsymbiotic"]] <- mean_fns
  out_list[["pct_crop_bnf"]] <- data.table::fifelse(
    pos_tot,
    100 * tot_crop / tot_bnf,
    NA_real_
  )
  out_list[["pct_weed_bnf"]] <- data.table::fifelse(
    pos_tot,
    100 * tot_weed / tot_bnf,
    NA_real_
  )
  out_list[["pct_nonsymbiotic_bnf"]] <- data.table::fifelse(
    pos_tot,
    100 * tot_ns / tot_bnf,
    NA_real_
  )
  tibble::new_tibble(out_list, nrow = n_grp)
}

.bnfp_summarize_empty <- function(x, groups) {
  if (length(groups) == 0L) {
    return(tibble::tibble(
      n = 0L,
      legume_category = NA_character_,
      total_crop_bnf_t = 0,
      total_weed_bnf_t = 0,
      total_nonsymbiotic_bnf_t = 0,
      total_bnf_t = 0,
      mean_ndfa_adj = NA_real_,
      mean_f_env_symbiotic = NA_real_,
      mean_f_env_nonsymbiotic = NA_real_,
      pct_crop_bnf = NA_real_,
      pct_weed_bnf = NA_real_,
      pct_nonsymbiotic_bnf = NA_real_
    ))
  }
  out_list <- stats::setNames(lapply(groups, function(g) x[[g]][0L]), groups)
  out_list[["n"]] <- integer(0L)
  out_list[["legume_category"]] <- character(0L)
  out_list[["total_crop_bnf_t"]] <- numeric(0L)
  out_list[["total_weed_bnf_t"]] <- numeric(0L)
  out_list[["total_nonsymbiotic_bnf_t"]] <- numeric(0L)
  out_list[["total_bnf_t"]] <- numeric(0L)
  out_list[["mean_ndfa_adj"]] <- numeric(0L)
  out_list[["mean_f_env_symbiotic"]] <- numeric(0L)
  out_list[["mean_f_env_nonsymbiotic"]] <- numeric(0L)
  out_list[["pct_crop_bnf"]] <- numeric(0L)
  out_list[["pct_weed_bnf"]] <- numeric(0L)
  out_list[["pct_nonsymbiotic_bnf"]] <- numeric(0L)
  tibble::new_tibble(out_list, nrow = 0L)
}

.bnf_nonsymbiotic_params <- function(p) {
  utils::modifyList(
    list(
      nsbnf_default_kg_ha = 5,
      k_n_synth = 0.005,
      k_n_org = 0.0025,
      t_opt = 22,
      t_sigma = 14,
      ai_threshold = 0.45
    ),
    p
  )
}

.bnf_soil_params <- function(p) {
  utils::modifyList(
    list(
      k_som = 2.0,
      som_ref = 2.5,
      ph_opt = 6.8,
      ph_sigma = 1.5,
      k_clay = 20,
      clay_ref = 25
    ),
    p
  )
}

.bnf_ensure_base_rate <- function(x) {
  if ("nonsymbiotic_base_kg_ha" %in% names(x)) {
    return(x)
  }
  if ("item_prod_code" %in% names(x)) {
    return(.bnf_join_params(x))
  }
  n <- nrow(x)
  cols <- as.list(x)
  cols[["nonsymbiotic_base_kg_ha"]] <- rep(NA_real_, n)
  tibble::new_tibble(cols, nrow = n)
}

.bnfp_nonsymbiotic_cols <- function(cols, ns, soil, f_water_reuse = NULL) {
  base_rate <- data.table::fcoalesce(
    as.double(cols[["nonsymbiotic_base_kg_ha"]]),
    as.double(ns$nsbnf_default_kg_ha)
  )
  f_n <- .bnf_f_n_nonsymbiotic(
    cols[["n_synth_kg_ha"]],
    cols[["n_org_kg_ha"]],
    ns$k_n_synth,
    ns$k_n_org
  )
  f_t <- .bnfp_temp_factor(cols[["temp_c"]], ns$t_opt, ns$t_sigma)
  f_w <- if (!is.null(f_water_reuse)) {
    f_water_reuse
  } else {
    .bnfp_water_factor(
      cols[["water_input_mm"]],
      cols[["pet_mm"]],
      ns$ai_threshold
    )
  }
  f_som <- .bnfp_optional_factor(
    cols[["som_pct"]],
    function(v) .bnf_f_som(v, soil$k_som, soil$som_ref)
  )
  f_ph <- .bnfp_optional_factor(
    cols[["soil_ph"]],
    function(v) .bnf_f_ph(v, soil$ph_opt, soil$ph_sigma)
  )
  f_clay <- .bnfp_optional_factor(
    cols[["clay_pct"]],
    function(v) .bnf_f_clay(v, soil$k_clay, soil$clay_ref)
  )
  f_env <- (f_n * f_t * f_w * f_som * f_ph * f_clay)^(2 / 6)

  cols[["nonsymbiotic_base_kg_ha"]] <- base_rate
  cols[["f_nitrogen_nonsymbiotic"]] <- f_n
  cols[["f_temperature_nonsymbiotic"]] <- f_t
  cols[["f_water_nonsymbiotic"]] <- f_w
  cols[["f_som_nonsymbiotic"]] <- f_som
  cols[["f_ph_nonsymbiotic"]] <- f_ph
  cols[["f_clay_nonsymbiotic"]] <- f_clay
  cols[["f_env_nonsymbiotic"]] <- f_env
  cols[["nonsymbiotic_bnf_t"]] <- base_rate * f_env * cols[["area_ha"]] / 1000
  cols
}

.bnf_nonsymbiotic_estimates <- function(x, ns, soil) {
  n <- nrow(x)
  cols <- .bnfp_nonsymbiotic_cols(as.list(x), ns, soil)
  tibble::new_tibble(cols, nrow = n)
}

# Recognize plain cropland and SOC crop groups; missing land use is not crop.
.bnf_is_cropland <- function(land_use) {
  if (length(land_use) == 0L) {
    return(logical(0L))
  }
  u <- unique(land_use)
  hit <- .soc_is_cropland(u) & !is.na(u)
  hit[match(land_use, u)]
}

.bnf_weed_spont_legumes <- function(x) {
  if ("legumes_spontaneous" %in% names(x)) {
    return(x)
  }
  legs <- whep::whep_coef_table("legs_spontweeds")
  cropland <- legs$legumes_spontaneous[legs$land_use == "Cropland"]
  other <- legs$legumes_spontaneous[legs$land_use == "Other"]
  n <- nrow(x)
  cols <- as.list(x)
  cols[["legumes_spontaneous"]] <- data.table::fifelse(
    .bnf_is_cropland(cols[["land_use"]]),
    cropland,
    other
  )
  tibble::new_tibble(cols, nrow = n)
}

.bnfp_weed_cols <- function(cols, p, is_crop, f_env_weed = NULL) {
  bnf <- whep::whep_coef_table("bnf")
  weed_ndfa_ref <- bnf[["ndfa"]][bnf[["name_bnf"]] == "Weeds"]
  n <- length(cols[["weed_npp_n_t"]])
  if (is.null(f_env_weed)) {
    f_n <- .bnf_f_n_symbiotic(
      cols[["n_synth_kg_ha"]],
      cols[["n_org_kg_ha"]],
      p$k_n_synth,
      p$k_n_org
    )
    f_t <- .bnfp_temp_factor(cols[["temp_c"]], p$t_opt, p$t_sigma)
    f_w <- .bnfp_water_factor(
      cols[["water_input_mm"]],
      cols[["pet_mm"]],
      p$ai_threshold
    )
    f_env_weed <- (f_n * f_t * f_w)^(2 / 3)
  }
  weed_ndfa <- .bnfp_min_cap(weed_ndfa_ref * f_env_weed, weed_ndfa_ref)
  leg_seeded <- data.table::fcoalesce(as.double(cols[["legumes_seeded"]]), 0)
  cover_share <- data.table::fifelse(
    is_crop,
    as.double(cols[["seeded_cover_crop_share"]]),
    0
  )
  weed_leg_share <- (cols[["legumes_spontaneous"]] * (1 - cover_share)) +
    (leg_seeded * cover_share)
  weed_bnf_t <- data.table::fcoalesce(
    cols[["weed_npp_n_t"]] * weed_ndfa * weed_leg_share,
    0
  )

  cols[["f_env_weed"]] <- f_env_weed
  cols[["weed_ndfa_ref"]] <- rep(weed_ndfa_ref, n)
  cols[["weed_ndfa"]] <- weed_ndfa
  cols[["legumes_seeded"]] <- leg_seeded
  cols[["seeded_cover_crop_share"]] <- cover_share
  cols[["weed_leg_share"]] <- weed_leg_share
  cols[["weed_bnf_t"]] <- weed_bnf_t
  cols
}

.bnf_weed_estimates <- function(x, p) {
  n <- nrow(x)
  cols <- as.list(x)
  is_crop <- .bnf_is_cropland(cols[["land_use"]])
  cols <- .bnfp_weed_cols(cols, p, is_crop)
  tibble::new_tibble(cols, nrow = n)
}

.bnf_crop_estimates <- function(x) {
  n <- nrow(x)
  cols <- as.list(x)
  ndfa_adj <- cols[["ndfa_adj"]]
  leg_share <- cols[["leguminous_share"]]
  crop_npp <- cols[["crop_npp_n_t"]]
  prod_n <- cols[["product_n_t"]]
  nhi <- cols[["n_harvest_index"]]
  bgr <- cols[["below_ground_n_ratio"]]

  has_ndfa <- !is.na(ndfa_adj)
  crop_bnf <- data.table::fifelse(has_ndfa, crop_npp * ndfa_adj * leg_share, 0)
  ok_ang <- has_ndfa & !is.na(nhi) & nhi > 0
  crop_bnf_ang <- data.table::fifelse(
    ok_ang,
    prod_n * leg_share * ndfa_adj * bgr / nhi,
    0
  )
  pos_prod <- prod_n > 0
  ratio_npp <- data.table::fifelse(
    pos_prod,
    crop_bnf / prod_n,
    NA_real_,
    na = NA_real_
  )
  ratio_ang <- data.table::fifelse(
    pos_prod,
    crop_bnf_ang / prod_n,
    NA_real_,
    na = NA_real_
  )

  cols[["crop_bnf_t"]] <- crop_bnf
  cols[["crop_bnf_anglade_t"]] <- crop_bnf_ang
  cols[["bnf_product_ratio_npp"]] <- ratio_npp
  cols[["bnf_product_ratio_anglade"]] <- ratio_ang
  tibble::new_tibble(cols, nrow = n)
}

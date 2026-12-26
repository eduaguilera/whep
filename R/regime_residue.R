# Residue and root of each rainfed/irrigated part of a cell-crop, re-evaluated
# from the package's own residue and root model (issue #1233). Shared by the
# carbon chain (`.ci_part_factors()`) and the nitrogen chain
# (`.nb_item_part_factors()`).
#
# A crop's residue and root dry matter come from calculate_crop_residues() and
# calculate_crop_roots() at its mean yield. Its rainfed and irrigated parts
# yield differently (the bounded ratio of split_regime_yield()), so each
# part's residue and root are those two functions evaluated again, on one
# hectare, at the part's own fresh yield and in the part's water regime. The
# regime switches the model's irrigation terms on for the irrigated part: the
# residue terms times `residue_ratio_factor` scaled by the crop group's
# `irr_residue_sensitivity`, and the root:shoot ratio times `rs_ratio_factor`
# for every crop but paddy rice (`irrigation_adj`, `irr_residue_crop_adj`;
# whep#1536). Each part then carries its
# crop's residue (root) per hectare times
#   model(part yield, part regime) / model(mean yield, no regime),
# the denominator being the evaluation the crop's own residue and root come
# from. Where the crop's per-hectare residue and root are the model's at its
# mean yield -- both default chains, which compute them from the national
# production and harvested area -- the part's are the model's at its own
# yield; a caller-supplied density is scaled by the same model response.
#
# The residue is affine in yield (the IPCC slope-intercept term, for a
# non-cereal averaged with the residue:product ratio term) and so is the
# root (root:shoot times the above-ground biomass, averaged with a reference
# below-ground biomass per hectare). With the irrigation terms neutral and
# the root cap not binding, the parts therefore sum to the crop:
# A_r f(Y_r) + A_i f(Y_i) = A f(Y)
# because A_r Y_r + A_i Y_i = A Y. The positive intercepts give an
# above-mean hectare less than its yield share. With the irrigation terms on,
# residue and root fall on irrigated land, so a crop's total is not kept.
#
# Carbon and nitrogen are fixed fractions of residue and root dry matter
# (calculate_npp_carbon_nitrogen(), `bio_coefs`), and the residue destinies
# are yield-independent fractions of the residue (calculate_residue_
# destinies()), so the soil-returned, fed, bedding and burnt residue and the
# root, in carbon and in nitrogen, all scale by the part's two factors.

# The residue and root factors of each part. `parts` has `item_prod_code`,
# `polity_code`, `year`, `yield_mean` and `yield_part` (fresh t/ha, in the
# units of the production the crop's residue was computed from) and
# `water_regime` (`"rainfed"` or `"irrigated"`). Returns `residue_factor` and
# `root_factor`, one row per row of `parts`, in its order. A factor is 1 where
# the model gives the crop no residue (root) at its mean yield: there is
# nothing to scale, and the crop's own density is then zero on the default
# chains.
.rr_part_factors <- function(
  parts,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  .rr_check_model_labels()
  base <- .rr_model_rows(parts)
  if (nrow(base) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        residue_factor = double(0L),
        root_factor = double(0L)
      ),
      parts
    ))
  }
  mean <- .rr_model_at(
    base,
    "yield_mean",
    with_regime = FALSE,
    residue_anchor = residue_anchor
  )
  part <- .rr_model_at(
    base,
    "yield_part",
    with_regime = TRUE,
    residue_anchor = residue_anchor
  )
  out <- tibble::tibble(
    residue_factor = .rr_ratio(part$residue_dm_t, mean$residue_dm_t),
    root_factor = .rr_ratio(part$root_dm_t, mean$root_dm_t)
  )
  whep_carry_access(out, parts)
}

.rr_as_tibble <- function(df, arg) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_regime_schema"
    )
  }
  if (anyDuplicated(names(df)) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} must not have duplicate column names.",
      class = "whep_regime_schema"
    )
  }
  out <- tibble::new_tibble(.subset(df, seq_along(df)), nrow = nrow(df))
  whep_carry_access(out, df)
}

.rr_assert_yield_vec <- function(vals, col) {
  ok <- is.numeric(vals) &&
    is.null(dim(vals)) &&
    !anyNA(vals) &&
    all(is.finite(vals)) &&
    all(vals >= 0)
  if (!ok) {
    cli::cli_abort(
      "A regime part reached the residue model with an invalid {.field {col}}.",
      class = "whep_regime_part_yield"
    )
  }
  as.double(vals)
}

.rr_assert_item_vec <- function(vals) {
  ok <- is.null(dim(vals)) &&
    (is.character(vals) || is.numeric(vals) || is.factor(vals))
  if (!ok) {
    cli::cli_abort(
      "{.field item_prod_code} must be a character or numeric vector.",
      class = "whep_regime_schema"
    )
  }
  chr <- as.character(vals)
  if (anyNA(vals) || any(!nzchar(trimws(chr)))) {
    cli::cli_abort(
      "{.field item_prod_code} must not contain missing or blank values.",
      class = "whep_regime_schema"
    )
  }
  chr
}

.rr_assert_year_vec <- function(vals) {
  ok <- is.numeric(vals) &&
    is.null(dim(vals)) &&
    !anyNA(vals) &&
    all(is.finite(vals)) &&
    all(vals == floor(vals)) &&
    all(abs(vals) <= .Machine$integer.max)
  if (!ok) {
    cli::cli_abort(
      "{.field year} must contain non-NA 32-bit integers.",
      class = "whep_regime_schema"
    )
  }
  as.integer(vals)
}

.rr_check_num_vec <- function(vals, arg) {
  if (is.logical(vals) && is.null(dim(vals)) && all(is.na(vals))) {
    return(as.double(vals))
  }
  if (!is.numeric(vals) || !is.null(dim(vals))) {
    cli::cli_abort(
      "{.arg {arg}} must be a numeric vector.",
      class = "whep_regime_schema"
    )
  }
  if (any(is.infinite(vals) | is.nan(vals))) {
    cli::cli_abort(
      "{.arg {arg}} must not contain {.val Inf}, {.val -Inf}, or {.val NaN}.",
      class = "whep_regime_schema"
    )
  }
  as.double(vals)
}

# The model's covariates for each part: the item as the coefficient tables
# key it, the year and the polity's HANPP region for the modern-variety term
# (the crop-NPP chain attaches the same region, .sci_crop_regions()), and
# the part's regime in the model's vocabulary.
.rr_model_rows <- function(parts) {
  tbl <- .rr_as_tibble(parts, "parts")
  req <- c("item_prod_code", "year", "yield_mean", "yield_part", "water_regime")
  missing <- setdiff(req, names(tbl))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing))}{.arg parts} is missing required \\
       column{?s}: {.field {missing}}.",
      class = "whep_regime_schema"
    )
  }
  # The model books a missing production as zero, which would hand a part
  # the residue intercept of a zero yield: a part reaches here only with
  # both yields known, finite, and non-negative.
  item_code <- .rr_assert_item_vec(tbl[["item_prod_code"]])
  yield_mean <- .rr_assert_yield_vec(tbl[["yield_mean"]], "yield_mean")
  yield_part <- .rr_assert_yield_vec(tbl[["yield_part"]], "yield_part")
  year <- .rr_assert_year_vec(tbl[["year"]])
  water_regime <- .rr_model_regime(tbl[["water_regime"]])
  keyed <- .rr_as_tibble(.ensure_polity_key(tbl), "parts")
  out <- tibble::tibble(
    item_prod_code = item_code,
    polity_code = as.character(keyed[["polity_code"]]),
    year = year,
    yield_mean = yield_mean,
    yield_part = yield_part,
    water_regime = water_regime
  ) |>
    add_polity_region(cols = "region_hanpp", polity_col = "polity_code")
  whep_carry_access(out, parts)
}

.rr_empty_model_at <- function(with_regime) {
  cols <- list(
    item_prod_code = character(0L),
    year = integer(0L),
    region_hanpp = character(0L)
  )
  if (with_regime) {
    cols$water_regime <- character(0L)
  }
  cols$yield_t_ha <- double(0L)
  cols$residue_dm_t <- double(0L)
  cols$root_dm_t <- double(0L)
  tibble::new_tibble(cols, nrow = 0L)
}

# Residue and root dry matter on one hectare at the yield in `yield_col`,
# with the part's regime or with none (the crop's own evaluation). Each
# distinct row is evaluated once and joined back, through the soil chain's
# own `.sci_crop_npp()` (cereals and the IPCC-lined non-cereals on the CBS's
# residue methods, rice on a paddy basis, plus opt-in `residue_anchor` for
# sugar cane and oil palm; whep#1519, whep#1609, whep#1653), so the
# denominator is the evaluation the crop's own residue and root come from.
.rr_model_at <- function(
  base,
  yield_col,
  with_regime,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  tbl <- .rr_as_tibble(base, "base")
  if (!rlang::is_bool(with_regime)) {
    cli::cli_abort(
      "{.arg with_regime} must be {.code TRUE} or {.code FALSE}.",
      class = "whep_regime_schema"
    )
  }
  if (!rlang::is_string(yield_col) || !nzchar(yield_col)) {
    cli::cli_abort(
      "{.arg yield_col} must be a single column name.",
      class = "whep_regime_schema"
    )
  }
  covariates <- c("item_prod_code", "year", "region_hanpp")
  if (with_regime) {
    covariates <- c(covariates, "water_regime")
  }
  missing <- setdiff(c(covariates, yield_col), names(tbl))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing))}{.arg base} is missing required \\
       column{?s}: {.field {missing}}.",
      class = "whep_regime_schema"
    )
  }
  item_vals <- .rr_assert_item_vec(tbl[["item_prod_code"]])
  yield_vals <- .rr_assert_yield_vec(tbl[[yield_col]], yield_col)
  year_vals <- .rr_assert_year_vec(tbl[["year"]])
  if (nrow(tbl) == 0L) {
    return(whep_carry_access(.rr_empty_model_at(with_regime), base))
  }

  rows_list <- list(
    item_prod_code = item_vals,
    year = year_vals,
    region_hanpp = as.character(tbl[["region_hanpp"]])
  )
  if (with_regime) {
    rows_list$water_regime <- as.character(tbl[["water_regime"]])
  }
  rows_list$yield_t_ha <- yield_vals
  join_cols <- names(rows_list)

  old_nr <- data.table::getNumericRounding()
  if (!identical(old_nr, 0L)) {
    data.table::setNumericRounding(0L)
    on.exit(data.table::setNumericRounding(old_nr), add = TRUE)
  }
  rows_dt <- data.table::as.data.table(rows_list)
  distinct_dt <- unique(rows_dt)
  data.table::set(
    distinct_dt,
    j = ".rr_key",
    value = seq_len(nrow(distinct_dt))
  )
  key_map <- distinct_dt[rows_dt, on = join_cols][[".rr_key"]]
  data.table::set(
    distinct_dt,
    j = "production_t",
    value = distinct_dt[["yield_t_ha"]]
  )
  data.table::set(distinct_dt, j = "area_ha", value = rep(1, nrow(distinct_dt)))
  distinct_tbl <- tibble::new_tibble(
    .subset(distinct_dt, seq_along(distinct_dt)),
    nrow = nrow(distinct_dt)
  )
  evaluated <- .sci_crop_npp(distinct_tbl, residue_anchor = residue_anchor)
  pos <- match(key_map, evaluated[[".rr_key"]])
  out_cols <- c(
    rows_list,
    list(
      residue_dm_t = as.double(evaluated[["residue_dm_t"]][pos]),
      root_dm_t = as.double(evaluated[["root_dm_t"]][pos])
    )
  )
  out <- tibble::new_tibble(out_cols, nrow = nrow(tbl))
  whep_carry_access(out, base)
}

.rr_ratio <- function(part, mean) {
  part <- .rr_check_num_vec(part, "part")
  mean <- .rr_check_num_vec(mean, "mean")
  args <- vctrs::vec_recycle_common(part = part, mean = mean)
  dplyr::if_else(!is.na(args$mean) & args$mean > 0, args$part / args$mean, 1)
}

# The split labels its parts "rainfed" and "irrigated"; the model's
# irrigation table keys `water_regime` on "Rainfed" and "Irrigated". Mapped
# explicitly, so any other label aborts rather than joining nothing.
.rr_model_regime <- function(water_regime) {
  if (is.factor(water_regime)) {
    water_regime <- as.character(water_regime)
  }
  if (!is.character(water_regime) || !is.null(dim(water_regime))) {
    cli::cli_abort(
      "{.arg water_regime} must be a character vector of {.val rainfed} or \\
       {.val irrigated}.",
      class = "whep_regime_label"
    )
  }
  labels <- c(rainfed = "Rainfed", irrigated = "Irrigated")
  out <- unname(labels[water_regime])
  unknown <- unique(water_regime[is.na(out)])
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown regime part label{?s} {.val {unknown}}.",
        i = "A part is {.val rainfed} or {.val irrigated}."
      ),
      class = "whep_regime_label"
    )
  }
  out
}

# The irrigation table must carry both labels the parts map to. A label it
# does not carry joins nothing, calculate_crop_residues() and
# calculate_crop_roots() then take a factor of 1, and the irrigated part
# silently loses its irrigation terms.
.rr_check_model_labels <- function() {
  tbl <- whep::whep_coef_table("irrigation_adj")
  if (!is.data.frame(tbl) || nrow(tbl) == 0L) {
    cli::cli_abort(
      c(
        "{.code whep_coef_table(\"irrigation_adj\")} is empty and supplies no \\
         {.field water_regime} labels.",
        i = "Expected labels {.val Rainfed} and {.val Irrigated}."
      ),
      class = "whep_absent_label"
    )
  }
  check_labels_supplied(
    tbl,
    "water_regime",
    c("Rainfed", "Irrigated"),
    details = c(
      i = "The regime split re-evaluates each part's residue and root with
           its water regime; {.code whep_coef_table(\"irrigation_adj\")} is
           where the irrigated part's residue and root:shoot factors come
           from."
    )
  )
}

# Each part's yields: split_regime_yield()'s production-keeping split,
# Y_r = Y / (1 + s (R - 1)) and Y_i = R Y_r, written on the crop's own mean
# yield Y, irrigated share s and bounded ratio R so that R = 1 returns the
# mean yield exactly.
.rr_part_yields <- function(yield_mean, irrigated_share, ratio) {
  y <- .rr_check_num_vec(yield_mean, "yield_mean")
  s <- .rr_check_num_vec(irrigated_share, "irrigated_share")
  r <- .rr_check_num_vec(ratio, "ratio")
  args <- vctrs::vec_recycle_common(
    yield_mean = y,
    irrigated_share = s,
    ratio = r
  )
  if (any(!is.na(args$yield_mean) & args$yield_mean < 0)) {
    cli::cli_abort(
      "{.arg yield_mean} must be non-negative.",
      class = "whep_regime_part_yield"
    )
  }
  if (
    any(
      !is.na(args$irrigated_share) &
        (args$irrigated_share < 0 | args$irrigated_share > 1)
    )
  ) {
    cli::cli_abort(
      "{.arg irrigated_share} must lie in [0, 1].",
      class = "whep_regime_part_yield"
    )
  }
  if (any(!is.na(args$ratio) & args$ratio <= 0)) {
    cli::cli_abort(
      "{.arg ratio} must be strictly positive.",
      class = "whep_regime_part_yield"
    )
  }
  rainfed <- args$yield_mean / (1 + args$irrigated_share * (args$ratio - 1))
  list(rainfed = rainfed, irrigated = args$ratio * rainfed)
}

# How a part's residue and root were set, in the vocabulary of
# `method_residue_regime`: re-evaluated at the part's yield, with the
# irrigation terms on an irrigated part, or the crop's own density.
.rr_residue_stamp <- function(reevaluated, irrigated) {
  if (
    !is.logical(reevaluated) || !is.null(dim(reevaluated)) || anyNA(reevaluated)
  ) {
    cli::cli_abort(
      "{.arg reevaluated} must be a non-NA logical vector.",
      class = "whep_regime_schema"
    )
  }
  if (!is.logical(irrigated) || !is.null(dim(irrigated)) || anyNA(irrigated)) {
    cli::cli_abort(
      "{.arg irrigated} must be a non-NA logical vector.",
      class = "whep_regime_schema"
    )
  }
  args <- vctrs::vec_recycle_common(
    reevaluated = reevaluated,
    irrigated = irrigated
  )
  dplyr::if_else(
    !args$reevaluated,
    "crop_density",
    dplyr::if_else(
      args$irrigated,
      "part_yield_irrigation_terms",
      "part_yield"
    )
  )
}

# The split rules under which a part's yield is known: the ratio split, and
# a crop wholly in one regime (whose part is at the mean yield).
.rr_reevaluated_rules <- function() {
  c("yield_ratio", "trivial_rainfed_only", "trivial_irrigated_only")
}

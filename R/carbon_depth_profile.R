# Multi-depth soil-organic-carbon input partitioning and topsoil-fraction
# sensitivity diagnostic (eduaguilera/whep#902). Pure additive module that
# leaves build_carbon_balance() 0-30 cm defaults unchanged (Policy 18).
#
# build_carbon_balance() models a 0-30 cm topsoil pool and routes 100% of
# total carbon inputs to that layer. LPJmL 6.1.1 soilc_layer.nc (2000-2010
# mean, depth_bnds 0-20, 20-50, 50-100, 100-200, 200-300 cm) places 44.8%
# (natural), 45.3% (grassland) and 47.0% (cropland) of 0-3 m soil carbon in
# 0-30 cm (45.1% all-cell mean), and LPJmL's c_shift weights (Schaphoff et al.
# 2018, Sect. 2.5, Eqs. 98-100) route roughly 58% of humified carbon below
# 30 cm through cryoturbation and bioturbation. All depth-split shares and
# stock ratios in this module are explicit user-supplied sensitivity parameters
# with no unverified hardcoded defaults.

#' Partition soil carbon inputs across depth horizons.
#'
#' @description
#' Split total soil carbon inputs across arbitrary user-specified soil depth
#' horizons (for example \code{"0-30 cm"}, \code{"30-100 cm"},
#' \code{"100-300 cm"}) using explicit depth shares that sum to 1 within
#' \code{tol}. Supports both a single uniform depth profile applied to every
#' row and land-class-specific profiles keyed by \code{land_use_col}. Original
#' columns are preserved intact alongside the partitioned horizon inputs so
#' exact mass conservation (\code{sum(horizon_c_input) == input_col} per input
#' row) is directly verifiable.
#'
#' All depth shares are explicit user-supplied sensitivity parameters; this
#' function imposes no hardcoded vertical routing default.
#'
#' @param c_input_tbl A data frame or tibble containing soil carbon inputs (for
#'   example output from \code{\link{build_carbon_inputs}} or
#'   \code{\link{build_carbon_balance}}).
#' @param depth_shares Explicit horizon weights summing to 1 within \code{tol}:
#'   either a named numeric vector of non-negative shares in \code{[0, 1]}
#'   applied uniformly to all rows (for example
#'   \code{c("0-30 cm" = 0.42, "30-100 cm" = 0.33, "100-300 cm" = 0.25)}), or
#'   a named list of such named numeric vectors keyed by land-use class in
#'   \code{land_use_col} (for example \code{cropland}, \code{grassland},
#'   \code{natural}). Every class present in \code{c_input_tbl} must appear in
#'   \code{names(depth_shares)}; unmatched classes abort loudly.
#' @param input_col Unquoted column name or single string naming the
#'   non-negative numeric carbon-input column in \code{c_input_tbl}. Defaults
#'   to \code{"c_input_t_ha"} (pass \code{c_input_mgc_ha_yr} for
#'   \code{\link{build_carbon_inputs}} output or \code{c_input_mgc_ha} for
#'   \code{\link{build_carbon_balance}} output; Mg C per ha equals t C per ha).
#' @param land_use_col Unquoted column name or single string naming the
#'   land-use class column in \code{c_input_tbl}. Used only when
#'   \code{depth_shares} is a land-class-specific named list. Defaults to
#'   \code{"land_use"}.
#' @param tol Non-negative numeric tolerance for checking that each horizon
#'   share profile sums to 1. Defaults to \code{1e-12}.
#' @return A tibble expanding each row of \code{c_input_tbl} across its depth
#'   horizons, preserving all input columns and adding:
#'   \itemize{
#'     \item \code{depth_horizon}: character horizon label from
#'       \code{names(depth_shares)}.
#'     \item \code{depth_share}: numeric fraction in \code{[0, 1]} assigned to
#'       that horizon.
#'     \item \code{horizon_c_input}: numeric carbon input routed to that
#'       horizon (\code{input_col * depth_share}), in the same units as
#'       \code{input_col}.
#'     \item \code{method_depth_split}: provenance stamp, either
#'       \code{"uniform_depth_shares"} or \code{"class_depth_shares"}.
#'   }
#' @source Vertical soil-carbon distribution and layer routing motivation:
#'   Jobbagy, E. G. & Jackson, R. B. (2000). The vertical distribution of soil
#'   organic carbon and its relation to climate and vegetation. *Ecological
#'   Applications*, 10(2), 423-436.
#'   \doi{10.1890/1051-0761(2000)010[0423:TVDOSO]2.0.CO;2};
#'   Schaphoff, S., von Bloh, W., Rammig, A., Thonicke, K., Biemans, H.,
#'   Forkel, M., ... Waha, K. (2018). LPJmL4 - a dynamic global vegetation
#'   model with managed land - Part 1: Model description. *Geoscientific Model
#'   Development*, 11, 1343-1375. \doi{10.5194/gmd-11-1343-2018}, Sect. 2.5
#'   and Eqs. 98-100.
#' @export
#' @examples
#' inputs <- tibble::tribble(
#'   ~land_use,   ~c_input_t_ha,
#'   "cropland",  2.5,
#'   "grassland", 4.0,
#'   "natural",   7.3
#' )
#' shares <- c("0-30 cm" = 0.42, "30-100 cm" = 0.33, "100-300 cm" = 0.25)
#' split_soc_inputs_by_depth(inputs, depth_shares = shares)
split_soc_inputs_by_depth <- function(
  c_input_tbl,
  depth_shares,
  input_col = "c_input_t_ha",
  land_use_col = "land_use",
  tol = 1e-12
) {
  .cdp_check_tbl(c_input_tbl, "c_input_tbl")
  .cdp_check_tol(tol)
  input_name <- .cdp_col_name(rlang::enquo(input_col), "input_col")
  .cdp_check_numeric_col(c_input_tbl, input_name, allow_zero = TRUE)
  .cdp_check_no_collision(
    c_input_tbl,
    c("depth_horizon", "depth_share", "horizon_c_input", "method_depth_split")
  )
  parsed <- .cdp_parse_depth_shares(depth_shares, tol)
  if (identical(parsed$mode, "uniform")) {
    return(.cdp_expand_uniform(c_input_tbl, parsed$shares, input_name))
  }
  lu_name <- .cdp_col_name(rlang::enquo(land_use_col), "land_use_col")
  .cdp_expand_by_class(c_input_tbl, parsed$shares, input_name, lu_name)
}

#' Diagnose topsoil-fraction and subsoil-depth SOC sensitivity.
#'
#' @description
#' Compare the baseline 0-30 cm soil-organic-carbon ledger of
#' \code{\link{build_carbon_balance}} (which applies 100% of total carbon input
#' to the 0-30 cm layer) against an explicit user-supplied topsoil input share
#' (\code{topsoil_input_share}) and optional 0-30 cm profile stock ratios
#' (\code{depth_stock_ratios}).
#'
#' For every row, the diagnostic reports:
#' \itemize{
#'   \item Topsoil vs. subsoil carbon input split and the baseline topsoil
#'     carbon-input over-allocation ratio (\code{1 / topsoil_input_share}).
#'   \item Steady-state equilibrium stock shift under either first-order linear
#'     decay (\code{kinetics = "first_order"}, matching
#'     \code{\link{build_carbon_balance}}'s annual march kinetics where
#'     \code{adjusted_eq_stock_mgc_ha = topsoil_input_share *
#'     baseline_eq_stock_mgc_ha}) or RothC five-pool kinetics
#'     (\code{kinetics = "rothc"}, matching \code{\link{calculate_soc_rothc}}
#'     with fixed Falloon 1998 inert organic matter).
#'   \item Multi-year transient stock trajectory shift along each time series
#'     when a year column is present.
#'   \item Unmodelled subsoil carbon pool magnitude implied by
#'     \code{depth_stock_ratios} (for example 0-30 cm share of a 0-100 cm or
#'     0-300 cm profile), plus area-integrated carbon masses in Mg C when
#'     \code{area_ha} is present.
#' }
#'
#' Neither \code{topsoil_input_share} nor \code{depth_stock_ratios} carries an
#' unverified default: both are explicit user-selectable sensitivity parameters.
#' Under \code{topsoil_input_share = 1}, adjusted stocks and steady states
#' reproduce the baseline identically with zero shift.
#'
#' @param soc_tbl A data frame or tibble of 0-30 cm baseline SOC rows, such as
#'   the output of \code{\link{build_carbon_balance}}. Must contain the stock
#'   and carbon-input columns configured in \code{options} (by default
#'   \code{stock_mgc_ha} and \code{c_input_mgc_ha}), plus either
#'   \code{mineralization_mgc_ha} or \code{decay_rate_yr} (or
#'   \code{options$decay_rate}) when \code{kinetics = "first_order"}, or
#'   \code{clay_pct} (or \code{options$clay_pct}) when
#'   \code{kinetics = "rothc"}.
#' @param topsoil_input_share Explicit user-selectable sensitivity parameter in
#'   \code{(0, 1]} giving the fraction of total carbon input entering the
#'   0-30 cm topsoil pool (the remainder \code{1 - topsoil_input_share} is
#'   routed below 30 cm). Accepts either a single numeric scalar applied to all
#'   rows or a named numeric vector keyed by land-use class in
#'   \code{options$land_use_col}. Illustrative value from LPJmL 6.1.1
#'   \code{c_shift} routing discussed in \code{eduaguilera/whep#902}: roughly
#'   \code{0.42} (~58% routed below 30 cm).
#' @param depth_stock_ratios Optional user-selectable ratio(s) in \code{(0, 1]}
#'   giving the 0-30 cm share of a deeper reference soil profile
#'   (\code{stock_0_30 / stock_profile}), used to quantify the unmodelled
#'   subsoil pool \code{stock_0_30 * (1 / r - 1)}. Accepts:
#'   \itemize{
#'     \item \code{NULL} (default): subsoil extrapolation columns are
#'       \code{NA}.
#'     \item A single unnamed numeric scalar in \code{(0, 1]} applied to all
#'       rows (for example \code{0.451} for the LPJmL 6.1.1 0-30 cm / 0-300 cm
#'       all-cell mean recorded in \code{eduaguilera/whep#902}).
#'     \item A named numeric vector in \code{(0, 1]} keyed by land-use class
#'       (for example \code{c(cropland = 0.470, grassland = 0.453,
#'       natural = 0.448)} from LPJmL 6.1.1 \code{soilc_layer.nc} in
#'       \code{eduaguilera/whep#902}).
#'     \item A data frame with columns \code{profile_depth} (character label
#'       such as \code{"0-100 cm"} or \code{"0-300 cm"}),
#'       \code{topsoil_stock_ratio} (numeric in \code{(0, 1]}), and optionally
#'       the land-use column for class-specific multi-depth comparison.
#'   }
#' @param kinetics Turnover kinetics used to evaluate the steady-state and
#'   multi-year stock shift: \code{"first_order"} (default, matching
#'   \code{\link{build_carbon_balance}}'s annual effective-rate march) or
#'   \code{"rothc"} (matching \code{\link{calculate_soc_rothc}}'s monthly
#'   five-pool kinetics). Recorded in \code{method_depth_kinetics}.
#' @param options Optional named list overriding column names, opening-stock
#'   assumption, or kinetic drivers. Recognised entries:
#'   \itemize{
#'     \item \code{init_mode}: \code{"fixed_opening"} (default, opens baseline
#'       and sensitivity trajectories at the same initial 0-30 cm stock so the
#'       transient divergence from reduced topsoil input is isolated) or
#'       \code{"scaled_equilibrium"} (scales opening active stock by
#'       \code{topsoil_input_share}, matching an equilibrium spin-up). Recorded
#'       in \code{method_depth_init}.
#'     \item \code{stock_col}, \code{input_col}, \code{mineralization_col},
#'       \code{land_use_col}, \code{year_col}: column names in \code{soc_tbl}
#'       (defaults \code{"stock_mgc_ha"}, \code{"c_input_mgc_ha"},
#'       \code{"mineralization_mgc_ha"}, \code{"land_use"}, \code{"year"}).
#'     \item \code{group_cols}: optional character vector naming the columns
#'       that define independent time series when \code{year_col} is present.
#'       When \code{NULL} (default), uses whichever of
#'       \code{c("lon", "lat", "polity_code", "area_code", land_use_col)} exist
#'       in \code{soc_tbl}. Duplicate years within a series abort loudly.
#'     \item \code{decay_rate}: optional numeric scalar in \code{(0, 1]}
#'       supplying an explicit uniform first-order annual decay rate
#'       (\code{1/yr}) under \code{kinetics = "first_order"}; takes precedence
#'       over \code{decay_rate_yr} and \code{mineralization_col / stock_col}.
#'     \item \code{clay_pct}: optional numeric scalar in \code{[0, 100]}
#'       supplying clay content for \code{kinetics = "rothc"} when
#'       \code{soc_tbl} carries no \code{clay_pct} column.
#'     \item \code{climate_modifier}: optional positive numeric scalar
#'       supplying the annual climate rate modifier for
#'       \code{kinetics = "rothc"} when \code{soc_tbl} carries no
#'       \code{climate_modifier} column (defaults to neutral \code{1} matching
#'       \code{\link{calculate_soc_rothc}}).
#'   }
#' @return A tibble preserving all columns of \code{soc_tbl} (expanded per
#'   \code{profile_depth} when \code{depth_stock_ratios} is a multi-depth data
#'   frame) plus diagnostic columns:
#'   \code{topsoil_input_share}, \code{topsoil_c_input_mgc_ha},
#'   \code{subsoil_c_input_mgc_ha}, \code{input_overallocation_ratio},
#'   \code{decay_rate_yr}, \code{baseline_eq_stock_mgc_ha},
#'   \code{adjusted_eq_stock_mgc_ha}, \code{eq_stock_shift_mgc_ha},
#'   \code{eq_stock_shift_pct}, \code{adjusted_stock_mgc_ha},
#'   \code{stock_shift_mgc_ha}, \code{stock_shift_pct},
#'   \code{profile_depth}, \code{topsoil_stock_ratio},
#'   \code{implied_profile_stock_mgc_ha}, \code{unmodelled_subsoil_mgc_ha},
#'   optional area-weighted mass columns (\code{baseline_stock_mgc},
#'   \code{adjusted_stock_mgc}, \code{stock_shift_mgc},
#'   \code{unmodelled_subsoil_mgc}) when \code{area_ha} is present, and
#'   provenance columns \code{method_depth_kinetics}, \code{method_depth_init},
#'   and \code{method_decay_rate}.
#' @source Topsoil model depth: Aguilera, E., Guzman, G. I., Alvaro-Fuentes,
#'   J., Infante-Amate, J., Garcia-Ruiz, R., Carranza-Gallego, G., Soto, D. &
#'   Gonzalez de Molina, M. (2018). A historical perspective on soil organic
#'   carbon in Mediterranean cropland (Spain, 1900-2008). *Science of the Total
#'   Environment*, 621, 634-648. \doi{10.1016/j.scitotenv.2017.11.243};
#'   RothC kinetics: Coleman, K. & Jenkinson, D. S. (1996).
#'   \doi{10.1007/978-3-642-61094-3_17} and Falloon, P. et al. (1998).
#'   \doi{10.1016/S0038-0717(97)00256-3};
#'   vertical profile distribution and LPJmL \code{c_shift} routing: Jobbagy,
#'   E. G. & Jackson, R. B. (2000).
#'   \doi{10.1890/1051-0761(2000)010[0423:TVDOSO]2.0.CO;2} and Schaphoff, S.
#'   et al. (2018). \doi{10.5194/gmd-11-1343-2018}, Sect. 2.5 and Eqs. 98-100.
#' @export
#' @examples
#' bal <- build_carbon_balance(example = TRUE)
#' diagnose_soc_depth_profile(
#'   bal,
#'   topsoil_input_share = 0.42,
#'   depth_stock_ratios = c(Cropland = 0.470, NonCropland = 0.451)
#' )
diagnose_soc_depth_profile <- function(
  soc_tbl,
  topsoil_input_share,
  depth_stock_ratios = NULL,
  kinetics = c("first_order", "rothc"),
  options = list()
) {
  .cdp_check_tbl(soc_tbl, "soc_tbl")
  kinetics <- rlang::arg_match(kinetics)
  opts <- .cdp_resolve_options(options)
  .cdp_check_numeric_col(soc_tbl, opts$stock_col, allow_zero = TRUE)
  .cdp_check_numeric_col(soc_tbl, opts$input_col, allow_zero = TRUE)
  if (rlang::has_name(soc_tbl, "area_ha")) {
    .cdp_check_numeric_col(soc_tbl, "area_ha", allow_zero = TRUE)
  }
  share_vec <- .cdp_parse_topsoil_share(
    topsoil_input_share,
    soc_tbl,
    opts$land_use_col
  )
  ratio_spec <- .cdp_parse_stock_ratios(
    depth_stock_ratios,
    soc_tbl,
    opts$land_use_col
  )
  drv <- .cdp_resolve_kinetics_drivers(soc_tbl, kinetics, opts)
  if (nrow(soc_tbl) == 0L) {
    return(whep_carry_access(
      .cdp_empty_diagnosis(soc_tbl),
      soc_tbl,
      depth_stock_ratios
    ))
  }
  groups <- .cdp_series_groups(soc_tbl, opts)
  stock_base <- as.numeric(soc_tbl[[opts$stock_col]])
  c_in <- as.numeric(soc_tbl[[opts$input_col]])
  kin <- .cdp_run_kinetics(
    kinetics,
    stock_base,
    c_in,
    share_vec,
    drv,
    groups,
    opts
  )
  out <- .cdp_assemble_diagnosis(
    soc_tbl,
    stock_base,
    c_in,
    share_vec,
    kin,
    kinetics,
    opts,
    drv$method
  )
  out <- .cdp_attach_subsoil(out, stock_base, ratio_spec)
  out <- .cdp_attach_area_mass(out, opts)
  whep_carry_access(out, soc_tbl, depth_stock_ratios)
}

# -- Input and column validators ----------------------------------------------

.cdp_check_tbl <- function(tbl, arg_name) {
  if (!is.data.frame(tbl)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame or tibble, not {.cls {class(tbl)}}.",
      class = "whep_cdp_bad_input"
    )
  }
  invisible(tbl)
}

.cdp_check_tol <- function(tol) {
  ok <- is.numeric(tol) &&
    length(tol) == 1L &&
    is.finite(tol) &&
    tol >= 0 &&
    tol < 1
  if (!ok) {
    cli::cli_abort(
      "{.arg tol} must be a single finite number in [0, 1).",
      class = "whep_cdp_bad_tol"
    )
  }
  invisible(tol)
}

.cdp_col_name <- function(quo, arg_name) {
  expr <- rlang::quo_get_expr(quo)
  if (rlang::is_symbol(expr)) {
    return(rlang::as_string(expr))
  }
  val <- tryCatch(
    rlang::eval_tidy(quo),
    error = function(cnd) NULL
  )
  ok <- is.character(val) &&
    length(val) == 1L &&
    !is.na(val) &&
    nzchar(val)
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a single column name (unquoted symbol or non-empty string).",
      class = "whep_cdp_bad_column"
    )
  }
  val
}

.cdp_check_has_col <- function(tbl, col_name, arg_name) {
  if (!rlang::has_name(tbl, col_name)) {
    cli::cli_abort(
      "Column {.field {col_name}} (from {.arg {arg_name}}) is missing from the input table.",
      class = "whep_cdp_missing_column"
    )
  }
  invisible(col_name)
}

.cdp_check_numeric_col <- function(tbl, col_name, allow_zero = TRUE) {
  .cdp_check_has_col(tbl, col_name, col_name)
  vals <- tbl[[col_name]]
  if (!is.numeric(vals)) {
    cli::cli_abort(
      "Column {.field {col_name}} must be numeric, not {.cls {class(vals)}}.",
      class = "whep_cdp_bad_input_values"
    )
  }
  if (length(vals) == 0L) {
    return(invisible(vals))
  }
  if (any(!is.finite(vals))) {
    n_bad <- sum(!is.finite(vals))
    cli::cli_abort(
      "Column {.field {col_name}} contains {cli::qty(n_bad)}{n_bad} non-finite or missing value{?s}.",
      class = "whep_cdp_bad_input_values"
    )
  }
  bad_sign <- if (allow_zero) vals < 0 else vals <= 0
  if (any(bad_sign)) {
    bound <- if (allow_zero) ">= 0" else "> 0"
    n_bad <- sum(bad_sign)
    cli::cli_abort(
      "Column {.field {col_name}} must be {bound}; found {cli::qty(n_bad)}{n_bad} out-of-range value{?s}.",
      class = "whep_cdp_bad_input_values"
    )
  }
  invisible(vals)
}

.cdp_check_no_collision <- function(tbl, reserved) {
  hit <- intersect(reserved, names(tbl))
  if (length(hit) > 0L) {
    cli::cli_abort(
      "Input table already contains reserved output column{?s}: {.field {hit}}.",
      class = "whep_cdp_col_collision"
    )
  }
  invisible(NULL)
}

.cdp_check_class_coverage <- function(lu_vals, available, lu_name, source_arg) {
  if (length(lu_vals) == 0L) {
    return(invisible(NULL))
  }
  if (any(is.na(lu_vals))) {
    n_na <- sum(is.na(lu_vals))
    cli::cli_abort(
      "Column {.field {lu_name}} contains {cli::qty(n_na)}{n_na} missing land-use value{?s}.",
      class = "whep_cdp_unmatched_land_use"
    )
  }
  present <- unique(as.character(lu_vals))
  missing_cls <- setdiff(present, available)
  if (length(missing_cls) > 0L) {
    n_miss <- length(missing_cls)
    cli::cli_abort(
      c(
        "Unmatched land-use {cli::qty(n_miss)}class{?es} in {.field {lu_name}}: {.val {missing_cls}}.",
        i = "Supplied profiles in {.arg {source_arg}}: {.val {available}}."
      ),
      class = "whep_cdp_unmatched_land_use"
    )
  }
  invisible(NULL)
}

# -- Depth-share parsing and expansion ----------------------------------------

.cdp_parse_depth_shares <- function(depth_shares, tol) {
  if (is.numeric(depth_shares)) {
    vec <- .cdp_validate_share_vec(depth_shares, tol, label = "depth_shares")
    return(list(mode = "uniform", shares = vec))
  }
  if (is.list(depth_shares) && !is.data.frame(depth_shares)) {
    cls_names <- names(depth_shares)
    ok_names <- length(depth_shares) > 0L &&
      !is.null(cls_names) &&
      all(!is.na(cls_names) & nzchar(cls_names)) &&
      !anyDuplicated(cls_names)
    if (!ok_names) {
      cli::cli_abort(
        "Class-specific {.arg depth_shares} must be a non-empty list with unique non-empty land-use names.",
        class = "whep_cdp_bad_depth_shares"
      )
    }
    validated <- stats::setNames(
      purrr::imap(
        depth_shares,
        \(v, nm) .cdp_validate_share_vec(v, tol, label = nm)
      ),
      cls_names
    )
    return(list(mode = "by_class", shares = validated))
  }
  cli::cli_abort(
    "{.arg depth_shares} must be a named numeric vector or a named list of named numeric vectors.",
    class = "whep_cdp_bad_depth_shares"
  )
}

.cdp_validate_share_vec <- function(vec, tol, label) {
  if (!is.numeric(vec) || length(vec) == 0L) {
    cli::cli_abort(
      "Depth share profile {.val {label}} must be a non-empty named numeric vector.",
      class = "whep_cdp_bad_depth_shares"
    )
  }
  nms <- names(vec)
  ok_names <- !is.null(nms) &&
    all(!is.na(nms) & nzchar(nms)) &&
    !anyDuplicated(nms)
  if (!ok_names) {
    cli::cli_abort(
      "Depth share profile {.val {label}} must carry unique non-empty horizon names.",
      class = "whep_cdp_bad_depth_shares"
    )
  }
  if (any(!is.finite(vec)) || any(vec < 0) || any(vec > 1)) {
    cli::cli_abort(
      "Depth shares in {.val {label}} must be finite values in [0, 1].",
      class = "whep_cdp_bad_depth_shares"
    )
  }
  total <- sum(vec)
  if (abs(total - 1) > tol) {
    cli::cli_abort(
      c(
        "Depth shares in {.val {label}} must sum to 1 within tolerance {.val {tol}}.",
        i = "Got sum = {.val {format(total, digits = 15)}} (error = {.val {signif(abs(total - 1), 3)}})."
      ),
      class = "whep_cdp_bad_depth_shares"
    )
  }
  stats::setNames(as.numeric(vec), nms)
}

.cdp_expand_uniform <- function(tbl, shares, input_name) {
  n_rows <- nrow(tbl)
  if (n_rows == 0L) {
    return(.cdp_empty_split(tbl))
  }
  n_h <- length(shares)
  idx <- rep(seq_len(n_rows), each = n_h)
  out <- vctrs::vec_slice(tibble::as_tibble(tbl), idx)
  h_shares <- rep(unname(shares), times = n_rows)
  out$depth_horizon <- rep(names(shares), times = n_rows)
  out$depth_share <- h_shares
  out$horizon_c_input <- as.numeric(out[[input_name]]) * h_shares
  out$method_depth_split <- rep("uniform_depth_shares", nrow(out))
  whep_carry_access(out, tbl)
}

.cdp_expand_by_class <- function(tbl, shares_list, input_name, lu_name) {
  .cdp_check_has_col(tbl, lu_name, "land_use_col")
  .cdp_check_class_coverage(
    tbl[[lu_name]],
    names(shares_list),
    lu_name,
    "depth_shares"
  )
  n_rows <- nrow(tbl)
  if (n_rows == 0L) {
    return(.cdp_empty_split(tbl))
  }
  cls_names <- names(shares_list)
  cls_n <- lengths(shares_list)
  cls_off <- cumsum(c(0L, cls_n[-length(cls_n)]))
  all_names <- unlist(lapply(shares_list, names), use.names = FALSE)
  all_shares <- as.numeric(unlist(shares_list, use.names = FALSE))
  lu_id <- match(as.character(tbl[[lu_name]]), cls_names)
  counts <- cls_n[lu_id]
  idx <- rep.int(seq_len(n_rows), counts)
  tot <- length(idx)
  starts <- cumsum(c(1L, counts[-n_rows]))
  within <- seq_len(tot) - rep.int(starts, counts) + 1L
  flat_pos <- rep.int(cls_off[lu_id], counts) + within
  h_shares <- all_shares[flat_pos]
  out <- vctrs::vec_slice(tibble::as_tibble(tbl), idx)
  out$depth_horizon <- all_names[flat_pos]
  out$depth_share <- h_shares
  out$horizon_c_input <- as.numeric(out[[input_name]]) * h_shares
  out$method_depth_split <- rep("class_depth_shares", tot)
  whep_carry_access(out, tbl)
}

.cdp_empty_split <- function(tbl) {
  out <- tibble::as_tibble(tbl)
  out$depth_horizon <- character()
  out$depth_share <- numeric()
  out$horizon_c_input <- numeric()
  out$method_depth_split <- character()
  whep_carry_access(out, tbl)
}

# -- Diagnostic options, shares, and stock ratios -----------------------------

.cdp_resolve_options <- function(options) {
  if (!is.list(options)) {
    cli::cli_abort(
      "{.arg options} must be a named list.",
      class = "whep_cdp_bad_options"
    )
  }
  defaults <- list(
    init_mode = "fixed_opening",
    stock_col = "stock_mgc_ha",
    input_col = "c_input_mgc_ha",
    mineralization_col = "mineralization_mgc_ha",
    land_use_col = "land_use",
    year_col = "year",
    group_cols = NULL,
    decay_rate = NULL,
    clay_pct = NULL,
    climate_modifier = NULL
  )
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "Every entry in {.arg options} must be named.",
        class = "whep_cdp_bad_options"
      )
    }
    unknown <- setdiff(nms, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "Unknown {.arg options} key{?s}: {.field {unknown}}.",
        class = "whep_cdp_bad_options"
      )
    }
    defaults[nms] <- options
  }
  init_mode <- defaults$init_mode
  defaults$init_mode <- rlang::arg_match(
    init_mode,
    c("fixed_opening", "scaled_equilibrium"),
    error_arg = "options$init_mode"
  )
  .cdp_validate_opt_scalars(defaults)
  defaults
}

.cdp_validate_opt_scalars <- function(opts) {
  col_keys <- c(
    "stock_col",
    "input_col",
    "mineralization_col",
    "land_use_col",
    "year_col"
  )
  purrr::walk(col_keys, function(k) {
    v <- opts[[k]]
    if (!is.character(v) || length(v) != 1L || is.na(v) || !nzchar(v)) {
      cli::cli_abort(
        "{.code options${k}} must be a single non-empty column name.",
        class = "whep_cdp_bad_options"
      )
    }
  })
  if (!is.null(opts$group_cols)) {
    gc <- opts$group_cols
    ok_gc <- is.character(gc) && all(!is.na(gc) & nzchar(gc))
    if (!ok_gc) {
      cli::cli_abort(
        "{.code options$group_cols} must be NULL or a character vector of column names.",
        class = "whep_cdp_bad_options"
      )
    }
  }
  invisible(NULL)
}

.cdp_parse_topsoil_share <- function(share, soc_tbl, lu_name) {
  if (!is.numeric(share) || length(share) == 0L) {
    cli::cli_abort(
      "{.arg topsoil_input_share} must be a numeric scalar or named numeric vector in (0, 1].",
      class = "whep_cdp_bad_topsoil_share"
    )
  }
  if (any(!is.finite(share)) || any(share <= 0) || any(share > 1)) {
    cli::cli_abort(
      "{.arg topsoil_input_share} values must be finite and strictly in (0, 1].",
      class = "whep_cdp_bad_topsoil_share"
    )
  }
  if (length(share) == 1L && is.null(names(share))) {
    return(rep(as.numeric(share), nrow(soc_tbl)))
  }
  nms <- names(share)
  ok_names <- !is.null(nms) &&
    all(!is.na(nms) & nzchar(nms)) &&
    !anyDuplicated(nms)
  if (!ok_names) {
    cli::cli_abort(
      "Multi-element {.arg topsoil_input_share} must carry unique non-empty land-use names.",
      class = "whep_cdp_bad_topsoil_share"
    )
  }
  .cdp_check_has_col(soc_tbl, lu_name, "options$land_use_col")
  .cdp_check_class_coverage(
    soc_tbl[[lu_name]],
    nms,
    lu_name,
    "topsoil_input_share"
  )
  if (nrow(soc_tbl) == 0L) {
    return(numeric())
  }
  unname(as.numeric(share[as.character(soc_tbl[[lu_name]])]))
}

.cdp_parse_stock_ratios <- function(ratios, soc_tbl, lu_name) {
  if (is.null(ratios)) {
    return(list(mode = "none"))
  }
  if (is.numeric(ratios)) {
    return(.cdp_parse_ratio_vec(ratios, soc_tbl, lu_name))
  }
  if (is.data.frame(ratios)) {
    return(.cdp_parse_ratio_df(ratios, soc_tbl, lu_name))
  }
  cli::cli_abort(
    "{.arg depth_stock_ratios} must be NULL, a numeric scalar, a named numeric vector, or a data frame.",
    class = "whep_cdp_bad_stock_ratios"
  )
}

.cdp_parse_ratio_vec <- function(ratios, soc_tbl, lu_name) {
  bad_val <- length(ratios) == 0L ||
    any(!is.finite(ratios)) ||
    any(ratios <= 0) ||
    any(ratios > 1)
  if (bad_val) {
    cli::cli_abort(
      "{.arg depth_stock_ratios} must contain finite values strictly in (0, 1].",
      class = "whep_cdp_bad_stock_ratios"
    )
  }
  if (length(ratios) == 1L && is.null(names(ratios))) {
    return(list(
      mode = "vector",
      values = rep(as.numeric(ratios), nrow(soc_tbl))
    ))
  }
  nms <- names(ratios)
  ok_names <- !is.null(nms) &&
    all(!is.na(nms) & nzchar(nms)) &&
    !anyDuplicated(nms)
  if (!ok_names) {
    cli::cli_abort(
      "Multi-element {.arg depth_stock_ratios} must carry unique non-empty land-use names.",
      class = "whep_cdp_bad_stock_ratios"
    )
  }
  .cdp_check_has_col(soc_tbl, lu_name, "options$land_use_col")
  .cdp_check_class_coverage(
    soc_tbl[[lu_name]],
    nms,
    lu_name,
    "depth_stock_ratios"
  )
  vals <- if (nrow(soc_tbl) == 0L) {
    numeric()
  } else {
    unname(as.numeric(ratios[as.character(soc_tbl[[lu_name]])]))
  }
  list(mode = "vector", values = vals)
}

.cdp_parse_ratio_df <- function(ratios, soc_tbl, lu_name) {
  req <- c("profile_depth", "topsoil_stock_ratio")
  missing_req <- setdiff(req, names(ratios))
  if (length(missing_req) > 0L) {
    cli::cli_abort(
      "Data frame {.arg depth_stock_ratios} is missing column{?s}: {.field {missing_req}}.",
      class = "whep_cdp_bad_stock_ratios"
    )
  }
  if (nrow(ratios) == 0L) {
    cli::cli_abort(
      "Data frame {.arg depth_stock_ratios} must have at least one row.",
      class = "whep_cdp_bad_stock_ratios"
    )
  }
  depths <- ratios$profile_depth
  vals <- ratios$topsoil_stock_ratio
  ok_d <- is.character(depths) && all(!is.na(depths) & nzchar(depths))
  ok_v <- is.numeric(vals) && all(is.finite(vals) & vals > 0 & vals <= 1)
  if (!ok_d || !ok_v) {
    cli::cli_abort(
      "{.arg depth_stock_ratios} requires non-empty character {.field profile_depth} and numeric {.field topsoil_stock_ratio} in (0, 1].",
      class = "whep_cdp_bad_stock_ratios"
    )
  }
  has_lu <- rlang::has_name(ratios, lu_name)
  if (!has_lu) {
    if (anyDuplicated(depths)) {
      cli::cli_abort(
        "Data frame {.arg depth_stock_ratios} has duplicate {.field profile_depth} labels.",
        class = "whep_cdp_bad_stock_ratios"
      )
    }
    return(list(mode = "df_uniform", table = tibble::as_tibble(ratios)))
  }
  .cdp_check_has_col(soc_tbl, lu_name, "options$land_use_col")
  key_pairs <- paste(ratios[[lu_name]], depths, sep = "\r")
  if (any(is.na(ratios[[lu_name]])) || anyDuplicated(key_pairs)) {
    cli::cli_abort(
      "Data frame {.arg depth_stock_ratios} has missing or duplicate ({.field {lu_name}}, {.field profile_depth}) rows.",
      class = "whep_cdp_bad_stock_ratios"
    )
  }
  .cdp_check_class_coverage(
    soc_tbl[[lu_name]],
    unique(as.character(ratios[[lu_name]])),
    lu_name,
    "depth_stock_ratios"
  )
  list(
    mode = "df_by_class",
    table = tibble::as_tibble(ratios),
    lu_name = lu_name
  )
}

# -- Kinetics drivers and time-series grouping --------------------------------

.cdp_resolve_kinetics_drivers <- function(soc_tbl, kinetics, opts) {
  if (identical(kinetics, "first_order")) {
    return(.cdp_resolve_decay_rate(soc_tbl, opts))
  }
  .cdp_resolve_rothc_drivers(soc_tbl, opts)
}

.cdp_resolve_decay_rate <- function(soc_tbl, opts) {
  if (!is.null(opts$decay_rate)) {
    k <- opts$decay_rate
    ok <- is.numeric(k) && length(k) == 1L && is.finite(k) && k > 0 && k <= 1
    if (!ok) {
      cli::cli_abort(
        "{.code options$decay_rate} must be a single finite number in (0, 1].",
        class = "whep_cdp_bad_decay_rate"
      )
    }
    return(list(
      rate = rep(as.numeric(k), nrow(soc_tbl)),
      method = "argument_decay_rate"
    ))
  }
  if (rlang::has_name(soc_tbl, "decay_rate_yr")) {
    rates <- .cdp_check_numeric_col(soc_tbl, "decay_rate_yr", allow_zero = TRUE)
    if (any(rates > 1)) {
      cli::cli_abort(
        "Column {.field decay_rate_yr} must be <= 1 for annual discrete first-order decay.",
        class = "whep_cdp_bad_decay_rate"
      )
    }
    return(list(rate = as.numeric(rates), method = "supplied_decay_rate"))
  }
  if (rlang::has_name(soc_tbl, opts$mineralization_col)) {
    miner <- .cdp_check_numeric_col(
      soc_tbl,
      opts$mineralization_col,
      allow_zero = TRUE
    )
    stock <- as.numeric(soc_tbl[[opts$stock_col]])
    c_in <- as.numeric(soc_tbl[[opts$input_col]])
    return(.cdp_infer_decay_rate(stock, miner, c_in))
  }
  cli::cli_abort(
    c(
      "Cannot determine first-order decay rate for {.code kinetics = \"first_order\"}.",
      i = "Supply {.field {opts$mineralization_col}} or {.field decay_rate_yr} in {.arg soc_tbl}, or set {.code options$decay_rate}."
    ),
    class = "whep_cdp_missing_decay_rate"
  )
}

.cdp_infer_decay_rate <- function(stock, miner, c_in) {
  if (length(stock) == 0L) {
    return(list(rate = numeric(), method = "implied_from_balance"))
  }
  zero_stock_pos_flux <- stock == 0 & (miner > 0 | c_in > 0)
  if (any(zero_stock_pos_flux)) {
    cli::cli_abort(
      "Cannot infer decay rate where {.field stock_mgc_ha} is 0 with positive carbon flux ({sum(zero_stock_pos_flux)} row{?s}).",
      class = "whep_cdp_bad_decay_rate"
    )
  }
  rate <- ifelse(stock > 0, miner / stock, 0)
  if (any(rate > 1)) {
    cli::cli_abort(
      "Implied annual decay rate (mineralization / stock) exceeds 1 on {sum(rate > 1)} row{?s}.",
      class = "whep_cdp_bad_decay_rate"
    )
  }
  list(rate = as.numeric(rate), method = "implied_from_balance")
}

.cdp_resolve_rothc_drivers <- function(soc_tbl, opts) {
  clay <- .cdp_resolve_rothc_clay(soc_tbl, opts$clay_pct)
  cm_res <- .cdp_resolve_rothc_cm(soc_tbl, opts$climate_modifier)
  list(
    clay_pct = clay,
    climate_modifier = cm_res$values,
    method = cm_res$method
  )
}

.cdp_resolve_rothc_clay <- function(soc_tbl, clay_opt) {
  if (rlang::has_name(soc_tbl, "clay_pct")) {
    clay <- .cdp_check_numeric_col(soc_tbl, "clay_pct", allow_zero = TRUE)
    if (any(clay > 100)) {
      cli::cli_abort(
        "Column {.field clay_pct} must be in [0, 100].",
        class = "whep_cdp_missing_rothc_inputs"
      )
    }
    return(as.numeric(clay))
  }
  if (!is.null(clay_opt)) {
    ok <- is.numeric(clay_opt) &&
      length(clay_opt) == 1L &&
      is.finite(clay_opt) &&
      clay_opt >= 0 &&
      clay_opt <= 100
    if (!ok) {
      cli::cli_abort(
        "{.code options$clay_pct} must be a single finite number in [0, 100].",
        class = "whep_cdp_missing_rothc_inputs"
      )
    }
    return(rep(as.numeric(clay_opt), nrow(soc_tbl)))
  }
  cli::cli_abort(
    c(
      "{.code kinetics = \"rothc\"} requires soil clay content.",
      i = "Include {.field clay_pct} in {.arg soc_tbl} or pass {.code options$clay_pct}."
    ),
    class = "whep_cdp_missing_rothc_inputs"
  )
}

.cdp_resolve_rothc_cm <- function(soc_tbl, cm_opt) {
  if (rlang::has_name(soc_tbl, "climate_modifier")) {
    cm <- .cdp_check_numeric_col(
      soc_tbl,
      "climate_modifier",
      allow_zero = FALSE
    )
    return(list(values = as.numeric(cm), method = "rothc_supplied_climate"))
  }
  if (!is.null(cm_opt)) {
    ok <- is.numeric(cm_opt) &&
      length(cm_opt) == 1L &&
      is.finite(cm_opt) &&
      cm_opt > 0
    if (!ok) {
      cli::cli_abort(
        "{.code options$climate_modifier} must be a single positive finite number.",
        class = "whep_cdp_missing_rothc_inputs"
      )
    }
    return(list(
      values = rep(as.numeric(cm_opt), nrow(soc_tbl)),
      method = "rothc_supplied_climate"
    ))
  }
  list(
    values = rep(1, nrow(soc_tbl)),
    method = "rothc_neutral_climate"
  )
}

.cdp_series_groups <- function(soc_tbl, opts) {
  n_rows <- nrow(soc_tbl)
  has_year <- rlang::has_name(soc_tbl, opts$year_col)
  if (!has_year) {
    return(list(
      has_year = FALSE,
      ord = seq_len(n_rows),
      y_ord = integer(),
      pos_slots = list(seq_len(n_rows)),
      max_len = 1L
    ))
  }
  yr <- soc_tbl[[opts$year_col]]
  ok_yr <- is.numeric(yr) && all(is.finite(yr) & yr == round(yr))
  if (!ok_yr) {
    cli::cli_abort(
      "Column {.field {opts$year_col}} must contain finite integer calendar years.",
      class = "whep_cdp_bad_year"
    )
  }
  yr <- as.integer(yr)
  gcols <- .cdp_detect_group_cols(soc_tbl, opts)
  if (length(gcols) == 0L) {
    ord <- order(yr, method = "radix")
    y_ord <- yr[ord]
    if (n_rows > 1L && any(y_ord[-1L] == y_ord[-n_rows])) {
      cli::cli_abort(
        c(
          "Duplicate values in {.field {opts$year_col}} within a trajectory series.",
          i = "Specify trajectory key columns via {.code options$group_cols}."
        ),
        class = "whep_cdp_duplicate_year"
      )
    }
    return(list(
      has_year = TRUE,
      ord = ord,
      y_ord = y_ord,
      pos_slots = as.list(seq_len(n_rows)),
      max_len = n_rows
    ))
  }
  gid <- vctrs::vec_group_id(soc_tbl[gcols])
  ord <- order(gid, yr, method = "radix")
  g_ord <- gid[ord]
  y_ord <- yr[ord]
  same_g <- if (n_rows > 1L) g_ord[-1L] == g_ord[-n_rows] else logical()
  if (n_rows > 1L && any(same_g & y_ord[-1L] == y_ord[-n_rows])) {
    cli::cli_abort(
      c(
        "Duplicate values in {.field {opts$year_col}} within a trajectory series.",
        i = "Specify trajectory key columns via {.code options$group_cols}."
      ),
      class = "whep_cdp_duplicate_year"
    )
  }
  starts <- which(c(TRUE, !same_g))
  lens <- diff(c(starts, n_rows + 1L))
  pos <- seq_len(n_rows) - rep.int(starts, lens) + 1L
  pos_slots <- unname(split(seq_len(n_rows), pos))
  list(
    has_year = TRUE,
    ord = ord,
    y_ord = y_ord,
    pos_slots = pos_slots,
    max_len = length(pos_slots)
  )
}

.cdp_detect_group_cols <- function(soc_tbl, opts) {
  if (!is.null(opts$group_cols)) {
    missing_g <- setdiff(opts$group_cols, names(soc_tbl))
    if (length(missing_g) > 0L) {
      cli::cli_abort(
        "Missing {.code options$group_cols} column{?s}: {.field {missing_g}}.",
        class = "whep_cdp_missing_column"
      )
    }
    return(setdiff(opts$group_cols, opts$year_col))
  }
  candidates <- unique(c(
    "lon",
    "lat",
    "polity_code",
    "area_code",
    opts$land_use_col
  ))
  excluded <- c(
    opts$year_col,
    opts$stock_col,
    opts$input_col,
    opts$mineralization_col
  )
  setdiff(intersect(candidates, names(soc_tbl)), excluded)
}

# -- Kinetics solvers (first-order and RothC) ---------------------------------

.cdp_run_kinetics <- function(
  kinetics,
  stock_base,
  c_in,
  f_top,
  drv,
  groups,
  opts
) {
  if (identical(kinetics, "first_order")) {
    return(.cdp_march_first_order(
      stock_base,
      c_in,
      f_top,
      drv$rate,
      groups,
      opts
    ))
  }
  .cdp_march_rothc(stock_base, c_in, f_top, drv, groups, opts)
}

.cdp_march_first_order <- function(
  stock_base,
  c_in,
  f_top,
  rate,
  groups,
  opts
) {
  bad_eq <- rate == 0 & c_in > 0
  if (any(bad_eq)) {
    cli::cli_abort(
      "Steady-state SOC is non-finite on {sum(bad_eq)} row{?s} (zero decay rate with positive carbon input).",
      class = "whep_cdp_nonfinite_equilibrium"
    )
  }
  eq_base <- ifelse(rate > 0, c_in / rate, 0)
  eq_adj <- eq_base * f_top
  n <- length(stock_base)
  ord <- groups$ord
  pos_slots <- groups$pos_slots
  adj_stock <- numeric(n)
  d_slot <- numeric(n)
  s1 <- pos_slots[[1L]]
  r1 <- ord[s1]
  d0 <- if (identical(opts$init_mode, "scaled_equilibrium")) {
    (f_top[r1] - 1) * stock_base[r1]
  } else {
    numeric(length(r1))
  }
  adj_stock[r1] <- pmax(stock_base[r1] + d0, 0)
  d_slot[s1] <- d0
  if (groups$max_len > 1L) {
    y_ord <- groups$y_ord
    for (p in seq.int(2L, groups$max_len)) {
      next_s <- pos_slots[[p]]
      prev_s <- next_s - 1L
      prev_r <- ord[prev_s]
      next_r <- ord[next_s]
      prev_d <- d_slot[prev_s]
      k <- rate[prev_r]
      delta_in <- (f_top[prev_r] - 1) * c_in[prev_r]
      dt <- y_ord[next_s] - y_ord[prev_s]
      zero_k <- k == 0
      next_d <- numeric(length(next_s))
      if (any(zero_k)) {
        next_d[zero_k] <- prev_d[zero_k] + delta_in[zero_k] * dt[zero_k]
      }
      if (any(!zero_k)) {
        kn <- k[!zero_k]
        d_eq <- delta_in[!zero_k] / kn
        next_d[!zero_k] <- d_eq +
          (prev_d[!zero_k] - d_eq) * (1 - kn)^dt[!zero_k]
      }
      adj_next <- pmax(stock_base[next_r] + next_d, 0)
      d_slot[next_s] <- adj_next - stock_base[next_r]
      adj_stock[next_r] <- adj_next
    }
  }
  list(
    decay_rate = rate,
    eq_base = eq_base,
    eq_adj = eq_adj,
    adj_stock = adj_stock
  )
}

.cdp_march_rothc <- function(stock_base, c_in, f_top, drv, groups, opts) {
  rates <- .soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  init_fracs <- .soc_rates_named("rothc", "init_active_fraction")
  ratio <- .soc_param("rothc", "input", "dpm_rpm_ratio")
  frac_dpm <- ratio / (1 + ratio)
  frac_rpm <- 1 - frac_dpm

  active_eq_base <- .cdp_rothc_active_eq(
    c_in,
    drv$climate_modifier,
    drv$clay_pct,
    rates = rates,
    frac_dpm = frac_dpm
  )
  active_eq_adj <- active_eq_base * f_top

  n <- length(stock_base)
  ord <- groups$ord
  pos_slots <- groups$pos_slots
  iom_slot <- numeric(n)
  iom_vec <- numeric(n)
  adj_stock <- numeric(n)
  dpm_b <- numeric(n)
  rpm_b <- numeric(n)
  bio_b <- numeric(n)
  hum_b <- numeric(n)
  dpm_a <- numeric(n)
  rpm_a <- numeric(n)
  bio_a <- numeric(n)
  hum_a <- numeric(n)

  s1 <- pos_slots[[1L]]
  r1 <- ord[s1]
  iom1 <- 0.049 * stock_base[r1]^1.139
  active0 <- pmax(stock_base[r1] - iom1, 0)
  iom_slot[s1] <- iom1
  iom_vec[r1] <- iom1
  dpm_b[s1] <- active0 * init_fracs[["dpm"]]
  rpm_b[s1] <- active0 * init_fracs[["rpm"]]
  bio_b[s1] <- active0 * init_fracs[["bio"]]
  hum_b[s1] <- active0 * init_fracs[["hum"]]
  if (identical(opts$init_mode, "scaled_equilibrium")) {
    f1 <- f_top[r1]
    dpm_a[s1] <- dpm_b[s1] * f1
    rpm_a[s1] <- rpm_b[s1] * f1
    bio_a[s1] <- bio_b[s1] * f1
    hum_a[s1] <- hum_b[s1] * f1
  } else {
    dpm_a[s1] <- dpm_b[s1]
    rpm_a[s1] <- rpm_b[s1]
    bio_a[s1] <- bio_b[s1]
    hum_a[s1] <- hum_b[s1]
  }
  shift1 <- (dpm_a[s1] + rpm_a[s1] + bio_a[s1] + hum_a[s1]) -
    (dpm_b[s1] + rpm_b[s1] + bio_b[s1] + hum_b[s1])
  adj_stock[r1] <- pmax(stock_base[r1] + shift1, 0)

  if (groups$max_len > 1L) {
    y_ord <- groups$y_ord
    r_dpm <- rates[["dpm"]]
    r_rpm <- rates[["rpm"]]
    r_bio <- rates[["bio"]]
    r_hum <- rates[["hum"]]
    r_max <- max(rates)
    for (p in seq.int(2L, groups$max_len)) {
      next_s <- pos_slots[[p]]
      prev_s <- next_s - 1L
      prev_r <- ord[prev_s]
      next_r <- ord[next_s]
      iom_slot[next_s] <- iom_slot[prev_s]
      iom_vec[next_r] <- iom_slot[next_s]
      dts <- y_ord[next_s] - y_ord[prev_s]
      cm <- drv$climate_modifier[prev_r]
      clay <- drv$clay_pct[prev_r]
      inp_b <- c_in[prev_r]
      inp_a <- inp_b * f_top[prev_r]
      x <- 1.67 * (1.85 + 1.60 * exp(-0.0786 * clay))
      f_bio <- 0.46 / (x + 0.46 + 0.54)
      f_hum <- 0.54 / (x + 0.46 + 0.54)
      n_sub <- pmax(1L, as.integer(ceiling(r_max * cm * (1 / 12))))
      step_dt <- (1 / 12) / n_sub
      fd_dpm <- 1 - exp(-r_dpm * cm * step_dt)
      fd_rpm <- 1 - exp(-r_rpm * cm * step_dt)
      fd_bio <- 1 - exp(-r_bio * cm * step_dt)
      fd_hum <- 1 - exp(-r_hum * cm * step_dt)
      cd_b <- inp_b / 12 * frac_dpm / n_sub
      cr_b <- inp_b / 12 * frac_rpm / n_sub
      cd_a <- inp_a / 12 * frac_dpm / n_sub
      cr_a <- inp_a / 12 * frac_rpm / n_sub
      n_steps <- 12L * dts * n_sub

      adv <- .cdp_rothc_step_vec(
        pools = list(
          db = dpm_b[prev_s],
          rb = rpm_b[prev_s],
          bb = bio_b[prev_s],
          hb = hum_b[prev_s],
          da = dpm_a[prev_s],
          ra = rpm_a[prev_s],
          ba = bio_a[prev_s],
          ha = hum_a[prev_s]
        ),
        dec = list(
          fd_d = fd_dpm,
          fd_r = fd_rpm,
          fd_b = fd_bio,
          fd_h = fd_hum,
          f_bio = f_bio,
          f_hum = f_hum
        ),
        inp = list(cd_b = cd_b, cr_b = cr_b, cd_a = cd_a, cr_a = cr_a),
        n_steps = n_steps
      )
      dpm_b[next_s] <- adv$db
      rpm_b[next_s] <- adv$rb
      bio_b[next_s] <- adv$bb
      hum_b[next_s] <- adv$hb
      dpm_a[next_s] <- adv$da
      rpm_a[next_s] <- adv$ra
      bio_a[next_s] <- adv$ba
      hum_a[next_s] <- adv$ha
      shifts <- (adv$da + adv$ra + adv$ba + adv$ha) -
        (adv$db + adv$rb + adv$bb + adv$hb)
      adj_stock[next_r] <- pmax(stock_base[next_r] + shifts, 0)
    }
  }

  eq_base <- active_eq_base + iom_vec
  eq_adj <- active_eq_adj + iom_vec
  decay_rate <- ifelse(eq_base > 0, c_in / eq_base, 0)
  list(
    decay_rate = decay_rate,
    eq_base = eq_base,
    eq_adj = eq_adj,
    adj_stock = adj_stock
  )
}

.cdp_rothc_step_block <- function(p, d, c_in, n_steps) {
  db <- p$db
  rb <- p$rb
  bb <- p$bb
  hb <- p$hb
  da <- p$da
  ra <- p$ra
  ba <- p$ba
  ha <- p$ha
  fd_d <- d$fd_d
  fd_r <- d$fd_r
  fd_b <- d$fd_b
  fd_h <- d$fd_h
  fb <- d$f_bio
  fh <- d$f_hum
  cd_b <- c_in$cd_b
  cr_b <- c_in$cr_b
  cd_a <- c_in$cd_a
  cr_a <- c_in$cr_a
  for (s_i in seq_len(n_steps)) {
    dd <- db * fd_d
    dr <- rb * fd_r
    dbi <- bb * fd_b
    dh <- hb * fd_h
    td <- dd + dr + dbi + dh
    db <- db - dd + cd_b
    rb <- rb - dr + cr_b
    bb <- bb - dbi + td * fb
    hb <- hb - dh + td * fh

    dd <- da * fd_d
    dr <- ra * fd_r
    dbi <- ba * fd_b
    dh <- ha * fd_h
    td <- dd + dr + dbi + dh
    da <- da - dd + cd_a
    ra <- ra - dr + cr_a
    ba <- ba - dbi + td * fb
    ha <- ha - dh + td * fh
  }
  list(
    db = db,
    rb = rb,
    bb = bb,
    hb = hb,
    da = da,
    ra = ra,
    ba = ba,
    ha = ha
  )
}

.cdp_rothc_step_vec <- function(pools, dec, inp, n_steps) {
  u_steps <- unique(n_steps)
  if (length(u_steps) == 1L) {
    return(.cdp_rothc_step_block(pools, dec, inp, u_steps))
  }
  out <- pools
  for (ns in u_steps) {
    m <- which(n_steps == ns)
    blk <- .cdp_rothc_step_block(
      lapply(pools, `[`, m),
      lapply(dec, `[`, m),
      lapply(inp, `[`, m),
      ns
    )
    for (nm in names(out)) {
      out[[nm]][m] <- blk[[nm]]
    }
  }
  out
}

.cdp_rothc_active_eq <- function(
  input,
  climate_modifier,
  clay_pct,
  rates = NULL,
  frac_dpm = NULL
) {
  rates <- rates %||% .soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  if (is.null(frac_dpm)) {
    ratio <- .soc_param("rothc", "input", "dpm_rpm_ratio")
    frac_dpm <- ratio / (1 + ratio)
  }
  frac_rpm <- 1 - frac_dpm
  x <- 1.67 * (1.85 + 1.60 * exp(-0.0786 * clay_pct))
  frac_bio <- 0.46 / (x + 0.46 + 0.54)
  frac_hum <- 0.54 / (x + 0.46 + 0.54)
  n_sub <- .rothc_substeps(rates, climate_modifier, 1 / 12)
  step_dt <- 1 / (12 * n_sub)
  c_dpm <- input / 12 * frac_dpm / n_sub
  c_rpm <- input / 12 * frac_rpm / n_sub
  dpm <- c_dpm / (1 - exp(-rates[["dpm"]] * climate_modifier * step_dt))
  rpm <- c_rpm / (1 - exp(-rates[["rpm"]] * climate_modifier * step_dt))
  total_dec <- (c_dpm + c_rpm) / (1 - frac_bio - frac_hum)
  bio <- total_dec *
    frac_bio /
    (1 - exp(-rates[["bio"]] * climate_modifier * step_dt))
  hum <- total_dec *
    frac_hum /
    (1 - exp(-rates[["hum"]] * climate_modifier * step_dt))
  dpm + rpm + bio + hum
}

# -- Output assembly and subsoil extrapolation --------------------------------

.cdp_assemble_diagnosis <- function(
  soc_tbl,
  stock_base,
  c_in,
  f_top,
  kin,
  kinetics,
  opts,
  rate_method
) {
  out <- tibble::as_tibble(soc_tbl)
  eq_shift <- kin$eq_adj - kin$eq_base
  eq_shift_pct <- ifelse(kin$eq_base > 0, 100 * eq_shift / kin$eq_base, 0)
  stock_shift <- kin$adj_stock - stock_base
  stock_shift_pct <- ifelse(
    stock_base > 0,
    100 * stock_shift / stock_base,
    ifelse(stock_shift == 0, 0, NA_real_)
  )
  out$topsoil_input_share <- f_top
  out$topsoil_c_input_mgc_ha <- c_in * f_top
  out$subsoil_c_input_mgc_ha <- c_in * (1 - f_top)
  out$input_overallocation_ratio <- 1 / f_top
  out$decay_rate_yr <- kin$decay_rate
  out$baseline_eq_stock_mgc_ha <- kin$eq_base
  out$adjusted_eq_stock_mgc_ha <- kin$eq_adj
  out$eq_stock_shift_mgc_ha <- eq_shift
  out$eq_stock_shift_pct <- eq_shift_pct
  out$adjusted_stock_mgc_ha <- kin$adj_stock
  out$stock_shift_mgc_ha <- stock_shift
  out$stock_shift_pct <- stock_shift_pct
  out$method_depth_kinetics <- rep(kinetics, nrow(out))
  out$method_depth_init <- rep(opts$init_mode, nrow(out))
  out$method_decay_rate <- rep(rate_method, nrow(out))
  out
}

.cdp_attach_subsoil <- function(out, stock_base, ratio_spec) {
  if (identical(ratio_spec$mode, "none")) {
    n <- nrow(out)
    out$profile_depth <- rep(NA_character_, n)
    out$topsoil_stock_ratio <- rep(NA_real_, n)
    out$implied_profile_stock_mgc_ha <- rep(NA_real_, n)
    out$unmodelled_subsoil_mgc_ha <- rep(NA_real_, n)
    return(out)
  }
  if (identical(ratio_spec$mode, "vector")) {
    r <- ratio_spec$values
    out$profile_depth <- rep(NA_character_, nrow(out))
    out$topsoil_stock_ratio <- r
    out$implied_profile_stock_mgc_ha <- stock_base / r
    out$unmodelled_subsoil_mgc_ha <- stock_base * (1 - r) / r
    return(out)
  }
  if (identical(ratio_spec$mode, "df_uniform")) {
    tbl_r <- ratio_spec$table
    n_rows <- nrow(out)
    n_d <- nrow(tbl_r)
    idx <- rep(seq_len(n_rows), each = n_d)
    exp_out <- vctrs::vec_slice(out, idx)
    r <- rep(as.numeric(tbl_r$topsoil_stock_ratio), times = n_rows)
    s <- rep(stock_base, each = n_d)
    exp_out$profile_depth <- rep(tbl_r$profile_depth, times = n_rows)
    exp_out$topsoil_stock_ratio <- r
    exp_out$implied_profile_stock_mgc_ha <- s / r
    exp_out$unmodelled_subsoil_mgc_ha <- s * (1 - r) / r
    return(exp_out)
  }
  .cdp_expand_subsoil_by_class(out, stock_base, ratio_spec)
}

.cdp_expand_subsoil_by_class <- function(out, stock_base, ratio_spec) {
  tbl_r <- ratio_spec$table
  lu_name <- ratio_spec$lu_name
  n_rows <- nrow(out)
  by_cls <- split(seq_len(nrow(tbl_r)), as.character(tbl_r[[lu_name]]))
  cls_names <- names(by_cls)
  cls_n <- lengths(by_cls)
  cls_off <- cumsum(c(0L, cls_n[-length(cls_n)]))
  flat_r <- unlist(by_cls, use.names = FALSE)
  all_depths <- as.character(tbl_r$profile_depth[flat_r])
  all_ratios <- as.numeric(tbl_r$topsoil_stock_ratio[flat_r])
  lu_id <- match(as.character(out[[lu_name]]), cls_names)
  counts <- cls_n[lu_id]
  idx <- rep.int(seq_len(n_rows), counts)
  tot <- length(idx)
  starts <- cumsum(c(1L, counts[-n_rows]))
  within <- seq_len(tot) - rep.int(starts, counts) + 1L
  flat_pos <- rep.int(cls_off[lu_id], counts) + within
  r <- all_ratios[flat_pos]
  s <- stock_base[idx]
  exp_out <- vctrs::vec_slice(out, idx)
  exp_out$profile_depth <- all_depths[flat_pos]
  exp_out$topsoil_stock_ratio <- r
  exp_out$implied_profile_stock_mgc_ha <- s / r
  exp_out$unmodelled_subsoil_mgc_ha <- s * (1 - r) / r
  exp_out
}

.cdp_attach_area_mass <- function(out, opts) {
  if (!rlang::has_name(out, "area_ha")) {
    return(out)
  }
  area <- as.numeric(out$area_ha)
  stock_base <- as.numeric(out[[opts$stock_col]])
  out$baseline_stock_mgc <- stock_base * area
  out$adjusted_stock_mgc <- out$adjusted_stock_mgc_ha * area
  out$stock_shift_mgc <- out$stock_shift_mgc_ha * area
  out$unmodelled_subsoil_mgc <- out$unmodelled_subsoil_mgc_ha * area
  out
}

.cdp_empty_diagnosis <- function(soc_tbl) {
  out <- tibble::as_tibble(soc_tbl)
  num_cols <- c(
    "topsoil_input_share",
    "topsoil_c_input_mgc_ha",
    "subsoil_c_input_mgc_ha",
    "input_overallocation_ratio",
    "decay_rate_yr",
    "baseline_eq_stock_mgc_ha",
    "adjusted_eq_stock_mgc_ha",
    "eq_stock_shift_mgc_ha",
    "eq_stock_shift_pct",
    "adjusted_stock_mgc_ha",
    "stock_shift_mgc_ha",
    "stock_shift_pct"
  )
  out[num_cols] <- list(numeric())
  out$method_depth_kinetics <- character()
  out$method_depth_init <- character()
  out$method_decay_rate <- character()
  out$profile_depth <- character()
  out$topsoil_stock_ratio <- numeric()
  out$implied_profile_stock_mgc_ha <- numeric()
  out$unmodelled_subsoil_mgc_ha <- numeric()
  if (rlang::has_name(soc_tbl, "area_ha")) {
    out$baseline_stock_mgc <- numeric()
    out$adjusted_stock_mgc <- numeric()
    out$stock_shift_mgc <- numeric()
    out$unmodelled_subsoil_mgc <- numeric()
  }
  out
}

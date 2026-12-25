# Standalone Policy-18 diagnostic and policy comparator for pre-1961
# "Meat nes" (FAOSTAT item 1166) whaling-moratorium back-casting (whep#1538).

#' Compare Policy-18 back-cast regimes for "Meat nes" (item 1166)
#'
#' @description
#' Screens FAOSTAT item `1166` ("Meat nes") across polities for post-1986
#' commercial whaling moratorium anchor collapses, quantifies pre-1961 proxy
#' back-cast exposure (`LUH2_agriland`, `LUH2_SSM_agriland_pop`, and related
#' proxy sources from [build_primary_production()]), and compares four
#' counterfactual Policy-18 pre-1961 back-cast regimes without altering any
#' published production defaults (`whep#1538`).
#'
#' Under FAO (1994, *Definition and Classification of Commodities*, chapter 17,
#' p. 92), item `1166` is defined as `"MEAT NES. Including frog legs, marine
#' mammals, etc."`. In whaling nations its 1961 anchor is dominated by whale
#' meat: for Japan, FAOSTAT records `193 kt` in 1963 against `186,501 t` of
#' whale meat in Japanese statistics (Shapiro 1965, *The Fisheries of Japan*,
#' US Fish and Wildlife Service Circular 233, Table 8, p. 13). Extending that
#' 1961 anchor back to 1850 with agricultural land or population proxies carries
#' marine-mammal tonnage back in proportion to terrestrial farmland.
#'
#' The default screening cutoff `thresholds$collapse_ratio = 0.25` (a drop of at
#' least 75 percent into the post-moratorium window) is an assumed, unverified
#' heuristic, not a sourced marine-share estimator. Use
#' `thresholds$flagged_polities` to evaluate an explicit curated polity list
#' alongside or instead of automated threshold screening.
#'
#' @details
#' For each polity present for `item_code`, annual totals are summed over finite
#' observations (filtered to `"tonnes"` when `unit` contains `"tonnes"`, and
#' checked via `.abort_if_units_mixed()` otherwise). Pre-1961 proxy rows are
#' rows inside `thresholds$backcast_window` (default `c(1850L, 1960L)`) whose
#' `source` matches `.is_meat_nes_proxy_source()` (or all rows in that window
#' when `source` is absent). Observed pre-1961 rows (non-proxy `source`) and
#' rows outside `backcast_window` are always kept unchanged across all four
#' regimes (Policy 8).
#'
#' Each polity's post-moratorium terrestrial baseline (`post_baseline`) is the
#' mean (`baseline_stat = "mean"`, default) or median (`baseline_stat =
#' "median"`) annual value in `thresholds$post_window` (default
#' `c(1987L, 2000L)`). When `anchor_1961 > 0` and `post_baseline` is observed,
#' the implied terrestrial share at the 1961 anchor is
#' `terrestrial_share = min(1, max(0, post_baseline / anchor_1961))`,
#' yielding the exact decomposition
#' `anchor_1961 = implied_terrestrial_1961 + implied_marine_excess_1961`.
#'
#' Four Policy-18 regimes are compared in `policy_comparison`, and the active
#' `policy` populates `polities$pre_1961_policy_mass` and `rows$value_adjusted`:
#' - `"agriland"` (default, Policy 18 baseline): retains all pre-1961 proxy
#'   back-cast rows unchanged (`scale = 1`).
#' - `"post_moratorium_anchor"`: rescales pre-1961 proxy rows of flagged
#'   polities by `terrestrial_share` (or `0` if a force-flagged polity lacks an
#'   observed baseline), retaining unflagged polities unchanged.
#' - `"no_backcast_flagged"`: omits pre-1961 proxy rows of flagged polities
#'   (`scale = 0`, `kept_row = FALSE`), preserving unflagged terrestrial
#'   producers (such as France, India, and Ethiopia).
#' - `"no_backcast_all"`: omits pre-1961 proxy rows of every polity for
#'   `item_code`, matching `build_primary_production(meat_nes_backcast =
#'   "none")`.
#'
#' Across all non-negative proxy inputs, exact conservation and ordering hold:
#' `0 <= no_backcast_all <= no_backcast_flagged <= post_moratorium_anchor <=
#' agriland`.
#'
#' @param production Data frame, tibble, or `data.table` of production rows
#'   with columns `year`, `item_prod_code`, `value`, and a territorial key
#'   (`polity_code`, `reporting_polity_code`, or `area_code`). Optional `unit`
#'   and `source` columns separate mass units and proxy back-cast rows from
#'   observed historical records.
#' @param policy Character scalar selecting the active Policy-18 regime for
#'   `polities` and `rows`: one of `"agriland"` (default),
#'   `"post_moratorium_anchor"`, `"no_backcast_flagged"`, or
#'   `"no_backcast_all"`.
#' @param baseline_stat Character scalar selecting the post-moratorium summary
#'   statistic for `post_baseline`: `"mean"` (default) or `"median"`.
#' @param item_code Integer scalar. FAOSTAT production item code to audit.
#'   Default `1166L` ("Meat nes").
#' @param thresholds Named list overriding screening and window parameters:
#'   - `collapse_ratio`: Finite number in `(0, 1]` giving the maximum
#'     post-moratorium to pre-moratorium ratio flagged as a collapse. Assumed,
#'     unverified screening heuristic; default `0.25`.
#'   - `min_anchor_value`: Non-negative finite number giving the minimum
#'     `anchor_1961` or `peak_1961_1970` required before flagging, in the units
#'     of `production$value`. Default `0`.
#'   - `pre_peak_window`: Length-2 integer vector `c(start, end)` defining the
#'     pre-moratorium peak and mean window. Default `c(1961L, 1970L)`.
#'   - `post_window`: Length-2 integer vector `c(start, end)` defining the
#'     post-moratorium baseline window. Default `c(1987L, 2000L)`.
#'   - `backcast_window`: Length-2 integer vector `c(start, end)` defining the
#'     pre-1961 proxy back-cast window. Default `c(1850L, 1960L)`.
#'   - `flag_on`: Character scalar, `"anchor_or_peak"` (default) or
#'     `"anchor_only"`, controlling whether a collapse from the pre-moratorium
#'     peak flags a polity whose 1961 anchor was lower (such as Norway).
#'   - `flagged_polities`: Optional character vector of `polity_code` values.
#'     When non-`NULL`, overrides automated collapse screening so callers can
#'     benchmark an explicit whaling-polity allowlist. Default `NULL`.
#'
#' @return A named list of four tibbles, each preserving restricted-input
#'   provenance via [whep_carry_access()]:
#'   - `polities`: One row per polity present for `item_code`, carrying anchor
#'     and seam levels (`anchor_1961`, `seam_1960_value`), `peak_1961_1970`,
#'     `mean_1961_1970`, `post_mean`, `post_median`, `post_baseline`, `n_post`,
#'     drop ratios (`drop_ratio_anchor`, `drop_ratio_peak`), 1961 anchor
#'     decomposition (`terrestrial_share`, `implied_terrestrial_1961`,
#'     `implied_marine_excess_1961`), pre-1961 proxy and observed exposure,
#'     `moratorium_collapse_flag`, `flag_reason`, and active-policy totals and
#'     deltas.
#'   - `rows`: Per-observation table for `item_code` with `value_agriland`,
#'     `value_adjusted`, `delta_value`, `kept_row`, `is_pre_1961_proxy`,
#'     `moratorium_collapse_flag`, and `method_meat_nes_backcast`.
#'   - `policy_comparison`: Four-row table comparing `"agriland"`,
#'     `"post_moratorium_anchor"`, `"no_backcast_flagged"`, and
#'     `"no_backcast_all"` on affected polities, row counts, pre-1961 proxy and
#'     observed mass, deltas against `"agriland"`, and flagged/unflagged splits.
#'   - `summary`: One-row global rollup of polity counts, 1961 anchor and
#'     implied marine excess, total and flagged pre-1961 proxy mass, and
#'     active-policy delta.
#'
#' @seealso [diagnose_meat_nes_backcast()], [build_primary_production()]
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
#'   1960L, "NOR-1800-2025", 1166L,           "tonnes", 4.3,    "LUH2_agriland",
#'   1961L, "NOR-1800-2025", 1166L,           "tonnes", 4.8,    "FAOSTAT_prod",
#'   1963L, "NOR-1800-2025", 1166L,           "tonnes", 27.7,   "FAOSTAT_prod",
#'   1987L, "NOR-1800-2025", 1166L,           "tonnes", 2.8,    "FAOSTAT_prod",
#'   2000L, "NOR-1800-2025", 1166L,           "tonnes", 1.3,    "FAOSTAT_prod",
#'   1960L, "FRA-1919-2025", 1166L,           "tonnes", 138,    "LUH2_agriland",
#'   1961L, "FRA-1919-2025", 1166L,           "tonnes", 140,    "FAOSTAT_prod",
#'   1987L, "FRA-1919-2025", 1166L,           "tonnes", 178,    "FAOSTAT_prod"
#' )
#' res <- compare_meat_nes_policies(prod_ex, policy = "post_moratorium_anchor")
#' res$policy_comparison[, c(
#'   "policy",
#'   "pre_1961_proxy_mass",
#'   "delta_vs_agriland",
#'   "retained_share_of_agriland"
#' )]
compare_meat_nes_policies <- function(
  production,
  policy = c(
    "agriland",
    "post_moratorium_anchor",
    "no_backcast_flagged",
    "no_backcast_all"
  ),
  baseline_stat = c("mean", "median"),
  item_code = 1166L,
  thresholds = list()
) {
  policy <- rlang::arg_match(policy)
  baseline_stat <- rlang::arg_match(baseline_stat)
  cfg <- .mnp_validate_inputs(
    production = production,
    item_code = item_code,
    thresholds = thresholds
  )
  pol_df <- .ensure_polity_key(production)

  code_int <- suppressWarnings(as.integer(pol_df[["item_prod_code"]]))
  yr_int <- suppressWarnings(as.integer(pol_df[["year"]]))
  val_num <- suppressWarnings(as.numeric(pol_df[["value"]]))
  pol_chr <- as.character(pol_df[["polity_code"]])

  keep <- !is.na(code_int) &
    code_int == cfg$item_code &
    !is.na(pol_chr) &
    nzchar(pol_chr) &
    !is.na(yr_int) &
    is.finite(val_num)
  if (!any(keep)) {
    return(.mnp_empty_result(
      production = production,
      policy = policy,
      baseline_stat = baseline_stat,
      cfg = cfg
    ))
  }

  keep <- .mnp_filter_units(pol_df, keep)
  if (!any(keep)) {
    return(.mnp_empty_result(
      production = production,
      policy = policy,
      baseline_stat = baseline_stat,
      cfg = cfg
    ))
  }

  sub_pol <- pol_chr[keep]
  sub_yr <- yr_int[keep]
  sub_val <- val_num[keep]
  has_src <- rlang::has_name(pol_df, "source")
  sub_src <- if (has_src) {
    as.character(pol_df[["source"]][keep])
  } else {
    rep(NA_character_, sum(keep))
  }

  in_bc <- sub_yr >= cfg$backcast_window[1L] &
    sub_yr <= cfg$backcast_window[2L]
  is_proxy <- if (has_src) {
    in_bc & .is_meat_nes_proxy_source(sub_src)
  } else {
    in_bc
  }
  is_pre_obs <- in_bc & !is_proxy

  pol_tbl <- .mnp_build_polities(
    pol_chr = sub_pol,
    yr_int = sub_yr,
    val_num = sub_val,
    is_proxy = is_proxy,
    is_pre_obs = is_pre_obs,
    policy = policy,
    baseline_stat = baseline_stat,
    cfg = cfg
  )
  rows_tbl <- .mnp_build_rows(
    pol_chr = sub_pol,
    yr_int = sub_yr,
    val_num = sub_val,
    src_chr = sub_src,
    is_proxy = is_proxy,
    pol_tbl = pol_tbl,
    policy = policy,
    item_code = cfg$item_code
  )
  comp_tbl <- .mnp_build_comparison(
    pol_tbl = pol_tbl,
    policy = policy
  )
  summ_tbl <- .mnp_build_summary(
    pol_tbl = pol_tbl,
    policy = policy,
    baseline_stat = baseline_stat,
    cfg = cfg
  )

  list(
    polities = whep_carry_access(pol_tbl, production),
    rows = whep_carry_access(rows_tbl, production),
    policy_comparison = whep_carry_access(comp_tbl, production),
    summary = whep_carry_access(summ_tbl, production)
  )
}

# -- Private validation and window helpers ------------------------------------

.mnp_default_thresholds <- function() {
  list(
    collapse_ratio = 0.25,
    min_anchor_value = 0,
    pre_peak_window = c(1961L, 1970L),
    post_window = c(1987L, 2000L),
    backcast_window = c(1850L, 1960L),
    flag_on = "anchor_or_peak",
    flagged_polities = NULL
  )
}

.mnp_validate_window <- function(val, nm) {
  if (
    !is.numeric(val) ||
      length(val) != 2L ||
      any(!is.finite(val)) ||
      any(abs(val) > .Machine$integer.max) ||
      any(val != as.integer(val)) ||
      val[1L] > val[2L]
  ) {
    cli::cli_abort(
      "{.field thresholds${nm}} must be an ordered length-2 integer vector \\
       {.code c(start, end)}.",
      class = "whep_error_meat_nes_policy"
    )
  }
  as.integer(val)
}

.mnp_validate_inputs <- function(production, item_code, thresholds) {
  if (!is.data.frame(production)) {
    cli::cli_abort(
      "{.arg production} must be a data frame.",
      class = "whep_error_meat_nes_policy"
    )
  }
  req_cols <- c("year", "item_prod_code", "value")
  missing_cols <- req_cols[!rlang::has_name(production, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg production} is missing required column{?s}: \\
       {.field {missing_cols}}.",
      class = "whep_error_meat_nes_policy"
    )
  }
  if (
    !is.numeric(item_code) ||
      length(item_code) != 1L ||
      !is.finite(item_code) ||
      abs(item_code) > .Machine$integer.max ||
      item_code != as.integer(item_code)
  ) {
    cli::cli_abort(
      "{.arg item_code} must be a single finite integer.",
      class = "whep_error_meat_nes_policy"
    )
  }
  if (!is.list(thresholds)) {
    cli::cli_abort(
      "{.arg thresholds} must be a named list.",
      class = "whep_error_meat_nes_policy"
    )
  }

  defaults <- .mnp_default_thresholds()
  if (length(thresholds) > 0L) {
    th_names <- names(thresholds)
    if (is.null(th_names) || any(!nzchar(th_names))) {
      cli::cli_abort(
        "Every entry in {.arg thresholds} must be named.",
        class = "whep_error_meat_nes_policy"
      )
    }
    unknown <- setdiff(th_names, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "Unknown {.arg thresholds} entr{?y/ies}: {.field {unknown}}.",
        class = "whep_error_meat_nes_policy"
      )
    }
    defaults[th_names] <- thresholds[th_names]
  }

  cr <- defaults$collapse_ratio
  if (
    !is.numeric(cr) ||
      length(cr) != 1L ||
      !is.finite(cr) ||
      cr <= 0 ||
      cr > 1
  ) {
    cli::cli_abort(
      "{.field thresholds$collapse_ratio} must be a finite number in (0, 1].",
      class = "whep_error_meat_nes_policy"
    )
  }
  mav <- defaults$min_anchor_value
  if (
    !is.numeric(mav) ||
      length(mav) != 1L ||
      !is.finite(mav) ||
      mav < 0
  ) {
    cli::cli_abort(
      "{.field thresholds$min_anchor_value} must be a single non-negative \\
       finite number.",
      class = "whep_error_meat_nes_policy"
    )
  }

  flag_on <- defaults$flag_on
  flag_on <- rlang::arg_match(
    flag_on,
    values = c("anchor_or_peak", "anchor_only"),
    error_arg = "thresholds$flag_on"
  )

  fp <- defaults$flagged_polities
  if (!is.null(fp)) {
    if (!is.character(fp) || anyNA(fp)) {
      cli::cli_abort(
        "{.field thresholds$flagged_polities} must be `NULL` or a character \\
         vector with no `NA` values.",
        class = "whep_error_meat_nes_policy"
      )
    }
    fp <- unique(fp[nzchar(fp)])
  }

  list(
    item_code = as.integer(item_code),
    collapse_ratio = as.numeric(cr),
    min_anchor_value = as.numeric(mav),
    pre_peak_window = .mnp_validate_window(
      defaults$pre_peak_window,
      "pre_peak_window"
    ),
    post_window = .mnp_validate_window(defaults$post_window, "post_window"),
    backcast_window = .mnp_validate_window(
      defaults$backcast_window,
      "backcast_window"
    ),
    flag_on = flag_on,
    flagged_polities = fp
  )
}

.mnp_filter_units <- function(pol_df, keep) {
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

# -- Private aggregation and regime calculators -------------------------------

.mnp_policy_scale <- function(policy, flagged, terr_share) {
  if (identical(policy, "agriland")) {
    return(rep(1, length(flagged)))
  }
  if (identical(policy, "no_backcast_all")) {
    return(rep(0, length(flagged)))
  }
  if (identical(policy, "no_backcast_flagged")) {
    return(dplyr::if_else(flagged, 0, 1))
  }
  safe_share <- dplyr::if_else(is.na(terr_share), 0, terr_share)
  dplyr::if_else(flagged, safe_share, 1)
}

.mnp_window_stat <- function(ann_pol, ann_yr, ann_sum, pols, win, fn) {
  out <- rep(NA_real_, length(pols))
  idx <- ann_yr >= win[1L] & ann_yr <= win[2L]
  if (!any(idx)) {
    return(out)
  }
  sp <- split(unname(ann_sum[idx]), ann_pol[idx])
  vals <- vapply(sp, fn, numeric(1L))
  out[match(names(vals), pols)] <- vals
  out
}

.mnp_build_polities <- function(
  pol_chr,
  yr_int,
  val_num,
  is_proxy,
  is_pre_obs,
  policy,
  baseline_stat,
  cfg
) {
  ann_key <- paste(pol_chr, yr_int, sep = "\x1f")
  ann_sum <- rowsum(val_num, ann_key, reorder = FALSE)[, 1L]
  ann_first <- match(names(ann_sum), ann_key)
  ann_pol <- pol_chr[ann_first]
  ann_yr <- yr_int[ann_first]

  pols <- unique(pol_chr)
  n_pol <- length(pols)

  anchor_1961 <- rep(NA_real_, n_pol)
  idx_61 <- ann_yr == 1961L
  if (any(idx_61)) {
    anchor_1961[match(ann_pol[idx_61], pols)] <- unname(ann_sum[idx_61])
  }

  seam_1960 <- rep(NA_real_, n_pol)
  idx_60 <- is_proxy & yr_int == cfg$backcast_window[2L]
  if (any(idx_60)) {
    s60 <- rowsum(val_num[idx_60], pol_chr[idx_60], reorder = FALSE)[, 1L]
    seam_1960[match(names(s60), pols)] <- unname(s60)
  }

  peak_pre <- .mnp_window_stat(
    ann_pol,
    ann_yr,
    ann_sum,
    pols,
    cfg$pre_peak_window,
    max
  )
  mean_pre <- .mnp_window_stat(
    ann_pol,
    ann_yr,
    ann_sum,
    pols,
    cfg$pre_peak_window,
    mean
  )
  post_mean <- .mnp_window_stat(
    ann_pol,
    ann_yr,
    ann_sum,
    pols,
    cfg$post_window,
    mean
  )
  post_med <- .mnp_window_stat(
    ann_pol,
    ann_yr,
    ann_sum,
    pols,
    cfg$post_window,
    stats::median
  )

  n_post <- integer(n_pol)
  idx_post <- ann_yr >= cfg$post_window[1L] & ann_yr <= cfg$post_window[2L]
  if (any(idx_post)) {
    n_post <- as.integer(tabulate(
      match(ann_pol[idx_post], pols),
      nbins = n_pol
    ))
  }

  post_base <- if (identical(baseline_stat, "mean")) post_mean else post_med

  pre_proxy_mass <- numeric(n_pol)
  pre_proxy_rows <- integer(n_pol)
  if (any(is_proxy)) {
    pr_pol <- pol_chr[is_proxy]
    pr_sum <- rowsum(val_num[is_proxy], pr_pol, reorder = FALSE)[, 1L]
    pre_proxy_mass[match(names(pr_sum), pols)] <- unname(pr_sum)
    pre_proxy_rows <- as.integer(tabulate(match(pr_pol, pols), nbins = n_pol))
  }

  pre_obs_mass <- numeric(n_pol)
  if (any(is_pre_obs)) {
    po_pol <- pol_chr[is_pre_obs]
    po_sum <- rowsum(val_num[is_pre_obs], po_pol, reorder = FALSE)[, 1L]
    pre_obs_mass[match(names(po_sum), pols)] <- unname(po_sum)
  }

  drop_anchor <- dplyr::if_else(
    !is.na(anchor_1961) & anchor_1961 > 0 & !is.na(post_base),
    post_base / anchor_1961,
    NA_real_
  )
  drop_peak <- dplyr::if_else(
    !is.na(peak_pre) & peak_pre > 0 & !is.na(post_base),
    post_base / peak_pre,
    NA_real_
  )

  terr_share <- dplyr::if_else(
    !is.na(anchor_1961) & anchor_1961 > 0 & !is.na(post_base),
    pmin(1, pmax(0, post_base / anchor_1961)),
    NA_real_
  )
  imp_terr_61 <- dplyr::if_else(
    !is.na(terr_share),
    anchor_1961 * terr_share,
    NA_real_
  )
  imp_mar_61 <- dplyr::if_else(
    !is.na(imp_terr_61),
    anchor_1961 - imp_terr_61,
    NA_real_
  )

  flags <- .mnp_classify_flags(
    pols = pols,
    anchor_1961 = anchor_1961,
    peak_pre = peak_pre,
    n_post = n_post,
    drop_anchor = drop_anchor,
    drop_peak = drop_peak,
    cfg = cfg
  )

  scale_active <- .mnp_policy_scale(
    policy = policy,
    flagged = flags$flag,
    terr_share = terr_share
  )
  pol_mass <- pre_proxy_mass * scale_active
  delta_mass <- pol_mass - pre_proxy_mass

  ord <- order(
    !flags$flag,
    -pre_proxy_mass,
    -dplyr::coalesce(anchor_1961, -Inf),
    pols
  )

  tibble::tibble(
    polity_code = pols[ord],
    anchor_1961 = anchor_1961[ord],
    seam_1960_value = seam_1960[ord],
    peak_1961_1970 = peak_pre[ord],
    mean_1961_1970 = mean_pre[ord],
    post_mean = post_mean[ord],
    post_median = post_med[ord],
    post_baseline = post_base[ord],
    n_post = n_post[ord],
    drop_ratio_anchor = drop_anchor[ord],
    drop_ratio_peak = drop_peak[ord],
    terrestrial_share = terr_share[ord],
    implied_terrestrial_1961 = imp_terr_61[ord],
    implied_marine_excess_1961 = imp_mar_61[ord],
    pre_1961_backcast_rows = pre_proxy_rows[ord],
    pre_1961_backcast_mass = pre_proxy_mass[ord],
    pre_1961_observed_mass = pre_obs_mass[ord],
    moratorium_collapse_flag = flags$flag[ord],
    flag_reason = flags$reason[ord],
    policy_scale_factor = scale_active[ord],
    pre_1961_policy_mass = pol_mass[ord],
    delta_pre_1961_mass = delta_mass[ord]
  )
}

.mnp_classify_flags <- function(
  pols,
  anchor_1961,
  peak_pre,
  n_post,
  drop_anchor,
  drop_peak,
  cfg
) {
  if (!is.null(cfg$flagged_polities)) {
    fl <- pols %in% cfg$flagged_polities
    rsn <- dplyr::if_else(fl, "override_list", "unflagged")
    return(list(flag = fl, reason = rsn))
  }

  has_post <- n_post > 0L
  min_v <- cfg$min_anchor_value
  cr <- cfg$collapse_ratio
  anchor_ok <- !is.na(anchor_1961) & anchor_1961 > min_v
  peak_ok <- !is.na(peak_pre) & peak_pre > min_v

  hit_anc <- has_post & anchor_ok & !is.na(drop_anchor) & drop_anchor <= cr
  hit_pk <- if (identical(cfg$flag_on, "anchor_or_peak")) {
    has_post & peak_ok & !is.na(drop_peak) & drop_peak <= cr
  } else {
    rep(FALSE, length(pols))
  }

  fl <- hit_anc | hit_pk
  rsn <- dplyr::case_when(
    hit_anc & hit_pk ~ "anchor_and_peak",
    hit_anc ~ "anchor_only",
    hit_pk ~ "peak_only",
    TRUE ~ "unflagged"
  )
  list(flag = fl, reason = rsn)
}

.mnp_build_rows <- function(
  pol_chr,
  yr_int,
  val_num,
  src_chr,
  is_proxy,
  pol_tbl,
  policy,
  item_code
) {
  idx <- match(pol_chr, pol_tbl$polity_code)
  row_flag <- pol_tbl$moratorium_collapse_flag[idx]
  row_scale <- dplyr::if_else(
    is_proxy,
    pol_tbl$policy_scale_factor[idx],
    1
  )
  val_adj <- val_num * row_scale
  kept <- if (identical(policy, "no_backcast_all")) {
    !is_proxy
  } else if (identical(policy, "no_backcast_flagged")) {
    !(is_proxy & row_flag)
  } else {
    rep(TRUE, length(val_num))
  }
  method_stamp <- dplyr::if_else(is_proxy, policy, "observed")

  tibble::tibble(
    polity_code = pol_chr,
    year = yr_int,
    item_prod_code = rep(as.integer(item_code), length(pol_chr)),
    source = src_chr,
    is_pre_1961_proxy = is_proxy,
    moratorium_collapse_flag = row_flag,
    value_agriland = val_num,
    value_adjusted = val_adj,
    delta_value = val_adj - val_num,
    kept_row = kept,
    method_meat_nes_backcast = method_stamp
  )
}

.mnp_compare_one <- function(
  pol_nm,
  pol_tbl,
  selected_policy,
  base_mass,
  obs_mass
) {
  fl <- pol_tbl$moratorium_collapse_flag
  proxy_m <- pol_tbl$pre_1961_backcast_mass
  proxy_r <- pol_tbl$pre_1961_backcast_rows
  sc <- .mnp_policy_scale(pol_nm, fl, pol_tbl$terrestrial_share)
  adj_m <- proxy_m * sc
  tot_m <- sum(adj_m)
  delta_m <- tot_m - base_mass
  pct_d <- if (base_mass > 0) 100 * delta_m / base_mass else NA_real_
  ret_sh <- if (base_mass > 0) tot_m / base_mass else NA_real_

  omitted_pol <- if (identical(pol_nm, "no_backcast_all")) {
    rep(TRUE, length(fl))
  } else if (identical(pol_nm, "no_backcast_flagged")) {
    fl
  } else {
    rep(FALSE, length(fl))
  }
  n_omit <- as.integer(sum(proxy_r[omitted_pol]))
  n_kept <- as.integer(sum(proxy_r) - n_omit)
  changed_pol <- (proxy_r > 0L) & (abs(sc - 1) > 1e-12 | omitted_pol)
  n_adj <- as.integer(sum(proxy_r[changed_pol & !omitted_pol]))

  tibble::tibble(
    policy = pol_nm,
    n_polities_affected = as.integer(sum(changed_pol)),
    n_proxy_rows_kept = n_kept,
    n_proxy_rows_adjusted = n_adj,
    n_proxy_rows_omitted = n_omit,
    pre_1961_proxy_mass = tot_m,
    pre_1961_observed_mass = obs_mass,
    pre_1961_total_mass = tot_m + obs_mass,
    delta_vs_agriland = delta_m,
    pct_delta_vs_agriland = pct_d,
    retained_share_of_agriland = ret_sh,
    unflagged_proxy_mass = sum(adj_m[!fl]),
    flagged_proxy_mass = sum(adj_m[fl]),
    is_selected = identical(pol_nm, selected_policy)
  )
}

.mnp_build_comparison <- function(pol_tbl, policy) {
  policies <- c(
    "agriland",
    "post_moratorium_anchor",
    "no_backcast_flagged",
    "no_backcast_all"
  )
  base_mass <- sum(pol_tbl$pre_1961_backcast_mass)
  obs_mass <- sum(pol_tbl$pre_1961_observed_mass)
  rows <- lapply(
    policies,
    .mnp_compare_one,
    pol_tbl = pol_tbl,
    selected_policy = policy,
    base_mass = base_mass,
    obs_mass = obs_mass
  )
  dplyr::bind_rows(rows)
}

.mnp_build_summary <- function(pol_tbl, policy, baseline_stat, cfg) {
  fl <- pol_tbl$moratorium_collapse_flag
  tot_proxy <- sum(pol_tbl$pre_1961_backcast_mass)
  fl_proxy <- sum(pol_tbl$pre_1961_backcast_mass[fl])
  sel_proxy <- sum(pol_tbl$pre_1961_policy_mass)
  tibble::tibble(
    item_code = cfg$item_code,
    selected_policy = policy,
    baseline_stat = baseline_stat,
    collapse_ratio_threshold = cfg$collapse_ratio,
    min_anchor_value = cfg$min_anchor_value,
    n_polities = nrow(pol_tbl),
    n_flagged = as.integer(sum(fl)),
    total_anchor_1961 = sum(pol_tbl$anchor_1961, na.rm = TRUE),
    flagged_anchor_1961 = sum(pol_tbl$anchor_1961[fl], na.rm = TRUE),
    flagged_marine_excess_1961 = sum(
      pol_tbl$implied_marine_excess_1961[fl],
      na.rm = TRUE
    ),
    total_pre_1961_proxy_mass = tot_proxy,
    flagged_pre_1961_proxy_mass = fl_proxy,
    unflagged_pre_1961_proxy_mass = tot_proxy - fl_proxy,
    flagged_share_of_proxy = if (tot_proxy > 0) {
      fl_proxy / tot_proxy
    } else {
      NA_real_
    },
    selected_pre_1961_proxy_mass = sel_proxy,
    selected_delta_vs_agriland = sel_proxy - tot_proxy,
    pre_1961_observed_mass = sum(pol_tbl$pre_1961_observed_mass)
  )
}

.mnp_empty_result <- function(production, policy, baseline_stat, cfg) {
  pol_tbl <- tibble::tibble(
    polity_code = character(),
    anchor_1961 = numeric(),
    seam_1960_value = numeric(),
    peak_1961_1970 = numeric(),
    mean_1961_1970 = numeric(),
    post_mean = numeric(),
    post_median = numeric(),
    post_baseline = numeric(),
    n_post = integer(),
    drop_ratio_anchor = numeric(),
    drop_ratio_peak = numeric(),
    terrestrial_share = numeric(),
    implied_terrestrial_1961 = numeric(),
    implied_marine_excess_1961 = numeric(),
    pre_1961_backcast_rows = integer(),
    pre_1961_backcast_mass = numeric(),
    pre_1961_observed_mass = numeric(),
    moratorium_collapse_flag = logical(),
    flag_reason = character(),
    policy_scale_factor = numeric(),
    pre_1961_policy_mass = numeric(),
    delta_pre_1961_mass = numeric()
  )
  rows_tbl <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_prod_code = integer(),
    source = character(),
    is_pre_1961_proxy = logical(),
    moratorium_collapse_flag = logical(),
    value_agriland = numeric(),
    value_adjusted = numeric(),
    delta_value = numeric(),
    kept_row = logical(),
    method_meat_nes_backcast = character()
  )
  comp_tbl <- .mnp_build_comparison(pol_tbl, policy = policy)
  summ_tbl <- .mnp_build_summary(
    pol_tbl = pol_tbl,
    policy = policy,
    baseline_stat = baseline_stat,
    cfg = cfg
  )
  list(
    polities = whep_carry_access(pol_tbl, production),
    rows = whep_carry_access(rows_tbl, production),
    policy_comparison = whep_carry_access(comp_tbl, production),
    summary = whep_carry_access(summ_tbl, production)
  )
}

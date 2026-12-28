#' Build multi-regional input-output model.
#'
#' @description
#' Construct a multi-regional input-output (MRIO) model from
#' supply-use tables, bilateral trade, and commodity balance
#' sheets. Uses the industry technology assumption to derive
#' symmetric product-by-product tables.
#'
#' The resulting matrices follow the FABIO methodology
#' (Bruckner et al., 2019). Rows and columns of `Z` represent
#' (country, item) pairs. Each entry `Z[i,j]` gives the
#' intermediate flow from sector `i` to sector `j`.
#'
#' @param supply_use Tibble from [build_supply_use()]. By default,
#'   this function calls [build_supply_use()] internally. Must have
#'   columns: `year`, `polity_code`, `proc_group`, `proc_cbs_code`,
#'   `item_cbs_code`, `type`, `value`.
#' @param bilateral_trade Tibble from [get_bilateral_trade()]. By
#'   default, this function calls [get_bilateral_trade()]
#'   internally. Must have columns: `year`, `item_cbs_code`,
#'   `bilateral_trade` (list-column of matrices) or long-format
#'   `year`, `polity_code`, `partner_polity_code`, `item_cbs_code`, `value`.
#' @param cbs Tibble from [get_wide_cbs()]. By default, this
#'   function calls [get_wide_cbs()] internally. Must have
#'   columns: `year`, `polity_code`, `item_cbs_code`, `production`,
#'   `export`, `stock_withdrawal`, `stock_addition`,
#'   plus final demand columns (`food`, `other_uses`). `import` is read
#'   when `bilateral_trade` is `NULL` (by [get_bilateral_trade()],
#'   which balances the trade matrices against it) or when
#'   `gap_reconciliation` is not `"none"`. `year`, `polity_code`
#'   and `item_cbs_code` must hold no `NA`, here and in `supply_use`: a row
#'   with a missing code cannot be placed in the model.
#' @param years Numeric vector of years to compute, or NULL.
#'   If NULL, computes all years in the intersection of
#'   available data across inputs. If specified, must be
#'   a subset of available years.
#' @param endogenize_losses Logical. Losses and tourist consumption are
#'   final demand categories whenever `cbs` carries them, as in FABIO's
#'   final demand labels; the statistical `residuals` and
#'   `balance_discrepancy` never are. If `TRUE`,
#'   losses are moved from final demand to the diagonal of `Z` (self-use),
#'   following the FABIO convention, and the `losses` column is removed from
#'   Y and `fd_labels`. A `cbs` with no `losses` column warns and builds the
#'   same model as `FALSE`. Defaults to `FALSE`.
#' @param method Co-product allocation method. `"mass"` (default) splits a
#'   multi-output process's inputs across its products by physical mass;
#'   `"value"` splits them by economic value (mass times export price), so
#'   high-value co-products (e.g. oil over cake, meat over hides) carry a larger
#'   share of upstream pressures. A process whose co-products lack usable prices
#'   falls back to mass.
#' @param prices Optional tibble of item prices as from [build_cbs_prices()]
#'   (`year`, `element`, `item_cbs_code`, `price`). Used only when
#'   `method = "value"`; built automatically when `NULL`.
#' @param trade_recovery One of `"byproduct_residual"` (default),
#'   `"pass_through"`, `"net_import"` or `"none"`, selecting
#'   the CBS every internally built input is derived from — the wide CBS, the
#'   processing coefficients, the supply-use tables, the bilateral trade
#'   matrices and the prices. See [build_commodity_balances()] for what each
#'   method does. It has no effect on an input supplied directly, so a `cbs`
#'   built with one method and the rest left to build under another is the
#'   caller's to avoid; pass the same value everywhere.
#' @param stock_coverage What to do with CBS rows whose stock change is
#'   unobserved (`NA` `stock_addition`/`stock_withdrawal`), which is every
#'   key FAOSTAT does not report one for. `"known_flows"` (default) books no
#'   inventory for them and warns, as FABIO does; `"abort"` refuses. The
#'   choice is returned in the `method_stock_coverage` column and the rows in
#'   the `unknown_stock_accounts` attribute.
#' @param gap_reconciliation How to handle negative physical supply-use gaps
#'   in `cbs` (keys where total domestic physical uses exceed available
#'   physical supply `production + import + stock_withdrawal - export`,
#'   leaving uses with no physical origin; see `whep#1625`). One of:
#'   - `"none"` (default): keep source uses unmodified, preserving bit-for-bit
#'     parity with the unreconciled IO model.
#'   - `"fabio"`: absorb negative physical gaps sequentially following FABIO
#'     (`fineprint-global/fabio@66a9298`, `R/03_1b_balance_cbs.R:384-468`)
#'     without turning any use negative: (1) `stock_addition`,
#'     (2) `other_uses`, (3) `processing`, then (4) remaining positive domestic
#'     uses (`food`, `feed`, `seed`, `losses`, `tourist_consumption`,
#'     `processing_primary`) proportionally. Reductions in `processing`, `seed`
#'     and `feed` are propagated proportionally into the matching `supply_use`
#'     `use` rows.
#'   - `"processing_cap"`: trim only `processing` overrun by
#'     `min(deficit, processing)` (and scale matching `supply_use` processing
#'     `use` rows), leaving all other uses untouched.
#'
#'   Non-deficit keys are untouched, and unobserved (`NA`) stock accounts
#'   remain `NA`. Recorded in the `method_gap_reconciliation` column.
#'
#' @return A tibble with one row per year and list-columns:
#'   - `Z`: Inter-industry flow matrix (product-by-product).
#'   - `Y`: Final demand matrix.
#'   - `X`: Total output vector.
#'   - `method_stock_coverage`: the `stock_coverage` choice.
#'   - `method_gap_reconciliation`: the `gap_reconciliation` choice.
#'   - `labels`: Tibble mapping row/column indices to
#'     `polity_code`, `item_cbs_code`, and reporting polity metadata.
#'   - `fd_labels`: Tibble mapping each Y column to its
#'     `polity_code` (consuming polity), `fd_col` (demand
#'     category, e.g. `"food"`), and reporting polity metadata. Pass to
#'     [compute_footprint()] as `fd_labels` to get a
#'     `target_fd` column in the footprint output.
#'
#' @export
#'
#' @examples
#' su <- build_supply_use(example = TRUE)
#' btd <- get_bilateral_trade(example = TRUE)
#' cbs <- get_wide_cbs(example = TRUE)
#' build_io_model(su, btd, cbs)
build_io_model <- function(
  supply_use = NULL,
  bilateral_trade = NULL,
  cbs = NULL,
  years = NULL,
  endogenize_losses = FALSE,
  method = c("mass", "value"),
  prices = NULL,
  trade_recovery = .cbs_trade_recovery_choices(),
  stock_coverage = c("known_flows", "abort"),
  gap_reconciliation = c("none", "fabio", "processing_cap")
) {
  stock_coverage <- rlang::arg_match(stock_coverage)
  gap_reconciliation <- rlang::arg_match(gap_reconciliation)
  method <- rlang::arg_match(method)
  trade_recovery <- rlang::arg_match(trade_recovery)
  if (!is.null(years) && !is.numeric(years)) {
    cli::cli_abort(
      "{.arg years} must be numeric or NULL."
    )
  }
  if (!is.null(years) && any(!is.finite(years))) {
    cli::cli_abort(
      "{.arg years} must contain finite numeric values or be NULL."
    )
  }
  if (.io_should_build_sparse_years(years, supply_use, cbs)) {
    return(.build_io_sparse_years(
      supply_use = supply_use,
      bilateral_trade = bilateral_trade,
      cbs = cbs,
      years = years,
      endogenize_losses = endogenize_losses,
      method = method,
      prices = prices,
      trade_recovery = trade_recovery,
      stock_coverage = stock_coverage,
      gap_reconciliation = gap_reconciliation
    ))
  }
  if (
    !is.null(years) &&
      length(years) == 0L &&
      (is.null(cbs) || is.null(supply_use) || is.null(bilateral_trade))
  ) {
    if (method == "value") {
      .validate_io_prices(prices)
    }
    return(.io_empty_result(
      years = years,
      stock_coverage = stock_coverage,
      gap_reconciliation = gap_reconciliation,
      supply_use = supply_use,
      bilateral_trade = bilateral_trade,
      cbs = cbs,
      prices = prices
    ))
  }
  build_years <- if (is.null(years) || length(years) == 0L) {
    NULL
  } else {
    .build_years(years)
  }
  cbs_method <- .cbs_cache_method(trade_recovery)
  cbs_is_default <- is.null(cbs)

  # Build shared pipeline once when using defaults. The chain and its cache keys
  # are shared with get_wide_cbs()/get_processing_coefs() (see R/build_cache.R)
  # so the two paths cannot drift. Results are session-cached
  # (see ?whep_clear_cache). Derived tables are only cached when `cbs` is built
  # from defaults so custom caller `cbs` inputs never read or poison the cache.
  if (is.null(cbs) || is.null(supply_use)) {
    cbs_built <- .cached_cbs_built(build_years, trade_recovery)
    primary_prod <- .cached_cbs_primary_prod()
    primary_prod_build <- primary_prod |>
      .filter_years(build_years)

    if (is.null(cbs)) {
      cbs <- .cache_get(
        .cache_key("cbs_wide_io", build_years, cbs_method),
        .cbs_wide_core(cbs_built, primary_prod_build, build_years)
      )
    }

    if (is.null(supply_use)) {
      coeffs <- .cache_get(.cache_key("proc_coefs", build_years, cbs_method), {
        cli::cli_h1("Building processing coefficients")
        .build_proc_coefs_years(cbs_built, build_years)
      })

      supply_use <- .io_maybe_cache(
        cbs_is_default,
        .cache_key("supply_use", build_years, cbs_method),
        {
          cli::cli_h1("Building supply-use tables")
          cli::cli_progress_step("Reading crop residues")
          crop_residues <- get_primary_residues() |>
            .filter_years(build_years)
          cli::cli_progress_step("Building feed intake")
          feed_intake <- .build_redistribute_intake(
            grain = "national",
            demand_tier = "ipcc",
            feed_mode = "historical",
            production = primary_prod_build,
            cbs = cbs,
            years = build_years,
            format = "cbs"
          )

          cli::cli_progress_step("Assembling supply-use tables")
          .build_supply_use_from_inputs(
            items_prod = whep::items_prod,
            items_cbs = whep::items_cbs,
            coeffs = coeffs,
            cbs = cbs,
            crop_residues = crop_residues,
            primary_prod = primary_prod_build,
            feed_intake = feed_intake
          )
        }
      )
    }
  }

  if (is.null(bilateral_trade)) {
    bilateral_trade <- .io_maybe_cache(
      cbs_is_default,
      .cache_key("bilateral_trade", build_years, cbs_method),
      {
        cli::cli_h1("Building bilateral trade matrices")
        get_bilateral_trade(cbs = cbs)
      }
    )
  }
  prep <- .io_prepare_inputs(supply_use, bilateral_trade, cbs)
  supply_use <- prep$su
  bilateral_trade <- prep$btd
  cbs <- prep$cbs
  area_map <- prep$area_map
  .validate_io_inputs(supply_use, bilateral_trade, cbs)
  .validate_io_gap_inputs(cbs, gap_reconciliation)
  if (method == "value") {
    .validate_io_prices(prices)
  }
  common_years <- .get_common_years(
    supply_use,
    bilateral_trade,
    cbs
  )
  if (is.null(years)) {
    years <- common_years
  } else {
    .validate_years(years, common_years)
  }
  if (method == "value" && is.null(prices) && length(years) > 0L) {
    prices <- .io_maybe_cache(
      cbs_is_default,
      .cache_key("cbs_prices", build_years, cbs_method),
      {
        cli::cli_h1("Building CBS prices for value allocation")
        build_cbs_prices(cbs = cbs)
      }
    )
    .validate_io_prices(prices)
  }
  stock_missing <- .io_stock_coverage(cbs, stock_coverage)
  endogenize_losses <- .check_losses_column(cbs, endogenize_losses)
  fd_cols <- .detect_fd_columns(cbs, endogenize_losses)
  n_years <- length(years)

  cli::cli_inform(c(
    "i" = paste0(
      "Building IO model for ",
      n_years,
      " year",
      if (n_years == 1L) "" else "s",
      "."
    ),
    if (n_years > 0L) c(" " = "Year range: {min(years)}-{max(years)}."),
    " " = "Final demand columns: {.field {fd_cols}}.",
    if (gap_reconciliation != "none") {
      c(" " = "Gap reconciliation: {.val {gap_reconciliation}}.")
    },
    if (endogenize_losses) " " else NULL,
    if (endogenize_losses) "Losses will be endogenized into Z." else NULL
  ))

  su_by_yr <- if (n_years > 1L) {
    split(seq_len(nrow(supply_use)), as.integer(supply_use$year))
  }
  btd_by_yr <- if (n_years > 1L) {
    split(seq_len(nrow(bilateral_trade)), as.integer(bilateral_trade$year))
  }
  cbs_by_yr <- if (n_years > 1L) {
    split(seq_len(nrow(cbs)), as.integer(cbs$year))
  }
  prices_exp <- if (method == "value" && !is.null(prices)) {
    exp_mask <- !is.na(prices$element) & prices$element == "export"
    prices[exp_mask, , drop = FALSE]
  }
  prices_by_yr <- if (!is.null(prices_exp) && n_years > 1L) {
    split(seq_len(nrow(prices_exp)), as.integer(prices_exp$year))
  }

  results <- purrr::imap(years, function(yr, i) {
    cli::cli_inform(c(
      ">" = paste0("Year ", yr, " (", i, "/", n_years, ")...")
    ))
    yr_key <- as.character(as.integer(yr))
    su_yr <- if (is.null(su_by_yr)) {
      supply_use[
        !is.na(supply_use$year) & supply_use$year == yr,
        ,
        drop = FALSE
      ]
    } else {
      supply_use[su_by_yr[[yr_key]] %||% integer(0L), , drop = FALSE]
    }
    btd_yr <- if (is.null(btd_by_yr)) {
      bilateral_trade[
        !is.na(bilateral_trade$year) & bilateral_trade$year == yr,
        ,
        drop = FALSE
      ]
    } else {
      bilateral_trade[btd_by_yr[[yr_key]] %||% integer(0L), , drop = FALSE]
    }
    cbs_yr <- if (is.null(cbs_by_yr)) {
      cbs[!is.na(cbs$year) & cbs$year == yr, , drop = FALSE]
    } else {
      cbs[cbs_by_yr[[yr_key]] %||% integer(0L), , drop = FALSE]
    }
    pr_yr <- if (is.null(prices_exp)) {
      NULL
    } else if (is.null(prices_by_yr)) {
      prices_exp[
        !is.na(prices_exp$year) & prices_exp$year == yr,
        ,
        drop = FALSE
      ]
    } else {
      prices_exp[prices_by_yr[[yr_key]] %||% integer(0L), , drop = FALSE]
    }
    res <- .build_io_year(
      su = su_yr,
      btd = btd_yr,
      cbs_yr = cbs_yr,
      fd_cols = fd_cols,
      endogenize_losses = endogenize_losses,
      method = method,
      prices_yr = pr_yr,
      gap_reconciliation = gap_reconciliation
    )
    .io_attach_legacy_area(res, yr, area_map)
  })

  cli::cli_alert_success("IO model complete.")
  out <- .io_results_to_tibble(results, years) |>
    dplyr::mutate(
      method_stock_coverage = stock_coverage,
      method_gap_reconciliation = gap_reconciliation
    ) |>
    whep_carry_access(supply_use, bilateral_trade, cbs, prices)
  attr(out, "unknown_stock_accounts") <- stock_missing
  out
}

.io_maybe_cache <- function(use_cache, key, expr) {
  if (isTRUE(use_cache)) {
    return(.cache_get(key, expr))
  }
  expr
}

.io_should_build_sparse_years <- function(years, supply_use, cbs) {
  if (is.null(years)) {
    return(FALSE)
  }
  if (length(.io_requested_years(years)) <= 1L) {
    return(FALSE)
  }
  if (.io_years_are_contiguous(years)) {
    return(FALSE)
  }

  is.null(supply_use) || is.null(cbs)
}

.io_requested_years <- function(years) {
  sort(unique(as.integer(years[!is.na(years)])))
}

.io_years_are_contiguous <- function(years) {
  years <- .io_requested_years(years)
  if (length(years) <= 1L) {
    return(TRUE)
  }

  identical(years, seq.int(min(years), max(years)))
}

.build_io_sparse_years <- function(
  supply_use,
  bilateral_trade,
  cbs,
  years,
  endogenize_losses,
  method = "mass",
  prices = NULL,
  trade_recovery = .cbs_trade_recovery_choices()[[1]],
  stock_coverage = "known_flows",
  gap_reconciliation = "none"
) {
  years <- .io_requested_years(years)
  if (length(years) == 0L) {
    return(.io_empty_result(
      years = years,
      stock_coverage = stock_coverage,
      gap_reconciliation = gap_reconciliation,
      supply_use = supply_use,
      bilateral_trade = bilateral_trade,
      cbs = cbs,
      prices = prices
    ))
  }
  cli::cli_inform(c(
    "i" = paste0(
      "Building ",
      length(years),
      " sparse requested years independently."
    )
  ))

  parts <- purrr::map(
    years,
    function(yr) {
      build_io_model(
        supply_use = .io_filter_optional_years(supply_use, yr),
        bilateral_trade = .io_filter_optional_years(bilateral_trade, yr),
        cbs = .io_filter_optional_years(cbs, yr),
        years = yr,
        endogenize_losses = endogenize_losses,
        method = method,
        prices = .io_filter_optional_years(prices, yr),
        trade_recovery = trade_recovery,
        stock_coverage = stock_coverage,
        gap_reconciliation = gap_reconciliation
      )
    }
  )
  out <- dplyr::bind_rows(parts) |>
    .io_carry_access_list(
      c(list(supply_use, bilateral_trade, cbs, prices), parts)
    )
  unknown_parts <- purrr::compact(purrr::map(
    parts,
    attr,
    "unknown_stock_accounts"
  ))
  unknown_tbl <- if (length(unknown_parts) > 0L) {
    dplyr::bind_rows(unknown_parts) |>
      .io_carry_access_list(unknown_parts)
  } else {
    tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      item_cbs_code = integer(0L)
    )
  }
  attr(out, "unknown_stock_accounts") <- unknown_tbl
  out
}

.io_empty_result <- function(
  years = integer(0L),
  stock_coverage = "known_flows",
  gap_reconciliation = "none",
  supply_use = NULL,
  bilateral_trade = NULL,
  cbs = NULL,
  prices = NULL
) {
  out <- .io_results_to_tibble(list(), years) |>
    dplyr::mutate(
      method_stock_coverage = stock_coverage,
      method_gap_reconciliation = gap_reconciliation
    ) |>
    whep_carry_access(supply_use, bilateral_trade, cbs, prices)
  attr(out, "unknown_stock_accounts") <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = integer(0L)
  )
  out
}

.io_carry_access_list <- function(data, sources) {
  do.call(whep_carry_access, c(list(data), sources))
}

.io_filter_optional_years <- function(x, years) {
  if (is.null(x)) {
    return(NULL)
  }

  dplyr::filter(x, .data$year %in% years)
}

# --- Main per-year builder ---

.build_io_year <- function(
  su,
  btd,
  cbs_yr,
  fd_cols,
  endogenize_losses = FALSE,
  method = "mass",
  prices_yr = NULL,
  gap_reconciliation = "none"
) {
  dims <- .get_io_dims(su, cbs_yr)
  n_sectors <- dims$n_areas * dims$n_items
  cli::cli_inform(c(
    " " = "  {dims$n_areas} areas, {dims$n_items} items,",
    " " = "  {dims$n_procs} processes -> {n_sectors} sectors."
  ))

  if (gap_reconciliation != "none") {
    cbs_before <- cbs_yr
    cbs_yr <- .reconcile_io_cbs_gaps(cbs_yr, gap_reconciliation)
    su <- .reconcile_io_su_uses(su, cbs_before, cbs_yr)
  }

  cbs_yr <- .adjust_food_for_leftovers(cbs_yr, su)

  cli::cli_inform("  Computing trade shares...")
  shares_mat <- .build_shares_matrix_direct(btd, cbs_yr, dims)

  cli::cli_inform("  Building supply matrix...")
  mr_supply <- if (method == "value") {
    .weight_supply_by_value(su, dims, prices_yr)
  } else {
    .build_mr_supply(su, dims)
  }
  trans <- .row_normalize(mr_supply)

  cli::cli_inform(
    "  Building Z matrix ({n_sectors}x{n_sectors})..."
  )
  z_mat <- .build_z_matrix(su, dims, shares_mat, trans)

  z_nnz <- Matrix::nnzero(z_mat)
  z_pct <- round(
    100 * z_nnz / (n_sectors * n_sectors),
    1
  )
  cli::cli_inform(
    paste0("  Z sparsity: ", z_nnz, " non-zeros (", z_pct, "% dense).")
  )

  cli::cli_inform("  Building final demand matrix...")
  y_mat <- .build_mr_final_demand(
    cbs_yr,
    shares_mat,
    dims,
    fd_cols
  )

  cli::cli_inform("  Merging stock withdrawal into Y...")
  y_mat <- .merge_stock_into_fd(
    y_mat,
    cbs_yr,
    shares_mat,
    dims,
    fd_cols
  )

  if (endogenize_losses) {
    cli::cli_inform("  Endogenizing losses into Z diagonal...")
    endo <- .endogenize_losses(z_mat, y_mat, dims, fd_cols)
    z_mat <- endo$Z
    y_mat <- endo$Y
    fd_cols <- endo$fd_cols
  }

  cli::cli_inform("  Rebalancing diagonal...")
  rebal <- .rebalance_diagonal(z_mat, y_mat, dims, fd_cols)
  z_mat <- rebal$Z
  y_mat <- rebal$Y

  cli::cli_inform("  Fixing negative outputs...")
  fixed <- .fix_negative_output(z_mat, y_mat)
  x_vec <- .build_output_vector(cbs_yr, dims, fixed$X)
  n_neg <- sum(x_vec < 0, na.rm = TRUE)
  if (n_neg > 0) {
    cli::cli_warn(
      "  {n_neg} sector{?s} still have negative output."
    )
  }

  labels <- .build_io_labels(dims)
  fd_labels <- .build_fd_labels(dims, fd_cols)
  list(
    Z = z_mat,
    Y = fixed$Y,
    X = x_vec,
    labels = labels,
    fd_labels = fd_labels
  )
}

# --- Boundary-1 input normalisation and validation ---

# Temporary Boundary-1/2 shim for un-migrated callers (test_fabio_fixes.R,
# test_polity_output_coverage.R, toy_examples.R). Internal MRIO computation runs
# 100% on `polity_code`; legacy `area_code`-only inputs are converted once at
# entry via `.ensure_polity_key()` and paired with a `(year, polity_code) ->
# area_code` map for Boundary-2 label attachment.
.io_prepare_inputs <- function(su, btd, cbs) {
  has_pol <- is.data.frame(su) &&
    is.data.frame(cbs) &&
    rlang::has_name(su, "polity_code") &&
    rlang::has_name(cbs, "polity_code")
  has_area <- is.data.frame(su) &&
    is.data.frame(cbs) &&
    rlang::has_name(su, "area_code") &&
    rlang::has_name(cbs, "area_code")
  is_legacy <- !has_pol && has_area

  if (!is_legacy) {
    btd <- .io_normalize_btd(btd)
    return(list(su = su, btd = btd, cbs = cbs, area_map = NULL))
  }

  .validate_io_legacy_keys(su, cbs)
  su_pol <- .ensure_polity_key(su)
  cbs_pol <- .ensure_polity_key(cbs)
  area_map <- .io_legacy_area_map(su_pol, cbs_pol)
  btd_pol <- .io_btd_area_to_polity(btd, area_map)
  drop_cols <- c("area_code", "polity_area_code")
  list(
    su = dplyr::select(su_pol, -dplyr::any_of(drop_cols)),
    btd = btd_pol,
    cbs = dplyr::select(cbs_pol, -dplyr::any_of(drop_cols)),
    area_map = area_map
  )
}

.validate_io_legacy_keys <- function(su, cbs) {
  keys <- c("year", "area_code", "item_cbs_code")
  assert_table_schema(su, .seam_schema(su, keys, keys), "supply_use")
  assert_table_schema(cbs, .seam_schema(cbs, keys, keys), "cbs")
  invisible(NULL)
}

.io_legacy_area_map <- function(su_pol, cbs_pol) {
  yr <- c(as.integer(su_pol$year), as.integer(cbs_pol$year))
  ac <- c(as.integer(su_pol$area_code), as.integer(cbs_pol$area_code))
  pc <- c(as.character(su_pol$polity_code), as.character(cbs_pol$polity_code))
  keep <- !is.na(yr) & !is.na(ac) & !is.na(pc)
  pair <- paste(yr[keep], ac[keep], sep = "\r")
  uniq <- !duplicated(pair)
  tibble::tibble(
    year = yr[keep][uniq],
    area_code = ac[keep][uniq],
    polity_code = pc[keep][uniq]
  )
}

.io_btd_area_to_polity <- function(btd, area_map) {
  if (!is.data.frame(btd) || !rlang::has_name(btd, "bilateral_trade")) {
    return(.io_normalize_btd(btd))
  }
  if (nrow(btd) == 0L || nrow(area_map) == 0L) {
    return(btd)
  }
  mats <- purrr::map2(btd$year, btd$bilateral_trade, function(yr, m) {
    if (!is.matrix(m) || nrow(m) == 0L) {
      return(m)
    }
    ym <- area_map[area_map$year == as.integer(yr), , drop = FALSE]
    if (nrow(ym) == 0L) {
      return(m)
    }
    ym <- ym[order(ym$area_code), , drop = FALSE]
    rn <- rownames(m)
    cn <- colnames(m)
    if (!is.null(rn) && !is.null(cn)) {
      if (any(rn %in% ym$polity_code)) {
        return(m)
      }
      r_idx <- match(rn, as.character(ym$area_code))
      c_idx <- match(cn, as.character(ym$area_code))
      rownames(m) <- ifelse(is.na(r_idx), rn, ym$polity_code[r_idx])
      colnames(m) <- ifelse(is.na(c_idx), cn, ym$polity_code[c_idx])
      return(m)
    }
    if (nrow(m) == nrow(ym) && ncol(m) == nrow(ym)) {
      dimnames(m) <- list(ym$polity_code, ym$polity_code)
    }
    m
  })
  dplyr::mutate(btd, bilateral_trade = mats)
}

# Boundary-2 helper: attach legacy `area_code` + `polity_area_code` onto
# `labels` and `fd_labels` only when the caller passed legacy `area_code` inputs.
.io_attach_legacy_area <- function(res, yr, area_map) {
  if (is.null(area_map)) {
    return(res)
  }
  ym <- area_map[area_map$year == as.integer(yr), , drop = FALSE]
  attach_one <- function(df) {
    idx <- match(as.character(df$polity_code), ym$polity_code)
    df |>
      dplyr::mutate(area_code = ym$area_code[idx]) |>
      dplyr::select(
        -dplyr::any_of(c(
          "polity_code",
          "reporting_polity_code",
          "reporting_polity_name",
          "reporting_polity_has_geometry"
        ))
      ) |>
      .add_label_polity_cols(year = yr) |>
      dplyr::relocate("area_code", .before = 1L)
  }
  res$labels <- attach_one(res$labels)
  res$fd_labels <- attach_one(res$fd_labels)
  res
}

.io_normalize_btd <- function(btd) {
  if (!is.data.frame(btd) || rlang::has_name(btd, "bilateral_trade")) {
    return(btd)
  }
  if (
    rlang::has_name(btd, "polity_code") &&
      rlang::has_name(btd, "partner_polity_code")
  ) {
    return(.btd_long_to_matrices(btd))
  }
  btd
}

.btd_long_to_matrices <- function(btd) {
  req <- c(
    "year",
    "polity_code",
    "partner_polity_code",
    "item_cbs_code",
    "value"
  )
  keys <- c("year", "polity_code", "partner_polity_code", "item_cbs_code")
  btd |>
    assert_table_schema(.seam_schema(btd, req, keys), "bilateral_trade")

  if (nrow(btd) == 0L) {
    return(
      tibble::tibble(
        year = integer(0L),
        item_cbs_code = integer(0L),
        bilateral_trade = list()
      ) |>
        whep_carry_access(btd)
    )
  }

  yr_v <- btd$year
  it_v <- btd$item_cbs_code
  ord <- order(yr_v, it_v, method = "radix")
  s_yr <- yr_v[ord]
  s_it <- it_v[ord]
  n_btd <- length(ord)
  is_new <- c(
    TRUE,
    s_yr[-1L] != s_yr[-n_btd] | s_it[-1L] != s_it[-n_btd]
  )
  starts <- which(is_new)
  ends <- c(starts[-1L] - 1L, n_btd)
  pol_v <- as.character(btd$polity_code)[ord]
  par_v <- as.character(btd$partner_polity_code)[ord]
  val_v <- as.numeric(btd$value)[ord]

  mats <- lapply(seq_along(starts), function(k) {
    idx <- seq.int(starts[[k]], ends[[k]])
    .btd_one_polity_mat_vecs(pol_v[idx], par_v[idx], val_v[idx])
  })

  tibble::tibble(
    year = s_yr[starts],
    item_cbs_code = s_it[starts],
    bilateral_trade = mats
  ) |>
    whep_carry_access(btd)
}

.btd_one_polity_mat_vecs <- function(pol, par, vals) {
  pols <- sort(unique(c(pol, par)))
  n <- length(pols)
  mat <- matrix(0, nrow = n, ncol = n, dimnames = list(pols, pols))
  if (length(pol) == 0L) {
    return(mat)
  }
  ii <- data.table::chmatch(pol, pols)
  jj <- data.table::chmatch(par, pols)
  keep <- !is.na(vals) & ii != jj
  if (!any(keep)) {
    return(mat)
  }
  pos <- ii[keep] + (jj[keep] - 1L) * n
  v_k <- vals[keep]
  if (anyDuplicated(pos) == 0L) {
    mat[pos] <- v_k
    return(mat)
  }
  agg <- rowsum(v_k, pos, reorder = FALSE)
  mat[as.integer(rownames(agg))] <- agg[, 1L]
  mat
}

.validate_io_inputs <- function(su, btd, cbs) {
  required_su <- c(
    "year",
    "polity_code",
    "proc_group",
    "proc_cbs_code",
    "item_cbs_code",
    "type",
    "value"
  )
  required_btd <- c(
    "year",
    "item_cbs_code",
    "bilateral_trade"
  )
  # `food` and `other_uses` are the documented final-demand columns.
  # `.detect_fd_columns()` keeps only those present, so a CBS without one
  # used to build a model whose Y silently lacked that whole demand category
  # (whep#181).
  required_cbs <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    "production",
    "export",
    "stock_withdrawal",
    "stock_addition",
    "food",
    "other_uses"
  )
  # A NA polity or item code cannot be placed on the model's axes, which
  # `.get_io_dims()` builds with `sort(unique())`: the row is dropped, with
  # its mass, and nothing says so (whep#181).
  keys <- c("year", "polity_code", "item_cbs_code")
  su |>
    assert_table_schema(.seam_schema(su, required_su, keys), "supply_use")
  btd |>
    assert_table_schema(.seam_schema(btd, required_btd), "bilateral_trade")
  cbs |>
    assert_table_schema(.seam_schema(cbs, required_cbs, keys), "cbs")
  .ensure_polity_key(su)
  .ensure_polity_key(cbs)
  invisible(NULL)
}

.validate_io_prices <- function(prices) {
  if (is.null(prices)) {
    return(invisible(NULL))
  }
  if (!is.data.frame(prices)) {
    cli::cli_abort(
      "{.arg prices} must be a data frame or tibble.",
      class = "whep_error_schema_violation"
    )
  }
  required_prices <- c("year", "element", "item_cbs_code", "price")
  prices |>
    assert_table_schema(
      .seam_schema(prices, required_prices),
      "prices"
    )
  invisible(NULL)
}

# --- Dimension helpers ---

.get_io_dims <- function(su, cbs_yr) {
  areas <- sort(unique(c(
    as.character(su$polity_code),
    as.character(cbs_yr$polity_code)
  )))
  items <- sort(unique(c(
    su$item_cbs_code,
    cbs_yr$item_cbs_code
  )))
  procs <- su |>
    dplyr::distinct(proc_group, proc_cbs_code) |>
    dplyr::arrange(proc_group, proc_cbs_code)

  list(
    areas = areas,
    items = items,
    procs = procs,
    n_areas = length(areas),
    n_items = length(items),
    n_procs = nrow(procs)
  )
}

.get_common_years <- function(su, btd, cbs) {
  sort(Reduce(
    intersect,
    list(unique(su$year), unique(btd$year), unique(cbs$year))
  ))
}

# `endogenize_losses = TRUE` needs a `losses` column, and `get_wide_cbs()`
# emits none. Without this the request was a silent no-op that the build
# still announced as done ("Losses will be endogenized into Z."), so a caller
# was told the model had moved losses into Z when it had not (whep#181).
# Warn, not abort: the model built without losses is exactly the default one,
# so no number is wrong -- only the request went unmet, and that is now said.
.check_losses_column <- function(cbs, endogenize_losses) {
  if (!isTRUE(endogenize_losses) || rlang::has_name(cbs, "losses")) {
    return(endogenize_losses)
  }
  cli::cli_warn(
    c(
      "{.arg endogenize_losses} is {.val {TRUE}} but {.arg cbs} has no
       {.field losses} column, so there are no losses to endogenize.",
      i = "The model is built without it, identical to
           {.code endogenize_losses = FALSE}. Supply a {.arg cbs} that
           carries the {.field losses} element, as {.fn get_wide_cbs} does."
    ),
    class = "whep_endogenize_losses_unmet"
  )
  FALSE
}

# FAOSTAT reports no stock change for most derived products and for every
# key outside its balances, so the CBS carries those as NA rather than as a
# balancing residual (whep#412). "known_flows" builds the IO table from the
# flows that are known and books no inventory for them, as FABIO's `na_sum()`
# does (fineprint-global/fabio@66a9298, R/03_1a_build_cbs.R); "abort" refuses.
.io_stock_coverage <- function(cbs, method) {
  unknown <- cbs |>
    dplyr::filter(is.na(stock_addition) | is.na(stock_withdrawal)) |>
    dplyr::select(dplyr::any_of(c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "item_cbs_code"
    )))
  if (nrow(unknown) > 0L) {
    text <- c(
      "{nrow(unknown)} CBS account{?s} report no stock change.",
      "i" = "{.val known_flows} books no inventory for them: incomplete \
        coverage, not an observed zero. {.arg stock_coverage} = \
        {.val abort} refuses instead."
    )
    if (method == "abort") {
      cli::cli_abort(text, class = "whep_io_stock_coverage")
    }
    cli::cli_warn(text, class = "whep_io_stock_coverage")
  }
  unknown
}

# --- CBS physical gap reconciliation ---

.validate_io_gap_inputs <- function(cbs, gap_reconciliation) {
  if (gap_reconciliation == "none") {
    return(invisible(NULL))
  }
  if (!rlang::has_name(cbs, "import")) {
    cli::cli_abort(
      c(
        "{.arg cbs} must have an {.field import} column when \
         {.arg gap_reconciliation} is {.val {gap_reconciliation}}.",
        "i" = "Physical supply-use gaps require {.field production}, \
               {.field import}, {.field export}, and stock flows."
      ),
      class = "whep_error_schema_violation"
    )
  }
  invisible(NULL)
}

# Reconcile negative physical supply-use gaps (uses > available supply) in a
# wide CBS table for the IO model (whep#1625):
# - "none": return `cbs` unchanged.
# - "fabio": absorb deficits sequentially following
#   fineprint-global/fabio@66a9298 (R/03_1b_balance_cbs.R:384-468):
#   stock_addition -> other_uses -> processing -> proportional remaining uses.
# - "processing_cap": trim only `processing` overrun by
#   min(deficit, processing), leaving all other uses untouched.
.reconcile_io_cbs_gaps <- function(
  cbs,
  gap_reconciliation = c("none", "fabio", "processing_cap")
) {
  gap_reconciliation <- rlang::arg_match(gap_reconciliation)
  if (gap_reconciliation == "none") {
    return(cbs)
  }
  .validate_io_gap_inputs(cbs, gap_reconciliation)
  if (nrow(cbs) == 0L) {
    return(cbs)
  }

  deficit <- .reconcile_cbs_deficit(cbs)
  if (!any(deficit > 0)) {
    return(cbs)
  }

  if (gap_reconciliation == "processing_cap") {
    return(.reconcile_cbs_proc_cap(cbs, deficit))
  }
  .reconcile_cbs_fabio(cbs, deficit)
}

.reconcile_cbs_use_cols <- function() {
  c(
    "stock_addition",
    "other_uses",
    "processing",
    "processing_primary",
    "food",
    "feed",
    "seed",
    "losses",
    "tourist_consumption"
  )
}

.reconcile_cbs_deficit <- function(cbs) {
  sw <- if (rlang::has_name(cbs, "stock_withdrawal")) {
    dplyr::coalesce(as.numeric(cbs$stock_withdrawal), 0)
  } else {
    numeric(nrow(cbs))
  }
  avail <- dplyr::coalesce(as.numeric(cbs$production), 0) +
    dplyr::coalesce(as.numeric(cbs$import), 0) +
    sw -
    dplyr::coalesce(as.numeric(cbs$export), 0)
  present_uses <- intersect(.reconcile_cbs_use_cols(), names(cbs))
  total_uses <- purrr::reduce(
    present_uses,
    \(acc, col) acc + dplyr::coalesce(as.numeric(cbs[[col]]), 0),
    .init = numeric(nrow(cbs))
  )
  pmax(total_uses - avail, 0)
}

.reduce_cbs_use_col <- function(cbs, col, rem) {
  if (!rlang::has_name(cbs, col) || !any(rem > 0)) {
    return(list(cbs = cbs, rem = rem))
  }
  v_raw <- as.numeric(cbs[[col]])
  v_pos <- dplyr::if_else(!is.na(v_raw) & v_raw > 0, v_raw, 0)
  delta <- pmin(rem, v_pos)
  hit <- delta > 0
  if (any(hit)) {
    v_raw[hit] <- pmax(v_raw[hit] - delta[hit], 0)
    cbs[[col]] <- v_raw
    rem[hit] <- rem[hit] - delta[hit]
  }
  list(cbs = cbs, rem = rem)
}

.reconcile_cbs_proc_cap <- function(cbs, deficit) {
  .reduce_cbs_use_col(cbs, "processing", deficit)$cbs
}

.reconcile_cbs_fabio <- function(cbs, deficit) {
  seq_cols <- c("stock_addition", "other_uses", "processing")
  step <- purrr::reduce(
    seq_cols,
    \(st, col) .reduce_cbs_use_col(st$cbs, col, st$rem),
    .init = list(cbs = cbs, rem = deficit)
  )
  cbs <- step$cbs
  rem <- step$rem
  if (!any(rem > 0)) {
    return(cbs)
  }

  prop_cols <- intersect(
    c(
      "food",
      "feed",
      "seed",
      "losses",
      "tourist_consumption",
      "processing_primary"
    ),
    names(cbs)
  )
  if (length(prop_cols) == 0L) {
    return(cbs)
  }

  rem_sum <- purrr::reduce(
    prop_cols,
    \(acc, col) {
      v <- as.numeric(cbs[[col]])
      acc + dplyr::if_else(!is.na(v) & v > 0, v, 0)
    },
    .init = numeric(nrow(cbs))
  )
  active <- rem > 0 & rem_sum > 0
  if (!any(active)) {
    return(cbs)
  }

  frac <- numeric(nrow(cbs))
  frac[active] <- pmin(rem[active], rem_sum[active]) / rem_sum[active]
  purrr::reduce(
    prop_cols,
    \(tbl, col) {
      v_raw <- as.numeric(tbl[[col]])
      hit <- active & !is.na(v_raw) & v_raw > 0
      if (any(hit)) {
        v_raw[hit] <- pmax(v_raw[hit] * (1 - frac[hit]), 0)
        tbl[[col]] <- v_raw
      }
      tbl
    },
    .init = cbs
  )
}

# Propagate CBS use reductions (`processing`, `seed`, `feed`) into matching
# `supply_use` `type == "use"` rows so `Z` reflects reconciled intermediate
# demand rather than pre-reconciliation overruns.
.reconcile_io_su_uses <- function(su, cbs_before, cbs_after) {
  if (nrow(su) == 0L || nrow(cbs_before) == 0L) {
    return(su)
  }
  su <- .scale_su_use_group(
    su,
    cbs_before,
    cbs_after,
    cbs_col = "processing",
    proc_groups = c("processing", "slaughtering")
  )
  su <- .scale_su_use_group(
    su,
    cbs_before,
    cbs_after,
    cbs_col = "seed",
    proc_groups = "crop_production"
  )
  .scale_su_use_group(
    su,
    cbs_before,
    cbs_after,
    cbs_col = "feed",
    proc_groups = "husbandry"
  )
}

.scale_su_use_group <- function(
  su,
  cbs_before,
  cbs_after,
  cbs_col,
  proc_groups
) {
  if (
    !rlang::has_name(cbs_before, cbs_col) ||
      !rlang::has_name(cbs_after, cbs_col)
  ) {
    return(su)
  }
  old_val <- dplyr::coalesce(as.numeric(cbs_before[[cbs_col]]), 0)
  new_val <- dplyr::coalesce(as.numeric(cbs_after[[cbs_col]]), 0)
  changed <- old_val > 0 & new_val < old_val
  if (!any(changed)) {
    return(su)
  }

  idx_target <- which(su$type == "use" & su$proc_group %in% proc_groups)
  if (length(idx_target) == 0L) {
    return(su)
  }
  ratio <- new_val[changed] / old_val[changed]
  cbs_dt <- data.table::setDT(list(
    year = as.integer(cbs_before$year[changed]),
    polity_code = as.character(cbs_before$polity_code[changed]),
    item_cbs_code = as.integer(cbs_before$item_cbs_code[changed])
  ))
  su_dt <- data.table::setDT(list(
    year = as.integer(su$year[idx_target]),
    polity_code = as.character(su$polity_code[idx_target]),
    item_cbs_code = as.integer(su$item_cbs_code[idx_target])
  ))
  hit <- cbs_dt[
    su_dt,
    on = c("year", "polity_code", "item_cbs_code"),
    which = TRUE,
    mult = "first"
  ]
  matched <- !is.na(hit)
  if (!any(matched)) {
    return(su)
  }

  su$value[idx_target[matched]] <- su$value[idx_target[matched]] *
    ratio[hit[matched]]
  su
}

.detect_fd_columns <- function(cbs, endogenize_losses = FALSE) {
  # Losses are a physical use whether kept in final demand or explicitly
  # endogenized into Z. Statistical residuals are not physical final demand.
  possible <- c(
    "food",
    "other_uses",
    "stock_addition",
    "losses",
    "tourist_consumption"
  )
  intersect(possible, names(cbs))
}

.validate_years <- function(years, common_years) {
  if (!is.numeric(years)) {
    cli::cli_abort(
      "{.arg years} must be numeric or NULL."
    )
  }
  missing <- setdiff(years, common_years)
  if (length(missing) > 0) {
    cli::cli_abort(
      "Years {.field {missing}} not available in data. \
      Available: {.field {sort(common_years)}}."
    )
  }
}

# --- Supply matrix (block-diagonal) ---

.build_mr_supply <- function(su, dims) {
  sup <- su[!is.na(su$type) & su$type == "supply", , drop = FALSE]
  .build_block_diag_matrix(sup, dims)
}

# Value-weighted supply matrix: scale each supply quantity by its export price
# before normalisation, so a process's inputs split across co-products by
# economic value instead of mass (FABIO's trans_v). Prices are global per item
# (no area dimension). If any co-product of a process lacks a usable price, the
# whole process falls back to mass so its co-products stay on one consistent
# basis. With no prices the matrix is identical to the mass build.
.weight_supply_by_value <- function(su, dims, prices_yr) {
  if (is.null(prices_yr) || nrow(prices_yr) == 0L) {
    return(.build_mr_supply(su, dims))
  }
  sup_mask <- !is.na(su$type) & su$type == "supply"
  if (!any(sup_mask)) {
    return(.build_block_diag_matrix(su[0L, , drop = FALSE], dims))
  }
  sup <- su[sup_mask, , drop = FALSE]
  p_keep <- !duplicated(prices_yr$item_cbs_code)
  p_idx <- match(sup$item_cbs_code, prices_yr$item_cbs_code[p_keep])
  price <- as.numeric(prices_yr$price[p_keep][p_idx])
  price_ok <- !is.na(price) & price > 0 & is.finite(price)
  if (all(price_ok)) {
    sup$value <- sup$value * price
    return(.build_block_diag_matrix(sup, dims))
  }
  dt <- data.table::setDT(list(
    year = sup$year,
    polity_code = as.character(sup$polity_code),
    proc_group = as.character(sup$proc_group),
    proc_cbs_code = sup$proc_cbs_code,
    bad = as.integer(!price_ok)
  ))
  grp_bad <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "proc_group", "proc_cbs_code"),
    .SDcols = "bad"
  ]
  bad_grps <- grp_bad[grp_bad[["bad"]] > 0L]
  hit <- bad_grps[
    dt,
    on = c("year", "polity_code", "proc_group", "proc_cbs_code"),
    which = TRUE
  ]
  group_ok <- is.na(hit)
  if (any(group_ok)) {
    sup$value[group_ok] <- sup$value[group_ok] * price[group_ok]
  }
  .build_block_diag_matrix(sup, dims)
}

# --- Z matrix construction ---

.build_z_matrix <- function(su, dims, shares_mat, trans) {
  use_flat <- .build_use_flat(su, dims)
  mr_use <- .expand_with_shares(
    use_flat,
    shares_mat,
    dims$n_areas,
    dims$n_procs
  )
  mr_use %*% trans
}

.build_use_flat <- function(su, dims) {
  use_data <- su[!is.na(su$type) & su$type == "use", , drop = FALSE]
  idx <- .match_su_indices(use_data, dims)
  Matrix::sparseMatrix(
    i = idx$item,
    j = (idx$area - 1L) * dims$n_procs + idx$proc,
    x = idx$value,
    dims = c(dims$n_items, dims$n_areas * dims$n_procs),
    repr = "C"
  )
}

.expand_with_shares <- function(
  flat_mat,
  shares_mat,
  n_areas,
  n_cols_per_area
) {
  flat_c <- .as_dgc_matrix(flat_mat)
  shares_c <- .as_dgc_matrix(shares_mat)
  n_areas <- as.integer(n_areas)
  n_cols_per_area <- as.integer(n_cols_per_area)
  if (ncol(shares_c) != n_areas) {
    shares_c <- shares_c[, seq_len(n_areas), drop = FALSE]
  }

  n_items <- nrow(flat_c)
  n_cols <- ncol(flat_c)
  n_rows_out <- n_areas * n_items
  dn <- .expand_dimnames(flat_c, shares_c, n_areas, n_cols_per_area)

  if (
    n_items == 0L ||
      n_cols == 0L ||
      n_areas == 0L ||
      n_cols_per_area == 0L ||
      length(flat_c@x) == 0L ||
      length(shares_c@x) == 0L
  ) {
    return(.empty_dgc(n_rows_out, n_cols, dn))
  }

  sh_r0 <- shares_c@i
  sh_a <- rep.int(seq_len(n_areas), diff(shares_c@p))
  sh_key <- (sh_a - 1L) * n_items + (sh_r0 %% n_items) + 1L
  n_keys <- n_areas * n_items

  ord <- order(sh_key, sh_r0, method = "radix")
  sh_r0_ord <- sh_r0[ord]
  sh_x_ord <- shares_c@x[ord]
  sh_cnt <- tabulate(sh_key, nbins = n_keys)
  sh_end <- cumsum(sh_cnt)
  sh_start <- sh_end - sh_cnt + 1L

  fl_p <- flat_c@p
  fl_j <- rep.int(seq_len(n_cols), diff(fl_p))
  fl_a <- ((fl_j - 1L) %/% n_cols_per_area) + 1L
  fl_key <- (fl_a - 1L) * n_items + flat_c@i + 1L
  cnt <- sh_cnt[fl_key]

  cs_cnt <- c(0L, cumsum(cnt))
  out_p <- cs_cnt[fl_p + 1L]
  if (out_p[n_cols + 1L] == 0L) {
    return(.empty_dgc(n_rows_out, n_cols, dn))
  }

  keep <- cnt > 0L
  cnt_k <- cnt[keep]
  st_k <- sh_start[fl_key[keep]]
  out_idx <- sequence(cnt_k, from = st_k)
  out_i0 <- sh_r0_ord[out_idx]
  out_x <- sh_x_ord[out_idx] * rep.int(flat_c@x[keep], cnt_k)

  surv_per_col <- tabulate(fl_j[keep], nbins = n_cols)
  multi_cols <- which(surv_per_col > 1L)
  if (length(multi_cols) > 0L) {
    if (length(multi_cols) * 2L >= n_cols) {
      out_j <- rep.int(fl_j[keep], cnt_k)
      ord_out <- order(out_j, out_i0, method = "radix")
      out_i0 <- out_i0[ord_out]
      out_x <- out_x[ord_out]
    } else {
      m_st <- out_p[multi_cols] + 1L
      m_len <- out_p[multi_cols + 1L] - out_p[multi_cols]
      m_pos <- sequence(m_len, from = m_st)
      m_col <- rep.int(seq_along(multi_cols), m_len)
      m_ord <- order(m_col, out_i0[m_pos], method = "radix")
      out_i0[m_pos] <- out_i0[m_pos[m_ord]]
      out_x[m_pos] <- out_x[m_pos[m_ord]]
    }
  }

  res <- methods::new(
    "dgCMatrix",
    i = out_i0,
    p = out_p,
    x = out_x,
    Dim = c(n_rows_out, as.integer(n_cols)),
    Dimnames = dn
  )
  if (any(out_x == 0, na.rm = TRUE)) {
    res <- Matrix::drop0(res)
  }
  res
}

.expand_dimnames <- function(flat_c, shares_c, n_areas, n_cols_per_area) {
  rn <- rownames(shares_c)
  if (is.null(rn) && !is.null(rownames(flat_c))) {
    rn <- rep(rownames(flat_c), n_areas)
  }
  cn <- if (!is.null(colnames(shares_c))) {
    rep(colnames(shares_c), each = n_cols_per_area)
  } else {
    colnames(flat_c)
  }
  list(rn, cn)
}

# --- Trade shares ---

.build_shares_matrix_direct <- function(btd, cbs_yr, dims) {
  n_areas <- as.integer(dims$n_areas)
  n_items <- as.integer(dims$n_items)
  n_rows <- n_areas * n_items
  if (n_areas == 0L || n_items == 0L) {
    return(.empty_dgc(n_rows, n_areas))
  }
  areas_chr <- as.character(dims$areas)
  own_mat <- .domestic_own_use_matrix(cbs_yr, areas_chr, dims$items)
  btd_idx <- match(dims$items, btd$item_cbs_code)
  btd_mats <- btd$bilateral_trade
  area_seq <- seq_len(n_areas)

  triplets <- lapply(seq_len(n_items), function(k) {
    b_row <- btd_idx[[k]]
    if (is.na(b_row)) {
      return(list(
        i = (area_seq - 1L) * n_items + k,
        j = area_seq,
        x = rep.int(1, n_areas)
      ))
    }
    .shares_direct_one_item(
      btd_mats[[b_row]],
      own_mat[, k],
      areas_chr,
      n_areas,
      n_items,
      k
    )
  })
  triplets <- triplets[!vapply(triplets, is.null, logical(1L))]
  if (length(triplets) == 0L) {
    return(.empty_dgc(n_rows, n_areas))
  }
  Matrix::sparseMatrix(
    i = unlist(lapply(triplets, `[[`, "i"), use.names = FALSE),
    j = unlist(lapply(triplets, `[[`, "j"), use.names = FALSE),
    x = unlist(lapply(triplets, `[[`, "x"), use.names = FALSE),
    dims = c(n_rows, n_areas),
    repr = "C"
  )
}

.domestic_own_use_matrix <- function(cbs_yr, areas_chr, items) {
  n_areas <- length(areas_chr)
  n_items <- length(items)
  own_mat <- matrix(0, nrow = n_areas, ncol = n_items)
  if (nrow(cbs_yr) == 0L) {
    return(own_mat)
  }
  ca <- data.table::chmatch(as.character(cbs_yr$polity_code), areas_chr)
  ci <- match(cbs_yr$item_cbs_code, items)
  ok <- !is.na(ca) & !is.na(ci)
  if (!any(ok)) {
    return(own_mat)
  }
  prod <- dplyr::coalesce(as.numeric(cbs_yr$production[ok]), 0)
  exp_v <- dplyr::coalesce(as.numeric(cbs_yr$export[ok]), 0)
  sw <- dplyr::coalesce(as.numeric(cbs_yr$stock_withdrawal[ok]), 0)
  own <- pmax(prod + sw - exp_v, 0)
  own_mat[cbind(ca[ok], ci[ok])] <- own
  own_mat
}

.shares_direct_one_item <- function(
  raw,
  own_k,
  areas_chr,
  n_areas,
  n_items,
  k
) {
  m <- .extract_trade_matrix_fast(raw, areas_chr)
  diag(m) <- own_k
  if (anyNA(m)) {
    m[is.na(m)] <- 0
  }
  nz <- which(m != 0)
  if (length(nz) == 0L) {
    return(NULL)
  }
  cs <- colSums(m)
  cs[cs == 0] <- 1
  inv_cs <- 1 / cs
  a_src <- ((nz - 1L) %% n_areas) + 1L
  a_dst <- ((nz - 1L) %/% n_areas) + 1L
  list(
    i = (a_src - 1L) * n_items + k,
    j = a_dst,
    x = m[nz] * inv_cs[a_dst]
  )
}

.extract_trade_matrix_fast <- function(mat_or_val, areas_chr) {
  n <- length(areas_chr)
  if (!is.matrix(mat_or_val)) {
    mat_or_val <- matrix(mat_or_val, nrow = 1L, ncol = 1L)
  }
  rn <- rownames(mat_or_val)
  cn <- colnames(mat_or_val)
  if (!is.null(rn) && !is.null(cn)) {
    if (
      length(rn) == n &&
        length(cn) == n &&
        identical(rn, areas_chr) &&
        identical(cn, areas_chr)
    ) {
      return(mat_or_val)
    }
    r_pos <- data.table::chmatch(areas_chr, rn)
    c_pos <- data.table::chmatch(areas_chr, cn)
    r_ok <- which(!is.na(r_pos))
    c_ok <- which(!is.na(c_pos))
    result <- matrix(0, nrow = n, ncol = n)
    if (length(r_ok) > 0L && length(c_ok) > 0L) {
      result[r_ok, c_ok] <- mat_or_val[r_pos[r_ok], c_pos[c_ok], drop = FALSE]
    }
    return(result)
  }
  if (nrow(mat_or_val) == n && ncol(mat_or_val) == n) {
    return(mat_or_val)
  }
  matrix(0, nrow = n, ncol = n)
}

.build_trade_shares <- function(btd, cbs_yr, dims) {
  purrr::map(dims$items, function(item) {
    .item_trade_shares(btd, cbs_yr, item, dims$areas)
  }) |>
    purrr::set_names(as.character(dims$items))
}

.item_trade_shares <- function(btd, cbs_yr, item, areas) {
  n <- length(areas)
  b_idx <- match(item, btd$item_cbs_code)

  if (is.na(b_idx)) {
    return(diag(n))
  }

  trade_mat <- .extract_trade_matrix_fast(
    btd$bilateral_trade[[b_idx]],
    as.character(areas)
  )
  diag(trade_mat) <- .domestic_own_use(cbs_yr, item, areas)
  if (anyNA(trade_mat)) {
    trade_mat[is.na(trade_mat)] <- 0
  }
  .col_normalize(trade_mat)
}

.extract_trade_matrix <- function(mat_or_val, areas) {
  .extract_trade_matrix_fast(mat_or_val, as.character(areas))
}

.domestic_own_use <- function(cbs_yr, item, areas) {
  keep <- !is.na(cbs_yr$item_cbs_code) & cbs_yr$item_cbs_code == item
  result <- rep(0, length(areas))
  if (!any(keep)) {
    return(result)
  }

  idx <- data.table::chmatch(
    as.character(cbs_yr$polity_code[keep]),
    as.character(areas)
  )
  valid <- !is.na(idx)
  if (!any(valid)) {
    return(result)
  }
  prod <- dplyr::coalesce(as.numeric(cbs_yr$production[keep][valid]), 0)
  exp_v <- dplyr::coalesce(as.numeric(cbs_yr$export[keep][valid]), 0)
  sw <- dplyr::coalesce(as.numeric(cbs_yr$stock_withdrawal[keep][valid]), 0)
  own <- prod + sw - exp_v
  result[idx[valid]] <- pmax(own, 0)
  result
}

# --- Shares matrix ---

.build_shares_matrix <- function(
  trade_shares,
  items,
  n_areas,
  n_items
) {
  n_areas <- as.integer(n_areas)
  n_items <- as.integer(n_items)
  n_rows <- n_areas * n_items
  if (n_areas == 0L || n_items == 0L) {
    return(.empty_dgc(n_rows, n_areas))
  }
  item_keys <- as.character(items)
  triplets <- purrr::imap(
    item_keys,
    .shares_block_triplets,
    trade_shares = trade_shares,
    n_areas = n_areas,
    n_items = n_items
  ) |>
    purrr::compact()
  if (length(triplets) == 0L) {
    return(.empty_dgc(n_rows, n_areas))
  }
  Matrix::sparseMatrix(
    i = unlist(purrr::map(triplets, "i"), use.names = FALSE),
    j = unlist(purrr::map(triplets, "j"), use.names = FALSE),
    x = unlist(purrr::map(triplets, "x"), use.names = FALSE),
    dims = c(n_rows, n_areas),
    repr = "C"
  )
}

.shares_block_triplets <- function(key, k, trade_shares, n_areas, n_items) {
  m <- trade_shares[[key]]
  if (methods::is(m, "sparseMatrix")) {
    mc <- .as_dgc_matrix(m)
    x <- mc@x
    nz <- which(is.na(x) | x != 0)
    if (length(nz) == 0L) {
      return(NULL)
    }
    a_src <- mc@i[nz] + 1L
    a_dst <- findInterval(nz - 1L, mc@p)
    return(list(
      i = (a_src - 1L) * n_items + k,
      j = a_dst,
      x = x[nz]
    ))
  }
  vals <- as.numeric(m)
  nz <- which(is.na(vals) | vals != 0)
  if (length(nz) == 0L) {
    return(NULL)
  }
  a_src <- ((nz - 1L) %% n_areas) + 1L
  a_dst <- ((nz - 1L) %/% n_areas) + 1L
  list(
    i = (a_src - 1L) * n_items + k,
    j = a_dst,
    x = vals[nz]
  )
}

# --- Final demand ---

.build_mr_final_demand <- function(
  cbs_yr,
  shares_mat,
  dims,
  fd_cols
) {
  fd_flat <- .build_fd_flat(cbs_yr, dims, fd_cols)
  .expand_with_shares(
    fd_flat,
    shares_mat,
    dims$n_areas,
    length(fd_cols)
  )
}

.build_fd_flat <- function(cbs_yr, dims, fd_cols) {
  n_items <- dims$n_items
  n_areas <- dims$n_areas
  n_fd <- length(fd_cols)
  n_cols <- n_areas * n_fd
  if (nrow(cbs_yr) == 0L || n_items == 0L || n_cols == 0L) {
    return(Matrix::sparseMatrix(
      i = integer(0L),
      j = integer(0L),
      x = numeric(0L),
      dims = c(n_items, n_cols)
    ))
  }
  a_idx <- match(cbs_yr$polity_code, dims$areas)
  i_idx <- match(cbs_yr$item_cbs_code, dims$items)
  valid <- !is.na(a_idx) & !is.na(i_idx)
  if (!any(valid)) {
    return(Matrix::sparseMatrix(
      i = integer(0L),
      j = integer(0L),
      x = numeric(0L),
      dims = c(n_items, n_cols)
    ))
  }
  a_v <- a_idx[valid]
  i_v <- i_idx[valid]
  ii <- integer(0L)
  jj <- integer(0L)
  xx <- numeric(0L)
  for (k in seq_len(n_fd)) {
    vals <- as.numeric(cbs_yr[[fd_cols[[k]]]][valid])
    keep <- !is.na(vals) & vals != 0
    if (any(keep)) {
      ii <- c(ii, i_v[keep])
      jj <- c(jj, (a_v[keep] - 1L) * n_fd + k)
      xx <- c(xx, vals[keep])
    }
  }
  Matrix::sparseMatrix(
    i = ii,
    j = jj,
    x = xx,
    dims = c(n_items, n_cols)
  )
}

.build_output_vector <- function(cbs_yr, dims, fallback = NULL) {
  n_areas <- length(dims$areas)
  n_items <- length(dims$items)
  output <- numeric(n_areas * n_items)
  if (nrow(cbs_yr) > 0L) {
    a_idx <- match(cbs_yr$polity_code, dims$areas)
    i_idx <- match(cbs_yr$item_cbs_code, dims$items)
    ok <- !is.na(a_idx) & !is.na(i_idx) & !is.na(cbs_yr$production)
    if (any(ok)) {
      pos <- (a_idx[ok] - 1L) * n_items + i_idx[ok]
      output[pos] <- as.numeric(cbs_yr$production[ok])
    }
  }
  if (is.null(fallback)) {
    return(output)
  }
  fallback <- as.numeric(fallback)
  ifelse(output > 0, output, fallback)
}

# --- Stock and leftover adjustments ---

.add_leftover_food <- function(food, excess) {
  dplyr::if_else(excess > 0, dplyr::coalesce(food, 0) + excess, food)
}

.adjust_food_for_leftovers <- function(cbs_yr, su) {
  has_processing <- rlang::has_name(cbs_yr, "processing")
  has_seed <- rlang::has_name(cbs_yr, "seed")
  if ((!has_processing && !has_seed) || nrow(cbs_yr) == 0L) {
    return(cbs_yr)
  }
  out <- cbs_yr
  use_mask <- !is.na(su$type) & su$type == "use"
  if (!any(use_mask)) {
    food <- as.numeric(out$food)
    if (has_processing) {
      proc_v <- dplyr::coalesce(as.numeric(out$processing), 0)
      food <- .add_leftover_food(food, pmax(proc_v, 0))
    }
    if (has_seed) {
      seed_v <- dplyr::coalesce(as.numeric(out$seed), 0)
      food <- .add_leftover_food(food, pmax(seed_v, 0))
    }
    out$food <- food
    return(whep_carry_access(out, cbs_yr, su))
  }
  pg <- su$proc_group[use_mask]
  is_proc <- has_processing &
    !is.na(pg) &
    (pg == "processing" | pg == "slaughtering")
  is_seed <- has_seed & !is.na(pg) & pg == "crop_production"
  keep <- is_proc | is_seed
  if (!any(keep)) {
    food <- as.numeric(out$food)
    if (has_processing) {
      proc_v <- dplyr::coalesce(as.numeric(out$processing), 0)
      food <- .add_leftover_food(food, pmax(proc_v, 0))
    }
    if (has_seed) {
      seed_v <- dplyr::coalesce(as.numeric(out$seed), 0)
      food <- .add_leftover_food(food, pmax(seed_v, 0))
    }
    out$food <- food
    return(whep_carry_access(out, cbs_yr, su))
  }
  u_idx <- which(use_mask)[keep]
  u_val <- dplyr::coalesce(as.numeric(su$value[u_idx]), 0)
  cols <- list(
    year = as.integer(su$year[u_idx]),
    polity_code = as.character(su$polity_code[u_idx]),
    item_cbs_code = as.integer(su$item_cbs_code[u_idx])
  )
  sd_cols <- character()
  if (has_processing) {
    cols$processing_used <- dplyr::if_else(is_proc[keep], u_val, 0)
    sd_cols <- c(sd_cols, "processing_used")
  }
  if (has_seed) {
    cols$seed_used <- dplyr::if_else(is_seed[keep], u_val, 0)
    sd_cols <- c(sd_cols, "seed_used")
  }
  agg <- data.table::setDT(cols)[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = sd_cols
  ]
  cbs_keys <- data.table::setDT(list(
    year = as.integer(out$year),
    polity_code = as.character(out$polity_code),
    item_cbs_code = as.integer(out$item_cbs_code)
  ))
  hit <- agg[
    cbs_keys,
    on = c("year", "polity_code", "item_cbs_code"),
    which = TRUE
  ]
  food <- as.numeric(out$food)
  if (has_processing) {
    pu <- agg[["processing_used"]][hit]
    pu[is.na(pu)] <- 0
    proc_v <- dplyr::coalesce(as.numeric(out$processing), 0)
    food <- .add_leftover_food(food, pmax(proc_v - pu, 0))
  }
  if (has_seed) {
    su_s <- agg[["seed_used"]][hit]
    su_s[is.na(su_s)] <- 0
    seed_v <- dplyr::coalesce(as.numeric(out$seed), 0)
    food <- .add_leftover_food(food, pmax(seed_v - su_s, 0))
  }
  out$food <- food
  whep_carry_access(out, cbs_yr, su)
}

.merge_stock_into_fd <- function(
  y_mat,
  cbs_yr,
  shares_mat,
  dims,
  fd_cols
) {
  sa_idx <- match("stock_addition", fd_cols)
  has_sw <- rlang::has_name(cbs_yr, "stock_withdrawal")
  if (is.na(sa_idx) || !has_sw) {
    return(y_mat)
  }
  # Stock withdrawal is domestic-only: a country can only withdraw
  # from its own stocks. Build a domestic-block vector (no trade
  # share expansion) and subtract from the stock_addition column.
  sw_domestic <- .build_sw_domestic(cbs_yr, dims)
  nz <- which(sw_domestic != 0)
  if (length(nz) == 0L) {
    return(y_mat)
  }
  n_fd <- length(fd_cols)
  a_idx <- ((nz - 1L) %/% dims$n_items) + 1L
  y_col <- (a_idx - 1L) * n_fd + sa_idx
  if (methods::is(y_mat, "sparseMatrix")) {
    delta <- Matrix::sparseMatrix(
      i = nz,
      j = y_col,
      x = -sw_domestic[nz],
      dims = dim(y_mat),
      dimnames = dimnames(y_mat),
      repr = "C"
    )
    return(Matrix::drop0(y_mat + delta))
  }
  idx <- cbind(nz, y_col)
  y_mat[idx] <- y_mat[idx] - sw_domestic[nz]
  y_mat
}

.build_sw_domestic <- function(cbs_yr, dims) {
  key_col <- if (rlang::has_name(cbs_yr, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  n_areas <- length(dims$areas)
  n_items <- length(dims$items)
  sw <- numeric(n_areas * n_items)
  if (nrow(cbs_yr) > 0L) {
    a_idx <- match(cbs_yr[[key_col]], dims$areas)
    i_idx <- match(cbs_yr$item_cbs_code, dims$items)
    ok <- !is.na(a_idx) & !is.na(i_idx) & !is.na(cbs_yr$stock_withdrawal)
    if (any(ok)) {
      pos <- (a_idx[ok] - 1L) * n_items + i_idx[ok]
      sw[pos] <- as.numeric(cbs_yr$stock_withdrawal[ok])
    }
  }
  sw
}

# --- Losses endogenization ---
# Move losses from final demand (Y) to the diagonal of Z,
# treating them as self-use within each country's sub-block.
# This follows the FABIO convention where losses are considered
# an input to the sector itself rather than a final demand.

.endogenize_losses <- function(z_mat, y_mat, dims, fd_cols) {
  losses_idx <- match("losses", fd_cols)
  if (is.na(losses_idx)) {
    return(list(Z = z_mat, Y = y_mat, fd_cols = fd_cols))
  }

  n_fd <- length(fd_cols)

  # Y was expanded by trade shares, so a consuming country's losses
  # are spread across every source block of its losses column
  # (domestic on the diagonal block, imported on off-diagonal ones).
  # Sum each sector's losses across all consuming countries and add
  # them to that sector's own diagonal (self-use). This retains
  # import-sourced losses on Z and conserves total output X, whereas
  # reading only the domestic diagonal block would discard them.
  losses_col_indices <- seq(losses_idx, ncol(y_mat), by = n_fd)
  losses_per_row <- Matrix::rowSums(
    y_mat[, losses_col_indices, drop = FALSE]
  )
  Matrix::diag(z_mat) <- Matrix::diag(z_mat) + losses_per_row

  # Remove losses columns from Y
  y_mat <- y_mat[, -losses_col_indices, drop = FALSE]
  fd_cols <- fd_cols[-losses_idx]

  list(Z = z_mat, Y = y_mat, fd_cols = fd_cols)
}

# --- Diagonal rebalancing ---
# When diag(Z)[i] >= X[i], the diagonal accounts for all output.
# This is mainly due to reporting errors in FAOSTAT (e.g. seed =
# production). Following the original FABIO methodology, we move
# 80% of the diagonal value to final demand (spread proportionally
# across fd categories for the sector's own country) and keep 20%
# on the diagonal.

.rebalance_diagonal <- function(z_mat, y_mat, dims, fd_cols) {
  x_vec <- Matrix::rowSums(z_mat) + Matrix::rowSums(y_mat)
  diag_z <- Matrix::diag(z_mat)
  valid <- (x_vec != 0) & (diag_z >= x_vec)
  fix_idx <- which(valid)
  n_fix <- length(fix_idx)
  if (n_fix == 0L) {
    return(list(Z = z_mat, Y = y_mat))
  }

  cli::cli_inform(
    "  Rebalancing {n_fix} sector{?s} with diag(Z) >= X."
  )

  n_fd <- length(fd_cols)
  n_items <- dims$n_items
  n_areas <- dims$n_areas
  area_idx <- ((fix_idx - 1L) %/% n_items) + 1L
  item_idx <- ((fix_idx - 1L) %% n_items) + 1L

  dom <- .rebal_domestic_fd(y_mat, fix_idx, area_idx, n_areas, n_items, n_fd)
  y_rows <- dom$y_rows
  rs <- rowSums(y_rows)
  use_global <- rs <= 0
  if (any(use_global)) {
    y_rows[use_global, ] <- dom$y_global[item_idx[use_global], , drop = FALSE]
    rs[use_global] <- rowSums(y_rows[use_global, , drop = FALSE])
  }

  apply_fix <- rs > 0
  if (!any(apply_fix)) {
    return(list(Z = z_mat, Y = y_mat))
  }

  f_idx <- fix_idx[apply_fix]
  f_area <- area_idx[apply_fix]
  f_bal <- diag_z[f_idx] * 0.8
  f_delta_y <- f_bal * (y_rows[apply_fix, , drop = FALSE] / rs[apply_fix])

  dy_i <- rep.int(f_idx, n_fd)
  dy_j <- rep.int((f_area - 1L) * n_fd, n_fd) +
    rep(seq_len(n_fd), each = length(f_idx))
  dy_x <- as.vector(f_delta_y)
  keep_y <- dy_x != 0
  if (any(keep_y)) {
    if (methods::is(y_mat, "sparseMatrix")) {
      delta_y <- Matrix::sparseMatrix(
        i = dy_i[keep_y],
        j = dy_j[keep_y],
        x = dy_x[keep_y],
        dims = dim(y_mat),
        dimnames = dimnames(y_mat),
        repr = "C"
      )
      y_mat <- Matrix::drop0(y_mat + delta_y)
    } else {
      idx_y <- cbind(dy_i[keep_y], dy_j[keep_y])
      y_mat[idx_y] <- y_mat[idx_y] + dy_x[keep_y]
    }
  }

  diag_z[f_idx] <- diag_z[f_idx] * 0.2
  Matrix::diag(z_mat) <- diag_z

  list(Z = z_mat, Y = y_mat)
}

.rebal_domestic_fd <- function(
  y_mat,
  fix_idx,
  area_idx,
  n_areas,
  n_items,
  n_fd
) {
  n_fix <- length(fix_idx)
  if (methods::is(y_mat, "sparseMatrix")) {
    y_c <- .as_dgc_matrix(y_mat)
    y_i <- y_c@i + 1L
    y_j <- rep.int(seq_len(ncol(y_c)), diff(y_c@p))
    row_area <- ((y_i - 1L) %/% n_items) + 1L
    col_area <- ((y_j - 1L) %/% n_fd) + 1L
    is_dom <- row_area == col_area
    dom_r <- y_i[is_dom]
    dom_item <- ((dom_r - 1L) %% n_items) + 1L
    dom_fd <- ((y_j[is_dom] - 1L) %% n_fd) + 1L
    dom_x <- y_c@x[is_dom]

    y_global <- as.matrix(Matrix::sparseMatrix(
      i = dom_item,
      j = dom_fd,
      x = dom_x,
      dims = c(n_items, n_fd),
      repr = "C"
    ))
    y_rows <- matrix(0, nrow = n_fix, ncol = n_fd)
    pos <- match(dom_r, fix_idx)
    ok <- !is.na(pos)
    if (any(ok)) {
      y_rows[cbind(pos[ok], dom_fd[ok])] <- dom_x[ok]
    }
    return(list(y_global = y_global, y_rows = y_rows))
  }

  y_global <- matrix(0, nrow = n_items, ncol = n_fd)
  for (a in seq_len(n_areas)) {
    y_cols_a <- ((a - 1L) * n_fd + 1L):(a * n_fd)
    rows_a <- ((a - 1L) * n_items + 1L):(a * n_items)
    y_global <- y_global + as.matrix(y_mat[rows_a, y_cols_a, drop = FALSE])
  }
  row_rep <- rep.int(fix_idx, n_fd)
  col_rep <- rep.int((area_idx - 1L) * n_fd, n_fd) +
    rep(seq_len(n_fd), each = n_fix)
  y_rows <- matrix(
    as.numeric(y_mat[cbind(row_rep, col_rep)]),
    nrow = n_fix,
    ncol = n_fd
  )
  list(y_global = y_global, y_rows = y_rows)
}

# --- Output fixing ---

.fix_negative_output <- function(z_mat, y_mat) {
  rs_z <- Matrix::rowSums(z_mat)
  x_vec <- rs_z + Matrix::rowSums(y_mat)
  neg <- which(x_vec < 0)
  if (length(neg) == 0L) {
    return(list(X = as.numeric(x_vec), Y = y_mat))
  }

  if (methods::is(y_mat, "sparseMatrix")) {
    y_c <- .as_dgc_matrix(y_mat)
    neg_pos <- which(y_c@x < 0)
    if (length(neg_pos) > 0L) {
      neg_r <- y_c@i[neg_pos] + 1L
      hit <- match(neg, neg_r)
      found <- !is.na(hit)
      if (any(found)) {
        fix_i <- neg[found]
        fix_j <- findInterval(neg_pos[hit[found]] - 1L, y_c@p)
        delta <- Matrix::sparseMatrix(
          i = fix_i,
          j = fix_j,
          x = -x_vec[fix_i],
          dims = dim(y_mat),
          dimnames = dimnames(y_mat),
          repr = "C"
        )
        y_mat <- Matrix::drop0(y_mat + delta)
      }
    }
  } else {
    sub <- y_mat[neg, , drop = FALSE]
    sub_neg <- !is.na(sub) & (sub < 0)
    has_neg <- rowSums(sub_neg) > 0
    if (any(has_neg)) {
      fix_i <- neg[has_neg]
      fix_j <- max.col(sub_neg[has_neg, , drop = FALSE], ties.method = "first")
      idx <- cbind(fix_i, fix_j)
      y_mat[idx] <- y_mat[idx] - x_vec[fix_i]
    }
  }

  list(
    X = as.numeric(rs_z + Matrix::rowSums(y_mat)),
    Y = y_mat
  )
}

# --- Matrix utilities ---

.as_dgc_matrix <- function(mat) {
  if (methods::is(mat, "dgCMatrix")) {
    return(mat)
  }
  methods::as(
    methods::as(methods::as(mat, "dMatrix"), "generalMatrix"),
    "CsparseMatrix"
  )
}

.empty_dgc <- function(nrow, ncol, dimnames = list(NULL, NULL)) {
  methods::new(
    "dgCMatrix",
    i = integer(0L),
    p = integer(as.integer(ncol) + 1L),
    x = numeric(0L),
    Dim = c(as.integer(nrow), as.integer(ncol)),
    Dimnames = dimnames
  )
}

.match_su_indices <- function(data, dims) {
  if (
    nrow(data) == 0L ||
      dims$n_areas == 0L ||
      dims$n_procs == 0L ||
      dims$n_items == 0L
  ) {
    return(list(
      area = integer(0L),
      proc = integer(0L),
      item = integer(0L),
      value = numeric(0L)
    ))
  }
  a_idx <- data.table::chmatch(
    as.character(data$polity_code),
    as.character(dims$areas)
  )
  pg_u <- unique(as.character(dims$procs$proc_group))
  pc_u <- unique(dims$procs$proc_cbs_code)
  n_pc <- length(pc_u)
  d_key <- (data.table::chmatch(as.character(dims$procs$proc_group), pg_u) -
    1L) *
    n_pc +
    match(dims$procs$proc_cbs_code, pc_u)
  r_pg <- data.table::chmatch(as.character(data$proc_group), pg_u)
  r_pc <- match(data$proc_cbs_code, pc_u)
  p_idx <- match((r_pg - 1L) * n_pc + r_pc, d_key, incomparables = NA_integer_)
  i_idx <- match(data$item_cbs_code, dims$items, incomparables = NA)
  valid <- !is.na(a_idx) & !is.na(p_idx) & !is.na(i_idx)
  list(
    area = a_idx[valid],
    proc = p_idx[valid],
    item = i_idx[valid],
    value = as.numeric(data$value[valid])
  )
}

.build_block_diag_matrix <- function(data, dims) {
  idx <- .match_su_indices(data, dims)
  Matrix::sparseMatrix(
    i = (idx$area - 1L) * dims$n_procs + idx$proc,
    j = (idx$area - 1L) * dims$n_items + idx$item,
    x = idx$value,
    dims = c(dims$n_areas * dims$n_procs, dims$n_areas * dims$n_items),
    repr = "C"
  )
}

.block_diag <- function(matrices) {
  Matrix::bdiag(matrices)
}

.row_normalize <- function(mat) {
  rs <- Matrix::rowSums(mat)
  rs[rs == 0] <- 1
  Matrix::Diagonal(x = 1 / rs) %*% mat
}

.col_normalize <- function(mat) {
  cs <- Matrix::colSums(mat)
  cs[cs == 0] <- 1
  mat %*% Matrix::Diagonal(x = 1 / cs)
}

# --- Labels and output formatting ---

.build_io_labels <- function(dims) {
  tidyr::expand_grid(
    polity_code = as.character(dims$areas),
    item_cbs_code = dims$items
  ) |>
    dplyr::mutate(index = dplyr::row_number()) |>
    .attach_polity_label_meta()
}

.build_fd_labels <- function(dims, fd_cols) {
  tibble::tibble(
    polity_code = rep(
      as.character(dims$areas),
      each = length(fd_cols)
    ),
    fd_col = rep(fd_cols, times = dims$n_areas)
  ) |>
    .attach_polity_label_meta()
}

# Attach reporting polity metadata directly from `whep::polities` via `match()`
# on `polity_col`, avoiding any integer `area_code` round-trip.
.attach_polity_label_meta <- function(df, polity_col = "polity_code") {
  out <- tibble::as_tibble(df)
  codes <- as.character(out[[polity_col]])
  pol <- whep::polities
  pol_codes <- .subset2(pol, "polity_code")
  idx <- data.table::chmatch(codes, pol_codes)
  if (anyNA(pol_codes)) {
    idx[is.na(codes)] <- NA_integer_
  }
  out[["reporting_polity_code"]] <- codes
  out[["reporting_polity_name"]] <- .subset2(pol, "polity_name")[idx]
  out[["reporting_polity_has_geometry"]] <- .subset2(pol, "has_geometry")[idx]
  out
}

# Resolve ISO3 codes directly from `whep::polities` for polity-native inputs.
.polity_iso3_vec <- function(polity_codes) {
  pol <- whep::polities
  idx <- match(
    as.character(polity_codes),
    .subset2(pol, "polity_code"),
    incomparables = NA_character_
  )
  dplyr::coalesce(
    .subset2(pol, "iso3c")[idx],
    .subset2(pol, "iso3_code")[idx]
  )
}

.io_results_to_tibble <- function(results, years) {
  tibble::tibble(
    year = years,
    Z = purrr::map(results, "Z"),
    Y = purrr::map(results, "Y"),
    X = purrr::map(results, "X"),
    labels = purrr::map(results, "labels"),
    fd_labels = purrr::map(results, "fd_labels")
  )
}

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
#'   columns: `year`, `area_code`, `proc_group`, `proc_cbs_code`,
#'   `item_cbs_code`, `type`, `value`.
#' @param bilateral_trade Tibble from [get_bilateral_trade()]. By
#'   default, this function calls [get_bilateral_trade()]
#'   internally. Must have columns: `year`, `item_cbs_code`,
#'   `bilateral_trade` (list-column of matrices).
#' @param cbs Tibble from [get_wide_cbs()]. By default, this
#'   function calls [get_wide_cbs()] internally. Must have
#'   columns: `year`, `area_code`, `item_cbs_code`, `production`,
#'   `export`, `stock_withdrawal`, `stock_addition`,
#'   plus final demand columns (`food`, `other_uses`). `import` is read
#'   only when `bilateral_trade` is `NULL`, by [get_bilateral_trade()],
#'   which balances the trade matrices against it. `year`, `area_code`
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
#'
#' @return A tibble with one row per year and list-columns:
#'   - `Z`: Inter-industry flow matrix (product-by-product).
#'   - `Y`: Final demand matrix.
#'   - `X`: Total output vector.
#'   - `method_stock_coverage`: the `stock_coverage` choice.
#'   - `labels`: Tibble mapping row/column indices to
#'     `area_code`, `item_cbs_code`, and reporting polity metadata.
#'   - `fd_labels`: Tibble mapping each Y column to its
#'     `area_code` (consuming polity), `fd_col` (demand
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
  stock_coverage = c("known_flows", "abort")
) {
  stock_coverage <- rlang::arg_match(stock_coverage)
  method <- rlang::arg_match(method)
  trade_recovery <- rlang::arg_match(trade_recovery)
  if (!is.null(years) && !is.numeric(years)) {
    cli::cli_abort(
      "{.arg years} must be numeric or NULL."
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
      stock_coverage = stock_coverage
    ))
  }
  build_years <- .build_years(years)
  cbs_method <- .cbs_cache_method(trade_recovery)

  # Build shared pipeline once when using defaults. The chain and its cache keys
  # are shared with get_wide_cbs()/get_processing_coefs() (see R/build_cache.R)
  # so the two paths cannot drift. Results are session-cached
  # (see ?whep_clear_cache).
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

      supply_use <- .cache_get(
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
    bilateral_trade <- .cache_get(
      .cache_key("bilateral_trade", build_years, cbs_method),
      {
        cli::cli_h1("Building bilateral trade matrices")
        get_bilateral_trade(cbs = cbs)
      }
    )
  }
  key_col <- .io_territorial_key(supply_use, cbs, bilateral_trade)
  bilateral_trade <- .io_normalize_btd(bilateral_trade, key_col)
  .validate_io_inputs(supply_use, bilateral_trade, cbs, key_col = key_col)
  if (method == "value" && is.null(prices)) {
    prices <- .cache_get(
      .cache_key("cbs_prices", build_years, cbs_method),
      {
        cli::cli_h1("Building CBS prices for value allocation")
        build_cbs_prices(cbs = cbs)
      }
    )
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
    " " = "Year range: {min(years)}-{max(years)}.",
    " " = "Final demand columns: {.field {fd_cols}}.",
    if (endogenize_losses) " " else NULL,
    if (endogenize_losses) "Losses will be endogenized into Z." else NULL
  ))

  results <- purrr::imap(years, function(yr, i) {
    cli::cli_inform(c(
      ">" = paste0("Year ", yr, " (", i, "/", n_years, ")...")
    ))
    .build_io_year(
      su = dplyr::filter(supply_use, year == yr),
      btd = dplyr::filter(bilateral_trade, year == yr),
      cbs_yr = dplyr::filter(cbs, year == yr),
      fd_cols = fd_cols,
      endogenize_losses = endogenize_losses,
      method = method,
      prices_yr = .io_prices_for_year(prices, yr),
      key_col = key_col
    )
  })

  cli::cli_alert_success("IO model complete.")
  out <- .io_results_to_tibble(results, years) |>
    dplyr::mutate(method_stock_coverage = stock_coverage)
  attr(out, "unknown_stock_accounts") <- stock_missing
  out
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
  stock_coverage = "known_flows"
) {
  years <- .io_requested_years(years)
  cli::cli_inform(c(
    "i" = paste0(
      "Building ",
      length(years),
      " sparse requested years independently."
    )
  ))

  purrr::map(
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
        stock_coverage = stock_coverage
      )
    }
  ) |>
    dplyr::bind_rows()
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
  key_col = "area_code"
) {
  dims <- .get_io_dims(su, cbs_yr, key_col = key_col)
  n_sectors <- dims$n_areas * dims$n_items
  cli::cli_inform(c(
    " " = "  {dims$n_areas} areas, {dims$n_items} items,",
    " " = "  {dims$n_procs} processes -> {n_sectors} sectors."
  ))

  cbs_yr <- .adjust_food_for_leftovers(cbs_yr, su, key_col = key_col)

  cli::cli_inform("  Computing trade shares...")
  trade_shares <- .build_trade_shares(btd, cbs_yr, dims)
  shares_mat <- .build_shares_matrix(
    trade_shares,
    dims$items,
    dims$n_areas,
    dims$n_items
  )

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
  n_neg <- sum(x_vec < 0)
  if (n_neg > 0) {
    cli::cli_warn(
      "  {n_neg} sector{?s} still have negative output."
    )
  }

  io_year <- unique(cbs_yr$year)[1]
  labels <- .build_io_labels(dims, year = io_year)
  fd_labels <- .build_fd_labels(dims, fd_cols, year = io_year)
  list(
    Z = z_mat,
    Y = fixed$Y,
    X = x_vec,
    labels = labels,
    fd_labels = fd_labels
  )
}

# --- Input validation ---

.io_territorial_key <- function(su, cbs, btd = NULL) {
  has_pol <- is.data.frame(su) &&
    is.data.frame(cbs) &&
    rlang::has_name(su, "polity_code") &&
    rlang::has_name(cbs, "polity_code")
  has_area <- is.data.frame(su) &&
    is.data.frame(cbs) &&
    rlang::has_name(su, "area_code") &&
    rlang::has_name(cbs, "area_code")
  if (has_pol && !has_area) {
    return("polity_code")
  }
  if (has_pol && has_area && !is.null(btd) && is.data.frame(btd)) {
    if (
      rlang::has_name(btd, "partner_polity_code") ||
        .btd_uses_polity_dimnames(btd, su$polity_code)
    ) {
      return("polity_code")
    }
  }
  "area_code"
}

.btd_uses_polity_dimnames <- function(btd, polity_codes) {
  if (!rlang::has_name(btd, "bilateral_trade") || nrow(btd) == 0L) {
    return(FALSE)
  }
  first_mat <- btd$bilateral_trade[[1L]]
  if (!is.matrix(first_mat) || is.null(rownames(first_mat))) {
    return(FALSE)
  }
  any(rownames(first_mat) %in% as.character(polity_codes))
}

.io_normalize_btd <- function(btd, key_col) {
  if (!is.data.frame(btd) || rlang::has_name(btd, "bilateral_trade")) {
    return(btd)
  }
  if (
    identical(key_col, "polity_code") &&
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
    return(tibble::tibble(
      year = integer(0L),
      item_cbs_code = integer(0L),
      bilateral_trade = list()
    ))
  }

  pairs <- btd |>
    dplyr::distinct(.data$year, .data$item_cbs_code) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)

  mats <- purrr::map2(pairs$year, pairs$item_cbs_code, function(yr, it) {
    sub <- btd[btd$year == yr & btd$item_cbs_code == it, , drop = FALSE]
    .btd_one_polity_mat(sub)
  })

  tibble::tibble(
    year = pairs$year,
    item_cbs_code = pairs$item_cbs_code,
    bilateral_trade = mats
  )
}

.btd_one_polity_mat <- function(sub) {
  pols <- sort(unique(c(
    as.character(sub$polity_code),
    as.character(sub$partner_polity_code)
  )))
  n <- length(pols)
  mat <- matrix(0, nrow = n, ncol = n, dimnames = list(pols, pols))
  if (nrow(sub) == 0L) {
    return(mat)
  }
  ii <- match(as.character(sub$polity_code), pols)
  jj <- match(as.character(sub$partner_polity_code), pols)
  vals <- as.numeric(sub$value)
  keep <- !is.na(vals) & ii != jj
  if (!any(keep)) {
    return(mat)
  }
  pair_key <- paste(ii[keep], jj[keep], sep = "\r")
  agg <- rowsum(
    matrix(vals[keep], ncol = 1L),
    group = pair_key,
    reorder = FALSE
  )
  parts <- strsplit(rownames(agg), "\r", fixed = TRUE)
  ri <- as.integer(vapply(parts, `[[`, character(1L), 1L))
  ci <- as.integer(vapply(parts, `[[`, character(1L), 2L))
  mat[cbind(ri, ci)] <- agg[, 1L]
  mat
}

.validate_io_inputs <- function(su, btd, cbs, key_col = "area_code") {
  required_su <- c(
    "year",
    key_col,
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
    key_col,
    "item_cbs_code",
    "production",
    "export",
    "stock_withdrawal",
    "stock_addition",
    "food",
    "other_uses"
  )
  # A NA area or item code cannot be placed on the model's axes, which
  # `.get_io_dims()` builds with `sort(unique())`: the row is dropped, with
  # its mass, and nothing says so (whep#181).
  keys <- c("year", key_col, "item_cbs_code")
  su |>
    assert_table_schema(.seam_schema(su, required_su, keys), "supply_use")
  btd |>
    assert_table_schema(.seam_schema(btd, required_btd), "bilateral_trade")
  cbs |>
    assert_table_schema(.seam_schema(cbs, required_cbs, keys), "cbs")
  if (identical(key_col, "polity_code")) {
    .ensure_polity_key(su)
    .ensure_polity_key(cbs)
  }
  invisible(NULL)
}

# --- Dimension helpers ---

.get_io_dims <- function(su, cbs_yr, key_col = "area_code") {
  areas <- sort(unique(c(
    su[[key_col]],
    cbs_yr[[key_col]]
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
    n_procs = nrow(procs),
    key_col = key_col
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
      "area_code",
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
  su |>
    dplyr::filter(type == "supply") |>
    .build_block_diag_matrix(dims)
}

# Export prices for one year, used to weight co-product allocation by value.
.io_prices_for_year <- function(prices, yr) {
  if (is.null(prices)) {
    return(NULL)
  }
  prices |>
    dplyr::filter(.data$year == yr, .data$element == "export")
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
  price_lookup <- prices_yr |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE) |>
    dplyr::select("item_cbs_code", "price")

  key_col <- dims$key_col %||% "area_code"
  su_priced <- su |>
    dplyr::left_join(price_lookup, by = "item_cbs_code") |>
    dplyr::mutate(
      price_ok = .data$type == "supply" &
        !is.na(.data$price) &
        .data$price > 0 &
        is.finite(.data$price)
    )
  su_value <- if (identical(key_col, "polity_code")) {
    su_priced |>
      dplyr::mutate(
        group_ok = all(.data$price_ok | .data$type != "supply"),
        .by = c("year", "polity_code", "proc_group", "proc_cbs_code")
      )
  } else {
    su_priced |>
      dplyr::mutate(
        group_ok = all(.data$price_ok | .data$type != "supply"),
        .by = c(area_code, proc_group, proc_cbs_code)
      )
  }
  su_value <- su_value |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$type == "supply" & .data$group_ok,
        .data$value * .data$price,
        .data$value
      )
    ) |>
    dplyr::select(-"price", -"price_ok", -"group_ok")

  .build_mr_supply(su_value, dims)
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
  key_col <- dims$key_col %||% "area_code"
  use_data <- dplyr::filter(su, type == "use")
  blocks <- purrr::map(dims$areas, function(area) {
    .tidy_to_matrix(
      dplyr::filter(use_data, .data[[key_col]] == area),
      proc_rows = dims$procs,
      item_cols = dims$items
    ) |>
      Matrix::t()
  })
  do.call(cbind, blocks)
}

.expand_with_shares <- function(
  flat_mat,
  shares_mat,
  n_areas,
  n_cols_per_area
) {
  n_items <- nrow(flat_mat)
  x_exp <- flat_mat[
    rep(seq_len(n_items), n_areas),
    ,
    drop = FALSE
  ]
  y_exp <- shares_mat[,
    rep(seq_len(n_areas), each = n_cols_per_area),
    drop = FALSE
  ]
  methods::as(y_exp * x_exp, "CsparseMatrix")
}

# --- Trade shares ---

.build_trade_shares <- function(btd, cbs_yr, dims) {
  key_col <- dims$key_col %||% "area_code"
  purrr::map(dims$items, function(item) {
    .item_trade_shares(btd, cbs_yr, item, dims$areas, key_col = key_col)
  }) |>
    purrr::set_names(as.character(dims$items))
}

.item_trade_shares <- function(
  btd,
  cbs_yr,
  item,
  areas,
  key_col = "area_code"
) {
  n <- length(areas)
  btd_row <- dplyr::filter(btd, item_cbs_code == item)

  if (nrow(btd_row) == 0) {
    return(diag(n))
  }

  trade_mat <- .extract_trade_matrix(
    btd_row$bilateral_trade[[1]],
    areas
  )
  diag(trade_mat) <- .domestic_own_use(
    cbs_yr,
    item,
    areas,
    key_col = key_col
  )
  .col_normalize(trade_mat)
}

.extract_trade_matrix <- function(mat_or_val, areas) {
  n <- length(areas)
  if (!is.matrix(mat_or_val)) {
    mat_or_val <- matrix(
      mat_or_val,
      nrow = 1,
      ncol = 1
    )
  }
  areas_chr <- as.character(areas)
  has_names <- !is.null(rownames(mat_or_val)) &&
    !is.null(colnames(mat_or_val))
  if (has_names) {
    result <- matrix(0, nrow = n, ncol = n)
    available_rows <- intersect(areas_chr, rownames(mat_or_val))
    available_cols <- intersect(areas_chr, colnames(mat_or_val))
    if (length(available_rows) > 0 && length(available_cols) > 0) {
      result[
        match(available_rows, areas_chr),
        match(available_cols, areas_chr)
      ] <- mat_or_val[
        available_rows,
        available_cols,
        drop = FALSE
      ]
    }
    return(result)
  }
  if (nrow(mat_or_val) == n && ncol(mat_or_val) == n) {
    return(mat_or_val)
  }
  matrix(0, nrow = n, ncol = n)
}

.domestic_own_use <- function(cbs_yr, item, areas, key_col = "area_code") {
  cbs_item <- dplyr::filter(cbs_yr, item_cbs_code == item)
  result <- rep(0, length(areas))
  if (nrow(cbs_item) == 0) {
    return(result)
  }

  idx <- match(cbs_item[[key_col]], areas)
  valid <- !is.na(idx)
  own <- cbs_item$production[valid] +
    dplyr::coalesce(cbs_item$stock_withdrawal[valid], 0) -
    cbs_item$export[valid]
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
  share_blocks <- purrr::map(
    as.character(items),
    ~ trade_shares[[.x]]
  )
  big <- do.call(rbind, share_blocks)
  row_order <- .interleave_index(n_areas, n_items)
  methods::as(big[row_order, , drop = FALSE], "CsparseMatrix")
}

.interleave_index <- function(n_areas, n_items) {
  as.vector(t(matrix(
    seq_len(n_items * n_areas),
    nrow = n_areas,
    ncol = n_items
  )))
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
  key_col <- dims$key_col %||% "area_code"
  if (identical(key_col, "polity_code")) {
    return(.build_fd_flat_polity(cbs_yr, dims, fd_cols))
  }
  template <- tidyr::expand_grid(
    area_code = dims$areas,
    item_cbs_code = dims$items
  )
  fd_data <- cbs_yr |>
    dplyr::select(
      area_code,
      item_cbs_code,
      dplyr::all_of(fd_cols)
    )
  merged <- template |>
    dplyr::left_join(
      fd_data,
      by = c("area_code", "item_cbs_code")
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(fd_cols),
      ~ tidyr::replace_na(.x, 0)
    ))
  blocks <- purrr::map(dims$areas, function(area) {
    merged |>
      dplyr::filter(area_code == area) |>
      dplyr::arrange(
        match(item_cbs_code, dims$items)
      ) |>
      dplyr::select(dplyr::all_of(fd_cols)) |>
      as.matrix() |>
      methods::as("CsparseMatrix")
  })
  do.call(cbind, blocks)
}

.build_fd_flat_polity <- function(cbs_yr, dims, fd_cols) {
  yr <- unique(cbs_yr$year)[1L]
  template <- tidyr::expand_grid(
    year = yr,
    polity_code = dims$areas,
    item_cbs_code = dims$items
  )
  fd_data <- cbs_yr |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      dplyr::all_of(fd_cols)
    )
  merged <- template |>
    dplyr::left_join(
      fd_data,
      by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(fd_cols),
      ~ tidyr::replace_na(.x, 0)
    ))
  blocks <- purrr::map(dims$areas, function(area) {
    merged |>
      dplyr::filter(.data$polity_code == area) |>
      dplyr::arrange(match(.data$item_cbs_code, dims$items)) |>
      dplyr::select(dplyr::all_of(fd_cols)) |>
      as.matrix() |>
      methods::as("CsparseMatrix")
  })
  do.call(cbind, blocks)
}

.build_output_vector <- function(cbs_yr, dims, fallback = NULL) {
  key_col <- dims$key_col %||% "area_code"
  if (identical(key_col, "polity_code")) {
    return(.build_output_vec_polity(cbs_yr, dims, fallback))
  }
  template <- tidyr::expand_grid(
    area_code = dims$areas,
    item_cbs_code = dims$items
  )
  output <- template |>
    dplyr::left_join(
      cbs_yr |>
        dplyr::select(area_code, item_cbs_code, production),
      by = c("area_code", "item_cbs_code")
    ) |>
    dplyr::arrange(
      match(.data$area_code, dims$areas),
      match(.data$item_cbs_code, dims$items)
    ) |>
    dplyr::mutate(
      production = tidyr::replace_na(.data$production, 0)
    ) |>
    dplyr::pull(.data$production)

  if (is.null(fallback)) {
    return(as.numeric(output))
  }

  fallback <- as.numeric(fallback)
  output <- ifelse(output > 0, output, fallback)
  as.numeric(output)
}

.build_output_vec_polity <- function(cbs_yr, dims, fallback = NULL) {
  yr <- unique(cbs_yr$year)[1L]
  template <- tidyr::expand_grid(
    year = yr,
    polity_code = dims$areas,
    item_cbs_code = dims$items
  )
  output <- template |>
    dplyr::left_join(
      cbs_yr |>
        dplyr::select("year", "polity_code", "item_cbs_code", "production"),
      by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::arrange(
      match(.data$polity_code, dims$areas),
      match(.data$item_cbs_code, dims$items)
    ) |>
    dplyr::mutate(
      production = tidyr::replace_na(.data$production, 0)
    ) |>
    dplyr::pull(.data$production)

  if (is.null(fallback)) {
    return(as.numeric(output))
  }

  fallback <- as.numeric(fallback)
  output <- ifelse(output > 0, output, fallback)
  as.numeric(output)
}

# --- Stock and leftover adjustments ---

.adjust_food_for_leftovers <- function(cbs_yr, su, key_col = "area_code") {
  has_processing <- rlang::has_name(cbs_yr, "processing")
  has_seed <- rlang::has_name(cbs_yr, "seed")
  if (!has_processing && !has_seed) {
    return(cbs_yr)
  }
  if (identical(key_col, "polity_code")) {
    return(.adjust_leftovers_polity(cbs_yr, su, has_processing, has_seed))
  }
  su_used <- .compute_su_used(su, has_processing, has_seed)
  cbs_yr |>
    dplyr::left_join(su_used, by = c("area_code", "item_cbs_code")) |>
    .apply_leftovers(has_processing, has_seed)
}

.adjust_leftovers_polity <- function(cbs_yr, su, has_processing, has_seed) {
  su_used <- .compute_su_used_polity(su, has_processing, has_seed)
  cbs_yr |>
    dplyr::left_join(su_used, by = c("year", "polity_code", "item_cbs_code")) |>
    .apply_leftovers(has_processing, has_seed)
}

.compute_su_used_polity <- function(su, has_processing, has_seed) {
  parts <- list()
  if (has_processing) {
    parts$proc <- su |>
      dplyr::filter(
        .data$type == "use",
        .data$proc_group %in% c("processing", "slaughtering")
      ) |>
      dplyr::summarise(
        processing_used = sum(.data$value),
        .by = c("year", "polity_code", "item_cbs_code")
      )
  }
  if (has_seed) {
    parts$seed <- su |>
      dplyr::filter(
        .data$type == "use",
        .data$proc_group == "crop_production"
      ) |>
      dplyr::summarise(
        seed_used = sum(.data$value),
        .by = c("year", "polity_code", "item_cbs_code")
      )
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  dplyr::full_join(
    parts$proc,
    parts$seed,
    by = c("year", "polity_code", "item_cbs_code")
  )
}

.compute_su_used <- function(su, has_processing, has_seed) {
  parts <- list()
  if (has_processing) {
    parts$proc <- su |>
      dplyr::filter(
        type == "use",
        proc_group %in% c("processing", "slaughtering")
      ) |>
      dplyr::summarise(
        processing_used = sum(value),
        .by = c(area_code, item_cbs_code)
      )
  }
  if (has_seed) {
    parts$seed <- su |>
      dplyr::filter(
        type == "use",
        proc_group == "crop_production"
      ) |>
      dplyr::summarise(
        seed_used = sum(value),
        .by = c(area_code, item_cbs_code)
      )
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  dplyr::full_join(
    parts$proc,
    parts$seed,
    by = c("area_code", "item_cbs_code")
  )
}

.apply_leftovers <- function(data, has_processing, has_seed) {
  if (has_processing) {
    data <- data |>
      dplyr::mutate(
        processing_used = tidyr::replace_na(
          processing_used,
          0
        ),
        food = food + pmax(processing - processing_used, 0)
      ) |>
      dplyr::select(-processing_used)
  }
  if (has_seed) {
    data <- data |>
      dplyr::mutate(
        seed_used = tidyr::replace_na(seed_used, 0),
        food = food + pmax(seed - seed_used, 0)
      ) |>
      dplyr::select(-seed_used)
  }
  data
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
  n_fd <- length(fd_cols)
  for (a in seq_len(dims$n_areas)) {
    y_col <- (a - 1L) * n_fd + sa_idx
    rows <- ((a - 1L) * dims$n_items + 1L):(a * dims$n_items)
    y_mat[rows, y_col] <- y_mat[rows, y_col] -
      sw_domestic[
        ((a - 1L) * dims$n_items + 1L):(a * dims$n_items)
      ]
  }
  y_mat
}

.build_sw_domestic <- function(cbs_yr, dims) {
  key_col <- dims$key_col %||% "area_code"
  if (identical(key_col, "polity_code")) {
    return(.build_sw_domestic_polity(cbs_yr, dims))
  }
  template <- tidyr::expand_grid(
    area_code = dims$areas,
    item_cbs_code = dims$items
  )
  merged <- template |>
    dplyr::left_join(
      cbs_yr |>
        dplyr::select(area_code, item_cbs_code, stock_withdrawal),
      by = c("area_code", "item_cbs_code")
    ) |>
    dplyr::mutate(
      stock_withdrawal = tidyr::replace_na(stock_withdrawal, 0)
    )
  merged$stock_withdrawal
}

.build_sw_domestic_polity <- function(cbs_yr, dims) {
  yr <- unique(cbs_yr$year)[1L]
  template <- tidyr::expand_grid(
    year = yr,
    polity_code = dims$areas,
    item_cbs_code = dims$items
  )
  merged <- template |>
    dplyr::left_join(
      cbs_yr |>
        dplyr::select(
          "year",
          "polity_code",
          "item_cbs_code",
          "stock_withdrawal"
        ),
      by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::mutate(
      stock_withdrawal = tidyr::replace_na(.data$stock_withdrawal, 0)
    )
  merged$stock_withdrawal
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
  n_fix <- sum(valid)
  if (n_fix == 0) {
    return(list(Z = z_mat, Y = y_mat))
  }

  cli::cli_inform(
    "  Rebalancing {n_fix} sector{?s} with diag(Z) >= X."
  )

  # Pre-compute global Y totals per (item, fd_category) by
  # summing across all countries for each commodity.
  n_fd <- length(fd_cols)
  n_items <- dims$n_items
  n_areas <- dims$n_areas
  y_global <- matrix(0, nrow = n_items, ncol = n_fd)
  for (a in seq_len(n_areas)) {
    y_cols_a <- ((a - 1L) * n_fd + 1L):(a * n_fd)
    rows_a <- ((a - 1L) * n_items + 1L):(a * n_items)
    block <- as.matrix(
      y_mat[rows_a, y_cols_a, drop = FALSE]
    )
    y_global <- y_global + block
  }

  for (i in which(valid)) {
    # Find which country and item this sector belongs to
    area_idx <- ((i - 1) %/% n_items) + 1L
    item_idx <- ((i - 1) %% n_items) + 1L
    # Columns of Y belonging to this country
    y_cols <- ((area_idx - 1L) * n_fd + 1L):(area_idx * n_fd)
    y_row <- as.numeric(y_mat[i, y_cols])

    # If this sector has no positive domestic final demand, use
    # global average across all countries for this commodity
    if (sum(y_row) <= 0) {
      y_row <- y_global[item_idx, ]
    }

    if (sum(y_row) > 0) {
      bal <- diag_z[i] * 0.8
      share <- y_row / sum(y_row)
      y_mat[i, y_cols] <- y_mat[i, y_cols] + bal * share
      z_mat[i, i] <- diag_z[i] * 0.2
    }
  }

  list(Z = z_mat, Y = y_mat)
}

# --- Output fixing ---

.fix_negative_output <- function(z_mat, y_mat) {
  x_vec <- Matrix::rowSums(z_mat) + Matrix::rowSums(y_mat)
  neg <- which(x_vec < 0)
  if (length(neg) == 0) {
    return(list(X = as.numeric(x_vec), Y = y_mat))
  }

  for (i in neg) {
    deficit <- -x_vec[i]
    y_row <- y_mat[i, ]
    y_neg <- which(y_row < 0)
    if (length(y_neg) > 0) {
      y_mat[i, y_neg[1]] <- y_mat[i, y_neg[1]] + deficit
    }
  }
  list(
    X = as.numeric(
      Matrix::rowSums(z_mat) + Matrix::rowSums(y_mat)
    ),
    Y = y_mat
  )
}

# --- Matrix utilities ---

.tidy_to_matrix <- function(data, proc_rows, item_cols) {
  n_procs <- nrow(proc_rows)
  n_items <- length(item_cols)
  if (nrow(data) == 0) {
    return(Matrix::sparseMatrix(
      i = integer(0),
      j = integer(0),
      x = numeric(0),
      dims = c(n_procs, n_items)
    ))
  }

  agg <- data |>
    dplyr::inner_join(
      proc_rows |>
        dplyr::mutate(proc_idx = dplyr::row_number()),
      by = c("proc_group", "proc_cbs_code")
    ) |>
    dplyr::mutate(
      item_idx = match(item_cbs_code, item_cols)
    ) |>
    dplyr::filter(!is.na(item_idx)) |>
    dplyr::summarise(
      value = sum(value),
      .by = c(proc_idx, item_idx)
    )
  Matrix::sparseMatrix(
    i = agg$proc_idx,
    j = agg$item_idx,
    x = agg$value,
    dims = c(n_procs, n_items)
  )
}

.build_block_diag_matrix <- function(data, dims) {
  key_col <- dims$key_col %||% "area_code"
  blocks <- purrr::map(dims$areas, function(area) {
    .tidy_to_matrix(
      dplyr::filter(data, .data[[key_col]] == area),
      proc_rows = dims$procs,
      item_cols = dims$items
    )
  })
  .block_diag(blocks)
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

.build_io_labels <- function(dims, year = NULL) {
  key_col <- dims$key_col %||% "area_code"
  if (identical(key_col, "polity_code")) {
    return(
      tidyr::expand_grid(
        polity_code = as.character(dims$areas),
        item_cbs_code = dims$items
      ) |>
        dplyr::mutate(index = dplyr::row_number()) |>
        .attach_polity_label_meta()
    )
  }
  tidyr::expand_grid(
    area_code = dims$areas,
    item_cbs_code = dims$items
  ) |>
    dplyr::mutate(index = dplyr::row_number()) |>
    .add_label_polity_cols(year = year)
}

.build_fd_labels <- function(dims, fd_cols, year = NULL) {
  key_col <- dims$key_col %||% "area_code"
  if (identical(key_col, "polity_code")) {
    return(
      tibble::tibble(
        polity_code = rep(
          as.character(dims$areas),
          each = length(fd_cols)
        ),
        fd_col = rep(fd_cols, times = dims$n_areas)
      ) |>
        .attach_polity_label_meta()
    )
  }
  tibble::tibble(
    area_code = rep(
      dims$areas,
      each = length(fd_cols)
    ),
    fd_col = rep(fd_cols, times = dims$n_areas)
  ) |>
    .add_label_polity_cols(year = year)
}

# Attach reporting polity metadata directly from `whep::polities` via `match()`
# on `polity_col`, avoiding any integer `area_code` round-trip.
.attach_polity_label_meta <- function(df, polity_col = "polity_code") {
  out <- tibble::as_tibble(df)
  codes <- as.character(out[[polity_col]])
  pol <- whep::polities
  idx <- match(
    codes,
    .subset2(pol, "polity_code"),
    incomparables = NA_character_
  )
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

# Offline Policy-18 diagnostic for pre-1961 fish and aquatic-product unbacked
# supply (booked as a stock draw under balance_residual or as negative
# balance_discrepancy under source accounting; whep#1543).
#
# Purely diagnostic: mutates no published CBS or production outputs.

#' Diagnose pre-1961 unbacked fish supply and candidate CBS treatments
#'
#' @description
#' Quantifies pre-1961 fish and aquatic-product (CBS items `2761` through
#' `2782`) supply that has back-cast uses (`food`, `feed`, `other_uses`) but no
#' backing production or trade (`whep#1543`), optionally paired with CBS-mapped
#' FAO FishStat live-weight production from [map_fishstat_to_cbs()].
#'
#' Handles both WHEP commodity balance accounting contracts without mutating any
#' published balance-sheet value (Policy 18):
#' - `method_cbs_account = "source"` (current default): unbacked pre-1961 fish
#'   supply carries `stock_variation = NA` (`source = "unobserved_stock"`) and
#'   sits in negative `balance_discrepancy`.
#' - `method_cbs_account = "balance_residual"` (legacy): unbacked pre-1961 fish
#'   supply sits directly in negative `stock_variation` (or positive
#'   `stock_withdrawal` in wide format).
#'
#' Compares three Policy-18 candidate treatments with exact row-level and
#' global mass-conservation checks:
#' - `"legacy_stock_draw"` (default): reproduces the supplied CBS balance
#'   unchanged, leaving all unbacked pre-1961 fish use in the closing stock or
#'   discrepancy term.
#' - `"fishstat_production_fill"`: fills missing pre-anchor fish production on
#'   CBS keys from `fishstat_cbs` (linking pre-1961 historical polities via
#'   [polities] succession and active [polity_containment] edges when enabled)
#'   and decomposes the remaining balance into local stock draw closed,
#'   remaining unbacked deficit (net imports, processed fish oils `2781`/`2782`,
#'   and proxy over-backcast uses), implied net-export surplus, off-CBS adopted
#'   FishStat tonnage, and unresolved FishStat tonnage.
#' - `"zero_stock_balance"`: fills missing pre-anchor production to match
#'   unbacked domestic supply (`stock_variation = 0` or
#'   `balance_discrepancy = 0`), quantifying the implied closed-economy
#'   production lift needed to eliminate the accounting plug without trade.
#'
#' @param cbs Data frame or tibble in either long CBS format (columns `year`,
#'   `item_cbs_code`, `element`, `value`, plus `polity_code`,
#'   `reporting_polity_code`, or `area_code`, and optional `source`, `unit`,
#'   `method_cbs_account`) or wide CBS format (columns `year`, `item_cbs_code`,
#'   `domestic_supply`, plus a territorial key and optional `production`,
#'   `import`, `export`, `stock_variation`, `stock_addition`,
#'   `stock_withdrawal`, `balance_discrepancy`, `residuals`, `food`, `feed`,
#'   `other_uses`, `processing`, `processing_primary`, `seed`, `unit`).
#' @param fishstat_cbs Optional data frame or tibble of CBS-mapped FishStat
#'   live-weight production (from [map_fishstat_to_cbs()]) carrying `year`,
#'   `polity_code`, `item_cbs_code`, and `value` (or `production`), plus
#'   optional `coverage_status` and `mapping_status`. Required when `treatment`
#'   is `"fishstat_production_fill"`. Default `NULL`.
#' @param years Optional integer vector of calendar years to diagnose. When
#'   `NULL` (default), selects all pre-anchor years (`year < anchor_year`)
#'   present in `cbs` fish rows. Post-anchor rows (`year >= anchor_year`), when
#'   included in `years`, remain untouched under every treatment so the
#'   pre-1961 to 1961 seam stays directly visible.
#' @param treatment Character scalar selecting the active treatment populated
#'   in `rows`, `by_year`, `by_item`, `by_polity`, and `summary`: one of
#'   `"legacy_stock_draw"` (default), `"fishstat_production_fill"`, or
#'   `"zero_stock_balance"`.
#' @param options Optional named list overriding diagnostic settings:
#'   - `anchor_year`: Integer scalar first FAOSTAT CBS year. Default `1961L`.
#'   - `fish_codes`: Integer vector of CBS fish item codes to inspect. Defaults
#'     to all 11 CBS fish and aquatic items (`2761L` through `2767L`, `2769L`,
#'     `2775L`, `2781L`, and `2782L`).
#'   - `stock_convention`: Sign convention of `stock_variation` in `cbs`:
#'     `"addition_positive"` (default, WHEP standard) or
#'     `"withdrawal_positive"` (raw FAOSTAT old balances).
#'   - `link_lineage`: Logical scalar; if `TRUE` (default), walks deterministic
#'     [polities] succession edges to align pre-1961 FishStat polities (such as
#'     `USA-1867-1959` and `JPN-1945-1952`) onto CBS anchor polities.
#'   - `link_containment`: Logical scalar; if `TRUE` (default), links an
#'     adopted FishStat polity absent from `cbs` to its unique active year-valid
#'     container in [polity_containment] when that container is present in `cbs`
#'     (such as `BEL-1831-2025` inside `BLX-1850-1999`).
#'   - `top_n`: Positive number (`Inf` allowed, default `Inf`) capping the rows
#'     returned in `by_polity`.
#'   - `tol`: Positive numeric scalar tolerance for mass-conservation checks.
#'     Default `1e-6`.
#'
#' @return Named list of seven tibbles, each preserving restricted-input
#'   provenance via [whep_carry_access()]:
#'   - `summary`: One-row global rollup of CBS fish supply, unbacked gap,
#'     FishStat coverage, active-treatment residual, and conservation flags.
#'   - `by_year`: Annual totals across diagnosed years.
#'   - `by_item`: Per-CBS-item rollup distinguishing the 9 primary fish groups
#'     from processed fish oils (`2781`, `2782`).
#'   - `by_polity`: Per-polity rollup ranked by unbacked supply and FishStat
#'     tonnage (optionally truncated to `options$top_n`).
#'   - `treatment_comparison`: Three-row table comparing `"legacy_stock_draw"`,
#'     `"fishstat_production_fill"`, and `"zero_stock_balance"` with exact
#'     conservation checks.
#'   - `fishstat_reconciliation`: Provenance partition of FishStat tonnage into
#'     `"direct"`, `"lineage"`, `"containment"`, `"off_cbs_item"`,
#'     `"off_cbs_polity"`, and `"unresolved"` (empty when `fishstat_cbs` is
#'     `NULL`).
#'   - `rows`: Key-level `(year, polity_code, item_cbs_code)` table carrying
#'     legacy and active-treatment balance terms and `method_fish_balance`.
#'
#' @seealso [diagnose_pre1961_fish_production()], [diagnose_zero_stock_effect()],
#'   [map_fishstat_to_cbs()], [build_commodity_balances()]
#' @export
#'
#' @examples
#' cbs_demo <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~production,
#'   ~import, ~export, ~stock_variation, ~balance_discrepancy, ~food, ~feed,
#'   1955L, "JPN-1952-2025", 2763L,          2400,             0,
#'   0,       0,       NA_real_,         -2400,                1800,  600,
#'   1955L, "NOR-1800-2025", 2763L,          300,              0,
#'   0,       0,       NA_real_,         -300,                 200,   100,
#'   1955L, "JPN-1952-2025", 2781L,          100,              0,
#'   0,       0,       NA_real_,         -100,                 20,    80
#' )
#' fs_demo <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~value, ~coverage_status,
#'   1955L, "JPN-1952-2025", 2763L,          2000,   "adopted",
#'   1955L, "NOR-1800-2025", 2763L,          900,    "adopted"
#' )
#' diag <- diagnose_pre1961_fish_stock_draw(
#'   cbs_demo,
#'   fishstat_cbs = fs_demo,
#'   years = 1955L
#' )
#' diag$treatment_comparison[, c(
#'   "treatment",
#'   "production_t",
#'   "local_draw_closed_t",
#'   "remaining_deficit_t",
#'   "implied_surplus_t",
#'   "identity_conserved"
#' )]
# nolint start: object_length_linter.
diagnose_pre1961_fish_stock_draw <- function(
  # nolint end
  cbs,
  fishstat_cbs = NULL,
  years = NULL,
  treatment = c(
    "legacy_stock_draw",
    "fishstat_production_fill",
    "zero_stock_balance"
  ),
  options = list()
) {
  trt <- rlang::arg_match(treatment)
  opts <- .fcd_parse_options(options)
  .fcd_validate_inputs(cbs, fishstat_cbs, years, trt)

  cbs_norm <- .fcd_prepare_cbs(cbs, years, opts)
  if (nrow(cbs_norm$panel) == 0L) {
    empty_res <- .fcd_empty_result(trt)
    return(.fcd_carry_all(empty_res, cbs, fishstat_cbs))
  }

  sel_years <- sort(unique(cbs_norm$panel$year))
  panel_pols <- sort(unique(stats::na.omit(cbs_norm$panel$polity_code)))
  cbs_keys <- paste(
    cbs_norm$panel$year,
    cbs_norm$panel$polity_code,
    cbs_norm$panel$item_cbs_code,
    sep = "\r"
  )
  fs_prep <- .fcd_prepare_fishstat(
    fishstat_cbs = fishstat_cbs,
    sel_years = sel_years,
    cbs_pols = panel_pols,
    cbs_keys = cbs_keys,
    opts = opts
  )

  evals <- .fcd_evaluate_all(cbs_norm$panel, fs_prep, opts)
  active <- evals[[trt]]

  res <- list(
    summary = .fcd_build_summary(
      active = active,
      cbs_norm = cbs_norm,
      fs_prep = fs_prep,
      trt = trt,
      opts = opts
    ),
    by_year = .fcd_build_by_year(active, fs_prep, opts),
    by_item = .fcd_build_by_item(active, fs_prep),
    by_polity = .fcd_build_by_polity(active, fs_prep, opts),
    treatment_comparison = .fcd_build_comparison(evals, fs_prep, trt, opts),
    fishstat_reconciliation = fs_prep$reconciliation,
    rows = .fcd_format_rows(active)
  )
  .fcd_carry_all(res, cbs, fishstat_cbs)
}

# Constants & options --------------------------------------------------------

.fcd_default_fish_codes <- function() {
  c(
    2761L,
    2762L,
    2763L,
    2764L,
    2765L,
    2766L,
    2767L,
    2769L,
    2775L,
    2781L,
    2782L
  )
}

.fcd_primary_fish_codes <- function() {
  c(2761L, 2762L, 2763L, 2764L, 2765L, 2766L, 2767L, 2769L, 2775L)
}

.fcd_oil_fish_codes <- function() {
  c(2781L, 2782L)
}

.fcd_treatments <- function() {
  c("legacy_stock_draw", "fishstat_production_fill", "zero_stock_balance")
}

.fcd_parse_options <- function(options) {
  defaults <- list(
    anchor_year = 1961L,
    fish_codes = .fcd_default_fish_codes(),
    stock_convention = "addition_positive",
    link_lineage = TRUE,
    link_containment = TRUE,
    top_n = Inf,
    tol = 1e-6
  )
  if (!is.list(options)) {
    cli::cli_abort(
      "{.arg options} must be a named list.",
      class = "whep_fish_cbs_diag_args"
    )
  }
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "All entries in {.arg options} must be named.",
        class = "whep_fish_cbs_diag_args"
      )
    }
    bad <- setdiff(nms, names(defaults))
    if (length(bad) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg options} {cli::qty(length(bad))}key{?s}.",
          "x" = "Not recognised: {.val {bad}}.",
          "i" = "Allowed keys: {.val {names(defaults)}}."
        ),
        class = "whep_fish_cbs_diag_args"
      )
    }
    defaults[nms] <- options
  }

  ay <- defaults$anchor_year
  if (
    !is.numeric(ay) ||
      length(ay) != 1L ||
      !is.finite(ay) ||
      ay != trunc(ay)
  ) {
    cli::cli_abort(
      "{.arg options$anchor_year} must be a single whole calendar year.",
      class = "whep_fish_cbs_diag_args"
    )
  }
  defaults$anchor_year <- as.integer(ay)

  fc <- defaults$fish_codes
  if (
    !is.numeric(fc) ||
      length(fc) == 0L ||
      any(!is.finite(fc)) ||
      any(fc != trunc(fc))
  ) {
    cli::cli_abort(
      "{.arg options$fish_codes} must be a non-empty integer vector.",
      class = "whep_fish_cbs_diag_args"
    )
  }
  defaults$fish_codes <- sort(unique(as.integer(fc)))

  sc <- defaults$stock_convention
  defaults$stock_convention <- rlang::arg_match(
    sc,
    c("addition_positive", "withdrawal_positive"),
    error_arg = "options$stock_convention"
  )

  if (!rlang::is_bool(defaults$link_lineage)) {
    cli::cli_abort(
      "{.arg options$link_lineage} must be {.code TRUE} or {.code FALSE}.",
      class = "whep_fish_cbs_diag_args"
    )
  }
  if (!rlang::is_bool(defaults$link_containment)) {
    cli::cli_abort(
      "{.arg options$link_containment} must be {.code TRUE} or {.code FALSE}.",
      class = "whep_fish_cbs_diag_args"
    )
  }

  tn <- defaults$top_n
  if (!is.numeric(tn) || length(tn) != 1L || is.na(tn) || tn < 1) {
    cli::cli_abort(
      "{.arg options$top_n} must be a single number >= 1 (or Inf).",
      class = "whep_fish_cbs_diag_args"
    )
  }

  tol <- defaults$tol
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol <= 0) {
    cli::cli_abort(
      "{.arg options$tol} must be a single positive finite number.",
      class = "whep_fish_cbs_diag_args"
    )
  }
  defaults
}

# Boundary validation --------------------------------------------------------

.fcd_validate_inputs <- function(cbs, fishstat_cbs, years, trt) {
  if (!is.data.frame(cbs)) {
    cli::cli_abort(
      "{.arg cbs} must be a data frame or tibble.",
      class = "whep_fish_cbs_diag_schema"
    )
  }
  if (rlang::has_name(cbs, "unit")) {
    .abort_if_units_mixed(cbs, "cbs")
  }
  if (!is.null(years)) {
    bad_y <- !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(years != trunc(years))
    if (bad_y) {
      cli::cli_abort(
        "{.arg years} must be NULL or a non-empty vector of whole years.",
        class = "whep_fish_cbs_diag_args"
      )
    }
  }
  if (identical(trt, "fishstat_production_fill") && is.null(fishstat_cbs)) {
    cli::cli_abort(
      c(
        paste0(
          "{.arg fishstat_cbs} must be supplied when {.arg treatment} is ",
          "{.val fishstat_production_fill}."
        ),
        "i" = paste0(
          "Pass mapped FishStat production from ",
          "{.fn map_fishstat_to_cbs} or choose {.val legacy_stock_draw} or ",
          "{.val zero_stock_balance}."
        )
      ),
      class = "whep_fish_cbs_diag_args"
    )
  }
  if (!is.null(fishstat_cbs)) {
    .fcd_validate_fishstat_schema(fishstat_cbs)
  }
  invisible(NULL)
}

.fcd_validate_fishstat_schema <- function(fishstat_cbs) {
  if (!is.data.frame(fishstat_cbs)) {
    cli::cli_abort(
      "{.arg fishstat_cbs} must be a data frame or tibble.",
      class = "whep_fish_cbs_diag_schema"
    )
  }
  has_val <- rlang::has_name(fishstat_cbs, "value") ||
    rlang::has_name(fishstat_cbs, "production")
  req <- c("year", "polity_code", "item_cbs_code")
  miss <- req[!rlang::has_name(fishstat_cbs, req)]
  if (length(miss) > 0L || !has_val) {
    cli::cli_abort(
      c(
        "{.arg fishstat_cbs} is missing required columns.",
        if (length(miss) > 0L) c("x" = "Missing: {.field {miss}}."),
        if (!has_val) {
          c("x" = "Expected {.field value} or {.field production}.")
        }
      ),
      class = "whep_fish_cbs_diag_schema"
    )
  }
  invisible(NULL)
}

.fcd_check_req_cols <- function(df, cols) {
  miss <- cols[!rlang::has_name(df, cols)]
  if (length(miss) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(miss))}Missing required column{?s} in {.arg cbs}.",
        "x" = "Not found: {.field {miss}}."
      ),
      class = "whep_fish_cbs_diag_schema"
    )
  }
  invisible(NULL)
}

.fcd_check_geo_col <- function(df) {
  geo <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(rlang::has_name(df, geo))) {
    cli::cli_abort(
      c(
        "Missing territorial key column in {.arg cbs}.",
        "x" = "Expected one of {.field {geo}}."
      ),
      class = "whep_fish_cbs_diag_schema"
    )
  }
  invisible(NULL)
}

.fcd_check_numeric_cols <- function(df, cols) {
  for (col in cols) {
    if (rlang::has_name(df, col) && !is.numeric(df[[col]])) {
      cli::cli_abort(
        "Column {.field {col}} in {.arg cbs} must be numeric.",
        class = "whep_fish_cbs_diag_schema"
      )
    }
  }
  invisible(NULL)
}

# CBS normalization (long or wide -> canonical wide fish panel) --------------

.fcd_prepare_cbs <- function(cbs, years, opts) {
  is_long <- rlang::has_name(cbs, "element") && rlang::has_name(cbs, "value")
  if (is_long) {
    .fcd_cbs_from_long(cbs, years, opts)
  } else {
    .fcd_cbs_from_wide(cbs, years, opts)
  }
}

.fcd_resolve_cbs_polity <- function(df) {
  out <- tibble::as_tibble(df)
  out[["year"]] <- as.integer(out[["year"]])
  if (rlang::has_name(out, "polity_code")) {
    out[["polity_code"]] <- as.character(out[["polity_code"]])
    return(out)
  }
  out <- .ensure_polity_key(out)
  out[["polity_code"]] <- as.character(out[["polity_code"]])
  out
}

.fcd_cbs_elements <- function() {
  c(
    "domestic_supply",
    "production",
    "import",
    "export",
    "stock_variation",
    "stock_addition",
    "stock_withdrawal",
    "balance_discrepancy",
    "residuals",
    "food",
    "feed",
    "other_uses",
    "processing",
    "processing_primary",
    "seed",
    "losses",
    "tourist_consumption"
  )
}

.fcd_cbs_from_long <- function(cbs, years, opts) {
  .fcd_check_req_cols(cbs, c("year", "item_cbs_code", "element", "value"))
  .fcd_check_geo_col(cbs)
  .fcd_check_numeric_cols(cbs, c("year", "item_cbs_code", "value"))

  ic_vec <- suppressWarnings(as.integer(cbs[["item_cbs_code"]]))
  is_fish <- !is.na(ic_vec) & (ic_vec %in% opts$fish_codes)
  if (!any(is_fish)) {
    return(list(
      panel = .fcd_empty_panel(),
      account_mode = "long"
    ))
  }

  yr_vec <- as.integer(cbs[["year"]])
  el_vec <- as.character(cbs[["element"]])
  geo_cols <- intersect(
    c("polity_code", "reporting_polity_code", "area_code"),
    names(cbs)
  )
  has_acct <- rlang::has_name(cbs, "method_cbs_account")

  keep_els <- .fcd_cbs_elements()
  keep_yr <- if (is.null(years)) {
    yr_vec < opts$anchor_year
  } else {
    yr_vec %in% as.integer(years)
  }
  keep <- is_fish & keep_yr & (el_vec %in% keep_els)
  if (!any(keep)) {
    return(list(
      panel = .fcd_empty_panel(),
      account_mode = "long"
    ))
  }

  sel_cols <- unique(c(
    "year",
    geo_cols,
    "item_cbs_code",
    "element",
    "value",
    if (has_acct) "method_cbs_account"
  ))
  sub <- tibble::new_tibble(
    lapply(as.list(cbs)[sel_cols], `[`, keep),
    nrow = sum(keep)
  ) |>
    .fcd_resolve_cbs_polity()

  acct_mode <- .fcd_detect_account_mode_long(sub, has_acct)
  sub[["item_cbs_code"]] <- as.integer(sub[["item_cbs_code"]])
  sub[["element"]] <- as.character(sub[["element"]])
  sub[["value"]] <- as.double(sub[["value"]])

  dt <- data.table::setDT(as.list(sub)[c(
    "year",
    "polity_code",
    "item_cbs_code",
    "element",
    "value"
  )])
  id_cols <- c("year", "polity_code", "item_cbs_code")
  key_cols <- c(id_cols, "element")
  if (anyDuplicated(dt, by = key_cols) > 0L) {
    n_dup <- sum(
      duplicated(dt, by = key_cols) &
        !duplicated(dt, by = key_cols, fromLast = TRUE)
    )
    cli::cli_abort(
      c(
        "Duplicate CBS fish keys found in {.arg cbs}.",
        "x" = paste0(
          "{n_dup} duplicate {.field year}/{.field polity_code}/",
          "{.field item_cbs_code}/{.field element} key{?s}."
        )
      ),
      class = "whep_fish_cbs_diag_duplicates"
    )
  }

  data.table::setorderv(dt, id_cols, na.last = TRUE)
  n_dt <- nrow(dt)
  gid <- data.table::rleidv(dt, cols = id_cols)
  n_id <- gid[[n_dt]]
  first_id <- if (n_dt == 1L) 1L else c(1L, which(gid[-1L] != gid[-n_dt]) + 1L)

  wide_list <- list(
    year = dt[["year"]][first_id],
    polity_code = dt[["polity_code"]][first_id],
    item_cbs_code = dt[["item_cbs_code"]][first_id]
  )
  el_id <- data.table::chmatch(dt[["element"]], keep_els)
  val_d <- dt[["value"]]
  for (e_idx in unique(el_id)) {
    pos <- which(el_id == e_idx)
    col_v <- rep(NA_real_, n_id)
    col_v[gid[pos]] <- val_d[pos]
    wide_list[[keep_els[[e_idx]]]] <- col_v
  }

  wide <- tibble::new_tibble(wide_list, nrow = n_id)
  panel <- .fcd_canon_panel(wide, opts, acct_mode)
  list(panel = panel, account_mode = acct_mode)
}

.fcd_cbs_from_wide <- function(cbs, years, opts) {
  .fcd_check_req_cols(cbs, c("year", "item_cbs_code", "domestic_supply"))
  .fcd_check_geo_col(cbs)
  opt_num <- intersect(.fcd_cbs_elements(), names(cbs))
  .fcd_check_numeric_cols(cbs, c("year", "item_cbs_code", opt_num))

  ic_vec <- suppressWarnings(as.integer(cbs[["item_cbs_code"]]))
  is_fish <- !is.na(ic_vec) & (ic_vec %in% opts$fish_codes)
  if (!any(is_fish)) {
    return(list(
      panel = .fcd_empty_panel(),
      account_mode = "wide"
    ))
  }

  yr_vec <- as.integer(cbs[["year"]])
  geo_cols <- intersect(
    c("polity_code", "reporting_polity_code", "area_code"),
    names(cbs)
  )
  has_acct <- rlang::has_name(cbs, "method_cbs_account")

  keep_yr <- if (is.null(years)) {
    yr_vec < opts$anchor_year
  } else {
    yr_vec %in% as.integer(years)
  }
  keep <- is_fish & keep_yr
  if (!any(keep)) {
    return(list(
      panel = .fcd_empty_panel(),
      account_mode = "wide"
    ))
  }

  sel_cols <- unique(c(
    "year",
    geo_cols,
    "item_cbs_code",
    opt_num,
    if (has_acct) "method_cbs_account"
  ))
  sub <- tibble::new_tibble(
    lapply(as.list(cbs)[sel_cols], `[`, keep),
    nrow = sum(keep)
  ) |>
    .fcd_resolve_cbs_polity()
  sub[["item_cbs_code"]] <- as.integer(sub[["item_cbs_code"]])

  id_cols <- c("year", "polity_code", "item_cbs_code")
  dt_chk <- data.table::setDT(as.list(sub)[id_cols])
  if (anyDuplicated(dt_chk, by = id_cols) > 0L) {
    n_dup <- sum(
      duplicated(dt_chk, by = id_cols) &
        !duplicated(dt_chk, by = id_cols, fromLast = TRUE)
    )
    cli::cli_abort(
      c(
        "Duplicate CBS fish keys found in {.arg cbs}.",
        "x" = paste0(
          "{n_dup} duplicate {.field year}/{.field polity_code}/",
          "{.field item_cbs_code} key{?s}."
        )
      ),
      class = "whep_fish_cbs_diag_duplicates"
    )
  }

  acct_mode <- .fcd_detect_account_mode_wide(sub, has_acct)
  panel <- .fcd_canon_panel(sub, opts, acct_mode)
  list(panel = panel, account_mode = acct_mode)
}

.fcd_detect_account_mode_long <- function(sub, has_acct) {
  if (has_acct) {
    vals <- unique(stats::na.omit(as.character(sub[["method_cbs_account"]])))
    if (length(vals) == 1L) {
      return(vals[[1L]])
    }
    if (length(vals) > 1L) {
      return("mixed")
    }
  }
  if ("balance_discrepancy" %in% sub[["element"]]) {
    return("source")
  }
  "balance_residual"
}

.fcd_detect_account_mode_wide <- function(sub, has_acct) {
  if (has_acct) {
    vals <- unique(stats::na.omit(as.character(sub[["method_cbs_account"]])))
    if (length(vals) == 1L) {
      return(vals[[1L]])
    }
    if (length(vals) > 1L) {
      return("mixed")
    }
  }
  if (
    rlang::has_name(sub, "balance_discrepancy") &&
      any(is.finite(sub[["balance_discrepancy"]]))
  ) {
    return("source")
  }
  "balance_residual"
}

.fcd_opt_double <- function(df, nm, n) {
  if (rlang::has_name(df, nm)) as.double(df[[nm]]) else rep(NA_real_, n)
}

.fcd_canon_panel <- function(wide, opts, acct_mode) {
  n <- nrow(wide)
  ds <- .fcd_opt_double(wide, "domestic_supply", n)
  keep <- is.finite(ds)
  if (!any(keep)) {
    return(.fcd_empty_panel())
  }
  if (!all(keep)) {
    wide <- wide[keep, , drop = FALSE]
    n <- nrow(wide)
    ds <- ds[keep]
  }

  has_sv <- rlang::has_name(wide, "stock_variation")
  has_sa <- rlang::has_name(wide, "stock_addition")
  has_sw <- rlang::has_name(wide, "stock_withdrawal")
  if (has_sv) {
    sv <- as.double(wide[["stock_variation"]])
    if (identical(opts$stock_convention, "withdrawal_positive")) {
      sv <- -sv
    }
  } else if (has_sa || has_sw) {
    sa <- if (has_sa) as.double(wide[["stock_addition"]]) else rep(NA_real_, n)
    sw <- if (has_sw) {
      as.double(wide[["stock_withdrawal"]])
    } else {
      rep(NA_real_, n)
    }
    if (any(sa < 0, na.rm = TRUE) || any(sw < 0, na.rm = TRUE)) {
      cli::cli_abort(
        paste0(
          "{.field stock_addition} and {.field stock_withdrawal} must be ",
          "non-negative."
        ),
        class = "whep_fish_cbs_diag_schema"
      )
    }
    both_na <- is.na(sa) & is.na(sw)
    sv <- dplyr::coalesce(sa, 0) - dplyr::coalesce(sw, 0)
    sv[both_na] <- NA_real_
  } else {
    sv <- rep(NA_real_, n)
  }

  disc <- .fcd_opt_double(wide, "balance_discrepancy", n)
  res <- .fcd_opt_double(wide, "residuals", n)
  prod <- .fcd_opt_double(wide, "production", n)
  imp <- .fcd_opt_double(wide, "import", n)
  exp_v <- .fcd_opt_double(wide, "export", n)
  food <- .fcd_opt_double(wide, "food", n)
  feed <- .fcd_opt_double(wide, "feed", n)
  other <- .fcd_opt_double(wide, "other_uses", n)
  proc <- .fcd_opt_double(wide, "processing", n)
  seed <- .fcd_opt_double(wide, "seed", n)

  yr <- as.integer(wide[["year"]])
  is_pre <- yr < opts$anchor_year
  prod_0 <- dplyr::coalesce(prod, 0)
  imp_0 <- dplyr::coalesce(imp, 0)
  exp_0 <- dplyr::coalesce(exp_v, 0)
  res_0 <- dplyr::coalesce(res, 0)

  # A row uses source-account booking when balance_discrepancy is recorded or
  # the table declares source accounting with unobserved stock_variation.
  is_src_row <- is.finite(disc) |
    (identical(acct_mode, "source") & is.na(sv))

  # Target rows for pre-anchor production filling: pre-anchor rows lacking
  # observed production (NA or 0).
  is_target <- is_pre & (is.na(prod) | prod == 0)

  # Unbacked supply gap on pre-anchor rows: excess of domestic_supply +
  # residuals over supplied production + net imports.
  unbacked <- dplyr::if_else(
    is_pre,
    pmax(ds + res_0 - (prod_0 + imp_0 - exp_0), 0),
    0
  )

  ic <- as.integer(wide[["item_cbs_code"]])
  tibble::tibble(
    year = yr,
    polity_code = as.character(wide[["polity_code"]]),
    item_cbs_code = ic,
    item_cbs_name = .fcd_item_names(ic),
    item_group = .fcd_item_group(ic),
    is_pre_anchor = is_pre,
    is_target_row = is_target,
    is_source_acct = is_src_row,
    domestic_supply_t = ds,
    production_raw = prod,
    production_t = prod_0,
    import_t = imp_0,
    export_t = exp_0,
    stock_variation_t = sv,
    balance_discrepancy_t = disc,
    residuals_t = res_0,
    food_t = dplyr::coalesce(food, 0),
    feed_t = dplyr::coalesce(feed, 0),
    other_uses_t = dplyr::coalesce(other, 0),
    processing_t = dplyr::coalesce(proc, 0),
    seed_t = dplyr::coalesce(seed, 0),
    unbacked_supply_t = unbacked
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
}

.fcd_item_names <- function(codes) {
  ref <- whep::items_cbs
  idx <- match(as.integer(codes), as.integer(ref$item_cbs_code))
  as.character(ref$item_cbs_name[idx])
}

.fcd_item_group <- function(codes) {
  ic <- as.integer(codes)
  dplyr::case_when(
    ic %in% .fcd_primary_fish_codes() ~ "primary_9",
    ic %in% .fcd_oil_fish_codes() ~ "processed_oil_2",
    .default = "other_fish"
  )
}

# FishStat preparation & Policy-1/12 territorial linkage ---------------------

.fcd_prepare_fishstat <- function(
  fishstat_cbs,
  sel_years,
  cbs_pols,
  cbs_keys,
  opts
) {
  if (is.null(fishstat_cbs)) {
    return(list(
      supplied = FALSE,
      raw_total_t = NA_real_,
      by_key = .fcd_empty_fs_key(),
      by_year = .fcd_empty_fs_year(),
      by_item = .fcd_empty_fs_item(),
      off_item_pol = .fcd_empty_fs_off_polity(),
      off_polity = .fcd_empty_fs_off_polity(),
      reconciliation = .fcd_empty_reconciliation(),
      mass_conserved = NA
    ))
  }

  val_col <- if (rlang::has_name(fishstat_cbs, "value")) {
    "value"
  } else {
    "production"
  }
  tbl <- tibble::as_tibble(fishstat_cbs)
  if (rlang::has_name(tbl, "mapping_status")) {
    tbl <- dplyr::filter(tbl, .data$mapping_status == "mapped")
  }
  has_cov <- rlang::has_name(tbl, "coverage_status")
  fs <- tibble::tibble(
    year = as.integer(tbl[["year"]]),
    polity_code = as.character(tbl[["polity_code"]]),
    coverage_status = if (has_cov) {
      as.character(tbl[["coverage_status"]])
    } else {
      dplyr::if_else(
        is.na(tbl[["polity_code"]]),
        "area_unresolved",
        "adopted"
      )
    },
    item_cbs_code = as.integer(tbl[["item_cbs_code"]]),
    value = as.double(tbl[[val_col]])
  ) |>
    dplyr::filter(
      .data$year %in% sel_years,
      .data$item_cbs_code %in% opts$fish_codes,
      is.finite(.data$value)
    )

  if (nrow(fs) == 0L) {
    return(list(
      supplied = TRUE,
      raw_total_t = 0,
      by_key = .fcd_empty_fs_key(),
      by_year = .fcd_empty_fs_year(),
      by_item = .fcd_empty_fs_item(),
      off_item_pol = .fcd_empty_fs_off_polity(),
      off_polity = .fcd_empty_fs_off_polity(),
      reconciliation = .fcd_zero_reconciliation(),
      mass_conserved = TRUE
    ))
  }

  linked <- .fcd_link_fishstat_polities(fs, cbs_pols, cbs_keys, opts)
  raw_total <- sum(linked$value)

  matched_st <- c("direct", "lineage", "containment")
  off_st <- c("off_cbs_item", "off_cbs_polity")

  matched_rows <- dplyr::filter(linked, .data$match_status %in% matched_st)
  by_key <- if (nrow(matched_rows) > 0L) {
    matched_rows |>
      dplyr::summarise(
        fishstat_prod_t = sum(.data$value),
        fishstat_link_modes = paste(
          sort(unique(.data$match_status)),
          collapse = "; "
        ),
        .by = c("year", "target_polity", "item_cbs_code")
      ) |>
      dplyr::rename(polity_code = "target_polity")
  } else {
    .fcd_empty_fs_key()
  }

  by_year <- linked |>
    dplyr::summarise(
      fishstat_total_t = sum(.data$value),
      fishstat_adopted_t = sum(.data$value[.data$match_status != "unresolved"]),
      fishstat_matched_cbs_t = sum(
        .data$value[.data$match_status %in% matched_st]
      ),
      fishstat_off_cbs_t = sum(.data$value[.data$match_status %in% off_st]),
      fishstat_unresolved_t = sum(
        .data$value[.data$match_status == "unresolved"]
      ),
      .by = "year"
    )

  by_item <- linked |>
    dplyr::summarise(
      fishstat_total_t = sum(.data$value),
      fishstat_matched_cbs_t = sum(
        .data$value[.data$match_status %in% matched_st]
      ),
      fishstat_off_cbs_t = sum(.data$value[.data$match_status %in% off_st]),
      fishstat_unresolved_t = sum(
        .data$value[.data$match_status == "unresolved"]
      ),
      .by = "item_cbs_code"
    )

  off_item_rows <- dplyr::filter(linked, .data$match_status == "off_cbs_item")
  off_item_pol <- .fcd_summarize_off_polity(
    off_item_rows,
    pol_col = "target_polity"
  )
  off_pol_rows <- dplyr::filter(linked, .data$match_status == "off_cbs_polity")
  off_polity <- .fcd_summarize_off_polity(
    off_pol_rows,
    pol_col = "polity_code"
  )

  reconciliation <- .fcd_build_reconciliation(linked, raw_total)
  rec_total <- sum(reconciliation$fishstat_tonnes)
  yr_total <- sum(by_year$fishstat_total_t)
  it_total <- sum(by_item$fishstat_total_t)
  key_total <- sum(by_key$fishstat_prod_t)
  mat_total <- sum(by_year$fishstat_matched_cbs_t)
  tol <- max(opts$tol * max(1, abs(raw_total)), opts$tol)
  conserved <- abs(rec_total - raw_total) <= tol &&
    abs(yr_total - raw_total) <= tol &&
    abs(it_total - raw_total) <= tol &&
    abs(key_total - mat_total) <= tol

  list(
    supplied = TRUE,
    raw_total_t = raw_total,
    by_key = by_key,
    by_year = by_year,
    by_item = by_item,
    off_item_pol = off_item_pol,
    off_polity = off_polity,
    reconciliation = reconciliation,
    mass_conserved = conserved
  )
}

# Link adopted FishStat polities onto CBS anchor polities using pure base R
# lookups (zero year-free territorial joins, preserving test_join_audit.R).
.fcd_link_fishstat_polities <- function(fs, cbs_pols, cbs_keys, opts) {
  adopted <- fs$coverage_status == "adopted" & !is.na(fs$polity_code)
  status <- ifelse(adopted, "off_cbs_polity", "unresolved")
  target <- ifelse(adopted, fs$polity_code, NA_character_)

  direct <- adopted & (fs$polity_code %in% cbs_pols)
  status[direct] <- "direct"
  target[direct] <- fs$polity_code[direct]

  rem <- adopted & !direct
  if (any(rem) && isTRUE(opts$link_lineage)) {
    pol_df <- as.data.frame(
      whep::polities[, c(
        "polity_code",
        "start_year",
        "end_year",
        "predecessor",
        "successor"
      )]
    )
    u_pols <- unique(fs$polity_code[rem])
    walked <- vapply(
      u_pols,
      .fcd_walk_lineage,
      character(1L),
      cbs_pols = cbs_pols,
      anchor_year = opts$anchor_year,
      pol_df = pol_df
    )
    hit_map <- stats::setNames(walked, u_pols)
    cand <- unname(hit_map[fs$polity_code[rem]])
    ok <- !is.na(cand) & (cand %in% cbs_pols)
    rem_idx <- which(rem)[ok]
    status[rem_idx] <- "lineage"
    target[rem_idx] <- cand[ok]
    rem[rem_idx] <- FALSE
  }

  if (any(rem) && isTRUE(opts$link_containment)) {
    cont <- as.data.frame(whep::polity_containment)
    cont <- cont[cont$container_code %in% cbs_pols, , drop = FALSE]
    if (nrow(cont) > 0L) {
      rem_idx <- which(rem)
      for (ii in rem_idx) {
        p_code <- fs$polity_code[[ii]]
        yr_i <- fs$year[[ii]]
        hits <- unique(cont$container_code[
          cont$member_code == p_code &
            yr_i >= cont$start_year &
            yr_i < cont$end_year
        ])
        if (length(hits) == 1L) {
          status[[ii]] <- "containment"
          target[[ii]] <- hits[[1L]]
        }
      }
    }
  }

  # Distinguish adopted rows whose polity matches CBS from rows whose exact
  # (year, target_polity, item_cbs_code) key is present in the CBS panel.
  pol_matched <- status %in% c("direct", "lineage", "containment")
  if (any(pol_matched)) {
    fs_keys <- paste(
      fs$year[pol_matched],
      target[pol_matched],
      fs$item_cbs_code[pol_matched],
      sep = "\r"
    )
    in_key <- fs_keys %in% cbs_keys
    miss_idx <- which(pol_matched)[!in_key]
    if (length(miss_idx) > 0L) {
      status[miss_idx] <- "off_cbs_item"
    }
  }

  fs$match_status <- status
  fs$target_polity <- target
  fs
}

.fcd_walk_lineage <- function(code, cbs_pols, anchor_year, pol_df) {
  if (code %in% cbs_pols) {
    return(code)
  }
  cur <- code
  for (step in seq_len(6L)) {
    row_i <- match(cur, pol_df$polity_code)
    if (is.na(row_i)) {
      return(NA_character_)
    }
    succ <- pol_df$successor[[row_i]]
    if (!is.na(succ) && nzchar(succ) && !grepl(";", succ, fixed = TRUE)) {
      nxt <- trimws(succ)
      if (nxt %in% cbs_pols) {
        return(nxt)
      }
      cur <- nxt
      next
    }
    rev_hits <- pol_df$polity_code[
      !is.na(pol_df$predecessor) &
        pol_df$predecessor == cur &
        pol_df$polity_code %in% cbs_pols &
        pol_df$start_year <= anchor_year &
        pol_df$end_year >= anchor_year
    ]
    if (length(rev_hits) == 1L) {
      return(rev_hits[[1L]])
    }
    return(NA_character_)
  }
  NA_character_
}

.fcd_build_reconciliation <- function(linked, raw_total) {
  levels <- c(
    "direct",
    "lineage",
    "containment",
    "off_cbs_item",
    "off_cbs_polity",
    "unresolved"
  )
  rows <- lapply(levels, function(st) {
    sub <- linked[linked$match_status == st, , drop = FALSE]
    ton <- sum(sub$value)
    n_pol <- length(unique(stats::na.omit(sub$polity_code)))
    tibble::tibble(
      match_status = st,
      n_rows = nrow(sub),
      n_polities = n_pol,
      fishstat_tonnes = ton,
      share_of_fishstat = if (raw_total > 0) ton / raw_total else 0
    )
  })
  dplyr::bind_rows(rows)
}

# Uses base split() so no year-free territorial grouping enters join_audit.
.fcd_summarize_off_polity <- function(off_rows, pol_col = "polity_code") {
  if (nrow(off_rows) == 0L) {
    return(.fcd_empty_fs_off_polity())
  }
  groups <- split(off_rows, off_rows[[pol_col]])
  rows <- lapply(names(groups), function(pol) {
    g <- groups[[pol]]
    tibble::tibble(
      polity_code = pol,
      n_years = length(unique(g$year)),
      n_items = length(unique(g$item_cbs_code)),
      fishstat_off_t = sum(g$value)
    )
  })
  dplyr::bind_rows(rows)
}

# Policy-18 treatment evaluation & conservation ------------------------------

.fcd_evaluate_all <- function(panel, fs_prep, opts) {
  base <- panel |>
    dplyr::left_join(
      fs_prep$by_key,
      by = c("year", "polity_code", "item_cbs_code"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      fishstat_prod_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_prod_t, 0)
      } else {
        NA_real_
      },
      fishstat_link_modes = dplyr::coalesce(.data$fishstat_link_modes, "none")
    )

  out <- list()
  out[["legacy_stock_draw"]] <- .fcd_eval_one(
    base,
    "legacy_stock_draw",
    opts
  )
  if (isTRUE(fs_prep$supplied)) {
    out[["fishstat_production_fill"]] <- .fcd_eval_one(
      base,
      "fishstat_production_fill",
      opts
    )
  } else {
    out[["fishstat_production_fill"]] <- NULL
  }
  out[["zero_stock_balance"]] <- .fcd_eval_one(
    base,
    "zero_stock_balance",
    opts
  )
  out
}

.fcd_eval_one <- function(base, trt_name, opts) {
  ds <- base$domestic_supply_t
  prod_leg <- base$production_t
  imp <- base$import_t
  exp_v <- base$export_t
  res <- base$residuals_t
  sv_leg <- base$stock_variation_t
  disc_leg <- base$balance_discrepancy_t
  is_pre <- base$is_pre_anchor
  is_tgt <- base$is_target_row
  is_src <- base$is_source_acct
  unb_leg <- base$unbacked_supply_t

  if (identical(trt_name, "legacy_stock_draw")) {
    prod_adj <- prod_leg
    sv_adj <- sv_leg
    disc_adj <- disc_leg
    modified <- rep(FALSE, nrow(base))
  } else if (identical(trt_name, "fishstat_production_fill")) {
    fs_p <- base$fishstat_prod_t
    prod_adj <- dplyr::if_else(is_tgt, fs_p, prod_leg)
    modified <- is_tgt & (abs(prod_adj - prod_leg) > 0)
    rem_bal <- prod_adj + imp - exp_v - (ds + res)
    sv_adj <- dplyr::if_else(
      is_tgt,
      dplyr::if_else(is_src, NA_real_, rem_bal),
      sv_leg
    )
    disc_adj <- dplyr::if_else(
      is_tgt,
      dplyr::if_else(
        is_src,
        rem_bal,
        dplyr::if_else(is.na(disc_leg), NA_real_, 0)
      ),
      disc_leg
    )
  } else {
    need_prod <- pmax(ds + res - imp + exp_v, 0)
    prod_adj <- dplyr::if_else(is_tgt, need_prod, prod_leg)
    modified <- is_tgt & (abs(prod_adj - prod_leg) > 0)
    rem_bal <- prod_adj + imp - exp_v - (ds + res)
    sv_adj <- dplyr::if_else(
      is_tgt,
      dplyr::if_else(is_src, NA_real_, rem_bal),
      sv_leg
    )
    disc_adj <- dplyr::if_else(
      is_tgt,
      dplyr::if_else(
        is_src,
        rem_bal,
        dplyr::if_else(is.na(disc_leg), NA_real_, 0)
      ),
      disc_leg
    )
  }

  sv_adj_0 <- dplyr::coalesce(sv_adj, 0)
  disc_adj_0 <- dplyr::coalesce(disc_adj, 0)
  id_err <- (prod_adj + imp - exp_v - sv_adj_0) - (ds + res + disc_adj_0)

  net_res <- dplyr::if_else(
    is_pre,
    (prod_adj + imp - exp_v) - (ds + res),
    0
  )
  rem_def <- pmax(-net_res, 0)
  imp_sur <- pmax(net_res, 0)
  local_closed <- dplyr::if_else(
    is_pre,
    pmax(unb_leg - rem_def, 0),
    0
  )

  rows <- base |>
    dplyr::mutate(
      production_adjusted_t = prod_adj,
      stock_variation_adjusted_t = sv_adj,
      balance_discrepancy_adjusted_t = disc_adj,
      remaining_deficit_t = rem_def,
      implied_surplus_t = imp_sur,
      net_residual_t = net_res,
      local_draw_closed_t = local_closed,
      row_modified = modified,
      identity_err_t = id_err,
      method_fish_balance = trt_name
    )

  max_err <- if (nrow(rows) > 0L) max(abs(id_err)) else 0
  scale_tot <- max(1, sum(abs(ds)), sum(abs(prod_adj)))
  tol <- max(opts$tol * scale_tot, opts$tol)
  list(
    treatment = trt_name,
    rows = rows,
    max_abs_identity_err = max_err,
    identity_conserved = max_err <= tol,
    cbs_use_conserved = abs(sum(rows$domestic_supply_t) - sum(ds)) <= tol
  )
}

# Output table builders ------------------------------------------------------

.fcd_build_summary <- function(active, cbs_norm, fs_prep, trt, opts) {
  r <- active$rows
  tot_ds <- sum(r$domestic_supply_t)
  tot_unb <- sum(r$unbacked_supply_t)
  tot_closed <- sum(r$local_draw_closed_t)

  fs_tot <- if (isTRUE(fs_prep$supplied)) fs_prep$raw_total_t else NA_real_
  fs_ad <- if (isTRUE(fs_prep$supplied)) {
    sum(fs_prep$by_year$fishstat_adopted_t)
  } else {
    NA_real_
  }
  fs_mat <- if (isTRUE(fs_prep$supplied)) {
    sum(fs_prep$by_year$fishstat_matched_cbs_t)
  } else {
    NA_real_
  }
  fs_off <- if (isTRUE(fs_prep$supplied)) {
    sum(fs_prep$by_year$fishstat_off_cbs_t)
  } else {
    NA_real_
  }
  fs_unr <- if (isTRUE(fs_prep$supplied)) {
    sum(fs_prep$by_year$fishstat_unresolved_t)
  } else {
    NA_real_
  }

  tibble::tibble(
    treatment = trt,
    account_mode = cbs_norm$account_mode,
    year_min = min(r$year),
    year_max = max(r$year),
    n_years = length(unique(r$year)),
    n_pre_anchor_years = length(unique(r$year[r$is_pre_anchor])),
    n_fish_items = length(unique(r$item_cbs_code)),
    n_polities = length(unique(stats::na.omit(r$polity_code))),
    n_keys = nrow(r),
    cbs_domestic_supply_t = tot_ds,
    cbs_production_t = sum(r$production_t),
    cbs_import_t = sum(r$import_t),
    cbs_export_t = sum(r$export_t),
    cbs_food_t = sum(r$food_t),
    cbs_feed_t = sum(r$feed_t),
    cbs_other_uses_t = sum(r$other_uses_t),
    cbs_stock_variation_t = sum(r$stock_variation_t, na.rm = TRUE),
    cbs_balance_discrepancy_t = sum(r$balance_discrepancy_t, na.rm = TRUE),
    unbacked_supply_t = tot_unb,
    unbacked_share = if (tot_ds > 0) tot_unb / tot_ds else NA_real_,
    fishstat_supplied = isTRUE(fs_prep$supplied),
    fishstat_total_t = fs_tot,
    fishstat_adopted_t = fs_ad,
    fishstat_matched_cbs_t = fs_mat,
    fishstat_off_cbs_t = fs_off,
    fishstat_unresolved_t = fs_unr,
    active_production_t = sum(r$production_adjusted_t),
    active_remaining_deficit_t = sum(r$remaining_deficit_t),
    active_implied_surplus_t = sum(r$implied_surplus_t),
    active_net_global_gap_t = sum(r$net_residual_t),
    local_draw_closed_t = tot_closed,
    local_draw_closed_share = if (tot_unb > 0) {
      tot_closed / tot_unb
    } else {
      NA_real_
    },
    identity_conserved = active$identity_conserved,
    max_abs_identity_err = active$max_abs_identity_err,
    cbs_use_conserved = active$cbs_use_conserved,
    fishstat_mass_conserved = fs_prep$mass_conserved
  )
}

.fcd_build_by_year <- function(active, fs_prep, opts) {
  r <- active$rows
  out <- r |>
    dplyr::summarise(
      is_pre_anchor = any(.data$is_pre_anchor),
      n_polities = dplyr::n_distinct(stats::na.omit(.data$polity_code)),
      n_items = dplyr::n_distinct(.data$item_cbs_code),
      n_keys = dplyr::n(),
      domestic_supply_t = sum(.data$domestic_supply_t),
      cbs_production_t = sum(.data$production_t),
      import_t = sum(.data$import_t),
      export_t = sum(.data$export_t),
      food_t = sum(.data$food_t),
      feed_t = sum(.data$feed_t),
      other_uses_t = sum(.data$other_uses_t),
      stock_variation_t = sum(.data$stock_variation_t, na.rm = TRUE),
      balance_discrepancy_t = sum(.data$balance_discrepancy_t, na.rm = TRUE),
      unbacked_supply_t = sum(.data$unbacked_supply_t),
      active_production_t = sum(.data$production_adjusted_t),
      remaining_deficit_t = sum(.data$remaining_deficit_t),
      implied_surplus_t = sum(.data$implied_surplus_t),
      net_global_gap_t = sum(.data$net_residual_t),
      local_draw_closed_t = sum(.data$local_draw_closed_t),
      .by = "year"
    ) |>
    dplyr::left_join(fs_prep$by_year, by = "year") |>
    dplyr::mutate(
      fishstat_total_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_total_t, 0)
      } else {
        NA_real_
      },
      fishstat_adopted_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_adopted_t, 0)
      } else {
        NA_real_
      },
      fishstat_matched_cbs_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_matched_cbs_t, 0)
      } else {
        NA_real_
      },
      fishstat_off_cbs_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_off_cbs_t, 0)
      } else {
        NA_real_
      },
      fishstat_unresolved_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_unresolved_t, 0)
      } else {
        NA_real_
      },
      local_draw_closed_share = dplyr::if_else(
        .data$unbacked_supply_t > 0,
        .data$local_draw_closed_t / .data$unbacked_supply_t,
        NA_real_
      )
    ) |>
    dplyr::arrange(.data$year) |>
    dplyr::select(
      "year",
      "is_pre_anchor",
      "n_polities",
      "n_items",
      "n_keys",
      "domestic_supply_t",
      "cbs_production_t",
      "import_t",
      "export_t",
      "food_t",
      "feed_t",
      "other_uses_t",
      "stock_variation_t",
      "balance_discrepancy_t",
      "unbacked_supply_t",
      "fishstat_total_t",
      "fishstat_adopted_t",
      "fishstat_matched_cbs_t",
      "fishstat_off_cbs_t",
      "fishstat_unresolved_t",
      "active_production_t",
      "remaining_deficit_t",
      "implied_surplus_t",
      "net_global_gap_t",
      "local_draw_closed_t",
      "local_draw_closed_share"
    )
  out
}

.fcd_build_by_item <- function(active, fs_prep) {
  r <- active$rows
  out <- r |>
    dplyr::summarise(
      n_polities = dplyr::n_distinct(stats::na.omit(.data$polity_code)),
      n_years = dplyr::n_distinct(.data$year),
      n_keys = dplyr::n(),
      domestic_supply_t = sum(.data$domestic_supply_t),
      cbs_production_t = sum(.data$production_t),
      food_t = sum(.data$food_t),
      feed_t = sum(.data$feed_t),
      other_uses_t = sum(.data$other_uses_t),
      stock_variation_t = sum(.data$stock_variation_t, na.rm = TRUE),
      balance_discrepancy_t = sum(.data$balance_discrepancy_t, na.rm = TRUE),
      unbacked_supply_t = sum(.data$unbacked_supply_t),
      active_production_t = sum(.data$production_adjusted_t),
      remaining_deficit_t = sum(.data$remaining_deficit_t),
      implied_surplus_t = sum(.data$implied_surplus_t),
      net_gap_t = sum(.data$net_residual_t),
      local_draw_closed_t = sum(.data$local_draw_closed_t),
      .by = "item_cbs_code"
    ) |>
    dplyr::full_join(fs_prep$by_item, by = "item_cbs_code") |>
    dplyr::mutate(
      item_cbs_name = .fcd_item_names(.data$item_cbs_code),
      item_group = .fcd_item_group(.data$item_cbs_code),
      n_polities = dplyr::coalesce(.data$n_polities, 0L),
      n_years = dplyr::coalesce(.data$n_years, 0L),
      n_keys = dplyr::coalesce(.data$n_keys, 0L),
      domestic_supply_t = dplyr::coalesce(.data$domestic_supply_t, 0),
      cbs_production_t = dplyr::coalesce(.data$cbs_production_t, 0),
      food_t = dplyr::coalesce(.data$food_t, 0),
      feed_t = dplyr::coalesce(.data$feed_t, 0),
      other_uses_t = dplyr::coalesce(.data$other_uses_t, 0),
      stock_variation_t = dplyr::coalesce(.data$stock_variation_t, 0),
      balance_discrepancy_t = dplyr::coalesce(.data$balance_discrepancy_t, 0),
      unbacked_supply_t = dplyr::coalesce(.data$unbacked_supply_t, 0),
      active_production_t = dplyr::coalesce(.data$active_production_t, 0),
      remaining_deficit_t = dplyr::coalesce(.data$remaining_deficit_t, 0),
      implied_surplus_t = dplyr::coalesce(.data$implied_surplus_t, 0),
      net_gap_t = dplyr::coalesce(.data$net_gap_t, 0),
      local_draw_closed_t = dplyr::coalesce(.data$local_draw_closed_t, 0),
      fishstat_total_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_total_t, 0)
      } else {
        NA_real_
      },
      fishstat_matched_cbs_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_matched_cbs_t, 0)
      } else {
        NA_real_
      },
      fishstat_off_cbs_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_off_cbs_t, 0)
      } else {
        NA_real_
      },
      fishstat_unresolved_t = if (isTRUE(fs_prep$supplied)) {
        dplyr::coalesce(.data$fishstat_unresolved_t, 0)
      } else {
        NA_real_
      },
      local_draw_closed_share = dplyr::if_else(
        .data$unbacked_supply_t > 0,
        .data$local_draw_closed_t / .data$unbacked_supply_t,
        NA_real_
      )
    ) |>
    dplyr::arrange(dplyr::desc(.data$domestic_supply_t), .data$item_cbs_code) |>
    dplyr::select(
      "item_cbs_code",
      "item_cbs_name",
      "item_group",
      "n_polities",
      "n_years",
      "n_keys",
      "domestic_supply_t",
      "cbs_production_t",
      "food_t",
      "feed_t",
      "other_uses_t",
      "stock_variation_t",
      "balance_discrepancy_t",
      "unbacked_supply_t",
      "fishstat_total_t",
      "fishstat_matched_cbs_t",
      "fishstat_off_cbs_t",
      "fishstat_unresolved_t",
      "active_production_t",
      "remaining_deficit_t",
      "implied_surplus_t",
      "net_gap_t",
      "local_draw_closed_t",
      "local_draw_closed_share"
    )
  out
}

# Uses vctrs::vec_group_id() + base split() for cross-year polity rollup so NA
# polities stay visible as a bucket and no year-free territorial grouping is
# added to `tests/testthat/test_join_audit.R`.
.fcd_build_by_polity <- function(active, fs_prep, opts) {
  r <- active$rows
  off_item_map <- if (nrow(fs_prep$off_item_pol) > 0L) {
    stats::setNames(
      fs_prep$off_item_pol$fishstat_off_t,
      fs_prep$off_item_pol$polity_code
    )
  } else {
    numeric()
  }

  cbs_rows <- if (nrow(r) > 0L) {
    idx_groups <- split(
      seq_len(nrow(r)),
      vctrs::vec_group_id(r$polity_code)
    )
    lapply(idx_groups, function(idx) {
      g <- r[idx, , drop = FALSE]
      pol <- g$polity_code[[1L]]
      unb <- sum(g$unbacked_supply_t)
      closed <- sum(g$local_draw_closed_t)
      modes <- sort(unique(setdiff(g$fishstat_link_modes, "none")))
      off_i <- if (isTRUE(fs_prep$supplied)) {
        if (!is.na(pol) && pol %in% names(off_item_map)) {
          unname(off_item_map[[pol]])
        } else {
          0
        }
      } else {
        NA_real_
      }
      tibble::tibble(
        polity_code = pol,
        in_cbs = TRUE,
        n_years = length(unique(g$year)),
        n_items = length(unique(g$item_cbs_code)),
        n_keys = nrow(g),
        domestic_supply_t = sum(g$domestic_supply_t),
        cbs_production_t = sum(g$production_t),
        food_t = sum(g$food_t),
        feed_t = sum(g$feed_t),
        other_uses_t = sum(g$other_uses_t),
        stock_variation_t = sum(g$stock_variation_t, na.rm = TRUE),
        balance_discrepancy_t = sum(g$balance_discrepancy_t, na.rm = TRUE),
        unbacked_supply_t = unb,
        fishstat_matched_t = if (isTRUE(fs_prep$supplied)) {
          sum(g$fishstat_prod_t)
        } else {
          NA_real_
        },
        fishstat_off_cbs_t = off_i,
        fishstat_link_modes = if (length(modes) > 0L) {
          paste(modes, collapse = "; ")
        } else {
          "none"
        },
        active_production_t = sum(g$production_adjusted_t),
        remaining_deficit_t = sum(g$remaining_deficit_t),
        implied_surplus_t = sum(g$implied_surplus_t),
        net_gap_t = sum(g$net_residual_t),
        local_draw_closed_t = closed,
        local_draw_closed_share = if (unb > 0) closed / unb else NA_real_
      )
    })
  } else {
    list()
  }

  out <- if (length(cbs_rows) > 0L) {
    dplyr::bind_rows(cbs_rows)
  } else {
    .fcd_empty_by_polity()
  }
  off <- fs_prep$off_polity
  if (nrow(off) > 0L) {
    off_tbl <- tibble::tibble(
      polity_code = off$polity_code,
      in_cbs = FALSE,
      n_years = off$n_years,
      n_items = off$n_items,
      n_keys = 0L,
      domestic_supply_t = 0,
      cbs_production_t = 0,
      food_t = 0,
      feed_t = 0,
      other_uses_t = 0,
      stock_variation_t = 0,
      balance_discrepancy_t = 0,
      unbacked_supply_t = 0,
      fishstat_matched_t = 0,
      fishstat_off_cbs_t = off$fishstat_off_t,
      fishstat_link_modes = "off_cbs_polity",
      active_production_t = 0,
      remaining_deficit_t = 0,
      implied_surplus_t = 0,
      net_gap_t = 0,
      local_draw_closed_t = 0,
      local_draw_closed_share = NA_real_
    )
    out <- dplyr::bind_rows(out, off_tbl)
  }

  out <- out |>
    dplyr::arrange(
      dplyr::desc(.data$unbacked_supply_t),
      dplyr::desc(dplyr::coalesce(.data$fishstat_off_cbs_t, 0)),
      .data$polity_code
    )

  if (is.finite(opts$top_n) && nrow(out) > opts$top_n) {
    out <- out[seq_len(as.integer(opts$top_n)), , drop = FALSE]
  }
  out
}

.fcd_build_comparison <- function(evals, fs_prep, active_trt, opts) {
  leg <- evals[["legacy_stock_draw"]]$rows
  leg_prod <- sum(leg$production_t)
  leg_ds <- sum(leg$domestic_supply_t)
  leg_unb <- sum(leg$unbacked_supply_t)

  rows <- lapply(.fcd_treatments(), function(nm) {
    ev <- evals[[nm]]
    if (is.null(ev)) {
      return(tibble::tibble(
        treatment = nm,
        available = FALSE,
        is_active = identical(nm, active_trt),
        n_rows_modified = NA_integer_,
        cbs_domestic_supply_t = leg_ds,
        production_t = NA_real_,
        delta_production_t = NA_real_,
        local_draw_closed_t = NA_real_,
        local_draw_closed_share = NA_real_,
        remaining_deficit_t = NA_real_,
        implied_surplus_t = NA_real_,
        net_global_gap_t = NA_real_,
        gross_abs_residual_t = NA_real_,
        max_abs_identity_err = NA_real_,
        identity_conserved = NA,
        cbs_use_conserved = NA,
        fishstat_mass_conserved = fs_prep$mass_conserved
      ))
    }
    r <- ev$rows
    prod_t <- sum(r$production_adjusted_t)
    closed_t <- sum(r$local_draw_closed_t)
    rem_def <- sum(r$remaining_deficit_t)
    imp_sur <- sum(r$implied_surplus_t)
    tibble::tibble(
      treatment = nm,
      available = TRUE,
      is_active = identical(nm, active_trt),
      n_rows_modified = as.integer(sum(r$row_modified)),
      cbs_domestic_supply_t = leg_ds,
      production_t = prod_t,
      delta_production_t = prod_t - leg_prod,
      local_draw_closed_t = closed_t,
      local_draw_closed_share = if (leg_unb > 0) {
        closed_t / leg_unb
      } else {
        NA_real_
      },
      remaining_deficit_t = rem_def,
      implied_surplus_t = imp_sur,
      net_global_gap_t = sum(r$net_residual_t),
      gross_abs_residual_t = rem_def + imp_sur,
      max_abs_identity_err = ev$max_abs_identity_err,
      identity_conserved = ev$identity_conserved,
      cbs_use_conserved = ev$cbs_use_conserved,
      fishstat_mass_conserved = if (identical(nm, "fishstat_production_fill")) {
        fs_prep$mass_conserved
      } else {
        NA
      }
    )
  })
  dplyr::bind_rows(rows)
}

.fcd_format_rows <- function(active) {
  active$rows |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      item_cbs_name = .data$item_cbs_name,
      item_group = .data$item_group,
      is_pre_anchor = .data$is_pre_anchor,
      domestic_supply_t = .data$domestic_supply_t,
      production_legacy_t = .data$production_t,
      production_adjusted_t = .data$production_adjusted_t,
      import_t = .data$import_t,
      export_t = .data$export_t,
      stock_variation_legacy_t = .data$stock_variation_t,
      stock_variation_adjusted_t = .data$stock_variation_adjusted_t,
      balance_discrepancy_legacy_t = .data$balance_discrepancy_t,
      balance_discrepancy_adjusted_t = .data$balance_discrepancy_adjusted_t,
      residuals_t = .data$residuals_t,
      unbacked_supply_t = .data$unbacked_supply_t,
      fishstat_prod_t = .data$fishstat_prod_t,
      local_draw_closed_t = .data$local_draw_closed_t,
      remaining_deficit_t = .data$remaining_deficit_t,
      implied_surplus_t = .data$implied_surplus_t,
      identity_err_t = .data$identity_err_t,
      method_fish_balance = .data$method_fish_balance
    )
}

# Provenance & empty prototypes ----------------------------------------------

.fcd_carry_all <- function(res, cbs, fishstat_cbs) {
  lapply(res, whep_carry_access, cbs, fishstat_cbs)
}

.fcd_empty_panel <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    item_cbs_name = character(),
    item_group = character(),
    is_pre_anchor = logical(),
    is_target_row = logical(),
    is_source_acct = logical(),
    domestic_supply_t = double(),
    production_raw = double(),
    production_t = double(),
    import_t = double(),
    export_t = double(),
    stock_variation_t = double(),
    balance_discrepancy_t = double(),
    residuals_t = double(),
    food_t = double(),
    feed_t = double(),
    other_uses_t = double(),
    processing_t = double(),
    seed_t = double(),
    unbacked_supply_t = double()
  )
}

.fcd_empty_fs_key <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    fishstat_prod_t = double(),
    fishstat_link_modes = character()
  )
}

.fcd_empty_fs_year <- function() {
  tibble::tibble(
    year = integer(),
    fishstat_total_t = double(),
    fishstat_adopted_t = double(),
    fishstat_matched_cbs_t = double(),
    fishstat_off_cbs_t = double(),
    fishstat_unresolved_t = double()
  )
}

.fcd_empty_fs_item <- function() {
  tibble::tibble(
    item_cbs_code = integer(),
    fishstat_total_t = double(),
    fishstat_matched_cbs_t = double(),
    fishstat_off_cbs_t = double(),
    fishstat_unresolved_t = double()
  )
}

.fcd_empty_fs_off_polity <- function() {
  tibble::tibble(
    polity_code = character(),
    n_years = integer(),
    n_items = integer(),
    fishstat_off_t = double()
  )
}

.fcd_empty_reconciliation <- function() {
  tibble::tibble(
    match_status = character(),
    n_rows = integer(),
    n_polities = integer(),
    fishstat_tonnes = double(),
    share_of_fishstat = double()
  )
}

.fcd_zero_reconciliation <- function() {
  tibble::tibble(
    match_status = c(
      "direct",
      "lineage",
      "containment",
      "off_cbs_item",
      "off_cbs_polity",
      "unresolved"
    ),
    n_rows = rep(0L, 6L),
    n_polities = rep(0L, 6L),
    fishstat_tonnes = rep(0, 6L),
    share_of_fishstat = rep(0, 6L)
  )
}

.fcd_empty_by_polity <- function() {
  tibble::tibble(
    polity_code = character(),
    in_cbs = logical(),
    n_years = integer(),
    n_items = integer(),
    n_keys = integer(),
    domestic_supply_t = double(),
    cbs_production_t = double(),
    food_t = double(),
    feed_t = double(),
    other_uses_t = double(),
    stock_variation_t = double(),
    balance_discrepancy_t = double(),
    unbacked_supply_t = double(),
    fishstat_matched_t = double(),
    fishstat_off_cbs_t = double(),
    fishstat_link_modes = character(),
    active_production_t = double(),
    remaining_deficit_t = double(),
    implied_surplus_t = double(),
    net_gap_t = double(),
    local_draw_closed_t = double(),
    local_draw_closed_share = double()
  )
}

.fcd_empty_result <- function(trt) {
  list(
    summary = tibble::tibble(
      treatment = character(),
      account_mode = character(),
      year_min = integer(),
      year_max = integer(),
      n_years = integer(),
      n_pre_anchor_years = integer(),
      n_fish_items = integer(),
      n_polities = integer(),
      n_keys = integer(),
      cbs_domestic_supply_t = double(),
      cbs_production_t = double(),
      cbs_import_t = double(),
      cbs_export_t = double(),
      cbs_food_t = double(),
      cbs_feed_t = double(),
      cbs_other_uses_t = double(),
      cbs_stock_variation_t = double(),
      cbs_balance_discrepancy_t = double(),
      unbacked_supply_t = double(),
      unbacked_share = double(),
      fishstat_supplied = logical(),
      fishstat_total_t = double(),
      fishstat_adopted_t = double(),
      fishstat_matched_cbs_t = double(),
      fishstat_off_cbs_t = double(),
      fishstat_unresolved_t = double(),
      active_production_t = double(),
      active_remaining_deficit_t = double(),
      active_implied_surplus_t = double(),
      active_net_global_gap_t = double(),
      local_draw_closed_t = double(),
      local_draw_closed_share = double(),
      identity_conserved = logical(),
      max_abs_identity_err = double(),
      cbs_use_conserved = logical(),
      fishstat_mass_conserved = logical()
    ),
    by_year = tibble::tibble(
      year = integer(),
      is_pre_anchor = logical(),
      n_polities = integer(),
      n_items = integer(),
      n_keys = integer(),
      domestic_supply_t = double(),
      cbs_production_t = double(),
      import_t = double(),
      export_t = double(),
      food_t = double(),
      feed_t = double(),
      other_uses_t = double(),
      stock_variation_t = double(),
      balance_discrepancy_t = double(),
      unbacked_supply_t = double(),
      fishstat_total_t = double(),
      fishstat_adopted_t = double(),
      fishstat_matched_cbs_t = double(),
      fishstat_off_cbs_t = double(),
      fishstat_unresolved_t = double(),
      active_production_t = double(),
      remaining_deficit_t = double(),
      implied_surplus_t = double(),
      net_global_gap_t = double(),
      local_draw_closed_t = double(),
      local_draw_closed_share = double()
    ),
    by_item = tibble::tibble(
      item_cbs_code = integer(),
      item_cbs_name = character(),
      item_group = character(),
      n_polities = integer(),
      n_years = integer(),
      n_keys = integer(),
      domestic_supply_t = double(),
      cbs_production_t = double(),
      food_t = double(),
      feed_t = double(),
      other_uses_t = double(),
      stock_variation_t = double(),
      balance_discrepancy_t = double(),
      unbacked_supply_t = double(),
      fishstat_total_t = double(),
      fishstat_matched_cbs_t = double(),
      fishstat_off_cbs_t = double(),
      fishstat_unresolved_t = double(),
      active_production_t = double(),
      remaining_deficit_t = double(),
      implied_surplus_t = double(),
      net_gap_t = double(),
      local_draw_closed_t = double(),
      local_draw_closed_share = double()
    ),
    by_polity = .fcd_empty_by_polity(),
    treatment_comparison = tibble::tibble(
      treatment = character(),
      available = logical(),
      is_active = logical(),
      n_rows_modified = integer(),
      cbs_domestic_supply_t = double(),
      production_t = double(),
      delta_production_t = double(),
      local_draw_closed_t = double(),
      local_draw_closed_share = double(),
      remaining_deficit_t = double(),
      implied_surplus_t = double(),
      net_global_gap_t = double(),
      gross_abs_residual_t = double(),
      max_abs_identity_err = double(),
      identity_conserved = logical(),
      cbs_use_conserved = logical(),
      fishstat_mass_conserved = logical()
    ),
    fishstat_reconciliation = .fcd_empty_reconciliation(),
    rows = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      item_cbs_name = character(),
      item_group = character(),
      is_pre_anchor = logical(),
      domestic_supply_t = double(),
      production_legacy_t = double(),
      production_adjusted_t = double(),
      import_t = double(),
      export_t = double(),
      stock_variation_legacy_t = double(),
      stock_variation_adjusted_t = double(),
      balance_discrepancy_legacy_t = double(),
      balance_discrepancy_adjusted_t = double(),
      residuals_t = double(),
      unbacked_supply_t = double(),
      fishstat_prod_t = double(),
      local_draw_closed_t = double(),
      remaining_deficit_t = double(),
      implied_surplus_t = double(),
      identity_err_t = double(),
      method_fish_balance = character()
    )
  )
}

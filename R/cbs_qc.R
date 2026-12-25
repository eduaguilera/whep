#' Step 3: Flag CBS data-quality anomalies
#'
#' @description
#' Detects and optionally smooths data-quality issues in the CBS
#' dataset. Adds a `qc_flag` character column.
#'
#' **Flags applied:**
#' * `carry_forward` — constant-value tail (≥ `min_run` identical final
#'   years). Likely FAOSTAT carry-forward imputation.
#' * `spike` — year-on-year change exceeding `spike_ratio`.
#'
#' @param df A tibble from `.fix_cbs()` (or `.read_cbs()`).
#' @param smooth Logical. Replace carry-forward tails with a linear
#'   trend? Default `FALSE`.
#' @param anchor_years Integer. Years for trend anchor. Default `5`.
#' @param spike_ratio Numeric. Threshold. Default `10`.
#' @param spike_min Numeric. Minimum value. Default `1000`.
#' @param min_run Integer. Minimum carry-forward run. Default `3`.
#'
#' @returns The input tibble plus a `qc_flag` column.
#'
#' @keywords internal
#' @noRd
.qc_cbs <- function(
  df,
  smooth = FALSE,
  anchor_years = 5L,
  spike_ratio = 10,
  spike_min = 1000,
  min_run = 3L
) {
  has_polity <- rlang::has_name(df, "polity_code")
  has_rep <- rlang::has_name(df, "reporting_polity_code")
  geo_col <- if (has_polity) {
    "polity_code"
  } else if (has_rep) {
    "reporting_polity_code"
  } else {
    df <- .ensure_polity_key(df)
    "polity_code"
  }
  item_cols <- intersect(c("item_cbs", "item_cbs_code"), names(df))
  by_cols <- c(geo_col, item_cols, "element")

  df <- df |>
    .flag_cf_and_spikes(
      by = by_cols,
      min_run = min_run,
      spike_ratio = spike_ratio,
      spike_min = spike_min
    )

  if (smooth) {
    df <- .smooth_carry_forward(
      df,
      by = by_cols,
      anchor_years = anchor_years
    )
  }

  df <- .collapse_qc_flags(df)
  .qc_summary(df, "Commodity Balance Sheets")
  if (!has_polity && !has_rep) {
    df <- dplyr::select(df, -"polity_code")
  }
  df
}

# Tonnes with a thousands separator. The real offenders are hundreds of
# millions of tonnes and a test fixture is hundreds, so a fixed Mt scale
# rounds one of the two to "0".
.cbs_tonnes <- function(x) {
  paste(format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE), "t")
}

# The published elements that may be negative. `stock_variation` is signed by
# definition -- a negative one is a draw on stocks -- and every other element
# of the long balance is a mass: production, trade, supply and each destiny.
.cbs_signed_elements <- function() {
  "stock_variation"
}

# Rows of a long balance carrying a negative mass.
.negative_cbs_values <- function(long) {
  long |>
    dplyr::filter(
      !.data$element %in% .cbs_signed_elements(),
      !is.na(.data$value),
      .data$value < 0
    )
}

# The guard on the PUBLISHED balance, whatever put the negative there
# (whep#1065). `.report_negative_supply()` names one cause, the reconstructed
# pre-1962 supply, at the point it arises; it cannot see the others. The
# processed-products round books `production - export` with a global export
# share that nothing bounds at 1 (whep#1086), a user's `historical_data` is
# bound in after `.select_best_source()`'s clamp, and a negative supply
# travels on through `.reestimate_domestic_supply()`. No balance check sees
# any of them: `sum(uses) == domestic_supply` holds on a negative row because
# the same negative sits on both sides, so the check is on the sign.
#
# It reports and never alters: the treatment is `negative_supply`'s choice,
# and a guard that also changed values would be a fourth, unselectable one.
# The message names the setting the build ran under, so a log records which
# treatment produced what it published.
.report_negative_cbs_values <- function(long, negative_supply = NULL) {
  negative <- .negative_cbs_values(long)
  if (nrow(negative) == 0L) {
    return(long)
  }
  by_element <- negative |>
    dplyr::summarise(
      n = dplyr::n(),
      total = sum(.data$value),
      .by = "element"
    ) |>
    dplyr::arrange(.data$total)
  element_txt <- paste0(
    by_element$element,
    " ",
    by_element$n,
    " (",
    .cbs_tonnes(by_element$total),
    ")"
  )
  worst <- negative |>
    dplyr::slice_min(.data$value, n = 3L, with_ties = FALSE) |>
    .ensure_polity_key()
  worst_txt <- paste0(
    worst$element,
    " item ",
    worst$item_cbs_code,
    " ",
    worst$year,
    " polity ",
    worst$polity_code,
    " = ",
    .cbs_tonnes(worst$value)
  )
  fin_yrs <- negative$year[is.finite(negative$year)]
  year_txt <- if (length(fin_yrs) > 0L) {
    years <- range(fin_yrs)
    paste0("in ", years[1L], "-", years[2L])
  } else {
    "in unknown years"
  }
  setting_txt <- if (is.null(negative_supply)) {
    "{.arg .fixed_data} was supplied, so no treatment was applied."
  } else {
    paste0(
      "{.arg negative_supply} is {.val {negative_supply}}; ",
      '{.val {"floor"}} leaves no negative reconstructed supply.'
    )
  }
  cli::cli_warn(
    c(
      "!" = paste0(
        "{nrow(negative)} published row{?s} carr{?ies/y} a negative mass, ",
        "{year_txt}: {element_txt}."
      ),
      "*" = "Largest: {.val {worst_txt}}.",
      "i" = paste0(
        "A balance check cannot see these: the same negative sits on ",
        "both sides of {.code sum(uses) == domestic_supply} (whep#1065)."
      ),
      "i" = setting_txt
    ),
    class = "whep_negative_cbs_value"
  )
  long
}

# Abort when a frame about to be summed with `unit` outside the grouping key
# carries more than one unit, so the sum cannot add two denominations into one
# `value`. That mixup has shipped twice -- whep#865 put 135.3 M head into a
# tonnes column, whep#962 did the same to the bilateral trade matrix -- and
# both times nothing downstream noticed, because `check_supply_use_balance()`
# is row-wise over a frame that carries no unit column at all.
#
# `key_cols = NULL` checks the whole frame. Otherwise the check is per output
# key, which is the precise statement of the hazard: one summed row built from
# two denominations. Two units on DIFFERENT keys are fine -- that is how a
# mixed-unit source is meant to travel, one row per unit.
#
# Rows with a missing `unit` are excluded. Several CBS sources reach
# `.select_best_source()` without the column at all -- crop residues, the
# pre-1961 historical trade, and `.get_traded_residues()` /
# `.get_fiber_tobacco()`, which each check their unit before dropping it --
# and they are tonnes by construction, so counting `NA` as a unit of its own
# would fire on every build without a number being wrong. The column itself is
# still required: a frame that lost it is the shape of whep#865.
.abort_if_units_mixed <- function(df, source_label, key_cols = NULL) {
  if (!rlang::has_name(df, "unit")) {
    cli::cli_abort(c(
      "The {.val {source_label}} record has no {.field unit} column.",
      "i" = "A frame summed on {.field value} must carry the unit of the \\
             quantity it sums."
    ))
  }
  if (!is.null(key_cols)) {
    if (
      !is.character(key_cols) ||
        length(key_cols) == 0L ||
        any(is.na(key_cols)) ||
        any(!nzchar(key_cols))
    ) {
      cli::cli_abort(
        "{.arg key_cols} must be a non-empty character vector or {.code NULL}."
      )
    }
    missing_cols <- key_cols[!rlang::has_name(df, key_cols)]
    if (length(missing_cols) > 0L) {
      cli::cli_abort(c(
        "The {.val {source_label}} record is missing {.arg key_cols} \\
         column{?s}: {.field {missing_cols}}.",
        "i" = "Every column named in {.arg key_cols} must exist in {.arg df}."
      ))
    }
  }
  units <- .distinct_units(df)
  if (length(units) <= 1L) {
    return(invisible(df))
  }
  if (is.null(key_cols)) {
    .abort_on_units(units, source_label)
    return(invisible(df))
  }
  # Multiple distinct non-NA units exist globally; check whether any single
  # `key_cols` group mixes two of them using a zero-copy integer GForce pass.
  u_chr <- as.character(df$unit)
  keep <- !is.na(u_chr)
  sub <- data.table::setDT(lapply(
    as.list(df)[key_cols],
    function(x) x[keep]
  ))
  u_id <- match(u_chr[keep], units)
  sub[, `:=`(.u_lo = u_id, .u_hi = u_id)]
  per_key <- sub[, .(.u_lo = min(.u_lo), .u_hi = max(.u_hi)), by = key_cols]
  mixed <- per_key[.u_lo != .u_hi, key_cols, with = FALSE]
  if (nrow(mixed) > 0L) {
    sub[, unit := u_chr[keep]]
    offending <- sub[mixed, on = key_cols, nomatch = NULL]
    .abort_on_units(
      .distinct_units(offending),
      source_label,
      n_keys = nrow(mixed)
    )
  }
  invisible(df)
}

.distinct_units <- function(dt) {
  units <- unique(as.character(dt$unit))
  sort(units[!is.na(units)])
}

.abort_on_units <- function(units, source_label, n_keys = NULL) {
  if (length(units) <= 1L) {
    return(invisible(NULL))
  }
  scope <- if (is.null(n_keys)) {
    "in one sum"
  } else {
    cli::format_inline("on {n_keys} summed key{?s}")
  }
  cli::cli_abort(c(
    "The {.val {source_label}} record mixes {length(units)} units \\
     {scope}.",
    "i" = "Unit{cli::qty(length(units))}{?s}: {.val {units}}.",
    "x" = "Summing {.field value} across units adds different quantities \\
           into one column (whep#865)."
  ))
}

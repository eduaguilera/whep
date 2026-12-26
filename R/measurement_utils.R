#' Convert area values to thousand hectares.
#'
#' @description
#' Convert numeric area measurements from explicit canonical unit codes to
#' thousand hectares (`kha`, equal to `1000 ha` or `1e7 m2`). Accepted unit
#' codes are matched exactly through [rlang::arg_match()]; unsupported,
#' non-canonical, or missing unit codes abort loudly rather than guessing units
#' or returning `NA`.
#'
#' @section Accepted units:
#' Conversion factors are exact statutory or SI identities:
#'
#' - `"m2"`: square meter (`1 / 1e7` kha; BIPM, 2019, 9th ed.).
#' - `"ha"`: hectare (`1 / 1000` kha; BIPM, 2019, 9th ed.).
#' - `"km2"`: square kilometer (`1 / 10` kha; BIPM, 2019, 9th ed.).
#' - `"kha"`: thousand hectares (`1` kha; identity).
#' - `"Mha"`: million hectares (`1000` kha; BIPM, 2019, 9th ed.).
#' - `"acre"`: international acre (`4046.8564224 / 1e7` kha; Thompson &
#'   Taylor, 2008, NIST SP 811, 1959 International Yard and Pound Agreement).
#' - `"kacre"`: thousand international acres (`4046.8564224 / 1e4` kha).
#' - `"mu"`: Chinese statutory metric mu (`1 / 15000` kha; 15 mu = 1 ha,
#'   1959 PRC metric standard; UN Statistical Office, 1966).
#' - `"wan_mu"`: ten thousand Chinese metric mu (`2 / 3` kha).
#' - `"feddan"`: Egyptian statutory feddan (`25205 / 6e7` kha, equal to
#'   333 1/3 square kassaba of 3.55 m, approximately `4200.833 m2`; UN
#'   Statistical Office, 1966, Series M, No. 21, Rev. 1).
#'
#' @section Special numeric values:
#' Arithmetic never clips, substitutes, or renormalizes measurements:
#'
#' - `NA` values remain `NA_real_`.
#' - Zero values return `0`.
#' - Negative values stay negative and are scaled by the exact unit factor.
#' - Non-finite values (`Inf`, `-Inf`, `NaN`) remain `Inf`, `-Inf`, or `NaN`.
#'
#' Use [check_numeric_bounds()] to diagnose negative, missing, or non-finite
#' values without mutating the source data.
#'
#' @param value Numeric one-dimensional vector of area values. All-missing
#'   logical vectors such as `NA` are cast to `double`. Matrices, arrays,
#'   classed vectors, and non-missing logical vectors abort.
#' @param unit Required character vector of canonical area unit codes. Must have
#'   length 1 or match the length of `value` (or `value` may have length 1 when
#'   `unit` has length at least 1). Missing (`NA`), empty, or unsupported codes
#'   abort.
#'
#' @return A plain `double` vector of area values in thousand hectares (`kha`).
#'
#' @export
#'
#' @examples
#' convert_area_to_kha(c(1000, 5, 1), c("ha", "kha", "Mha"))
#' convert_area_to_kha(c(15000, NA_real_, -100), "mu")
convert_area_to_kha <- function(value, unit) {
  call <- rlang::current_env()
  if (rlang::is_missing(value)) {
    .measurement_abort(
      "{.arg value} is required and cannot be missing.",
      class = "whep_error_measurement_input",
      call = call
    )
  }
  if (rlang::is_missing(unit)) {
    .measurement_abort(
      "{.arg unit} is required and cannot be missing.",
      class = "whep_error_measurement_unit",
      call = call
    )
  }

  numeric_value <- .validate_measurement_value(value, "value", call)
  unit_idx <- .validate_measurement_unit(
    unit,
    allowed = .area_unit_table$unit,
    arg = "unit",
    call = call
  )
  .check_measurement_lengths(length(numeric_value), length(unit_idx), call)
  if (length(numeric_value) == 0L) {
    return(double())
  }

  num <- .area_unit_table$numerator[unit_idx]
  den <- .area_unit_table$denominator[unit_idx]
  numeric_value * num / den
}

#' Convert percentages or fractions to share fractions.
#'
#' @description
#' Convert numeric share measurements from explicit canonical scale codes to
#' unitless share fractions. Accepted codes are validated strictly through
#' [rlang::arg_match()]; unsupported, non-canonical, or missing unit codes
#' abort loudly. Values are never silently clipped or renormalized to `[0, 1]`.
#'
#' @section Accepted units:
#' - `"percent"`, `"%"`: divided by `100` (`value / 100`).
#' - `"fraction"`, `"share"`, `"ratio"`, `"proportion"`: passed through
#'   unchanged (`value`).
#'
#' @section Special numeric values:
#' Arithmetic never clips, substitutes, or renormalizes measurements:
#'
#' - `NA` values remain `NA_real_`.
#' - Zero and one (or `100` in percent) convert exactly to `0` and `1`.
#' - Negative values and values above `1` (or above `100` in percent) are
#'   converted without clipping or renormalization.
#' - Non-finite values (`Inf`, `-Inf`, `NaN`) remain `Inf`, `-Inf`, or `NaN`.
#'
#' Use [check_numeric_bounds()] to inspect `[0, 1]` bounds, missingness, and
#' non-finite values without mutating the source data.
#'
#' @param value Numeric one-dimensional vector of share or percentage values.
#'   All-missing logical vectors such as `NA` are cast to `double`. Matrices,
#'   arrays, classed vectors, and non-missing logical vectors abort.
#' @param unit Required character vector of canonical share unit codes:
#'   `"percent"`, `"%"`, `"fraction"`, `"share"`, `"ratio"`, or
#'   `"proportion"`. Must have length 1 or match the length of `value` (or
#'   `value` may have length 1 when `unit` has length at least 1). Missing
#'   (`NA`), empty, or unsupported codes abort.
#'
#' @return A plain `double` vector of unitless share fractions.
#'
#' @export
#'
#' @examples
#' convert_to_share(c(50, 0.75, 100), c("%", "share", "percent"))
#' convert_to_share(c(0, 120, NA_real_), "percent")
convert_to_share <- function(value, unit) {
  call <- rlang::current_env()
  if (rlang::is_missing(value)) {
    .measurement_abort(
      "{.arg value} is required and cannot be missing.",
      class = "whep_error_measurement_input",
      call = call
    )
  }
  if (rlang::is_missing(unit)) {
    .measurement_abort(
      "{.arg unit} is required and cannot be missing.",
      class = "whep_error_measurement_unit",
      call = call
    )
  }

  numeric_value <- .validate_measurement_value(value, "value", call)
  unit_idx <- .validate_measurement_unit(
    unit,
    allowed = .share_unit_table$unit,
    arg = "unit",
    call = call
  )
  .check_measurement_lengths(length(numeric_value), length(unit_idx), call)
  if (length(numeric_value) == 0L) {
    return(double())
  }

  den <- .share_unit_table$denominator[unit_idx]
  numeric_value / den
}

#' Diagnose numeric-bound, missingness, and finiteness violations.
#'
#' @description
#' Inspect numeric columns of a data frame or tibble against caller-supplied
#' bound rules and return one structured diagnostic row per violation. The
#' input table is never modified, clipped, or renormalized. Optional rule
#' columns are completed to their typed schema through [ensure_columns()].
#'
#' @section Rule schema:
#' `rules` is a data frame or tibble with one row per checked column. Unknown
#' columns abort rather than being ignored, so a mistyped column name such as
#' `min` cannot silently disable a bound.
#'
#' - `column` (character, required): Unique, non-empty column name in `data`.
#' - `lower` (double, optional, default `NA_real_`): Finite lower bound, or
#'   `NA_real_` for no lower bound.
#' - `upper` (double, optional, default `NA_real_`): Finite upper bound, or
#'   `NA_real_` for no upper bound. Must satisfy `lower <= upper` when both are
#'   supplied, and `lower < upper` if either bound is strict.
#' - `lower_inclusive` (logical, optional, default `TRUE`): Whether values
#'   equal to `lower` are valid (`TRUE` checks `>= lower`; `FALSE` checks
#'   `> lower`). Must not be `NA`.
#' - `upper_inclusive` (logical, optional, default `TRUE`): Whether values
#'   equal to `upper` are valid (`TRUE` checks `<= upper`; `FALSE` checks
#'   `< upper`). Must not be `NA`.
#' - `allow_na` (logical, optional, default `TRUE`): Whether `NA` values
#'   (excluding `NaN`) are permitted without a diagnostic. Must not be `NA`.
#' - `allow_nonfinite` (logical, optional, default `FALSE`): Whether `Inf`,
#'   `-Inf`, and `NaN` are permitted without a non-finite diagnostic. When
#'   `TRUE`, `Inf` and `-Inf` are still checked against finite `upper` and
#'   `lower` bounds. Must not be `NA`.
#' - `severity` (character, optional, default `"error"`): Diagnostic severity,
#'   either `"error"` or `"warning"`.
#'
#' @section Diagnostics:
#' Returns a tibble with zero rows when all checked values satisfy their rules,
#' or one row per violating observation ordered by rule order and then `row`:
#'
#' - `row` (integer): 1-based row index in `data`.
#' - `column` (character): Checked column name.
#' - `rule` (character): One of `"missing_value"`, `"nan_value"`,
#'   `"nonfinite_value"`, `"below_lower"`, or `"above_upper"`.
#' - `value` (double): The untouched offending observation from `data`.
#' - `lower` (double): Declared lower bound (`NA_real_` when unbounded below).
#' - `upper` (double): Declared upper bound (`NA_real_` when unbounded above).
#' - `severity` (character): `"error"` or `"warning"` from `rules`.
#' - `detail` (character): Human-readable description of the violation.
#'
#' @param data Data frame or tibble to diagnose. Never modified.
#' @param rules Data frame or tibble of numeric-bound rules, as described under
#'   Rule schema.
#'
#' @return A tibble of structured numeric-bound diagnostics.
#'
#' @export
#'
#' @examples
#' measurements <- tibble::tibble(
#'   area_kha = convert_area_to_kha(c(1000, -50, NA_real_, Inf), "ha"),
#'   share = convert_to_share(c(50, 120, 0, NaN), "%")
#' )
#' rules <- tibble::tribble(
#'   ~column,    ~lower, ~upper, ~allow_na,
#'   "area_kha", 0,      NA,     FALSE,
#'   "share",    0,      1,      TRUE
#' )
#' check_numeric_bounds(measurements, rules)
check_numeric_bounds <- function(data, rules) {
  call <- rlang::current_env()
  if (rlang::is_missing(data)) {
    .measurement_abort(
      "{.arg data} is required and cannot be missing.",
      class = "whep_error_measurement_input",
      call = call
    )
  }
  if (rlang::is_missing(rules)) {
    .measurement_abort(
      "{.arg rules} is required and cannot be missing.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }

  .validate_bounds_data(data, call)
  parsed_rules <- .parse_bounds_rules(rules, call)
  .validate_bounds_columns(data, parsed_rules$column, call)

  if (nrow(parsed_rules) == 0L || nrow(data) == 0L) {
    return(whep_carry_access(.bounds_diag_prototype(), data, rules))
  }

  parts <- lapply(
    seq_len(nrow(parsed_rules)),
    .check_one_bound_rule,
    rules = parsed_rules,
    data = data
  )
  whep_carry_access(.bounds_rbind_diags(parts), data, rules)
}

# --- Unit tables ---
#
# Exact rational/decimal conversions to thousand hectares (kha = 1000 ha =
# 1e7 m2). Storing numerator and denominator separately avoids intermediate
# binary floating-point drift (e.g. 3 / 10 == 0.3 exactly, whereas
# 3 * 0.1 != 0.3).
# Sources:
# - m2, ha, km2, kha, Mha: BIPM (2019), SI Brochure, 9th ed.
# - acre, kacre: Thompson & Taylor (2008), NIST SP 811 (1959 international
#   acre = 43560 * 0.3048^2 m2 = 4046.8564224 m2 exact).
# - mu, wan_mu: 1959 PRC statutory metric mu (1/15 ha = 1/15000 kha exact);
#   UN Statistical Office (1966), World Weights and Measures, Ser. M No. 21.
# - feddan: Egyptian statutory feddan = (1000/3) * 3.55^2 m2 = 25205/6 m2
#   (~4200.833 m2); UN Statistical Office (1966), Ser. M No. 21, Rev. 1.
.area_unit_table <- tibble::tribble(
  ~unit,    ~numerator,   ~denominator,
  "m2",     1,            1e7,
  "ha",     1,            1000,
  "km2",    1,            10,
  "kha",    1,            1,
  "Mha",    1000,         1,
  "acre",   4046.8564224, 1e7,
  "kacre",  4046.8564224, 1e4,
  "mu",     1,            15000,
  "wan_mu", 2,            3,
  "feddan", 25205,        6e7
)

.share_unit_table <- tibble::tribble(
  ~unit,        ~denominator,
  "percent",    100,
  "%",          100,
  "fraction",   1,
  "share",      1,
  "ratio",      1,
  "proportion", 1
)

# --- Shared measurement validation helpers ---

.measurement_abort <- function(
  message,
  class,
  parent = NULL,
  call = rlang::caller_env(),
  env = rlang::caller_env()
) {
  cli::cli_abort(
    message,
    class = c(class, "whep_error_measurement"),
    parent = parent,
    call = call,
    .envir = env
  )
}

.is_plain_numeric_vec <- function(x) {
  !is.object(x) && is.null(dim(x)) && (is.double(x) || is.integer(x))
}

.is_plain_character_vec <- function(x) {
  !is.object(x) && is.null(dim(x)) && is.character(x)
}

.is_plain_logical_vec <- function(x) {
  !is.object(x) && is.null(dim(x)) && is.logical(x)
}

.validate_measurement_value <- function(value, arg, call) {
  if (!is.null(dim(value))) {
    .measurement_abort(
      "{.arg {arg}} must be a one-dimensional vector, not an array or matrix.",
      class = "whep_error_measurement_shape",
      call = call
    )
  }
  if (.is_plain_numeric_vec(value)) {
    return(as.double(value))
  }
  if (.is_plain_logical_vec(value) && length(value) > 0L && all(is.na(value))) {
    return(as.double(value))
  }
  .measurement_abort(
    "{.arg {arg}} must be a plain numeric vector.",
    class = "whep_error_measurement_input",
    call = call
  )
}

.validate_measurement_unit <- function(unit, allowed, arg, call) {
  if (!is.null(dim(unit))) {
    .measurement_abort(
      "{.arg {arg}} must be a one-dimensional character vector.",
      class = "whep_error_measurement_shape",
      call = call
    )
  }
  if (!.is_plain_character_vec(unit)) {
    .measurement_abort(
      "{.arg {arg}} must be a plain character vector of canonical unit codes.",
      class = "whep_error_measurement_unit",
      call = call
    )
  }
  if (anyNA(unit)) {
    bad_idx <- which(is.na(unit))
    .measurement_abort(
      c(
        "{.arg {arg}} cannot contain missing (`NA`) unit codes.",
        "x" = "Missing unit code{?s} at position{?s} {.val {bad_idx}}."
      ),
      class = "whep_error_measurement_unit",
      call = call
    )
  }
  .match_unit_codes(unit, allowed, arg, call)
}

.match_unit_codes <- function(unit, allowed, arg, call) {
  if (length(unit) == 0L) {
    return(integer())
  }
  idx <- data.table::chmatch(unit, allowed)
  if (!anyNA(idx)) {
    return(idx)
  }
  uniq_unit <- unique(unit)
  cnd <- tryCatch(
    {
      rlang::arg_match(
        uniq_unit,
        values = allowed,
        multiple = TRUE,
        error_arg = arg,
        error_call = call
      )
      NULL
    },
    rlang_error = identity
  )
  bad <- setdiff(uniq_unit, allowed)
  .measurement_abort(
    c(
      paste0(
        "{cli::qty(bad)}Unsupported unit code{?s} in {.arg {arg}}: ",
        "{.val {bad}}."
      ),
      "i" = "Accepted unit codes are {.val {allowed}}."
    ),
    class = "whep_error_measurement_unit",
    parent = cnd,
    call = call
  )
}

.check_measurement_lengths <- function(n_value, n_unit, call) {
  if (n_value == 0L && n_unit <= 1L) {
    return(invisible(NULL))
  }
  if (n_unit == 0L && n_value > 0L) {
    .measurement_abort(
      c(
        "{.arg unit} cannot be empty when {.arg value} has length {n_value}.",
        "i" = "Supply one unit code or one code per element of {.arg value}."
      ),
      class = "whep_error_measurement_shape",
      call = call
    )
  }
  if (n_value == n_unit || n_unit == 1L || n_value == 1L) {
    return(invisible(NULL))
  }

  .measurement_abort(
    c(
      paste0(
        "Incompatible lengths for {.arg value} ({n_value}) and ",
        "{.arg unit} ({n_unit})."
      ),
      "i" = "Lengths must match, or one input must have length 1."
    ),
    class = "whep_error_measurement_shape",
    call = call
  )
}

# --- Numeric-bound diagnostic prototypes and validators ---

.bounds_rules_prototype <- function() {
  tibble::tibble(
    column = character(),
    lower = double(),
    upper = double(),
    lower_inclusive = logical(),
    upper_inclusive = logical(),
    allow_na = logical(),
    allow_nonfinite = logical(),
    severity = character()
  )
}

.bounds_rules_defaults <- function() {
  list(
    lower = NA_real_,
    upper = NA_real_,
    lower_inclusive = TRUE,
    upper_inclusive = TRUE,
    allow_na = TRUE,
    allow_nonfinite = FALSE,
    severity = "error"
  )
}

.bounds_diag_empty <- tibble::tibble(
  row = integer(),
  column = character(),
  rule = character(),
  value = double(),
  lower = double(),
  upper = double(),
  severity = character(),
  detail = character()
)

.bounds_diag_prototype <- function() {
  .bounds_diag_empty
}

.check_df_names <- function(x, arg, class, call) {
  col_names <- names(x)
  if (is.null(col_names) || any(is.na(col_names) | col_names == "")) {
    .measurement_abort(
      "{.arg {arg}} must have non-empty column names.",
      class = class,
      call = call
    )
  }
  duplicates <- unique(col_names[duplicated(col_names)])
  if (length(duplicates) > 0L) {
    .measurement_abort(
      paste0(
        "{cli::qty(duplicates)}{.arg {arg}} has duplicate column{?s}: ",
        "{.field {duplicates}}."
      ),
      class = class,
      call = call
    )
  }
}

.validate_bounds_data <- function(data, call) {
  if (!is.data.frame(data)) {
    .measurement_abort(
      "{.arg data} must be a data frame or tibble.",
      class = "whep_error_measurement_input",
      call = call
    )
  }
  .check_df_names(data, "data", "whep_error_measurement_input", call)
}

.parse_bounds_rules <- function(rules, call) {
  if (!is.data.frame(rules)) {
    .measurement_abort(
      "{.arg rules} must be a data frame or tibble.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
  .check_df_names(rules, "rules", "whep_error_bounds_rule", call)

  allowed_cols <- names(.bounds_rules_prototype())
  if (!rlang::has_name(rules, "column")) {
    .measurement_abort(
      "{.arg rules} must contain a {.field column} column.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
  unknown_cols <- setdiff(names(rules), allowed_cols)
  if (length(unknown_cols) > 0L) {
    .measurement_abort(
      c(
        "{.arg rules} contains unknown column{?s}: {.field {unknown_cols}}.",
        "i" = "Allowed rule columns are {.field {allowed_cols}}."
      ),
      class = "whep_error_bounds_rule",
      call = call
    )
  }

  .validate_raw_rule_types(rules, call)
  completed <- .complete_bounds_rules(rules, call)
  .validate_bounds_rule_values(completed, call)
  .validate_bounds_intervals(completed, call)
  completed
}

.validate_raw_rule_types <- function(rules, call) {
  char_cols <- intersect(c("column", "severity"), names(rules))
  num_cols <- intersect(c("lower", "upper"), names(rules))
  lgl_cols <- intersect(
    c("lower_inclusive", "upper_inclusive", "allow_na", "allow_nonfinite"),
    names(rules)
  )

  purrr::walk(char_cols, .check_rule_char_col, rules = rules, call = call)
  purrr::walk(num_cols, .check_rule_num_col, rules = rules, call = call)
  purrr::walk(lgl_cols, .check_rule_lgl_col, rules = rules, call = call)
}

.check_rule_char_col <- function(col, rules, call) {
  x <- rules[[col]]
  if (!.is_plain_character_vec(x)) {
    .measurement_abort(
      "Rule column {.field {col}} must be a plain character vector.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
}

.check_rule_num_col <- function(col, rules, call) {
  x <- rules[[col]]
  is_all_na_lgl <- .is_plain_logical_vec(x) &&
    length(x) > 0L &&
    all(is.na(x))
  if (!.is_plain_numeric_vec(x) && !is_all_na_lgl) {
    .measurement_abort(
      "Rule column {.field {col}} must be a plain numeric vector.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
}

.check_rule_lgl_col <- function(col, rules, call) {
  x <- rules[[col]]
  if (!.is_plain_logical_vec(x)) {
    .measurement_abort(
      "Rule column {.field {col}} must be a plain logical vector.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
}

.complete_bounds_rules <- function(rules, call) {
  completed <- tryCatch(
    ensure_columns(
      data = tibble::as_tibble(rules),
      prototype = .bounds_rules_prototype(),
      defaults = .bounds_rules_defaults(),
      extra = "drop"
    ),
    whep_error_ensure_columns = identity
  )
  if (inherits(completed, "condition")) {
    .measurement_abort(
      "{.arg rules} does not match the numeric-bounds rule schema.",
      class = "whep_error_bounds_rule",
      parent = completed,
      call = call
    )
  }
  completed
}

.validate_bounds_rule_values <- function(rules, call) {
  if (any(is.na(rules$column) | rules$column == "")) {
    .measurement_abort(
      "Rule column {.field column} cannot contain `NA` or empty strings.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
  dup_cols <- unique(rules$column[duplicated(rules$column)])
  if (length(dup_cols) > 0L) {
    .measurement_abort(
      paste0(
        "{.arg rules} defines duplicate rule{?s} for column{?s}: ",
        "{.field {dup_cols}}."
      ),
      class = "whep_error_bounds_rule",
      call = call
    )
  }

  lgl_cols <- c(
    "lower_inclusive",
    "upper_inclusive",
    "allow_na",
    "allow_nonfinite"
  )
  purrr::walk(lgl_cols, .check_rule_no_na, rules = rules, call = call)
  .validate_bounds_severity(rules$severity, call)
}

.check_rule_no_na <- function(col, rules, call) {
  if (anyNA(rules[[col]])) {
    .measurement_abort(
      "Rule column {.field {col}} cannot contain `NA` values.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
}

.validate_bounds_severity <- function(severity, call) {
  if (anyNA(severity)) {
    .measurement_abort(
      "Rule column {.field severity} cannot contain `NA` values.",
      class = "whep_error_bounds_rule",
      call = call
    )
  }
  if (length(severity) == 0L) {
    return(invisible(NULL))
  }
  allowed <- c("error", "warning")
  cnd <- tryCatch(
    {
      rlang::arg_match(
        severity,
        values = allowed,
        multiple = TRUE,
        error_arg = "severity",
        error_call = call
      )
      NULL
    },
    rlang_error = identity
  )
  if (!is.null(cnd)) {
    bad <- setdiff(unique(severity), allowed)
    .measurement_abort(
      c(
        paste0(
          "Rule column {.field severity} contains invalid value{?s}: ",
          "{.val {bad}}."
        ),
        "i" = "Allowed values are {.val {allowed}}."
      ),
      class = "whep_error_bounds_rule",
      parent = cnd,
      call = call
    )
  }
}

.validate_bounds_intervals <- function(rules, call) {
  bad_lower <- is.nan(rules$lower) | is.infinite(rules$lower)
  if (any(bad_lower)) {
    cols <- rules$column[bad_lower]
    .measurement_abort(
      paste0(
        "Rule column {.field lower} must be finite or `NA` ",
        "(invalid for {.field {cols}})."
      ),
      class = "whep_error_bounds_rule",
      call = call
    )
  }
  bad_upper <- is.nan(rules$upper) | is.infinite(rules$upper)
  if (any(bad_upper)) {
    cols <- rules$column[bad_upper]
    .measurement_abort(
      paste0(
        "Rule column {.field upper} must be finite or `NA` ",
        "(invalid for {.field {cols}})."
      ),
      class = "whep_error_bounds_rule",
      call = call
    )
  }

  both <- !is.na(rules$lower) & !is.na(rules$upper)
  inverted <- both & (rules$lower > rules$upper)
  if (any(inverted)) {
    cols <- rules$column[inverted]
    .measurement_abort(
      paste0(
        "Rule {.field lower} exceeds {.field upper} for column{?s}: ",
        "{.field {cols}}."
      ),
      class = "whep_error_bounds_rule",
      call = call
    )
  }

  empty_point <- both &
    (rules$lower == rules$upper) &
    (!rules$lower_inclusive | !rules$upper_inclusive)
  if (any(empty_point)) {
    cols <- rules$column[empty_point]
    .measurement_abort(
      c(
        "Rule bounds define an empty interval for column{?s}: {.field {cols}}.",
        "i" = paste0(
          "When {.field lower} equals {.field upper}, both bounds must ",
          "be inclusive."
        )
      ),
      class = "whep_error_bounds_rule",
      call = call
    )
  }
}

.validate_bounds_columns <- function(data, columns, call) {
  missing_cols <- setdiff(columns, names(data))
  if (length(missing_cols) > 0L) {
    .measurement_abort(
      "{.arg data} is missing ruled column{?s}: {.field {missing_cols}}.",
      class = "whep_error_bounds_column",
      call = call
    )
  }

  non_numeric <- columns[
    !purrr::map_lgl(columns, .is_numeric_data_col, data = data)
  ]
  if (length(non_numeric) > 0L) {
    .measurement_abort(
      paste0(
        "Ruled column{?s} must be plain 1D numeric vectors: ",
        "{.field {non_numeric}}."
      ),
      class = "whep_error_bounds_column",
      call = call
    )
  }
}

.is_numeric_data_col <- function(col, data) {
  .is_plain_numeric_vec(data[[col]])
}

# --- Row-level bound evaluation ---

.check_one_bound_rule <- function(idx, rules, data) {
  rule <- as.list(vctrs::vec_slice(rules, idx))
  raw <- .subset2(data, rule$column)
  values <- if (is.double(raw) && is.null(attributes(raw))) {
    raw
  } else {
    as.double(raw)
  }

  has_na <- anyNA(values)
  if (has_na) {
    v_min <- suppressWarnings(min(values, na.rm = TRUE))
    v_max <- suppressWarnings(max(values, na.rm = TRUE))
  } else {
    v_min <- min(values)
    v_max <- max(values)
  }
  has_inf <- (v_min == -Inf) || (v_max == Inf)

  parts <- list()
  if (has_na && (!rule$allow_na || !rule$allow_nonfinite)) {
    nan_mask <- is.nan(values)
    if (!rule$allow_na) {
      parts[[length(parts) + 1L]] <- .bounds_make_diag(
        which(is.na(values) & !nan_mask),
        values,
        "missing_value",
        "value is missing (NA)",
        rule
      )
    }
    if (!rule$allow_nonfinite) {
      parts[[length(parts) + 1L]] <- .bounds_make_diag(
        which(nan_mask),
        values,
        "nan_value",
        "value is NaN",
        rule
      )
    }
  }
  if (has_inf && !rule$allow_nonfinite) {
    parts[[length(parts) + 1L]] <- .bounds_inf_rows(values, rule)
  }
  if (!is.na(rule$lower)) {
    parts[[length(parts) + 1L]] <- .bounds_limit_rows(
      values,
      rule,
      "lower",
      v_min,
      has_inf
    )
  }
  if (!is.na(rule$upper)) {
    parts[[length(parts) + 1L]] <- .bounds_limit_rows(
      values,
      rule,
      "upper",
      v_max,
      has_inf
    )
  }

  found <- .bounds_rbind_diags(parts)
  if (nrow(found) < 2L) {
    return(found)
  }
  vctrs::vec_slice(found, order(found$row))
}

.bounds_rbind_diags <- function(parts) {
  non_empty <- vapply(
    parts,
    function(x) !is.null(x) && nrow(x) > 0L,
    logical(1L)
  )
  parts <- parts[non_empty]
  if (length(parts) == 0L) {
    return(.bounds_diag_prototype())
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  dt <- data.table::rbindlist(parts)
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt))
}

.bounds_inf_rows <- function(values, rule) {
  rows <- which(is.infinite(values))
  if (length(rows) == 0L) {
    return(NULL)
  }
  inf_vals <- values[rows]
  details <- stringr::str_c(
    "value is non-finite (",
    ifelse(inf_vals > 0, "Inf", "-Inf"),
    ")"
  )
  .bounds_make_diag(rows, values, "nonfinite_value", details, rule)
}

.bounds_limit_rows <- function(values, rule, side, extreme, has_inf) {
  bound <- rule[[side]]
  inclusive <- rule[[stringr::str_c(side, "_inclusive")]]
  check_needed <- if (side == "lower") {
    if (inclusive) extreme < bound else extreme <= bound
  } else {
    if (inclusive) extreme > bound else extreme >= bound
  }
  if (!check_needed) {
    return(NULL)
  }
  mask_finite <- has_inf && !rule$allow_nonfinite
  flagged <- if (side == "lower") {
    if (inclusive) values < bound else values <= bound
  } else {
    if (inclusive) values > bound else values >= bound
  }
  if (mask_finite) {
    flagged <- is.finite(values) & flagged
  }
  rows <- which(flagged)
  if (length(rows) == 0L) {
    return(NULL)
  }
  rule_code <- if (side == "lower") "below_lower" else "above_upper"
  detail <- .bounds_limit_detail(bound, inclusive, side)
  .bounds_make_diag(rows, values, rule_code, detail, rule)
}

.bounds_limit_detail <- function(bound, inclusive, side) {
  op <- if (side == "lower") {
    if (inclusive) ">=" else ">"
  } else {
    if (inclusive) "<=" else "<"
  }
  phrase <- if (side == "lower") {
    if (inclusive) "below lower bound" else "violates strict lower bound"
  } else {
    if (inclusive) "above upper bound" else "violates strict upper bound"
  }
  stringr::str_c(
    "value ",
    phrase,
    " (",
    op,
    " ",
    format(bound, trim = TRUE, scientific = FALSE),
    ")"
  )
}

.bounds_make_diag <- function(rows, values, rule_code, detail, spec) {
  n <- length(rows)
  if (n == 0L) {
    return(NULL)
  }
  tibble::new_tibble(
    list(
      row = as.integer(rows),
      column = rep(spec$column, n),
      rule = rep(rule_code, n),
      value = values[rows],
      lower = rep(spec$lower, n),
      upper = rep(spec$upper, n),
      severity = rep(spec$severity, n),
      detail = if (length(detail) == 1L) rep(detail, n) else detail
    ),
    nrow = n
  )
}

#' Reconcile bilateral trade mirrors and world trade balances
#'
#' @description
#' Reconciles a polity-keyed bilateral trade table in two stages. First,
#' reporter exports (`X_ij`) and partner mirror imports converted to FOB basis
#' (`M_ji / cif_fob_ratio`) are merged per directed `(polity_code,
#' partner_polity_code)` pair using inverse-variance precision weighting
#' following Ten Cate (2014)
#' (\doi{10.1515/jbnst-2014-0106}, *Journal of Economics and Statistics*,
#' 234(1), 70-84), recovering single-sided reports onto both sides of the
#' bilateral pair and flagging severe mirror discrepancies
#' (`abs(mirror_z) > options$conflict_z`). Second, non-negativity and world
#' export-import balance per `(year, item_cbs_code)` (and `unit`, when present)
#' are reconciled with [reconcile_balance_block()]. Under `closure = "soft"`
#' (default), unbalanced unspecified-partner flows are adjusted softly by
#' variance and any remaining world discrepancy is recorded in
#' `reconcile_residual` plus an explicit `"reconcile_residual"` row. Under
#' `closure = "exact"`, exact zero world residual
#' (`sum(exports) == sum(imports)`) is enforced.
#'
#' @param data A data frame or tibble keyed on `year`, `item_cbs_code`,
#'   `polity_code`, `partner_polity_code`, `element` (`"export"` or
#'   `"import"`), and non-negative numeric `value`, plus optional `unit` and
#'   reliability columns referenced in `options`.
#' @param cif_fob_ratio Positive finite numeric scalar converting partner CIF
#'   imports to FOB basis (`M_ji / cif_fob_ratio`). Defaults to `1.0` (physical
#'   quantities without transit shrinkage).
#' @param closure Reconciliation closure policy for world trade balance per
#'   `(year, item_cbs_code)` block: `"soft"` (default) applies variance-weighted
#'   soft Stone-Byron closure and appends an explicit `"reconcile_residual"` row
#'   whenever `abs(discrepancy) > options$residual_tol`; `"exact"` enforces
#'   exact zero world trade residual (`sum(exports) == sum(imports)`).
#' @param include_uncertainty Logical scalar. If `FALSE` (default), returns the
#'   lean reconciled schema. If `TRUE`, appends `value_sd_log`, `value_lower`,
#'   `value_upper`, `mirror_z`, `export_reported`, `import_reported_fob`, and
#'   `bound_active`.
#' @param options Named list of optional settings:
#'   - `sd_col`: Optional column name in `data` supplying per-row observation
#'     SDs (log-scale relative SD when `scale = "log"`, linear SD when
#'     `scale = "linear"`). Default `NULL`.
#'   - `flag_col`: Optional column name in `data` supplying observation flags
#'     mapped via `reliability`. When both `sd_col` and `flag_col` are `NULL`,
#'     auto-detects `"fao_flag"` then `"flag"` if present in `data`. Default
#'     `NULL`.
#'   - `reliability`: Data frame with columns `flag` and `obs_sd_log`. Defaults
#'     to [default_flag_reliability()].
#'   - `scale`: Mirror merge scale, `"log"` (default) or `"linear"`.
#'   - `conflict_z`: Positive numeric z-score threshold flagging mirror
#'     conflicts (`abs(mirror_z) > conflict_z`). Default `3`.
#'   - `default_sd`: Positive numeric fallback relative observation SD for
#'     unflagged or unmapped rows. Default `0.20`.
#'   - `discrepancy_rel_sd`: Positive numeric relative SD of the world
#'     statistical discrepancy under `closure = "soft"`. Default `0.05`.
#'   - `sd_floor`: Non-negative numeric minimum linear SD floor passed to
#'     [reconcile_balance_block()]. Default `1e-3`.
#'   - `level`: Interval coverage probability in `(0, 1)` used when
#'     `include_uncertainty = TRUE`. Default `0.90`.
#'   - `residual_tol`: Non-negative numeric threshold above which an explicit
#'     `"reconcile_residual"` row is appended under `closure = "soft"`.
#'     Default `1e-9`.
#'   - `unspecified_partners`: Character vector of `partner_polity_code` labels
#'     treated as unallocated (not mirror-paired). `NA` and `""` are always
#'     treated as unallocated. Default
#'     `c("UNSPECIFIED", "WORLD", "TOTAL", "UNALLOCATED")`.
#'
#' @return A tibble with columns `year`, `item_cbs_code`, `unit` (if present in
#'   `data`), `polity_code`, `partner_polity_code`, `element`, `value`,
#'   `mirror_status`, `mirror_conflict`, `reconcile_residual`, and
#'   `method_trade_reconcile`, plus uncertainty and mirror-audit columns when
#'   `include_uncertainty = TRUE`.
#'
#' @export
#'
#' @examples
#' trade <- tibble::tribble(
#'   ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
#'   ~element, ~value, ~fao_flag,
#'   2020L, 2511L, "ESP-1978-2025", "FRA-1958-2025", "export", 100, "A",
#'   2020L, 2511L, "FRA-1958-2025", "ESP-1978-2025", "import", 120, "E",
#'   2020L, 2511L, "ESP-1978-2025", "UNSPECIFIED",   "export",  80, "A",
#'   2020L, 2511L, "DEU-1990-2025", "UNSPECIFIED",   "import",  50, "E"
#' )
#' reconcile_trade_matrix(trade, closure = "soft")
#' reconcile_trade_matrix(trade, closure = "exact")
reconcile_trade_matrix <- function(
  data,
  cif_fob_ratio = 1.0,
  closure = c("soft", "exact"),
  include_uncertainty = FALSE,
  options = list()
) {
  closure <- rlang::arg_match(closure)
  .rt_validate_scalars(cif_fob_ratio, include_uncertainty)
  opts <- .rt_parse_options(options)
  .rt_validate_data(data, opts)

  has_unit <- rlang::has_name(data, "unit")
  block_keys <- if (has_unit) {
    c("year", "item_cbs_code", "unit")
  } else {
    c("year", "item_cbs_code")
  }

  if (nrow(data) == 0L) {
    return(.rt_empty_output(has_unit, include_uncertainty))
  }

  prep <- .rt_prepare_input(data, opts, has_unit)
  is_unspec <- .rt_is_unspecified(
    prep$partner_polity_code,
    opts$unspecified_partners
  )

  bilat_in <- prep[!is_unspec, , drop = FALSE]
  unspec_in <- prep[is_unspec, , drop = FALSE]

  merged_pairs <- .rt_merge_bilateral_pairs(
    bilat_in,
    has_unit = has_unit,
    cif_fob_ratio = cif_fob_ratio,
    opts = opts
  )
  bilat_rows <- .rt_expand_bilateral_rows(merged_pairs, block_keys)
  unalloc_rows <- .rt_prepare_unallocated_rows(
    unspec_in,
    block_keys = block_keys,
    cif_fob_ratio = cif_fob_ratio,
    opts = opts
  )

  out <- .rt_reconcile_world_blocks(
    bilat_rows = bilat_rows,
    unalloc_rows = unalloc_rows,
    block_keys = block_keys,
    closure = closure,
    opts = opts
  )

  .rt_format_output(
    out = out,
    block_keys = block_keys,
    closure = closure,
    include_uncertainty = include_uncertainty
  )
}

.rt_validate_scalars <- function(cif_fob_ratio, include_uncertainty) {
  if (
    !is.numeric(cif_fob_ratio) ||
      length(cif_fob_ratio) != 1L ||
      !is.finite(cif_fob_ratio) ||
      cif_fob_ratio <= 0
  ) {
    cli::cli_abort(
      "{.arg cif_fob_ratio} must be a single positive finite number."
    )
  }
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort("{.arg include_uncertainty} must be `TRUE` or `FALSE`.")
  }
  invisible(TRUE)
}

.rt_parse_options <- function(options) {
  defaults <- list(
    sd_col = NULL,
    flag_col = NULL,
    reliability = NULL,
    scale = "log",
    conflict_z = 3,
    default_sd = 0.20,
    discrepancy_rel_sd = 0.05,
    sd_floor = 1e-3,
    level = 0.90,
    residual_tol = 1e-9,
    unspecified_partners = c("UNSPECIFIED", "WORLD", "TOTAL", "UNALLOCATED")
  )
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort("All entries in {.arg options} must be named.")
    }
    unknown <- setdiff(nms, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "{cli::qty(unknown)}Unknown option{?s} in {.arg options}: {.val {unknown}}."
      )
    }
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }

  scale <- defaults$scale
  defaults$scale <- rlang::arg_match(scale, c("log", "linear"))
  .rt_check_pos_scalar(defaults$conflict_z, "options$conflict_z")
  .rt_check_pos_scalar(defaults$default_sd, "options$default_sd")
  .rt_check_pos_scalar(
    defaults$discrepancy_rel_sd,
    "options$discrepancy_rel_sd"
  )
  .rt_check_nonneg_scalar(defaults$sd_floor, "options$sd_floor")
  .rt_check_nonneg_scalar(defaults$residual_tol, "options$residual_tol")

  lvl <- defaults$level
  if (
    !is.numeric(lvl) ||
      length(lvl) != 1L ||
      !is.finite(lvl) ||
      lvl <= 0 ||
      lvl >= 1
  ) {
    cli::cli_abort(
      "{.arg options$level} must be a single finite number in `(0, 1)`."
    )
  }
  defaults$level <- as.numeric(lvl)

  if (!is.null(defaults$reliability)) {
    rel <- defaults$reliability
    if (!is.data.frame(rel) || !all(c("flag", "obs_sd_log") %in% names(rel))) {
      cli::cli_abort(
        paste0(
          "{.arg options$reliability} must be a data frame with ",
          "{.field flag} and {.field obs_sd_log}."
        )
      )
    }
  }

  unspec <- defaults$unspecified_partners
  if (!is.null(unspec) && (!is.character(unspec) || any(is.na(unspec)))) {
    cli::cli_abort(
      "{.arg options$unspecified_partners} must be a character vector without NAs."
    )
  }
  defaults$unspecified_partners <- if (is.null(unspec)) {
    character(0)
  } else {
    unspec
  }
  defaults
}

.rt_check_pos_scalar <- function(val, arg_name) {
  if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val <= 0) {
    cli::cli_abort("{.arg {arg_name}} must be a single positive finite number.")
  }
  invisible(TRUE)
}

.rt_check_nonneg_scalar <- function(val, arg_name) {
  if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val < 0) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a single non-negative finite number."
    )
  }
  invisible(TRUE)
}

.rt_validate_data <- function(data, opts) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame or tibble.")
  }
  required <- c(
    "year",
    "item_cbs_code",
    "polity_code",
    "partner_polity_code",
    "element",
    "value"
  )
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L) {
    bullets <- c(
      "Column{?s} {.field {missing_cols}} not found in {.arg data}."
    )
    if (
      any(c("polity_code", "partner_polity_code") %in% missing_cols) &&
        any(c("area_code", "area_code_partner") %in% names(data))
    ) {
      bullets <- c(
        bullets,
        "i" = paste0(
          "Bilateral trade reconciliation keys on {.field polity_code} and ",
          "{.field partner_polity_code} rather than legacy area codes."
        )
      )
    }
    cli::cli_abort(bullets)
  }

  if (!is.null(opts$sd_col)) {
    if (!rlang::is_string(opts$sd_col) || !rlang::has_name(data, opts$sd_col)) {
      cli::cli_abort(
        "{.arg options$sd_col} must name a column in {.arg data}."
      )
    }
  }
  if (!is.null(opts$flag_col)) {
    if (
      !rlang::is_string(opts$flag_col) || !rlang::has_name(data, opts$flag_col)
    ) {
      cli::cli_abort(
        "{.arg options$flag_col} must name a column in {.arg data}."
      )
    }
  }
  invisible(TRUE)
}

.rt_prepare_input <- function(data, opts, has_unit) {
  yr <- data[["year"]]
  if (!is.numeric(yr) || any(!is.finite(yr) | yr != floor(yr))) {
    cli::cli_abort("Column {.field year} must contain finite integer years.")
  }
  item <- data[["item_cbs_code"]]
  if (!is.numeric(item) || any(!is.finite(item) | item != floor(item))) {
    cli::cli_abort(
      "Column {.field item_cbs_code} must contain finite integer codes."
    )
  }
  pol <- as.character(data[["polity_code"]])
  if (any(is.na(pol) | !nzchar(trimws(pol)))) {
    cli::cli_abort(
      "Column {.field polity_code} must not contain missing or empty values."
    )
  }
  partner <- as.character(data[["partner_polity_code"]])
  elem <- tolower(trimws(as.character(data[["element"]])))
  bad_elem <- is.na(elem) | !elem %in% c("export", "import")
  if (any(bad_elem)) {
    bad_vals <- unique(as.character(data[["element"]][bad_elem]))
    if (length(bad_vals) > 0L) {
      cli::cli_abort(
        c(
          "Column {.field element} must contain only {.val export} or {.val import}.",
          "x" = "{cli::qty(bad_vals)}Invalid value{?s}: {.val {bad_vals}}."
        )
      )
    }
  }
  val <- data[["value"]]
  if (!is.numeric(val) || any(is.infinite(val))) {
    cli::cli_abort("Column {.field value} must be finite numeric (or NA).")
  }
  if (any(is.finite(val) & val < 0)) {
    cli::cli_abort("Column {.field value} must be non-negative.")
  }

  unit_vec <- NULL
  if (has_unit) {
    unit_vec <- as.character(data[["unit"]])
    if (any(is.na(unit_vec) | !nzchar(trimws(unit_vec)))) {
      cli::cli_abort(
        "Column {.field unit} must not contain missing or empty values."
      )
    }
  }

  sd_info <- .rt_resolve_sd(data, opts)

  prep <- tibble::tibble(
    year = as.integer(yr),
    item_cbs_code = as.integer(item),
    polity_code = trimws(pol),
    partner_polity_code = ifelse(
      is.na(partner),
      NA_character_,
      trimws(partner)
    ),
    element = elem,
    value = as.numeric(val),
    obs_sd = sd_info$obs_sd,
    sd_is_linear = sd_info$sd_is_linear
  )
  if (has_unit) {
    prep$unit <- trimws(unit_vec)
  }

  key_cols <- if (has_unit) {
    c(
      "year",
      "item_cbs_code",
      "unit",
      "polity_code",
      "partner_polity_code",
      "element"
    )
  } else {
    c(
      "year",
      "item_cbs_code",
      "polity_code",
      "partner_polity_code",
      "element"
    )
  }
  dup_n <- sum(duplicated(prep[, key_cols, drop = FALSE]))
  if (dup_n > 0L) {
    cli::cli_abort(
      paste0(
        "{.arg data} contains {dup_n} duplicate reporter-partner-element ",
        "row{?s} on ({.field {key_cols}})."
      )
    )
  }
  prep
}

.rt_resolve_sd <- function(data, opts) {
  n <- nrow(data)
  if (!is.null(opts$sd_col)) {
    sd_vals <- data[[opts$sd_col]]
    if (!is.numeric(sd_vals)) {
      cli::cli_abort("Column {.field {opts$sd_col}} must be numeric.")
    }
    sd_vals <- as.numeric(sd_vals)
    bad <- !is.na(sd_vals) & (!is.finite(sd_vals) | sd_vals <= 0)
    if (any(bad)) {
      cli::cli_abort(
        "Non-missing values in {.field {opts$sd_col}} must be positive finite."
      )
    }
    is_lin <- opts$scale == "linear"
    if (is_lin) {
      val_num <- as.numeric(data[["value"]])
      fallback <- pmax(
        ifelse(
          is.finite(val_num),
          abs(val_num) * opts$default_sd,
          opts$sd_floor
        ),
        opts$sd_floor
      )
      sd_vals[is.na(sd_vals)] <- fallback[is.na(sd_vals)]
    } else {
      sd_vals[is.na(sd_vals)] <- opts$default_sd
    }
    return(list(obs_sd = sd_vals, sd_is_linear = is_lin))
  }

  flag_col <- opts$flag_col
  if (is.null(flag_col)) {
    if (rlang::has_name(data, "fao_flag")) {
      flag_col <- "fao_flag"
    } else if (rlang::has_name(data, "flag")) {
      flag_col <- "flag"
    }
  }

  if (!is.null(flag_col)) {
    rel <- if (is.null(opts$reliability)) {
      default_flag_reliability()
    } else {
      opts$reliability
    }
    flags <- as.character(data[[flag_col]])
    hit <- match(flags, as.character(rel$flag))
    sd_vals <- as.numeric(rel$obs_sd_log[hit])
    sd_vals[!is.finite(sd_vals) | sd_vals <= 0] <- opts$default_sd
    return(list(obs_sd = sd_vals, sd_is_linear = FALSE))
  }

  list(obs_sd = rep(opts$default_sd, n), sd_is_linear = FALSE)
}

.rt_is_unspecified <- function(partner, unspecified_partners) {
  is.na(partner) | !nzchar(partner) | partner %in% unspecified_partners
}

.rt_merge_bilateral_pairs <- function(bilat, has_unit, cif_fob_ratio, opts) {
  if (nrow(bilat) == 0L) {
    return(.rt_empty_merged_pairs(has_unit))
  }

  keep_cols <- if (has_unit) {
    c("year", "item_cbs_code", "unit", "polity_code", "partner_polity_code")
  } else {
    c("year", "item_cbs_code", "polity_code", "partner_polity_code")
  }

  is_exp <- bilat$element == "export"
  exp_sub <- bilat[is_exp, , drop = FALSE]
  exp_df <- exp_sub[, keep_cols, drop = FALSE]
  exp_df$export_val <- exp_sub$value
  exp_df$export_sd <- exp_sub$obs_sd
  exp_df$export_lin <- exp_sub$sd_is_linear

  imp_sub <- bilat[!is_exp, , drop = FALSE]
  imp_df <- imp_sub[, keep_cols, drop = FALSE]
  imp_df$polity_code <- imp_sub$partner_polity_code
  imp_df$partner_polity_code <- imp_sub$polity_code
  imp_df$import_fob <- imp_sub$value / cif_fob_ratio
  imp_df$import_sd <- ifelse(
    imp_sub$sd_is_linear,
    imp_sub$obs_sd / cif_fob_ratio,
    imp_sub$obs_sd
  )
  imp_df$import_lin <- imp_sub$sd_is_linear

  joined <- if (has_unit) {
    dplyr::full_join(
      exp_df,
      imp_df,
      by = c(
        "year",
        "item_cbs_code",
        "unit",
        "polity_code",
        "partner_polity_code"
      )
    )
  } else {
    dplyr::full_join(
      exp_df,
      imp_df,
      by = c("year", "item_cbs_code", "polity_code", "partner_polity_code")
    )
  }

  n <- nrow(joined)
  merged <- lapply(
    seq_len(n),
    .rt_merge_one_pair,
    x = joined$export_val,
    m = joined$import_fob,
    sx = joined$export_sd,
    sm = joined$import_sd,
    lx = joined$export_lin,
    lm = joined$import_lin,
    opts = opts
  )

  joined$value <- vapply(merged, .rt_field_num, double(1L), name = "value")
  joined$value_sd_log <- vapply(
    merged,
    .rt_field_num,
    double(1L),
    name = "sd_log"
  )
  joined$value_lower <- vapply(
    merged,
    .rt_field_num,
    double(1L),
    name = "lower"
  )
  joined$value_upper <- vapply(
    merged,
    .rt_field_num,
    double(1L),
    name = "upper"
  )
  joined$mirror_z <- vapply(merged, .rt_field_num, double(1L), name = "z")
  joined$mirror_conflict <- vapply(
    merged,
    .rt_field_lgl,
    logical(1L),
    name = "conflict"
  )
  joined$mirror_status <- vapply(
    merged,
    .rt_field_chr,
    character(1L),
    name = "status"
  )
  joined$export_reported <- joined$export_val
  joined$import_reported_fob <- joined$import_fob
  joined
}

.rt_merge_one_pair <- function(i, x, m, sx, sm, lx, lm, opts) {
  xv <- x[[i]]
  mv <- m[[i]]
  has_x <- is.finite(xv)
  has_m <- is.finite(mv)
  z_crit <- stats::qnorm(0.5 + opts$level / 2)

  if (!has_x && !has_m) {
    return(list(
      value = NA_real_,
      sd_log = NA_real_,
      lower = NA_real_,
      upper = NA_real_,
      z = NA_real_,
      conflict = FALSE,
      status = "missing"
    ))
  }

  if (has_x && !has_m) {
    return(.rt_single_pair_stats(
      val = xv,
      sd_val = sx[[i]],
      is_lin = isTRUE(lx[[i]]),
      status = "export_only",
      z_crit = z_crit,
      opts = opts
    ))
  }

  if (!has_x && has_m) {
    return(.rt_single_pair_stats(
      val = mv,
      sd_val = sm[[i]],
      is_lin = isTRUE(lm[[i]]),
      status = "import_only",
      z_crit = z_crit,
      opts = opts
    ))
  }

  if (opts$scale == "log") {
    .rt_combine_pair_log(xv, mv, sx[[i]], sm[[i]], z_crit, opts)
  } else {
    .rt_combine_pair_linear(
      xv,
      mv,
      sx[[i]],
      sm[[i]],
      isTRUE(lx[[i]]),
      isTRUE(lm[[i]]),
      z_crit,
      opts
    )
  }
}

.rt_single_pair_stats <- function(val, sd_val, is_lin, status, z_crit, opts) {
  if (val == 0) {
    return(list(
      value = 0,
      sd_log = 0,
      lower = 0,
      upper = 0,
      z = NA_real_,
      conflict = FALSE,
      status = status
    ))
  }
  if (opts$scale == "log") {
    return(list(
      value = val,
      sd_log = sd_val,
      lower = exp(log(val) - z_crit * sd_val),
      upper = exp(log(val) + z_crit * sd_val),
      z = NA_real_,
      conflict = FALSE,
      status = status
    ))
  }
  sd_lin <- if (is_lin) sd_val else max(val * sd_val, opts$sd_floor)
  list(
    value = val,
    sd_log = sd_lin / val,
    lower = max(0, val - z_crit * sd_lin),
    upper = val + z_crit * sd_lin,
    z = NA_real_,
    conflict = FALSE,
    status = status
  )
}

.rt_combine_pair_log <- function(xv, mv, sx, sm, z_crit, opts) {
  if (xv == 0 && mv == 0) {
    return(list(
      value = 0,
      sd_log = 0,
      lower = 0,
      upper = 0,
      z = 0,
      conflict = FALSE,
      status = "both"
    ))
  }

  if (xv > 0 && mv > 0) {
    wx <- 1 / (sx^2)
    wm <- 1 / (sm^2)
    w_sum <- wx + wm
    mu <- (wx * log(xv) + wm * log(mv)) / w_sum
    sd_post <- 1 / sqrt(w_sum)
    z_val <- (log(xv) - log(mv)) / sqrt(sx^2 + sm^2)
    return(list(
      value = exp(mu),
      sd_log = sd_post,
      lower = exp(mu - z_crit * sd_post),
      upper = exp(mu + z_crit * sd_post),
      z = z_val,
      conflict = abs(z_val) > opts$conflict_z,
      status = "both"
    ))
  }

  pos_scale <- max(xv, mv)
  sx_lin <- max(pos_scale * sx, 1e-6)
  sm_lin <- max(pos_scale * sm, 1e-6)
  .rt_combine_linear_core(xv, mv, sx_lin, sm_lin, z_crit, opts)
}

.rt_combine_pair_linear <- function(xv, mv, sx, sm, lx, lm, z_crit, opts) {
  if (xv == 0 && mv == 0) {
    return(list(
      value = 0,
      sd_log = 0,
      lower = 0,
      upper = 0,
      z = 0,
      conflict = FALSE,
      status = "both"
    ))
  }
  scale_ref <- 0.5 * (xv + mv)
  sx_lin <- if (lx) {
    sx
  } else {
    max(scale_ref * sx, opts$sd_floor, 1e-6)
  }
  sm_lin <- if (lm) {
    sm
  } else {
    max(scale_ref * sm, opts$sd_floor, 1e-6)
  }
  .rt_combine_linear_core(xv, mv, sx_lin, sm_lin, z_crit, opts)
}

.rt_combine_linear_core <- function(xv, mv, sx_lin, sm_lin, z_crit, opts) {
  wx <- 1 / (sx_lin^2)
  wm <- 1 / (sm_lin^2)
  w_sum <- wx + wm
  val <- (wx * xv + wm * mv) / w_sum
  sd_post <- 1 / sqrt(w_sum)
  z_val <- (xv - mv) / sqrt(sx_lin^2 + sm_lin^2)
  list(
    value = val,
    sd_log = if (val > 0) sd_post / val else 0,
    lower = max(0, val - z_crit * sd_post),
    upper = val + z_crit * sd_post,
    z = z_val,
    conflict = abs(z_val) > opts$conflict_z,
    status = "both"
  )
}

.rt_expand_bilateral_rows <- function(merged, block_keys) {
  if (nrow(merged) == 0L) {
    return(.rt_empty_work_rows(block_keys))
  }

  base_cols <- c(
    block_keys,
    "polity_code",
    "partner_polity_code",
    "value",
    "mirror_status",
    "mirror_conflict",
    "value_sd_log",
    "value_lower",
    "value_upper",
    "mirror_z",
    "export_reported",
    "import_reported_fob"
  )

  exp_rows <- merged[, base_cols, drop = FALSE]
  exp_rows$element <- "export"
  exp_rows$sd_lin <- NA_real_
  exp_rows$bound_active <- FALSE
  exp_rows$reconcile_residual <- 0

  imp_rows <- merged[, base_cols, drop = FALSE]
  imp_rows$polity_code <- merged$partner_polity_code
  imp_rows$partner_polity_code <- merged$polity_code
  imp_rows$element <- "import"
  imp_rows$sd_lin <- NA_real_
  imp_rows$bound_active <- FALSE
  imp_rows$reconcile_residual <- 0

  dplyr::bind_rows(exp_rows, imp_rows)
}

.rt_prepare_unallocated_rows <- function(
  unspec,
  block_keys,
  cif_fob_ratio,
  opts
) {
  if (nrow(unspec) == 0L) {
    return(.rt_empty_work_rows(block_keys))
  }

  is_imp <- unspec$element == "import"
  val_fob <- ifelse(is_imp, unspec$value / cif_fob_ratio, unspec$value)
  sd_lin <- ifelse(
    unspec$sd_is_linear,
    ifelse(is_imp, unspec$obs_sd / cif_fob_ratio, unspec$obs_sd),
    pmax(abs(val_fob) * unspec$obs_sd, opts$sd_floor)
  )
  sd_log <- ifelse(
    is.finite(val_fob) & val_fob > 0,
    ifelse(unspec$sd_is_linear, sd_lin / val_fob, unspec$obs_sd),
    ifelse(is.finite(val_fob), 0, NA_real_)
  )
  z_crit <- stats::qnorm(0.5 + opts$level / 2)
  lower <- ifelse(
    is.finite(val_fob),
    pmax(0, val_fob - z_crit * sd_lin),
    NA_real_
  )
  upper <- ifelse(is.finite(val_fob), val_fob + z_crit * sd_lin, NA_real_)

  out <- unspec[, block_keys, drop = FALSE]
  out$polity_code <- unspec$polity_code
  out$partner_polity_code <- unspec$partner_polity_code
  out$element <- unspec$element
  out$value <- val_fob
  out$mirror_status <- ifelse(is.finite(val_fob), "unallocated", "missing")
  out$mirror_conflict <- FALSE
  out$value_sd_log <- sd_log
  out$value_lower <- lower
  out$value_upper <- upper
  out$mirror_z <- NA_real_
  out$export_reported <- ifelse(!is_imp, unspec$value, NA_real_)
  out$import_reported_fob <- ifelse(is_imp, val_fob, NA_real_)
  out$sd_lin <- sd_lin
  out$bound_active <- FALSE
  out$reconcile_residual <- 0
  out
}

.rt_reconcile_world_blocks <- function(
  bilat_rows,
  unalloc_rows,
  block_keys,
  closure,
  opts
) {
  b_key <- .rt_block_key_str(bilat_rows, block_keys)
  u_key <- .rt_block_key_str(unalloc_rows, block_keys)
  all_keys <- unique(c(b_key, u_key))
  if (length(all_keys) == 0L) {
    return(.rt_empty_work_rows(block_keys))
  }

  b_split <- if (nrow(bilat_rows) > 0L) {
    split(bilat_rows, b_key)
  } else {
    list()
  }
  u_split <- if (nrow(unalloc_rows) > 0L) {
    split(unalloc_rows, u_key)
  } else {
    list()
  }

  empty_w <- .rt_empty_work_rows(block_keys)
  blocks <- lapply(
    all_keys,
    .rt_reconcile_one_block,
    b_split = b_split,
    u_split = u_split,
    empty_w = empty_w,
    block_keys = block_keys,
    closure = closure,
    opts = opts
  )
  dplyr::bind_rows(blocks)
}

.rt_reconcile_one_block <- function(
  key,
  b_split,
  u_split,
  empty_w,
  block_keys,
  closure,
  opts
) {
  b_rows <- if (key %in% names(b_split)) b_split[[key]] else empty_w
  u_rows <- if (key %in% names(u_split)) u_split[[key]] else empty_w

  if (nrow(u_rows) == 0L || !any(is.finite(u_rows$value))) {
    b_rows$reconcile_residual <- rep(0, nrow(b_rows))
    u_rows$reconcile_residual <- rep(0, nrow(u_rows))
    return(dplyr::bind_rows(b_rows, u_rows))
  }

  fin <- is.finite(u_rows$value)
  x0 <- u_rows$value[fin]
  sd_lin <- u_rows$sd_lin[fin]
  g <- ifelse(u_rows$element[fin] == "export", 1, -1)

  b_exp <- sum(b_rows$value[b_rows$element == "export"], na.rm = TRUE)
  u_exp <- sum(x0[g > 0])
  u_imp <- sum(x0[g < 0])
  world_scale <- max(
    0.5 * ((b_exp + u_exp) + (b_exp + u_imp)),
    opts$sd_floor,
    1e-6
  )

  disc_sd <- if (closure == "soft") {
    opts$discrepancy_rel_sd * world_scale
  } else {
    NULL
  }

  fit <- reconcile_balance_block(
    x0 = x0,
    sd = sd_lin,
    g = g,
    rhs = 0,
    options = list(
      lower = 0,
      upper = Inf,
      discrepancy_sd = disc_sd
    )
  )

  if (!isTRUE(fit$feasible)) {
    cli::cli_warn(
      "World trade balance block {.val {key}} was infeasible under exact bounds."
    )
  }

  val_post <- fit$elements$value
  sd_post <- fit$elements$sd_post
  z_crit <- stats::qnorm(0.5 + opts$level / 2)

  u_rows$value[fin] <- val_post
  u_rows$bound_active[fin] <- fit$elements$bound_active
  u_rows$value_sd_log[fin] <- ifelse(val_post > 0, sd_post / val_post, 0)
  u_rows$value_lower[fin] <- pmax(0, val_post - z_crit * sd_post)
  u_rows$value_upper[fin] <- val_post + z_crit * sd_post

  disc <- if (isTRUE(fit$feasible)) fit$discrepancy else fit$residual
  b_rows$reconcile_residual <- rep(disc, nrow(b_rows))
  u_rows$reconcile_residual <- rep(disc, nrow(u_rows))

  if (closure == "soft" && abs(disc) > opts$residual_tol) {
    meta_src <- if (nrow(u_rows) > 0L) {
      u_rows[1L, , drop = FALSE]
    } else {
      b_rows[1L, , drop = FALSE]
    }
    res_row <- meta_src[, block_keys, drop = FALSE]
    res_row$polity_code <- "WORLD_RESIDUAL"
    res_row$partner_polity_code <- NA_character_
    res_row$element <- "reconcile_residual"
    res_row$value <- disc
    res_row$mirror_status <- "world_residual"
    res_row$mirror_conflict <- FALSE
    res_row$reconcile_residual <- disc
    res_row$value_sd_log <- NA_real_
    res_row$value_lower <- NA_real_
    res_row$value_upper <- NA_real_
    res_row$mirror_z <- NA_real_
    res_row$export_reported <- NA_real_
    res_row$import_reported_fob <- NA_real_
    res_row$sd_lin <- NA_real_
    res_row$bound_active <- FALSE
    return(dplyr::bind_rows(b_rows, u_rows, res_row))
  }

  dplyr::bind_rows(b_rows, u_rows)
}

.rt_block_key_str <- function(df, block_keys) {
  if (nrow(df) == 0L) {
    return(character(0))
  }
  do.call(paste, c(df[, block_keys, drop = FALSE], list(sep = "\r")))
}

.rt_format_output <- function(out, block_keys, closure, include_uncertainty) {
  out$method_trade_reconcile <- rep(
    paste0("ten_cate_stone_byron_", closure),
    nrow(out)
  )

  core_cols <- c(
    block_keys,
    "polity_code",
    "partner_polity_code",
    "element",
    "value",
    "mirror_status",
    "mirror_conflict",
    "reconcile_residual",
    "method_trade_reconcile"
  )
  unc_cols <- c(
    "value_sd_log",
    "value_lower",
    "value_upper",
    "mirror_z",
    "export_reported",
    "import_reported_fob",
    "bound_active"
  )
  keep <- if (include_uncertainty) c(core_cols, unc_cols) else core_cols
  sort_cols <- c(
    block_keys,
    "element",
    "polity_code",
    "partner_polity_code"
  )

  out[, keep, drop = FALSE] |>
    dplyr::arrange(dplyr::across(dplyr::all_of(sort_cols))) |>
    tibble::as_tibble()
}

.rt_empty_merged_pairs <- function(has_unit) {
  out <- tibble::tibble(
    year = integer(0),
    item_cbs_code = integer(0),
    polity_code = character(0),
    partner_polity_code = character(0),
    value = numeric(0),
    value_sd_log = numeric(0),
    value_lower = numeric(0),
    value_upper = numeric(0),
    mirror_z = numeric(0),
    mirror_conflict = logical(0),
    mirror_status = character(0),
    export_reported = numeric(0),
    import_reported_fob = numeric(0)
  )
  if (has_unit) {
    out$unit <- character(0)
  }
  out
}

.rt_empty_work_rows <- function(block_keys) {
  out <- tibble::tibble(
    year = integer(0),
    item_cbs_code = integer(0)
  )
  if ("unit" %in% block_keys) {
    out$unit <- character(0)
  }
  out$polity_code <- character(0)
  out$partner_polity_code <- character(0)
  out$element <- character(0)
  out$value <- numeric(0)
  out$mirror_status <- character(0)
  out$mirror_conflict <- logical(0)
  out$reconcile_residual <- numeric(0)
  out$value_sd_log <- numeric(0)
  out$value_lower <- numeric(0)
  out$value_upper <- numeric(0)
  out$mirror_z <- numeric(0)
  out$export_reported <- numeric(0)
  out$import_reported_fob <- numeric(0)
  out$sd_lin <- numeric(0)
  out$bound_active <- logical(0)
  out
}

.rt_empty_output <- function(has_unit, include_uncertainty) {
  out <- tibble::tibble(
    year = integer(0),
    item_cbs_code = integer(0)
  )
  if (has_unit) {
    out$unit <- character(0)
  }
  out$polity_code <- character(0)
  out$partner_polity_code <- character(0)
  out$element <- character(0)
  out$value <- numeric(0)
  out$mirror_status <- character(0)
  out$mirror_conflict <- logical(0)
  out$reconcile_residual <- numeric(0)
  out$method_trade_reconcile <- character(0)
  if (include_uncertainty) {
    out$value_sd_log <- numeric(0)
    out$value_lower <- numeric(0)
    out$value_upper <- numeric(0)
    out$mirror_z <- numeric(0)
    out$export_reported <- numeric(0)
    out$import_reported_fob <- numeric(0)
    out$bound_active <- logical(0)
  }
  out
}

.rt_field_num <- function(x, name) {
  as.numeric(x[[name]])
}

.rt_field_lgl <- function(x, name) {
  isTRUE(x[[name]])
}

.rt_field_chr <- function(x, name) {
  as.character(x[[name]])
}

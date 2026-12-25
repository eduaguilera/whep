# Retain the raw account observations (stock change, losses, residuals and
# tourist use), plus the publisher's domestic-supply comparator, before item
# rebasing, unit conversion, sign normalisation,
# aggregation or reconciliation: the source's own code, unit, value, flag,
# pin version and dated reporting polity. These records describe a source, not
# validated physical truth: FAOSTAT flag I, for example, denotes an
# agency-imputed observation.
.cbs_input_account_records <- function(dt, pin_alias) {
  elements <- c(
    "Stock Variation",
    "Losses",
    "Residuals",
    "Tourist consumption",
    "Domestic supply quantity"
  )
  src <- if (data.table::is.data.table(dt)) {
    dt
  } else {
    data.table::setDT(as.list(dt))
  }
  sub <- src[element %in% elements]
  has_area <- "area_code" %in% names(src)
  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      year = src$year[0L],
      source_area_code = if (has_area) src$area_code[0L] else integer(),
      source_item_code = src$item_cbs_code[0L],
      source_element = character(),
      source_unit = character(),
      source_value = src$value[0L],
      fao_flag = character(),
      reporting_polity_code = character(),
      source_alias = character(),
      source_stock_convention = character(),
      source_version = character()
    ))
  }
  geo_keep <- intersect(
    c("area_code", "polity_code", "reporting_polity_code"),
    names(sub)
  )
  keep <- c("year", geo_keep, "item_cbs_code", "element", "unit", "value")
  has_flag <- "fao_flag" %in% names(sub)
  if (has_flag) {
    keep <- c(keep, "fao_flag")
  }
  sub <- sub[, keep, with = FALSE]
  if (!has_flag) {
    sub[, fao_flag := NA_character_]
  }
  if ("polity_code" %in% names(sub) && !all(is.na(sub$polity_code))) {
    sub <- data.table::as.data.table(.ensure_polity_key(sub))
  } else if (has_area) {
    sub <- .add_polity_columns_dt(
      sub,
      include_unmapped = TRUE,
      backcast_anchor = 1850L
    )
  } else {
    sub <- data.table::as.data.table(.ensure_polity_key(sub))
  }
  src_area <- if (has_area) sub$area_code else rep(NA_integer_, nrow(sub))
  versions <- whep::whep_inputs
  v_idx <- match(pin_alias, versions$alias)
  src_ver <- if (is.na(v_idx)) {
    NA_character_
  } else {
    as.character(versions$version[v_idx])
  }
  stock_conv <- .fao_stock_convention(pin_alias)
  n_rows <- nrow(sub)
  out_dt <- data.table::setDT(list(
    year = sub$year,
    source_area_code = src_area,
    source_item_code = sub$item_cbs_code,
    source_element = sub$element,
    source_unit = as.character(sub$unit),
    source_value = sub$value,
    fao_flag = as.character(sub$fao_flag),
    reporting_polity_code = sub$polity_code,
    source_alias = rep(pin_alias, n_rows),
    source_stock_convention = data.table::fifelse(
      sub$element == "Stock Variation",
      stock_conv,
      NA_character_
    ),
    source_version = rep(src_ver, n_rows)
  ))
  order_geo <- if (has_area) "source_area_code" else "reporting_polity_code"
  data.table::setorderv(
    out_dt,
    c(
      "year",
      order_geo,
      "source_item_code",
      "source_element",
      "source_unit"
    ),
    na.last = TRUE
  )
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  tibble::as_tibble(out_dt)
}

# Statistical residuals retain their source meaning. The model discrepancy
# below is a different quantity: the mismatch left after calibrated uses and
# source accounts are combined. Neither quantity represents a physical stock.
#
# `domestic_supply` stays total physical domestic use, as documented for
# `build_commodity_balances()`: the calibrated destinies plus losses and
# tourist use. FAOSTAT's own domestic supply also nets in its residual; that
# original value stays in the raw `input_accounts` ledger. FABIO also leaves
# residuals out of `domestic_use` (fineprint-global/fabio@66a9298,
# R/03_1a_build_cbs.R), though its later rebalancing (R/03_1b_balance_cbs.R)
# reallocates them into the uses; that would hide the statistical quantity,
# so it is not done here. Production plus import, less export and stock
# variation, equals domestic supply plus residuals plus the balance
# discrepancy, with an unobserved stock change (NA) counted as none in the
# identity only, as FABIO's `na_sum()` does, so its size is visible in the
# discrepancy.
.cbs_restore_accounts <- function(
  model,
  observations,
  method = c("source", "balance_residual")
) {
  method <- rlang::arg_match(method)
  if (method == "balance_residual") {
    return(dplyr::mutate(model, method_cbs_account = method))
  }
  polity_key <- if (
    rlang::has_name(model, "polity_code") &&
      !rlang::has_name(model, "reporting_polity_code")
  ) {
    "polity_code"
  } else {
    "reporting_polity_code"
  }
  observations <- .cbs_align_account_polity(observations, polity_key)
  keys <- c("year", polity_key, "item_cbs_code")
  .cbs_check_account_identity(model, observations, keys)
  template <- model |>
    dplyr::distinct(dplyr::across(dplyr::all_of(keys)), .keep_all = TRUE) |>
    dplyr::select(-element, -value, -source, -dplyr::any_of("fao_flag"))
  # Only the built years are in scope; the extracts can span more.
  observed <- observations |>
    dplyr::filter(
      element %in% .cbs_account_elements(),
      year %in% unique(model$year)
    ) |>
    dplyr::select(
      dplyr::all_of(c(keys, "element", "value", "source")),
      dplyr::any_of("fao_flag")
    )
  unmatched <- dplyr::anti_join(observed, template, by = keys)
  observed <- dplyr::inner_join(
    observed,
    template,
    by = keys,
    relationship = "many-to-one"
  )
  stocks <- template |>
    dplyr::anti_join(
      dplyr::filter(observed, element == "stock_variation"),
      by = keys
    ) |>
    dplyr::mutate(
      element = "stock_variation",
      value = NA_real_,
      source = "unobserved_stock",
      fao_flag = NA_character_
    )
  restored <- model |>
    dplyr::filter(
      !element %in%
        c(.cbs_account_elements(), "domestic_supply", "balance_discrepancy")
    ) |>
    dplyr::bind_rows(observed, stocks)
  derived <- .cbs_account_totals(restored, keys) |>
    tidyr::pivot_longer(
      c(domestic_supply, balance_discrepancy),
      names_to = "element",
      values_to = "value"
    ) |>
    dplyr::left_join(template, by = keys, relationship = "many-to-one") |>
    dplyr::mutate(
      source = "WHEP_account_reconciliation",
      fao_flag = NA_character_
    )
  out <- restored |>
    dplyr::bind_rows(derived) |>
    dplyr::mutate(method_cbs_account = method)
  attr(out, "unmatched_source_accounts") <- .cbs_report_unmatched(unmatched)
  out
}

.cbs_align_account_polity <- function(observations, polity_key) {
  if (rlang::has_name(observations, polity_key)) {
    return(observations)
  }
  alt <- if (polity_key == "polity_code") {
    "reporting_polity_code"
  } else {
    "polity_code"
  }
  if (!rlang::has_name(observations, alt)) {
    return(observations)
  }
  out <- tibble::as_tibble(observations)
  out[[polity_key]] <- out[[alt]]
  out
}

# The selected account observations keyed on the dated reporting polity. A
# build whose sources carried none (a mocked or custom input) has an empty
# ledger: every stock change is then unobserved, never a silent zero.
.cbs_account_ledger <- function(observations) {
  if (is.null(observations) || nrow(observations) == 0L) {
    return(tibble::tibble(
      year = integer(),
      reporting_polity_code = character(),
      item_cbs_code = double(),
      element = character(),
      value = double(),
      source = character(),
      fao_flag = character()
    ))
  }
  if (rlang::has_name(observations, "reporting_polity_code")) {
    out <- tibble::as_tibble(observations)
    if (
      anyNA(out$reporting_polity_code) &&
        rlang::has_name(out, "polity_code")
    ) {
      out$reporting_polity_code <- dplyr::coalesce(
        out$reporting_polity_code,
        out$polity_code
      )
    }
    return(out)
  }
  if (rlang::has_name(observations, "polity_code")) {
    return(tibble::as_tibble(
      .attach_polity_code_metadata(observations, role = "reporting")
    ))
  }
  tibble::as_tibble(.add_reporting_polity_columns(observations))
}

# The account rows of a supplied balance, or NULL.
.cbs_account_rows <- function(data) {
  if (is.null(data)) {
    return(NULL)
  }
  dplyr::filter(tibble::as_tibble(data), element %in% .cbs_account_elements())
}

# The four account elements a source reports beside the calibrated uses.
.cbs_account_elements <- function() {
  c("stock_variation", .cbs_account_only_elements())
}

# Elements the calibration never sees: they are parked before source
# selection and restored by .cbs_restore_accounts().
.cbs_account_only_elements <- function() {
  c("losses", "residuals", "tourist_consumption")
}

.cbs_check_account_identity <- function(model, observations, keys) {
  required <- c(keys, "element", "value", "source")
  if (
    !all(rlang::has_name(model, required)) ||
      !all(rlang::has_name(observations, required))
  ) {
    cli::cli_abort(
      "CBS source accounts require dated polity and commodity identities.",
      class = "whep_cbs_account_identity"
    )
  }
  observed <- dplyr::filter(observations, element %in% .cbs_account_elements())
  duplicate <- observed |>
    dplyr::count(dplyr::across(dplyr::all_of(c(keys, "element")))) |>
    dplyr::filter(n > 1L)
  polity_key <- keys[[2L]]
  if (nrow(duplicate) > 0L || anyNA(observed[[polity_key]])) {
    cli::cli_abort(
      "Source account identities must be resolved and unique per element.",
      class = "whep_cbs_account_identity"
    )
  }
  invisible(NULL)
}

# Source observations on a commodity, polity and year the calibrated balance
# does not carry. They stay in the `source_accounts` ledger; the balance does
# not grow rows around them, so they are reported rather than restored.
.cbs_report_unmatched <- function(unmatched) {
  if (nrow(unmatched) > 0L) {
    total <- sum(abs(unmatched$value), na.rm = TRUE)
    cli::cli_inform(c(
      "i" = "{nrow(unmatched)} source account observation{?s} fall outside \
        the calibrated balance keys ({format(total, big.mark = ',')} t in \
        absolute value).",
      " " = "They stay in the {.val source_accounts} ledger and are \
        returned as the {.val unmatched_source_accounts} attribute."
    ))
  }
  unmatched
}

.cbs_account_totals <- function(restored, keys) {
  quantities <- c(
    "production",
    "import",
    "export",
    "stock_variation",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses",
    "losses",
    "residuals",
    "tourist_consumption"
  )
  restored |>
    dplyr::select(dplyr::all_of(keys), element, value) |>
    dplyr::filter(element %in% quantities) |>
    tidyr::pivot_wider(
      names_from = element,
      values_from = value,
      values_fill = 0
    ) |>
    ensure_columns(
      tibble::as_tibble(rlang::rep_named(quantities, list(double()))),
      defaults = rlang::rep_named(quantities, list(0))
    ) |>
    dplyr::transmute(
      dplyr::across(dplyr::all_of(keys)),
      domestic_supply = food +
        feed +
        seed +
        processing +
        processing_primary +
        other_uses +
        losses +
        tourist_consumption,
      balance_discrepancy = production +
        import -
        export -
        dplyr::coalesce(stock_variation, 0) -
        domestic_supply -
        residuals
    )
}

# Follow the existing source-vintage precedence, but do not apply the
# production-level ratio that .select_best_source() applies to old FBS values.
# A stock observation is retained in its own normalized mass basis.
.cbs_account_observations <- function(df) {
  src <- if (data.table::is.data.table(df)) {
    df
  } else {
    data.table::setDT(as.list(df))
  }
  sub <- src[element %in% .cbs_account_elements()]
  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      year = sub$year[0L],
      polity_code = character(),
      reporting_polity_code = character(),
      item_cbs_code = sub$item_cbs_code[0L],
      element = character(),
      source = character(),
      value = numeric(),
      fao_flag = character()
    ))
  }
  sub_tbl <- tibble::as_tibble(sub) |>
    .ensure_polity_key() |>
    ensure_columns(tibble::tibble(fao_flag = character()))
  dt <- data.table::setDT(list(
    year = sub_tbl$year,
    polity_code = sub_tbl$polity_code,
    item_cbs_code = sub_tbl$item_cbs_code,
    element = sub_tbl$element,
    source = sub_tbl$source,
    .val_num = as.double(sub_tbl$value),
    .v_ok = as.integer(!is.na(sub_tbl$value))
  ))
  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    "element",
    "source"
  )
  enc <- .dt_encode_flag(sub_tbl$fao_flag)
  if (length(enc$vocab) == 0L) {
    agg <- dt[,
      .(value = sum(.val_num, na.rm = TRUE), .v_ok = sum(.v_ok)),
      by = by_cols
    ]
    agg[, fao_flag := NA_character_]
  } else {
    dt[, `:=`(.f_lo = enc$lo, .f_hi = enc$hi)]
    agg <- dt[,
      .(
        value = sum(.val_num, na.rm = TRUE),
        .v_ok = sum(.v_ok),
        .f_lo = min(.f_lo),
        .f_hi = max(.f_hi)
      ),
      by = by_cols
    ]
    agg[, fao_flag := .dt_decode_flag(.f_lo, .f_hi, enc$vocab)]
    agg[, c(".f_lo", ".f_hi") := NULL]
  }
  agg[.v_ok == 0L, value := NA_real_]
  agg[, .v_ok := NULL]
  rk <- match(
    agg$source,
    c("FAOSTAT_FBS_New", "FAOSTAT_FBS_Old", "FAOSTAT_CBS")
  )
  rk[is.na(rk)] <- 4L
  agg[, source_rank := rk]
  data.table::setorderv(agg, c("source_rank", "source"), na.last = TRUE)
  out <- unique(
    agg,
    by = c("year", "polity_code", "item_cbs_code", "element")
  )
  out[, `:=`(source_rank = NULL, reporting_polity_code = polity_code)]
  data.table::setcolorder(
    out,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "item_cbs_code",
      "element",
      "source",
      "value",
      "fao_flag"
    )
  )
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::as_tibble(out)
}

# FAO's older FBS/CBS domains use positive withdrawals (Handbook 2001,
# II.2: https://www.fao.org/4/x9892e/X9892e02.htm). The current FBS uses
# positive additions. Domain-specific raw supply identities were checked;
# preserve the original source sign in source_accounts before normalizing.
.normalise_fao_stock_sign <- function(dt, pin_alias) {
  old <- c("faostat-fbs-old", "faostat-cbs-old-crops", "faostat-cbs-old-animal")
  known <- c(old, "faostat-fbs-new", "faostat-cbs-new")
  if (any(dt$element == "stock_variation") && !pin_alias %in% known) {
    cli::cli_abort(
      "The stock convention of source {.val {pin_alias}} is not registered.",
      class = "whep_cbs_stock_convention"
    )
  }
  if (pin_alias %in% old) {
    dt[element == "stock_variation", value := -value]
  }
  dt
}

.fao_stock_convention <- function(pin_alias) {
  if (
    pin_alias %in%
      c(
        "faostat-fbs-old",
        "faostat-cbs-old-crops",
        "faostat-cbs-old-animal"
      )
  ) {
    return("withdrawal_positive")
  }
  if (pin_alias %in% c("faostat-fbs-new", "faostat-cbs-new")) {
    return("addition_positive")
  }
  "unregistered"
}

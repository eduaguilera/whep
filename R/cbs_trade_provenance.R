# Trade selection changes quantities and therefore their provenance together.
# Defaults to native `(year, polity_code, item_cbs_code, element)` and detects
# the active territorial key via `.cbs_active_geo_col()` when given a frame.
.cbs_trade_keys <- function(df = NULL) {
  if (!is.null(df) && !is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame or {.code NULL}.")
  }
  geo_col <- if (is.null(df)) "polity_code" else .cbs_active_geo_col(df)
  c("year", geo_col, "item_cbs_code", "element")
}

# Sums trade by `keys` and names the datasets behind each sum. Vectorised:
# it runs over millions of trade keys per build, where a per-group R call to
# the labelling function took ~80 s on 2.6M keys. The data.table `sum()` also
# keeps the values bit-identical to the plain aggregation it replaced.
.sum_trade_provenance <- function(trade, keys = NULL) {
  if (!is.data.frame(trade)) {
    cli::cli_abort("{.arg trade} must be a data frame.")
  }
  rows <- .dt_to_clean_tibble(trade) |>
    ensure_columns(tibble::tibble(source = character(), fao_flag = character()))
  if (!rlang::has_name(rows, "value")) {
    cli::cli_abort(
      "{.arg trade} is missing required column {.field value}.",
      class = "whep_missing_column"
    )
  }
  if (!is.numeric(.subset2(rows, "value"))) {
    cli::cli_abort("{.field value} in {.arg trade} must be numeric.")
  }
  keys <- .resolve_trade_prov_keys(rows, keys)
  dt <- data.table::as.data.table(rows)
  labels <- .trade_source_labels(dt, keys)
  out <- dt[, list(value = sum(value, na.rm = TRUE)), by = keys]
  out[, source := NA_character_]
  out[labels, source := i.source, on = keys]
  # An unflagged contribution cannot inherit the flag of a different source.
  res <- .add_folded_fao_flags(out, rows, keys, unflagged = "blocks")
  .dt_to_clean_tibble(res) |>
    whep_carry_access(trade)
}

.resolve_trade_prov_keys <- function(rows, keys) {
  if (is.null(keys)) {
    keys <- .cbs_trade_keys(rows)
  } else {
    if (
      !is.character(keys) ||
        length(keys) == 0L ||
        anyNA(keys) ||
        any(!nzchar(keys))
    ) {
      cli::cli_abort(
        "{.arg keys} must be a non-empty character vector of column names."
      )
    }
    if (anyDuplicated(keys) > 0L) {
      cli::cli_abort("{.arg keys} must not contain duplicate column names.")
    }
  }
  if (!all(keys %in% names(rows))) {
    geo_cols <- c("polity_code", "area_code", "reporting_polity_code")
    active_geo <- .cbs_active_geo_col(rows)
    missing_keys <- setdiff(keys, names(rows))
    if (
      length(missing_keys) == 1L &&
        missing_keys %in% geo_cols &&
        active_geo %in% names(rows) &&
        !active_geo %in% keys
    ) {
      keys[keys == missing_keys] <- active_geo
    } else {
      cli::cli_abort(
        "{.arg trade} is missing required key column{?s}:
         {.field {missing_keys}}.",
        class = "whep_missing_column"
      )
    }
  }
  keys
}

.dt_to_clean_tibble <- function(x) {
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
}

# One label per key: its distinct sources sorted and joined by `" + "`. A key
# with any missing or empty source is unattributable and labels as `NA`.
# Equivalent to `.trade_source_label()` applied per group, which
# `test_cbs_trade_provenance.R` asserts.
#
# Each source is one bit of a per-key mask, so the per-key work is a GForce
# `sum()` and only the few distinct masks are ever pasted. A missing or empty
# source has no bit, and its `NA` propagates through the sum to block the key.
# A mask is exact only while it fits a double's 53-bit significand; past 52
# sources the labels are pasted per key instead, which is slower but the same.
.trade_source_labels <- function(dt, keys) {
  src <- as.character(.subset2(dt, "source"))
  known <- !is.na(src) & nzchar(src)
  # Base `sort()` sets the order, so labels match the scalar helper's collation.
  sources <- sort(unique(src[known]))
  reserved <- c(".source_bit", ".source_mask", "source")
  rename_keys <- any(keys %in% reserved)
  work_keys <- if (rename_keys) {
    paste0(".k_", seq_along(keys))
  } else {
    keys
  }
  bits <- data.table::as.data.table(.subset(dt, keys))
  if (rename_keys) {
    data.table::setnames(bits, keys, work_keys)
  }
  if (length(sources) > 52L) {
    data.table::set(bits, j = "source", value = src)
    out <- bits[, list(source = .trade_source_label(source)), by = work_keys]
    if (rename_keys) {
      data.table::setnames(out, work_keys, keys)
    }
    return(out)
  }
  data.table::set(
    bits,
    j = ".source_bit",
    value = 2^(match(src, sources) - 1)
  )
  masks <- unique(bits)[,
    list(.source_mask = sum(.source_bit)),
    by = work_keys
  ]
  distinct <- unique(masks$.source_mask[!is.na(masks$.source_mask)])
  lbls <- .mask_source_labels(distinct, sources)[
    match(masks$.source_mask, distinct)
  ]
  data.table::set(masks, j = "source", value = lbls)
  data.table::set(masks, j = ".source_mask", value = NULL)
  if (rename_keys) {
    data.table::setnames(masks, work_keys, keys)
  }
  masks
}

.mask_source_labels <- function(masks, sources) {
  members <- outer(masks, 2^(seq_along(sources) - 1), `%/%`) %% 2 == 1
  apply(members, 1L, \(row) paste(sources[row], collapse = " + ")) |>
    as.character()
}

.trade_source_label <- function(source) {
  if (length(source) == 0L) {
    return(NA_character_)
  }
  src <- as.character(source)
  if (anyNA(src) || any(!nzchar(src))) {
    return(NA_character_)
  }
  paste(sort(unique(src)), collapse = " + ")
}

.cbs_all_trade <- function(fao_trade, fishstat_trade) {
  fao <- .mass_only_trade(
    .aggregate_fao_trade_to_cbs(fao_trade),
    "faostat-trade-totals"
  )
  if (is.null(fishstat_trade) || nrow(fishstat_trade) == 0L) {
    return(whep_carry_access(fao, fao_trade, fishstat_trade))
  }
  # The legacy FishStat pin has no observation flag. Naming its dataset here
  # does not invent one; the aggregation retains NA when it is not supplied.
  fish <- .dt_to_clean_tibble(fishstat_trade) |>
    dplyr::mutate(source = "FishStat_trade") |>
    .mass_only_trade("fishstat-trade")
  dplyr::bind_rows(.dt_to_clean_tibble(fao), .dt_to_clean_tibble(fish)) |>
    .sum_trade_provenance() |>
    data.table::as.data.table() |>
    whep_carry_access(fao_trade, fishstat_trade)
}

.cbs_trade_sources <- function(out, before, trade, lookup, trade_zero) {
  if (!is.data.frame(out)) {
    cli::cli_abort("{.arg out} must be a data frame.")
  }
  if (!is.data.frame(before)) {
    cli::cli_abort("{.arg before} must be a data frame.")
  }
  if (!is.null(trade) && !is.data.frame(trade)) {
    cli::cli_abort("{.arg trade} must be a data frame or {.code NULL}.")
  }
  if (!is.data.frame(lookup)) {
    cli::cli_abort("{.arg lookup} must be a data frame.")
  }
  trade_zero <- rlang::arg_match(trade_zero, .cbs_trade_zero_choices())
  out_in <- out
  before_in <- before
  trade_in <- trade
  lookup_in <- lookup
  out_clean <- dplyr::ungroup(out)
  before <- dplyr::ungroup(before)
  lookup <- dplyr::ungroup(lookup)
  keys <- .cbs_trade_keys(out_clean)
  geo_col <- keys[[2L]]
  if (is.null(trade)) {
    trade <- before[0L, ]
  } else {
    trade <- dplyr::ungroup(trade)
  }
  if (geo_col == "polity_code") {
    if (!rlang::has_name(before, "polity_code")) {
      before <- .ensure_polity_key(before)
    }
    if (!rlang::has_name(trade, "polity_code")) {
      trade <- .ensure_polity_key(trade)
    }
    if (!rlang::has_name(lookup, "polity_code")) {
      lookup <- .ensure_polity_key(lookup)
    }
  }
  supplied <- .dt_to_clean_tibble(trade) |>
    ensure_columns(tibble::tibble(
      source = character(),
      fao_flag = character()
    )) |>
    dplyr::select(
      dplyr::all_of(c(keys, "source", "fao_flag")),
      record_value = "value"
    )
  original <- .dt_to_clean_tibble(before) |>
    dplyr::select(dplyr::all_of(keys), before_value = "value")
  changed <- .dt_to_clean_tibble(out_clean) |>
    dplyr::filter(.data$element %in% c("import", "export")) |>
    dplyr::select(dplyr::all_of(c(keys, "value"))) |>
    dplyr::left_join(original, by = keys, relationship = "one-to-one") |>
    dplyr::left_join(supplied, by = keys, relationship = "one-to-one") |>
    dplyr::filter(
      is.na(.data$before_value) |
        (trade_zero == "prefer_record" &
          .is_trade_zero_conflict(.data$before_value, .data$record_value))
    ) |>
    dplyr::mutate(
      source = dplyr::case_when(
        !is.na(.data$record_value) ~ .data$source,
        .data$value > 0 ~ "trade_balance_residual",
        .default = "trade_default_zero"
      ),
      fao_flag = dplyr::if_else(
        !is.na(.data$record_value),
        .data$fao_flag,
        NA_character_
      )
    ) |>
    dplyr::select(dplyr::all_of(c(keys, "source", "fao_flag")))
  lookup_tbl <- .dt_to_clean_tibble(lookup) |>
    ensure_columns(tibble::tibble(
      source = character(),
      fao_flag = character()
    )) |>
    dplyr::select(dplyr::all_of(c(keys, "source", "fao_flag")))
  lookup_tbl <- dplyr::bind_rows(
    dplyr::anti_join(lookup_tbl, changed, by = keys),
    changed
  )
  dplyr::left_join(
    out_in,
    lookup_tbl,
    by = keys,
    relationship = "many-to-one"
  ) |>
    whep_carry_access(out_in, before_in, trade_in, lookup_in)
}

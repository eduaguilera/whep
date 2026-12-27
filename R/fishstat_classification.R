# Classify source products without converting their mass (whep#1616/#1617).
# FAO Yearbook 2021 (2024), A.8, printed p.204 gives the species groups:
# https://doi.org/10.4060/cc9523en . Product forms are the ISSCFC codes in
# FI_Trade_2025.1.0, ISSCFC.pdf (Rev.1,2024) and its commodity codelist:
# https://www.fao.org/fishery/static/Data/FI_Trade_2025.1.0.zip .
# A cod liver oil retains ISSCAAP32, so a species-only join is insufficient.
# Meals keep their species target AND a separate form: FAOSTAT standardizes
# meals into species aggregates, whereas FIAS uses a different treatment
# (Taglioni, C., 2020, "Migration of Fishery SUA and FBS compilation into the
# SWS", FAO ESSD; SWS-Methodology GitHub Pages site retired, HTTP 404).
# This is classification of net product weight, never a live-weight conversion.
# Mammals, nonfood materials, offal meals and ambiguous oils remain visible
# but held. A.8 includes coral/sponges whereas the food-scope prose excludes
# miscellaneous products; neither is treated as fish oil or silently dropped.
.fishstat_classify <- function(commodities, bridge) {
  .check_fishstat_class_keys(commodities, bridge)
  comm_in <- commodities
  bridge_in <- bridge
  bridge_tbl <- .fishstat_as_tibble(bridge)
  comm_tbl <- .fishstat_as_tibble(commodities)
  groups <- bridge_tbl |>
    ensure_columns(tibble::tibble(classification_status = character())) |>
    dplyr::transmute(
      isscaap_group = .fishstat_parse_int(
        .data$isscaap_group,
        allow_na = FALSE,
        err_class = "whep_fishstat_classification",
        message = "FishStat classification requires valid integer keys."
      ),
      species_item_cbs_code = .fishstat_parse_int(
        .data$item_cbs_code,
        allow_na = TRUE,
        err_class = "whep_fishstat_classification",
        message = "FishStat bridge requires valid integer CBS codes."
      ),
      classification_status = dplyr::coalesce(
        .data$classification_status,
        "classified"
      )
    )
  rows <- comm_tbl |>
    dplyr::transmute(
      fao_code = .data$Code,
      isscaap_group = .fishstat_parse_int(
        .data$ISSCAAP,
        allow_na = TRUE,
        err_class = "whep_fishstat_classification",
        message = "FishStat classification requires valid integer keys."
      ),
      product_form = .fishstat_product_form(.data$fao_code)
    ) |>
    dplyr::left_join(
      groups,
      by = "isscaap_group",
      relationship = "many-to-one",
      na_matches = "never"
    )
  .fishstat_class_targets(rows) |>
    whep_carry_access(comm_in, bridge_in)
}

.check_fishstat_class_keys <- function(commodities, bridge) {
  err_cls <- "whep_fishstat_classification"
  key_msg <- paste(
    "FishStat classification requires unique, nonmissing commodity keys."
  )
  .fishstat_check_df(
    commodities,
    err_cls,
    "FishStat classification needs commodity and species code columns."
  )
  .fishstat_check_df(
    bridge,
    err_cls,
    "FishStat classification needs commodity and species code columns."
  )
  if (
    !all(rlang::has_name(commodities, c("Code", "ISSCAAP"))) ||
      !all(rlang::has_name(bridge, c("isscaap_group", "item_cbs_code")))
  ) {
    cli::cli_abort(
      "FishStat classification needs commodity and species code columns.",
      class = err_cls
    )
  }
  if (rlang::has_name(bridge, "classification_status")) {
    st <- bridge$classification_status
    if (
      !.fishstat_is_chr_vec(st) ||
        any(is.na(st) | !st %in% c("classified", "held_scope"))
    ) {
      cli::cli_abort(
        "FishStat bridge has a missing or unknown classification status.",
        class = err_cls
      )
    }
  }
  codes <- commodities$Code
  if (
    !.fishstat_is_chr_vec(codes) ||
      anyNA(codes) ||
      anyDuplicated(codes) ||
      any(!stringr::str_detect(codes, "\\A[0-9]{2,3}(\\.[0-9]+)*\\z"))
  ) {
    cli::cli_abort(key_msg, class = err_cls)
  }
  .fishstat_parse_int(commodities$ISSCAAP, TRUE, err_cls, key_msg)
  bridge_grp <- .fishstat_parse_int(
    bridge$isscaap_group,
    FALSE,
    err_cls,
    key_msg
  )
  if (anyDuplicated(bridge_grp)) {
    cli::cli_abort(key_msg, class = err_cls)
  }
  .check_fishstat_bridge_codes(bridge)
  invisible(NULL)
}

.check_fishstat_bridge_codes <- function(bridge) {
  err_cls <- "whep_fishstat_classification"
  msg <- paste(
    "FishStat bridge requires integer CBS codes for classified groups",
    "and missing codes for held_scope groups."
  )
  status <- if (rlang::has_name(bridge, "classification_status")) {
    bridge$classification_status
  } else {
    rep("classified", nrow(bridge))
  }
  parsed_cbs <- .fishstat_parse_int(bridge$item_cbs_code, TRUE, err_cls, msg)
  has_code <- !is.na(parsed_cbs)
  bad_classified <- status == "classified" & !has_code
  bad_held <- status == "held_scope" & has_code
  if (any(bad_classified) || any(bad_held)) {
    cli::cli_abort(msg, class = err_cls)
  }
  invisible(NULL)
}

.fishstat_product_form <- function(code) {
  dplyr::case_when(
    code == "081.42.1.5.9.99" ~ "offal_meal",
    stringr::str_detect(code, "\\A411\\.11(\\.|\\z)") ~ "liver_oil",
    stringr::str_detect(code, "\\A411\\.12(\\.|\\z)") ~ "body_oil",
    stringr::str_detect(code, "\\A411(\\.|\\z)") ~ "oil_other",
    stringr::str_detect(code, "\\A081\\.42(\\.|\\z)") ~ "meal",
    stringr::str_detect(code, "\\A081\\.99(\\.|\\z)") ~ "feed_other",
    stringr::str_detect(code, "\\A291(\\.|\\z)") ~ "nonfood_material",
    stringr::str_detect(code, "\\A292(\\.|\\z)") ~ "plant_product",
    stringr::str_detect(code, "\\A03[4-7](\\.|\\z)") ~ "aquatic_product",
    .default = "unmapped_form"
  )
}

.fishstat_class_targets <- function(rows) {
  rows |>
    dplyr::mutate(
      classification_status = dplyr::case_when(
        .data$classification_status == "held_scope" ~ "held_scope",
        is.na(.data$species_item_cbs_code) ~ "unmapped_group",
        .data$product_form == "unmapped_form" ~ "unmapped_form",
        .data$product_form %in%
          c(
            "offal_meal",
            "feed_other",
            "nonfood_material",
            "oil_other"
          ) ~ "held_scope",
        # This code explicitly denotes algae unfit for human consumption.
        .data$fao_code == "292.9.1.79" ~ "held_scope",
        .default = "classified"
      ),
      item_cbs_code = dplyr::case_when(
        .data$classification_status != "classified" ~ NA_integer_,
        .data$product_form == "liver_oil" ~ 2782L,
        .data$product_form == "body_oil" ~ 2781L,
        .default = .data$species_item_cbs_code
      )
    )
}

# Preserve the source observations before the territorial resolution stage.
# Reexports and other measures are separate source accounts, not conversions.
.fishstat_candidate_items <- function(trade, commodities, bridge) {
  err_cls <- "whep_fishstat_source_schema"
  schema_msg <- paste(
    "FishStat raw candidate requires source codes, measure, flag and value."
  )
  .fishstat_check_df(trade, err_cls, schema_msg)
  required <- c(
    "TRADE_FLOW.ALPHA_CODE",
    "COUNTRY_REPORTER.UN_CODE",
    "COMMODITY.FAO_CODE",
    "MEASURE",
    "PERIOD",
    "STATUS",
    "VALUE"
  )
  if (!all(rlang::has_name(trade, required))) {
    cli::cli_abort(schema_msg, class = err_cls)
  }
  trade_in <- trade
  comm_in <- commodities
  bridge_in <- bridge
  .fishstat_check_trade_cols(trade)
  groups <- .fishstat_classify(commodities, bridge)
  selected <- .fishstat_as_tibble(trade) |>
    dplyr::filter(
      .data$MEASURE == "Q_tpw",
      .data$TRADE_FLOW.ALPHA_CODE %in% c("I", "E")
    )
  .check_fishstat_trade_keys(selected)
  key_msg <- paste(
    "FishStat trade rows require valid reporter, commodity and period keys."
  )
  if (nrow(selected) == 0L) {
    base_rows <- tibble::tibble(
      reporter_code = character(),
      fao_code = character(),
      year = integer(),
      flow = character(),
      value = selected$VALUE,
      source_measure = character(),
      source_flag = character()
    )
  } else {
    rep_int <- .fishstat_parse_int(
      selected$COUNTRY_REPORTER.UN_CODE,
      FALSE,
      err_cls,
      key_msg
    )
    yr_int <- .fishstat_parse_int(selected$PERIOD, FALSE, err_cls, key_msg)
    base_rows <- dplyr::transmute(
      selected,
      reporter_code = sprintf("%03d", rep_int),
      fao_code = .data$COMMODITY.FAO_CODE,
      year = yr_int,
      flow = .data$TRADE_FLOW.ALPHA_CODE,
      value = .data$VALUE,
      source_measure = .data$MEASURE,
      source_flag = as.character(.data$STATUS)
    )
  }
  out <- base_rows |>
    dplyr::left_join(
      groups,
      by = "fao_code",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      classification_status = dplyr::coalesce(
        .data$classification_status,
        "unmapped_commodity"
      )
    )
  whep_carry_access(out, trade_in, comm_in, bridge_in)
}

.check_fishstat_trade_keys <- function(selected) {
  err_cls <- "whep_fishstat_source_schema"
  codes <- selected$COMMODITY.FAO_CODE
  if (!.fishstat_is_chr_vec(codes)) {
    cli::cli_abort(
      "FishStat trade rows require character commodity codes.",
      class = err_cls
    )
  }
  vals <- selected$VALUE
  if (!is.numeric(vals) || !is.null(dim(vals))) {
    cli::cli_abort(
      "FishStat trade rows require numeric quantities.",
      class = err_cls
    )
  }
  if (nrow(selected) == 0L) {
    return(invisible(NULL))
  }
  if (any(is.nan(vals) | is.infinite(vals) | (!is.na(vals) & vals < 0))) {
    cli::cli_abort(
      "FishStat trade quantities must be finite nonnegative numbers or NA.",
      class = err_cls
    )
  }
  key_msg <- paste(
    "FishStat trade rows require valid reporter, commodity",
    "and period keys."
  )
  if (anyNA(codes) || any(!nzchar(trimws(codes)))) {
    cli::cli_abort(key_msg, class = err_cls)
  }
  rep_int <- .fishstat_parse_int(
    selected$COUNTRY_REPORTER.UN_CODE,
    FALSE,
    err_cls,
    key_msg
  )
  yr_int <- .fishstat_parse_int(selected$PERIOD, FALSE, err_cls, key_msg)
  obs_keys <- tibble::tibble(
    reporter_code = sprintf("%03d", rep_int),
    fao_code = codes,
    year = yr_int,
    flow = selected$TRADE_FLOW.ALPHA_CODE
  )
  if (vctrs::vec_duplicate_any(obs_keys)) {
    cli::cli_abort(
      "FishStat trade contains duplicate reporter-commodity-year-flow rows.",
      class = err_cls
    )
  }
  invisible(NULL)
}

.fishstat_as_tibble <- function(x) {
  out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  whep_carry_access(out, x)
}

.fishstat_check_df <- function(x, err_class, message) {
  nms <- names(x)
  if (
    !is.data.frame(x) ||
      is.null(nms) ||
      anyNA(nms) ||
      anyDuplicated(nms) > 0L
  ) {
    cli::cli_abort(message, class = err_class)
  }
  invisible(NULL)
}

.fishstat_is_chr_vec <- function(x) {
  is.character(x) && is.null(dim(x))
}

.fishstat_check_trade_cols <- function(trade) {
  err_cls <- "whep_fishstat_source_schema"
  if (
    !.fishstat_is_chr_vec(trade$MEASURE) ||
      !.fishstat_is_chr_vec(trade$TRADE_FLOW.ALPHA_CODE)
  ) {
    cli::cli_abort(
      "FishStat trade measure and flow columns must be character.",
      class = err_cls
    )
  }
  st <- trade$STATUS
  ok_status <- .fishstat_is_chr_vec(st) ||
    (is.logical(st) && is.null(dim(st)) && all(is.na(st)))
  if (!ok_status) {
    cli::cli_abort(
      "FishStat trade status flag must be character or missing.",
      class = err_cls
    )
  }
  invisible(NULL)
}

.fishstat_parse_int <- function(x, allow_na, err_class, message) {
  if (is.list(x) || !is.null(dim(x))) {
    cli::cli_abort(message, class = err_class)
  }
  if (is.logical(x)) {
    if (!allow_na || !all(is.na(x))) {
      cli::cli_abort(message, class = err_class)
    }
    return(rep(NA_integer_, length(x)))
  }
  raw <- as.character(x)
  if (allow_na) {
    raw <- dplyr::na_if(raw, "")
  }
  if (!allow_na && anyNA(raw)) {
    cli::cli_abort(message, class = err_class)
  }
  idx <- !is.na(raw)
  if (any(!stringr::str_detect(raw[idx], "\\A[0-9]+\\z"))) {
    cli::cli_abort(message, class = err_class)
  }
  parsed <- rep(NA_integer_, length(raw))
  parsed[idx] <- suppressWarnings(as.integer(raw[idx]))
  if (anyNA(parsed[idx])) {
    cli::cli_abort(message, class = err_class)
  }
  parsed
}

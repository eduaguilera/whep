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
  sub <- src[which(.chr_in(src[["element"]], elements))]
  has_area <- "area_code" %in% names(src)
  if (nrow(sub) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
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
      ),
      dt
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
    pc_v <- sub[["polity_code"]]
    if (is.character(pc_v)) {
      .validate_polity_key_vec(unique(pc_v), "polity_code")
    } else {
      sub <- data.table::as.data.table(.ensure_polity_key(sub))
    }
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
  whep_carry_access(.cbs_dt_to_tibble(out_dt), dt)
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
    src <- if (data.table::is.data.table(model)) {
      data.table::copy(model)
    } else {
      model
    }
    cols <- .subset(src, seq_along(src))
    cols[["method_cbs_account"]] <- rep(method, nrow(src))
    return(whep_carry_access(
      tibble::new_tibble(cols, nrow = nrow(src)),
      model
    ))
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

  m_dt <- if (data.table::is.data.table(model)) {
    model
  } else {
    data.table::setDT(as.list(model))
  }
  m_names <- names(m_dt)
  template_cols <- setdiff(m_names, c("element", "value", "source", "fao_flag"))
  extra_tmpl_cols <- setdiff(template_cols, keys)
  obs_keep_cols <- c(
    keys,
    "element",
    "value",
    "source",
    intersect("fao_flag", names(observations))
  )

  if (nrow(m_dt) == 0L) {
    out <- if (data.table::is.data.table(model)) {
      tibble::as_tibble(data.table::copy(model))
    } else {
      tibble::as_tibble(model)
    }
    if (!"fao_flag" %in% names(out)) {
      out[["fao_flag"]] <- character(0L)
    }
    out[["method_cbs_account"]] <- character(0L)
    unmatched <- tibble::as_tibble(observations)[
      0L,
      obs_keep_cols,
      drop = FALSE
    ]
    out <- whep_carry_access(out, model, observations)
    attr(out, "unmatched_source_accounts") <- .cbs_report_unmatched(unmatched)
    return(out)
  }

  n_m <- nrow(m_dt)
  m_key_df <- structure(
    as.list(m_dt)[keys],
    class = "data.frame",
    row.names = c(NA_integer_, -n_m)
  )
  model_kid <- vctrs::vec_group_id(m_key_df)
  n_keys <- attr(model_kid, "n")
  attributes(model_kid) <- NULL
  tmpl_idx <- integer(n_keys)
  tmpl_idx[rev(model_kid)] <- seq.int(n_m, 1L, by = -1L)
  tmpl_keys <- m_dt[tmpl_idx, keys, with = FALSE]
  template_dt <- m_dt[tmpl_idx, template_cols, with = FALSE]

  # Only the built years are in scope; the extracts can span more.
  obs_el <- observations[["element"]]
  obs_yr <- observations[["year"]]
  in_scope <- !is.na(obs_el) &
    .chr_in(obs_el, .cbs_account_elements()) &
    obs_yr %in% unique(m_dt[["year"]])
  obs_dt <- data.table::setDT(lapply(
    as.list(observations)[obs_keep_cols],
    function(x) x[which(in_scope)]
  ))

  if (nrow(obs_dt) > 0L) {
    obs_hit <- .cbs_match_key_rows(tmpl_keys, obs_dt, keys)
    unm_pos <- which(is.na(obs_hit))
    mat_pos <- which(!is.na(obs_hit))
  } else {
    obs_hit <- integer(0L)
    unm_pos <- integer(0L)
    mat_pos <- integer(0L)
  }

  unmatched <- tibble::as_tibble(obs_dt[unm_pos])
  obs_matched <- obs_dt[mat_pos]
  obs_kid <- obs_hit[mat_pos]
  if (length(extra_tmpl_cols) > 0L) {
    for (col in extra_tmpl_cols) {
      data.table::set(
        obs_matched,
        j = col,
        value = template_dt[[col]][obs_kid]
      )
    }
  }
  if (!"fao_flag" %in% names(obs_matched)) {
    data.table::set(
      obs_matched,
      j = "fao_flag",
      value = rep(NA_character_, nrow(obs_matched))
    )
  }

  has_stock <- logical(n_keys)
  if (length(obs_kid) > 0L) {
    st_mask <- obs_matched[["element"]] == "stock_variation"
    if (any(st_mask)) {
      has_stock[obs_kid[st_mask]] <- TRUE
    }
  }
  miss_stock <- which(!has_stock)
  stocks_dt <- template_dt[miss_stock]
  n_miss <- length(miss_stock)
  data.table::set(
    stocks_dt,
    j = "element",
    value = rep("stock_variation", n_miss)
  )
  data.table::set(stocks_dt, j = "value", value = rep(NA_real_, n_miss))
  data.table::set(
    stocks_dt,
    j = "source",
    value = rep("unobserved_stock", n_miss)
  )
  data.table::set(stocks_dt, j = "fao_flag", value = rep(NA_character_, n_miss))

  drop_els <- c(
    .cbs_account_elements(),
    "domestic_supply",
    "balance_discrepancy"
  )
  keep_m <- which(!.chr_in(m_dt[["element"]], drop_els))
  model_keep <- m_dt[keep_m]
  keep_kid <- model_kid[keep_m]
  if (!"fao_flag" %in% names(model_keep)) {
    data.table::set(
      model_keep,
      j = "fao_flag",
      value = rep(NA_character_, nrow(model_keep))
    )
  }

  totals <- .cbs_account_totals_vec(
    model_keep,
    keep_kid,
    obs_matched,
    obs_kid,
    n_keys
  )
  rm(m_dt, m_key_df, tmpl_keys, model_kid, keep_kid, obs_dt, obs_hit, obs_kid)
  idx2 <- rep(seq_len(n_keys), each = 2L)
  derived_dt <- template_dt[idx2]
  rm(template_dt, idx2)
  n_der <- 2L * n_keys
  val2 <- double(n_der)
  val2[seq.int(1L, n_der, by = 2L)] <- totals$domestic_supply
  val2[seq.int(2L, n_der, by = 2L)] <- totals$balance_discrepancy
  rm(totals)
  data.table::set(
    derived_dt,
    j = "element",
    value = rep(c("domestic_supply", "balance_discrepancy"), times = n_keys)
  )
  data.table::set(derived_dt, j = "value", value = val2)
  rm(val2)
  data.table::set(
    derived_dt,
    j = "source",
    value = rep("WHEP_account_reconciliation", n_der)
  )
  data.table::set(derived_dt, j = "fao_flag", value = rep(NA_character_, n_der))

  out_dt <- data.table::rbindlist(
    list(model_keep, obs_matched, stocks_dt, derived_dt),
    use.names = TRUE,
    fill = TRUE
  )
  rm(model_keep, obs_matched, stocks_dt, derived_dt)
  data.table::set(
    out_dt,
    j = "method_cbs_account",
    value = rep(method, nrow(out_dt))
  )
  out_cols <- unique(c(
    m_names,
    "fao_flag",
    "method_cbs_account"
  ))
  data.table::setcolorder(out_dt, intersect(out_cols, names(out_dt)))
  out <- whep_carry_access(.cbs_dt_to_tibble(out_dt), model, observations)
  attr(out, "unmatched_source_accounts") <- .cbs_report_unmatched(unmatched)
  out
}

.cbs_match_key_rows <- function(tmpl_keys, query_dt, keys) {
  if (nrow(query_dt) == 0L) {
    return(integer(0L))
  }
  if (nrow(tmpl_keys) == 0L) {
    return(rep(NA_integer_, nrow(query_dt)))
  }
  tk <- vector("list", length(keys))
  qk <- vector("list", length(keys))
  names(tk) <- keys
  names(qk) <- keys
  for (col in keys) {
    tv <- tmpl_keys[[col]]
    qv <- query_dt[[col]]
    if (is.numeric(tv) && is.numeric(qv) && typeof(tv) != typeof(qv)) {
      tv <- as.double(tv)
      qv <- as.double(qv)
    }
    tk[[col]] <- tv
    qk[[col]] <- qv
  }
  data.table::setDT(tk)[
    data.table::setDT(qk),
    on = keys,
    mult = "first",
    which = TRUE
  ]
}

.cbs_account_totals_vec <- function(
  model_keep,
  keep_kid,
  obs_matched,
  obs_kid,
  n_keys
) {
  model_els <- c(
    "production",
    "import",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses"
  )
  acct_els <- .cbs_account_elements()
  quantities <- c(model_els, acct_els)
  q <- stats::setNames(
    lapply(quantities, function(.) numeric(n_keys)),
    quantities
  )
  if (nrow(model_keep) > 0L) {
    m_id <- data.table::chmatch(
      as.character(model_keep[["element"]]),
      model_els,
      nomatch = 0L
    )
    m_val <- as.double(model_keep[["value"]])
    for (j in seq_along(model_els)) {
      idx <- which(m_id == j)
      if (length(idx) > 0L) {
        kid_j <- keep_kid[idx]
        if (anyDuplicated(kid_j) > 0L) {
          cli::cli_abort(
            "Model balance identities must be unique per element.",
            class = "whep_cbs_account_identity"
          )
        }
        q[[j]][kid_j] <- m_val[idx]
      }
    }
  }
  if (nrow(obs_matched) > 0L) {
    o_id <- data.table::chmatch(
      as.character(obs_matched[["element"]]),
      acct_els,
      nomatch = 0L
    )
    o_val <- as.double(obs_matched[["value"]])
    off <- length(model_els)
    for (j in seq_along(acct_els)) {
      idx <- which(o_id == j)
      if (length(idx) > 0L) {
        kid_j <- obs_kid[idx]
        if (anyDuplicated(kid_j) > 0L) {
          cli::cli_abort(
            "Source account identities must be resolved and unique per element.",
            class = "whep_cbs_account_identity"
          )
        }
        q[[off + j]][kid_j] <- o_val[idx]
      }
    }
  }
  ds <- q[["food"]] +
    q[["feed"]] +
    q[["seed"]] +
    q[["processing"]] +
    q[["processing_primary"]] +
    q[["other_uses"]] +
    q[["losses"]] +
    q[["tourist_consumption"]]
  sv <- q[["stock_variation"]]
  sv[is.na(sv)] <- 0
  disc <- q[["production"]] +
    q[["import"]] -
    q[["export"]] -
    sv -
    ds -
    q[["residuals"]]
  list(domestic_supply = ds, balance_discrepancy = disc)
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
  dup_cols <- c(keys, "element")
  if (nrow(model) > 0L) {
    mod_k <- data.table::setDT(as.list(model)[dup_cols])
    if (anyDuplicated(mod_k, by = dup_cols) > 0L) {
      cli::cli_abort(
        "Model balance identities must be unique per element.",
        class = "whep_cbs_account_identity"
      )
    }
  }
  el <- observations[["element"]]
  keep <- !is.na(el) & el %in% .cbs_account_elements()
  if (!any(keep)) {
    return(invisible(NULL))
  }
  polity_key <- keys[[2L]]
  keep_idx <- which(keep)
  if (anyNA(observations[[polity_key]][keep_idx])) {
    cli::cli_abort(
      "Source account identities must be resolved and unique per element.",
      class = "whep_cbs_account_identity"
    )
  }
  obs_k <- data.table::setDT(lapply(
    as.list(observations)[dup_cols],
    function(x) x[keep_idx]
  ))
  if (anyDuplicated(obs_k, by = dup_cols) > 0L) {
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
  el_id <- data.table::chmatch(
    as.character(restored[["element"]]),
    quantities,
    nomatch = 0L
  )
  keep <- which(el_id > 0L)
  if (length(keep) == 0L) {
    empty_l <- lapply(as.list(restored)[keys], function(x) x[0L])
    empty_l[["domestic_supply"]] <- numeric(0L)
    empty_l[["balance_discrepancy"]] <- numeric(0L)
    return(whep_carry_access(tibble::new_tibble(empty_l, nrow = 0L), restored))
  }
  nk_rows <- length(keep)
  k_cols <- lapply(as.list(restored)[keys], function(x) x[keep])
  key_df <- structure(
    k_cols,
    class = "data.frame",
    row.names = c(NA_integer_, -nk_rows)
  )
  gid <- vctrs::vec_group_id(key_df)
  ng <- attr(gid, "n")
  attributes(gid) <- NULL
  u_loc <- integer(ng)
  u_loc[rev(gid)] <- seq.int(nk_rows, 1L, by = -1L)

  ek <- el_id[keep]
  vk <- as.double(restored[["value"]][keep])
  q <- stats::setNames(
    lapply(quantities, function(.) numeric(ng)),
    quantities
  )
  for (j in seq_along(quantities)) {
    idx <- which(ek == j)
    if (length(idx) > 0L) {
      gid_j <- gid[idx]
      if (anyDuplicated(gid_j) > 0L) {
        cli::cli_abort(
          "CBS account identities must be unique per element.",
          class = "whep_cbs_account_identity"
        )
      }
      q[[j]][gid_j] <- vk[idx]
    }
  }
  ds <- q[["food"]] +
    q[["feed"]] +
    q[["seed"]] +
    q[["processing"]] +
    q[["processing_primary"]] +
    q[["other_uses"]] +
    q[["losses"]] +
    q[["tourist_consumption"]]
  sv <- q[["stock_variation"]]
  sv[is.na(sv)] <- 0
  disc <- q[["production"]] +
    q[["import"]] -
    q[["export"]] -
    sv -
    ds -
    q[["residuals"]]

  out_l <- lapply(k_cols, function(x) x[u_loc])
  out_l[["domestic_supply"]] <- ds
  out_l[["balance_discrepancy"]] <- disc
  whep_carry_access(tibble::new_tibble(out_l, nrow = ng), restored)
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
  sub <- src[which(.chr_in(src[["element"]], .cbs_account_elements()))]
  if (nrow(sub) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = sub$year[0L],
        polity_code = character(),
        reporting_polity_code = character(),
        item_cbs_code = sub$item_cbs_code[0L],
        element = character(),
        source = character(),
        value = numeric(),
        fao_flag = character()
      ),
      df
    ))
  }
  if (
    "polity_code" %in%
      names(sub) &&
      is.character(sub[["polity_code"]]) &&
      !all(is.na(sub[["polity_code"]]))
  ) {
    .validate_polity_key_vec(unique(sub[["polity_code"]]), "polity_code")
    sub_tbl <- sub
    flg_vec <- if ("fao_flag" %in% names(sub_tbl)) {
      sub_tbl[["fao_flag"]]
    } else {
      rep(NA_character_, nrow(sub_tbl))
    }
  } else {
    sub_tbl <- tibble::as_tibble(sub) |>
      .ensure_polity_key() |>
      ensure_columns(tibble::tibble(fao_flag = character()))
    flg_vec <- sub_tbl[["fao_flag"]]
  }
  dt <- data.table::setDT(list(
    year = sub_tbl[["year"]],
    polity_code = sub_tbl[["polity_code"]],
    item_cbs_code = sub_tbl[["item_cbs_code"]],
    element = sub_tbl[["element"]],
    source = sub_tbl[["source"]],
    .val_num = as.double(sub_tbl[["value"]]),
    .v_ok = as.integer(!is.na(sub_tbl[["value"]]))
  ))
  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    "element",
    "source"
  )
  enc <- .dt_encode_flag(flg_vec)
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
  whep_carry_access(.cbs_dt_to_tibble(out), df)
}

# FAO's older FBS/CBS domains use positive withdrawals (Handbook 2001,
# II.2: https://www.fao.org/4/x9892e/X9892e02.htm). The current FBS uses
# positive additions. Domain-specific raw supply identities were checked;
# preserve the original source sign in source_accounts before normalizing.
.normalise_fao_stock_sign <- function(dt, pin_alias) {
  old <- c("faostat-fbs-old", "faostat-cbs-old-crops", "faostat-cbs-old-animal")
  known <- c(old, "faostat-fbs-new", "faostat-cbs-new")
  el <- dt[["element"]]
  is_sv <- !is.na(el) & el == "stock_variation"
  if (any(is_sv) && !pin_alias %in% known) {
    cli::cli_abort(
      "The stock convention of source {.val {pin_alias}} is not registered.",
      class = "whep_cbs_stock_convention"
    )
  }
  is_dt <- data.table::is.data.table(dt)
  out <- if (is_dt) data.table::copy(dt) else dt
  if (pin_alias %in% old && any(is_sv)) {
    val <- out[["value"]]
    val[is_sv] <- -val[is_sv]
    if (is_dt) {
      data.table::set(out, j = "value", value = val)
    } else {
      out[["value"]] <- val
    }
  }
  out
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

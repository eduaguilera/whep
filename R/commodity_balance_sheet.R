#' Commodity balance sheet data.
#'
#' @description
#' Retrieve supply and use parts for each commodity balance sheet
#' (CBS) item. Stock variations are split into two non-negative
#' columns following the FABIO methodology.
#'
#' @param years Optional integer vector of years to return. When `NULL`
#'   (default) the whole series is returned. A window returns exactly those
#'   years of the full-range result. The balances themselves are always built
#'   over the whole series, once per session and then cached, because several
#'   of their gap fills carry an observation across the whole year axis: a
#'   balance built over the window alone would differ from the same years of
#'   the full build (whep#833). A window therefore costs as much as the full
#'   series the first time, and nothing after that.
#' @param trade_recovery One of `"byproduct_residual"` (default),
#'   `"pass_through"`, `"net_import"` or `"none"`, passed
#'   to [build_commodity_balances()], which documents what each does and what
#'   the default moves. Each method is built and cached under its own slot,
#'   so asking for one never serves the other's result.
#' @param example If `TRUE`, return a small example output without
#'   downloading remote data. Default is `FALSE`. The example is the same
#'   fixture under either `trade_recovery`.
#' @param options Optional policy and methodology options created by
#'   [cbs_options()]. When `NULL` (default), uses
#'   `cbs_options(trade_recovery = trade_recovery)` and keeps the default cache
#'   slot names unchanged. Non-default options get their own cache slots.
#'
#' @returns
#' A tibble with the commodity balance sheet data in wide format.
#' It contains the following columns:
#' - `year`: The year in which the recorded event occurred.
#' - `polity_code`: The canonical polity code where the data is from.
#' - `item_cbs_code`: FAOSTAT internal code for each item. For
#'   code details see e.g. `add_item_cbs_name()`.
#' - `unit`: The denomination of every quantity in the row. `"tonnes"` for
#'   the rows of the FAO-style balance sheet and `"heads"` (number of
#'   animals) for the live-animal rows added by the livestock balance. Set by
#'   the builder that produced the row, so a derived row carries the same
#'   unit as a reported one. Never sum quantities across rows of different
#'   units.
#'
#' The other columns are quantities where total supply and total
#' use should be balanced, in the row's `unit`.
#'
#' For supply:
#'    - `production`: Produced locally.
#'    - `import`: Obtained from importing from other countries.
#'    - `stock_withdrawal`: Biomass taken out of storage
#'      (non-negative). Positive when stocks decrease.
#'
#' For use:
#'    - `food`: Food for humans.
#'    - `feed`: Food for animals.
#'    - `export`: Released as export for other countries.
#'    - `seed`: Intended for new production.
#'    - `processing`: Used to obtain other subproducts.
#'    - `processing_primary`: Used to obtain other subproducts, for the
#'      handful of primary items (palm fruit, hops, seed cotton,
#'      coconuts, hemp, kapok fruit, linum) whose entire domestic supply
#'      is destined for processing. Zero for every other item.
#'    - `other_uses`: Any other use not included above.
#'    - `stock_addition`: Biomass placed into storage
#'      (non-negative). Positive when stocks increase.
#'
#' There is an additional column `domestic_supply` which is
#' computed as total use excluding `export`.
#'
#' The live-animal rows also carry `method_cull`, saying where the slaughter
#' of culled dairy cattle and laying hens was booked (see the argument of that
#' name in `get_livestock_cbs()`); it is `NA` on the tonnes rows.
#'
#' @export
#'
#' @examples
#' get_wide_cbs(example = TRUE)
get_wide_cbs <- function(
  years = NULL,
  trade_recovery = .cbs_trade_recovery_choices(),
  example = FALSE,
  options = NULL
) {
  has_tr <- !missing(trade_recovery)
  trade_recovery <- rlang::arg_match(trade_recovery)
  if (!is.null(options)) {
    options <- .validate_cbs_options(options)
    if (has_tr && !identical(trade_recovery, options$trade_recovery)) {
      cli::cli_abort(
        "{.arg trade_recovery} ({.val {trade_recovery}}) conflicts with \\
         {.code options$trade_recovery} ({.val {options$trade_recovery}})."
      )
    }
    trade_recovery <- options$trade_recovery
  }
  if (example) {
    return(.example_get_wide_cbs())
  }
  build_years <- .build_years(years)
  cbs_built <- if (is.null(options)) {
    .cached_cbs_built(build_years, trade_recovery)
  } else {
    .cached_cbs_built(build_years, trade_recovery, options = options)
  }
  primary_prod <- .cached_cbs_primary_prod()
  cache_method <- .cbs_cache_method(trade_recovery, options)

  .cache_get(
    .cache_key("cbs_wide", build_years, cache_method),
    .cbs_long_to_wide(cbs_built, primary_prod, build_years)
  )
}

#' Livestock commodity balance sheet entries
#'
#' @description
#' Build CBS rows for live animals from primary production data
#' and bilateral trade. Live animals are not included in the FAO
#' commodity balance sheet but are needed as explicit intermediates
#' in the IO model.
#'
#' Following the FABIO methodology, live-animal production is estimated
#' from slaughter counts as `slaughtered + exported - imported`
#' (animals raised in the country), and domestic supply (`processing`)
#' equals `production + import - export`. Only live animals with explicit
#' slaughter-product outputs are added; other animal products are supplied
#' directly by husbandry.
#'
#' Units are heads (number of animals).
#'
#' @param primary_prod Tibble from [get_primary_production()].
#' @param method_head_units How the live-animal trade this balance rests
#'   on treats FAOSTAT's `1000 Head` rows. Passed to
#'   [build_detailed_trade()]'s helper of the same name; see its *Live
#'   animals are reported in two head units* section. `"convert"`
#'   (default) rescales them by 1,000 onto `heads`, `"drop"` discards
#'   them with a warning, `"abort"` refuses.
#' @param method_cull Where the slaughter FAOSTAT books on dairy cattle (960)
#'   and laying hens (1052) goes. FAOSTAT reports one slaughter count per
#'   species (cattle 866, chickens 1057); WHEP splits it between the dairy /
#'   layer and the non-dairy / broiler stock sub-items by stock share, while
#'   beef, poultry meat and live-animal trade are all keyed on 961 and 1053.
#'   - `"fold"` (default): count that slaughter toward the live-animal balance
#'     of 961 (non-dairy cattle) and 1053 (broilers), next to the meat and the
#'     trade it belongs with. The balance then holds FAOSTAT's whole observed
#'     slaughter. The cost: in the live-animal balance, culled dairy cows and
#'     spent hens are counted as raised by the non-dairy / broiler sector.
#'   - `"separate"`: give 960 and 1052 a live-animal balance of their own, in
#'     which production and processing are the cull and trade is zero (FAOSTAT
#'     does not split live-animal trade by sub-item). Total slaughter is the
#'     same. No slaughtering process consumes those rows, because the meat of
#'     culled animals is still keyed on 961 / 1053, but `build_io_model()` reads
#'     CBS `production` as the 960 / 1052 output.
#'
#'   Breeding swine (1051) are always folded onto 1049 (whep#1149): 1051 has
#'   no sector of its own to keep a balance on. The choice is recorded in the
#'   `method_cull` column.
#'
#' @returns A tibble with the same columns as [get_wide_cbs()], plus
#'   `method_cull`.
#'
#' @keywords internal
get_livestock_cbs <- function(
  primary_prod,
  method_head_units = c("convert", "drop", "abort"),
  method_cull = c("fold", "separate")
) {
  head_method <- rlang::arg_match(method_head_units)
  method_cull <- rlang::arg_match(method_cull)
  primary_orig <- primary_prod
  primary_prod <- .ensure_polity_key(primary_prod)
  slaughter_livestock <- .slaughter_livestock_items(primary_prod)
  names(slaughter_livestock)[
    names(slaughter_livestock) == "live_anim_code"
  ] <- "item_cbs_code"

  u_pp <- .subset2(primary_prod, "unit")
  sl_idx <- which(!is.na(u_pp) & u_pp == "slaughtered_heads")
  sl_sub <- data.table::setDT(list(
    year = .subset2(primary_prod, "year")[sl_idx],
    polity_code = .subset2(primary_prod, "polity_code")[sl_idx],
    item_cbs_code = .subset2(primary_prod, "item_cbs_code")[sl_idx],
    value = .subset2(primary_prod, "value")[sl_idx]
  ))
  sl_sub <- .fold_split_slaughter(sl_sub, method_cull)
  bal_codes <- .live_balance_codes(slaughter_livestock, method_cull)[[
    "item_cbs_code"
  ]]
  sl_keep <- which(sl_sub[["item_cbs_code"]] %in% bal_codes)
  sl_sub <- sl_sub[sl_keep]
  slaughtered <- .cbs_sum_exact_dt(
    sl_sub,
    c("year", "polity_code", "item_cbs_code"),
    val_col = "value"
  )
  data.table::setnames(slaughtered, "value", "slaughtered")

  live_trade <- .get_livestock_trade_totals(
    slaughter_livestock[["item_cbs_code"]],
    head_method
  )

  # A left_join here would drop any (year, polity_code, item_cbs_code) that
  # trades live animals but has no `slaughtered_heads` row of its own (whep#168).
  k3 <- c("year", "polity_code", "item_cbs_code")
  live_prod_raw <- .full_join_live_keys(slaughtered, live_trade, k3)
  .warn_trade_only_livestock(live_prod_raw)

  n_out <- nrow(live_prod_raw)
  sl_v <- as.double(live_prod_raw[["slaughtered"]])
  sl_v[is.na(sl_v)] <- 0
  imp_v <- as.double(live_prod_raw[["import"]])
  imp_v[is.na(imp_v)] <- 0
  exp_v <- as.double(live_prod_raw[["export"]])
  exp_v[is.na(exp_v)] <- 0
  # FABIO convention: production = animals raised in country
  prod_v <- pmax(sl_v + exp_v - imp_v, 0)
  ds_v <- prod_v + imp_v - exp_v
  zeros <- numeric(n_out)

  out_list <- list(
    year = live_prod_raw[["year"]],
    polity_code = live_prod_raw[["polity_code"]],
    item_cbs_code = live_prod_raw[["item_cbs_code"]],
    unit = rep("heads", n_out),
    production = prod_v,
    import = imp_v,
    export = exp_v,
    food = zeros,
    feed = zeros,
    seed = zeros,
    processing = ds_v,
    processing_primary = zeros,
    other_uses = zeros,
    stock_withdrawal = zeros,
    stock_addition = zeros,
    domestic_supply = ds_v,
    method_cull = rep(method_cull, n_out)
  )
  whep_carry_access(
    tibble::new_tibble(out_list, nrow = n_out),
    primary_orig,
    live_trade
  )
}

# Put the slaughter FAOSTAT books on a stock sub-item back onto the live
# animal its products and its trade are keyed on (whep#1149).
#
# `.split_slaughter_by_shares()` divides pig slaughter between 1049 "Swine,
# market" and 1051 "Swine, breeding" by stock share, but every pig product
# carries `live_anim_code = 1049` and live-pig trade (FAOSTAT 1034) resolves to
# 1049 too, so the inner_join on `.slaughter_livestock_items()` kept only the
# 1049 half: on a real 2020 build 131,912,454 of 1,319,124,485 slaughtered
# pigs (10.0%) never reached the live-pig balance, while trade entered whole.
#
# Folding is a choice, not an identity. The alternative is a live-animal
# balance of its own for 1051, which needs an `items_cbs` row and so a new
# husbandry sector in `build_supply_use()` and every footprint; the total
# slaughter is the same either way. Folding keeps supply and trade on one key.
#
# The same join dropped the dairy-cattle (960) and layer (1052) shares
# (whep#1237): on a real 2020 build 54.0 M of 285.7 M slaughtered cattle
# (18.9%) and 23.8 bn of 72.8 bn slaughtered chickens (32.7%). Unlike 1051,
# each of those is an IO sector of its own, so `method_cull` chooses. "fold"
# is the default because (1) FAOSTAT observes one slaughter count per species;
# the 960 / 1052 share is imputed from stock shares in
# `.split_slaughter_by_shares()`, not a reported cull, so folding returns the
# observed figure; (2) the balance is `slaughter + export - import`, and the
# meat and the trade are both on 961 / 1053, so the slaughter belongs on the
# same key; (3) under "separate" no slaughtering process consumes the 960 /
# 1052 rows, while `build_io_model()` reads their `production` as the sector
# output. What "fold" gives up: the live-animal balance credits culled dairy
# cows and spent hens to the non-dairy / broiler sector. The meat of those
# animals was credited there already, since it is keyed on 961 / 1053.
.fold_split_slaughter <- function(slaughter, method_cull = "fold") {
  out <- if (data.table::is.data.table(slaughter)) {
    data.table::copy(slaughter)
  } else {
    slaughter
  }
  ic <- out[["item_cbs_code"]]
  if (length(ic) == 0L) {
    return(out)
  }
  from_codes <- if (method_cull == "fold") c(1051, 960, 1052) else 1051
  to_codes <- if (method_cull == "fold") c(1049, 961, 1053) else 1049
  hit <- match(as.double(ic), from_codes)
  ok <- !is.na(hit)
  ic_new <- as.double(ic)
  if (any(ok)) {
    ic_new[ok] <- to_codes[hit[ok]]
  }
  out[["item_cbs_code"]] <- ic_new
  out
}

# Stock sub-items that are IO sectors of their own but whose slaughter's meat
# is keyed on a sibling (whep#1237): dairy cattle beside non-dairy cattle,
# layers beside broilers. See `.fold_split_slaughter()`.
.cull_sub_items <- function() {
  tibble::tribble(
    ~item_cbs_code, ~meat_code,
    960,            961,
    1052,           1053
  )
}

# The live-animal codes whose slaughter enters the balance: those that some
# slaughter product is keyed on, and under `method_cull = "separate"` also the
# cull sub-items of any of them.
.live_balance_codes <- function(slaughter_livestock, method_cull) {
  if (method_cull == "fold") {
    return(slaughter_livestock)
  }
  cull_codes <- .cull_sub_items() |>
    dplyr::filter(meat_code %in% slaughter_livestock$item_cbs_code) |>
    dplyr::select(item_cbs_code)
  dplyr::bind_rows(slaughter_livestock, cull_codes) |>
    dplyr::distinct(item_cbs_code)
}

# Report (year, area_code, item_cbs_code) keys that trade live animals with no
# matching `slaughtered_heads` row, so the full_join filling them to 0 is
# never a silent substitute for real slaughter data (whep#168).
.warn_trade_only_livestock <- function(live_prod_raw) {
  n_trade_only <- sum(is.na(.subset2(live_prod_raw, "slaughtered")))
  if (n_trade_only == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{n_trade_only} live-animal (year, area, item) key{?s} \\
           traded with no {.val slaughtered_heads} row.",
    "i" = "Treating {cli::qty(n_trade_only)} th{?is/ese} as 0 slaughter \\
           instead of dropping the trade volume."
  ))
}

.slaughter_product_codes <- function(items_cbs = whep::items_cbs) {
  it <- .subset2(items_cbs, "item_type")
  unique(.subset2(items_cbs, "item_cbs_code")[
    which(!is.na(it) & it == "slaughter_product")
  ])
}

.slaughter_livestock_items <- function(
  primary_prod,
  slaughter_product_codes = .slaughter_product_codes()
) {
  if (length(slaughter_product_codes) == 0L) {
    return(tibble::tibble(live_anim_code = integer()))
  }
  u <- .subset2(primary_prod, "unit")
  la <- .subset2(primary_prod, "live_anim_code")
  ic <- .subset2(primary_prod, "item_cbs_code")
  idx <- which(
    !is.na(u) & u == "tonnes" & !is.na(la) & ic %in% slaughter_product_codes
  )
  u_la <- unique(as.integer(la[idx]))
  tibble::new_tibble(
    list(live_anim_code = u_la),
    nrow = length(u_la)
  )
}

# Extract per-country import and export totals for live animals
# from the raw bilateral trade data.
#
# The head counts this returns are FAOSTAT's, not model output: the
# `bilateral_trade` pin's values match the raw FAOSTAT Detailed Trade Matrix
# exactly. FAOSTAT reports the small species in `1000 Head`, though, and a
# bare filter on `"heads"` dropped every one of those rows -- 89,073 rows and
# 76,141,882 thousand head over 1986-2021, against the 11,707,083,640 head
# that survived -- so live broiler chicken, turkey, duck, goose, rabbit and
# rodent trade left without a word, and `production` below collapsed to
# `slaughtered` alone for exactly the species whose live trade is largest
# (whep#1092, same class as whep#865, which fixed `1000 An` for
# `faostat-trade-totals`; surfaced by #1054).
#
# `.normalise_trade_units()` is what now makes the `unit == "heads"` filter
# below cover the whole live-animal record. The pin is now built by
# `build_detailed_trade()`, which rescales those rows itself (whep#1122), so
# here the call finds `heads` already and is the guard for a pin built some
# other way. The 2025-07-14 pin it replaced carried `tonnes` and `Head` only:
# through this function, 1,977,373,126 head imported over 1986-2021 against
# 41,857,960,678 from the regenerated pin, and 62,946,485 against
# 1,544,369,485 in 2010.
.get_livestock_trade_totals <- function(
  livestock_items,
  method_head_units = "convert"
) {
  btd_cols <- c(
    "year",
    "polity_code",
    "reporting_polity_code",
    "partner_polity_code",
    "area_code",
    "area_code_partner",
    "element",
    "item_cbs_code",
    "unit",
    "value"
  )
  btd_filter <- if (length(livestock_items) > 0L) {
    list(list(item_cbs_code = as.numeric(livestock_items)))
  } else {
    NULL
  }
  btd <- tryCatch(
    .with_read_pushdown(
      whep_read_file("bilateral_trade"),
      col_select = btd_cols,
      row_filter = btd_filter
    ) |>
      .clean_bilateral_trade() |>
      .normalise_trade_units(method_head_units) |>
      dplyr::filter(
        unit == "heads",
        item_cbs_code %in% livestock_items
      ) |>
      .map_livestock_trade_polities(),
    error = function(e) {
      # A refused unit is a deliberate stop, not a failed read: re-signal it
      # directly so callers matching `whep_unhandled_trade_unit` still catch it.
      if (inherits(e, "whep_unhandled_trade_unit")) {
        rlang::cnd_signal(e)
      }
      cli::cli_abort(
        "Could not read bilateral trade for livestock.",
        parent = e,
        class = "whep_livestock_trade_read_error"
      )
    }
  )

  if (nrow(btd) == 0) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      import = numeric(),
      export = numeric()
    ))
  }

  imports <- .cbs_sum_exact_dt(
    btd,
    c("year", "to_code", "item_cbs_code"),
    val_col = "value"
  )
  data.table::setnames(
    imports,
    c("to_code", "value"),
    c("polity_code", "import")
  )

  exports <- .cbs_sum_exact_dt(
    btd,
    c("year", "from_code", "item_cbs_code"),
    val_col = "value"
  )
  data.table::setnames(
    exports,
    c("from_code", "value"),
    c("polity_code", "export")
  )

  out <- .full_join_live_keys(
    imports,
    exports,
    c("year", "polity_code", "item_cbs_code")
  )
  whep_carry_access(out, btd)
}

.full_join_live_keys <- function(lhs, rhs, keys) {
  l_extra <- setdiff(names(lhs), keys)
  r_extra <- setdiff(names(rhs), keys)
  n_l <- nrow(lhs)
  n_r <- nrow(rhs)
  if (n_l == 0L && n_r == 0L) {
    out_l <- lapply(as.list(lhs)[c(keys, l_extra)], function(x) x[0L])
    for (col in r_extra) {
      out_l[[col]] <- rhs[[col]][0L]
    }
    return(tibble::new_tibble(out_l, nrow = 0L))
  }
  if (n_l == 0L) {
    out_l <- as.list(rhs)[keys]
    for (col in l_extra) {
      out_l[[col]] <- lhs[[col]][rep(NA_integer_, n_r)]
    }
    for (col in r_extra) {
      out_l[[col]] <- rhs[[col]]
    }
    return(tibble::new_tibble(out_l, nrow = n_r))
  }
  if (n_r == 0L) {
    out_l <- as.list(lhs)[c(keys, l_extra)]
    for (col in r_extra) {
      out_l[[col]] <- rhs[[col]][rep(NA_integer_, n_l)]
    }
    return(tibble::new_tibble(out_l, nrow = n_l))
  }
  hit <- .cbs_match_key_rows(lhs, rhs, keys)
  unm <- which(is.na(hit))
  n_u <- length(unm)
  n_tot <- n_l + n_u
  out_l <- vector("list", length(keys) + length(l_extra) + length(r_extra))
  names(out_l) <- c(keys, l_extra, r_extra)
  for (col in keys) {
    lv <- lhs[[col]]
    rv <- rhs[[col]]
    if (is.numeric(lv) && is.numeric(rv) && typeof(lv) != typeof(rv)) {
      lv <- as.double(lv)
      rv <- as.double(rv)
    }
    out_l[[col]] <- if (n_u > 0L) c(lv, rv[unm]) else lv
  }
  for (col in l_extra) {
    lv <- lhs[[col]]
    out_l[[col]] <- if (n_u > 0L) c(lv, lv[rep(NA_integer_, n_u)]) else lv
  }
  mat <- which(!is.na(hit))
  for (col in r_extra) {
    rv <- rhs[[col]]
    col_v <- rv[rep(NA_integer_, n_tot)]
    if (length(mat) > 0L) {
      col_v[hit[mat]] <- rv[mat]
    }
    if (n_u > 0L) {
      col_v[(n_l + 1L):n_tot] <- rv[unm]
    }
    out_l[[col]] <- col_v
  }
  tibble::new_tibble(out_l, nrow = n_tot)
}

# Map raw FAOSTAT reporter/partner codes of the bilateral trade data onto
# canonical year-aware `polity_code`, so live-animal trade and slaughter
# reconcile on a consistent join key. Rows whose reporter or partner code does
# not map to a polity are dropped, mirroring the slaughter side, and flows are
# re-aggregated at polity level.
.map_livestock_trade_polities <- function(btd) {
  src <- if (data.table::is.data.table(btd)) {
    btd
  } else {
    data.table::setDT(as.list(btd))
  }
  if (is.character(src[["from_code"]]) && is.character(src[["to_code"]])) {
    keep <- which(!is.na(src[["from_code"]]) & !is.na(src[["to_code"]]))
    dt <- src[keep]
    agg <- dt[,
      .(value = sum(value, na.rm = TRUE)),
      by = c("year", "from_code", "to_code", "item_cbs_code", "unit")
    ]
    return(whep_carry_access(.cbs_dt_to_tibble(agg), btd))
  }

  dt <- data.table::copy(src) |>
    .add_polity_columns_dt(
      code_col = "from_code",
      year_col = "year",
      prefix = "from_",
      include_unmapped = FALSE
    ) |>
    .add_polity_columns_dt(
      code_col = "to_code",
      year_col = "year",
      prefix = "to_",
      include_unmapped = FALSE
    )

  dt <- dt[!is.na(from_polity_code) & !is.na(to_polity_code)]
  dt[, from_code := as.character(from_polity_code)]
  dt[, to_code := as.character(to_polity_code)]

  agg <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "from_code", "to_code", "item_cbs_code", "unit")
  ]
  whep_carry_access(.cbs_dt_to_tibble(agg), btd)
}

#' Processed products share factors
#'
#' @description
#' Reports quantities of commodity balance sheet items used for `processing`
#' and quantities of their corresponding processed output items.
#'
#' @param years Optional integer vector of years to build. When `NULL`
#'   (default) the whole series is built. Supplying a window calibrates the
#'   coefficients on that range of the full-range commodity balances (see
#'   [get_wide_cbs()] for why those are always built over the whole series)
#'   and caches them under a window-specific key.
#' @param trade_recovery One of `"byproduct_residual"` (default),
#'   `"pass_through"`, `"net_import"` or `"none"`, selecting the CBS the coefficients are calibrated on. See
#'   [build_commodity_balances()] and [get_wide_cbs()]. Pass the same value
#'   here as to [get_wide_cbs()]: coefficients calibrated on one CBS do not
#'   describe the other.
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @returns
#' A tibble with the quantities for each processed product.
#' It contains the following columns:
#' - `year`: The year in which the recorded event occurred.
#' - `polity_code`: The canonical polity code where the data is from.
#' - `item_cbs_code_to_process`: FAOSTAT internal code for each one of the
#'    items that are being processed and will give other subproduct items.
#'    For code details see e.g. `add_item_cbs_name()`.
#' - `value_to_process`: tonnes of this item that are being processed. It
#'    matches the amount found in the `processing` column from the data
#'    obtained by `get_wide_cbs()`.
#' - `item_cbs_code_processed`: FAOSTAT internal code for each one of the
#'    subproduct items that are obtained when processing. For code details
#'    see e.g. `add_item_cbs_name()`.
#' - `initial_conversion_factor`: estimate for the number of tonnes of
#'    `item_cbs_code_processed` obtained for each tonne of
#'    `item_cbs_code_to_process`, taken from the FAOSTAT processing shares and
#'    used as the starting point for `final_conversion_factor`.
#' - `initial_value_processed`: first estimate for the number of tonnes of
#'    `item_cbs_code_processed` obtained from `item_cbs_code_to_process`. It
#'    is computed as `value_to_process * initial_conversion_factor`.
#' - `conversion_factor_scaling`: scaling factor applied to
#'    `initial_conversion_factor` so that total processed subproduct output
#'    reconciles with reported subproduct production.
#' - `final_conversion_factor`: final used estimate for the number of tonnes of
#'    `item_cbs_code_processed` obtained for each tonne of
#'    `item_cbs_code_to_process`. It is computed as
#'    `initial_conversion_factor * conversion_factor_scaling`.
#' - `final_value_processed`: final estimate for the number of tonnes of
#'    `item_cbs_code_processed` obtained from `item_cbs_code_to_process`. It
#'    is computed as `initial_value_processed * final_conversion_factor`.
#'
#' For the final data obtained, the quantities `final_value_processed` are
#' balanced in the following sense: the total sum of `final_value_processed`
#' for each unique tuple of `(year, polity_code, item_cbs_code_processed)`
#' matches the quantity reported for that year, country and
#' `item_cbs_code_processed` item in the `production` column obtained from
#' `get_wide_cbs()`. This is because they are not primary products, so the
#' amount from 'production' is actually the amount of subproduct obtained.
#'
#' @export
#'
#' @examples
#' get_processing_coefs(example = TRUE)
get_processing_coefs <- function(
  years = NULL,
  trade_recovery = .cbs_trade_recovery_choices(),
  example = FALSE
) {
  trade_recovery <- rlang::arg_match(trade_recovery)
  if (example) {
    return(.example_get_processing_coefs())
  }
  build_years <- .build_years(years)
  cbs_built <- .cached_cbs_built(build_years, trade_recovery)
  method <- .cbs_cache_method(trade_recovery)

  .cache_get(.cache_key("proc_coefs", build_years, method), {
    cli::cli_h1("Building processing coefficients")
    .build_proc_coefs_years(cbs_built, build_years)
  })
}

# Pivot long-format CBS to wide and split stock_variation into
# stock_addition (positive) and stock_withdrawal (negative). Guards two
# element-vocabulary failure modes (#219): a `(year, area_code,
# item_cbs_code, element)` key that repeats would otherwise silently become
# a list-column under pivot_wider(), and an input with no `stock_variation`
# row at all would otherwise crash the mutate() below with "object
# 'stock_variation' not found".
.pivot_cbs_wide <- function(cbs_long) {
  cbs_orig <- cbs_long
  cbs_long <- .ensure_polity_key(cbs_long)
  id_cols <- c("year", "polity_code", "item_cbs_code")
  key_cols <- c(id_cols, "element")
  n <- nrow(cbs_long)

  if (n == 0L) {
    return(whep_carry_access(
      tibble::new_tibble(
        c(
          lapply(as.list(cbs_long)[id_cols], function(x) x[0L]),
          list(stock_addition = double(), stock_withdrawal = double())
        ),
        nrow = 0L
      ),
      cbs_orig
    ))
  }

  el_chr <- as.character(.subset2(cbs_long, "element"))
  el_chr[is.na(el_chr)] <- "NA"
  elem_cols <- unique(el_chr)
  el_id <- data.table::chmatch(el_chr, elem_cols)
  n_el <- length(elem_cols)

  id_dt <- data.table::setDT(as.list(cbs_long)[id_cols])
  k_id <- data.table::frankv(
    id_dt,
    cols = id_cols,
    ties.method = "dense",
    na.last = FALSE
  )
  n_keys <- max(k_id)

  vals <- .subset2(cbs_long, "value")
  if (!is.double(vals)) {
    vals <- as.numeric(vals)
  }

  u_loc <- integer(n_keys)
  u_loc[rev(k_id)] <- seq.int(n, 1L, by = -1L)

  out_list <- vector("list", 3L + n_el + 2L)
  names(out_list) <- c(
    id_cols,
    elem_cols,
    "stock_addition",
    "stock_withdrawal"
  )
  for (ic in id_cols) {
    out_list[[ic]] <- .subset2(cbs_long, ic)[u_loc]
  }

  has_dup <- FALSE
  for (j in seq_len(n_el)) {
    rows <- which(el_id == j)
    ks <- k_id[rows]
    seen <- logical(n_keys)
    seen[ks] <- TRUE
    if (sum(seen) != length(ks)) {
      has_dup <- TRUE
      break
    }
    col_v <- numeric(n_keys)
    col_v[ks] <- vals[rows]
    out_list[[3L + j]] <- col_v
  }
  if (has_dup) {
    dt <- data.table::setDT(as.list(cbs_long)[c(key_cols, "value")])
    n_dups <- sum(
      duplicated(dt, by = key_cols) &
        !duplicated(dt, by = key_cols, fromLast = TRUE)
    )
    cli::cli_abort(c(
      "{.fn .pivot_cbs_wide} found {n_dups} duplicate
       {.val year}/{.val polity_code}/{.val item_cbs_code}/{.val element}
       key{?s} in {.arg cbs_long}.",
      "i" = "Each combination must have exactly one {.arg value}."
    ))
  }

  sv <- if ("stock_variation" %in% elem_cols) {
    out_list[["stock_variation"]]
  } else {
    numeric(n_keys)
  }
  out_list[["stock_addition"]] <- data.table::fifelse(sv > 0, sv, 0)
  out_list[["stock_withdrawal"]] <- data.table::fifelse(sv < 0, -sv, 0)
  if ("stock_variation" %in% elem_cols) {
    out_list[["stock_variation"]] <- NULL
  }
  whep_carry_access(tibble::new_tibble(out_list, nrow = n_keys), cbs_orig)
}

# The wide CBS dataset as users consume it. It lives beside the long build so
# the two formats of one dataset cannot drift apart.
.cbs_long_to_wide <- function(cbs_long, primary_all, years) {
  wide <- .cbs_wide_core(cbs_long, primary_all, years) |>
    .add_reporting_polity_columns()

  .qc_supply_use_balance(wide)
  wide
}

# The pivot plus the live-animal rows the FAO sheet omits: the part of the wide
# CBS every caller needs. Kept apart from .cbs_long_to_wide() because
# build_io_model() consumes the matrix-ready table without the polity name
# columns (see the name-column rule in AGENTS.md) or the supply-use QC pass.
.cbs_wide_core <- function(cbs_long, primary_all, years) {
  cli::cli_progress_step("Adding livestock CBS rows")
  livestock_cbs <- primary_all |>
    .filter_years(years) |>
    get_livestock_cbs() |>
    .filter_years(years)

  # The long CBS is mass-only by construction (the whep#865 guards drop every
  # non-mass row), while the livestock rows are head counts. The label says
  # which is which, and each item must carry one of them (whep#1055).
  wide <- cbs_long |>
    .pivot_cbs_wide() |>
    .ensure_wide_cbs_destinies() |>
    dplyr::mutate(unit = "tonnes", .after = "item_cbs_code")
  if ("method_balance" %in% names(cbs_long)) {
    mb <- unique(as.character(cbs_long[["method_balance"]]))
    mb <- mb[!is.na(mb)]
    wide[["method_balance"]] <- if (length(mb) > 0L) mb[[1L]] else NA_character_
  }
  wide <- wide |>
    dplyr::bind_rows(livestock_cbs) |>
    .abort_if_units_mixed("wide CBS", key_cols = "item_cbs_code")
  acct_cols <- intersect(
    c("losses", "tourist_consumption", "residuals", "balance_discrepancy"),
    names(wide)
  )
  if (length(acct_cols) > 0L && any(wide[["unit"]] == "heads", na.rm = TRUE)) {
    heads_idx <- which(wide[["unit"]] == "heads")
    for (col in acct_cols) {
      v <- wide[[col]]
      v[heads_idx] <- tidyr::replace_na(v[heads_idx], 0)
      wide[[col]] <- v
    }
  }
  attr(wide, "residue_feed_kgdm") <- attr(cbs_long, "residue_feed_kgdm")
  attr(wide, "source_accounts") <- attr(cbs_long, "source_accounts")
  attr(wide, "input_accounts") <- attr(cbs_long, "input_accounts")
  attr(wide, "palm_kernel_support") <- attr(cbs_long, "palm_kernel_support")
  if (!is.null(attr(cbs_long, "balance_reconciliation"))) {
    attr(wide, "balance_reconciliation") <- attr(
      cbs_long,
      "balance_reconciliation"
    )
  }
  if (!is.null(attr(cbs_long, "trade_mirror_summary"))) {
    attr(wide, "trade_mirror_summary") <- attr(cbs_long, "trade_mirror_summary")
    attr(wide, "trade_mirror_residuals") <- attr(
      cbs_long,
      "trade_mirror_residuals"
    )
  }
  wide
}

# `.pivot_cbs_wide()` fills a missing *observation* with 0, but an element
# with no row anywhere in `cbs_long` never becomes a column at all, and the
# bind above then NA-fills it across every crop row -- because
# `get_livestock_cbs()` always emits the full destiny set. The damage is that
# an NA is invisible rather than loud: `check_supply_use_balance()` returns
# `use = NA` and `balanced = NA`, and `.qc_supply_use_balance()` drops NA
# `rel_diff` before warning, so the build-time supply-use QC goes silently
# inert for the whole crop side. `processing_primary` is the element this
# actually bites: it is nonzero only for the handful of pp_items, so any
# window without one loses the check (whep#177).
.ensure_wide_cbs_destinies <- function(wide) {
  cols <- c(
    "production",
    "import",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses",
    "stock_addition",
    "stock_withdrawal",
    "domestic_supply"
  )

  wide |>
    ensure_columns(
      tibble::as_tibble(rlang::rep_named(cols, list(double()))),
      defaults = rlang::rep_named(cols, list(0))
    ) |>
    dplyr::relocate(dplyr::any_of(c(
      "year",
      "polity_code",
      "item_cbs_code"
    )))
}

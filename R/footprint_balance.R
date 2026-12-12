#' Compute land footprints by physical trade balance.
#'
#' @description
#' Estimate consumption-based land footprints by propagating direct
#' land use through the bilateral physical trade network, an
#' approach independent of the Leontief inverse used by
#' [compute_footprint()]. Each country's supply pool (production
#' plus imports) carries an embodied-land intensity `s`; solving
#' the balance \eqn{(D - M) s = L} per item gives `s`, where `D` is
#' diagonal supply throughput, `M` routes import intensities, and
#' `L` is direct land. The footprint of consumption (supply minus
#' exports) is then `consumption * s`.
#'
#' Unlike the multi-regional input-output method, this tracer
#' handles only the trade dimension, not inter-product processing
#' transformations. Comparing the two with
#' [compare_footprint_methods()] isolates the effect of that
#' assumption -- an apples-to-apples stress test on shared FAOSTAT
#' data.
#'
#' @param production Tibble with `area_code`, `item_cbs_code` and
#'   `value` (quantity produced).
#' @param trade Tibble with `from_code`, `to_code`,
#'   `item_cbs_code` and `value` (quantity exported from `from_code`
#'   to `to_code`).
#' @param extension Tibble with `area_code`, `item_cbs_code` and
#'   `value` (direct land use of domestic production).
#'
#' @return A tibble with `area_code` (consuming country),
#'   `item_cbs_code`, `value` (embodied land in consumption) and
#'   `method` (`"land_balance"`).
#'
#' @export
#'
#' @examples
#' production <- tibble::tibble(
#'   area_code = c(1L, 2L),
#'   item_cbs_code = c(10L, 10L),
#'   value = c(100, 0)
#' )
#' trade <- tibble::tibble(
#'   from_code = 1L, to_code = 2L, item_cbs_code = 10L, value = 40
#' )
#' extension <- tibble::tibble(
#'   area_code = c(1L, 2L),
#'   item_cbs_code = c(10L, 10L),
#'   value = c(50, 0)
#' )
#' compute_footprint_balance(production, trade, extension)
compute_footprint_balance <- function(production, trade, extension) {
  if (.balance_is_polity(production)) {
    return(.compute_balance_polity(production, trade, extension))
  }
  .require_cols(
    production,
    c("area_code", "item_cbs_code", "value"),
    "production"
  )
  .require_cols(
    trade,
    c("from_code", "to_code", "item_cbs_code", "value"),
    "trade"
  )
  .require_cols(
    extension,
    c("area_code", "item_cbs_code", "value"),
    "extension"
  )
  .require_finite_value(production, "production")
  .require_finite_value(trade, "trade")
  .require_finite_value(extension, "extension")
  .warn_orphan_land(production, trade, extension)

  items <- sort(unique(c(
    production$item_cbs_code,
    trade$item_cbs_code,
    extension$item_cbs_code
  )))
  purrr::map(items, \(it) {
    .balance_one_item(
      production[production$item_cbs_code == it, ],
      trade[trade$item_cbs_code == it, ],
      extension[extension$item_cbs_code == it, ],
      it
    )
  }) |>
    purrr::list_rbind()
}

.balance_is_polity <- function(df) {
  is.data.frame(df) &&
    rlang::has_name(df, "polity_code") &&
    !rlang::has_name(df, "area_code")
}

.balance_trade_cols <- function(trade) {
  if (
    rlang::has_name(trade, "polity_code") &&
      rlang::has_name(trade, "partner_polity_code")
  ) {
    return(c(from = "polity_code", to = "partner_polity_code"))
  }
  if (
    rlang::has_name(trade, "from_polity_code") &&
      rlang::has_name(trade, "to_polity_code")
  ) {
    return(c(from = "from_polity_code", to = "to_polity_code"))
  }
  c(from = "from_code", to = "to_code")
}

.compute_balance_polity <- function(production, trade, extension) {
  tcols <- .balance_trade_cols(trade)
  .require_cols(
    production,
    c("polity_code", "item_cbs_code", "value"),
    "production"
  )
  .require_cols(
    trade,
    c(unname(tcols), "item_cbs_code", "value"),
    "trade"
  )
  .require_cols(
    extension,
    c("polity_code", "item_cbs_code", "value"),
    "extension"
  )
  .require_finite_value(production, "production")
  .require_finite_value(trade, "trade")
  .require_finite_value(extension, "extension")
  .warn_orphan_land_polity(production, trade, extension, tcols)

  items <- sort(unique(c(
    production$item_cbs_code,
    trade$item_cbs_code,
    extension$item_cbs_code
  )))
  purrr::map(items, \(it) {
    .balance_one_item_polity(
      production[production$item_cbs_code == it, ],
      trade[trade$item_cbs_code == it, ],
      extension[extension$item_cbs_code == it, ],
      it,
      tcols
    )
  }) |>
    purrr::list_rbind()
}

.balance_one_item_polity <- function(prod_i, trade_i, ext_i, item, tcols) {
  pols <- sort(unique(c(
    as.character(prod_i$polity_code),
    as.character(trade_i[[tcols[["from"]]]]),
    as.character(trade_i[[tcols[["to"]]]]),
    as.character(ext_i$polity_code)
  )))
  if (length(pols) == 0L) {
    return(.empty_balance_polity())
  }

  p <- .vec_by_area(as.character(prod_i$polity_code), prod_i$value, pols)
  l <- .vec_by_area(as.character(ext_i$polity_code), ext_i$value, pols)
  tmat <- .trade_matrix_polity(trade_i, pols, tcols)

  exports <- rowSums(tmat)
  imports <- colSums(tmat)
  throughput <- p + imports
  s <- .solve_balance_intensity(throughput, tmat, l)
  value <- pmax(throughput - exports, 0) * s

  tibble::tibble(
    polity_code = pols,
    item_cbs_code = as.integer(item),
    value = value,
    method = "land_balance"
  ) |>
    dplyr::filter(.data$value > 0)
}

.trade_matrix_polity <- function(trade_i, pols, tcols) {
  n <- length(pols)
  tmat <- matrix(0, n, n)
  if (nrow(trade_i) == 0L) {
    return(tmat)
  }
  ii <- match(as.character(trade_i[[tcols[["from"]]]]), pols)
  jj <- match(as.character(trade_i[[tcols[["to"]]]]), pols)
  vals <- as.numeric(trade_i$value)
  keep <- !is.na(ii) & !is.na(jj) & !is.na(vals)
  if (!any(keep)) {
    return(tmat)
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
  tmat[cbind(ri, ci)] <- agg[, 1L]
  tmat
}

.empty_balance_polity <- function() {
  tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    value = numeric(),
    method = character()
  )
}

.warn_orphan_land_polity <- function(production, trade, extension, tcols) {
  pos_ext <- dplyr::filter(extension, .data$value > 0)
  if (nrow(pos_ext) == 0L) {
    return(invisible())
  }
  sup_keys <- unique(c(
    paste(production$item_cbs_code, production$polity_code, sep = "\r"),
    paste(trade$item_cbs_code, trade[[tcols[["from"]]]], sep = "\r"),
    paste(trade$item_cbs_code, trade[[tcols[["to"]]]], sep = "\r")
  ))
  ext_keys <- paste(pos_ext$item_cbs_code, pos_ext$polity_code, sep = "\r")
  orphan <- pos_ext[!ext_keys %in% sup_keys, , drop = FALSE]
  if (nrow(orphan) == 0L) {
    return(invisible())
  }
  items <- unique(orphan$item_cbs_code)
  items <- c(sort(items[!is.na(items)]), items[is.na(items)])
  cli::cli_warn(c(
    "!" = "Dropped {nrow(orphan)} extension land record{?s} \\
           ({round(sum(orphan$value))} units total) with no production \\
           or trade support from the balance footprint.",
    "i" = "Affected item_cbs_code: {items}."
  ))
}

#' Compare two footprint estimates.
#'
#' @description
#' Align two consumption-based footprint estimates (for example the
#' Leontief and land-balance methods) by consuming country and item
#' and report their difference. Disagreement is diagnostic: it
#' localises where a method's assumptions matter most.
#'
#' @param method_a,method_b Tibbles with `area_code`,
#'   `item_cbs_code` and `value` (consumption footprint).
#'
#' @return A tibble with `area_code`, `item_cbs_code`, `value_a`,
#'   `value_b`, `abs_diff` and `rel_diff` (relative to the larger
#'   of the two), ordered by descending `abs_diff`. A cell missing
#'   from one method counts as zero there; a cell present with an
#'   `NA` value stays `NA`, so its differences are `NA` too.
#'
#' @export
#'
#' @examples
#' a <- tibble::tibble(area_code = 1L, item_cbs_code = 10L, value = 30)
#' b <- tibble::tibble(area_code = 1L, item_cbs_code = 10L, value = 25)
#' compare_footprint_methods(a, b)
compare_footprint_methods <- function(method_a, method_b) {
  if (.balance_is_polity(method_a) && .balance_is_polity(method_b)) {
    return(.compare_methods_polity(method_a, method_b))
  }
  .require_cols(method_a, c("area_code", "item_cbs_code", "value"), "method_a")
  .require_cols(method_b, c("area_code", "item_cbs_code", "value"), "method_b")

  a <- dplyr::summarise(
    method_a,
    value_a = sum(value),
    in_a = TRUE,
    .by = c(area_code, item_cbs_code)
  )
  b <- dplyr::summarise(
    method_b,
    value_b = sum(value),
    in_b = TRUE,
    .by = c(area_code, item_cbs_code)
  )
  # A cell absent from one method is a true zero footprint there, but a
  # cell that is present with an NA value is unknown, not zero: keeping
  # it NA avoids fabricating an abs_diff equal to the other method's
  # full value.
  dplyr::full_join(a, b, by = c("area_code", "item_cbs_code")) |>
    dplyr::mutate(
      value_a = dplyr::if_else(is.na(in_a), 0, value_a),
      value_b = dplyr::if_else(is.na(in_b), 0, value_b),
      abs_diff = abs(value_a - value_b),
      rel_diff = .safe_rel(abs_diff, pmax(value_a, value_b))
    ) |>
    dplyr::select(-in_a, -in_b) |>
    dplyr::arrange(dplyr::desc(abs_diff))
}

.compare_methods_polity <- function(method_a, method_b) {
  .require_cols(
    method_a,
    c("polity_code", "item_cbs_code", "value"),
    "method_a"
  )
  .require_cols(
    method_b,
    c("polity_code", "item_cbs_code", "value"),
    "method_b"
  )

  agg_a <- .agg_polity_item_val(method_a)
  agg_b <- .agg_polity_item_val(method_b)
  all_keys <- unique(c(names(agg_a), names(agg_b)))
  if (length(all_keys) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      value_a = numeric(),
      value_b = numeric(),
      abs_diff = numeric(),
      rel_diff = numeric()
    ))
  }

  parts <- strsplit(all_keys, "\r", fixed = TRUE)
  pols <- vapply(parts, `[[`, character(1L), 1L)
  items <- as.integer(vapply(parts, `[[`, character(1L), 2L))
  in_a <- all_keys %in% names(agg_a)
  in_b <- all_keys %in% names(agg_b)
  val_a <- ifelse(in_a, unname(agg_a[all_keys]), 0)
  val_b <- ifelse(in_b, unname(agg_b[all_keys]), 0)
  abs_d <- abs(val_a - val_b)

  tibble::tibble(
    polity_code = pols,
    item_cbs_code = items,
    value_a = as.numeric(val_a),
    value_b = as.numeric(val_b),
    abs_diff = as.numeric(abs_d),
    rel_diff = .safe_rel(abs_d, pmax(val_a, val_b))
  ) |>
    dplyr::arrange(dplyr::desc(.data$abs_diff))
}

.agg_polity_item_val <- function(df) {
  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0L), character(0L)))
  }
  keys <- paste(
    as.character(df$polity_code),
    as.integer(df$item_cbs_code),
    sep = "\r"
  )
  res <- tapply(df$value, keys, sum)
  stats::setNames(as.numeric(res), names(res))
}

#' Melt a bilateral trade matrix to long format.
#'
#' @description
#' Convert the `bilateral_trade` list-column of [get_bilateral_trade()]
#' (one square origin-by-destination matrix per year and item) into
#' the tidy `from_code`/`to_code` long form consumed by
#' [compute_footprint_balance()]. Self-trade (diagonal) entries are
#' dropped.
#'
#' @param bilateral_trade Tibble from [get_bilateral_trade()], with
#'   `year`, `item_cbs_code` and a `bilateral_trade` matrix
#'   list-column.
#'
#' @return A tibble with `year`, `from_code`, `to_code`,
#'   `item_cbs_code` and `value`.
#'
#' @export
#'
#' @examples
#' m <- matrix(
#'   c(0, 40, 0, 0),
#'   nrow = 2,
#'   dimnames = list(c("1", "2"), c("1", "2"))
#' )
#' bt <- tibble::tibble(
#'   year = 2010L, item_cbs_code = 10L, bilateral_trade = list(m)
#' )
#' melt_bilateral_trade(bt)
melt_bilateral_trade <- function(bilateral_trade) {
  .require_cols(
    bilateral_trade,
    c("year", "item_cbs_code", "bilateral_trade"),
    "bilateral_trade"
  )
  purrr::pmap(
    list(
      bilateral_trade$year,
      bilateral_trade$item_cbs_code,
      bilateral_trade$bilateral_trade
    ),
    .melt_one_trade_matrix
  ) |>
    purrr::list_rbind()
}

#' Build a consumption land footprint by physical trade balance.
#'
#' @description
#' End-to-end land-balance footprint for one year on real WHEP data:
#' assemble production (primary crop production plus grass dry-matter
#' derived from grassland area times yield), the bilateral trade
#' network, and the crop-plus-grassland direct-land extension, then
#' trace land to consumers with [compute_footprint_balance()]. This
#' is the independent, non-Leontief estimator for stress-testing the
#' multi-regional input-output footprint via
#' [compare_footprint_methods()].
#'
#' The crop side is [build_fao_arable_fallow_extension()] with
#' `unsupported_target = "unallocated"`, pinned explicitly: FAO land that no
#' crop can be named for arrives on an `item_cbs_code` of `NA`, which the
#' balance cannot route, so it is reported by the orphan-land warning rather
#' than folded into a crop (whep#1026).
#'
#' Its temporary-grassland netting basis is pinned explicitly too, to
#' `temp_grassland_basis = "modelled"`: modelled CBS 3002 covers 26 EU polities
#' over 2001-2019 only, so for any other country, and for every country from
#' 2020, nothing is netted and the arable land keeps FAO's temporary meadows
#' (whep#937). The balance output does not carry that provenance per row; read
#' `temp_grassland_source` in [build_fao_arable_fallow_extension()]'s output,
#' or [check_arable_composition()], to see which country-years were netted.
#'
#' Grass items (`item_cbs_code` 3000 and 3002) are barely traded, so
#' their land stays with the producing country: the balance, unlike
#' the input-output model, does not route grass through the
#' grass-to-livestock chain. Any `production`, `trade` or `extension`
#' supplied explicitly is used as-is instead of being built, which is
#' useful for reusing cached inputs or for testing.
#'
#' @param year Year to build the footprint for.
#' @param production Optional production tibble
#'   (`area_code`, `item_cbs_code`, `value`); built when `NULL`.
#' @param trade Optional trade tibble (`from_code`, `to_code`,
#'   `item_cbs_code`, `value`); built when `NULL`.
#' @param extension Optional direct-land tibble (`area_code`,
#'   `item_cbs_code`, `value`); built when `NULL`.
#' @param example If `TRUE`, return a small example output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble as returned by [compute_footprint_balance()].
#'
#' @export
#'
#' @examples
#' build_land_balance_footprint(example = TRUE)
build_land_balance_footprint <- function(
  year,
  production = NULL,
  trade = NULL,
  extension = NULL,
  example = FALSE
) {
  if (example) {
    return(.ex_land_balance_footprint())
  }
  .validate_year(year)
  extension <- extension %||% .land_balance_extension(year)
  production <- production %||% .land_balance_production(year, extension)
  trade <- trade %||% .land_balance_trade(year)
  compute_footprint_balance(production, trade, extension)
}

# --- Helpers ---

.balance_one_item <- function(prod_i, trade_i, ext_i, item) {
  areas <- sort(unique(c(
    prod_i$area_code,
    trade_i$from_code,
    trade_i$to_code,
    ext_i$area_code
  )))
  if (length(areas) == 0) {
    return(.empty_balance())
  }

  p <- .vec_by_area(prod_i$area_code, prod_i$value, areas)
  l <- .vec_by_area(ext_i$area_code, ext_i$value, areas)
  tmat <- .trade_matrix(trade_i, areas)

  exports <- rowSums(tmat)
  imports <- colSums(tmat)
  throughput <- p + imports
  s <- .solve_balance_intensity(throughput, tmat, l)
  value <- pmax(throughput - exports, 0) * s

  tibble::tibble(
    area_code = as.integer(areas),
    item_cbs_code = as.integer(item),
    value = value,
    method = "land_balance"
  ) |>
    dplyr::filter(value > 0)
}

# Solve (D - M) s = L for the embodied-land intensity s, where
# M[i, j] = tmat[j, i] routes exporter j's intensity into importer
# i. Sectors with no supply throughput carry zero intensity.
.solve_balance_intensity <- function(throughput, tmat, l) {
  s <- rep(0, length(throughput))
  active <- throughput > 0
  if (!any(active)) {
    return(s)
  }
  m <- t(tmat)
  a_sys <- (diag(throughput, length(throughput)) - m)[
    active,
    active,
    drop = FALSE
  ]
  l_act <- l[active]
  s[active] <- tryCatch(
    as.numeric(solve(a_sys, l_act)),
    error = function(e) {
      diag(a_sys) <- diag(a_sys) + 1e-9 * max(diag(a_sys))
      as.numeric(solve(a_sys, l_act))
    }
  )
  s
}

.trade_matrix <- function(trade_i, areas) {
  n <- length(areas)
  tmat <- matrix(0, n, n)
  if (nrow(trade_i) == 0) {
    return(tmat)
  }
  agg <- dplyr::summarise(
    trade_i,
    value = sum(value),
    .by = c(from_code, to_code)
  )
  ii <- match(agg$from_code, areas)
  jj <- match(agg$to_code, areas)
  tmat[cbind(ii, jj)] <- agg$value
  tmat
}

.vec_by_area <- function(area, value, areas) {
  if (length(area) == 0) {
    return(rep(0, length(areas)))
  }
  agg <- tapply(value, factor(area, levels = areas), sum)
  ifelse(is.na(agg), 0, agg) |> as.numeric()
}

.empty_balance <- function() {
  tibble::tibble(
    area_code = integer(),
    item_cbs_code = integer(),
    value = numeric(),
    method = character()
  )
}

.melt_one_trade_matrix <- function(year, item, m) {
  m <- as.matrix(m)
  idx <- which(m != 0 & !is.na(m), arr.ind = TRUE)
  idx <- idx[idx[, 1] != idx[, 2], , drop = FALSE]
  if (nrow(idx) == 0) {
    return(NULL)
  }
  rn <- rownames(m)[idx[, 1]]
  cn <- colnames(m)[idx[, 2]]
  rn_int <- suppressWarnings(as.integer(rn))
  cn_int <- suppressWarnings(as.integer(cn))
  if (any(is.na(rn_int)) || any(is.na(cn_int))) {
    return(tibble::tibble(
      year = as.integer(year),
      polity_code = as.character(rn),
      partner_polity_code = as.character(cn),
      item_cbs_code = as.integer(item),
      value = m[idx]
    ))
  }
  tibble::tibble(
    year = as.integer(year),
    from_code = rn_int,
    to_code = cn_int,
    item_cbs_code = as.integer(item),
    value = m[idx]
  )
}

.grass_item_codes <- function() {
  c(3000L, 3002L)
}

.land_balance_extension <- function(year) {
  # Build grassland once and pass it in: the FAO-arable crop extension nets the
  # same CBS 3002 out of its arable target as the grass side adds back, so
  # crop + grass occupation reconciles to FAO Arable land (no double-count).
  # The LUH2 source is pinned explicitly here: it is the extension's own
  # default, but that default disagrees with the whole-territory land-use
  # ledger, which anchors grassland on the FAOSTAT pasture statistic
  # instead (whep#759).
  grass_full <- build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation"
  )
  # The unsupported-target treatment is pinned explicitly for the same reason
  # as the grassland source: it is the crop extension's own default, but it
  # decides the fate of FAO land no crop can be named for, so a future default
  # change upstream must not silently move this footprint (whep#1026). The
  # NA-item rows it emits carry that land; the balance cannot route an item it
  # has no production or trade for, so they are dropped with a warning by
  # .warn_orphan_land() rather than folded into a crop.
  # The netting basis is pinned for the same reason: modelled CBS 3002 exists
  # for 26 EU polities over 2001-2019 only, and choosing another basis is an
  # open decision that must not arrive through a default change (whep#937).
  crop <- build_fao_arable_fallow_extension(
    temporary_grassland = grass_full,
    temp_grassland_basis = "modelled",
    unsupported_target = "unallocated"
  ) |>
    dplyr::filter(year == .env$year) |>
    dplyr::select(area_code, item_cbs_code, value = impact_u)
  grass <- grass_full |>
    dplyr::filter(year == .env$year) |>
    dplyr::select(area_code, item_cbs_code, value = impact_u)
  dplyr::bind_rows(crop, grass)
}

# Grass dry-matter tonnage is derived from grassland area times yield
# so the grass-land intensity is internally consistent; without it the
# balance would have zero grass throughput and silently drop all
# grassland land.
.land_balance_production <- function(year, extension, grass_yield = 2.06) {
  grass_codes <- .grass_item_codes()
  grass_prod <- extension |>
    dplyr::filter(item_cbs_code %in% grass_codes) |>
    dplyr::mutate(value = value * grass_yield)
  crop_prod <- get_primary_production() |>
    dplyr::filter(
      year == .env$year,
      unit == "tonnes",
      !is.na(item_cbs_code),
      !item_cbs_code %in% grass_codes,
      value > 0
    ) |>
    dplyr::summarise(value = sum(value), .by = c(area_code, item_cbs_code))
  dplyr::bind_rows(crop_prod, grass_prod)
}

.land_balance_trade <- function(year) {
  get_bilateral_trade() |>
    melt_bilateral_trade() |>
    dplyr::filter(year == .env$year) |>
    dplyr::select(from_code, to_code, item_cbs_code, value)
}

.validate_year <- function(year) {
  if (!is.numeric(year) || length(year) != 1 || is.na(year)) {
    cli::cli_abort("{.arg year} must be a single number.")
  }
}

# A non-finite land value silently propagates through solve() and
# wipes the whole item's solution, so reject NA/NaN/Inf loudly.
.require_finite_value <- function(data, name) {
  if (nrow(data) > 0 && any(!is.finite(data$value))) {
    cli::cli_abort(
      "{.arg {name}} column {.field value} must be finite (no NA/NaN/Inf)."
    )
  }
}

# Direct land whose (item_cbs_code, area_code) has no production and
# no trade cannot carry a balance footprint and would vanish; surface
# it instead of dropping it silently.
.warn_orphan_land <- function(production, trade, extension) {
  support <- dplyr::bind_rows(
    dplyr::distinct(production, item_cbs_code, area_code),
    dplyr::distinct(trade, item_cbs_code, area_code = from_code),
    dplyr::distinct(trade, item_cbs_code, area_code = to_code)
  ) |>
    dplyr::distinct()
  orphan <- extension |>
    dplyr::filter(value > 0) |>
    dplyr::anti_join(support, by = c("item_cbs_code", "area_code"))
  if (nrow(orphan) == 0) {
    return(invisible())
  }
  # `sort()` would drop an NA item, and NA is exactly the unallocated land
  # build_fao_arable_fallow_extension() carries when no crop can be named for
  # it (whep#1026), so keep it in the list rather than losing it here.
  items <- unique(orphan$item_cbs_code)
  items <- c(sort(items[!is.na(items)]), items[is.na(items)])
  cli::cli_warn(c(
    "!" = "Dropped {nrow(orphan)} extension land record{?s} \\
           ({round(sum(orphan$value))} units total) with no production \\
           or trade support from the balance footprint.",
    "i" = "Affected item_cbs_code: {items}."
  ))
}

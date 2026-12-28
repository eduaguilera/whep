# Internal helpers to read and pre-process raw FAOSTAT inputs.
# These replace Global's ExtractFAO(), ExtractCB(), filter_areas()
# and harmonize_countries() in whep conventions.
#
# Uses data.table for performance instead of dplyr/tidyr.

# -- Area code conversion ------------------------------------------------------

#' Convert ISO3 area_code to FAOSTAT numeric area_code
#'
#' @details
#' An ISO3 code can name more than one FAOSTAT reporting area, because FAOSTAT
#' keeps the pre-split entity alongside its successor: `ETH` names both 62
#' ("Ethiopia PDR", dissolved 1993) and 238 ("Ethiopia"), and `SDN` names both
#' 206 ("Sudan (former)") and 276 ("Sudan").
#'
#' The tie used to be broken with `unique(bridge, by = "iso3c")`, i.e. on row
#' order. `.current_area_lookup()` happens to order by `area_code`, so that kept
#' the LOWEST code, which for `ETH` is the dissolved 62 — for every year, 2021
#' included.
#'
#' The tie is now broken on the polities database instead: prefer the area code
#' that IS its polity's `polity_area_code`, i.e. the canonical reporting area
#' WHEP aggregates that polity to. That picks 238 for `ETH` and leaves `SDN` at
#' 206 (276 folds into bucket 206, so 206 is the canonical one).
#'
#' ISO3 codes with no canonical area are the territories that fold into an
#' aggregate bucket, whose code never equals their own. Each of those names
#' exactly one area, so they need no tie-break — but rather than assume it, all
#' rows are kept for such an ISO3 and the function aborts if any is still
#' ambiguous, instead of guessing as before.
#'
#' The bridge is year-insensitive by construction: `.current_area_lookup()` is
#' one row per `area_code`, so an ISO3 resolves to the same FAOSTAT area for
#' every year. That is what the caller wants -- `.proxy_polity_key()` stamps
#' the reporting area and then resolves the polity year-by-year with
#' `.add_polity_columns_dt()` -- but it means the stamped `area_code` must not
#' be read as "the area that reported in that row's year".
#'
#' @noRd
.iso3_to_fao_area_code <- function(df) {
  dt <- data.table::setDT(as.list(df))
  has_year <- "year" %in% names(dt)
  if (has_year && !is.integer(dt$year)) {
    dt[, year := as.integer(year)]
  }
  bridge <- .iso3_area_code_bridge(
    years = if (has_year) unique(dt$year) else NULL
  )

  dt <- if (has_year) {
    merge(
      dt,
      bridge,
      by.x = c("area_code", "year"),
      by.y = c("iso3c", "year"),
      all.x = TRUE,
      sort = FALSE
    )
  } else {
    merge(
      dt,
      bridge,
      by.x = "area_code",
      by.y = "iso3c",
      all.x = TRUE,
      sort = FALSE
    )
  }
  dt[, area_code := NULL]
  data.table::setnames(dt, "area_code_fao", "area_code")
  whep_carry_access(dt, df)
}

# One FAOSTAT `area_code` per ISO3 (or `(iso3c, year)` when `years` is given),
# delegated to the unified year-aware bridge `.iso3_year_area_bridge()`.
.iso3_area_code_bridge <- function(years = NULL) {
  bridge <- .iso3_year_area_bridge(
    years = years,
    crosswalk = .current_area_lookup(include_unmapped = FALSE),
    code_col = "area_code",
    include_unmapped = FALSE,
    prefer_canonical = TRUE
  )
  out <- data.table::as.data.table(bridge)
  data.table::setnames(out, "area_code", "area_code_fao")
  out
}

# -- Reading helpers -----------------------------------------------------------

.filter_years <- function(df, years) {
  if (is.null(years)) {
    return(df)
  }

  year_col <- .detect_year_col(df)
  yr <- df[[year_col]]

  # Fast path for contiguous ranges (common case in build pipelines).
  # Strip NAs and dedupe first, and require numeric whole years on both sides
  # so NA / fractional requests cannot falsely trigger the range path and
  # character years are never compared lexicographically (whep#157, whep#2168).
  years_clean <- unique(years[!is.na(years)])
  if (length(years_clean) == 0L) {
    out <- if (data.table::is.data.table(df)) {
      df[0L]
    } else {
      df[0L, , drop = FALSE]
    }
    return(whep_carry_access(out, df))
  }
  use_range <- is.numeric(yr) &&
    is.numeric(years_clean) &&
    all(is.finite(years_clean)) &&
    all(years_clean == trunc(years_clean)) &&
    (is.integer(yr) || all(yr[is.finite(yr)] == trunc(yr[is.finite(yr)])))
  keep <- if (use_range) {
    y_min <- min(years_clean)
    y_max <- max(years_clean)
    if (length(years_clean) == (as.double(y_max) - as.double(y_min) + 1)) {
      !is.na(yr) & yr >= y_min & yr <= y_max
    } else {
      yr %in% years_clean
    }
  } else {
    yr %in% years_clean
  }
  if (all(keep)) {
    return(df)
  }
  out <- if (data.table::is.data.table(df)) {
    df[keep]
  } else {
    df[keep, , drop = FALSE]
  }
  whep_carry_access(out, df)
}

.detect_year_col <- function(df) {
  nms <- names(df)
  if ("year" %in% nms) {
    return("year")
  }
  if ("Year" %in% nms) {
    return("Year")
  }
  if ("year_code" %in% nms) {
    return("year_code")
  }
  if ("Year.Code" %in% nms) {
    return("Year.Code")
  }

  candidates <- c("year", "Year", "year_code", "Year.Code")
  cli::cli_abort(
    "Could not find a year column. Checked: {paste(candidates, collapse = ', ')}."
  )
}

.items_cbs_bridge <- local({
  cache <- NULL

  function() {
    if (is.null(cache)) {
      cache <<- data.table::as.data.table(whep::items_full)[,
        .(item_cbs, item_cbs_code)
      ]
      cache <<- unique(cache, by = c("item_cbs", "item_cbs_code"))
    }
    cache
  }
})


# Scoped parquet pushdown context so callers can push column projection and
# declarative row filters into `.read_parquet_years()` without changing the
# 3-argument `.read_input()` signature that offline test mocks bind against.
.read_pushdown_env <- new.env(parent = emptyenv())
.read_pushdown_env$spec <- NULL

.with_read_pushdown <- function(expr, col_select = NULL, row_filter = NULL) {
  prev <- .read_pushdown_env$spec
  .read_pushdown_env$spec <- list(
    col_select = col_select,
    row_filter = row_filter
  )
  on.exit(.read_pushdown_env$spec <- prev, add = TRUE)
  force(expr)
}

# Read a pin as a data.table, delegating parquet year pushdown to
# `.read_parquet_years()` so the arrow/nanoparquet guards live in one place.
.read_input <- function(pin_alias, years = NULL, year_col = NULL) {
  spec <- .read_pushdown_env$spec
  cli::cli_alert_info("Fetching files for {pin_alias}...")
  paths <- .download_input(pin_alias)
  parquet_path <- grep("\\.parquet$", paths, value = TRUE)
  effective_years <- if (!is.null(years) && !is.null(year_col)) years else NULL
  effective_col <- year_col %||% "year"

  if (length(parquet_path) == 0L) {
    csv_path <- grep("\\.csv$", paths, value = TRUE)
    res <- if (length(csv_path) > 0L) {
      .read_file(
        paths,
        "csv",
        years = effective_years,
        year_col = effective_col
      )
    } else {
      whep_read_file(
        pin_alias,
        years = effective_years,
        year_col = effective_col
      )
    }
    if (!is.null(spec$row_filter)) {
      res <- .apply_df_row_filter(res, spec$row_filter)
    }
    if (!is.null(spec$col_select)) {
      keep_cols <- intersect(spec$col_select, names(res))
      res <- dplyr::select(res, dplyr::all_of(keep_cols))
    }
    dt <- data.table::setDT(as.list(res))
    dt <- .mark_access(dt, attr(paths, "data_access"))
    return(whep_carry_access(dt, res))
  }

  dt <- .read_parquet_years(
    parquet_path,
    years = effective_years,
    year_col = effective_col,
    col_select = spec$col_select,
    row_filter = spec$row_filter
  )
  data.table::setDT(dt)
  .mark_access(dt, attr(paths, "data_access"))
}

# -- FAOSTAT extraction --------------------------------------------------------

.fao_element_lookup <- function() {
  c(
    "Domestic supply quantity" = "domestic_supply",
    "Stock Variation" = "stock_variation",
    "Other uses (non-food)" = "other_uses",
    "Other uses" = "other_uses",
    "Food supply quantity (tonnes)" = "food",
    "Food" = "food",
    "Import Quantity" = "import",
    "Import quantity" = "import",
    "Export Quantity" = "export",
    "Export quantity" = "export",
    "Feed" = "feed",
    "Seed" = "seed",
    "Processing" = "processing",
    "Production" = "production",
    "Losses" = "losses",
    "Residuals" = "residuals",
    "Tourist consumption" = "tourist_consumption"
  )
}

.raw_fao_elements <- function(elements) {
  lookup <- .fao_element_lookup()
  unique(c(names(lookup)[unname(lookup) %in% elements], elements))
}

.harmonize_element_names <- function(dt) {
  lookup <- .fao_element_lookup()
  # "Processed" (element 5023, Commodity Balances (non-food) from the
  # 2026-06-15 release) is deliberately left unmapped, so .extract_fao()
  # drops it. It is not a final use: it is the quantity passed to the next
  # link of a CB chain, and it reappears there as `production` -- rubber
  # 836 -> 837 (ratio ~1.0), silk cocoons 1185 -> raw silk 1186 (~0.14-0.25),
  # greasy wool 987 -> 988 (~0.6). cbs_trade_codes maps every link of each
  # chain onto the same CBS item, so the chain's use is already booked by
  # the last link's `other_uses`. Booking "Processed" as well counts it twice:
  # on a real 2020 build it adds 12.9 Mt to Rubber `other_uses` (13.5 -> 26.3
  # Mt) and balances it with a 12.2 Mt stock withdrawal (whep#811).
  src <- dt
  dt <- data.table::setDT(as.list(src))
  el <- dt[["element"]]
  if (length(el) == 0L) {
    return(whep_carry_access(dt, src))
  }
  u <- unique(el)
  u_chr <- as.character(u)
  u_mapped <- unname(lookup[u_chr])
  u_new <- dplyr::if_else(is.na(u_mapped), u_chr, u_mapped)
  if (!identical(u_new, u_chr) || !is.character(el)) {
    idx <- if (is.character(el)) {
      data.table::chmatch(el, u)
    } else {
      match(el, u)
    }
    data.table::set(dt, j = "element", value = u_new[idx])
  }
  whep_carry_access(dt, src)
}

# FAOSTAT's bulk CSVs label tonnes `t`, and readr's type guesser parses `t`
# as the logical TRUE (so do `T`, `true` and `True`). A domain whose every row
# is in tonnes therefore comes out of a plain `readr::read_csv()` with a
# boolean unit column, and the label is gone: TRUE keeps no trace of the
# string it was parsed from, so there is nothing to repair at read time, only
# something to refuse. That is what happened to `faostat-cbs-new`, whose
# pinned 2026-06-15 release carries TRUE in the `Unit` column of all 127,558
# rows -- and `.normalise_units()` passed it straight on as the string "TRUE"
# (whep#1025). Letting one plausible-looking value stand in for a whole
# source's unit is exactly what makes every unit-keyed guard downstream inert,
# so abort instead of continuing.
.assert_unit_labels <- function(unit, pin_alias) {
  if (is.logical(unit)) {
    cli::cli_abort(
      c(
        "{.val {pin_alias}} has a logical {.field unit} column.",
        "i" = "A unit read as {.code TRUE}/{.code FALSE} is a type-guess
               coercion in the pin's producer: readr parses FAOSTAT's tonnes
               label {.val t} as a logical.",
        "x" = "The label cannot be recovered from the pin. Re-upload it with
               explicit character typing; see
               {.file inst/scripts/prepare_faostat_bulk.R}."
      ),
      class = "whep_unit_label_coerced"
    )
  }
  if (length(unit) == 0L) {
    return(invisible(unit))
  }
  u_chr <- as.character(unit)
  u_vals <- unique(u_chr)
  bad_vals <- u_vals[is.na(u_vals) | !nzchar(stringr::str_squish(u_vals))]
  n_blank <- if (length(bad_vals) == 0L) {
    0L
  } else {
    sum(is.na(u_chr) | u_chr %in% bad_vals[!is.na(bad_vals)])
  }
  if (n_blank > 0L) {
    cli::cli_abort(
      c(
        "{.val {pin_alias}} has {cli::qty(n_blank)}{n_blank} row{?s} with no
         {.field unit} label.",
        "i" = "Every row must say what its {.field value} is measured in."
      ),
      class = "whep_unit_label_missing"
    )
  }
  invisible(unit)
}

.normalise_units <- function(dt) {
  src <- dt
  dt <- data.table::setDT(as.list(src))
  u_col <- dt[["unit"]]
  if (length(u_col) == 0L) {
    if (!is.character(u_col)) {
      data.table::set(dt, j = "unit", value = character(0L))
    }
    return(whep_carry_access(dt, src))
  }
  u_vals <- unique(u_col)
  u_chr <- as.character(u_vals)
  is_kt <- !is.na(u_chr) & u_chr %in% c("1000 tonnes", "1000 t")
  is_kd <- !is.na(u_chr) & u_chr == "1000 US$"
  if (any(is_kt)) {
    kt_hit <- which(u_col %in% u_vals[is_kt])
    vals <- data.table::copy(dt[["value"]])
    if (is.integer(vals)) {
      vals <- as.double(vals)
    }
    vals[kt_hit] <- vals[kt_hit] * 1000
    data.table::set(dt, j = "value", value = vals)
  }
  if (any(is_kt) || any(is_kd) || !is.character(u_col)) {
    u_new <- u_chr
    u_new[is_kt] <- "tonnes"
    u_new[is_kd] <- "kdollars"
    idx <- if (is.character(u_col)) {
      data.table::chmatch(u_col, u_vals)
    } else {
      match(u_col, u_vals)
    }
    data.table::set(dt, j = "unit", value = u_new[idx])
  }
  whep_carry_access(dt, src)
}

# Paddy-to-milled extraction rate. FAO's Technical Conversion Factors for
# Agricultural Commodities gives national paddy-to-milled rates with a median of
# 65% (range 60-73; China mainland 67, India 66), and the FAO Food Balance
# Sheets handbook worked example uses 67%. WHEP applies the single global rate
# where the source carries a country dimension.
.rice_milled_extraction_rate <- function() {
  0.67
}

# Item names under which a source reports rice on a PADDY (rough-rice) basis,
# and which therefore need converting to WHEP's milled-equivalent contract.
#
# Which name means paddy depends on the FAOSTAT vintage, verified against the
# pins at India 2010 production:
#   faostat-fbs-new        2807 "Rice and products"        143,963 kt  paddy
#   faostat-fbs-old        2805 "Rice (Milled Equivalent)"  96,023 kt  milled
#   faostat-cbs-old-crops  2804 "Rice (Paddy Equivalent)"  143,963,008 t paddy
#   faostat-cbs-old-crops  2805 "Rice (Milled Equivalent)"  96,023,326 t milled
# (96,023 / 143,963 = 0.6670.)
#
# `"faostat"` is only correct where `item_cbs` still holds the source's own item
# label. Once a frame has been through the `items_full` lookup, every 2807 row
# is called "Rice and products" whatever its basis, so that path keeps the
# `"labelled"` default and is left alone (#751).
.paddy_rice_names <- function(vintage = c("labelled", "faostat")) {
  vintage <- rlang::arg_match(vintage)
  paddy <- c("Rice, paddy", "Rice (Paddy Equivalent)")
  if (vintage == "faostat") c(paddy, "Rice and products") else paddy
}

# Sources that report rice on a PADDY (rough-rice) basis, and so need the
# extraction rate applied to reach WHEP's milled-equivalent contract for item
# 2807. FAOSTAT crop production is paddy, and so is everything WHEP derives
# from it: the LUH2 back-cast, the linear fills and the yield imputations.
#
# User-supplied `historical_data` is assumed paddy too. That is an assumption,
# not a fact about the row -- the argument carries no basis declaration -- but
# it is the assumption `.fix_rice_milled_equiv()` has always made in the
# production pipeline, and every national source WHEP validates against
# publishes rice as paddy (`validation/SOURCES.md`, FAO Technical Conversion
# Factors). #778: this predicate is the single definition, so the production
# and CBS ingest paths cannot drift onto two mass bases again.
.paddy_rice_sources <- function() {
  c(
    "FAOSTAT_prod",
    "fill_linear",
    "fill_linear_historical",
    "LUH2_cropland",
    "LUH2_agriland",
    "LUH2_polity_cropland",
    "LUH2_polity_agriland",
    "historical_LUH2_cropland",
    "historical_LUH2_agriland"
  )
}

.rice_source_is_paddy <- function(source) {
  if (length(source) == 0L) {
    return(logical(0L))
  }
  u <- unique(source)
  u_chr <- ifelse(is.na(u), "", as.character(u))
  u_chr <- .strip_int_yield_spike_tag(u_chr)
  u_paddy <- u_chr %in%
    .paddy_rice_sources() |
    startsWith(u_chr, "imputed_yield") |
    startsWith(u_chr, "historical_") |
    startsWith(u_chr, "LUH2_SSM_") |
    startsWith(u_chr, "LUH2_polity_SSM_") |
    startsWith(u_chr, "SSM_")
  idx <- if (is.character(source)) {
    data.table::chmatch(source, u)
  } else {
    match(source, u)
  }
  u_paddy[idx]
}

# `paddy_by_source = TRUE` additionally treats a 2804/2807 row from a paddy
# source as paddy whatever its item label says. It is for the historical ingest
# boundary, where `items_full` has already overwritten the label with the
# canonical "Rice and products" and only the source still carries the basis.
.fix_item_codes <- function(
  dt,
  paddy_rice_names = .paddy_rice_names(),
  paddy_by_source = FALSE
) {
  src <- dt
  dt <- data.table::setDT(as.list(src))

  rice_key_cols <- intersect(
    c("year", "area_code", "area", "element", "unit"),
    names(dt)
  )
  if (length(rice_key_cols) > 0L && "item_cbs" %in% names(dt)) {
    paddy_idx <- which(
      dt[["item_cbs_code"]] %in%
        c(2804L, 2807L) &
        dt[["item_cbs"]] == "Rice (Paddy Equivalent)"
    )
    if (length(paddy_idx) > 0L) {
      milled_rice_keys <- unique(
        dt[
          item_cbs_code == 2805L &
            item_cbs == "Rice (Milled Equivalent)",
          rice_key_cols,
          with = FALSE
        ]
      )
      if (nrow(milled_rice_keys) > 0L) {
        paddy_sub <- dt[paddy_idx, rice_key_cols, with = FALSE]
        data.table::set(paddy_sub, j = ".row_id", value = paddy_idx)
        drop_ids <- paddy_sub[
          milled_rice_keys,
          on = rice_key_cols,
          nomatch = NULL
        ][[".row_id"]]
        if (length(drop_ids) > 0L) {
          dt <- dt[-drop_ids]
        }
      }
    }
  }

  if ("value" %in% names(dt)) {
    rice_idx <- which(dt[["item_cbs_code"]] %in% c(2804L, 2807L))
    if (length(rice_idx) > 0L) {
      by_name <- if ("item_cbs" %in% names(dt)) {
        dt[["item_cbs"]][rice_idx] %in% paddy_rice_names
      } else {
        FALSE
      }
      by_source <- if (paddy_by_source && "source" %in% names(dt)) {
        .rice_source_is_paddy(dt[["source"]][rice_idx])
      } else {
        FALSE
      }
      hit <- rice_idx[by_name | by_source]
      if (length(hit) > 0L) {
        vals <- data.table::copy(dt[["value"]])
        if (is.integer(vals)) {
          vals <- as.double(vals)
        }
        vals[hit] <- vals[hit] * .rice_milled_extraction_rate()
        data.table::set(dt, j = "value", value = vals)
      }
    }
  }

  ic <- dt[["item_cbs_code"]]
  ic_is_int <- is.integer(ic)
  has_nm <- "item_cbs" %in% names(dt)
  hit_rice <- if (has_nm) {
    which(
      ic %in%
        c(2804L, 2805L, 2807L) &
        dt[["item_cbs"]] %in%
          c(
            "Rice, paddy",
            "Rice (Milled Equivalent)",
            "Rice (Paddy Equivalent)"
          )
    )
  } else {
    integer(0L)
  }
  hit_gnut <- which(ic == 2820L)
  # `faostat-cbs-old-animal` reports Meat Meal as 2749, `items_full` books it
  # as 2112. Without this the code-keyed join in `.extract_cb()` dropped the
  # item's whole 1961-2013 balance, so Meat Meal had no CBS row anywhere
  # (whep#1450). No other source carries 2749.
  hit_mm <- which(ic == 2749L)

  if (length(hit_rice) > 0L || length(hit_gnut) > 0L || length(hit_mm) > 0L) {
    ic_out <- data.table::copy(ic)
    nm_out <- if (has_nm) data.table::copy(dt[["item_cbs"]]) else NULL
    if (length(hit_rice) > 0L) {
      ic_out[hit_rice] <- if (ic_is_int) 2807L else 2807
      nm_out[hit_rice] <- "Rice and products"
    }
    if (length(hit_gnut) > 0L) {
      ic_out[hit_gnut] <- if (ic_is_int) 2552L else 2552
      if (has_nm) {
        nm_out[hit_gnut] <- "Groundnuts"
      }
    }
    if (length(hit_mm) > 0L) {
      ic_out[hit_mm] <- if (ic_is_int) 2112L else 2112
      if (has_nm) {
        nm_out[hit_mm] <- "Meat Meal"
      }
    }
    data.table::set(dt, j = "item_cbs_code", value = ic_out)
    if (has_nm) {
      data.table::set(dt, j = "item_cbs", value = nm_out)
    }
  }

  whep_carry_access(dt, src)
}

# THE GRAIN THIS FOLD PRODUCES IS A POLITY-PERIOD, NOT A REPORTING AREA ACROSS
# ALL TIME (whep#1192, decided 2026-09-22). One output row answers for the
# entity that existed that year, so a territorial handover is a real
# discontinuity and the series steps at it. The comparable-across-time view is
# derived by `build_constant_territory_series()`, which reallocates onto a
# reference year's boundaries and reports `imputed_share`; it is not what this
# fold emits and not the default any build publishes.
#
# The rule binds every reduction downstream, because a `by =` answers it
# implicitly: 50 area codes carry more than one polity in or after 1961, so
# grouping on the polity splits those series where grouping on `area_code`
# does not. `reporting_polity_code` is the identity; `polity_area_code` is an
# aggregation bucket and is never a statement about who a row is.
#
# Verify any change here by row counts and distinct-key counts, never by
# totals: mass is conserved whichever grain is used, it merely spreads over
# more rows, so a totals diff reads as success. That is how whep#561/#563
# shipped a bucket that stopped summing without one value moving.
.aggregate_to_polities <- function(
  df,
  ...,
  source_label = NULL,
  sort_by = NULL
) {
  dots <- as.character(match.call(expand.dots = FALSE)$...)

  dt <- data.table::setDT(as.list(df))
  dt <- .add_polity_columns_dt(
    dt,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE,
    keep_cols = c(
      "polity_area_code",
      "polity_code",
      "polity_name",
      "has_geometry"
    ),
    copy_input = FALSE
  )
  did_subset <- anyNA(dt[["polity_code"]])
  if (did_subset) {
    dt <- dt[!is.na(polity_code)]
  }
  # Warn when a source reports an area outside its recorded FAOSTAT reporting
  # window (Boundary 1, whep#884).
  .warn_off_window_area_years(dt, source_label)
  # Because every reporting area is unfolded (`polity_area_code == area_code`),
  # `(area_code, year)` uniquely determines `(polity_code, polity_name,
  # has_geometry)`. Carry them through directly without a second lookup.
  by_cols <- c("year", "area_code", "unit", "element", dots)
  use_keyby <- !is.null(sort_by) && setequal(sort_by, by_cols)
  grp_cols <- if (use_keyby) sort_by else by_cols

  has_flag <- "fao_flag" %in% names(dt)
  if (
    nrow(dt) > 0L &&
      is.numeric(dt[["value"]]) &&
      anyDuplicated(dt, by = by_cols) == 0L
  ) {
    return(whep_carry_access(
      .agg_polities_singleton(
        dt = dt,
        by_cols = by_cols,
        grp_cols = grp_cols,
        use_keyby = use_keyby,
        has_flag = has_flag,
        did_subset = did_subset
      ),
      df
    ))
  }
  if (has_flag) {
    enc <- .dt_encode_flag(dt$fao_flag)
    if (length(enc$vocab) == 0L) {
      out <- if (use_keyby) {
        dt[,
          .(
            area = polity_name[1L],
            value = sum(value, na.rm = TRUE),
            reporting_polity_code = polity_code[1L],
            reporting_polity_name = polity_name[1L],
            reporting_polity_has_geometry = has_geometry[1L],
            polity_area_code = polity_area_code[1L]
          ),
          keyby = grp_cols
        ]
      } else {
        dt[,
          .(
            area = polity_name[1L],
            value = sum(value, na.rm = TRUE),
            reporting_polity_code = polity_code[1L],
            reporting_polity_name = polity_name[1L],
            reporting_polity_has_geometry = has_geometry[1L],
            polity_area_code = polity_area_code[1L]
          ),
          by = grp_cols
        ]
      }
      data.table::set(
        out,
        j = "fao_flag",
        value = rep(NA_character_, nrow(out))
      )
    } else {
      data.table::set(dt, j = ".f_lo", value = enc$lo)
      data.table::set(dt, j = ".f_hi", value = enc$hi)
      out <- if (use_keyby) {
        dt[,
          .(
            area = polity_name[1L],
            value = sum(value, na.rm = TRUE),
            .f_lo = min(.f_lo),
            .f_hi = max(.f_hi),
            reporting_polity_code = polity_code[1L],
            reporting_polity_name = polity_name[1L],
            reporting_polity_has_geometry = has_geometry[1L],
            polity_area_code = polity_area_code[1L]
          ),
          keyby = grp_cols
        ]
      } else {
        dt[,
          .(
            area = polity_name[1L],
            value = sum(value, na.rm = TRUE),
            .f_lo = min(.f_lo),
            .f_hi = max(.f_hi),
            reporting_polity_code = polity_code[1L],
            reporting_polity_name = polity_name[1L],
            reporting_polity_has_geometry = has_geometry[1L],
            polity_area_code = polity_area_code[1L]
          ),
          by = grp_cols
        ]
      }
      out[, fao_flag := .dt_decode_flag(.f_lo, .f_hi, enc$vocab)]
      out[, c(".f_lo", ".f_hi") := NULL]
    }
  } else {
    out <- if (use_keyby) {
      dt[,
        .(
          area = polity_name[1L],
          value = sum(value, na.rm = TRUE),
          reporting_polity_code = polity_code[1L],
          reporting_polity_name = polity_name[1L],
          reporting_polity_has_geometry = has_geometry[1L],
          polity_area_code = polity_area_code[1L]
        ),
        keyby = grp_cols
      ]
    } else {
      dt[,
        .(
          area = polity_name[1L],
          value = sum(value, na.rm = TRUE),
          reporting_polity_code = polity_code[1L],
          reporting_polity_name = polity_name[1L],
          reporting_polity_has_geometry = has_geometry[1L],
          polity_area_code = polity_area_code[1L]
        ),
        by = grp_cols
      ]
    }
  }
  if (use_keyby) {
    data.table::setkey(out, NULL)
    data.table::setcolorder(
      out,
      c("year", "area_code", "area", setdiff(by_cols, c("year", "area_code")))
    )
  } else {
    data.table::setcolorder(out, c("year", "area_code", "area"))
  }
  whep_carry_access(out, df)
}

.agg_polities_singleton <- function(
  dt,
  by_cols,
  grp_cols,
  use_keyby,
  has_flag,
  did_subset
) {
  val_v <- dt[["value"]]
  if (anyNA(val_v)) {
    val_v <- data.table::copy(val_v)
    val_v[is.na(val_v)] <- if (is.integer(val_v)) 0L else 0
  } else if (!did_subset) {
    val_v <- data.table::copy(val_v)
  }
  cols_out <- list(
    year = if (did_subset) dt[["year"]] else data.table::copy(dt[["year"]]),
    area_code = if (did_subset) {
      dt[["area_code"]]
    } else {
      data.table::copy(dt[["area_code"]])
    },
    area = dt[["polity_name"]]
  )
  for (col in setdiff(by_cols, c("year", "area_code"))) {
    cols_out[[col]] <- if (did_subset) {
      dt[[col]]
    } else {
      data.table::copy(dt[[col]])
    }
  }
  cols_out[["value"]] <- val_v
  cols_out[["reporting_polity_code"]] <- dt[["polity_code"]]
  cols_out[["reporting_polity_name"]] <- data.table::copy(dt[["polity_name"]])
  cols_out[["reporting_polity_has_geometry"]] <- dt[["has_geometry"]]
  cols_out[["polity_area_code"]] <- dt[["polity_area_code"]]
  if (has_flag) {
    fl_v <- dt[["fao_flag"]]
    cols_out[["fao_flag"]] <- if (all(is.na(fl_v))) {
      rep(NA_character_, nrow(dt))
    } else if (did_subset) {
      fl_v
    } else {
      data.table::copy(fl_v)
    }
  }
  out <- data.table::setDT(cols_out)
  if (use_keyby) {
    data.table::setorderv(out, grp_cols)
  }
  out
}

# A bucket that folds several reporting areas (whep#414) is a *sum*, and the
# FAOSTAT flag is a per-row provenance code (`A` official, `E` estimated,
# `I` imputed, ...), not an additive quantity. Keeping whichever member's flag
# happened to sort first (whep#581) asserted a provenance the summed value
# does not have. There is no FAO-endorsed precedence over the flag vocabulary
# to fall back on instead, so this keeps the flag when every folded member
# agrees and reports the disagreement honestly as `NA` otherwise, rather than
# inventing a "worst flag wins" ranking. Single-member groups are unaffected:
# they keep their own flag exactly as before.
.fold_fao_flag <- function(fao_flag) {
  distinct_flags <- unique(fao_flag[!is.na(fao_flag)])
  if (length(distinct_flags) == 1L) distinct_flags else NA_character_
}

# Encode character flags into integer (lo, hi) columns so a single C GForce
# pass (`min(.f_lo)`, `max(.f_hi)`) reproduces `.fold_fao_flag()` with zero
# per-group R calls: a group agrees iff `min(.f_lo) == max(.f_hi)`.
.dt_encode_flag <- function(fao_flag) {
  u <- unique(fao_flag)
  vocab <- u[!is.na(u)]
  if (length(vocab) == 0L) {
    return(list(vocab = character(), lo = integer(), hi = integer()))
  }
  id <- if (is.character(fao_flag)) {
    data.table::chmatch(fao_flag, vocab)
  } else {
    match(fao_flag, vocab)
  }
  lo <- id
  hi <- id
  na_idx <- which(is.na(id))
  if (length(na_idx) > 0L) {
    lo[na_idx] <- .Machine$integer.max
    hi[na_idx] <- 0L
  }
  list(vocab = vocab, lo = lo, hi = hi)
}

.dt_decode_flag <- function(f_lo, f_hi, vocab) {
  if (length(vocab) == 0L) {
    return(rep(NA_character_, length(f_lo)))
  }
  idx <- data.table::fifelse(f_lo == f_hi, f_lo, NA_integer_)
  vocab[idx]
}

# `.fold_fao_flag()`'s rule applied per group, without calling it once per
# group. A group that still has two rows after the distinct-flag dedup is a
# group whose parts disagree, so dropping those leaves exactly the agreeing
# groups; a group absent from the result joins back as `NA`, which is the same
# answer. The equivalence is asserted against the scalar helper in
# `test_read_raw_inputs.R` rather than only claimed here.
#
# It is vectorised because the production build folds flags over millions of
# groups on the way from the pin to the CBS (whep#1044), and a per-group call
# to the scalar helper is most of what carrying the flag would cost.
#
# `unflagged` says what an `NA` member means. `"ignore"` (the default) skips
# it, which is right where `NA` only means the source published no flag for
# that row. `"blocks"` counts it as a flag of its own, so a group mixing a
# flagged part with an unflagged one folds to `NA`. That is the rule wherever
# the unflagged part is a number FAOSTAT never published -- a sum over
# production items or sources, where an `NA` row is WHEP's own estimate and
# the sum is not an official measurement because one part of it was
# (whep#1044).
.fold_fao_flag_by <- function(
  df,
  by_cols,
  flag_col = "fao_flag",
  unflagged = c("ignore", "blocks")
) {
  unflagged <- rlang::arg_match(unflagged)
  dt <- if (data.table::is.data.table(df)) {
    df
  } else {
    data.table::setDT(as.list(df))
  }
  flg <- dt[[flag_col]]
  if (nrow(dt) == 0L) {
    out <- dt[0L, by_cols, with = FALSE]
    data.table::set(out, j = "fao_flag_folded", value = flg[0L])
    return(out)
  }
  u <- unique(flg)
  vocab <- u[!is.na(u)]
  if (length(vocab) == 0L) {
    out <- dt[0L, by_cols, with = FALSE]
    data.table::set(out, j = "fao_flag_folded", value = flg[0L])
    return(out)
  }

  j_call <- call(
    "list",
    .f_lo = call("min", as.name(".f_id")),
    .f_hi = call("max", as.name(".f_id"))
  )
  if (unflagged == "ignore") {
    keep_i <- which(!is.na(flg))
    sub <- if (length(keep_i) == nrow(dt)) {
      data.table::setDT(as.list(dt)[by_cols])
    } else {
      data.table::setDT(lapply(as.list(dt)[by_cols], `[`, keep_i))
    }
    flg_k <- if (length(keep_i) == nrow(dt)) flg else flg[keep_i]
    fid <- if (is.character(flg_k)) {
      data.table::chmatch(flg_k, vocab)
    } else {
      match(flg_k, vocab)
    }
    data.table::set(sub, j = ".f_id", value = fid)
    agg <- sub[, eval(j_call), by = by_cols]
    agreed <- agg[agg[[".f_lo"]] == agg[[".f_hi"]]]
  } else {
    sub <- data.table::setDT(as.list(dt)[by_cols])
    fid <- if (is.character(flg)) {
      data.table::chmatch(flg, vocab, nomatch = 0L)
    } else {
      m <- match(flg, vocab)
      m[is.na(m)] <- 0L
      m
    }
    data.table::set(sub, j = ".f_id", value = fid)
    agg <- sub[, eval(j_call), by = by_cols]
    agreed <- agg[agg[[".f_lo"]] == agg[[".f_hi"]] & agg[[".f_lo"]] > 0L]
  }

  data.table::set(
    agreed,
    j = "fao_flag_folded",
    value = vocab[agreed[[".f_lo"]]]
  )
  data.table::set(agreed, j = c(".f_lo", ".f_hi"), value = NULL)
  agreed
}

# `fao_flag` is present at every step of the production chain once
# `.read_fao_crop_liv()` has renamed FAOSTAT's `Flag`, but
# `build_primary_production(.raw_data = )` and the unit-test fixtures hand in
# frames that never saw the pin. One stable shape lets each step assume the
# column and lets the final select demand it with `all_of()` rather than
# quietly selecting nothing, which is what hid whep#1044 for as long as it did.
.ensure_fao_flag <- function(df, flag_col = "fao_flag") {
  if (flag_col %in% names(df)) {
    return(df)
  }
  if (data.table::is.data.table(df)) {
    return(data.table::copy(df)[, (flag_col) := NA_character_])
  }
  dplyr::mutate(df, "{flag_col}" := NA_character_)
}

# Attach folded flags from `src` (the rows before an aggregation) onto `out`
# (the rows after it).
#
# An update-join rather than a `merge()`, for the same reason whep#420 pinned
# the read order: a `merge()` is free to return `out`'s rows in another order,
# and the production build's row order is its own output -- `.dedup_production()`
# restores it from `.I`. Adding a provenance column must not move a row, so the
# flag is written into `out` in place.
#
# Always emits the column, all-`NA` when `src` carries no flag at all, so every
# step of the production chain has one stable shape and the final select can
# demand the column with `all_of()` instead of quietly selecting nothing
# (whep#1044).
.add_folded_fao_flags <- function(
  out,
  src,
  by_cols,
  flag_cols = "fao_flag",
  unflagged = "ignore"
) {
  dt <- data.table::as.data.table(out)
  for (col in flag_cols) {
    dt[, (col) := NA_character_]
    if (col %in% names(src)) {
      folded <- .fold_fao_flag_by(src, by_cols, col, unflagged)
      if (nrow(folded) > 0L) {
        dt[folded, (col) := i.fao_flag_folded, on = by_cols]
      }
    }
  }
  dt
}

# `keep_elements` retains raw FAOSTAT elements the lookup leaves unmapped,
# under their FAOSTAT label. Its only use is the silk chain's "Processed"
# (whep#1251), which `.cbs_silk_mass_basis()` consumes and then removes; by
# default nothing unmapped comes out (whep#811).
#
# `elements` narrows the result to those balance elements, filtered before
# the per-row fixes and the polity aggregation. Every step after the filter is
# row-wise or keyed by element, so the rows kept are the rows a full
# extraction returns for those elements -- at a fraction of the cost. Used by
# the yield chain, which only needs `production` over the whole span
# (whep#834).
.extract_fao <- function(
  pin_alias,
  years = NULL,
  keep_elements = character(),
  elements = NULL,
  sort = TRUE,
  item_codes = NULL
) {
  cb_elements <- c(
    "production",
    "import",
    "export",
    "stock_variation",
    "domestic_supply",
    "food",
    "feed",
    "seed",
    "processing",
    "other_uses",
    "losses",
    "residuals",
    "tourist_consumption",
    keep_elements
  )

  # `.read_input()`'s arrow pushdown only narrows to [min(years), max(years)]
  # (a row-group-level range filter, cheap to push down); apply the exact
  # requested set afterwards so non-contiguous or partial requests do not
  # silently carry the in-between years through (whep#157). Push down column
  # projection and the Element filter into Arrow as well so the yield chain's
  # `elements = "production"` read skips ~90% of rows and 5 unused columns.
  push_elements <- if (!is.null(elements)) {
    .raw_fao_elements(intersect(elements, cb_elements))
  } else {
    .raw_fao_elements(cb_elements)
  }
  read_cols <- c(
    "Item Code",
    "Item",
    "Area",
    "Area Code",
    "Unit",
    "Element",
    "Year",
    "Value",
    "Flag"
  )
  row_filter <- list(list(Element = push_elements))
  if (!is.null(item_codes)) {
    row_filter <- c(
      row_filter,
      list(list("Item Code" = as.numeric(item_codes)))
    )
  }
  dt <- .with_read_pushdown(
    .read_input(pin_alias, years = years, year_col = "Year"),
    col_select = read_cols,
    row_filter = row_filter
  )
  raw_in <- dt
  dt <- .filter_years(dt, years = years)
  data.table::setnames(
    dt,
    c(
      "Item Code",
      "Item",
      "Area",
      "Area Code",
      "Unit",
      "Element",
      "Year",
      "Value"
    ),
    c(
      "item_cbs_code",
      "item_cbs",
      "area",
      "area_code",
      "unit",
      "element",
      "year",
      "value"
    )
  )
  if (!is.null(item_codes)) {
    dt <- dt[as.integer(dt[["item_cbs_code"]]) %in% as.integer(item_codes)]
  }

  # Rename FAOSTAT flag if present
  if ("Flag" %in% names(dt)) {
    data.table::setnames(dt, "Flag", "fao_flag")
  }
  # Keep the original source quantity and unit before any harmonization.
  source_accounts <- .cbs_input_account_records(dt, pin_alias)
  # Before anything normalises the label into an ordinary-looking string.
  .assert_unit_labels(dt$unit, pin_alias)
  dt <- .harmonize_element_names(dt)
  dt <- .normalise_fao_stock_sign(dt, pin_alias)
  if (!is.null(elements)) {
    dt <- dt[element %in% elements]
  }
  dt <- .normalise_units(dt)
  # `item_cbs` still holds FAOSTAT's own item label here, so a "Rice and
  # products" row is the new Food Balances item and is on a paddy basis.
  dt <- .fix_item_codes(dt, paddy_rice_names = .paddy_rice_names("faostat"))
  dt <- dt[element %in% cb_elements]
  cols <- c(
    "area",
    "area_code",
    "item_cbs",
    "item_cbs_code",
    "element",
    "unit",
    "year",
    "value"
  )
  if ("fao_flag" %in% names(dt)) {
    cols <- c(cols, "fao_flag")
  }
  dt <- dt[, cols, with = FALSE]
  target_order <- c(
    "year",
    "area_code",
    "item_cbs_code",
    "item_cbs",
    "element",
    "unit"
  )
  out <- .aggregate_to_polities(
    dt,
    item_cbs,
    item_cbs_code,
    source_label = pin_alias,
    sort_by = if (isTRUE(sort)) target_order else NULL
  )
  # Pin the row order, for the same reason `.extract_cb()` below does and one
  # stage earlier, so the two callers that stop here get it too: the CBS build
  # reads `faostat-cbs-new` and `faostat-trade-totals` through this function
  # and never reaches `.extract_cb()`. `.read_input()` reads the parquet
  # through arrow's multi-threaded scanner, whose row order varies between
  # sessions, and the `by=` aggregation above emits groups in order of first
  # appearance -- so it hands that variation straight on. Measured on the real
  # pins at 1950-1965, `.read_fao_trade()` came back in a different order in
  # every one of three sessions (339,220 rows, same rows, same values,
  # whep#420). The key is the aggregation key, so the order is total.
  if (isTRUE(sort)) {
    need_cols <- intersect(target_order, names(out))
    if (!setequal(need_cols, target_order)) {
      data.table::setorderv(out, need_cols)
    }
  }
  data.table::setattr(out, "source_accounts", source_accounts)
  data.table::setattr(out, "stock_convention", "addition_positive")
  whep_carry_access(out, raw_in)
}

.extract_cb <- function(
  pin_alias,
  years = NULL,
  elements = NULL,
  item_codes = NULL
) {
  dt <- .extract_fao(
    pin_alias,
    years = years,
    elements = elements,
    sort = FALSE,
    item_codes = item_codes
  )
  items <- .items_cbs_bridge()
  # Keyed on the code alone, and the label replaced by the `items_full` one.
  # The new Food Balances write "Cereals, other", "Vegetables, other" and
  # "Fruits, other" where `items_full` writes "Other"; a join that also matched
  # the label dropped every row of those three items, so from 2010 on the CBS
  # kept their production and lost all of their destinies (whep#961). No pin
  # carries one code under two labels, so this cannot merge two items.
  # The merge below drops every code `items_full` does not carry. That has to
  # be a decision, not a side effect: see `.cb_codes_not_carried()`.
  .check_cb_codes_carried(dt, items, pin_alias)
  if (anyDuplicated(items[["item_cbs_code"]]) == 0L) {
    it_idx <- match(dt[["item_cbs_code"]], items[["item_cbs_code"]])
    keep_it <- which(!is.na(it_idx))
    out <- if (length(keep_it) == nrow(dt)) {
      data.table::setDT(as.list(dt))
    } else {
      dt[keep_it]
    }
    data.table::set(
      out,
      j = "item_cbs",
      value = items[["item_cbs"]][it_idx[keep_it]]
    )
    data.table::setcolorder(
      out,
      c(
        "item_cbs_code",
        setdiff(names(out), c("item_cbs_code", "item_cbs")),
        "item_cbs"
      )
    )
  } else {
    dt[, item_cbs := NULL]
    out <- merge(dt, items, by = "item_cbs_code", sort = FALSE)
  }
  # `merge()` drops the source account ledger and the stock-sign marker (whep#412).
  data.table::setattr(out, "source_accounts", attr(dt, "source_accounts"))
  data.table::setattr(out, "stock_convention", attr(dt, "stock_convention"))
  data.table::setattr(
    out,
    "cbs_extract_query",
    list(
      pin_alias = pin_alias,
      all_years = is.null(years),
      years = years,
      elements = elements
    )
  )
  # Pin the row order. Nothing above this line pins one: `.read_input()` reads
  # the parquet through arrow's multi-threaded scanner, whose row order varies
  # between sessions, and neither the `by=` aggregation in
  # `.aggregate_to_polities()` nor `merge(sort = FALSE)` restores one. These
  # four tables travel as the `.cb_extracts` attribute of
  # `build_primary_production()`, so an unpinned order made that published
  # object not `identical()` to itself across sessions -- same rows, same
  # values, different order -- and broke the `identical()` reproducibility
  # control that a change is judged with (whep#747). The key below is unique
  # (it is the aggregation key), so the order is total.
  data.table::setorderv(
    out,
    intersect(
      c("year", "area_code", "item_cbs_code", "item_cbs", "element", "unit"),
      names(out)
    )
  )
  whep_carry_access(out, dt)
}

# The FAOSTAT commodity- and food-balance codes `.extract_cb()` drops on
# purpose, each with the `items_full` item that already holds its mass
# (`carried_by`: the one item `cbs_trade_codes` also books its traded form
# under; NA where there is no single such item -- bran folds into each cereal
# separately -- or no WHEP item at all). FAOSTAT group totals (2900-2999)
# are dropped by their range and are not listed. Any other code `items_full`
# lacks aborts in `.check_cb_codes_carried()`: Meat Meal (2749) lost its whole
# 1961-2013 balance to a silent drop before it was remapped (whep#1450).
#
# Every row below is a second view of mass a carried item already books, so
# taking it as well would count that mass twice (whep#1506). FAOSTAT
# standardises a processed product onto the equation of its originating
# commodity: the product's trade, feed and waste are added to the parent after
# multiplying by the reciprocal of the extraction rate, and for a by-product
# "just one subtraction is necessary" (FAO 2001, Food Balance Sheets: A
# Handbook, ch. IV.1, https://www.fao.org/4/x9892e/x9892e04.htm). WHEP's own
# trade vocabulary (`cbs_trade_codes`) folds the traded forms of the same
# items into the same parents: bran into each cereal, whey, cheese, skimmed
# milk and cream into Milk - Excluding Butter, fish meal into Marine Fish,
# Other, shelled groundnuts into Groundnuts.
#
# Measured on the pins, world 2010:
# * Brans (2600): 153.10 Mt produced, 121.69 Mt fed. Wheat's whole processing
#   destiny is 5.98 Mt against 445.01 Mt of food in grain equivalent, so the
#   bran is milled out of grain the balance books as food. Rice is the
#   exception: WHEP carries it milled (`.rice_milled_extraction_rate()`), so
#   rice bran sits in no WHEP item. FAOSTAT does not split 2600 by cereal, so
#   the rice share cannot be taken alone without inventing one.
# * Whey (2742): 110.63 Mt produced, 80.64 Mt fed, a by-product of the
#   329.60 Mt of whole milk processed. Milk - Excluding Butter (2848) produces
#   714.85 Mt, exactly Milk, Whole, and its 74.42 Mt of feed exceeds whole plus
#   skimmed milk feed (70.02 Mt) by the milk equivalent of the whey fed.
# * Fish Meal (2855): 1.56 Mt produced, 1.84 Mt fed. The fish reduced to it is
#   already the 21.75 Mt live-weight feed destiny of the fish items (18.39
#   Mt of it pelagic); its trade is booked under Marine Fish, Other.
# * Milk, Whole (2738), Milk, Skimmed (2739), Cheese (2741), Cream (2743): the
#   components of Milk - Excluding Butter.
# * Groundnuts (Shelled Eq) (2556), Roots & Tuber Dry Equiv (2815), Sugar,
#   Refined Equiv (2818), Sugar, Raw Equivalent (2827): the same balances on
#   another basis.
# * Infant food (2680, 0.6 Mt of food) and Meat, Aquatic Mammals (2768, under
#   10 kt): no WHEP item. Recorded so the drop is visible, not judged here.
.cb_codes_not_carried <- function() {
  tibble::tribble(
    ~item_cbs_code, ~item,                     ~carried_by,
    2556L,          "Groundnuts (Shelled Eq)", 2552L,
    2600L,          "Brans",                   NA_integer_,
    2680L,          "Infant food",             NA_integer_,
    2738L,          "Milk, Whole",             2848L,
    2739L,          "Milk, Skimmed",           2848L,
    2741L,          "Cheese",                  2848L,
    2742L,          "Whey",                    2848L,
    2743L,          "Cream",                   2848L,
    2768L,          "Meat, Aquatic Mammals",   NA_integer_,
    2815L,          "Roots & Tuber Dry Equiv", NA_integer_,
    2818L,          "Sugar, Refined Equiv",    2542L,
    2827L,          "Sugar, Raw Equivalent",   2542L,
    2855L,          "Fish Meal",               2764L
  )
}

# Abort on a code that `.extract_cb()`'s merge would drop and nobody decided
# to drop. A code arriving in a pin is a vocabulary question with no fill:
# map it in `.fix_item_codes()` or list it in `.cb_codes_not_carried()`.
.check_cb_codes_carried <- function(dt, items, pin_alias) {
  u_codes <- unique(dt[["item_cbs_code"]])
  bad_codes <- u_codes[
    !u_codes %in% items$item_cbs_code &
      !u_codes %in% .cb_codes_not_carried()$item_cbs_code &
      !(u_codes >= 2900 & u_codes < 3000)
  ]
  if (length(bad_codes) == 0L) {
    return(invisible(dt))
  }
  unmapped <- unique(dt[
    item_cbs_code %in% bad_codes,
    .(item_cbs_code, item_cbs)
  ])
  if (nrow(unmapped) == 0L) {
    return(invisible(dt))
  }
  shown <- paste0(unmapped$item_cbs_code, " (", unmapped$item_cbs, ")")
  cli::cli_abort(
    c(
      "{.val {pin_alias}} carries {cli::qty(length(shown))}{?an item code/item codes}
       that {.code items_full} does not: {shown}.",
      "i" = "Map {cli::qty(length(shown))}{?it/them} in
       {.fn .fix_item_codes}, or list {?it/them} with the item that holds
       the mass in {.fn .cb_codes_not_carried}."
    ),
    class = "whep_error_cb_code_unmapped"
  )
}

# -- Processing helpers (from comdat_global) -----------------------------------

.processed_raw <- function(df, cb_processing_eq) {
  src <- if (data.table::is.data.table(df)) {
    df
  } else {
    data.table::setDT(as.list(df))
  }
  keep <- which(src[["element"]] == "processing")
  dt <- src[keep]
  if (!data.table::is.data.table(cb_processing_eq)) {
    cb_processing_eq <- data.table::as.data.table(cb_processing_eq)
  }
  rhs <- cb_processing_eq[!is.na(cb_processing_eq[["Product_fraction"]])]
  data.table::setnames(rhs, "ProcessedItem", "processed_item")
  if ("Value_fraction" %in% names(rhs)) {
    data.table::set(rhs, j = "Value_fraction", value = NULL)
  }

  join_keys <- "processed_item"
  if ("year" %in% names(rhs)) {
    join_keys <- c(join_keys, "year")
  }

  data.table::setnames(dt, "item_cbs", "processed_item")
  dt <- merge(
    dt,
    rhs,
    by = join_keys,
    allow.cartesian = TRUE,
    sort = FALSE
  )
  data.table::set(
    dt,
    j = "value_proc",
    value = dt[["value"]] * dt[["Product_fraction"]]
  )
  data.table::set(dt, j = "element", value = rep("production", nrow(dt)))
  dt
}

.correct_processed <- function(
  processed_df,
  cbs,
  no_data_products = character()
) {
  cb_proc_required <- data.table::as.data.table(whep::cb_processing)
  cb_proc_required <- cb_proc_required[,
    .(required = sum(Required, na.rm = TRUE)),
    by = "item_cbs"
  ]
  cb_proc_required <- cb_proc_required[required > 0]

  proc_dt <- if (data.table::is.data.table(processed_df)) {
    processed_df
  } else {
    data.table::setDT(as.list(processed_df))
  }
  dt <- proc_dt[,
    .(area = area[1L], value_proc = sum(value_proc, na.rm = TRUE)),
    by = c("area_code", "year", "item_cbs", "element")
  ]

  cbs_dt <- if (data.table::is.data.table(cbs)) {
    cbs
  } else {
    data.table::setDT(as.list(cbs))
  }
  if (nrow(dt) > 0L) {
    keep_cbs <- cbs_dt[["element"]] %in%
      unique(dt[["element"]]) &
      cbs_dt[["item_cbs"]] %in% unique(dt[["item_cbs"]])
    cbs_sub <- cbs_dt[which(keep_cbs)]
  } else {
    cbs_sub <- cbs_dt[0L]
  }
  cbs_summary <- cbs_sub[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("area_code", "year", "item_cbs", "element")
  ]
  data.table::set(
    dt,
    j = "required",
    value = cb_proc_required[["required"]][data.table::chmatch(
      dt[["item_cbs"]],
      cb_proc_required[["item_cbs"]]
    )]
  )
  data.table::set(dt, j = "value", value = rep(NA_real_, nrow(dt)))
  if (nrow(cbs_summary) > 0L) {
    dt[
      cbs_summary,
      value := i.value,
      on = c("area_code", "year", "item_cbs", "element")
    ]
  }
  dt[, scaling_raw := value / value_proc]
  dt[scaling_raw == 0, scaling_raw := NA_real_]
  if (any(is.infinite(dt[["scaling_raw"]]))) {
    dt[is.infinite(scaling_raw), scaling_raw := NA_real_]
  }

  # This fill is unbounded along the year axis, and it decides whether a
  # processing output EXISTS, not only what it is worth: with no anchor in the
  # frame at all, `scaling_raw` stays NA and the `scaling` below collapses to 0
  # for every item that is neither `Required` nor a `no_data_product`, so the
  # pathway emits a zero that the `value != 0` filters downstream delete.
  #
  # That makes the frame's year span load-bearing, which is half of whep#833:
  # a year-scoped build hands this function a truncated axis and loses outputs
  # a full-range build keeps. Measured at 2010, the 14 keys the scoped build
  # lost sit 7 to 49 years from their nearest anchor -- Italy's Ricebran Oil is
  # calibrated at 2010 off a single 1961 observation carried forward 49 years.
  # No finite margin reaches that, so a scoped CBS is cut from the full-range
  # build instead; see the whep#833 comment in R/build_cache.R.
  dt <- .fill_linear_dt(
    dt,
    scaling_raw,
    time_col = year,
    .by = c("area_code", "item_cbs", "element"),
    .copy = FALSE
  )
  if (!data.table::is.data.table(dt)) {
    data.table::setDT(dt)
  } else {
    data.table::setalloccol(dt)
  }

  dt[,
    scaling := data.table::fifelse(
      is.na(scaling_raw),
      data.table::fifelse(
        !is.na(required) | item_cbs %in% no_data_products,
        1,
        0
      ),
      data.table::fifelse(
        source_scaling_raw == "Original",
        scaling_raw,
        data.table::fifelse(
          scaling_raw > 5,
          5,
          data.table::fifelse(scaling_raw < 0.2, 0.2, scaling_raw)
        )
      )
    )
  ]
  dt[, value_final := value_proc * scaling]
  whep_carry_access(dt, processed_df, cbs)
}

# -- CBS testing helpers -------------------------------------------------------

# Relative tolerance for "the supply side agrees with `domestic_supply`".
#
# `.reestimate_domestic_supply()` sets `stock_variation` to
# `production + import - export - domestic_supply`, so the residue
# `production + import - export - stock_variation - domestic_supply` is zero
# in exact arithmetic on every row it touched. In binary floating point it is
# not, and the residue is pure rounding noise proportional to the magnitude of
# the terms, bounded by `n * eps * sum(|terms|)` with `n = 5` and
# `eps = 2^-53`, i.e. `5.6e-16` relative.
#
# Measured on real `build_commodity_balances()` runs at 2010-2019 and
# 1990-2009 (1,115,458 wide-row passes through this function): the residue is
# exactly 0 on 99.0% of rows and never exceeds `2.1e-16` of the row's own
# supply magnitude on the rest -- inside the bound above, and one part per
# billion is 2e6 times that ceiling. The nearest residue that is NOT rounding
# noise, across both runs, is `4.8e-3` relative (Mauritania Molasses 2017, a
# 0.47 g row), so the two populations are six orders of magnitude apart and
# the threshold sits in the middle of the gap rather than on either edge.
#
# An absolute tolerance was the alternative -- `5e-5 t`, the effective
# tolerance of the neighbouring `round(balance, 4) == 0` test. It classifies
# those runs identically, but it does not scale: at the largest supply term
# measured (1.79e9 t) the noise bound is already `1e-6 t`, only 50x below it,
# so an absolute threshold degrades as the data grow while a relative one does
# not.
.cbs_supply_agreement_tol <- function() {
  1e-9
}

# Whether a row's supply side reconstructs `domestic_supply` to within
# rounding noise. Compare the residue directly against the scale of its own
# terms: taking it as `ds_destinies - balance` instead subtracts two
# independently accumulated sums, and `round(., 4)` on each does not tolerate
# the difference -- it relocates the knife edge onto a 1e-4 grid, where two
# values a few ulps apart still land on different multiples whenever they
# straddle a midpoint (whep#1111).
.supply_sides_agree <- function(
  production,
  import,
  export,
  stock_variation,
  domestic_supply
) {
  residue <- production +
    import -
    export -
    stock_variation -
    domestic_supply
  scale <- abs(production) +
    abs(import) +
    abs(export) +
    abs(stock_variation) +
    abs(domestic_supply)
  abs(residue) <= .cbs_supply_agreement_tol() * scale
}

.test_cbs <- function(df) {
  dt <- if (data.table::is.data.table(df)) {
    df
  } else {
    data.table::setDT(as.list(df))
  }

  id_cols <- setdiff(names(dt), c("element", "value", "source"))
  wide <- .test_cbs_pivot_wide(dt, id_cols)
  .test_cbs_score(wide, update_multi_type = TRUE)
}

.test_cbs_dcast <- function(dt, id_cols) {
  form <- stats::as.formula(
    paste(paste(id_cols, collapse = " + "), "~ element")
  )
  data.table::dcast(dt, form, value.var = "value", fill = 0)
}

.test_cbs_encode_key <- function(x) {
  if (is.character(x)) {
    u <- unique(x)
    return(list(id = data.table::chmatch(x, u) - 1L, k = length(u)))
  }
  if (is.numeric(x)) {
    rg <- range(x)
    if (all(is.finite(rg)) && max(abs(rg)) < 2e9) {
      span <- as.double(rg[2L]) - as.double(rg[1L]) + 1
      if (span >= 1 && span <= 65536) {
        xi <- if (is.integer(x)) x else as.integer(x)
        if (is.integer(x) || all(xi == x)) {
          n_span <- as.integer(span)
          off <- xi - as.integer(rg[1L]) + 1L
          present <- logical(n_span)
          present[off] <- TRUE
          k <- sum(present)
          if (k == n_span) {
            return(list(id = off - 1L, k = k))
          }
          lut <- integer(n_span)
          lut[present] <- seq_len(k) - 1L
          return(list(id = lut[off], k = k))
        }
      }
    }
  }
  u <- unique(x)
  list(id = match(x, u) - 1L, k = length(u))
}

.test_cbs_dense_groups <- function(dt, id_cols) {
  geo_col <- if ("polity_code" %in% id_cols) {
    "polity_code"
  } else if ("area_code" %in% id_cols) {
    "area_code"
  } else if ("reporting_polity_code" %in% id_cols) {
    "reporting_polity_code"
  } else {
    return(NULL)
  }
  core_cols <- c("year", geo_col, "item_cbs_code")
  if (!all(core_cols %in% id_cols)) {
    return(NULL)
  }
  if (
    anyNA(dt[["year"]]) ||
      anyNA(dt[[geo_col]]) ||
      anyNA(dt[["item_cbs_code"]])
  ) {
    return(NULL)
  }

  ye <- .test_cbs_encode_key(dt[["year"]])
  pe <- .test_cbs_encode_key(dt[[geo_col]])
  ie <- .test_cbs_encode_key(dt[["item_cbs_code"]])
  dom <- as.double(ye$k) * as.double(pe$k) * as.double(ie$k)
  if (dom <= 0 || dom > 15000000) {
    return(NULL)
  }

  key <- (ye$id * pe$k + pe$id) * ie$k + ie$id + 1L
  slot <- integer(as.integer(dom))
  slot[key] <- seq_len(nrow(dt))
  present <- which(slot > 0L)
  rep_idx <- slot[present]
  m <- length(rep_idx)
  slot[present] <- seq_len(m)
  gid <- slot[key]

  extra_cols <- setdiff(id_cols, core_cols)
  for (col in extra_cols) {
    v <- dt[[col]]
    if (!is.atomic(v)) {
      return(NULL)
    }
    ref <- v[rep_idx][gid]
    eq <- v == ref
    if (anyNA(eq)) {
      na_eq <- is.na(eq)
      eq[na_eq] <- is.na(v[na_eq]) & is.na(ref[na_eq])
    }
    if (!all(eq)) {
      return(NULL)
    }
  }
  list(gid = gid, rep_idx = rep_idx, m = m)
}

.test_cbs_group_ids <- function(dt, id_cols) {
  dense <- .test_cbs_dense_groups(dt, id_cols)
  if (!is.null(dense)) {
    return(dense)
  }
  work <- data.table::setDT(as.list(dt)[id_cols])
  work[, (".whep_gid") := .GRP, by = id_cols]
  gid <- work[[".whep_gid"]]
  rep_idx <- if (length(gid) == 1L) {
    1L
  } else {
    which(c(TRUE, gid[-1L] > cummax(gid[-length(gid)])))
  }
  list(gid = gid, rep_idx = rep_idx, m = length(rep_idx))
}

.test_cbs_pivot_wide <- function(dt, id_cols) {
  if (length(id_cols) == 0L) {
    return(.test_cbs_dcast(dt, id_cols))
  }
  if (nrow(dt) == 0L) {
    return(dt[, id_cols, with = FALSE])
  }

  elem_raw <- dt[["element"]]
  elem <- if (is.factor(elem_raw)) as.character(elem_raw) else elem_raw
  if (!is.character(elem) || anyNA(elem)) {
    return(.test_cbs_dcast(dt, id_cols))
  }

  grp <- .test_cbs_group_ids(dt, id_cols)
  gid <- grp$gid
  m <- grp$m

  std_el <- c(
    "domestic_supply",
    "export",
    "feed",
    "food",
    "import",
    "other_uses",
    "processing",
    "processing_primary",
    "production",
    "seed",
    "stock_variation"
  )
  el_id <- data.table::chmatch(elem, std_el, nomatch = 0L)
  if (all(el_id > 0L)) {
    u_el <- std_el
  } else {
    u_el <- sort(unique(elem))
    el_id <- data.table::chmatch(elem, u_el)
  }
  f_el <- structure(el_id, levels = u_el, class = "factor")
  el_pos <- split.default(seq_len(nrow(dt)), f_el)
  val <- as.double(dt[["value"]])

  wide <- dt[grp$rep_idx, id_cols, with = FALSE]
  seen <- integer(m)
  for (k in seq_along(u_el)) {
    pos <- el_pos[[k]]
    if (length(pos) == 0L) {
      data.table::set(wide, j = u_el[k], value = numeric(m))
      next
    }
    g <- gid[pos]
    seen[g] <- pos
    if (!all(seen[g] == pos)) {
      return(.test_cbs_dcast(dt, id_cols))
    }
    v <- numeric(m)
    v[g] <- val[pos]
    data.table::set(wide, j = u_el[k], value = v)
  }
  wide
}

.test_cbs_multi_type <- function(dt) {
  items_prod <- data.table::as.data.table(whep::items_prod_full)
  prim_double <- data.table::as.data.table(whep::primary_double)
  pd_sub <- prim_double[is.na(Item_area)]
  pd_sub <- merge(
    pd_sub,
    items_prod,
    by = "item_prod",
    all.x = TRUE,
    sort = FALSE
  )
  pd_sub <- pd_sub[, .(item_cbs_code, Multi_type)]
  if (anyDuplicated(pd_sub[["item_cbs_code"]]) == 0L) {
    mt <- pd_sub[["Multi_type"]][match(
      dt[["item_cbs_code"]],
      pd_sub[["item_cbs_code"]]
    )]
    mt[is.na(mt)] <- "Single"
    data.table::set(dt, j = "multi_type", value = mt)
    return(dt)
  }
  dt <- merge(dt, pd_sub, by = "item_cbs_code", all.x = TRUE, sort = FALSE)
  mt <- data.table::fifelse(
    is.na(dt[["Multi_type"]]),
    "Single",
    dt[["Multi_type"]]
  )
  data.table::set(dt, j = "multi_type", value = mt)
  data.table::set(dt, j = "Multi_type", value = NULL)
  dt
}

.test_cbs_score <- function(dt, update_multi_type = TRUE) {
  expected_elements <- c(
    "domestic_supply",
    "production",
    "import",
    "export",
    "stock_variation",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses"
  )
  missing_elements <- setdiff(expected_elements, names(dt))
  for (col in missing_elements) {
    data.table::set(dt, j = col, value = numeric(nrow(dt)))
  }

  prod_v <- dt[["production"]]
  imp_v <- dt[["import"]]
  exp_v <- dt[["export"]]
  sv_v <- dt[["stock_variation"]]
  ds_v <- dt[["domestic_supply"]]
  food_v <- dt[["food"]]
  feed_v <- dt[["feed"]]
  seed_v <- dt[["seed"]]
  proc_v <- dt[["processing"]]
  pp_v <- dt[["processing_primary"]]
  oth_v <- dt[["other_uses"]]

  ds_dest <- round(
    ds_v - food_v - feed_v - seed_v - proc_v - pp_v - oth_v,
    4
  )
  bal <- round(
    prod_v +
      imp_v -
      exp_v -
      sv_v -
      food_v -
      feed_v -
      seed_v -
      proc_v -
      pp_v -
      oth_v,
    4
  )
  bal2 <- round(prod_v + imp_v - exp_v - sv_v - ds_v, 4)
  agrees <- .supply_sides_agree(prod_v, imp_v, exp_v, sv_v, ds_v)

  data.table::set(dt, j = "ds_destinies", value = ds_dest)
  data.table::set(dt, j = "balance", value = bal)
  data.table::set(dt, j = "balance2", value = bal2)

  if (update_multi_type) {
    dt <- .test_cbs_multi_type(dt)
  }

  mt <- dt[["multi_type"]]
  not_single <- mt != "Single"
  if (anyNA(not_single)) {
    dest_rep <- data.table::fifelse(
      not_single,
      "none",
      data.table::fifelse(agrees, "default_prone", "none")
    )
    chk <- data.table::fifelse(not_single, agrees, bal == 0)
  } else {
    dest_rep <- rep("default_prone", length(mt))
    is_none <- not_single | !agrees
    dest_rep[which(is_none)] <- "none"
    na_ag <- !not_single & is.na(agrees)
    if (any(na_ag)) {
      dest_rep[na_ag] <- NA_character_
    }
    chk <- bal == 0
    if (any(not_single)) {
      chk[not_single] <- agrees[not_single]
    }
  }

  data.table::set(dt, j = "destiny_replacement", value = dest_rep)
  data.table::set(dt, j = "check", value = chk)
  dt
}

.untest_cbs <- function(df) {
  dt <- data.table::setDT(as.list(df))

  # Remove test columns
  drop_cols <- intersect(
    c(
      "ds_destinies",
      "balance",
      "balance2",
      "multi_type",
      "default_destiny",
      "destiny_replacement",
      "check"
    ),
    names(dt)
  )
  if (length(drop_cols) > 0L) {
    dt[, (drop_cols) := NULL]
  }

  # Identify element columns to melt (those that were pivoted wider)
  element_cols <- c(
    "domestic_supply",
    "export",
    "feed",
    "food",
    "import",
    "other_uses",
    "processing",
    "processing_primary",
    "production",
    "seed",
    "stock_variation"
  )
  measure_cols <- intersect(element_cols, names(dt))
  out <- data.table::melt(
    dt,
    measure.vars = measure_cols,
    variable.name = "element",
    value.name = "value"
  )
  whep_carry_access(out, df)
}

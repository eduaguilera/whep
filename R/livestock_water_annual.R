#' Validate annual livestock consumption against cohort exposure.
#'
#' @description
#' Adapt extensive direct-water quantities to an annual consumption ledger,
#' matching an independently supplied cohort inventory before any aggregation.
#' Drinking requirements and free drinking intake remain distinct from net
#' consumptive blue water. FAO (2019), *Water use of livestock production
#' systems and supply chains*, sections 4.5.4–4.5.5, distinguishes supplied,
#' returned and evaporated water (ISBN 978-92-5-131713-6). No return fraction,
#' animal-day exposure, year or territory is inferred by this adapter.
#'
#' Source and inventory scope declarations are attestations, not proof of
#' applicability or completeness. The inventory must enumerate all cohorts
#' for the stated target scope independently of rate availability. Annual
#' snapshot heads are not automatically annual animal-days. This function
#' preserves canonical identities and does not aggregate compatibility buckets.
#'
#' @param ledger Tibble of extensive water quantities, for example from
#'   [calculate_livestock_water()]. It must carry the inventory matching
#'   columns below, `quantity_basis`, `consumption_m3`,
#'   `coverage_direct_water`, `consumption_source`, `consumption_basis`,
#'   `water_origin`, `consumption_boundary` and `boundary_source`.
#'   Eligible quantities have complete drinking/service coverage, known
#'   nonnegative consumption, `water_origin = "surface_or_groundwater"`,
#'   and `consumption_boundary = "net_freshwater_consumption"`, describing
#'   withdrawals less returns to the same relevant freshwater system and
#'   assessment interval. A directly supplied `"net_consumptive_blue_water"`
#'   quantity requires its own consumption provenance. A `"withdrawal"`
#'   ledger additionally requires drinking/service volumes and explicit
#'   fractions, whose calculation must match the supplied consumption.
#'   Requirement and intake rows can be retained under partial coverage but
#'   never become consumptive water. Unknown metadata may be supplied as NA.
#' @param inventory Tibble unique by `exposure_id`, with `year`, canonical
#'   `reporting_polity_code`, `item_cbs_code`, `cohort`, `production_system`,
#'   `animal_days`, `period_start`, `period_end`, `inventory_source`, and
#'   `inventory_scope`. Dates must be Date vectors within the single declared
#'   calendar year. Each ledger ID must match these identity/exposure columns
#'   exactly; missing ledger IDs remain visible as missing exposure. Inventory
#'   metadata are retained in the `exposure_inventory` attribute.
#' @param coverage `"abort"` requires eligible quantities for every inventory
#'   row. `"partial"` warns and retains all inventory rows, with unknown
#'   `impact_u` for uncovered rows. It does not declare a complete footprint.
#' @return A tibble retaining ledger fields and inventory identities, with
#'   `coverage_status`, `impact_u` (eligible consumptive cubic metres only),
#'   `impact_quantity_basis`, `method_livestock_water` and `polity_year_basis`.
#'   The source ledger and independent inventory are retained as attributes,
#'   excluding the unrelated derived CBS extract cache (`.cb_extracts`).
#'   Source provenance columns and other attributes are preserved.
#'   Structural mismatches
#'   and invalid annual scope always abort, even under partial coverage.
#' @export
#' @examples
#' # Entirely illustrative quantities, not observed farm data.
#' identity <- tibble::tibble(year = 2000L, area_code = 203L) |>
#'   add_polity_code()
#' inventory <- tibble::tibble(
#'   exposure_id = "illustrative", year = 2000L,
#'   reporting_polity_code = identity$polity_code, item_cbs_code = 960L,
#'   cohort = "lactating", production_system = "illustrative",
#'   animal_days = 100, period_start = as.Date("2000-01-01"),
#'   period_end = as.Date("2000-12-31"), inventory_source = "Toy inventory",
#'   inventory_scope = "Toy herd with one cohort"
#' )
#' ledger <- dplyr::mutate(
#'   inventory, quantity_basis = "net_consumptive_blue_water",
#'   consumption_m3 = 3, coverage_direct_water = "complete",
#'   consumption_source = "Toy water balance", consumption_basis = "assumed",
#'   water_origin = "surface_or_groundwater",
#'   consumption_boundary = "net_freshwater_consumption",
#'   boundary_source = "Toy matched supply and returns"
#' )
#' as_annual_livestock_water(ledger, inventory)
as_annual_livestock_water <- function(
  ledger,
  inventory,
  coverage = c("abort", "partial")
) {
  coverage <- rlang::arg_match(coverage)
  ledger <- .annual_water_uncache(ledger)
  inventory <- .annual_water_uncache(inventory)
  keys <- c(
    "exposure_id",
    "year",
    "reporting_polity_code",
    "item_cbs_code",
    "cohort",
    "production_system",
    "animal_days",
    "period_start",
    "period_end"
  )
  .annual_water_scope(ledger, keys)
  .annual_water_scope(inventory, keys)
  .annual_water_labels(inventory, c("inventory_source", "inventory_scope"))
  polity_basis <- .annual_water_polity(inventory, basis_only = TRUE)
  inv_in_led <- .annual_water_match_idx(ledger, inventory, keys)
  .annual_water_columns(
    ledger,
    c(
      "quantity_basis",
      "consumption_m3",
      "coverage_direct_water",
      "consumption_source",
      "consumption_basis",
      "water_origin",
      "consumption_boundary",
      "boundary_source"
    )
  )
  reserved <- c(
    "impact_u",
    "impact_quantity_basis",
    "coverage_status",
    "method_livestock_water",
    "polity_year_basis",
    ".record_present"
  )
  if (length(intersect(names(ledger), reserved))) {
    .annual_water_abort("Generated annual-water columns already exist.")
  }
  out <- .annual_water_join_status(
    inventory = inventory,
    polity_basis = polity_basis,
    ledger = ledger,
    keys = keys,
    inv_in_led = inv_in_led,
    coverage = coverage
  )
  out <- whep_carry_access(out, ledger, inventory)
  attr(out, "exposure_inventory") <- inventory
  attr(out, "source_water_ledger") <- ledger
  out
}

.annual_water_uncache <- function(data) {
  # This derived CBS cache can hold global tables unrelated to these exposures.
  # Retain the actual ledger and its provenance, not duplicated cache payloads.
  if (data.table::is.data.table(data)) {
    data <- data.table::copy(data)
    if (!is.null(attr(data, ".cb_extracts"))) {
      data.table::setattr(data, ".cb_extracts", NULL)
    }
    return(data)
  }
  if (!is.null(attr(data, ".cb_extracts"))) {
    attr(data, ".cb_extracts") <- NULL
  }
  data
}

.annual_water_scope <- function(data, keys) {
  .annual_water_columns(data, keys, "whep_annual_water_scope")
  .annual_water_labels(
    data,
    c(
      "exposure_id",
      "reporting_polity_code",
      "cohort",
      "production_system"
    )
  )
  ps <- data[["period_start"]]
  pe <- data[["period_end"]]
  dates <- inherits(ps, "Date") && inherits(pe, "Date")
  year <- data[["year"]]
  valid <- is.numeric(year) && all(is.finite(year) & year == trunc(year))
  has_na <- any(vapply(keys, \(k) anyNA(data[[k]]), logical(1L)))
  if (!dates || !valid || has_na) {
    .annual_water_abort(
      "Declare resolved annual identities and Date intervals.",
      "whep_annual_water_scope"
    )
  }
  if (nrow(data) > 0L) {
    u_yr <- unique(year)
    if (min(u_yr) >= 1000 && max(u_yr) <= 9999) {
      u_int <- as.integer(u_yr)
      yr_lo <- unclass(as.Date(sprintf("%04d-01-01", u_int)))
      yr_hi <- unclass(as.Date(sprintf("%04d-12-31", u_int)))
      y_idx <- match(year, u_yr)
      ps_day <- floor(as.double(unclass(ps)))
      pe_day <- floor(as.double(unclass(pe)))
      within <- ps_day >= yr_lo[y_idx] &
        ps_day <= yr_hi[y_idx] &
        pe_day >= yr_lo[y_idx] &
        pe_day <= yr_hi[y_idx] &
        ps <= pe
    } else {
      yr_chr <- as.character(year)
      within <- format(ps, "%Y") == yr_chr &
        format(pe, "%Y") == yr_chr &
        ps <= pe
    }
    if (!all(within)) {
      .annual_water_abort(
        "Exposure intervals must lie in the declared year.",
        "whep_annual_water_scope"
      )
    }
  }
  .annual_water_numbers(data[["animal_days"]])
  .annual_water_numbers(data[["item_cbs_code"]])
}

.annual_water_match <- function(ledger, inventory, keys) {
  .annual_water_match_idx(ledger, inventory, keys)
  invisible(NULL)
}

.annual_water_match_idx <- function(ledger, inventory, keys) {
  led_id <- ledger[["exposure_id"]]
  inv_id <- inventory[["exposure_id"]]
  if (anyDuplicated(led_id) > 0L || anyDuplicated(inv_id) > 0L) {
    .annual_water_abort(
      "Exposure IDs must be unique and match inventory identity and exposure.",
      "whep_annual_water_identity"
    )
  }
  led_in_inv <- data.table::chmatch(led_id, inv_id)
  if (anyNA(led_in_inv)) {
    .annual_water_abort(
      "Exposure IDs must be unique and match inventory identity and exposure.",
      "whep_annual_water_identity"
    )
  }
  if (length(led_in_inv) > 0L) {
    for (col in keys[-1L]) {
      if (any(ledger[[col]] != inventory[[col]][led_in_inv])) {
        .annual_water_abort(
          "Exposure IDs must be unique and match inventory identity and exposure.",
          "whep_annual_water_identity"
        )
      }
    }
  }
  inv_in_led <- rep(NA_integer_, length(inv_id))
  inv_in_led[led_in_inv] <- seq_along(led_in_inv)
  inv_in_led
}

.annual_water_polity_cache <- new.env(parent = emptyenv())

.annual_water_polity <- function(data, basis_only = FALSE) {
  pol_col <- data[["reporting_polity_code"]]
  yr_col <- data[["year"]]
  n <- length(pol_col)
  if (n == 0L) {
    basis <- character(0L)
  } else {
    cw_body <- body(.polity_crosswalk)
    open_body <- body(.open_polity_codes)
    hit <- !is.null(.annual_water_polity_cache$table) &&
      identical(.annual_water_polity_cache$polities, polities) &&
      identical(.annual_water_polity_cache$crosswalk, polity_area_crosswalk) &&
      identical(.annual_water_polity_cache$cw_body, cw_body) &&
      identical(.annual_water_polity_cache$open_body, open_body)
    if (hit) {
      tbl <- .annual_water_polity_cache$table
    } else {
      codes <- polities[["polity_code"]]
      reported <- .polity_crosswalk(include_unmapped = FALSE) |>
        tibble::as_tibble() |>
        dplyr::filter(!is.na(.data$map_year_end)) |>
        dplyr::summarise(
          map_year_end = max(.data$map_year_end),
          .by = "polity_code"
        )
      rep_max <- reported[["map_year_end"]][data.table::chmatch(
        codes,
        reported[["polity_code"]]
      )]
      open_codes <- .open_polity_codes()
      is_open <- data.table::chmatch(codes, open_codes, nomatch = 0L) > 0L
      tbl <- list(
        codes = codes,
        start_year = polities[["start_year"]],
        end = .polity_join_end_year(
          polities[["end_year"]],
          NA_integer_,
          is_open
        ),
        reporting_end = .polity_join_end_year(
          polities[["end_year"]],
          rep_max,
          is_open
        ),
        bad_status = polities[["wiki_status"]] %in% c("retired", "superseded")
      )
      .annual_water_polity_cache$polities <- polities
      .annual_water_polity_cache$crosswalk <- polity_area_crosswalk
      .annual_water_polity_cache$cw_body <- cw_body
      .annual_water_polity_cache$open_body <- open_body
      .annual_water_polity_cache$table <- tbl
    }
    u_pol <- unique(pol_col)
    u_idx <- data.table::chmatch(u_pol, tbl$codes)
    if (anyNA(u_idx) || any(tbl$bad_status[u_idx])) {
      .annual_water_abort(
        "Annual water requires a current canonical polity.",
        "whep_annual_water_polity"
      )
    }
    p_map <- data.table::chmatch(pol_col, u_pol)
    u_start <- tbl$start_year[u_idx]
    u_end <- tbl$end[u_idx]
    u_rep_end <- tbl$reporting_end[u_idx]
    valid <- yr_col >= u_start[p_map] & yr_col < u_rep_end[p_map]
    if (anyNA(valid) || !all(valid)) {
      .annual_water_abort(
        "Annual water requires a current canonical polity.",
        "whep_annual_water_polity"
      )
    }
    basis <- rep("declared_reporting_year", n)
    cmp <- yr_col < u_end[p_map]
    basis[cmp] <- "territorial_period"
    basis[is.na(cmp)] <- NA_character_
  }
  if (isTRUE(basis_only)) {
    return(basis)
  }
  out <- if (data.table::is.data.table(data)) {
    as.list(data.table::copy(data))
  } else {
    as.list(data)
  }
  out[["polity_year_basis"]] <- basis
  whep_carry_access(tibble::new_tibble(out, nrow = nrow(data)), data)
}

.annual_water_join_status <- function(
  inventory,
  polity_basis,
  ledger,
  keys,
  inv_in_led,
  coverage
) {
  n <- nrow(inventory)
  extra_cols <- setdiff(names(ledger), keys)
  out_cols <- vector("list", length(keys) + 1L + length(extra_cols) + 4L)
  names(out_cols) <- c(
    keys,
    "polity_year_basis",
    extra_cols,
    "coverage_status",
    "impact_u",
    "impact_quantity_basis",
    "method_livestock_water"
  )
  for (col in keys) {
    a <- inventory[[col]]
    b <- ledger[[col]]
    if (identical(class(a), class(b)) && identical(typeof(a), typeof(b))) {
      out_cols[[col]] <- a
    } else {
      ptype <- vctrs::vec_ptype2(a, b)
      out_cols[[col]] <- vctrs::vec_cast(a, ptype)
    }
  }
  out_cols[["polity_year_basis"]] <- polity_basis
  exact_ord <- identical(inv_in_led, seq_len(n))
  for (col in extra_cols) {
    v <- ledger[[col]]
    if (exact_ord) {
      out_cols[[col]] <- v
    } else if (is.atomic(v)) {
      out_cols[[col]] <- v[inv_in_led]
    } else {
      out_cols[[col]] <- vctrs::vec_slice(v, inv_in_led)
    }
  }
  .annual_water_compute_status(
    out_cols = out_cols,
    present = !is.na(inv_in_led),
    n = n,
    coverage = coverage
  )
}

.annual_water_status <- function(data, coverage) {
  n <- nrow(data)
  keep_names <- setdiff(names(data), ".record_present")
  out_cols <- lapply(keep_names, \(k) data[[k]])
  names(out_cols) <- keep_names
  out <- .annual_water_compute_status(
    out_cols = out_cols,
    present = !is.na(data[[".record_present"]]),
    n = n,
    coverage = coverage
  )
  whep_carry_access(out, data)
}

.annual_water_compute_status <- function(out_cols, present, n, coverage) {
  cons <- out_cols[["consumption_m3"]]
  .annual_water_numbers(cons, allow_na = TRUE)
  q_basis <- out_cols[["quantity_basis"]]
  withdrawal <- which(q_basis == "withdrawal" & !is.na(cons))
  if (length(withdrawal) > 0L) {
    .annual_water_withdrawal_idx(out_cols, withdrawal)
  }
  provenance <- .annual_water_known(out_cols[["consumption_source"]]) &
    .annual_water_known(out_cols[["consumption_basis"]]) &
    .annual_water_known(out_cols[["boundary_source"]])
  cov_dw <- out_cols[["coverage_direct_water"]]
  w_orig <- out_cols[["water_origin"]]
  c_bnd <- out_cols[["consumption_boundary"]]

  status <- rep("matched", n)
  status[is.na(cons)] <- "missing_consumption"
  bad_bnd <- is.na(c_bnd) |
    c_bnd != "net_freshwater_consumption" |
    !provenance
  status[bad_bnd] <- "unresolved_boundary"
  bad_orig <- is.na(w_orig) | w_orig != "surface_or_groundwater"
  status[bad_orig] <- "incompatible_origin"
  bad_cov <- is.na(cov_dw) | cov_dw != "complete"
  status[bad_cov] <- "incomplete_components"
  bad_qb <- is.na(q_basis) |
    (q_basis != "withdrawal" & q_basis != "net_consumptive_blue_water")
  status[bad_qb] <- "incompatible_quantity"
  status[!present] <- "missing_exposure"

  is_matched <- status == "matched"
  impact_u <- rep(NA_real_, n)
  impact_u[is_matched] <- as.double(cons[is_matched])
  impact_qb <- rep(NA_character_, n)
  impact_qb[is_matched] <- "net_consumptive_blue_water"

  out_cols[["coverage_status"]] <- status
  out_cols[["impact_u"]] <- impact_u
  out_cols[["impact_quantity_basis"]] <- impact_qb
  out_cols[["method_livestock_water"]] <- rep(
    "supplied_annual_consumption",
    n
  )

  missing <- sum(!is_matched)
  if (missing > 0L) {
    text <- "Annual livestock consumption does not cover {missing} exposure(s)."
    if (coverage == "abort") {
      .annual_water_abort(text, "whep_annual_water_coverage")
    }
    cli::cli_warn(text, class = "whep_annual_water_partial")
  }
  tibble::new_tibble(out_cols, nrow = n)
}

.annual_water_withdrawal <- function(data) {
  .annual_water_withdrawal_idx(data, seq_len(nrow(data)))
}

.annual_water_withdrawal_idx <- function(data, idx) {
  columns <- c(
    "drinking_m3",
    "service_m3",
    "drinking_fraction",
    "service_fraction"
  )
  .annual_water_columns(data, columns)
  drink_m3 <- data[["drinking_m3"]][idx]
  serv_m3 <- data[["service_m3"]][idx]
  drink_f <- data[["drinking_fraction"]][idx]
  serv_f <- data[["service_fraction"]][idx]
  cons <- data[["consumption_m3"]][idx]
  .annual_water_numbers(drink_m3)
  .annual_water_numbers(serv_m3)
  .annual_water_numbers(drink_f)
  .annual_water_numbers(serv_f)
  calculated <- drink_m3 * drink_f + serv_m3 * serv_f
  if (
    any(drink_f > 1 | serv_f > 1) ||
      any(!is.na(cons) & cons != calculated)
  ) {
    .annual_water_abort("Consumption must match explicit withdrawal fractions.")
  }
}

.annual_water_known_vec <- function(value) {
  ok <- !is.na(value)
  if (!any(ok)) {
    return(ok)
  }
  need_trim <- ok & !grepl("^[!-~]", value, perl = TRUE, useBytes = TRUE)
  if (any(need_trim)) {
    ok[need_trim] <- nzchar(stringr::str_trim(value[need_trim]))
  }
  ok
}

.annual_water_known <- function(value) {
  if (!is.character(value)) {
    return(rep(FALSE, length(value)))
  }
  n <- length(value)
  if (n == 0L) {
    return(logical(0L))
  }
  if (n > 64L) {
    u <- unique(value)
    if (length(u) < n %/% 2L) {
      ok_u <- .annual_water_known_vec(u)
      if (all(ok_u)) {
        return(rep(TRUE, n))
      }
      if (!any(ok_u)) {
        return(rep(FALSE, n))
      }
      return(ok_u[data.table::chmatch(value, u)])
    }
  }
  .annual_water_known_vec(value)
}

.annual_water_labels <- function(data, columns) {
  .annual_water_columns(data, columns)
  if (nrow(data) == 0L) {
    return(invisible(NULL))
  }
  vals <- lapply(columns, \(k) data[[k]])
  is_chr <- vapply(vals, is.character, logical(1L))
  if (!all(is_chr)) {
    if (!all(.annual_water_known(unlist(vals, use.names = FALSE)))) {
      .annual_water_abort(
        "Annual scope and inventory source labels are required."
      )
    }
    return(invisible(NULL))
  }
  for (v in vals) {
    if (length(v) > 64L) {
      u <- unique(v)
      if (length(u) < length(v) %/% 2L) {
        if (!all(.annual_water_known_vec(u))) {
          .annual_water_abort(
            "Annual scope and inventory source labels are required."
          )
        }
        next
      }
    }
    if (!all(.annual_water_known_vec(v))) {
      .annual_water_abort(
        "Annual scope and inventory source labels are required."
      )
    }
  }
}

.annual_water_columns <- function(
  data,
  columns,
  class = "whep_annual_water_input"
) {
  if (!all(rlang::has_name(data, columns))) {
    .annual_water_abort("Required annual-water columns are missing.", class)
  }
}

.annual_water_numbers <- function(value, allow_na = FALSE) {
  if (!is.numeric(value)) {
    .annual_water_abort("Annual quantities must be nonnegative finite numbers.")
  }
  if (length(value) == 0L) {
    return(invisible(NULL))
  }
  bad <- if (allow_na) {
    !is.finite(value) & !(is.na(value) & !is.nan(value))
  } else {
    !is.finite(value)
  }
  if (any(bad) || any(value < 0, na.rm = allow_na)) {
    .annual_water_abort("Annual quantities must be nonnegative finite numbers.")
  }
}

.annual_water_abort <- function(message, class = "whep_annual_water_input") {
  cli::cli_abort(message, class = class, .envir = rlang::caller_env())
}

# The one within-polity crop placement the nitrogen and the soil carbon chains
# share (whep#1002). A crop's polity total reaches cells by the same weights
# whichever chain carries it, so the carbon a crop returns to a cell and the
# nitrogen it receives there are spread alike:
#
# - a polity-crop the spatialization engine places ([build_gridded_landuse()]
#   on the pinned spatialization inputs and the run's cell support, year by
#   year) takes the engine's harvested-area shares;
# - a fodder crop the engine leaves out (whep#1372) takes the fodder layer's
#   shares, as build_soil_carbon_inputs() places it under its default
#   fodder-pattern rule for unspatialized crops;
# - any other polity-crop is spread over the polity's cropland, each cell
#   weighted by its share of the polity's engine crop area
#   (.sci_cropland_weights()).
#
# The weights are built by the carbon chain's own helpers, so the two chains
# cannot drift apart again. `data$crop_allocation` supplies them pre-built (a
# list with `weights` and `fallback`, each carrying `year`), which is how a
# run builds them once and every term reads the same table; it may carry
# `share`, the name of the polity share of the cell it was built on.

# Native supplied allocations use reporting_polity_code (or the producer's
# polity_code alias) as geography; no numeric geography is required. Legacy
# area_code remains supported only across unambiguous adapter boundaries.
# Building native weights including fodder/support and the remaining public
# carbon/manure/land consumers is a separate migration under #1483/#458.
#
# The allocation for `years` on the cell support `cell_polity`: a list of
# `weights` (`lon`, `lat`, `area_code`, integer `item_prod_code`, `year`,
# `crop_area_ha`, `area_weight` summing to 1 per polity-crop-year) and
# `fallback` (`lon`, `lat`, `area_code`, `year`, `cropland_weight` summing to
# 1 per polity-year), and `share`, the polity share of the cell the support
# carried (`cell_polity`'s own name for it, as .normalize_country_grid()
# picks it, unless the caller names it). A built allocation goes through the
# same checks as a supplied one.
.crop_allocation <- function(years, cell_polity, data = list(), share = NULL) {
  .crop_alloc_check_years(years)

  if (!is.null(data$crop_allocation)) {
    return(.crop_allocation_check(data$crop_allocation, years))
  }
  .crop_alloc_legacy_check(data$gridded_crops)
  inputs <- data$engine_inputs %||% .sci_read_engine_inputs()
  fodder <- data$fodder_patterns %||% .sci_read_fodder_patterns()
  parts <- purrr::map(sort(unique(as.integer(years))), \(yr) {
    .crop_allocation_year(yr, cell_polity, inputs, fodder, data$gridded_crops)
  })
  list(
    weights = dplyr::bind_rows(purrr::map(parts, "weights")),
    fallback = dplyr::bind_rows(purrr::map(parts, "fallback")),
    share = share %||% .crop_allocation_share(cell_polity)
  ) |>
    .crop_allocation_check(years, supplied = FALSE)
}

# The polity share of the cell a support carries, by its own name: a support
# .normalize_country_grid() has copied into `cell_area_frac` keeps the column
# the copy was taken from, and that is the name recorded.
.crop_allocation_share <- function(cell_polity) {
  shares <- intersect(.polity_share_cols(), names(cell_polity))
  c(setdiff(shares, "cell_area_frac"), shares)[1]
}

# The static crop-pattern layer is not read by the nitrogen chain, which
# places every crop by the crop allocation. Handed in, it would be ignored
# while the allocation is read from the pins in its place, so the caller
# would get a different geography from the one they supplied without being
# told: refused, as build_soil_carbon_inputs() refuses it under its engine
# weights (.sci_check_weight_layers()).
.crop_alloc_refuse_patterns <- function(data, fn) {
  if (is.null(data$crop_patterns)) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.code data$crop_patterns} is the static crop-pattern layer, which
       {.fn {fn}} does not read.",
      i = "Crops are placed by the crop allocation the soil carbon inputs
           share (whep#1002): supply {.code data$crop_allocation}, or
           {.code data$gridded_crops} or {.code data$engine_inputs} to build
           it from."
    ),
    class = "whep_crop_allocation_static_layer"
  )
}

# One year of the allocation, through the carbon chain's own weight builders.
.crop_allocation_year <- function(yr, cell_polity, inputs, fodder, gridded) {
  layer <- gridded %||% .sci_engine_crops(yr, cell_polity, inputs)
  crops <- layer |>
    dplyr::filter(.data$year == yr) |>
    .sci_spatialized_weights()
  w <- .sci_support_weights(
    crops,
    "fodder_pattern",
    list(country_grid = cell_polity, fodder_patterns = fodder)
  )
  list(
    weights = w$weights |>
      dplyr::mutate(
        item_prod_code = .as_integer_quiet(.data$item_prod_code),
        year = yr
      ),
    fallback = dplyr::mutate(w$fallback, year = yr)
  )
}

# An allocation must hold both tables and carry weights that sum to 1 within
# each group, and a supplied one must cover the years asked for: a partial
# table would leave a crop's nitrogen with no cells while its polity total
# still reconciled. A built one may hold no row in a year the engine placed
# nothing in; the term spreading onto it refuses that with its own message.
.crop_allocation_check <- function(allocation, years, supplied = TRUE) {
  .crop_alloc_check_years(years)

  w_in <- allocation$weights
  fb_in <- allocation$fallback
  paired <- .crop_alloc_pair(w_in, fb_in)
  w_src <- paired$table
  fb_src <- paired$reference
  geo <- .crop_alloc_key(w_src)
  .check_columns(
    w_src,
    c("lon", "lat", geo, "item_prod_code", "year", "area_weight"),
    "crop_allocation$weights"
  )
  .check_columns(
    fb_src,
    c("lon", "lat", geo, "year", "cropland_weight"),
    "crop_allocation$fallback"
  )

  if (data.table::is.data.table(w_src)) {
    w_src <- data.table::copy(w_src)
  }
  if (data.table::is.data.table(fb_src)) {
    fb_src <- data.table::copy(fb_src)
  }
  w_cols <- as.list(w_src)
  attr(w_cols, ".internal.selfref") <- NULL
  if (!is.integer(w_cols$item_prod_code)) {
    w_cols$item_prod_code <- .as_integer_quiet(w_cols$item_prod_code)
  }
  if (!is.integer(w_cols$year)) {
    w_cols$year <- as.integer(w_cols$year)
  }
  fb_cols <- as.list(fb_src)
  attr(fb_cols, ".internal.selfref") <- NULL
  if (!is.integer(fb_cols$year)) {
    fb_cols$year <- as.integer(fb_cols$year)
  }
  if (identical(geo, "area_code")) {
    if (!is.integer(w_cols[[geo]])) {
      w_cols[[geo]] <- as.integer(w_cols[[geo]])
    }
    if (!is.integer(fb_cols[[geo]])) {
      fb_cols[[geo]] <- as.integer(fb_cols[[geo]])
    }
  }
  weights <- whep_carry_access(
    tibble::new_tibble(w_cols, nrow = nrow(w_src)),
    w_in
  )
  fallback <- whep_carry_access(
    tibble::new_tibble(fb_cols, nrow = nrow(fb_src)),
    fb_in
  )
  absent <- setdiff(as.integer(years), fallback$year)
  if (supplied && length(absent) > 0L) {
    cli::cli_abort(
      "{.code data$crop_allocation} covers no year {.val {absent}}.",
      class = c("whep_crop_allocation", "whep_absent_input")
    )
  }
  .crop_allocation_check_sums(weights, "area_weight", "item_prod_code")
  .crop_allocation_check_sums(fallback, "cropland_weight", NULL)
  list(weights = weights, fallback = fallback, share = allocation$share)
}

.crop_allocation_check_sums <- function(table, col, item) {
  v <- table[[col]]
  invalid <- !is.finite(v) | v < 0
  if (any(invalid)) {
    cli::cli_abort(
      "{sum(invalid)} weight{?s} in {.field {col}} of
       {.code data$crop_allocation} {?is/are} missing, non-finite or negative.",
      class = "whep_crop_allocation"
    )
  }
  if (nrow(table) == 0L) {
    return(invisible(NULL))
  }
  by_cols <- c(.crop_alloc_key(table), item, "year")
  cols <- stats::setNames(
    lapply(by_cols, function(nm) table[[nm]]),
    by_cols
  )
  cols[[".ca_w"]] <- as.numeric(v)
  dt <- data.table::setDT(cols)
  sums <- dt[, lapply(.SD, sum), by = by_cols, .SDcols = ".ca_w"]
  bad <- abs(sums[[".ca_w"]] - 1) > 1e-9
  if (any(bad)) {
    cli::cli_abort(
      "{sum(bad)} group{?s} of {.code data$crop_allocation} {?has/have}
       {.field {col}} not summing to 1.",
      class = "whep_crop_allocation"
    )
  }
}

# Each polity-crop's cell shares for commodity balance items: the production
# items of an item pooled by their own engine hectares (`crop_area_ha`), so a
# polity's cell share of the item is its share of the item's placed area.
# Returns `lon`, `lat`, `area_code`, `year`, `item_cbs_code`, `cell_share`
# summing to 1 per polity-item-year.
.crop_allocation_cbs <- function(allocation, item_prod_codes) {
  w_in <- allocation$weights
  map_in <- item_prod_codes
  has_reporting <- rlang::has_name(w_in, "reporting_polity_code")
  weights <- .crop_alloc_identity(w_in)
  geo <- .crop_alloc_key(weights)
  add_rep <- identical(geo, "polity_code") && has_reporting

  w_prod <- weights$item_prod_code
  m_prod <- item_prod_codes$item_prod_code
  if (
    !identical(typeof(w_prod), typeof(m_prod)) ||
      !identical(class(w_prod), class(m_prod))
  ) {
    cast <- vctrs::vec_cast_common(w_prod, m_prod)
    w_prod <- cast[[1L]]
    m_prod <- cast[[2L]]
  }

  if (nrow(weights) == 0L || nrow(item_prod_codes) == 0L) {
    return(.crop_alloc_empty_cbs(
      weights,
      item_prod_codes,
      geo,
      add_rep,
      w_in,
      map_in
    ))
  }

  if (anyDuplicated(m_prod) == 0L) {
    m_idx <- match(w_prod, m_prod)
    keep <- which(!is.na(m_idx))
    if (length(keep) == 0L) {
      return(.crop_alloc_empty_cbs(
        weights,
        item_prod_codes,
        geo,
        add_rep,
        w_in,
        map_in
      ))
    }
    dt_cols <- list(
      lon = weights$lon[keep],
      lat = weights$lat[keep]
    )
    dt_cols[[geo]] <- weights[[geo]][keep]
    dt_cols$year <- weights$year[keep]
    dt_cols$item_cbs_code <- item_prod_codes$item_cbs_code[m_idx[keep]]
    dt_cols[[".ca_ha"]] <- as.numeric(weights$crop_area_ha[keep])
    dt <- data.table::setDT(dt_cols)
  } else {
    w_cols <- list(
      lon = weights$lon,
      lat = weights$lat
    )
    w_cols[[geo]] <- weights[[geo]]
    w_cols$year <- weights$year
    w_cols$item_prod_code <- w_prod
    w_cols[[".ca_ha"]] <- as.numeric(weights$crop_area_ha)
    w_dt <- data.table::setDT(w_cols)
    m_dt <- data.table::setDT(list(
      item_prod_code = m_prod,
      item_cbs_code = item_prod_codes$item_cbs_code
    ))
    dt <- m_dt[
      w_dt,
      on = "item_prod_code",
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    if (nrow(dt) == 0L) {
      return(.crop_alloc_empty_cbs(
        weights,
        item_prod_codes,
        geo,
        add_rep,
        w_in,
        map_in
      ))
    }
  }

  grp_by <- c("lon", "lat", geo, "year", "item_cbs_code")
  agg <- dt[, lapply(.SD, sum), by = grp_by, .SDcols = ".ca_ha"]
  ha <- agg[[".ca_ha"]]
  pos <- which(is.finite(ha) & ha > 0)
  if (length(pos) == 0L) {
    return(.crop_alloc_empty_cbs(
      weights,
      item_prod_codes,
      geo,
      add_rep,
      w_in,
      map_in
    ))
  }
  if (length(pos) < nrow(agg)) {
    agg <- agg[pos]
  }

  share_by <- c(geo, "year", "item_cbs_code")
  tot <- agg[, lapply(.SD, sum), by = share_by, .SDcols = ".ca_ha"]
  t_idx <- tot[agg[, share_by, with = FALSE], on = share_by, which = TRUE]
  cell_share <- agg[[".ca_ha"]] / tot[[".ca_ha"]][t_idx]

  out_cols <- list(
    lon = agg$lon,
    lat = agg$lat
  )
  out_cols[[geo]] <- agg[[geo]]
  if (add_rep) {
    out_cols$reporting_polity_code <- agg[[geo]]
  }
  out_cols$year <- agg$year
  out_cols$item_cbs_code <- agg$item_cbs_code
  out_cols$cell_share <- cell_share
  whep_carry_access(
    tibble::new_tibble(out_cols, nrow = nrow(agg)),
    w_in,
    map_in
  )
}

# Spread the extensive columns of a table keyed by polity, production item and
# year onto cells: by the polity-crop's weights where the allocation places
# it, else over the polity's cropland (`fallback`). Each extensive column's
# polity-crop total is kept exactly; a polity-crop with no cell at all is
# returned in the `unplaced` element for the caller to report or refuse. The
# table's own key columns keep their types. Native joins use exact polity
# strings and years; numeric-only inputs use temporary source-code keys.
.crop_allocation_spread <- function(table, allocation, extensive) {
  table_in <- table
  w_in <- allocation$weights
  fb_in <- allocation$fallback
  table <- .crop_alloc_identity(table)
  w_src <- .crop_alloc_identity(w_in)
  fb_src <- .crop_alloc_identity(fb_in)
  t_nat <- .crop_alloc_has_identity(table)
  if (
    t_nat != .crop_alloc_has_identity(w_src) ||
      t_nat != .crop_alloc_has_identity(fb_src)
  ) {
    cli::cli_abort(
      "Cannot pair a native {.field polity_code} table with a legacy numeric
       crop table; resolve inputs to {.field polity_code} at entry.",
      class = "whep_crop_allocation_identity"
    )
  }
  if (data.table::is.data.table(table)) {
    table <- data.table::copy(table)
  }
  geo <- .crop_alloc_key(table)
  t_names <- names(table)
  n_t <- nrow(table)

  if (n_t == 0L) {
    sp_cols <- lapply(t_names, function(nm) table[[nm]][0L])
    names(sp_cols) <- t_names
    sp_cols$lon <- w_src$lon[0L]
    sp_cols$lat <- w_src$lat[0L]
    unp_cols <- lapply(t_names, function(nm) table[[nm]][0L])
    names(unp_cols) <- t_names
    return(list(
      spread = whep_carry_access(
        tibble::new_tibble(sp_cols, nrow = 0L),
        table_in,
        w_in,
        fb_in
      ),
      unplaced = whep_carry_access(
        tibble::new_tibble(unp_cols, nrow = 0L),
        table_in,
        w_in,
        fb_in
      )
    ))
  }

  t_k_area <- as.character(table[[geo]])
  t_k_item <- if (is.integer(table$item_prod_code)) {
    table$item_prod_code
  } else {
    .as_integer_quiet(table$item_prod_code)
  }
  t_k_year <- if (is.integer(table$year)) {
    table$year
  } else {
    as.integer(table$year)
  }
  t_keys <- data.table::setDT(list(
    .ca_rid = seq_len(n_t),
    .k_area = t_k_area,
    .k_item = t_k_item,
    .k_year = t_k_year
  ))
  w_dt <- data.table::setDT(list(
    .k_area = as.character(w_src[[geo]]),
    .k_item = if (is.integer(w_src$item_prod_code)) {
      w_src$item_prod_code
    } else {
      .as_integer_quiet(w_src$item_prod_code)
    },
    .k_year = if (is.integer(w_src$year)) {
      w_src$year
    } else {
      as.integer(w_src$year)
    },
    lon = w_src$lon,
    lat = w_src$lat,
    .weight = w_src$area_weight
  ))

  m1 <- w_dt[
    t_keys,
    on = c(".k_area", ".k_item", ".k_year"),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  rm(w_dt, t_keys)
  hit1 <- logical(n_t)
  hit1[m1[[".ca_rid"]]] <- TRUE
  rest_rids <- which(!hit1)

  if (length(rest_rids) > 0L) {
    fb_dt <- data.table::setDT(list(
      .k_area = as.character(fb_src[[geo]]),
      .k_year = if (is.integer(fb_src$year)) {
        fb_src$year
      } else {
        as.integer(fb_src$year)
      },
      lon = fb_src$lon,
      lat = fb_src$lat,
      .weight = fb_src$cropland_weight
    ))
    rest_keys <- data.table::setDT(list(
      .ca_rid = rest_rids,
      .k_area = t_k_area[rest_rids],
      .k_year = t_k_year[rest_rids]
    ))
    m2 <- fb_dt[
      rest_keys,
      on = c(".k_area", ".k_year"),
      allow.cartesian = TRUE,
      nomatch = NULL
    ]
    rm(fb_dt, rest_keys)
    hit2 <- logical(n_t)
    hit2[m2[[".ca_rid"]]] <- TRUE
    unplaced_rids <- rest_rids[!hit2[rest_rids]]
    all_rids <- c(m1[[".ca_rid"]], m2[[".ca_rid"]])
    all_lon <- c(m1[["lon"]], m2[["lon"]])
    all_lat <- c(m1[["lat"]], m2[["lat"]])
    all_w <- c(m1[[".weight"]], m2[[".weight"]])
    rm(m1, m2)
  } else {
    unplaced_rids <- integer(0L)
    all_rids <- m1[[".ca_rid"]]
    all_lon <- m1[["lon"]]
    all_lat <- m1[["lat"]]
    all_w <- m1[[".weight"]]
    rm(m1)
  }

  is_ext <- t_names %in% extensive
  sp_cols <- vector("list", length(t_names) + 2L)
  names(sp_cols) <- c(t_names, "lon", "lat")
  for (i in seq_along(t_names)) {
    nm <- t_names[[i]]
    vals <- table[[nm]][all_rids]
    sp_cols[[nm]] <- if (is_ext[[i]]) vals * all_w else vals
  }
  sp_cols$lon <- all_lon
  sp_cols$lat <- all_lat

  unp_cols <- lapply(t_names, function(nm) table[[nm]][unplaced_rids])
  names(unp_cols) <- t_names

  list(
    spread = whep_carry_access(
      tibble::new_tibble(sp_cols, nrow = length(all_rids)),
      table_in,
      w_in,
      fb_in
    ),
    unplaced = whep_carry_access(
      tibble::new_tibble(unp_cols, nrow = length(unplaced_rids)),
      table_in,
      w_in,
      fb_in
    )
  )
}

# The national per-crop NPP chain on cells, for the gridded nitrogen balance
# (.n_inputs_bnf(), .n_inputs_recycling() and prod_n_t read lon/lat off it):
# every extensive column spread by the crop allocation, so the crop NPP, the
# BNF and the recycled residue of a polity-crop land where its soil carbon
# inputs do. Polity totals are kept exactly; a polity-crop with no cell at all
# is left out and reported by the caller (.nbd_report_unspatialized()).
.n_grid_npp <- function(npp, allocation) {
  extensive <- .n_npp_extensive_columns(npp)
  # .n_inputs_recycling() reads item_cbs_code straight off this table, while
  # .n_inputs_bnf() derives it from item_prod_code. Apply the package's own
  # mapping once here so all three consumers of this table see the same codes.
  out <- npp |>
    dplyr::mutate(
      item_cbs_code = .ni_item_cbs_from_prod(.data$item_prod_code)
    ) |>
    .crop_allocation_spread(allocation, extensive)
  out$spread
}

# The native producer (#1601/#1602) uses polity_code; consumers use the
# canonical reporting identity. Numeric codes remain provenance, never a
# second native geography key. Reject partial/conflicting identities.
.crop_alloc_has_identity <- function(table) {
  any(c("reporting_polity_code", "polity_code") %in% names(table))
}

.crop_alloc_empty_cbs <- function(
  weights,
  item_prod_codes,
  geo,
  add_rep,
  w_in,
  map_in
) {
  cols <- list(
    lon = weights$lon[0L],
    lat = weights$lat[0L]
  )
  cols[[geo]] <- weights[[geo]][0L]
  if (add_rep) {
    cols$reporting_polity_code <- weights[[geo]][0L]
  }
  cols$year <- weights$year[0L]
  cols$item_cbs_code <- item_prod_codes$item_cbs_code[0L]
  cols$cell_share <- numeric(0L)
  whep_carry_access(tibble::new_tibble(cols, nrow = 0L), w_in, map_in)
}

.crop_alloc_identity <- function(table) {
  .crop_alloc_table_years(table)

  has_pol <- rlang::has_name(table, "polity_code")
  has_rep <- rlang::has_name(table, "reporting_polity_code")
  if (
    has_pol &&
      has_rep &&
      !identical(table$polity_code, table$reporting_polity_code)
  ) {
    cli::cli_abort(
      "Conflicting polity identity columns.",
      class = "whep_crop_allocation_identity"
    )
  }
  if (!has_pol && has_rep) {
    if (data.table::is.data.table(table)) {
      table <- data.table::copy(table)
    }
    table$polity_code <- table$reporting_polity_code
    has_pol <- TRUE
  }
  if (has_pol) {
    vals <- table$polity_code
    if (
      !is.character(vals) ||
        anyNA(vals) ||
        any(!nzchar(vals)) ||
        (length(vals) > 0L && any(!nzchar(trimws(unique(vals)))))
    ) {
      cli::cli_abort(
        "Crop allocation contains a missing polity identity.",
        class = "whep_crop_allocation_identity"
      )
    }
  }
  table
}

.crop_alloc_key <- function(table) {
  if (rlang::has_name(table, "polity_code")) {
    return("polity_code")
  }
  if (rlang::has_name(table, "reporting_polity_code")) {
    return("reporting_polity_code")
  }
  "area_code"
}

# Both sides must share the same territorial key mode (both native
# `polity_code`/`reporting_polity_code`, or both legacy `area_code` for
# unmigrated external callers). Mixed native/legacy pairs are refused rather
# than silently bridged through numeric codes.
.crop_alloc_pair <- function(table, reference) {
  table <- .crop_alloc_identity(table)
  reference <- .crop_alloc_identity(reference)
  native <- c(
    .crop_alloc_has_identity(table),
    .crop_alloc_has_identity(reference)
  )
  if (native[1] != native[2]) {
    cli::cli_abort(
      "Cannot pair a native {.field polity_code} table with a legacy numeric
       crop table; resolve inputs to {.field polity_code} at entry.",
      class = "whep_crop_allocation_identity"
    )
  }
  list(table = table, reference = reference)
}

# Legacy callers can retain their numeric output contract only where every
# code/year names at most one supplied identity. Native same-bucket inputs
# must reach the identity-keyed path instead of losing their territory.
.crop_alloc_legacy_check <- function(table) {
  .crop_alloc_table_years(table)

  if (!.crop_alloc_has_identity(table)) {
    return(invisible(NULL))
  }
  table <- .crop_alloc_identity(table)
  if (!rlang::has_name(table, "area_code")) {
    cli::cli_abort(
      "Native crops require identity-keyed allocation weights and fallback.",
      class = "whep_crop_allocation_identity"
    )
  }
  keys <- c("area_code", intersect("year", names(table)))
  all_cols <- c(keys, "polity_code")
  u_dt <- unique(data.table::setDT(stats::setNames(
    lapply(all_cols, function(nm) table[[nm]]),
    all_cols
  )))
  if (anyDuplicated(u_dt, by = keys) > 0L) {
    cli::cli_abort(
      "Legacy crop geography would pool distinct polity identities.",
      class = "whep_crop_allocation_identity"
    )
  }
  invisible(NULL)
}


# A caller that has not migrated its output schema must not advertise native
# allocation support merely because its current numeric keys are unique.
.crop_alloc_require_legacy <- function(table) {
  if (.crop_alloc_has_identity(table)) {
    cli::cli_abort(
      c(
        "This crop consumer does not yet support native allocations.",
        i = "Keep polity identities; do not drop them to bypass this guard.
             The remaining consumer migration is tracked by #1483/#458."
      ),
      class = "whep_crop_allocation_identity"
    )
  }
  invisible(NULL)
}


# Preserve the quantity/density distinction introduced by main's nitrogen
# driver (#1527) when its allocation moves into the package (#1002). Codes
# remain metadata; tonnes/hectares split by cell share, densities do not.
.n_npp_extensive_columns <- function(npp) {
  keys <- c(
    "year",
    "area_code",
    "item_prod_code",
    "item_cbs_code",
    "polity_area_code",
    "source_area_code"
  )
  columns <- setdiff(names(npp)[vapply(npp, is.numeric, TRUE)], keys)
  quantity <- columns == "area_ha" | stringr::str_detect(columns, "_t$")
  per_hectare <- stringr::str_detect(columns, "_t_ha$")
  unknown <- columns[!quantity & !per_hectare]
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{length(unknown)} numeric column{?s} of the NPP table {?is/are} neither
       a quantity in tonnes or hectares nor a per-hectare density:
       {.field {unknown}}.",
      i = "Classify the quantity in {.fn .n_npp_extensive_columns} before
           allocating it to cells."
    ))
  }
  columns[quantity]
}

# Annual keys must be checked before integer coercion or scope filtering:
# truncation can assign a component to another year or conceal its absence.
# Match the native producer's numeric whole-year contract; the integer range
# is required by this consumer's integer normalization, not a date assumption.
.crop_alloc_check_years <- function(years) {
  if (is.null(years)) {
    return(invisible(NULL))
  }
  if (is.integer(years)) {
    if (anyNA(years)) {
      cli::cli_abort(
        "Crop allocation requires finite, nonmissing whole numeric years
         representable as R integers; character years are not accepted.",
        class = "whep_crop_allocation_year"
      )
    }
    return(invisible(NULL))
  }
  if (
    !.valid_native_years(years) ||
      any(abs(years) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "Crop allocation requires finite, nonmissing whole numeric years
       representable as R integers; character years are not accepted.",
      class = "whep_crop_allocation_year"
    )
  }
  invisible(NULL)
}

.crop_alloc_table_years <- function(table) {
  if (!is.null(table) && rlang::has_name(table, "year")) {
    .crop_alloc_check_years(table$year)
  }
  invisible(NULL)
}

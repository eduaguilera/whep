#' Build the native grassland land extension.
#'
#' @description
#' Produce a grassland land extension keyed by `(year, polity_code,
#' item_cbs_code)`, replacing the grassland rows that used to come from the
#' external `land_fp` pin.
#'
#' Two area sources are available, selected with `source`:
#' - `"luh2"` (default): permanent and temporary grassland area (item_cbs 3000
#'   and 3002, LUH2 pasture and rangeland) taken from
#'   [build_primary_production()]. This shares the gridded LUH2 land-use basis
#'   used by the crop land extensions and by livestock spatialisation.
#'   Rotational fallow (item_cbs 3003) is excluded because the
#'   `cropgrids_fallow` crop extension already attributes fallow to crops, so
#'   counting it here too would double count it.
#' - `"faostat_pasture"`: FAOSTAT "Permanent meadows and pastures" area (Land
#'   Use item 6655), the statistics-based basis comparable to most published
#'   footprint studies.
#'
#' Two metrics are available, selected with `grassland_metric`:
#' - `"occupation"` (default): the full grassland area is charged as occupied
#'   land.
#' - `"active_grazing"`: grassland is capped at the area implied by actual
#'   grazing intake (the `"grass"` feed in `get_feed_intake(format = "cbs")`)
#'   divided by a usable grass yield, so ungrazed or marginal rangeland is not
#'   charged.
#'
#' @param source Grassland area source, `"luh2"` (default) or
#'   `"faostat_pasture"`.
#' @param grassland_metric Grassland land metric, `"occupation"` (default) or
#'   `"active_grazing"`.
#' @param usable_grass_yield_dm_t_ha Usable grass yield in dry-matter tonnes per
#'   hectare, used only by `"active_grazing"`. Defaults to `2.06`.
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `primary_prod` (for `source = "luh2"`), `landuse` (the `faostat-landuse`
#'   pin, for `source = "faostat_pasture"`) and `feed_intake` (for
#'   `grassland_metric = "active_grazing"`). Each falls back to its reader
#'   ([get_primary_production()], [whep_read_file()],
#'   `get_feed_intake(format = "cbs")`) when absent.
#' @param years Optional numeric vector of calendar years to keep. When `NULL`
#'   (default), all years in the source are returned; for `source = "luh2"`,
#'   years present in `primary_prod` past the last year carrying grassland area
#'   (2022 under `LUH2-GCB2022`) are still checked against `beyond_horizon`.
#' @param beyond_horizon Policy when requested years (or, under `source =
#'   "luh2"` with `years = NULL`, years present in `primary_prod`) extend past
#'   the last year carrying grassland area:
#'   - `"warn"` (default): emit a `whep_luh2_areas_horizon` warning naming the
#'     missing years and archive range and return only the in-horizon years
#'     (non-breaking for existing 2023 callers while making the cutoff visible).
#'   - `"error"`: abort with a `whep_luh2_areas_horizon` error.
#'   - `"hold_last"`: carry the last available grassland year forward to the
#'     beyond-horizon years, emit a `whep_luh2_areas_horizon_held` warning,
#'     stamp carried rows `luh2_horizon_source = "hold_last"`, and record the
#'     held years on `attr(result, "held_years")`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (grassland area in hectares), `method_grassland` (the chosen
#'   metric), and `luh2_horizon_source` (`"observed"` for in-horizon rows,
#'   `"hold_last"` for rows carried forward under `beyond_horizon = "hold_last"`
#'   or inherited from `LUH2_grassland_held` rows in `primary_prod`), plus the
#'   reporting polity metadata columns. Carried years are also recorded on
#'   `attr(result, "held_years")` (`integer(0)` when none were held).
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_grassland_land_extension(example = TRUE)
build_grassland_land_extension <- function(
  source = c("luh2", "faostat_pasture"),
  grassland_metric = c("occupation", "active_grazing"),
  usable_grass_yield_dm_t_ha = 2.06,
  data = list(),
  years = NULL,
  beyond_horizon = c("warn", "error", "hold_last"),
  example = FALSE
) {
  source <- rlang::arg_match(source)
  grassland_metric <- rlang::arg_match(grassland_metric)
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (isTRUE(example)) {
    return(.example_grassland_extension())
  }
  .gle_check_data_arg(data)
  if (grassland_metric == "active_grazing") {
    .check_usable_grass_yield(usable_grass_yield_dm_t_ha)
  }

  source_input <- if (source == "luh2") data$primary_prod else data$landuse
  occupation <- switch(
    source,
    luh2 = .grassland_occupation_luh2(
      data$primary_prod,
      years = years,
      beyond_horizon = beyond_horizon
    ),
    faostat_pasture = .grassland_occupation_faostat(
      data$landuse,
      years = years,
      beyond_horizon = beyond_horizon
    )
  )
  held_years <- as.integer(attr(occupation, "held_years") %||% integer(0L))
  if (grassland_metric == "occupation") {
    out <- dplyr::mutate(occupation, method_grassland = "occupation") |>
      .attach_polity_label_meta() |>
      whep_carry_access(occupation, source_input)
    attr(out, "held_years") <- held_years
    return(out)
  }

  feed_intake <- if (is.null(data$feed_intake)) {
    get_feed_intake(format = "cbs")
  } else {
    data$feed_intake
  }
  out <- .grassland_active_grazing(
    occupation,
    feed_intake,
    usable_grass_yield_dm_t_ha
  ) |>
    .attach_polity_label_meta() |>
    whep_carry_access(occupation, feed_intake, source_input)
  attr(out, "held_years") <- held_years
  out
}

# LUH2 grassland area (hectares) from primary production, excluding rotational
# fallow (item_cbs 3003) which the crop fallow extension attributes to crops.
.grassland_occupation_luh2 <- function(
  primary_prod = NULL,
  years = NULL,
  beyond_horizon = "warn"
) {
  if (is.null(primary_prod)) {
    primary_prod <- get_primary_production()
  }
  orig_prod <- primary_prod
  primary_prod <- .ensure_polity_key(primary_prod)
  .check_luh2_grass_unit(primary_prod)
  .gle_check_required_cols(
    primary_prod,
    c("year", "item_cbs_code", "value"),
    "primary_prod"
  )
  yr_all <- primary_prod[["year"]]
  .gle_check_year_col(yr_all, "primary_prod$year")
  vals_all <- primary_prod[["value"]]
  if (!is.numeric(vals_all)) {
    cli::cli_abort("{.field primary_prod$value} must be numeric.")
  }
  target_years <- if (!is.null(years)) {
    years
  } else {
    sort(unique(as.integer(yr_all[!is.na(yr_all)])))
  }
  grass_items <- setdiff(.grass_item_cbs(), .fallow_item_cbs())
  units <- primary_prod[["unit"]]
  items <- primary_prod[["item_cbs_code"]]
  keep <- !is.na(yr_all) &
    !is.na(units) &
    units == "ha" &
    !is.na(items) &
    items %in% grass_items

  if (!any(keep)) {
    occupation <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      impact_u = numeric(),
      luh2_horizon_source = character()
    )
  } else {
    vals_keep <- vals_all[keep]
    .gle_check_nonneg_finite(vals_keep, "primary_prod$value")
    has_source <- rlang::has_name(primary_prod, "source")
    held_flag <- if (has_source) {
      src <- primary_prod[["source"]][keep]
      !is.na(src) & src == "LUH2_grassland_held"
    } else {
      FALSE
    }
    dt <- data.table::data.table(
      year = as.integer(yr_all[keep]),
      polity_code = as.character(primary_prod[["polity_code"]][keep]),
      item_cbs_code = as.integer(items[keep]),
      value = as.numeric(vals_keep)
    )
    if (!any(held_flag)) {
      agg <- dt[,
        .(impact_u = sum(value, na.rm = TRUE)),
        by = c("year", "polity_code", "item_cbs_code")
      ]
      n_out <- nrow(agg)
      occupation <- tibble::new_tibble(
        c(
          .subset(agg, seq_along(agg)),
          list(luh2_horizon_source = rep.int("observed", n_out))
        ),
        nrow = n_out
      )
    } else {
      data.table::set(dt, j = "fep_held", value = as.integer(held_flag))
      agg <- dt[,
        lapply(.SD, sum, na.rm = TRUE),
        by = c("year", "polity_code", "item_cbs_code"),
        .SDcols = c("value", "fep_held")
      ]
      n_out <- nrow(agg)
      occupation <- tibble::new_tibble(
        list(
          year = agg[["year"]],
          polity_code = agg[["polity_code"]],
          item_cbs_code = agg[["item_cbs_code"]],
          impact_u = as.numeric(agg[["value"]]),
          luh2_horizon_source = dplyr::if_else(
            agg[["fep_held"]] > 0L,
            "hold_last",
            "observed"
          )
        ),
        nrow = n_out
      )
    }
  }
  .grassland_apply_horizon(
    occupation,
    target_years = target_years,
    filter_years = !is.null(years),
    beyond_horizon = beyond_horizon,
    context = "LUH2 grassland (item_cbs_code 3000) in primary production"
  ) |>
    whep_carry_access(orig_prod)
}

# FAOSTAT "Permanent meadows and pastures" area (item 6655), filtered live from
# the faostat-landuse pin (Value is in 1000 ha). Raw FAOSTAT reporting areas are
# resolved at Boundary 1 to native `polity_code` through `add_polity_code()`,
# matching the LUH2 grassland source. Statistical aggregates that overlap their
# components (e.g. FAOSTAT "China" 351, "World", continents) are unmapped in the
# crosswalk and dropped here, so they cannot double-count.
#
# The two labels this filter selects on are a VOCABULARY the pin owns, not a
# contract WHEP controls. If a pin revision renames either, the filter matches
# no rows, the extension comes back empty, and every footprint built on it is
# short its whole grassland term with no complaint anywhere -- the shape of
# whep#1016. So the labels are asserted before they are used (whep#1034).
.grassland_occupation_faostat <- function(
  landuse = NULL,
  years = NULL,
  beyond_horizon = "warn"
) {
  if (is.null(landuse)) {
    landuse <- whep_read_file("faostat-landuse")
  }
  if (!is.data.frame(landuse)) {
    cli::cli_abort("{.arg landuse} must be a data frame.")
  }
  landuse <- .check_landuse_labels(landuse)
  .gle_check_required_cols(
    landuse,
    c("Year", "Area Code", "Value"),
    "landuse"
  )
  .gle_check_year_col(landuse[["Year"]], "landuse$Year")
  vals_all <- landuse[["Value"]]
  if (!is.numeric(vals_all)) {
    cli::cli_abort("{.field landuse$Value} must be numeric.")
  }
  ic <- landuse[["Item Code"]]
  el <- landuse[["Element"]]
  keep <- !is.na(ic) & ic == 6655 & !is.na(el) & el == "Area"
  vals_keep <- vals_all[keep]
  .gle_check_nonneg_finite(vals_keep, "landuse$Value")
  imp <- round(as.numeric(vals_keep) * 1000, 1)
  pos <- !is.na(imp) & imp > 0
  idx <- which(keep)[pos]
  n_pos <- length(idx)
  filtered <- tibble::new_tibble(
    list(
      year = as.integer(landuse[["Year"]][idx]),
      area_code = as.integer(landuse[["Area Code"]][idx]),
      item_cbs_code = rep.int(3000L, n_pos),
      impact_u = imp[pos]
    ),
    nrow = n_pos
  )
  occupation <- .grassland_faostat_to_polities(filtered)
  occupation[["luh2_horizon_source"]] <- rep.int("observed", nrow(occupation))
  .grassland_apply_horizon(
    occupation,
    target_years = years,
    filter_years = !is.null(years),
    beyond_horizon = beyond_horizon,
    context = "FAOSTAT permanent pasture (item 6655)"
  ) |>
    whep_carry_access(landuse)
}

.check_landuse_labels <- function(landuse) {
  remedy <- c(
    i = "Check the {.val faostat-landuse} pin: the label was renamed, or the
         version frozen in {.file inst/extdata/whep_inputs.csv} is a different
         FAOSTAT domain."
  )
  check_labels_supplied(landuse, "Element", "Area", details = remedy)
  check_labels_supplied(landuse, "Item Code", 6655, details = remedy)
}

# LUH2 grassland area is selected by `unit == "ha"`. A production table in
# another unit vocabulary matches no row and returns an empty grassland
# extension (with a misleading horizon warning) while downstream footprint
# conservation passes vacuously at zero (whep#1034).
.check_luh2_grass_unit <- function(primary_prod) {
  check_labels_supplied(
    primary_prod,
    "unit",
    "ha",
    details = c(
      i = "LUH2 grassland area is read from the {.val ha} rows of
           {.fn get_primary_production}."
    )
  )
}

# Boundary-1 resolution: map raw FAOSTAT reporting areas onto native
# `polity_code` via the canonical crosswalk, dropping unmapped statistical
# aggregates while keeping real post-split and small polities unfolded.
.grassland_faostat_to_polities <- function(occupation) {
  .gle_check_required_cols(
    occupation,
    c("year", "area_code", "item_cbs_code", "impact_u"),
    "occupation"
  )
  resolved <- add_polity_code(
    occupation,
    code_column = "area_code",
    year_column = "year"
  )
  pol <- resolved[["polity_code"]]
  keep <- !is.na(pol)
  if (!any(keep)) {
    return(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        impact_u = numeric()
      ) |>
        whep_carry_access(occupation)
    )
  }
  dt <- data.table::data.table(
    year = as.integer(resolved[["year"]][keep]),
    polity_code = as.character(pol[keep]),
    item_cbs_code = as.integer(resolved[["item_cbs_code"]][keep]),
    impact_u = as.numeric(resolved[["impact_u"]][keep])
  )
  out <- dt[,
    .(impact_u = sum(impact_u, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out)) |>
    whep_carry_access(occupation)
}

.fallow_item_cbs <- function() {
  it <- whep::items_full
  nm <- it[["item_cbs"]]
  as.integer(unique(it[["item_cbs_code"]][!is.na(nm) & nm == "Fallow"]))
}

# Cap grassland area at the area implied by grazing intake and usable yield.
# Grass intake from get_feed_intake() is booked under permanent grassland
# (item_cbs 3000) only, while occupation spans all grass items (e.g. 3002
# temporary grassland). Capping must therefore compare total grazing intake
# against total grassland area per year/polity, then split the capped total back
# across items in proportion to their occupation, otherwise items with no
# matching intake row (like 3002) would be silently zeroed.
.grassland_active_grazing <- function(
  occupation,
  feed_intake,
  usable_grass_yield_dm_t_ha
) {
  .check_usable_grass_yield(usable_grass_yield_dm_t_ha)
  orig_occ <- occupation
  orig_fi <- feed_intake
  occupation <- .ensure_polity_key(occupation)
  feed_intake <- .ensure_polity_key(feed_intake)
  .gle_check_required_cols(
    occupation,
    c("year", "item_cbs_code", "impact_u", "luh2_horizon_source"),
    "occupation"
  )
  .gle_check_required_cols(
    feed_intake,
    c("year", "feed_type", "intake_dry_matter"),
    "feed_intake"
  )
  .gle_check_year_col(occupation[["year"]], "occupation$year")
  .gle_check_year_col(feed_intake[["year"]], "feed_intake$year")
  .gle_check_nonneg_finite(occupation[["impact_u"]], "occupation$impact_u")
  fi_vals_all <- feed_intake[["intake_dry_matter"]]
  if (!is.numeric(fi_vals_all)) {
    cli::cli_abort("{.field feed_intake$intake_dry_matter} must be numeric.")
  }

  ft <- feed_intake[["feed_type"]]
  keep_fi <- !is.na(ft) & ft == "grass"
  if (any(keep_fi)) {
    .gle_check_nonneg_finite(
      fi_vals_all[keep_fi],
      "feed_intake$intake_dry_matter"
    )
  }
  fi_yr <- feed_intake[["year"]]
  fi_pol <- feed_intake[["polity_code"]]
  keep_fi <- keep_fi & !is.na(fi_yr) & !is.na(fi_pol)
  if (any(keep_fi)) {
    fi_dt <- data.table::data.table(
      year = as.integer(fi_yr[keep_fi]),
      polity_code = as.character(fi_pol[keep_fi]),
      value = as.numeric(fi_vals_all[keep_fi])
    )
    intake <- fi_dt[,
      .(value = sum(value, na.rm = TRUE)),
      by = c("year", "polity_code")
    ]
  } else {
    intake <- data.table::data.table(
      year = integer(),
      polity_code = character(),
      value = numeric()
    )
  }

  n_occ <- nrow(occupation)
  yr <- as.integer(occupation[["year"]])
  pol <- as.character(occupation[["polity_code"]])
  imp_raw <- as.numeric(occupation[["impact_u"]])
  if (n_occ > 0L) {
    occ_keys <- tibble::new_tibble(
      list(year = yr, polity_code = pol),
      nrow = n_occ
    )
    gid <- vctrs::vec_group_id(occ_keys)
    imp_no_na <- data.table::fcoalesce(imp_raw, 0)
    tot_by_g <- as.numeric(rowsum.default(imp_no_na, gid, reorder = FALSE))
    occ_total <- tot_by_g[gid]
    in_idx <- if (nrow(intake) > 0L) {
      vctrs::vec_match(
        occ_keys,
        tibble::new_tibble(
          list(year = intake[["year"]], polity_code = intake[["polity_code"]]),
          nrow = nrow(intake)
        )
      )
    } else {
      rep.int(NA_integer_, n_occ)
    }
    in_idx[is.na(yr) | is.na(pol)] <- NA_integer_
    intake_vec <- intake[["value"]][in_idx]
  } else {
    occ_total <- numeric()
    intake_vec <- numeric()
  }

  # One polity with grassland and no grazing is an observation, and the
  # zero-fill below is the right answer for it. NO polity with any grazing at
  # all is an absent input: the cap is then zero everywhere and the whole
  # extension ships as zero, while non-negativity, the cap inequality and
  # conservation all still hold, because zero satisfies them (whep#1034). The
  # join is checked rather than `intake`, so a partial match still passes.
  check_inputs_supplied(
    tibble::new_tibble(
      list(grazing_intake_dm_t = intake_vec),
      nrow = n_occ
    ),
    c("grass feed intake" = "grazing_intake_dm_t"),
    details = c(
      i = "No row of {.arg feed_intake} joined a grassland row, so
           {.code grassland_metric = \"active_grazing\"} would charge zero
           hectares everywhere.",
      i = "Check the {.field feed_type} vocabulary of {.fn get_feed_intake}
           and that its {.field year}/{.field polity_code} keys match the
           grassland source."
    )
  )

  intake_clean <- data.table::fcoalesce(as.numeric(intake_vec), 0)
  capped_total <- pmin(
    occ_total,
    intake_clean / usable_grass_yield_dm_t_ha,
    na.rm = TRUE
  )
  raw_scaled <- imp_raw * capped_total / occ_total
  overflow <- occ_total > 0 & !is.finite(raw_scaled) & is.finite(imp_raw)
  if (any(overflow)) {
    raw_scaled[overflow] <- imp_raw[overflow] *
      (capped_total[overflow] / occ_total[overflow])
  }
  impact_u <- dplyr::if_else(occ_total > 0, raw_scaled, 0)

  tibble::new_tibble(
    list(
      year = yr,
      polity_code = pol,
      item_cbs_code = as.integer(occupation[["item_cbs_code"]]),
      impact_u = impact_u,
      method_grassland = rep.int("active_grazing", n_occ),
      luh2_horizon_source = as.character(occupation[["luh2_horizon_source"]])
    ),
    nrow = n_occ
  ) |>
    whep_carry_access(orig_occ, orig_fi)
}

.check_usable_grass_yield <- function(usable_grass_yield_dm_t_ha) {
  if (
    !is.numeric(usable_grass_yield_dm_t_ha) ||
      length(usable_grass_yield_dm_t_ha) != 1L ||
      !is.finite(usable_grass_yield_dm_t_ha) ||
      usable_grass_yield_dm_t_ha <= 0
  ) {
    cli::cli_abort(
      "{.arg usable_grass_yield_dm_t_ha} must be one finite positive number."
    )
  }
}

.gle_check_data_arg <- function(data) {
  if (!is.list(data) || is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a named list of input tables.")
  }
  if (length(data) > 0L) {
    nms <- names(data)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      cli::cli_abort("All entries in {.arg data} must be named.")
    }
  }
  invisible(data)
}

.gle_check_required_cols <- function(df, cols, arg_name) {
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg {arg_name}} must be a data frame.")
  }
  missing_cols <- cols[!rlang::has_name(df, cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg {arg_name}} is missing required {cli::qty(length(missing_cols))}column{?s}: {.field {missing_cols}}."
    )
  }
  invisible(df)
}

.gle_check_year_col <- function(x, label) {
  if (!is.numeric(x)) {
    cli::cli_abort("{.field {label}} must be numeric.")
  }
  if (any(is.nan(x))) {
    cli::cli_abort("{.field {label}} must not contain {.val NaN}.")
  }
  non_na <- x[!is.na(x)]
  if (
    any(!is.finite(non_na)) ||
      any(non_na != trunc(non_na)) ||
      any(abs(non_na) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.field {label}} must contain only finite whole-number years."
    )
  }
  invisible(x)
}

.gle_check_nonneg_finite <- function(x, label) {
  if (!is.numeric(x)) {
    cli::cli_abort("{.field {label}} must be numeric.")
  }
  if (any(is.nan(x)) || any(is.infinite(x))) {
    cli::cli_abort(
      "{.field {label}} must not contain non-finite values."
    )
  }
  if (any(x < 0, na.rm = TRUE)) {
    cli::cli_abort("{.field {label}} must not contain negative values.")
  }
  invisible(x)
}

.gle_check_horizon_years <- function(years) {
  if (
    !is.numeric(years) ||
      anyNA(years) ||
      any(!is.finite(years)) ||
      any(years != trunc(years)) ||
      any(abs(years) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.arg years} must be a finite integer numeric vector with no {.val NA}."
    )
  }
  sort(unique(as.integer(years)))
}

.gle_as_clean_tibble <- function(df) {
  if (data.table::is.data.table(df)) {
    return(
      tibble::new_tibble(.subset(df, seq_along(df)), nrow = nrow(df)) |>
        whep_carry_access(df)
    )
  }
  df
}

# Shared horizon planner for the national `luh2-areas` pin and grassland
# extension (whep#1867, Policy 15). Never lets requested years beyond the last
# observed year silently drop to zero rows without a diagnostic.
.luh2_areas_plan_horizon <- function(
  req_years,
  avail_years,
  beyond_horizon = c("warn", "error", "hold_last"),
  context = "luh2-areas"
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  .gle_check_year_col(avail_years, "avail_years")
  avail_years <- sort(unique(as.integer(avail_years[!is.na(avail_years)])))
  if (is.null(req_years)) {
    return(list(
      req_years = avail_years,
      beyond_years = integer(0L),
      held_years = integer(0L),
      last_year = if (length(avail_years) > 0L) {
        max(avail_years)
      } else {
        NA_integer_
      }
    ))
  }
  req_years <- .gle_check_horizon_years(req_years)
  if (length(req_years) == 0L) {
    return(list(
      req_years = integer(0L),
      beyond_years = integer(0L),
      held_years = integer(0L),
      last_year = if (length(avail_years) > 0L) {
        max(avail_years)
      } else {
        NA_integer_
      }
    ))
  }
  if (length(avail_years) == 0L) {
    n_req <- length(req_years)
    msg <- c(
      "{context} holds no rows for requested {cli::qty(n_req)}year{?s}
       {.val {req_years}}.",
      i = "No last-year slice is available to carry forward."
    )
    if (beyond_horizon == "warn") {
      cli::cli_warn(
        msg,
        class = "whep_luh2_areas_horizon",
        requested_years = req_years,
        first_year = NA_integer_,
        last_year = NA_integer_
      )
      return(list(
        req_years = req_years,
        beyond_years = req_years,
        held_years = integer(0L),
        last_year = NA_integer_
      ))
    }
    cli::cli_abort(
      msg,
      class = "whep_luh2_areas_horizon",
      requested_years = req_years,
      first_year = NA_integer_,
      last_year = NA_integer_
    )
  }
  first_year <- min(avail_years)
  last_year <- max(avail_years)
  beyond <- req_years[req_years > last_year]
  if (length(beyond) == 0L) {
    return(list(
      req_years = req_years,
      beyond_years = integer(0L),
      held_years = integer(0L),
      last_year = last_year
    ))
  }
  n_beyond <- length(beyond)
  if (beyond_horizon == "error") {
    cli::cli_abort(
      c(
        "Requested {cli::qty(n_beyond)}year{?s} {.val {beyond}}
         {cli::qty(n_beyond)}{?exceeds/exceed} {context} range
         {first_year}-{last_year}.",
        i = "Pass {.code beyond_horizon = \"hold_last\"} to carry the
             {last_year} slice forward explicitly with provenance."
      ),
      class = "whep_luh2_areas_horizon",
      requested_years = beyond,
      first_year = first_year,
      last_year = last_year
    )
  }
  if (beyond_horizon == "warn") {
    cli::cli_warn(
      c(
        "{context} ends at {last_year} ({first_year}-{last_year}); requested
         {cli::qty(n_beyond)}year{?s} {.val {beyond}}
         {cli::qty(n_beyond)}{?has/have} no rows.",
        i = "Pass {.code beyond_horizon = \"hold_last\"} to carry {last_year}
             forward explicitly with provenance, or {.code \"error\"} to abort."
      ),
      class = "whep_luh2_areas_horizon",
      requested_years = beyond,
      first_year = first_year,
      last_year = last_year
    )
    return(list(
      req_years = req_years,
      beyond_years = beyond,
      held_years = integer(0L),
      last_year = last_year
    ))
  }
  cli::cli_warn(
    c(
      "{context} covers up to {last_year}; carrying {last_year} forward for
       {cli::qty(n_beyond)}year{?s} {.val {beyond}}.",
      i = "Carried rows are stamped as held provenance."
    ),
    class = "whep_luh2_areas_horizon_held",
    held_years = beyond,
    first_year = first_year,
    last_year = last_year
  )
  list(
    req_years = req_years,
    beyond_years = beyond,
    held_years = beyond,
    last_year = last_year
  )
}

# Apply the horizon policy to an occupation table inside
# build_grassland_land_extension().
.grassland_apply_horizon <- function(
  occupation,
  target_years,
  filter_years,
  beyond_horizon,
  context
) {
  orig_occ <- occupation
  out <- .gle_as_clean_tibble(occupation)
  avail_years <- sort(unique(as.integer(out$year)))
  plan <- .luh2_areas_plan_horizon(
    req_years = target_years,
    avail_years = avail_years,
    beyond_horizon = beyond_horizon,
    context = context
  )
  if (length(plan$held_years) > 0L) {
    last_slice <- dplyr::filter(out, .data$year == plan$last_year)
    held_rows <- purrr::map(plan$held_years, \(yr) {
      dplyr::mutate(
        last_slice,
        year = as.integer(yr),
        luh2_horizon_source = "hold_last"
      )
    })
    out <- dplyr::bind_rows(out, held_rows)
  }
  if (isTRUE(filter_years)) {
    out <- dplyr::filter(out, .data$year %in% plan$req_years)
  }
  out <- whep_carry_access(out, orig_occ)
  is_held <- !is.na(out$luh2_horizon_source) &
    out$luh2_horizon_source == "hold_last"
  prior_held <- sort(unique(as.integer(out$year[is_held])))
  attr(out, "held_years") <- sort(unique(as.integer(c(
    prior_held,
    plan$held_years
  ))))
  out
}

# Apply the horizon policy to raw `luh2-areas` rows read by `.read_land_areas()`
# (R/build_production.R). Only triggers an unfiltered read when requested years
# are absent from the initial pushdown, so in-horizon calls pay zero overhead.
.luh2_areas_apply_horizon <- function(dt, years, beyond_horizon, read_all) {
  beyond_horizon <- rlang::arg_match(
    beyond_horizon,
    c("warn", "error", "hold_last")
  )
  .gle_check_required_cols(dt, "Year", "dt")
  orig_dt <- dt
  .gle_check_year_col(dt[["Year"]], "dt$Year")
  dt <- if (data.table::is.data.table(dt)) {
    data.table::copy(dt)
  } else {
    data.table::as.data.table(dt)
  }
  if (is.null(years)) {
    return(list(
      dt = whep_carry_access(dt, orig_dt),
      held_years = integer(0L)
    ))
  }
  req_years <- .gle_check_horizon_years(years)
  if (length(req_years) == 0L) {
    return(list(
      dt = whep_carry_access(dt[0L], orig_dt),
      held_years = integer(0L)
    ))
  }
  present_years <- unique(as.integer(dt[["Year"]]))
  if (all(req_years %in% present_years)) {
    return(list(
      dt = whep_carry_access(dt, orig_dt),
      held_years = integer(0L)
    ))
  }
  if (!is.function(read_all)) {
    cli::cli_abort("{.arg read_all} must be a function.")
  }
  orig_full <- read_all()
  .gle_check_required_cols(orig_full, "Year", "read_all()")
  .gle_check_year_col(orig_full[["Year"]], "luh2-areas$Year")
  full_dt <- if (data.table::is.data.table(orig_full)) {
    data.table::copy(orig_full)
  } else {
    data.table::as.data.table(orig_full)
  }
  avail_years <- sort(unique(as.integer(full_dt[["Year"]])))
  plan <- .luh2_areas_plan_horizon(
    req_years = req_years,
    avail_years = avail_years,
    beyond_horizon = beyond_horizon,
    context = "luh2-areas"
  )
  if (length(plan$held_years) == 0L) {
    return(list(
      dt = whep_carry_access(dt, orig_dt, orig_full),
      held_years = integer(0L)
    ))
  }
  yr_full <- as.integer(full_dt[["Year"]])
  last_slice <- full_dt[!is.na(yr_full) & yr_full == plan$last_year]
  yr_is_int <- is.integer(last_slice[["Year"]])
  held_list <- lapply(plan$held_years, \(yr) {
    slice <- data.table::copy(last_slice)
    yr_val <- if (yr_is_int) as.integer(yr) else as.numeric(yr)
    data.table::set(slice, j = "Year", value = yr_val)
    slice
  })
  out <- data.table::rbindlist(c(list(dt), held_list), use.names = TRUE)
  list(
    dt = whep_carry_access(out, orig_dt, orig_full),
    held_years = plan$held_years
  )
}

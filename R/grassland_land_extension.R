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
      .attach_polity_label_meta()
    attr(out, "held_years") <- held_years
    return(out)
  }

  .check_usable_grass_yield(usable_grass_yield_dm_t_ha)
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
    .attach_polity_label_meta()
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
  primary_prod <- .ensure_polity_key(primary_prod)
  .check_luh2_grass_unit(primary_prod)
  prod_years <- sort(unique(as.integer(primary_prod$year[
    !is.na(primary_prod$year)
  ])))
  grass_items <- setdiff(.grass_item_cbs(), .fallow_item_cbs())
  has_source <- rlang::has_name(primary_prod, "source")
  occupation <- primary_prod |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$item_cbs_code),
      .data$item_cbs_code %in% grass_items
    ) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      is_held_row = if (has_source) {
        !is.na(.data$source) & .data$source == "LUH2_grassland_held"
      } else {
        FALSE
      }
    ) |>
    dplyr::summarise(
      impact_u = sum(.data$value, na.rm = TRUE),
      luh2_horizon_source = dplyr::if_else(
        any(.data$is_held_row),
        "hold_last",
        "observed"
      ),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  target_years <- if (!is.null(years)) years else prod_years
  .grassland_apply_horizon(
    occupation,
    target_years = target_years,
    filter_years = !is.null(years),
    beyond_horizon = beyond_horizon,
    context = "LUH2 grassland (item_cbs_code 3000) in primary production"
  )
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
  landuse <- .check_landuse_labels(landuse)
  occupation <- landuse |>
    dplyr::filter(.data[["Item Code"]] == 6655, .data$Element == "Area") |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      item_cbs_code = 3000L,
      impact_u = round(.data$Value * 1000, 1)
    ) |>
    dplyr::filter(!is.na(.data$impact_u), .data$impact_u > 0) |>
    .grassland_faostat_to_polities() |>
    dplyr::mutate(luh2_horizon_source = "observed")
  .grassland_apply_horizon(
    occupation,
    target_years = years,
    filter_years = !is.null(years),
    beyond_horizon = beyond_horizon,
    context = "FAOSTAT permanent pasture (item 6655)"
  )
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
  occupation |>
    add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code)
    ) |>
    dplyr::summarise(
      impact_u = sum(.data$impact_u, na.rm = TRUE),
      .by = c("year", "polity_code", "item_cbs_code")
    )
}

.fallow_item_cbs <- function() {
  whep::items_full |>
    dplyr::filter(.data$item_cbs == "Fallow") |>
    dplyr::pull(.data$item_cbs_code) |>
    unique() |>
    as.integer()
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
  occupation <- .ensure_polity_key(occupation)
  feed_intake <- .ensure_polity_key(feed_intake)
  intake <- feed_intake |>
    dplyr::filter(.data$feed_type == "grass") |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code)
    ) |>
    dplyr::summarise(
      grazing_intake_dm_t = sum(.data$intake_dry_matter, na.rm = TRUE),
      .by = c("year", "polity_code")
    )

  joined <- occupation |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code)
    ) |>
    dplyr::mutate(
      occupation_total = sum(.data$impact_u, na.rm = TRUE),
      .by = c("year", "polity_code")
    ) |>
    dplyr::left_join(intake, by = c("year", "polity_code"))

  # One polity with grassland and no grazing is an observation, and the
  # zero-fill below is the right answer for it. NO polity with any grazing at
  # all is an absent input: the cap is then zero everywhere and the whole
  # extension ships as zero, while non-negativity, the cap inequality and
  # conservation all still hold, because zero satisfies them (whep#1034). The
  # join is checked rather than `intake`, so a partial match still passes.
  check_inputs_supplied(
    joined,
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

  joined |>
    dplyr::mutate(
      grazing_intake_dm_t = tidyr::replace_na(.data$grazing_intake_dm_t, 0),
      capped_total = pmin(
        .data$occupation_total,
        .data$grazing_intake_dm_t / usable_grass_yield_dm_t_ha,
        na.rm = TRUE
      ),
      impact_u = dplyr::if_else(
        .data$occupation_total > 0,
        .data$impact_u * .data$capped_total / .data$occupation_total,
        0
      ),
      method_grassland = "active_grazing"
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_grassland",
      "luh2_horizon_source"
    )
}

.check_usable_grass_yield <- function(usable_grass_yield_dm_t_ha) {
  if (
    !is.numeric(usable_grass_yield_dm_t_ha) ||
      length(usable_grass_yield_dm_t_ha) != 1L ||
      is.na(usable_grass_yield_dm_t_ha) ||
      usable_grass_yield_dm_t_ha <= 0
  ) {
    cli::cli_abort(
      "{.arg usable_grass_yield_dm_t_ha} must be one positive number."
    )
  }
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
  if (!is.numeric(req_years) || anyNA(req_years)) {
    cli::cli_abort("{.arg years} must be a numeric vector with no {.val NA}.")
  }
  req_years <- sort(unique(as.integer(req_years)))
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
  avail_years <- sort(unique(as.integer(occupation$year)))
  plan <- .luh2_areas_plan_horizon(
    req_years = target_years,
    avail_years = avail_years,
    beyond_horizon = beyond_horizon,
    context = context
  )
  out <- occupation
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
  prior_held <- sort(unique(as.integer(
    out$year[out$luh2_horizon_source == "hold_last"]
  )))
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
  dt <- data.table::as.data.table(dt)
  if (is.null(years)) {
    return(list(dt = dt, held_years = integer(0L)))
  }
  if (!is.numeric(years) || anyNA(years)) {
    cli::cli_abort("{.arg years} must be a numeric vector with no {.val NA}.")
  }
  req_years <- sort(unique(as.integer(years)))
  if (length(req_years) == 0L) {
    return(list(dt = dt, held_years = integer(0L)))
  }
  present_years <- unique(as.integer(dt[["Year"]]))
  if (all(req_years %in% present_years)) {
    return(list(dt = dt, held_years = integer(0L)))
  }
  full_dt <- data.table::as.data.table(read_all())
  avail_years <- sort(unique(as.integer(full_dt[["Year"]])))
  plan <- .luh2_areas_plan_horizon(
    req_years = req_years,
    avail_years = avail_years,
    beyond_horizon = beyond_horizon,
    context = "luh2-areas"
  )
  if (length(plan$held_years) == 0L) {
    return(list(dt = dt, held_years = integer(0L)))
  }
  last_slice <- full_dt[as.integer(full_dt[["Year"]]) == plan$last_year]
  yr_is_int <- is.integer(last_slice[["Year"]])
  held_list <- lapply(plan$held_years, \(yr) {
    slice <- data.table::copy(last_slice)
    yr_val <- if (yr_is_int) as.integer(yr) else as.numeric(yr)
    data.table::set(slice, j = "Year", value = yr_val)
    slice
  })
  out <- data.table::rbindlist(c(list(dt), held_list), use.names = TRUE)
  list(dt = out, held_years = plan$held_years)
}

#' Physical arable and permanent-crop land base (fallow-inclusive).
#'
#' @description
#' Return FAO's physical land-use split of cropland into **arable land**
#' (annual/temporary crops plus their rotational fallow and temporary
#' meadows) and **permanent-crop land** (orchards, plantations, vineyards),
#' keyed by `(polity_code, year)` (Policy 11, whep#1674).
#'
#' whep's other crop-area paths ([get_crop_land_extension()],
#' [build_cropgrids_land_extension()]) are all derived from crop *production* /
#' harvested area and therefore cannot recover the physical fallow-inclusive
#' arable land of rain-fed, fallow-prone economies: in a drought year a country's
#' cereal harvest collapses while its arable land (which counts the resting
#' fallow) is unchanged, so a harvested-area method assigns that land to
#' perennials and over-states the permanent share (e.g. Tunisia 2020 permanent
#' share 0.73 from harvested area vs 0.43 physical). FAO's RL land-use survey
#' (`Cropland` = `Arable land` + `Permanent crops`) is the physical land base;
#' this function ingests it.
#'
#' From 1961 the split is FAO's own (`source == "fao"`). Before 1961 (FAOSTAT's
#' start) it is backcast from LUH2 land use: LUH2's annual vs. perennial crop
#' functional types give a perennial fraction and a cropland shape that are
#' spliced onto the FAO 1961 level so the series is continuous
#' (`source == "luh2"`). See Details.
#'
#' @details
#' The FAO identity `Cropland = Arable land + Permanent crops` holds in the
#' source to rounding for essentially all polity-years; `permanent_ha` is taken
#' as `Cropland - Arable land` (clamped at 0) so `arable_ha + permanent_ha`
#' reconstructs `cropland_ha` exactly wherever FAO reports `Arable <= Cropland`.
#' Where FAO reports `Arable land` but not `Permanent crops` (924 country-years,
#' mostly arable-only economies) this yields the permanent land the survey
#' implies; where it reports `Permanent crops` but not `Arable land` (a few
#' coconut atolls) `arable_ha` is filled from `Cropland - Permanent crops`.
#'
#' Pre-1961 backcast: LUH2 annual cropland is `c3ann + c4ann + c3nfx`, perennial
#' is `c3per + c4per`. For each polity the perennial fraction and the cropland
#' level are rescaled by their ratio to the LUH2 value at 1961 and multiplied by
#' the FAO 1961 perennial fraction and cropland, so both match FAO exactly at the
#' 1961 splice point and carry LUH2's earlier dynamics backwards. Polities
#' without a FAO 1961 anchor receive no backcast.
#'
#' @param years Integer vector of years to return, or `NULL` (default) for all
#'   available (1700-2025). The pre-1961 LUH2 backcast is computed only when
#'   `years` is `NULL` or requests a year before 1961.
#' @param input_dir Optional directory holding a local FAOSTAT RL land-use file
#'   (`faostat_land_use.csv` or a parquet with the FAOSTAT RL columns). If `NULL`
#'   (default) the pinned `faostat-landuse` dataset is read via [whep_read_file()].
#' @param data Optional in-memory FAOSTAT RL table in the raw pin schema (columns
#'   `Area Code`, `Item Code`, `Element`, `Unit`, `Year`, `Value`) or a native
#'   `polity_code`-keyed table (columns `polity_code`, `item_code`, `element`,
#'   `unit`, `year`, `value`), used instead of the pin (chiefly for testing).
#'   The two vocabularies this read selects on -- `Element == "Area"` and the
#'   `"1000 ha"` unit label -- are checked before the filter runs: either one
#'   moving takes every row with it, and a zero-row land base is
#'   indistinguishable downstream from a world with no cropland, so it is
#'   refused with a `whep_absent_label` error naming the labels the table does
#'   carry (#1034).
#' @param luh2_data Optional in-memory LUH2 land-use table (columns `ISO3` or
#'   `polity_code`, `Year`, `Land_Use`, `Area_Mha`) used for the pre-1961
#'   backcast instead of the pinned `luh2-areas` dataset (chiefly for testing).
#' @param example If `TRUE`, return a small illustrative table without reading
#'   remote data. Defaults to `FALSE`.
#' @param imputation_method Character scalar selecting the pre-1961 backcast
#'   and interior gap-filling method on `(polity_code, year)` series. One of
#'   `"legacy"` (default; deterministic 1961 LUH2 ratio splice, bitwise
#'   identical to prior releases), `"ssm_proxy"` (log-space state-space model
#'   driven by LUH2 cropland with Policy 8 robust 1961-1965 anchor
#'   down-weighting), `"monotone_cubic"` (Hyman monotone cubic Hermite
#'   interpolation), `"kalman_llt"` (local linear trend Kalman smoother), or
#'   `"ssm_peer"` (regional peer-drift state-space model using
#'   [polity_regions]). Raw FAO observations are never modified (Policy 8).
#' @param max_gap Numeric scalar maximum calendar-year distance or interior gap
#'   size allowed to be filled. Default `Inf` (unbounded, matching legacy).
#' @param max_jump Numeric scalar (`>= 1` or `Inf`) maximum allowed
#'   multiplicative ratio between bracketing anchors (or relative to the 1961
#'   anchor on backcasts). Default `Inf` (unbounded).
#' @param breaks Optional numeric vector of finite regime boundary years across
#'   which neither backcasting nor gap-filling bridges. Default `NULL`.
#' @param include_uncertainty Logical scalar. If `FALSE` (default), return the
#'   standard lean schema. If `TRUE`, append Policy 8 metadata columns
#'   (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`)
#'   pertaining to `cropland_ha`.
#'
#' @return A tibble with one row per `(polity_code, year)`:
#' - `polity_code`: character year-aware polity code from `whep-polities`
#'   (the FAOSTAT "China" aggregate 351 resolves to no polity and is dropped).
#' - `year`: integer.
#' - `arable_ha`, `permanent_ha`, `cropland_ha`: physical land area in hectares.
#' - `source`: provenance, `"fao"` (>= 1961 observed), `"luh2"` (legacy
#'   pre-1961 backcast), `"luh2_<method>"` (panel-model pre-1961 backcast), or
#'   `"fao_<method>"` (panel-model post-1961 interior gap fill).
#' - When `include_uncertainty = TRUE`: `imputation_status`, `value_sd_log`,
#'   `value_lower`, and `value_upper` (90% log-scale interval for
#'   `cropland_ha`).
#'
#' Plus the polity metadata columns below (and a transitional `area_code`
#' boundary column when reading external FAOSTAT inputs until downstream
#' callers flip to `polity_code`).
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' get_arable_permanent_land(example = TRUE)
get_arable_permanent_land <- function(
  years = NULL,
  input_dir = NULL,
  data = NULL,
  luh2_data = NULL,
  example = FALSE,
  imputation_method = c(
    "legacy",
    "ssm_proxy",
    "monotone_cubic",
    "kalman_llt",
    "ssm_peer"
  ),
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
) {
  if (isTRUE(example)) {
    return(.example_arable_permanent_land())
  }
  opts <- .apl_validate_gap_opts(
    imputation_method = imputation_method,
    choices = c(
      "legacy",
      "ssm_proxy",
      "monotone_cubic",
      "kalman_llt",
      "ssm_peer"
    ),
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks,
    include_uncertainty = include_uncertainty
  )
  years <- if (is.null(years)) NULL else as.integer(years)
  native_input <- !is.null(data) &&
    is.data.frame(data) &&
    rlang::has_name(data, "polity_code") &&
    !any(c("Area Code", "area_code", "area_fao_code") %in% names(data))

  rl_long <- .read_fao_rl(data = data, input_dir = input_dir)
  fao <- .fao_rl_to_wide(rl_long)
  fao$source <- "fao"
  fao_filled <- .apl_fill_fao_gaps(fao, years, opts)

  need_pre <- is.null(years) || any(years < 1961L)
  out <- fao_filled
  if (need_pre) {
    pre <- .luh2_perennial_backcast(
      fao,
      years = years,
      luh2_data = luh2_data,
      imputation_method = opts$method,
      max_gap = opts$max_gap,
      max_jump = opts$max_jump,
      breaks = opts$breaks,
      include_uncertainty = opts$include_uncertainty
    )
    if (!is.null(pre) && nrow(pre) > 0L) {
      out <- dplyr::bind_rows(fao_filled, pre)
    }
  }

  if (!is.null(years)) {
    out <- out[out$year %in% years, , drop = FALSE]
  }
  out <- out[order(out$polity_code, out$year), , drop = FALSE]
  res <- .apl_finalise_unc(tibble::as_tibble(out), opts$include_uncertainty)
  attr(res, ".internal.selfref") <- NULL
  if (native_input) {
    return(.attach_polity_code_metadata(res, role = "reporting"))
  }
  # Transitional Policy-11 boundary column: attach 1:1 `area_code` from
  # `polity_code` for un-flipped callers (`R/polycell_land_uses.R`,
  # `R/regime_yield_ratio.R`). Drop once those callers flip to `polity_code`.
  res |>
    dplyr::mutate(area_code = .apl_polity_to_area_code(.data$polity_code)) |>
    .add_reporting_polity_columns() |>
    dplyr::relocate("year", "polity_code", "area_code")
}

# -- Policy-11 boundary helpers ------------------------------------------------

# Boundary-1 FAOSTAT area code + year -> `polity_code` resolution. Drops
# unmapped statistical aggregates (notably FAOSTAT "China" 351) as `NA`.
.apl_resolve_fao_polity <- function(area_code_fao, year) {
  if (length(area_code_fao) == 0L) {
    return(character(0L))
  }
  resolved <- add_polity_code(
    tibble::tibble(
      ..whep_area = as.integer(area_code_fao),
      ..whep_year = as.integer(year)
    ),
    code_column = "..whep_area",
    year_column = "..whep_year",
    polity_code_column = "polity_code"
  )
  as.character(resolved$polity_code)
}

# Transitional Boundary-2 helper: map `polity_code` -> `area_code` 1:1 via
# `whep::polity_area_crosswalk` for un-flipped callers (`R/polycell_land_uses.R`,
# `R/regime_yield_ratio.R`, `R/footprint_balance.R`). Drop once those callers
# flip to `polity_code`.
.apl_polity_to_area_code <- function(polity_code) {
  if (length(polity_code) == 0L) {
    return(integer(0L))
  }
  cw <- whep::polity_area_crosswalk
  cw_ok <- cw[!is.na(cw$polity_code), c("polity_code", "area_code")]
  as.integer(cw_ok$area_code[match(
    as.character(polity_code),
    cw_ok$polity_code
  )])
}

# -- FAO RL land-use ingestion -------------------------------------------------

# FAOSTAT RL "Land Use" domain item codes for the physical land base.
.fao_rl_items <- function() {
  c(cropland = 6620L, arable = 6621L, permanent = 6650L)
}

# Read the FAOSTAT RL land-use domain and return a normalised long table with
# columns (polity_code, year, item_code, ha) for the Cropland / Arable land /
# Permanent crops physical Area rows only, resolved at Boundary 1 to
# `polity_code`.
.read_fao_rl <- function(data = NULL, input_dir = NULL) {
  raw <- .fetch_fao_rl(data = data, input_dir = input_dir)
  # The normalisation below renames and adds columns by reference. Copy first so
  # a caller-owned data.table is not modified; internally read data can be
  # normalised in place without doubling its memory footprint.
  dt <- data.table::as.data.table(raw)
  if (!is.null(data) && data.table::is.data.table(raw)) {
    dt <- data.table::copy(dt)
  }

  native_polity <- "polity_code" %in%
    names(dt) &&
    !any(c("Area Code", "area_code", "area_fao_code") %in% names(dt))

  # Accept both the raw FAOSTAT pin schema (spaced names) and an already
  # snake_cased local file.
  ren <- c(
    "Area Code" = "area_code_fao",
    "Item Code" = "item_code",
    "Element" = "element",
    "Unit" = "unit",
    "Year" = "year",
    "Value" = "value",
    "area_code" = "area_code_fao",
    "area_fao_code" = "area_code_fao",
    "item" = "item_name"
  )
  for (from in names(ren)) {
    if (from %in% names(dt) && !ren[[from]] %in% names(dt)) {
      data.table::setnames(dt, from, ren[[from]])
    }
  }
  # A local cross-check csv identifies items by name, not code.
  if (!"item_code" %in% names(dt) && "item_name" %in% names(dt)) {
    dt[,
      item_code := data.table::fcase(
        tolower(item_name) == "cropland"        ,
        6620L                                   ,
        tolower(item_name) == "arable land"     ,
        6621L                                   ,
        tolower(item_name) == "permanent crops" ,
        6650L                                   ,
        default = NA_integer_
      )
    ]
  }
  if (!"element" %in% names(dt)) {
    dt[, element := "Area"]
  }
  if (!"unit" %in% names(dt)) {
    dt[, unit := "1000 ha"]
  }
  # Case and spacing are the only variation FAOSTAT has shown in this label
  # ("1000 ha", "1000 Ha", "1000ha"), so fold them into one spelling once and
  # let the filter and the guard below read the same vocabulary.
  dt[, unit_key := .rl_unit_key(unit)]
  .rl_check_vocabulary(dt)
  items <- .fao_rl_items()
  dt <- dt[
    element == "Area" &
      unit_key == .rl_unit_key("1000 ha") &
      item_code %in% items
  ]
  if (native_polity) {
    checked <- .ensure_polity_key(dt, year_col = "year")
    dt <- data.table::as.data.table(checked)
    dt[, `:=`(
      polity_code = as.character(polity_code),
      year = as.integer(year),
      item_code = as.integer(item_code),
      ha = as.numeric(value) * 1000
    )]
    dt <- dt[!is.na(polity_code) & !is.na(year) & !is.na(ha)]
    return(dt[, .(polity_code, year, item_code, ha)])
  }
  dt[, `:=`(
    area_code_fao = as.integer(area_code_fao),
    year = as.integer(year),
    item_code = as.integer(item_code),
    ha = as.numeric(value) * 1000
  )]
  dt <- dt[!is.na(area_code_fao) & !is.na(year) & !is.na(ha)]

  # Resolve FAOSTAT area code + year directly to `polity_code` at Boundary 1.
  # FAOSTAT aggregates with no polity (notably "China" 351, which overlaps
  # 41/96/128/214) resolve to NA and are dropped.
  dt[, polity_code := .apl_resolve_fao_polity(area_code_fao, year)]
  dt <- dt[!is.na(polity_code)]
  dt[, .(polity_code, year, item_code, ha)]
}

# One spelling for the "1000 ha" unit label, so a recased or respaced value
# still matches and a moved one is still visible to the guard below.
.rl_unit_key <- function(unit) {
  stringr::str_remove_all(stringr::str_to_lower(as.character(unit)), "\\s+")
}

# Refuse the two whole-table vocabularies this read selects on (whep#1034).
#
# `element == "Area"` and the unit label are not per-country filters: if
# either moves, EVERY row goes, `get_arable_permanent_land()` returns a
# zero-row table, and the land base it feeds becomes "no cropland anywhere"
# rather than an error. Nothing downstream can tell that from a country that
# genuinely reports none. This is whep#1016's mechanism, one pin along, and it
# is invisible to any rule written around `coalesce()` / `replace_na()` /
# `na.rm` -- none of them appear here.
#
# It is not hypothetical on this vocabulary. FAOSTAT recased `Export Quantity`
# to `Export quantity` between two shipped revisions, and the sibling
# `faostat-cbs-new` pin shipped every one of its 58,107 `Unit` values as the
# boolean `TRUE` (whep#1025), which is exactly the label this filter reads.
#
# The three `item_code` values are deliberately NOT checked here: item
# coverage legitimately varies by country and by fixture, so their absence is
# an absent ROW rather than an absent label, and needs a completeness
# assertion against an expected key lattice (whep#1073) instead.
.rl_check_vocabulary <- function(dt) {
  remedy <- c(
    i = "Source: the {.val faostat-landuse} pin, or the local
         {.file faostat_land_use.csv} under {.arg input_dir}.",
    i = "FAOSTAT has recased a label in a shipped revision before
         ({.val Export Quantity} to {.val Export quantity}), and the sibling
         {.val faostat-cbs-new} pin shipped every {.field Unit} value as the
         boolean {.val TRUE} (whep#1025)."
  )
  check_labels_supplied(dt, "element", "Area", details = remedy)
  check_labels_supplied(
    dt,
    "unit_key",
    .rl_unit_key("1000 ha"),
    details = remedy
  )
  invisible(dt)
}

.fetch_fao_rl <- function(data = NULL, input_dir = NULL) {
  if (!is.null(data)) {
    return(data)
  }
  if (!is.null(input_dir) && nzchar(input_dir)) {
    csv <- file.path(input_dir, "faostat_land_use.csv")
    pq <- list.files(input_dir, pattern = "\\.parquet$", full.names = TRUE)
    if (file.exists(csv)) {
      return(data.table::fread(csv, showProgress = FALSE))
    }
    if (length(pq) > 0L) {
      return(nanoparquet::read_parquet(pq[[1L]]))
    }
    cli::cli_abort(c(
      "No FAOSTAT RL land-use file found in {.path {input_dir}}.",
      "i" = "Expected {.file faostat_land_use.csv} or a {.file .parquet}."
    ))
  }
  whep_read_file("faostat-landuse")
}

# Turn the normalised RL long table into one wide row per (polity_code, year)
# with cropland_ha / arable_ha / permanent_ha, enforcing the FAO identity
# Cropland = Arable + Permanent (see Details).
.fao_rl_to_wide <- function(rl_long) {
  .check_required_cols(
    rl_long,
    c("polity_code", "year", "item_code", "ha"),
    "rl_long"
  )
  items <- .fao_rl_items()
  dt <- data.table::as.data.table(rl_long)
  w <- data.table::dcast(
    dt,
    polity_code + year ~ item_code,
    value.var = "ha",
    fun.aggregate = sum,
    fill = NA_real_
  )
  # Keep an unreported item as NA while preserving an explicitly reported zero.
  # The distinction is needed for all-permanent and all-arable economies.
  for (nm in as.character(items)) {
    if (!nm %in% names(w)) {
      w[, (nm) := NA_real_]
    }
  }
  w[, cropland_ha := get(as.character(items[["cropland"]]))]
  w[, arable_rep := get(as.character(items[["arable"]]))]
  w[, permanent_rep := get(as.character(items[["permanent"]]))]
  # Zero total cropland carries no physical land extension. Component zeros,
  # however, are valid observations and must remain distinguishable from NA.
  w[cropland_ha == 0, cropland_ha := NA_real_]

  # arable = reported Arable land; where absent but Cropland and Permanent are
  # present, fill from the FAO identity so all-permanent economies are kept.
  w[,
    arable_ha := data.table::fifelse(
      is.na(arable_rep) & !is.na(cropland_ha) & !is.na(permanent_rep),
      pmax(cropland_ha - permanent_rep, 0),
      arable_rep
    )
  ]
  w <- w[!is.na(cropland_ha) & !is.na(arable_ha)]
  w[, permanent_ha := pmax(cropland_ha - arable_ha, 0)]
  w[, .(
    polity_code = as.character(polity_code),
    year = as.integer(year),
    arable_ha = as.numeric(arable_ha),
    permanent_ha = as.numeric(permanent_ha),
    cropland_ha = as.numeric(cropland_ha)
  )]
}

# -- Pre-1961 LUH2 backcast ----------------------------------------------------

# Boundary-1 ISO3 + year -> `polity_code` bridge for LUH2 national readers,
# collapsing pre-split sibling ISO3s (SDN+SSD <= 2011 -> SUD-1956-2011;
# ETH+ERI <= 1992 -> ETH-1952-1993) directly onto historical polities.
.luh2_bridge_iso3c_polity <- function(dt) {
  dt <- data.table::as.data.table(dt)
  if (!is.integer(dt$year)) {
    dt <- data.table::copy(dt)
    dt[, year := as.integer(year)]
  }
  bridge <- data.table::as.data.table(.iso3_year_area_bridge(
    years = unique(dt$year),
    code_col = "polity_area_code",
    include_unmapped = TRUE,
    collapse_pre_split = TRUE
  ))
  if (nrow(bridge) == 0L) {
    out <- dt[0L]
    out[, polity_code := character(0L)]
    return(out)
  }
  bridge[, polity_code := .apl_resolve_fao_polity(area_code, year)]
  bridge <- bridge[!is.na(polity_code), .(iso3c, year, polity_code)]
  merge(dt, bridge, by = c("iso3c", "year"), sort = FALSE)
}

# Transitional Policy-11 helper: ISO3 -> `area_code` bridge retained solely for
# un-flipped `R/regime_yield_ratio.R` (SPAM undated `by_iso`). Drop once
# `R/regime_yield_ratio.R` flips to `polity_code`.
.luh2_bridge_iso3c <- function(dt) {
  dt <- data.table::as.data.table(dt)
  if ("year" %in% names(dt)) {
    if (!is.integer(dt$year)) {
      dt <- data.table::copy(dt)
      dt[, year := as.integer(year)]
    }
    bridge <- data.table::as.data.table(.iso3_year_area_bridge(
      years = unique(dt$year),
      code_col = "polity_area_code",
      include_unmapped = TRUE,
      collapse_pre_split = TRUE
    ))
    return(merge(dt, bridge, by = c("iso3c", "year"), sort = FALSE))
  }
  bridge <- data.table::as.data.table(.iso3_year_area_bridge(
    years = NULL,
    code_col = "polity_area_code",
    include_unmapped = TRUE
  ))
  merge(dt, bridge, by = "iso3c", sort = FALSE)
}

# National LUH2 area (ha) per (polity_code, year) for an arbitrary set of
# states, from the same `luh2-areas` input the cropland back-cast reads.
# Attaches transitional `area_code` at exit for un-flipped
# `R/polycell_land_uses.R`.
.luh2_national_states <- function(states, luh2_data = NULL) {
  dt <- .luh2_states_table(states, luh2_data = luh2_data)
  out <- dt[,
    .(luh2_ha = sum(Area_Mha, na.rm = TRUE) * 1e6),
    by = .(polity_code, year = as.integer(year))
  ]
  out[, area_code := .apl_polity_to_area_code(polity_code)]
  res <- tibble::as_tibble(out)
  attr(res, ".internal.selfref") <- NULL
  res
}

# The `luh2-areas` rows for `states`, with `year` and `polity_code` attached at
# Boundary 1. Shared by both LUH2 national readers so the label guard below sits
# once, where the filter is.
.luh2_states_table <- function(states, luh2_data = NULL) {
  raw <- if (!is.null(luh2_data)) {
    luh2_data
  } else {
    .read_input("luh2-areas", years = NULL, year_col = "Year")
  }
  # setnames() mutates by reference, so preserve a caller-owned data.table while
  # avoiding an extra full copy of the internally read LUH2 dataset.
  dt <- data.table::as.data.table(raw)
  if (!is.null(luh2_data) && data.table::is.data.table(raw)) {
    dt <- data.table::copy(dt)
  }
  if ("ISO3" %in% names(dt) && !"iso3c" %in% names(dt)) {
    data.table::setnames(dt, "ISO3", "iso3c")
  }
  if ("Year" %in% names(dt) && !"year" %in% names(dt)) {
    data.table::setnames(dt, "Year", "year")
  }
  .luh2_check_states(dt, states, whole = is.null(luh2_data))
  sub <- dt[Land_Use %in% states]
  if ("polity_code" %in% names(sub)) {
    checked <- .ensure_polity_key(sub, year_col = "year")
    out <- data.table::as.data.table(checked)
    out[, `:=`(
      polity_code = as.character(polity_code),
      year = as.integer(year)
    )]
    return(out[!is.na(polity_code)])
  }
  .luh2_bridge_iso3c_polity(sub)
}

# Refuse a `Land_Use` vocabulary that no longer carries the states a LUH2
# reader filters on (whep#1034).
#
# A renamed state does not raise: `Land_Use %in% states` drops its rows, the
# perennial (or grassland) area becomes 0, and the back-cast still tiles
# cropland exactly -- it just carries the FAO 1961 share back unchanged, or
# builds no pre-1961 pasture at all. Nothing downstream can tell that from a
# measurement. This is whep#1016's mechanism on the `luh2-areas` pin.
#
# `whole = TRUE` is the registered pin: it is global, and every requested state
# exists somewhere in the world (the pin carries all twelve LUH2 states in
# every year), so any one missing is a truncated or relabelled pin.
#
# A caller-supplied table (`whole = FALSE`) may legitimately be a subset -- a
# fixture or a region with no perennial cropland -- so a missing state is
# refused only when it cannot be that: when NONE of the requested states is
# present (the filter would keep nothing), or when the table also carries a
# label outside the LUH2 state vocabulary (Hurtt et al. 2020;
# `.luh2_class_lookup()`), which is what a rename looks like.
.luh2_check_states <- function(dt, states, whole = TRUE) {
  remedy <- c(
    i = "Source: the {.val luh2-areas} pin, or the table passed as
         {.arg luh2_data}. Its {.field Land_Use} column holds the LUH2 v2h
         state names ({.val c3ann}, {.val c3per}, {.val pastr}, ...)."
  )
  if (whole || !rlang::has_name(dt, "Land_Use")) {
    return(check_labels_supplied(dt, "Land_Use", states, details = remedy))
  }
  observed <- unique(as.character(dt$Land_Use))
  missing <- setdiff(states, observed)
  unknown <- setdiff(observed, .luh2_class_lookup()$state)
  moved <- length(missing) == length(unique(states)) ||
    (length(missing) > 0L && length(unknown) > 0L)
  if (moved) {
    check_labels_supplied(dt, "Land_Use", states, details = remedy)
  }
  invisible(dt)
}

# Per (polity_code, year) LUH2 annual vs perennial cropland (Mha -> ha), mapped
# to `polity_code` at Boundary 1. annual = c3ann+c4ann+c3nfx,
# perennial = c3per+c4per. Attaches transitional `area_code` at exit for
# un-flipped `R/regime_yield_ratio.R`.
.read_luh2_cft <- function(luh2_data = NULL) {
  annual <- c("c3ann", "c4ann", "c3nfx")
  perennial <- c("c3per", "c4per")
  dt <- .luh2_states_table(c(annual, perennial), luh2_data = luh2_data)
  dt[, kind := data.table::fifelse(Land_Use %in% annual, "annual", "perennial")]

  agg <- dt[,
    .(area_ha = sum(Area_Mha, na.rm = TRUE) * 1e6),
    by = .(polity_code, year = as.integer(year), kind)
  ]
  w <- data.table::dcast(
    agg,
    polity_code + year ~ kind,
    value.var = "area_ha",
    fill = 0
  )
  # Structural zeros: `.luh2_check_states()` has already refused a moved
  # label, so a kind with no column here is one the supplied table carries no
  # state of (a fixture or subset without perennial cropland).
  if (!"annual" %in% names(w)) {
    w[, annual := 0]
  }
  if (!"perennial" %in% names(w)) {
    w[, perennial := 0]
  }
  w[, luh2_cropland := annual + perennial]
  # Transitional Policy-11 boundary column for un-flipped `R/regime_yield_ratio.R`.
  w[, area_code := .apl_polity_to_area_code(polity_code)]
  w
}

# Backcast arable/permanent for years < 1961 by splicing the LUH2 perennial
# fraction and cropland shape onto the FAO 1961 anchor on `polity_code` (see
# Details on the exported function).
.luh2_perennial_backcast <- function(
  fao,
  years = NULL,
  luh2_data = NULL,
  imputation_method = "legacy",
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
) {
  anchor_year <- 1961L
  fao_in <- .ensure_polity_key(fao)
  fao_dt <- data.table::as.data.table(fao_in)
  anchor <- fao_dt[
    year == anchor_year & !is.na(polity_code),
    .(
      polity_code = as.character(polity_code),
      year = as.integer(year),
      fao_crop1961 = cropland_ha,
      fao_permfrac1961 = permanent_ha / cropland_ha
    )
  ]
  if (nrow(anchor) == 0L) {
    return(NULL)
  }

  luh2 <- .read_luh2_cft(luh2_data = luh2_data)
  pre_years <- sort(unique(luh2[year < anchor_year, year]))
  if (!is.null(years)) {
    pre_years <- pre_years[pre_years %in% years]
  }
  if (length(pre_years) == 0L) {
    return(NULL)
  }

  if (!identical(imputation_method, "legacy")) {
    return(.luh2_panel_backcast(
      fao_dt = fao_dt,
      anchor = anchor,
      luh2 = luh2,
      pre_years = pre_years,
      method = imputation_method,
      max_gap = max_gap,
      max_jump = max_jump,
      breaks = breaks,
      include_uncertainty = include_uncertainty
    ))
  }

  luh2_anchor <- luh2[
    year == anchor_year,
    .(
      polity_code,
      year,
      luh2_crop1961 = luh2_cropland,
      luh2_permfrac1961 = data.table::fifelse(
        luh2_cropland > 0,
        perennial / luh2_cropland,
        NA_real_
      )
    )
  ]
  anchors <- merge(anchor, luh2_anchor, by = c("polity_code", "year"))
  anchors <- anchors[luh2_crop1961 > 0]
  anchors[, year := NULL]

  pre <- luh2[
    year %in% pre_years,
    .(polity_code, year, perennial, luh2_cropland)
  ]
  pre <- merge(pre, anchors, by = "polity_code")

  pre <- .apl_apply_legacy_guards(pre, anchor_year, max_gap, max_jump, breaks)
  if (nrow(pre) == 0L) {
    return(NULL)
  }

  pre[,
    luh2_permfrac := data.table::fifelse(
      luh2_cropland > 0,
      perennial / luh2_cropland,
      NA_real_
    )
  ]
  # Splice: cropland level and perennial fraction each rescaled to the FAO 1961
  # value by their LUH2 ratio to 1961, so both match FAO exactly at the splice.
  pre[, cropland_ha := fao_crop1961 * luh2_cropland / luh2_crop1961]
  pre[,
    permfrac := data.table::fifelse(
      is.na(luh2_permfrac) | is.na(luh2_permfrac1961) | luh2_permfrac1961 == 0,
      fao_permfrac1961,
      fao_permfrac1961 * luh2_permfrac / luh2_permfrac1961
    )
  ]
  pre[, permfrac := pmin(pmax(permfrac, 0), 1)]
  pre[, `:=`(
    permanent_ha = permfrac * cropland_ha,
    arable_ha = (1 - permfrac) * cropland_ha
  )]
  pre[, source := "luh2"]
  res <- pre[
    is.finite(cropland_ha) & cropland_ha > 0,
    .(
      polity_code = as.character(polity_code),
      year = as.integer(year),
      arable_ha,
      permanent_ha,
      cropland_ha,
      source
    )
  ]
  if (isTRUE(include_uncertainty)) {
    data.table::set(res, j = ".apl_status", value = rep("imputed", nrow(res)))
    data.table::set(res, j = ".apl_sd_log", value = rep(NA_real_, nrow(res)))
    data.table::set(res, j = ".apl_lower", value = rep(NA_real_, nrow(res)))
    data.table::set(res, j = ".apl_upper", value = rep(NA_real_, nrow(res)))
  }
  res
}

# -- Bounded gapfilling and panel-model helpers --------------------------------

.apl_validate_gap_opts <- function(
  imputation_method,
  choices,
  max_gap,
  max_jump,
  breaks,
  include_uncertainty
) {
  method <- rlang::arg_match(imputation_method, values = choices)
  max_gap <- .validate_max_gap(max_gap, allow_null = FALSE)
  max_jump <- .validate_max_jump(max_jump)
  breaks <- .apl_validate_breaks(breaks)
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be a single `TRUE` or `FALSE`."
    )
  }
  list(
    method = method,
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks,
    include_uncertainty = include_uncertainty
  )
}

.apl_validate_breaks <- function(breaks) {
  if (is.null(breaks) || length(breaks) == 0L) {
    return(NULL)
  }
  if (!is.numeric(breaks) || any(!is.finite(breaks))) {
    cli::cli_abort(
      "{.arg breaks} must be `NULL` or a numeric vector of finite years."
    )
  }
  sort(unique(as.numeric(breaks)))
}

.apl_breaks_tbl <- function(breaks) {
  if (is.null(breaks) || length(breaks) == 0L) {
    return(NULL)
  }
  tibble::tibble(year = as.integer(breaks))
}

.apl_polity_regions <- function(polity_codes) {
  pr <- whep::polity_regions
  idx <- match(as.character(polity_codes), as.character(pr[["polity_code"]]))
  reg <- as.character(pr[["region"]][idx])
  reg[is.na(reg) | !nzchar(reg)] <- "__global__"
  reg
}

.apl_apply_legacy_guards <- function(
  pre,
  anchor_year,
  max_gap,
  max_jump,
  breaks
) {
  if (nrow(pre) == 0L) {
    return(pre)
  }
  if (is.finite(max_gap)) {
    dist <- anchor_year - pre[["year"]]
    keep_gap <- max_gap > 0 & is.finite(dist) & dist <= max_gap
    pre <- pre[keep_gap]
  }
  if (!is.null(breaks) && nrow(pre) > 0L) {
    pre_cuts <- breaks[breaks <= anchor_year]
    if (length(pre_cuts) > 0L) {
      pre <- pre[pre[["year"]] >= max(pre_cuts)]
    }
  }
  if (is.finite(max_jump) && nrow(pre) > 0L) {
    ratios <- .jump_ratio(pre[["luh2_cropland"]], pre[["luh2_crop1961"]])
    pre <- pre[ratios <= max_jump]
  }
  pre
}

.apl_panel_max_jump <- function(res_dt, by_cols, val_nm, max_jump) {
  dt <- data.table::as.data.table(res_dt)
  if (!is.finite(max_jump) || nrow(dt) == 0L) {
    return(dt)
  }
  sort_cols <- c(by_cols, "year")
  data.table::setorderv(dt, sort_cols)
  grp <- data.table::rleidv(dt, cols = by_cols)
  raw_v <- as.numeric(dt[["value_raw"]])
  is_obs <- is.finite(raw_v)
  idx <- ifelse(is_obs, seq_len(nrow(dt)), NA_integer_)
  l_idx <- data.table::nafill(idx, "locf")
  r_idx <- data.table::nafill(idx, "nocb")
  ok_l <- !is.na(l_idx) & grp[l_idx] == grp
  ok_r <- !is.na(r_idx) & grp[r_idx] == grp
  v0 <- ifelse(ok_l, raw_v[ifelse(ok_l, l_idx, 1L)], NA_real_)
  v1 <- ifelse(ok_r, raw_v[ifelse(ok_r, r_idx, 1L)], NA_real_)
  bad <- dt[["gap_position"]] == "interior" &
    dt[["status"]] == "imputed" &
    ok_l &
    ok_r &
    (.jump_ratio(v0, v1) > max_jump)
  if (any(bad)) {
    vals <- dt[[val_nm]]
    vals[bad] <- NA_real_
    data.table::set(dt, j = val_nm, value = vals)
    st <- dt[["status"]]
    st[bad] <- "beyond_cap"
    data.table::set(dt, j = "status", value = st)
    for (col in c("sd_log", "lower", "upper")) {
      v <- dt[[col]]
      v[bad] <- NA_real_
      data.table::set(dt, j = col, value = v)
    }
  }
  dt
}

.apl_run_panel_impute <- function(data, val_nm, by_cols, method, opts) {
  val_sym <- rlang::sym(val_nm)
  if (!identical(method, "kalman_llt") || nrow(data) == 0L) {
    return(impute_whep_panel(
      data,
      !!val_sym,
      time_col = year,
      .by = by_cols,
      method = method,
      options = opts
    ))
  }
  # Guard against base R/panel_model.R:1126 NA variance on 3-anchor constant
  # series under kalman_llt (stats::var(diff(diffs)) on length-1 vector).
  vals <- as.numeric(data[[val_nm]])
  keys <- .panel_make_key(data, by_cols)
  idx_by_key <- split(seq_len(nrow(data)), keys)
  const3 <- vapply(
    idx_by_key,
    function(ii) {
      v <- vals[ii]
      vp <- v[is.finite(v) & v > 0]
      if (length(vp) != 3L) {
        return(FALSE)
      }
      vv <- stats::var(log(vp))
      !is.finite(vv) || vv <= 1e-12
    },
    logical(1L)
  )
  if (!any(const3)) {
    return(impute_whep_panel(
      data,
      !!val_sym,
      time_col = year,
      .by = by_cols,
      method = method,
      options = opts
    ))
  }
  is_c3 <- keys %in% names(const3)[const3]
  parts <- list()
  if (any(!is_c3)) {
    parts[[length(parts) + 1L]] <- impute_whep_panel(
      data[!is_c3, , drop = FALSE],
      !!val_sym,
      time_col = year,
      .by = by_cols,
      method = method,
      options = opts
    )
  }
  parts[[length(parts) + 1L]] <- impute_whep_panel(
    data[is_c3, , drop = FALSE],
    !!val_sym,
    time_col = year,
    .by = by_cols,
    method = "ssm_local",
    options = opts
  )
  out <- dplyr::bind_rows(parts)
  ord_cols <- c(by_cols, "year")
  ord_list <- lapply(ord_cols, function(col) out[[col]])
  out[do.call(order, ord_list), , drop = FALSE]
}

.apl_panel_opts <- function(panel, method, max_gap, breaks, proxy_col = NULL) {
  opts <- list(
    denoise_observed = FALSE,
    max_distance = max_gap,
    max_interior_gap = max_gap,
    beyond_cap = "leave_open",
    breaks = .apl_breaks_tbl(breaks)
  )
  if (identical(method, "ssm_peer")) {
    opts$peer_by <- ".apl_region"
  }
  if (identical(method, "ssm_proxy") && !is.null(proxy_col)) {
    opts$proxy_col <- proxy_col
    opts$proxy_beta <- 1.0
    if (".apl_obs_sd" %in% names(panel)) {
      opts$obs_sd_col <- ".apl_obs_sd"
    }
  }
  opts
}

.luh2_panel_backcast <- function(
  fao_dt,
  anchor,
  luh2,
  pre_years,
  method,
  max_gap,
  max_jump,
  breaks,
  include_uncertainty
) {
  elig_pols <- unique(anchor[["polity_code"]])
  pre_mask <- luh2[["year"]] %in%
    pre_years &
    luh2[["polity_code"]] %in% elig_pols
  if (!any(pre_mask)) {
    return(NULL)
  }
  luh2_sub <- luh2[pre_mask]
  luh2_c <- as.numeric(luh2_sub[["luh2_cropland"]])
  luh2_p <- as.numeric(luh2_sub[["perennial"]])
  pre_panel <- data.table::data.table(
    polity_code = as.character(luh2_sub[["polity_code"]]),
    year = as.integer(luh2_sub[["year"]]),
    cropland_ha = NA_real_,
    permfrac = NA_real_,
    luh2_cropland = luh2_c,
    luh2_permfrac = ifelse(luh2_c > 0, luh2_p / luh2_c, NA_real_)
  )

  anc_mask <- fao_dt[["polity_code"]] %in%
    elig_pols &
    fao_dt[["year"]] >= 1961L &
    fao_dt[["year"]] <= 1975L
  fao_anc <- fao_dt[anc_mask]
  anc_panel <- data.table::data.table(
    polity_code = as.character(fao_anc[["polity_code"]]),
    year = as.integer(fao_anc[["year"]]),
    cropland_ha = as.numeric(fao_anc[["cropland_ha"]]),
    permfrac = as.numeric(fao_anc[["permanent_ha"]]) /
      as.numeric(fao_anc[["cropland_ha"]])
  )

  luh2_anc_src <- data.table::data.table(
    polity_code = as.character(luh2[["polity_code"]]),
    year = as.integer(luh2[["year"]]),
    luh2_cropland = as.numeric(luh2[["luh2_cropland"]]),
    luh2_permfrac = ifelse(
      as.numeric(luh2[["luh2_cropland"]]) > 0,
      as.numeric(luh2[["perennial"]]) / as.numeric(luh2[["luh2_cropland"]]),
      NA_real_
    )
  )
  anc_panel <- merge(
    anc_panel,
    luh2_anc_src,
    by = c("polity_code", "year"),
    all.x = TRUE
  )

  if (identical(method, "ssm_proxy")) {
    ok_1961 <- anc_panel[["year"]] == 1961L &
      is.finite(anc_panel[["luh2_cropland"]]) &
      anc_panel[["luh2_cropland"]] > 0
    keep_pols <- unique(anc_panel[["polity_code"]][ok_1961])
    pre_panel <- pre_panel[pre_panel[["polity_code"]] %in% keep_pols]
    anc_panel <- anc_panel[anc_panel[["polity_code"]] %in% keep_pols]
    if (nrow(pre_panel) == 0L) {
      return(NULL)
    }
  }

  panel <- data.table::rbindlist(list(pre_panel, anc_panel), use.names = TRUE)
  data.table::setorderv(panel, c("polity_code", "year"))
  if (identical(method, "ssm_peer")) {
    data.table::set(
      panel,
      j = ".apl_region",
      value = .apl_polity_regions(panel[["polity_code"]])
    )
  }
  if (identical(method, "ssm_proxy")) {
    obs_sd <- .compute_robust_anchor_sd(
      panel,
      group_cols = "polity_code",
      value_col = "cropland_ha",
      proxy_col = "luh2_cropland",
      anchor_window = 1961L:1965L
    )
    data.table::set(panel, j = ".apl_obs_sd", value = obs_sd)
  }

  opts <- .apl_panel_opts(
    panel,
    method = method,
    max_gap = max_gap,
    breaks = breaks,
    proxy_col = if (identical(method, "ssm_proxy")) "luh2_cropland" else NULL
  )
  imp_c <- data.table::as.data.table(.apl_run_panel_impute(
    panel,
    val_nm = "cropland_ha",
    by_cols = "polity_code",
    method = method,
    opts = opts
  ))

  pf_imp <- .apl_impute_permfrac(panel, anchor, method, max_gap, breaks)
  imp_c <- merge(imp_c, pf_imp, by = c("polity_code", "year"), all.x = TRUE)

  pre_out <- imp_c[imp_c[["year"]] < 1961L]
  if (is.finite(max_jump) && nrow(pre_out) > 0L) {
    a_idx <- match(pre_out[["polity_code"]], anchor[["polity_code"]])
    anc_val <- anchor[["fao_crop1961"]][a_idx]
    pre_out <- pre_out[
      .jump_ratio(pre_out[["cropland_ha"]], anc_val) <= max_jump
    ]
  }
  c_val <- as.numeric(pre_out[["cropland_ha"]])
  keep <- is.finite(c_val) & c_val > 0
  if (!any(keep)) {
    return(NULL)
  }
  pre_out <- pre_out[keep]
  c_val <- as.numeric(pre_out[["cropland_ha"]])
  pf_val <- pmin(pmax(as.numeric(pre_out[[".pf_hat"]]), 0), 1)
  res <- data.table::data.table(
    polity_code = as.character(pre_out[["polity_code"]]),
    year = as.integer(pre_out[["year"]]),
    arable_ha = (1 - pf_val) * c_val,
    permanent_ha = pf_val * c_val,
    cropland_ha = c_val,
    source = rep(paste0("luh2_", method), nrow(pre_out))
  )
  if (isTRUE(include_uncertainty)) {
    data.table::set(
      res,
      j = ".apl_status",
      value = as.character(pre_out[["status"]])
    )
    data.table::set(
      res,
      j = ".apl_sd_log",
      value = as.numeric(pre_out[["sd_log"]])
    )
    data.table::set(
      res,
      j = ".apl_lower",
      value = as.numeric(pre_out[["lower"]])
    )
    data.table::set(
      res,
      j = ".apl_upper",
      value = as.numeric(pre_out[["upper"]])
    )
  }
  res
}

.apl_impute_permfrac <- function(panel, anchor, method, max_gap, breaks) {
  a_idx <- match(panel[["polity_code"]], anchor[["polity_code"]])
  fallback_pf <- anchor[["fao_permfrac1961"]][a_idx]
  pf_vec <- as.numeric(panel[["permfrac"]])

  if (identical(method, "ssm_proxy")) {
    ok_pf <- is.finite(panel[["luh2_permfrac"]]) & panel[["luh2_permfrac"]] > 0
    has_anc_pf <- unique(panel[["polity_code"]][
      panel[["year"]] == 1961L & ok_pf & is.finite(pf_vec) & pf_vec > 0
    ])
  } else {
    has_anc_pf <- unique(panel[["polity_code"]][is.finite(pf_vec) & pf_vec > 0])
  }

  out_pf <- fallback_pf
  if (length(has_anc_pf) > 0L) {
    sub_mask <- panel[["polity_code"]] %in% has_anc_pf
    sub_p <- data.table::copy(panel[sub_mask])
    if (identical(method, "ssm_proxy")) {
      obs_sd <- .compute_robust_anchor_sd(
        sub_p,
        group_cols = "polity_code",
        value_col = "permfrac",
        proxy_col = "luh2_permfrac",
        anchor_window = 1961L:1965L
      )
      data.table::set(sub_p, j = ".apl_obs_sd", value = obs_sd)
    }
    pf_opts <- .apl_panel_opts(
      sub_p,
      method = method,
      max_gap = max_gap,
      breaks = breaks,
      proxy_col = if (identical(method, "ssm_proxy")) "luh2_permfrac" else NULL
    )
    imp_pf <- .apl_run_panel_impute(
      sub_p,
      val_nm = "permfrac",
      by_cols = "polity_code",
      method = method,
      opts = pf_opts
    )
    key_all <- paste0(panel[["polity_code"]], "\x1f", panel[["year"]])
    key_sub <- paste0(imp_pf[["polity_code"]], "\x1f", imp_pf[["year"]])
    hit <- match(key_sub, key_all)
    est_pf <- as.numeric(imp_pf[["permfrac"]])
    ok_est <- !is.na(hit) & is.finite(est_pf)
    out_pf[hit[ok_est]] <- est_pf[ok_est]
  }

  out_pf[!is.finite(out_pf)] <- 0
  data.table::data.table(
    polity_code = as.character(panel[["polity_code"]]),
    year = as.integer(panel[["year"]]),
    .pf_hat = pmin(pmax(out_pf, 0), 1)
  )
}

.apl_fill_fao_gaps <- function(fao, years, opts) {
  if (identical(opts$method, "legacy") || nrow(fao) == 0L) {
    return(fao)
  }
  pols <- unique(fao[["polity_code"]])
  grid_parts <- lapply(pols, function(p) {
    yrs_p <- sort(unique(fao[["year"]][fao[["polity_code"]] == p]))
    if (length(yrs_p) < 2L) {
      return(NULL)
    }
    full_yrs <- seq.int(yrs_p[[1L]], yrs_p[[length(yrs_p)]])
    miss <- setdiff(full_yrs, yrs_p)
    if (!is.null(years)) {
      miss <- intersect(miss, years)
    }
    if (length(miss) == 0L) {
      return(NULL)
    }
    data.table::data.table(
      polity_code = rep(p, length(full_yrs)),
      year = as.integer(full_yrs)
    )
  })
  grid_parts <- grid_parts[!vapply(grid_parts, is.null, logical(1L))]
  if (length(grid_parts) == 0L) {
    return(fao)
  }

  grid <- data.table::rbindlist(grid_parts)
  panel <- merge(
    grid,
    data.table::as.data.table(fao),
    by = c("polity_code", "year"),
    all.x = TRUE
  )
  data.table::set(
    panel,
    j = "permfrac",
    value = as.numeric(panel[["permanent_ha"]]) /
      as.numeric(panel[["cropland_ha"]])
  )
  fill_method <- if (identical(opts$method, "ssm_proxy")) {
    "ssm_local"
  } else {
    opts$method
  }
  if (identical(fill_method, "ssm_peer")) {
    data.table::set(
      panel,
      j = ".apl_region",
      value = .apl_polity_regions(panel[["polity_code"]])
    )
  }
  p_opts <- .apl_panel_opts(
    panel,
    method = fill_method,
    max_gap = opts$max_gap,
    breaks = opts$breaks
  )
  imp_c <- .apl_panel_max_jump(
    .apl_run_panel_impute(
      panel,
      val_nm = "cropland_ha",
      by_cols = "polity_code",
      method = fill_method,
      opts = p_opts
    ),
    by_cols = "polity_code",
    val_nm = "cropland_ha",
    max_jump = opts$max_jump
  )
  imp_p <- .apl_run_panel_impute(
    panel,
    val_nm = "permfrac",
    by_cols = "polity_code",
    method = fill_method,
    opts = p_opts
  )
  pf_hat <- as.numeric(imp_p[["permfrac"]])
  pf_hat[!is.finite(pf_hat)] <- 0
  pf_hat <- pmin(pmax(pf_hat, 0), 1)

  added_mask <- is.na(imp_c[["value_raw"]]) &
    is.finite(imp_c[["cropland_ha"]]) &
    imp_c[["cropland_ha"]] > 0
  if (!any(added_mask)) {
    return(fao)
  }
  sub <- imp_c[added_mask]
  c_v <- as.numeric(sub[["cropland_ha"]])
  pf_v <- pf_hat[added_mask]
  added <- data.table::data.table(
    polity_code = as.character(sub[["polity_code"]]),
    year = as.integer(sub[["year"]]),
    arable_ha = (1 - pf_v) * c_v,
    permanent_ha = pf_v * c_v,
    cropland_ha = c_v,
    source = rep(paste0("fao_", opts$method), nrow(sub))
  )
  if (isTRUE(opts$include_uncertainty)) {
    data.table::set(
      added,
      j = ".apl_status",
      value = as.character(sub[["status"]])
    )
    data.table::set(
      added,
      j = ".apl_sd_log",
      value = as.numeric(sub[["sd_log"]])
    )
    data.table::set(
      added,
      j = ".apl_lower",
      value = as.numeric(sub[["lower"]])
    )
    data.table::set(
      added,
      j = ".apl_upper",
      value = as.numeric(sub[["upper"]])
    )
  }
  dplyr::bind_rows(fao, added)
}

.apl_finalise_unc <- function(res, include_uncertainty) {
  if (!isTRUE(include_uncertainty)) {
    drop_cols <- intersect(
      c(".apl_status", ".apl_sd_log", ".apl_lower", ".apl_upper"),
      names(res)
    )
    if (length(drop_cols) > 0L) {
      res <- res[, setdiff(names(res), drop_cols), drop = FALSE]
    }
    return(res)
  }
  n <- nrow(res)
  is_obs <- res[["source"]] == "fao"
  st <- if (".apl_status" %in% names(res)) {
    as.character(res[[".apl_status"]])
  } else {
    rep(NA_character_, n)
  }
  sd_v <- if (".apl_sd_log" %in% names(res)) {
    as.numeric(res[[".apl_sd_log"]])
  } else {
    rep(NA_real_, n)
  }
  lo_v <- if (".apl_lower" %in% names(res)) {
    as.numeric(res[[".apl_lower"]])
  } else {
    rep(NA_real_, n)
  }
  hi_v <- if (".apl_upper" %in% names(res)) {
    as.numeric(res[[".apl_upper"]])
  } else {
    rep(NA_real_, n)
  }

  st[is_obs] <- "observed"
  st[is.na(st)] <- "imputed"
  sd_v[is_obs] <- 0
  lo_v[is_obs] <- as.numeric(res[["cropland_ha"]])[is_obs]
  hi_v[is_obs] <- as.numeric(res[["cropland_ha"]])[is_obs]

  res$imputation_status <- st
  res$value_sd_log <- sd_v
  res$value_lower <- lo_v
  res$value_upper <- hi_v
  drop_cols <- intersect(
    c(".apl_status", ".apl_sd_log", ".apl_lower", ".apl_upper"),
    names(res)
  )
  if (length(drop_cols) > 0L) {
    res <- res[, setdiff(names(res), drop_cols), drop = FALSE]
  }
  res
}

.example_arable_permanent_land <- function() {
  tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha, ~cropland_ha, ~source,
    222L, 2020L, 2831300, 2119200, 4950500, "fao",
    222L, 1960L, 2600000, 1500000, 4100000, "luh2"
  ) |>
    .add_reporting_polity_columns()
}

#' Build a per-crop physical land extension with FAO fallow-inclusive arable land.
#'
#' @description
#' Turn per-crop harvested-derived physical area into a fallow-inclusive physical
#' land extension whose arable-crop total reconciles to FAO's physical
#' **Arable land** and whose perennial-crop total reconciles to FAO's physical
#' **Permanent crops** ([get_arable_permanent_land()]), per `(polity_code,
#' year)` (Policy 11, whep#1674).
#'
#' This is the FAO-land-base analogue of [build_cropgrids_land_extension()]`(source
#' = "cropgrids_fallow")`. The existing method takes the fallow *magnitude* from
#' FAOSTAT "Temporary fallow" (item 6640, a sparse and, for many rain-fed
#' economies, absent series) applied to a single CROPGRIDS 2020 snapshot. Here
#' the fallow magnitude is the physical arable land that carried no harvest in
#' that specific year, `FAO Arable land - sum(cropped arable physical)`, so a
#' drought year's resting cropland is charged to the crops whose rotation it
#' supports and the arable-crop footprint totals match FAO's land survey in every
#' year (see the Tunisia/Portugal motivation in [get_arable_permanent_land()]).
#'
#' Reconciliation, per `(polity_code, year)`:
#' - **Arable crops** (`items_prod_full$Herb_Woody != "Woody"`): rotational
#'   fallow `max(0, arable_ha - S)` (with `S` the cropped arable physical total)
#'   is distributed with [attribute_fallow_to_crops()] using `fallow_weights`, so
#'   the arable total reaches `arable_ha`. Where the cropped physical already
#'   exceeds `arable_ha` (heavy multi-cropping, or inflated fodder harvested
#'   area) there is no fallow to add and the arable crops are scaled down to
#'   `arable_ha` instead, the physical-container correction. Either way the
#'   arable total equals FAO `arable_ha` by construction.
#' - **Perennial crops** (`Herb_Woody == "Woody"`) receive no fallow and are
#'   scaled so their total equals FAO `permanent_ha`, preserving the within-group
#'   physical pattern.
#' A positive target without a corresponding arable crop row or positive
#' perennial base area cannot be reconciled without inventing a crop
#' allocation; `unsupported_target` decides what happens to it (see the
#' unsupported-target section).
#'
#' This is the crop-side default of the land-balance footprint
#' ([build_land_balance_footprint()]).
#'
#' @section Temporary grassland (no double-count):
#' FAO's **Arable land** total includes *temporary meadows and pastures* —
#' temporary grassland is part of cropland, not grassland. That land is also
#' reported separately as CBS 3002 (`Temporary grassland`) by
#' [build_grassland_land_extension()], so summing both extensions naively would
#' count it twice. Pass that grassland occupation as `temporary_grassland` and
#' its CBS 3002 is netted out of the arable target before reconciling ordinary
#' crops, enforcing the invariant per `(polity_code, year)`
#' `ordinary crop occupation (incl. fallow) + CBS 3002 = FAO Arable land`. The
#' land-balance footprint ([build_land_balance_footprint()]) does exactly this,
#' passing the grassland occupation it has already built. When
#' `temporary_grassland` is `NULL` (default) the grassland occupation extension
#' is built internally so netting still happens — correct but slow, since that
#' build reruns much of the pipeline; supply the table to avoid the rebuild.
#' Where modelled CBS 3002 exceeds FAO Arable land (survey vs.
#' fodder-reconstruction mismatch) the arable target is clamped at 0 and a
#' warning is emitted.
#'
#' @section Netting basis, and the 2019/2020 seam:
#' Modelled CBS 3002 comes from EU AgriDB alone — FAOSTAT production item 996
#' is in neither production pin, and the EU AgriDB fodder source runs
#' 1961-2019 for all 28 of its region keys. So over 2001-2023 the netting term
#' exists for **26 EU polities and the years 2001-2019 only**, and is
#' identically zero everywhere else. For those 26 polities the arable target
#' therefore steps **from 96.4 Mha in 2019 to 103 Mha in 2020** while their own
#' FAO arable land *falls*, so ordinary arable crops there gain land with no
#' land-use change behind it. Measured over 2001-2023 on the real inputs, the
#' land the netting removes is 8.2-9.8 Mha a year to 2019 and **exactly 0** from
#' 2020. `temp_grassland_basis` exposes the alternatives measured in whep#937
#' and whep#354; `"modelled"` remains the default so this argument changes no
#' published number until a basis is chosen deliberately.
#' `temp_grassland_netted_ha` in the output, and
#' [check_arable_composition()], make the switch-off visible either way.
#' `temp_grassland_source` says, per country-year, which source supplied the
#' netted term: `"modelled_cbs_3002"`, `"fao_6633_official"` or
#' `"fao_6633_all"`, or `"absent"` where the chosen basis has no value there,
#' so a country-year with no measurement never reads as one with no temporary
#' meadows. On the real 2001-2023 inputs under `"modelled"`, 494 of the
#' 4,549 country-years in the output are `"modelled_cbs_3002"` (26 polities,
#' 2001-2019) and the other 4,055 are `"absent"`, including all 787 from 2020.
#' Under the `"fao_*"` bases the column also separates a reported value that
#' nets 0 ha from a missing report: 103 country-years under `"fao_official"`
#' and 993 under `"fao_all"` have a value yet net nothing, and before this
#' column they read exactly like the country-years with no value at all.
#'
#' FAO's own item 6633 "Temporary meadows and pastures" measures the same
#' concept, runs 2001-2023, and is what the `"fao_*"` bases read. It is not a
#' drop-in replacement: only ~19% of it is an official value, Greece and Poland
#' are imputed zeros throughout while WHEP models 2.10 and 4.78 Mha there, and
#' its scope is country-dependent — for Ireland, Sweden, the United Kingdom,
#' the Netherlands, Belgium, Luxembourg and Czechia it equals WHEP's CBS 3002
#' to the digit, while for Germany, Italy, Romania, Spain, Denmark, Austria and
#' Bulgaria it is 3-40 times larger and lands near the whole green-fodder
#' group. `validation/temp_grassland_6633.R` records that comparison.
#'
#' @section Fodder gap:
#' FAOSTAT's fodder tonnage (`faostat-production-old`, production only, no
#' harvested area at all) runs to 2013, whose rows `.combine_fodder()` drops,
#' so it effectively ends in 2012; EU AgriDB, the only other source, ends in
#' 2019. Fodder harvested area is reconstructed from those two, so a build
#' reaching 2020 has **no fodder at all** from that year: measured over
#' 2001-2023 on the real inputs, fodder is 9.2% of the reconciled arable land
#' extension in 2001 and 7.6% in 2019, then **0%** from 2020, with ordinary
#' arable crops absorbing the difference (whep#938). A second, earlier
#' composition change sits inside the covered window: from 2013 the
#' FAOSTAT-derived fodder area disappears and the 2012 area is carried forward,
#' 2.2 Mha in 2012 and 75.0 Mha from 2013, held flat to 2019. Production rows
#' say so in `source` (`"DM_yield_estimate_carried_forward"`, whep#1027), but
#' this extension does not see `source`, and fodder is present on both sides
#' of 2013, so [check_arable_composition()] does not flag that year.
#' `fodder_gap` exposes the treatments; `"as_reported"` remains the default.
#' Whatever the treatment, `fodder_coverage` in the output marks every
#' country-year after the fodder input stops as `"lapsed"`, and
#' [check_series_jumps()] with `dropouts = TRUE` flags each fodder series at
#' the year it stops.
#'
#' @section Unsupported land targets:
#' FAO reports positive land for some country-years in which the crop panel has
#' nothing of the matching kind to carry it, so the reconciliation has no crop
#' to attribute the land to. Over the full 1850-2023 span on the real default
#' inputs there are 923 such country-years (whep#1026):
#' - **arable**: 33 polity-years, all Marshall Islands (`MHL-1874-2025`),
#'   1991-2023, 500 ha of FAO Arable land each (16,500 ha in total) with no
#'   arable crop row at all -- its only crop area is perennial.
#' - **permanent crops**: 890 country-years in 8 areas whose perennial base
#'   area is zero: Poland (173) 1850-1964, 27.72 Mha summed over years
#'   (up to 287,779 ha in a year); Nepal (149) 1850-1973, 2.40 Mha;
#'   Burkina Faso (233) 1850-1976, 1.35 Mha; Denmark (54) 1850-1984,
#'   1.10 Mha; Saint Kitts and Nevis (188) 1850-1984, 0.67 Mha;
#'   Sweden (210) 1850-1965, 0.39 Mha; Chad (39) 1850-1984, 0.35 Mha;
#'   Mongolia (141) 1983-1985, 3,000 ha. 33.98 Mha summed over all
#'   890 country-years.
#'
#' Before whep#1026 this was an error, which made the function's own documented
#' span unreachable and blocked [build_land_balance_footprint()] entirely.
#' `unsupported_target` now selects the treatment, and none of them invents a
#' crop allocation:
#' - `"unallocated"` (default) keeps the hectares in the ledger as one row per
#'   affected polity-year with `item_cbs_code` `NA` -- real reported land that
#'   no crop can be named for. Nothing is lost and the gap is visible.
#' - `"zero"` treats the FAO total as the error: the unreconcilable target
#'   contributes no land, the rest of the polity-year reconciles unchanged.
#' - `"drop"` removes the whole affected `(polity_code, year)`, including the
#'   crop rows that *were* supported. For Poland that deletes 115 years of
#'   Polish arable land, so it is the most destructive option.
#' - `"abort"` is the pre-whep#1026 behaviour and refuses to continue.
#'
#' Only the `NA`-item rows separate `"unallocated"` from `"zero"`; every other
#' polity-year is identical under all three continuing treatments. Restricted
#' to 2001-2023 the whole difference from `"abort"`'s (unreachable) output is
#' the 23 Marshall Islands rows, 11,500 ha.
#'
#' @param harvested Tibble of harvested area with columns `year`, `polity_code`
#'   (or transitional `area_code`), `item_cbs_code`, `harvested_ha`. If `NULL`,
#'   built from [get_primary_production()] (`unit == "ha"`); passing a cached
#'   harvested table avoids that rebuild.
#' @param arable_permanent Tibble of FAO physical land base with columns
#'   `polity_code` (or transitional `area_code`), `year`, `arable_ha`,
#'   `permanent_ha`. If `NULL`, [get_arable_permanent_land()] is called for the
#'   years present in `base_extension`.
#' @param base_extension Tibble of cropped (fallow-excluding) per-crop physical
#'   area with columns `year`, `polity_code` (or transitional `area_code`),
#'   `item_cbs_code`, `impact_u`. If `NULL`, built with
#'   [build_cropgrids_land_extension()]`(source = "cropgrids")` from
#'   `harvested`.
#' @param fallow_weights Tibble of `polity_code` (or transitional `area_code`),
#'   `item_cbs_code`, `weight` giving the within-polity fallow allocation
#'   weight, e.g. from [gridded_fallow_weights()] (the recommended agro-climatic,
#'   rainfed-gated weight). If `NULL`, fallow is distributed in proportion to
#'   each arable crop's cropped physical area (perennials always excluded). The
#'   cropped-area fallback is used independently for a polity when it has no
#'   usable supplied weights, a non-finite or negative supplied weight, or a
#'   non-positive total.
#' @param temporary_grassland Tibble of grassland occupation in the
#'   [build_grassland_land_extension()] schema (`polity_code` or transitional
#'   `area_code`, `year`, `item_cbs_code`, `impact_u`); its CBS 3002 rows are
#'   the temporary grassland netted out of the arable target so ordinary crops
#'   plus CBS 3002 reconcile to FAO Arable land (see the temporary-grassland
#'   section). If `NULL` (default) it is built with
#'   [build_grassland_land_extension()]`(grassland_metric = "occupation")` so
#'   netting still applies (correct but slow); supply the table to skip that
#'   rebuild, or pass one with no CBS 3002 rows to opt out.
#' @param items_prod_full Crosswalk used to classify `item_cbs_code` as arable or
#'   perennial via `Herb_Woody`. Defaults to [items_prod_full].
#' @param temp_grassland_basis Which measurement of temporary grassland is
#'   netted out of the arable target. `"modelled"` (default) is the published
#'   behaviour: WHEP's own CBS 3002, which exists for 26 EU polities and stops
#'   in 2019. `"modelled_then_fao"` keeps that and fills every other
#'   country-year from official FAO 6633. `"fao_official"` uses official FAO
#'   6633 everywhere, `"fao_all"` uses FAO 6633 on every observation-status
#'   flag (~81% of it is FAO-imputed), and `"none"` nets nothing, the behaviour
#'   before whep#349. See the netting-basis section.
#' @param fodder_gap How the FAOSTAT fodder items (CBS `2000`-`2003`) are
#'   treated where their sources have run out. `"as_reported"` (default) is the
#'   published behaviour: no fodder from 2020, so ordinary crops absorb its
#'   land. `"carry_forward"` extends each fodder series' last observed physical
#'   area over the rest of that polity's panel. `"drop"` removes fodder from
#'   the whole panel. See the fodder-gap section.
#' @param unsupported_target What happens to a polity-year whose positive FAO
#'   land target has no crop row of the matching kind to carry it.
#'   `"unallocated"` (default) keeps the hectares as an `item_cbs_code` `NA`
#'   row, `"zero"` lets the unreconcilable target contribute no land, `"drop"`
#'   removes the whole affected polity-year, and `"abort"` refuses to continue
#'   (the behaviour before whep#1026). See the unsupported-target section.
#' @param imputation_method Character scalar selecting the imputation model
#'   used when `fodder_gap = "carry_forward"` (and forwarded to
#'   [get_arable_permanent_land()] when `arable_permanent` is `NULL`). One of
#'   `"legacy"` (default; carry-forward via [fill_linear()], bitwise identical
#'   to prior releases), `"monotone_cubic"`, `"kalman_llt"`, or `"ssm_peer"`
#'   (regional peer-drift state-space model via [impute_whep_panel()]). Raw
#'   observed fodder rows are never overwritten (Policy 8).
#' @param max_gap Numeric scalar maximum calendar-year gap or carry-forward
#'   horizon allowed when `fodder_gap = "carry_forward"`. Default `Inf`.
#' @param max_jump Numeric scalar (`>= 1` or `Inf`) maximum allowed
#'   multiplicative ratio between bracketing anchors on interior fodder gaps.
#'   Default `Inf`.
#' @param breaks Optional numeric vector of finite regime boundary years across
#'   which fodder carry-forward or panel imputation does not bridge. Default
#'   `NULL`.
#' @param include_uncertainty Logical scalar. If `FALSE` (default), return the
#'   standard lean schema. If `TRUE`, append Policy 8 metadata columns
#'   (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`).
#'
#' @return A tibble with columns `year`, `polity_code` (plus transitional
#'   `area_code` when `base_extension` carried `area_code`), `item_cbs_code`,
#'   `impact_u` (fallow-inclusive physical land in hectares), `method_land`
#'   (`"fao_arable_fallow"`), `temp_grassland_netted_ha` (hectares netted out of
#'   that polity-year's arable target, `0` where the netting term is
#'   structurally absent), `temp_grassland_source` (the source that supplied
#'   that netted term: `"modelled_cbs_3002"`, `"fao_6633_official"`,
#'   `"fao_6633_all"`, `"absent"` where the basis has no value for that
#'   polity-year, or `"not_netted"` under `"none"`), `method_temp_grassland`
#'   (the `temp_grassland_basis` in force), `method_fodder` (the `fodder_gap`
#'   in force) and `method_unsupported_target` (the `unsupported_target` in
#'   force), and `fodder_coverage`, which says per polity-year whether the
#'   fodder input was there before any `fodder_gap` treatment: `"reported"`
#'   (the base carries fodder area that year), `"lapsed"` (it carries none, but
#'   did in an earlier year of that polity's panel -- the 2020 break of
#'   whep#938, whose land the other arable crops absorb under `"as_reported"`,
#'   or which `"carry_forward"` fills) or `"not_reported"` (none that year or
#'   before). Under `unsupported_target = "unallocated"` a row with
#'   `item_cbs_code` `NA` carries the FAO land no crop can be named for. When
#'   `include_uncertainty = TRUE`, also appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper`.
#'
#' @export
#'
#' @examples
#' harvested <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
#'   2020L, "ARM-1991-2025", 2511L,          300, # wheat (arable)
#'   2020L, "ARM-1991-2025", 2560L,          100 # coconuts (perennial)
#' )
#' base_extension <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
#'   2020L, "ARM-1991-2025", 2511L,          300,
#'   2020L, "ARM-1991-2025", 2560L,          100
#' )
#' arable_permanent <- tibble::tribble(
#'   ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
#'   "ARM-1991-2025", 2020L, 500,        100
#' )
#' items <- tibble::tribble(
#'   ~item_cbs_code, ~Herb_Woody,
#'   2511L,          "Herbaceous",
#'   2560L,          "Woody"
#' )
#' temporary_grassland <- tibble::tribble(
#'   ~polity_code,    ~year, ~item_cbs_code, ~impact_u,
#'   "ARM-1991-2025", 2020L, 3002L,          100 # temporary grassland netted out
#' )
#' build_fao_arable_fallow_extension(
#'   harvested, arable_permanent, base_extension,
#'   temporary_grassland = temporary_grassland,
#'   items_prod_full = items
#' )
# nolint start: object_length_linter.
build_fao_arable_fallow_extension <- function(
  harvested = NULL,
  arable_permanent = NULL,
  base_extension = NULL,
  fallow_weights = NULL,
  temporary_grassland = NULL, # nolint: object_length_linter.
  items_prod_full = whep::items_prod_full,
  temp_grassland_basis = c(
    "modelled",
    "modelled_then_fao",
    "fao_official",
    "fao_all",
    "none"
  ),
  fodder_gap = c("as_reported", "carry_forward", "drop"),
  unsupported_target = c("unallocated", "zero", "drop", "abort"),
  imputation_method = c(
    "legacy",
    "monotone_cubic",
    "kalman_llt",
    "ssm_peer"
  ),
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
) {
  temp_grassland_basis <- rlang::arg_match(temp_grassland_basis)
  fodder_gap <- rlang::arg_match(fodder_gap)
  unsupported_target <- rlang::arg_match(unsupported_target)
  gap_opts <- .apl_validate_gap_opts(
    imputation_method = imputation_method,
    choices = c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer"),
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks,
    include_uncertainty = include_uncertainty
  )
  if (is.null(base_extension)) {
    base_extension <- build_cropgrids_land_extension(
      harvested = harvested,
      source = "cropgrids"
    )
  }
  emit_area_code <- rlang::has_name(base_extension, "area_code")
  .check_required_cols(
    base_extension,
    c("year", "item_cbs_code", "impact_u"),
    "base_extension"
  )
  base_in <- .ensure_polity_key(base_extension)
  base <- data.table::as.data.table(base_in)[
    !is.na(polity_code),
    .(
      year = as.integer(year),
      polity_code = as.character(polity_code),
      item_cbs_code = as.integer(item_cbs_code),
      physical_ha = as.numeric(impact_u)
    )
  ]

  if (is.null(arable_permanent)) {
    arable_permanent <- get_arable_permanent_land(
      years = sort(unique(base$year)),
      imputation_method = gap_opts$method,
      max_gap = gap_opts$max_gap,
      max_jump = gap_opts$max_jump,
      breaks = gap_opts$breaks
    )
  }
  .check_required_cols(
    arable_permanent,
    c("year", "arable_ha", "permanent_ha"),
    "arable_permanent"
  )
  ap_in <- .ensure_polity_key(arable_permanent)
  ap <- data.table::as.data.table(ap_in)[
    !is.na(polity_code),
    .(
      polity_code = as.character(polity_code),
      year = as.integer(year),
      arable_ha = as.numeric(arable_ha),
      permanent_ha = as.numeric(permanent_ha)
    )
  ]

  # FAO Arable land already contains temporary meadows and pastures (CBS 3002),
  # which the grassland extension reports separately. Net that land out of the
  # arable target so ordinary crops reconcile to the arable land they alone
  # occupy and the invariant ordinary + CBS 3002 = FAO arable holds.
  ap <- .net_temporary_grassland(
    ap,
    temporary_grassland,
    basis = temp_grassland_basis
  )

  perennial_codes <- .item_cbs_perennial(items_prod_full)
  base[,
    kind := data.table::fifelse(
      item_cbs_code %in% perennial_codes,
      "perennial",
      "arable"
    )
  ]
  coverage <- .fodder_coverage(base)
  gap_res <- .apply_fodder_gap(base, fodder_gap, opts = gap_opts)
  base <- gap_res$base

  # Static (year-independent) allocation weight, e.g. gridded_fallow_weights().
  # When NULL, each year's fallow is distributed by that year's cropped arable
  # physical area (built per year inside .reconcile_fao_arable_fallow()).
  weights <- .apl_prepare_fallow_weights(
    fallow_weights,
    perennial_codes,
    sort(unique(base$year))
  )

  out <- .reconcile_fao_arable_fallow(base, ap, weights, unsupported_target)
  out[, `:=`(
    method_land = "fao_arable_fallow",
    method_temp_grassland = temp_grassland_basis, # nolint: object_length_linter.
    method_fodder = fodder_gap,
    method_unsupported_target = unsupported_target # nolint: object_length_linter.
  )]
  out <- merge(
    out,
    ap[, .(polity_code, year, temp_grassland_netted_ha, temp_grassland_source)],
    by = c("polity_code", "year"),
    all.x = TRUE
  )
  out[
    is.na(temp_grassland_netted_ha),
    temp_grassland_netted_ha := 0
  ]
  out[
    is.na(temp_grassland_source),
    temp_grassland_source := .temp_grassland_unsourced(temp_grassland_basis)
  ]
  out <- merge(out, coverage, by = c("polity_code", "year"), all.x = TRUE)
  # A polity-year with no arable base rows at all has no fodder either.
  out[is.na(fodder_coverage), fodder_coverage := "not_reported"]
  out <- out[impact_u > 0]
  data.table::setorder(out, year, polity_code, item_cbs_code)
  out <- tibble::as_tibble(out)
  attr(out, ".internal.selfref") <- NULL
  out <- dplyr::relocate(
    out,
    "year",
    "polity_code",
    "item_cbs_code",
    "impact_u",
    "method_land"
  )
  .warn_fodder_land_share(out, items_prod_full)
  .warn_arable_composition(out, items_prod_full)
  out <- .apl_attach_fodder_unc(out, gap_res$unc, gap_opts$include_uncertainty)
  if (emit_area_code) {
    # Transitional Policy-11 boundary column: attach 1:1 `area_code` for
    # un-flipped callers (`R/footprint_balance.R`). Drop once callers flip.
    out <- out |>
      dplyr::mutate(area_code = .apl_polity_to_area_code(.data$polity_code)) |>
      dplyr::relocate("year", "polity_code", "area_code")
  }
  out
}
# nolint end

# Boundary-1 normaliser for `fallow_weights`: accepts native `polity_code`
# weights directly, or resolves legacy year-free `area_code` weights once
# against the active years of `base`.
.apl_prepare_fallow_weights <- function(
  fallow_weights,
  perennial_codes,
  base_years
) {
  if (is.null(fallow_weights)) {
    return(NULL)
  }
  .check_required_cols(
    fallow_weights,
    c("item_cbs_code", "weight"),
    "fallow_weights"
  )
  has_pol <- rlang::has_name(fallow_weights, "polity_code")
  has_area <- rlang::has_name(fallow_weights, "area_code")
  has_year <- rlang::has_name(fallow_weights, "year")
  if (has_pol) {
    checked <- .ensure_polity_key(fallow_weights, year_col = NULL)
    dt <- data.table::as.data.table(checked)
    out <- if (has_year) {
      dt[
        !is.na(polity_code),
        .(
          polity_code = as.character(polity_code),
          year = as.integer(year),
          item_cbs_code = as.integer(item_cbs_code),
          weight = as.numeric(weight)
        )
      ]
    } else {
      dt[
        !is.na(polity_code),
        .(
          polity_code = as.character(polity_code),
          item_cbs_code = as.integer(item_cbs_code),
          weight = as.numeric(weight)
        )
      ]
    }
    return(out[!item_cbs_code %in% perennial_codes])
  }
  if (has_area && has_year) {
    resolved <- .ensure_polity_key(fallow_weights)
    dt <- data.table::as.data.table(resolved)[
      !is.na(polity_code),
      .(
        polity_code = as.character(polity_code),
        year = as.integer(year),
        item_cbs_code = as.integer(item_cbs_code),
        weight = as.numeric(weight)
      )
    ]
    return(dt[!item_cbs_code %in% perennial_codes])
  }
  if (has_area) {
    if (length(base_years) == 0L || nrow(fallow_weights) == 0L) {
      return(data.table::data.table(
        polity_code = character(0L),
        year = integer(0L),
        item_cbs_code = integer(0L),
        weight = numeric(0L)
      ))
    }
    dt <- data.table::as.data.table(fallow_weights)[,
      .(
        area_code_fao = as.integer(area_code),
        item_cbs_code = as.integer(item_cbs_code),
        weight = as.numeric(weight)
      )
    ]
    dt <- dt[!item_cbs_code %in% perennial_codes]
    expanded <- .cross_join(
      dt,
      data.table::data.table(year = as.integer(base_years))
    )
    expanded[, polity_code := .apl_resolve_fao_polity(area_code_fao, year)]
    return(expanded[
      !is.na(polity_code),
      .(polity_code, year, item_cbs_code, weight)
    ])
  }
  .ensure_polity_key(fallow_weights)
}

#' Check how much arable land the fallow split attributes to fodder crops.
#'
#' @description
#' Report, per `(year, polity_code)`, the share of the reconciled arable land
#' extension that lands on the FAOSTAT fodder items (commodity-balance items of
#' `Cat_1 == "Fodder_green"` that are not grass, i.e. `2000`-`2003`).
#'
#' With `fallow_weights = NULL` — the default, and the path the land-balance
#' footprint ([build_land_balance_footprint()]) takes —
#' [build_fao_arable_fallow_extension()] rescales every arable crop's cropped
#' physical area proportionally up to FAO Arable land. Each crop's share of the
#' output is therefore exactly its share of the input harvested area, so an
#' inflated fodder harvested area is passed straight through into the published
#' per-crop arable land footprint, taking land away from the ordinary crops
#' (whep#356). Fodder harvested area is reconstructed rather than surveyed
#' (dry-matter yield imputation, EU AgriDB splicing, linear filling), so it is
#' the term most likely to be wrong, and in some country-years it alone exceeds
#' the country's whole FAO arable land.
#'
#' This is a diagnostic, not a correction: nothing is rescaled or dropped. It
#' flags where the attribution is implausible so the fodder reconstruction can
#' be inspected, or agro-climatic `fallow_weights` (see
#' [gridded_fallow_weights()]) supplied instead.
#'
#' @param extension Tibble of the arable/permanent land extension with columns
#'   `year`, `polity_code` (or transitional `area_code`), `item_cbs_code` and
#'   `impact_u`, as returned by [build_fao_arable_fallow_extension()].
#' @param threshold Share of arable land above which a `(year, polity_code)` is
#'   flagged (default `0.5`). Fodder is real land use, so a moderate share is
#'   expected; half a country's arable land is not.
#' @param items_prod_full Crosswalk used to classify `item_cbs_code` as
#'   perennial via `Herb_Woody`. Defaults to [items_prod_full].
#'
#' @return A tibble with one row per `(year, polity_code)` (or transitional
#'   `(year, area_code)` for legacy `area_code`-only input) that has at least
#'   one arable row in `extension`, ordered by descending `fodder_share`:
#'   - `year`, `polity_code`: the polity-year.
#'   - `fodder_ha`: arable land attributed to fodder items.
#'   - `arable_ha`: total arable (non-perennial) land attributed.
#'   - `fodder_share`: `fodder_ha / arable_ha` (`NA` when `arable_ha` is zero).
#'   - `flagged`: `TRUE` when `fodder_share > threshold`.
#'
#' @export
#'
#' @examples
#' extension <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
#'   2000L, "AUS-1901-2025", 2003L,          700, # fodder mix
#'   2000L, "AUS-1901-2025", 2511L,          300 # wheat
#' )
#' check_fodder_land_share(extension)
check_fodder_land_share <- function(
  extension,
  threshold = 0.5,
  items_prod_full = whep::items_prod_full
) {
  .check_required_cols(
    extension,
    c("year", "item_cbs_code", "impact_u"),
    "extension"
  )
  if (
    !rlang::is_scalar_double(threshold) && !rlang::is_scalar_integer(threshold)
  ) {
    cli::cli_abort("{.arg threshold} must be a single number.")
  }
  legacy_area_only <- rlang::has_name(extension, "area_code") &&
    !rlang::has_name(extension, "polity_code")
  perennial_codes <- .item_cbs_perennial(items_prod_full)
  fodder_codes <- .item_cbs_fodder()

  arable <- extension |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    # An NA item is unallocated FAO land, not a crop, so it belongs in neither
    # the fodder numerator nor the arable denominator (whep#1026).
    dplyr::filter(
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% perennial_codes
    )
  arable <- .ensure_polity_key(arable)

  res <- arable |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::summarise(
      fodder_ha = sum(
        .data$impact_u[.data$item_cbs_code %in% fodder_codes],
        na.rm = TRUE
      ),
      arable_ha = sum(.data$impact_u, na.rm = TRUE),
      .by = c(year, polity_code)
    ) |>
    dplyr::mutate(
      fodder_share = dplyr::if_else(
        .data$arable_ha > 0,
        .data$fodder_ha / .data$arable_ha,
        NA_real_
      ),
      flagged = !is.na(.data$fodder_share) & .data$fodder_share > threshold
    ) |>
    dplyr::arrange(dplyr::desc(.data$fodder_share))
  if (legacy_area_only) {
    res <- res |>
      dplyr::mutate(area_code = .apl_polity_to_area_code(.data$polity_code)) |>
      dplyr::select(
        "year",
        "area_code",
        "fodder_ha",
        "arable_ha",
        "fodder_share",
        "flagged"
      )
  }
  res
}

#' Check where the arable-land extension changes composition mid-panel.
#'
#' @description
#' Report, per term and `polity_code`, whether a term of the fallow-inclusive
#' arable land extension is present for part of a polity's panel and absent
#' for the rest. Two terms switch off inside the published panel and neither
#' switch is a land-use change:
#'
#' - **`fodder`** — the FAOSTAT fodder items (`Cat_1 == "Fodder_green"` and not
#'   grass, i.e. CBS `2000`-`2003`). FAOSTAT's fodder tonnage
#'   (`faostat-production-old`, production only) ends in 2013 and EU AgriDB, the
#'   only other source, ends in 2019, so a build reaching 2020 has no fodder at
#'   all from that year on and every ordinary arable crop silently absorbs
#'   fodder's share of the country's arable land (whep#938).
#' - **`temp_grassland_netting`** — the temporary grassland netted out of the
#'   arable target. Modelled CBS 3002 comes from EU AgriDB alone, so it exists
#'   for 26 EU polities and stops at 2019; from 2020 the netting term is
#'   identically zero while FAO's arable land still contains temporary meadows,
#'   and the reconciliation changes method at the boundary (whep#937).
#'
#' This is a diagnostic, not a correction: it flags the discontinuity so a
#' series is not read across it. The treatments live behind
#' [build_fao_arable_fallow_extension()]'s `fodder_gap` and
#' `temp_grassland_basis` arguments, whose defaults reproduce the published
#' behaviour.
#'
#' @details
#' [check_series_jumps()] does not find either break by default. A term does
#' not fall to a small value at the boundary, it stops having rows, and its
#' `min_value` guard skips any pair involving a zero. With `dropouts = TRUE` it
#' completes each series with zero and flags the stop, so
#' `check_series_jumps(extension, impact_u, .by = c("polity_code",
#' "item_cbs_code"), dropouts = TRUE)` reports each fodder series at its break
#' year. This function answers the coverage question per term and polity
#' instead, and also covers the netting term, which is not an item series.
#'
#' @param extension Tibble of the arable/permanent land extension as returned
#'   by [build_fao_arable_fallow_extension()]: `year`, `polity_code` (or
#'   transitional `area_code`), `item_cbs_code`, `impact_u`, and optionally
#'   `temp_grassland_source` or `temp_grassland_netted_ha`. The
#'   `temp_grassland_netting` term is reported only when one of them is present.
#'   With `temp_grassland_source` a polity-year counts as covered whenever a
#'   source supplied the term, zero included; with `temp_grassland_netted_ha`
#'   alone, only when it is positive.
#' @param items_prod_full Crosswalk used to classify `item_cbs_code` as
#'   perennial via `Herb_Woody`. Defaults to [items_prod_full].
#'
#' @return A tibble with one row per `(term, polity_code)` (or transitional
#'   `(term, area_code)` for legacy `area_code`-only input):
#'   - `term`: `"fodder"` or `"temp_grassland_netting"`.
#'   - `polity_code`: the polity.
#'   - `panel_first_year`, `panel_last_year`: the years that polity has arable
#'     rows for.
#'   - `term_first_year`, `term_last_year`: the years the term is present,
#'     as defined under `extension` (`NA` when it never is).
#'   - `n_years_absent`: panel years in which the term is absent.
#'   - `break_year`: the first panel year after `term_last_year` with no term
#'     (`NA` when the term runs to the end of the panel, or never appears).
#'   - `broken`: `TRUE` when the term is present in some panel year and absent
#'     in a later one.
#'   - `never_present`: `TRUE` when the term is absent for the whole panel.
#'
#' @export
#'
#' @examples
#' extension <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~temp_grassland_netted_ha,
#'   2019L, "AUS-1901-2025", 2003L,          100,       50, # fodder mix, netting
#'   2019L, "AUS-1901-2025", 2511L,          900,       50,
#'   2020L, "AUS-1901-2025", 2511L,          1000,      0 # fodder gone, off
#' )
#' check_arable_composition(extension)
check_arable_composition <- function(
  extension,
  items_prod_full = whep::items_prod_full
) {
  .check_required_cols(
    extension,
    c("year", "item_cbs_code", "impact_u"),
    "extension"
  )
  legacy_area_only <- rlang::has_name(extension, "area_code") &&
    !rlang::has_name(extension, "polity_code")
  perennial_codes <- .item_cbs_perennial(items_prod_full)
  arable <- extension |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    # An NA item is unallocated FAO land, not a crop (whep#1026).
    dplyr::filter(
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% perennial_codes
    )
  arable <- .ensure_polity_key(arable) |>
    dplyr::filter(!is.na(.data$polity_code))

  panel <- arable |>
    dplyr::distinct(.data$year, .data$polity_code)
  if (nrow(panel) == 0L) {
    return(.arable_composition_proto(legacy_area_only = legacy_area_only))
  }

  terms <- list(
    fodder = arable |>
      dplyr::filter(.data$item_cbs_code %in% .item_cbs_fodder()) |>
      dplyr::summarise(
        term_ha = sum(.data$impact_u),
        .by = c(year, polity_code)
      )
  )
  if (rlang::has_name(arable, "temp_grassland_source")) {
    # The source, not the hectares, says whether the term exists: a measured
    # zero is covered, a polity-year the basis has no value for is not.
    terms$temp_grassland_netting <- arable |>
      dplyr::summarise(
        term_ha = as.numeric(any(
          !.data$temp_grassland_source %in% c("absent", "not_netted")
        )),
        .by = c(year, polity_code)
      )
  } else if (rlang::has_name(arable, "temp_grassland_netted_ha")) {
    terms$temp_grassland_netting <- arable |>
      dplyr::summarise(
        term_ha = max(.data$temp_grassland_netted_ha),
        .by = c(year, polity_code)
      )
  }

  res <- purrr::imap(terms, \(present, nm) {
    .term_coverage(panel, present, nm)
  }) |>
    purrr::list_rbind() |>
    dplyr::arrange(.data$term, .data$polity_code)
  if (legacy_area_only) {
    res <- res |>
      dplyr::mutate(area_code = .apl_polity_to_area_code(.data$polity_code)) |>
      dplyr::select(
        "term",
        "area_code",
        "panel_first_year",
        "panel_last_year",
        "term_first_year",
        "term_last_year",
        "n_years_absent",
        "break_year",
        "broken",
        "never_present"
      )
  }
  res
}

# Zero-row prototype of the report, for an extension with no arable rows at all
# (every arable target clamped to 0, so nothing survives the positivity filter).
.arable_composition_proto <- function(legacy_area_only = FALSE) {
  base <- if (isTRUE(legacy_area_only)) {
    tibble::tibble(term = character(0), area_code = integer(0))
  } else {
    tibble::tibble(term = character(0), polity_code = character(0))
  }
  dplyr::mutate(
    base,
    panel_first_year = integer(0),
    panel_last_year = integer(0),
    term_first_year = integer(0),
    term_last_year = integer(0),
    n_years_absent = integer(0),
    break_year = integer(0),
    broken = logical(0),
    never_present = logical(0)
  )
}

# Coverage of one term over each polity's own arable panel. `present` carries
# the term's hectares per polity-year; a polity-year missing from it, or
# carrying a non-positive value, counts as absent.
.term_coverage <- function(panel, present, term) {
  panel |>
    dplyr::left_join(
      dplyr::filter(present, .data$term_ha > 0),
      by = c("year", "polity_code")
    ) |>
    dplyr::summarise(
      panel_first_year = min(.data$year),
      panel_last_year = max(.data$year),
      term_first_year = .min_or_na(.data$year[!is.na(.data$term_ha)]),
      term_last_year = .max_or_na(.data$year[!is.na(.data$term_ha)]),
      n_years_absent = sum(is.na(.data$term_ha)),
      .by = polity_code
    ) |>
    dplyr::mutate(
      term = term,
      never_present = is.na(.data$term_last_year),
      broken = !.data$never_present &
        .data$term_last_year < .data$panel_last_year,
      break_year = dplyr::if_else(
        .data$broken,
        .data$term_last_year + 1L,
        NA_integer_
      )
    ) |>
    dplyr::select(
      "term",
      "polity_code",
      "panel_first_year",
      "panel_last_year",
      "term_first_year",
      "term_last_year",
      "n_years_absent",
      "break_year",
      "broken",
      "never_present"
    )
}

.min_or_na <- function(x) {
  if (length(x) == 0L) NA_integer_ else min(x)
}

.max_or_na <- function(x) {
  if (length(x) == 0L) NA_integer_ else max(x)
}

# One aggregated warning per broken term. Warn-only: the numbers are unchanged,
# but a term that switches off inside the panel is no longer silent
# (whep#937, whep#938).
.warn_arable_composition <- function(out, items_prod_full) {
  report <- check_arable_composition(out, items_prod_full = items_prod_full)
  broken <- report[report$broken, ]
  if (nrow(broken) == 0L) {
    return(invisible(NULL))
  }
  for (nm in unique(broken$term)) {
    rows <- broken[broken$term == nm, ]
    first_break <- min(rows$break_year)
    arg <- if (identical(nm, "fodder")) "fodder_gap" else "temp_grassland_basis"
    absent <- sum(report$term == nm & report$never_present)
    cli::cli_warn(c(
      "!" = "The {.field {nm}} term of the arable land extension stops inside
        the panel for {nrow(rows)} {cli::qty(nrow(rows))}polit{?y/ies}, the
        earliest from {.val {first_break}}.",
      "*" = "From then on the land it carried is absorbed by the other arable
        crops, with no land-use change behind it.",
      "*" = "A further {absent} {cli::qty(absent)}polit{?y/ies} never
        carr{?ies/y} the term at all.",
      "i" = "See {.fun check_arable_composition}; the treatments are
        {.arg {arg}} in {.fun build_fao_arable_fallow_extension}."
    ))
  }
  invisible(NULL)
}

# Integer item_cbs_code values of the FAOSTAT fodder items that the crop land
# extension treats as ordinary arable crops. Temporary grassland (3002) is
# `Cat_1 == "Fodder_green"` too but is grass, reported by the grassland
# extension and netted out of the arable target, so it is excluded here.
.item_cbs_fodder <- function() {
  whep::items_full |>
    dplyr::filter(
      .data$Cat_1 == "Fodder_green",
      .data$group != "Grass"
    ) |>
    dplyr::pull(.data$item_cbs_code) |>
    unique() |>
    as.integer()
}

# One aggregated warning for the polity-years where fodder crops take an
# implausible share of the arable land the fallow split distributes. Warn-only:
# the numbers are unchanged, but the skew is no longer silent (whep#356).
.warn_fodder_land_share <- function(out, items_prod_full) {
  report <- check_fodder_land_share(out, items_prod_full = items_prod_full)
  flagged <- report[report$flagged, ]
  if (nrow(flagged) == 0L) {
    return(invisible(NULL))
  }
  worst <- flagged |>
    dplyr::summarise(
      share = max(.data$fodder_share),
      .by = polity_code
    ) |>
    dplyr::arrange(dplyr::desc(.data$share)) |>
    utils::head(5)
  polities <- worst$polity_code
  shares <- paste0(round(100 * worst$share, 1), "%")
  cli::cli_warn(c(
    "!" = "Fodder crops take over half the arable land in
      {nrow(flagged)} polity-year{?s} of the fallow-inclusive extension.",
    "*" = "Worst {.field polity_code}: {.val {polities}} (up to {.val {shares}}).",
    "i" = "Fodder harvested area is reconstructed, not surveyed; see
      {.fun check_fodder_land_share} and whep#356. Supplying
      {.arg fallow_weights} from {.fun gridded_fallow_weights} makes the
      fallow split independent of it."
  ))
}

# Integer item_cbs_code values that are perennial (Woody), resolved by majority
# where an item_cbs maps to item_prod of mixed Herb_Woody class.
.item_cbs_perennial <- function(items_prod_full) {
  dt <- data.table::as.data.table(items_prod_full)
  if (!"Herb_Woody" %in% names(dt) || !"item_cbs_code" %in% names(dt)) {
    return(integer(0))
  }
  dt <- dt[
    !is.na(item_cbs_code) & !is.na(Herb_Woody),
    .(
      item_cbs_code = as.integer(item_cbs_code),
      Herb_Woody
    )
  ]
  tally <- dt[, .N, by = .(item_cbs_code, Herb_Woody)]
  data.table::setorder(tally, item_cbs_code, -N)
  majority <- tally[, .SD[1L], by = item_cbs_code]
  majority[Herb_Woody == "Woody", item_cbs_code]
}

# Subtract temporary grassland (CBS 3002) from each (polity_code, year) arable
# target so ordinary arable crops reconcile to the arable land they alone
# occupy. Modelled CBS 3002 can exceed FAO arable land for a few polity-years
# (survey vs. fodder-reconstruction mismatch); those are clamped at 0 and warned.
# `temp_grassland_netted_ha` is always added, zero included, and
# `temp_grassland_source` names the source that supplied the term, or
# `"absent"` where the basis has no value for that polity-year, so a missing
# term cannot read as a country with no temporary meadows (whep#937).
.net_temporary_grassland <- function(ap, temporary_grassland, basis) {
  temp <- .temporary_grassland_ha(
    temporary_grassland,
    basis = basis,
    years = sort(unique(ap$year))
  )
  if (nrow(temp) == 0L) {
    ap[, `:=`(
      temp_grassland_netted_ha = 0,
      temp_grassland_source = .temp_grassland_unsourced(basis)
    )]
    return(ap[])
  }
  ap <- merge(ap, temp, by = c("polity_code", "year"), all.x = TRUE)
  ap[is.na(temp_grassland_source), temp_grassland_source := "absent"]
  ap[is.na(temp_grassland_ha), temp_grassland_ha := 0]
  ap[, temp_grassland_netted_ha := pmin(temp_grassland_ha, arable_ha)]
  overshoot <- ap[temp_grassland_ha > arable_ha]
  if (nrow(overshoot) > 0L) {
    keys <- paste(
      paste(overshoot$polity_code, overshoot$year, sep = "/"),
      collapse = ", "
    )
    cli::cli_warn(c(
      "Modelled temporary grassland (CBS 3002) exceeds FAO arable land for {.val {keys}}.",
      i = "Arable target clamped at 0; combined crop plus CBS 3002 occupation will exceed FAO arable land there."
    ))
  }
  ap[, arable_ha := pmax(0, arable_ha - temp_grassland_ha)]
  ap[, temp_grassland_ha := NULL]
  ap[]
}

# `temp_grassland_source` of a polity-year the basis supplies no value for:
# `"not_netted"` when the basis nets nothing by design, `"absent"` otherwise.
.temp_grassland_unsourced <- function(basis) {
  if (identical(basis, "none")) "not_netted" else "absent"
}

# Tag a temporary-grassland table with the source that supplied its rows.
.tag_temp_grassland <- function(dt, source) {
  dt[, temp_grassland_source := rep(source, .N)][]
}

# Temporary grassland hectares per (polity_code, year) under one netting basis.
# `"none"` nets nothing; the two `"fao_*"` bases read FAOSTAT RL item 6633
# instead of the modelled series; `"modelled_then_fao"` keeps the modelled value
# where WHEP has one and fills the rest from official 6633. See the
# netting-basis section of build_fao_arable_fallow_extension().
.temporary_grassland_ha <- function(
  temporary_grassland,
  basis = "modelled",
  years = NULL
) {
  if (identical(basis, "none")) {
    return(data.table::data.table(
      polity_code = character(0),
      year = integer(0),
      temp_grassland_ha = numeric(0),
      temp_grassland_source = character(0)
    ))
  }
  if (basis %in% c("fao_official", "fao_all")) {
    official <- identical(basis, "fao_official")
    return(.tag_temp_grassland(
      .fao_temp_meadows_ha(official_only = official, years = years),
      if (official) "fao_6633_official" else "fao_6633_all"
    ))
  }
  modelled <- .tag_temp_grassland(
    .modelled_temp_grassland_ha(temporary_grassland),
    "modelled_cbs_3002"
  )
  if (identical(basis, "modelled")) {
    return(modelled)
  }
  # "modelled_then_fao": the modelled reconstruction wherever it exists, FAO's
  # own official measurement of the same concept everywhere else. Only official
  # (flag "A") 6633 rows fill the gap -- ~81% of item 6633 is FAO-imputed and
  # Greece and Poland are imputed zeros throughout, so filling from every flag
  # would net FAO's gap-filling (see whep#354 and validation/temp_grassland_6633.R).
  fao <- .tag_temp_grassland(
    .fao_temp_meadows_ha(official_only = TRUE, years = years),
    "fao_6633_official"
  )
  data.table::rbindlist(list(
    modelled,
    fao[!modelled, on = c("polity_code", "year")]
  ))
}

# The modelled CBS 3002 side. NULL builds the grassland occupation extension so
# netting is applied by default (correct but slow); a supplied table (grassland
# extension schema: polity_code or transitional area_code, year, item_cbs_code,
# impact_u) is normalised at Boundary 1 and CBS 3002 is kept. Pass a table with
# no CBS 3002 rows to opt out.
.modelled_temp_grassland_ha <- function(temporary_grassland) {
  if (is.null(temporary_grassland)) {
    # The LUH2 source is pinned explicitly here: it is the grassland
    # extension's own default, but that default disagrees with the
    # whole-territory land-use ledger, which anchors grassland on the
    # FAOSTAT pasture statistic instead (whep#759). Spelling it out here
    # means a future default change upstream cannot silently move this
    # netting.
    temporary_grassland <- build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation"
    )
  }
  .check_required_cols(
    temporary_grassland,
    c("year", "item_cbs_code", "impact_u"),
    "temporary_grassland"
  )
  tg_in <- .ensure_polity_key(temporary_grassland)
  dt <- data.table::as.data.table(tg_in)
  dt <- dt[as.integer(item_cbs_code) == 3002L & !is.na(polity_code)]
  dt[,
    .(temp_grassland_ha = sum(as.numeric(impact_u))),
    by = .(polity_code = as.character(polity_code), year = as.integer(year))
  ]
}

# FAOSTAT RL item 6633 "Temporary meadows and pastures" in hectares per
# (polity_code, year), resolved directly at Boundary 1 via `add_polity_code()`.
# The observation-status flag decides what counts: "A" is an official value, and
# FAO's own standard says an imputed zero is flagged "I", not "N", so an
# unfiltered read nets FAO's gap-filling rather than a measurement. The flag
# semantics and the standard they come from are quoted in full at the top of
# `validation/temp_grassland_6633.R`, which is where they were verified; this
# reader only applies them. The item only starts in 2001, so no earlier year
# gets a term from this source.
.fao_temp_meadows_ha <- function(official_only, years = NULL) {
  raw <- .fetch_fao_rl()
  dt <- data.table::as.data.table(raw)
  ren <- c(
    "Area Code" = "area_code_fao",
    "Item Code" = "item_code",
    "Element" = "element",
    "Unit" = "unit",
    "Year" = "year",
    "Value" = "value",
    "Flag" = "flag"
  )
  for (from in names(ren)) {
    if (from %in% names(dt) && !ren[[from]] %in% names(dt)) {
      data.table::setnames(dt, from, ren[[from]])
    }
  }
  missing <- setdiff(unname(ren), names(dt))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "The FAOSTAT RL land-use source is missing column{?s}
        {.field {missing}}.",
      "i" = "FAO item 6633 is needed by
        {.arg temp_grassland_basis = {.val fao_official}}; supply
        {.arg temporary_grassland} instead, or use
        {.arg temp_grassland_basis = {.val modelled}}."
    ))
  }
  dt <- dt[
    as.integer(item_code) == 6633L &
      element == "Area" &
      unit %in% c("1000 ha", "1000 Ha", "1000ha")
  ]
  if (isTRUE(official_only)) {
    dt <- dt[!is.na(flag) & flag == "A"]
  }
  dt <- dt[, .(
    area_code_fao = as.integer(area_code_fao),
    year = as.integer(year),
    ha = as.numeric(value) * 1000
  )]
  dt <- dt[!is.na(area_code_fao) & !is.na(year) & !is.na(ha)]
  if (!is.null(years)) {
    dt <- dt[year %in% as.integer(years)]
  }
  dt[, polity_code := .apl_resolve_fao_polity(area_code_fao, year)]
  dt <- dt[!is.na(polity_code)]
  dt[,
    .(temp_grassland_ha = sum(ha)),
    by = .(polity_code, year)
  ]
}

# Fodder treatment for the arable reconciliation (whep#938). "as_reported"
# leaves the base untouched; "drop" removes the fodder items from the whole
# panel; "carry_forward" is `.carry_fodder_forward()` below.
.apply_fodder_gap <- function(base, treatment, opts = NULL) {
  if (identical(treatment, "as_reported")) {
    return(list(base = base, unc = NULL))
  }
  fodder_codes <- .item_cbs_fodder()
  if (identical(treatment, "drop")) {
    return(list(
      base = base[!(kind == "arable" & item_cbs_code %in% fodder_codes)],
      unc = NULL
    ))
  }
  .carry_fodder_forward(base, fodder_codes, opts = opts)
}

# Per (polity_code, year) of the arable base, before any fodder_gap treatment:
# "reported" where fodder carries positive area, "lapsed" where it does not
# but did in an earlier year of that polity (whep#938), "not_reported"
# otherwise. Relative to the panel built, so a build that starts after the
# fodder sources end reads "not_reported" rather than "lapsed".
.fodder_coverage <- function(base) {
  fodder_codes <- .item_cbs_fodder()
  panel <- unique(base[kind == "arable", .(polity_code, year)])
  reported <- unique(
    base[
      kind == "arable" & item_cbs_code %in% fodder_codes & physical_ha > 0,
      .(polity_code, year)
    ]
  )
  panel[, fodder_coverage := "not_reported"]
  panel[reported, on = c("polity_code", "year"), fodder_coverage := "reported"]
  # "Lapsed" is a statement about the year axis: absent now, reported in an
  # earlier year of the same polity. The cumulative count runs along the year.
  data.table::setorder(panel, polity_code, year)
  panel[,
    fodder_coverage := data.table::fifelse(
      fodder_coverage == "not_reported" &
        cumsum(fodder_coverage == "reported") > 0L,
      "lapsed",
      fodder_coverage
    ),
    by = polity_code
  ]
  panel[]
}

# Hold each fodder series' last observed physical area over the panel years
# that follow it, with `fill_linear()`'s carry-forward -- the same instrument
# the fodder reconstruction itself already uses upstream in
# `.fill_fodder_gaps()`, so a filled year here means what a filled year there
# means. `interpolate = FALSE` because an interior hole is not what whep#938
# is about, and `fill_backward = FALSE` so no fodder is invented before a
# series starts. The year axis is the global panel restricted to each polity's
# own arable years, so a polity that has left the panel gains nothing.
.carry_fodder_forward <- function(base, fodder_codes, opts = NULL) {
  arable <- base[kind == "arable"]
  fodder <- arable[item_cbs_code %in% fodder_codes]
  if (nrow(fodder) == 0L) {
    return(list(base = base, unc = NULL))
  }
  opts <- opts %||%
    list(
      method = "legacy",
      max_gap = Inf,
      max_jump = Inf,
      breaks = NULL,
      include_uncertainty = FALSE
    )
  grid <- .cross_join(
    unique(arable[, .(year)]),
    unique(fodder[, .(polity_code, item_cbs_code)])
  )
  grid <- merge(
    grid,
    unique(arable[, .(year, polity_code)]),
    by = c("year", "polity_code")
  )
  grid <- merge(
    grid,
    fodder[, .(year, polity_code, item_cbs_code, physical_ha)],
    by = c("year", "polity_code", "item_cbs_code"),
    all.x = TRUE
  )

  if (identical(opts$method, "legacy")) {
    filled_res <- .fill_fodder_legacy(grid, opts)
  } else {
    filled_res <- .impute_fodder_panel(grid, opts)
  }
  filled <- filled_res$filled
  filled[, kind := "arable"]
  combined <- data.table::rbindlist(
    list(
      base[!(kind == "arable" & item_cbs_code %in% fodder_codes)],
      filled[, .(year, polity_code, item_cbs_code, physical_ha, kind)]
    ),
    use.names = TRUE
  )
  list(base = combined, unc = filled_res$unc)
}

.fill_fodder_legacy <- function(grid, opts) {
  filled <- .fill_linear_dt(
    grid,
    physical_ha,
    time_col = year,
    interpolate = FALSE,
    fill_backward = FALSE,
    .by = c("polity_code", "item_cbs_code"),
    max_gap = opts$max_gap,
    max_jump = opts$max_jump,
    breaks = opts$breaks,
    .copy = FALSE
  )
  filled <- data.table::as.data.table(filled)[!is.na(physical_ha)]
  unc <- NULL
  if (isTRUE(opts$include_uncertainty) && nrow(filled) > 0L) {
    src <- as.character(filled[["source_physical_ha"]])
    is_imp <- src != "Original"
    if (any(is_imp)) {
      unc <- data.table::data.table(
        year = as.integer(filled[["year"]][is_imp]),
        polity_code = as.character(filled[["polity_code"]][is_imp]),
        item_cbs_code = as.integer(filled[["item_cbs_code"]][is_imp]),
        .fod_status = rep("imputed", sum(is_imp)),
        .fod_sd_log = rep(NA_real_, sum(is_imp))
      )
    }
  }
  list(filled = filled, unc = unc)
}

.impute_fodder_panel <- function(grid, opts) {
  work <- data.table::copy(grid)
  p_opts <- list(
    denoise_observed = FALSE,
    max_distance = opts$max_gap,
    max_interior_gap = opts$max_gap,
    beyond_cap = "leave_open",
    breaks = .apl_breaks_tbl(opts$breaks)
  )
  if (identical(opts$method, "ssm_peer")) {
    data.table::set(
      work,
      j = ".apl_region",
      value = .apl_polity_regions(work[["polity_code"]])
    )
    p_opts$peer_by <- c(".apl_region", "item_cbs_code")
  }
  imp <- .apl_run_panel_impute(
    work,
    val_nm = "physical_ha",
    by_cols = c("polity_code", "item_cbs_code"),
    method = opts$method,
    opts = p_opts
  )
  imp <- .apl_panel_max_jump(
    imp,
    by_cols = c("polity_code", "item_cbs_code"),
    val_nm = "physical_ha",
    max_jump = opts$max_jump
  )
  # Match `fill_backward = FALSE`: never invent fodder before a series starts.
  is_back <- imp[["gap_position"]] == "backward"
  if (any(is_back)) {
    v <- imp[["physical_ha"]]
    v[is_back] <- NA_real_
    data.table::set(imp, j = "physical_ha", value = v)
  }
  vals <- as.numeric(imp[["physical_ha"]])
  keep <- is.finite(vals) & vals > 0
  filled <- imp[keep]
  unc <- NULL
  if (isTRUE(opts$include_uncertainty) && nrow(filled) > 0L) {
    is_imp <- filled[["status"]] != "observed"
    if (any(is_imp)) {
      unc <- data.table::data.table(
        year = as.integer(filled[["year"]][is_imp]),
        polity_code = as.character(filled[["polity_code"]][is_imp]),
        item_cbs_code = as.integer(filled[["item_cbs_code"]][is_imp]),
        .fod_status = as.character(filled[["status"]][is_imp]),
        .fod_sd_log = as.numeric(filled[["sd_log"]][is_imp])
      )
    }
  }
  list(
    filled = filled[, .(year, polity_code, item_cbs_code, physical_ha)],
    unc = unc
  )
}

.apl_attach_fodder_unc <- function(out, unc, include_uncertainty) {
  if (!isTRUE(include_uncertainty)) {
    return(out)
  }
  n <- nrow(out)
  st <- ifelse(is.na(out[["item_cbs_code"]]), "unallocated", "observed")
  sd_v <- ifelse(st == "observed", 0, NA_real_)
  if (!is.null(unc) && nrow(unc) > 0L && n > 0L) {
    k_out <- paste0(
      out[["year"]],
      "\x1f",
      out[["polity_code"]],
      "\x1f",
      out[["item_cbs_code"]]
    )
    k_unc <- paste0(
      unc[["year"]],
      "\x1f",
      unc[["polity_code"]],
      "\x1f",
      unc[["item_cbs_code"]]
    )
    hit <- match(k_out, k_unc)
    has_hit <- !is.na(hit)
    st[has_hit] <- unc[[".fod_status"]][hit[has_hit]]
    sd_v[has_hit] <- unc[[".fod_sd_log"]][hit[has_hit]]
  }
  z <- stats::qnorm(0.95)
  val <- as.numeric(out[["impact_u"]])
  lo <- rep(NA_real_, n)
  hi <- rep(NA_real_, n)
  ok <- is.finite(val) & val > 0 & is.finite(sd_v) & sd_v >= 0
  lo[ok] <- val[ok] * exp(-z * sd_v[ok])
  hi[ok] <- val[ok] * exp(z * sd_v[ok])
  out$imputation_status <- st
  out$value_sd_log <- sd_v
  out$value_lower <- lo
  out$value_upper <- hi
  out
}

# Per (polity_code, year): add rotational fallow to arable crops up to FAO
# Arable land (scaling the cropped physical down instead when it already
# exceeds it, the physical-container correction), and scale perennial crops to
# FAO Permanent crops. The additive fallow distribution reuses
# attribute_fallow_to_crops() natively on `polity_code`.
.reconcile_fao_arable_fallow <- function(
  base,
  ap,
  weights,
  unsupported_target = "abort"
) {
  # A positive target cannot be manufactured when the corresponding crop kind
  # has no row (or, for proportional perennial scaling, has zero base area).
  # `unsupported_target` decides what happens there (whep#1026).
  resolved <- .resolve_unsupported_target(base, ap, unsupported_target)
  base <- resolved$base
  ap <- resolved$ap
  arable <- base[kind == "arable"]
  peren <- base[kind == "perennial"]

  # --- arable: pre-scale any per-year overshoot down to FAO arable, then let
  #     attribute_fallow_to_crops() distribute the remaining slack as fallow. ---
  s_arable <- arable[,
    .(base_arable = sum(physical_ha)),
    by = .(polity_code, year)
  ]
  s_arable <- merge(
    s_arable,
    ap[, .(polity_code, year, arable_ha)],
    by = c("polity_code", "year"),
    all.x = TRUE
  )
  s_arable[is.na(arable_ha), arable_ha := base_arable]
  s_arable[,
    cap := data.table::fifelse(
      base_arable > arable_ha & base_arable > 0,
      arable_ha / base_arable,
      1
    )
  ]

  arable <- merge(arable, s_arable, by = c("polity_code", "year"), all.x = TRUE)
  arable[, physical_ha := physical_ha * cap]

  arable_out <- vector("list", 0L)
  for (yr in sort(unique(arable$year))) {
    ay <- arable[year == yr]
    sy <- s_arable[year == yr]
    cropgrids_y <- ay[, .(
      polity_code,
      item_cbs_code,
      physical_ha,
      harvested_ha = physical_ha
    )]
    fallow_y <- sy[, .(
      polity_code,
      fallow_ha = pmax(arable_ha - base_arable * cap, 0)
    )]
    weights_y <- if (is.null(weights)) {
      # Default: distribute this year's fallow by cropped arable physical area.
      ay[, .(polity_code, item_cbs_code, weight = physical_ha)]
    } else {
      wy <- if ("year" %in% names(weights)) {
        weights[year == yr, .(polity_code, item_cbs_code, weight)]
      } else {
        weights
      }
      weights_y <- merge(
        ay[, .(
          polity_code,
          item_cbs_code,
          fallback_weight = physical_ha
        )],
        wy,
        by = c("polity_code", "item_cbs_code"),
        all.x = TRUE
      )
      weights_y[,
        invalid_weight := any(
          !is.na(weight) & (!is.finite(weight) | weight < 0)
        ),
        by = polity_code
      ]
      weights_y[is.na(weight), weight := 0]
      weights_y[,
        weight_sum := sum(weight),
        by = polity_code
      ]
      weights_y[
        invalid_weight | !is.finite(weight_sum) | weight_sum <= 0,
        weight := fallback_weight
      ]
      weights_y[, .(polity_code, item_cbs_code, weight)]
    }
    attributed <- attribute_fallow_to_crops(cropgrids_y, fallow_y, weights_y)
    attributed <- data.table::as.data.table(attributed)
    attributed[, year := yr]

    reconciliation <- attributed[,
      .(actual_arable = sum(physical_ha)),
      by = .(polity_code, year)
    ]
    reconciliation <- merge(
      sy[, .(polity_code, year, target_arable = arable_ha)],
      reconciliation,
      by = c("polity_code", "year"),
      all.x = TRUE
    )
    reconciliation[,
      tolerance := pmax(1e-8, abs(target_arable) * 1e-10)
    ]
    failed <- reconciliation[
      is.na(actual_arable) |
        !is.finite(actual_arable) |
        abs(actual_arable - target_arable) > tolerance
    ]
    if (nrow(failed) > 0L) {
      failed_polities <- paste(failed$polity_code, collapse = ", ")
      cli::cli_abort(
        "Arable totals do not reconcile for polities: {.val {failed_polities}}."
      )
    }

    arable_out[[length(arable_out) + 1L]] <- attributed[, .(
      year,
      polity_code,
      item_cbs_code,
      impact_u = physical_ha
    )]
  }
  arable_out <- data.table::rbindlist(arable_out)

  # --- perennial: scale to FAO Permanent crops, preserving within-group pattern.
  s_peren <- peren[,
    .(base_peren = sum(physical_ha)),
    by = .(polity_code, year)
  ]
  s_peren <- merge(
    s_peren,
    ap[, .(polity_code, year, permanent_ha)],
    by = c("polity_code", "year"),
    all.x = TRUE
  )
  peren <- merge(peren, s_peren, by = c("polity_code", "year"), all.x = TRUE)
  peren[,
    impact_u := data.table::fifelse(
      !is.na(permanent_ha) & base_peren > 0,
      physical_ha * permanent_ha / base_peren,
      physical_ha
    )
  ]

  if (nrow(peren) > 0L) {
    perennial_reconciliation <- peren[,
      .(
        actual_permanent = sum(impact_u),
        target_permanent = permanent_ha[[1L]]
      ),
      by = .(polity_code, year)
    ]
    perennial_reconciliation[,
      tolerance := pmax(1e-8, abs(target_permanent) * 1e-10)
    ]
    failed_perennial <- perennial_reconciliation[
      !is.na(target_permanent) &
        (!is.finite(actual_permanent) |
          abs(actual_permanent - target_permanent) > tolerance)
    ]
    if (nrow(failed_perennial) > 0L) {
      failed_polities <- paste(failed_perennial$polity_code, collapse = ", ")
      cli::cli_abort(
        "Permanent-crop totals do not reconcile for polities: {.val {failed_polities}}."
      )
    }
  }

  data.table::rbindlist(
    list(
      arable_out,
      peren[, .(year, polity_code, item_cbs_code, impact_u)],
      resolved$unallocated
    ),
    use.names = TRUE
  )
}

# Polity-years whose positive FAO land target has no crop row of the matching
# kind to carry it, one row per (polity_code, year, kind) with the hectares at
# stake. `support` is keyed on the crop panel, so a polity-year with no crop
# rows at all never reaches the reconciliation and is not reported here.
.unsupported_targets <- function(base, ap) {
  support <- base[,
    .(
      arable_rows = sum(kind == "arable"),
      perennial_base = sum(physical_ha[kind == "perennial"])
    ),
    by = .(polity_code, year)
  ]
  support <- merge(
    support,
    ap[, .(polity_code, year, arable_ha, permanent_ha)],
    by = c("polity_code", "year"),
    all.x = TRUE
  )
  data.table::rbindlist(list(
    support[
      !is.na(arable_ha) & arable_ha > 0 & arable_rows == 0L,
      .(polity_code, year, kind = "arable", ha = arable_ha)
    ],
    support[
      !is.na(permanent_ha) & permanent_ha > 0 & perennial_base <= 0,
      .(polity_code, year, kind = "perennial", ha = permanent_ha)
    ]
  ))
}

# Apply the chosen `unsupported_target` treatment, returning the crop panel and
# the FAO targets to reconcile plus the unallocated rows to append. No treatment
# invents a crop allocation: the land is either carried on an NA item, left out
# of the reconciled total, or removed with its polity-year.
.resolve_unsupported_target <- function(base, ap, treatment) {
  unsupported <- .unsupported_targets(base, ap)
  if (nrow(unsupported) == 0L) {
    return(list(base = base, ap = ap, unallocated = NULL))
  }
  if (identical(treatment, "abort")) {
    .abort_unsupported_target(unsupported)
  }
  .warn_unsupported_target(unsupported, treatment)
  if (identical(treatment, "drop")) {
    keys <- unique(unsupported[, .(polity_code, year)])
    return(list(
      base = base[!keys, on = c("polity_code", "year")],
      ap = ap[!keys, on = c("polity_code", "year")],
      unallocated = NULL
    ))
  }
  # "zero" and "unallocated" both take the unreconcilable target out of the
  # reconciliation; only "unallocated" keeps its hectares in the ledger.
  ap[
    unsupported[kind == "arable", .(polity_code, year)],
    arable_ha := 0,
    on = c("polity_code", "year")
  ]
  ap[
    unsupported[kind == "perennial", .(polity_code, year)],
    permanent_ha := 0,
    on = c("polity_code", "year")
  ]
  unallocated <- NULL
  if (identical(treatment, "unallocated")) {
    unallocated <- unsupported[,
      .(item_cbs_code = NA_integer_, impact_u = sum(ha)),
      by = .(year, polity_code)
    ]
  }
  list(base = base, ap = ap, unallocated = unallocated)
}

# The pre-whep#1026 behaviour, kept selectable. The arable message fires first
# when both kinds are unsupported, as it did before the treatments existed.
.abort_unsupported_target <- function(unsupported) {
  arable <- unsupported[kind == "arable"]
  hint <- paste(
    "Set {.arg unsupported_target} to {.val unallocated}, {.val zero} or",
    "{.val drop} to continue instead."
  )
  if (nrow(arable) > 0L) {
    keys <- .unsupported_keys(arable)
    cli::cli_abort(c(
      "Cannot reconcile positive arable totals without arable crop rows: {.val {keys}}.",
      i = hint
    ))
  }
  keys <- .unsupported_keys(unsupported)
  cli::cli_abort(c(
    "Cannot reconcile positive permanent-crop totals without positive perennial base area: {.val {keys}}.",
    i = hint
  ))
}

.unsupported_keys <- function(unsupported) {
  paste(
    paste(unsupported$polity_code, unsupported$year, sep = "/"),
    collapse = ", "
  )
}

# One aggregated warning naming the hectares at stake, so a continuing
# treatment is never a silent fallback.
.warn_unsupported_target <- function(unsupported, treatment) {
  n <- nrow(unsupported)
  by_kind <- unsupported[, .(n = .N, ha = round(sum(ha))), by = kind]
  detail <- paste0(by_kind$kind, " ", by_kind$n, " (", by_kind$ha, " ha)")
  worst <- unsupported[, .(ha = sum(ha)), by = polity_code]
  data.table::setorder(worst, -ha)
  polities <- utils::head(worst$polity_code, 5L)
  cli::cli_warn(c(
    "!" = "No crop row can carry the positive FAO land target in
      {cli::qty(n)}{n} polity-year{?s}.",
    "*" = "Polity-years by kind: {detail}.",
    "*" = "Treated as {.val {treatment}}; largest {.field polity_code}
      {.val {polities}}.",
    "i" = "{.arg unsupported_target} {.val abort} refuses to continue instead;
      see {.fun build_fao_arable_fallow_extension}."
  ))
}

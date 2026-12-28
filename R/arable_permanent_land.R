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
#'   down-weighting for pre-1961 backcasting, and `"ssm_local"` for post-1961
#'   interior FAO gaps where no LUH2 proxy is applied), `"monotone_cubic"`
#'   (Hyman monotone cubic Hermite interpolation), `"kalman_llt"` (local linear
#'   trend Kalman smoother), or `"ssm_peer"` (regional peer-drift state-space
#'   model using [polity_regions]). Raw FAO observations are never modified
#'   (Policy 8).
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
#'   `"fao_<method>"` (panel-model post-1961 interior gap fill, recorded as
#'   `"fao_ssm_local"` when `imputation_method = "ssm_proxy"`).
#' - When `include_uncertainty = TRUE`: `imputation_status`, `value_sd_log`,
#'   `value_lower`, and `value_upper` (90% log-scale interval for
#'   `cropland_ha`).
#'
#' Plus the reporting polity metadata columns below.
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
  res <- .apl_finalise_unc(
    .app_dt_to_tibble(out),
    opts$include_uncertainty
  )
  out_res <- .attach_polity_code_metadata(res, role = "reporting")
  whep_carry_access(out_res, data, luh2_data, rl_long, fao_filled)
}

# -- Policy-11 boundary helpers ------------------------------------------------

# Boundary-1 FAOSTAT area code + year -> `polity_code` resolution. Drops
# unmapped statistical aggregates (notably FAOSTAT "China" 351) as `NA`.
.apl_resolve_fao_polity <- function(area_code_fao, year) {
  n <- length(area_code_fao)
  if (n == 0L) {
    return(character(0L))
  }
  a_int <- as.integer(area_code_fao)
  y_int <- as.integer(year)
  dt <- data.table::data.table(a = a_int, y = y_int)
  u_dt <- unique(dt)
  if (nrow(u_dt) == n) {
    resolved <- add_polity_code(
      tibble::new_tibble(
        list(..whep_area = a_int, ..whep_year = y_int),
        nrow = n
      ),
      code_column = "..whep_area",
      year_column = "..whep_year",
      polity_code_column = "polity_code"
    )
    return(as.character(resolved$polity_code))
  }
  resolved <- add_polity_code(
    tibble::new_tibble(
      list(..whep_area = u_dt[["a"]], ..whep_year = u_dt[["y"]]),
      nrow = nrow(u_dt)
    ),
    code_column = "..whep_area",
    year_column = "..whep_year",
    polity_code_column = "polity_code"
  )
  idx <- u_dt[dt, on = c("a", "y"), which = TRUE]
  as.character(resolved$polity_code)[idx]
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
  x <- as.character(unit)
  if (length(x) <= 1L) {
    return(stringr::str_remove_all(stringr::str_to_lower(x), "\\s+"))
  }
  u <- unique(x)
  uk <- stringr::str_remove_all(stringr::str_to_lower(u), "\\s+")
  uk[match(x, u)]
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
  if (nrow(rl_long) == 0L) {
    return(data.table::data.table(
      polity_code = character(0L),
      year = integer(0L),
      arable_ha = numeric(0L),
      permanent_ha = numeric(0L),
      cropland_ha = numeric(0L)
    ))
  }
  ic <- as.integer(rl_long[["item_code"]])
  ha_v <- as.numeric(rl_long[["ha"]])
  is_c <- ic == items[["cropland"]]
  is_a <- ic == items[["arable"]]
  is_p <- ic == items[["permanent"]]
  is_c[is.na(is_c)] <- FALSE
  is_a[is.na(is_a)] <- FALSE
  is_p[is.na(is_p)] <- FALSE
  # Keep an unreported item as NA while preserving an explicitly reported zero.
  # The distinction is needed for all-permanent and all-arable economies.
  work <- data.table::data.table(
    polity_code = as.character(rl_long[["polity_code"]]),
    year = as.integer(rl_long[["year"]]),
    c_n = as.integer(is_c),
    a_n = as.integer(is_a),
    p_n = as.integer(is_p),
    c_v = data.table::fifelse(is_c, ha_v, 0),
    a_v = data.table::fifelse(is_a, ha_v, 0),
    p_v = data.table::fifelse(is_p, ha_v, 0)
  )
  w <- work[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = c("c_n", "a_n", "p_n", "c_v", "a_v", "p_v")
  ]
  data.table::setorderv(w, c("polity_code", "year"))
  cropland_ha <- data.table::fifelse(w[["c_n"]] > 0L, w[["c_v"]], NA_real_)
  # Zero total cropland carries no physical land extension. Component zeros,
  # however, are valid observations and must remain distinguishable from NA.
  cropland_ha[!is.na(cropland_ha) & cropland_ha == 0] <- NA_real_
  arable_rep <- data.table::fifelse(w[["a_n"]] > 0L, w[["a_v"]], NA_real_)
  permanent_rep <- data.table::fifelse(w[["p_n"]] > 0L, w[["p_v"]], NA_real_)
  # arable = reported Arable land; where absent but Cropland and Permanent are
  # present, fill from the FAO identity so all-permanent economies are kept.
  arable_ha <- data.table::fifelse(
    is.na(arable_rep) & !is.na(cropland_ha) & !is.na(permanent_rep),
    pmax(cropland_ha - permanent_rep, 0),
    arable_rep
  )
  keep <- which(!is.na(cropland_ha) & !is.na(arable_ha))
  c_keep <- cropland_ha[keep]
  a_keep <- arable_ha[keep]
  data.table::data.table(
    polity_code = w[["polity_code"]][keep],
    year = w[["year"]][keep],
    arable_ha = a_keep,
    permanent_ha = pmax(c_keep - a_keep, 0),
    cropland_ha = c_keep
  )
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
  u_iso <- unique(dt[["iso3c"]])
  bridge <- bridge[bridge[["iso3c"]] %in% u_iso]
  if (nrow(bridge) == 0L) {
    out <- dt[0L]
    out[, polity_code := character(0L)]
    return(out)
  }
  bridge[, polity_code := .apl_resolve_fao_polity(area_code, year)]
  bridge <- bridge[!is.na(polity_code), .(iso3c, year, polity_code)]
  out <- bridge[
    dt,
    on = c("iso3c", "year"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  col_ord <- c(
    "iso3c",
    "year",
    setdiff(names(dt), c("iso3c", "year")),
    "polity_code"
  )
  data.table::setcolorder(out, col_ord)
  out
}

# National LUH2 area (ha) per (polity_code, year) for an arbitrary set of
# states, from the same `luh2-areas` input the cropland back-cast reads.
.luh2_national_states <- function(states, luh2_data = NULL) {
  dt <- .luh2_states_table(states, luh2_data = luh2_data)
  out <- dt[,
    .(luh2_ha = sum(Area_Mha, na.rm = TRUE) * 1e6),
    by = .(polity_code, year = as.integer(year))
  ]
  whep_carry_access(.app_dt_to_tibble(out), dt, luh2_data)
}

# The `luh2-areas` rows for `states`, with `year` and `polity_code` attached at
# Boundary 1. Shared by both LUH2 national readers so the label guard below sits
# once, where the filter is.
.luh2_states_table <- function(states, luh2_data = NULL, max_year = NULL) {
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
  keep <- dt[["Land_Use"]] %in% states
  if (!is.null(max_year)) {
    keep <- keep & !is.na(dt[["year"]]) & dt[["year"]] <= max_year
  }
  sub <- dt[keep]
  if ("polity_code" %in% names(sub)) {
    checked <- .ensure_polity_key(sub, year_col = "year")
    out <- data.table::as.data.table(checked)
    out[, `:=`(
      polity_code = as.character(polity_code),
      year = as.integer(year)
    )]
    return(whep_carry_access(out[!is.na(polity_code)], raw))
  }
  whep_carry_access(.luh2_bridge_iso3c_polity(sub), raw)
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
# to `polity_code` at Boundary 1: annual sums c3ann/c4ann/c3nfx and perennial
# sums c3per/c4per.
.read_luh2_cft <- function(luh2_data = NULL, max_year = NULL) {
  annual <- c("c3ann", "c4ann", "c3nfx")
  perennial <- c("c3per", "c4per")
  dt <- .luh2_states_table(
    c(annual, perennial),
    luh2_data = luh2_data,
    max_year = max_year
  )
  if (nrow(dt) == 0L) {
    return(data.table::data.table(
      polity_code = character(0L),
      year = integer(0L),
      annual = numeric(0L),
      perennial = numeric(0L),
      luh2_cropland = numeric(0L)
    ))
  }
  is_ann <- dt[["Land_Use"]] %in% annual
  mha <- as.numeric(dt[["Area_Mha"]])
  # Structural zeros: `.luh2_check_states()` has already refused a moved
  # label, so an absent kind has zero area by construction.
  work <- data.table::setDT(list(
    polity_code = dt[["polity_code"]],
    year = as.integer(dt[["year"]]),
    annual = data.table::fifelse(is_ann, mha, 0),
    perennial = data.table::fifelse(is_ann, 0, mha)
  ))
  w <- work[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("polity_code", "year"),
    .SDcols = c("annual", "perennial")
  ]
  data.table::setorderv(w, c("polity_code", "year"))
  ann_ha <- w[["annual"]] * 1e6
  per_ha <- w[["perennial"]] * 1e6
  data.table::set(w, j = "annual", value = ann_ha)
  data.table::set(w, j = "perennial", value = per_ha)
  data.table::set(w, j = "luh2_cropland", value = ann_ha + per_ha)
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

  max_luh2_yr <- if (identical(imputation_method, "legacy")) 1961L else 1975L
  luh2 <- .read_luh2_cft(luh2_data = luh2_data, max_year = max_luh2_yr)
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
  impute_whep_panel(
    data,
    !!val_sym,
    time_col = year,
    .by = by_cols,
    method = method,
    options = opts
  )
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
  yrs_by_pol <- split(fao[["year"]], fao[["polity_code"]])
  pols <- names(yrs_by_pol)
  grid_parts <- lapply(seq_along(pols), function(i) {
    yrs_p <- sort(unique(yrs_by_pol[[i]]))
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
      polity_code = rep.int(pols[[i]], length(full_yrs)),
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
    source = rep(paste0("fao_", fill_method), nrow(sub))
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
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha, ~cropland_ha, ~source,
    "TUN-1881-2025", 2020L, 2831300,    2119200,       4950500,      "fao",
    "TUN-1881-2025", 1960L, 2600000,    1500000,       4100000,      "luh2"
  ) |>
    .attach_polity_code_metadata(role = "reporting")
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
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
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
  keep_pos <- which(out[["impact_u"]] > 0)
  out <- out[keep_pos]
  data.table::setorderv(out, c("year", "polity_code", "item_cbs_code"))
  n_out <- nrow(out)
  ap_meta <- ap[,
    c(
      "polity_code",
      "year",
      "temp_grassland_netted_ha",
      "temp_grassland_source"
    ),
    with = FALSE
  ]
  ap_idx <- ap_meta[out, on = c("polity_code", "year"), which = TRUE]
  tg_net <- ap_meta[["temp_grassland_netted_ha"]][ap_idx]
  tg_net[is.na(tg_net)] <- 0
  tg_src <- ap_meta[["temp_grassland_source"]][ap_idx]
  tg_src[is.na(tg_src)] <- .temp_grassland_unsourced(temp_grassland_basis)
  cov_idx <- coverage[out, on = c("polity_code", "year"), which = TRUE]
  fod_cov <- coverage[["fodder_coverage"]][cov_idx]
  # A polity-year with no arable base rows at all has no fodder either.
  fod_cov[is.na(fod_cov)] <- "not_reported"

  out <- tibble::new_tibble(
    list(
      year = out[["year"]],
      polity_code = out[["polity_code"]],
      item_cbs_code = out[["item_cbs_code"]],
      impact_u = out[["impact_u"]],
      method_land = rep.int("fao_arable_fallow", n_out),
      method_temp_grassland = rep.int(temp_grassland_basis, n_out), # nolint: object_length_linter.
      method_fodder = rep.int(fodder_gap, n_out),
      method_unsupported_target = rep.int(unsupported_target, n_out), # nolint: object_length_linter.
      temp_grassland_netted_ha = tg_net,
      temp_grassland_source = tg_src,
      fodder_coverage = fod_cov
    ),
    nrow = n_out
  )
  .warn_fodder_land_share(out, items_prod_full)
  .warn_arable_composition(out, items_prod_full)
  res <- .apl_attach_fodder_unc(out, gap_res$unc, gap_opts$include_uncertainty)
  whep_carry_access(
    res,
    harvested,
    arable_permanent,
    base_extension,
    fallow_weights,
    temporary_grassland
  )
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
#' @return A tibble with one row per `(year, polity_code)` that has at least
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
  perennial_codes <- .item_cbs_perennial(items_prod_full)
  fodder_codes <- .item_cbs_fodder()

  ic <- as.integer(extension[["item_cbs_code"]])
  # An NA item is unallocated FAO land, not a crop, so it belongs in neither
  # the fodder numerator nor the arable denominator (whep#1026).
  keep_ar <- which(!is.na(ic) & !(ic %in% perennial_codes))
  need_cols <- intersect(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "area_code",
      "item_cbs_code",
      "impact_u"
    ),
    names(extension)
  )
  ar_cols <- lapply(as.list(extension)[need_cols], `[`, keep_ar)
  ar_cols[["year"]] <- as.integer(ar_cols[["year"]])
  ar_cols[["item_cbs_code"]] <- ic[keep_ar]
  arable <- .ensure_polity_key(
    tibble::new_tibble(ar_cols, nrow = length(keep_ar))
  )

  pcode <- arable[["polity_code"]]
  ok_p <- which(!is.na(pcode))
  if (length(ok_p) == 0L) {
    return(whep_carry_access(
      tibble::new_tibble(
        list(
          year = integer(0L),
          polity_code = character(0L),
          fodder_ha = numeric(0L),
          arable_ha = numeric(0L),
          fodder_share = numeric(0L),
          flagged = logical(0L)
        ),
        nrow = 0L
      ),
      extension
    ))
  }
  imp <- as.numeric(arable[["impact_u"]][ok_p])
  is_fod <- arable[["item_cbs_code"]][ok_p] %in% fodder_codes
  work <- data.table::setDT(list(
    year = arable[["year"]][ok_p],
    polity_code = pcode[ok_p],
    fodder_ha = data.table::fifelse(is_fod, imp, 0),
    arable_ha = imp
  ))
  agg <- work[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code"),
    .SDcols = c("fodder_ha", "arable_ha")
  ]
  ar_v <- agg[["arable_ha"]]
  fod_v <- agg[["fodder_ha"]]
  share <- data.table::fifelse(ar_v > 0, fod_v / ar_v, NA_real_)
  flagged <- !is.na(share) & share > threshold
  ord <- order(share, decreasing = TRUE, na.last = TRUE)
  out <- tibble::new_tibble(
    list(
      year = agg[["year"]][ord],
      polity_code = agg[["polity_code"]][ord],
      fodder_ha = fod_v[ord],
      arable_ha = ar_v[ord],
      fodder_share = share[ord],
      flagged = flagged[ord]
    ),
    nrow = length(ord)
  )
  whep_carry_access(out, extension)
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
#' @return A tibble with one row per `(term, polity_code)`:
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
  perennial_codes <- .item_cbs_perennial(items_prod_full)
  ic <- as.integer(extension[["item_cbs_code"]])
  # An NA item is unallocated FAO land, not a crop (whep#1026).
  keep_ar <- which(!is.na(ic) & !(ic %in% perennial_codes))
  need_cols <- intersect(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "area_code",
      "item_cbs_code",
      "impact_u",
      "temp_grassland_source",
      "temp_grassland_netted_ha"
    ),
    names(extension)
  )
  ar_cols <- lapply(as.list(extension)[need_cols], `[`, keep_ar)
  ar_cols[["year"]] <- as.integer(ar_cols[["year"]])
  ar_cols[["item_cbs_code"]] <- ic[keep_ar]
  arable <- .ensure_polity_key(
    tibble::new_tibble(ar_cols, nrow = length(keep_ar))
  )

  pcode <- arable[["polity_code"]]
  ok_p <- which(!is.na(pcode))
  if (length(ok_p) == 0L) {
    return(whep_carry_access(.arable_composition_proto(), extension))
  }
  yr_v <- arable[["year"]][ok_p]
  pol_v <- pcode[ok_p]
  ic_v <- arable[["item_cbs_code"]][ok_p]
  imp_v <- as.numeric(arable[["impact_u"]][ok_p])

  panel <- unique(data.table::setDT(list(year = yr_v, polity_code = pol_v)))
  data.table::setorderv(panel, c("polity_code", "year"))

  fod_idx <- which(ic_v %in% .item_cbs_fodder())
  fod_present <- if (length(fod_idx) == 0L) {
    data.table::data.table(
      year = integer(0L),
      polity_code = character(0L),
      term_ha = numeric(0L)
    )
  } else {
    fod_dt <- data.table::setDT(list(
      year = yr_v[fod_idx],
      polity_code = pol_v[fod_idx],
      impact_u = imp_v[fod_idx]
    ))
    fod_dt[,
      list(term_ha = sum(impact_u)),
      by = c("year", "polity_code")
    ]
  }
  terms <- list(fodder = fod_present)
  if (rlang::has_name(arable, "temp_grassland_source")) {
    # The source, not the hectares, says whether the term exists: a measured
    # zero is covered, a polity-year the basis has no value for is not.
    src_v <- arable[["temp_grassland_source"]][ok_p]
    tg_dt <- data.table::setDT(list(
      year = yr_v,
      polity_code = pol_v,
      impact_u = as.integer(!(src_v %in% c("absent", "not_netted")))
    ))
    terms$temp_grassland_netting <- tg_dt[,
      list(term_ha = sum(impact_u)),
      by = c("year", "polity_code")
    ]
  } else if (rlang::has_name(arable, "temp_grassland_netted_ha")) {
    tg_dt <- data.table::setDT(list(
      year = yr_v,
      polity_code = pol_v,
      impact_u = as.numeric(arable[["temp_grassland_netted_ha"]][ok_p])
    ))
    terms$temp_grassland_netting <- tg_dt[,
      list(term_ha = max(impact_u)),
      by = c("year", "polity_code")
    ]
  }

  parts <- Map(
    \(present, nm) .term_coverage(panel, present, nm),
    terms,
    names(terms)
  )
  res <- data.table::rbindlist(parts, use.names = TRUE)
  data.table::setorderv(res, c("term", "polity_code"))
  whep_carry_access(.app_dt_to_tibble(res), extension)
}

# Zero-row prototype of the report, for an extension with no arable rows at all
# (every arable target clamped to 0, so nothing survives the positivity filter).
.arable_composition_proto <- function() {
  tibble::tibble(
    term = character(0),
    polity_code = character(0),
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
  p_dt <- unique(data.table::data.table(
    year = panel[["year"]],
    polity_code = panel[["polity_code"]]
  ))
  n_p <- nrow(p_dt)
  if (n_p == 0L) {
    return(.arable_composition_proto())
  }
  data.table::setorderv(p_dt, c("polity_code", "year"))
  p_pol <- p_dt[["polity_code"]]
  p_yr <- p_dt[["year"]]
  starts <- if (n_p == 1L) {
    1L
  } else {
    c(1L, which(p_pol[-1L] != p_pol[-n_p]) + 1L)
  }
  ends <- c(starts[-1L] - 1L, n_p)
  u_pol <- p_pol[starts]
  n_pol <- length(u_pol)
  panel_first <- p_yr[starts]
  panel_last <- p_yr[ends]
  panel_n <- ends - starts + 1L

  pos_mask <- which(!is.na(present[["term_ha"]]) & present[["term_ha"]] > 0)
  has_term <- rep(FALSE, n_p)
  if (length(pos_mask) > 0L) {
    pos_dt <- data.table::data.table(
      year = present[["year"]][pos_mask],
      polity_code = present[["polity_code"]][pos_mask]
    )
    hit <- p_dt[pos_dt, on = c("year", "polity_code"), which = TRUE]
    hit <- hit[!is.na(hit)]
    has_term[hit] <- TRUE
  }

  term_first <- rep.int(NA_integer_, n_pol)
  term_last <- rep.int(NA_integer_, n_pol)
  last_row <- rep.int(NA_integer_, n_pol)
  n_present <- integer(n_pol)
  pos_rows <- which(has_term)
  if (length(pos_rows) > 0L) {
    p_idx <- match(p_pol[pos_rows], u_pol)
    pos_yr <- p_yr[pos_rows]
    n_present <- tabulate(p_idx, nbins = n_pol)
    first_pos <- !duplicated(p_idx)
    last_pos <- !duplicated(p_idx, fromLast = TRUE)
    term_first[p_idx[first_pos]] <- pos_yr[first_pos]
    term_last[p_idx[last_pos]] <- pos_yr[last_pos]
    last_row[p_idx[last_pos]] <- pos_rows[last_pos]
  }
  n_absent <- panel_n - n_present
  never_present <- is.na(term_last)
  broken <- !never_present & term_last < panel_last
  break_year <- rep.int(NA_integer_, n_pol)
  if (any(broken)) {
    break_year[broken] <- p_yr[last_row[broken] + 1L]
  }

  tibble::new_tibble(
    list(
      term = rep.int(term, n_pol),
      polity_code = u_pol,
      panel_first_year = panel_first,
      panel_last_year = panel_last,
      term_first_year = term_first,
      term_last_year = term_last,
      n_years_absent = as.integer(n_absent),
      break_year = as.integer(break_year),
      broken = broken,
      never_present = never_present
    ),
    nrow = n_pol
  )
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
  items <- whep::items_full
  keep <- !is.na(items[["Cat_1"]]) &
    items[["Cat_1"]] == "Fodder_green" &
    !is.na(items[["group"]]) &
    items[["group"]] != "Grass"
  as.integer(unique(items[["item_cbs_code"]][keep]))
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
  if (
    !"Herb_Woody" %in% names(items_prod_full) ||
      !"item_cbs_code" %in% names(items_prod_full)
  ) {
    return(integer(0L))
  }
  ic <- items_prod_full[["item_cbs_code"]]
  hw <- items_prod_full[["Herb_Woody"]]
  keep <- !is.na(ic) & !is.na(hw)
  if (!any(keep)) {
    return(integer(0L))
  }
  dt <- data.table::setDT(list(
    item_cbs_code = as.integer(ic[keep]),
    Herb_Woody = hw[keep]
  ))
  tally <- dt[, .N, by = c("item_cbs_code", "Herb_Woody")]
  data.table::setorderv(tally, c("item_cbs_code", "N"), c(1L, -1L))
  majority <- tally[!duplicated(tally[["item_cbs_code"]])]
  majority[["item_cbs_code"]][majority[["Herb_Woody"]] == "Woody"]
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
      .rl_unit_key(unit) == .rl_unit_key("1000 ha")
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
  ar_mask <- base[["kind"]] == "arable"
  panel <- unique(data.table::data.table(
    polity_code = base[["polity_code"]][ar_mask],
    year = base[["year"]][ar_mask]
  ))
  if (nrow(panel) == 0L) {
    data.table::set(panel, j = "fodder_coverage", value = character(0L))
    return(panel)
  }
  rep_mask <- ar_mask &
    base[["item_cbs_code"]] %in% fodder_codes &
    base[["physical_ha"]] > 0
  reported <- unique(data.table::data.table(
    polity_code = base[["polity_code"]][rep_mask],
    year = base[["year"]][rep_mask]
  ))
  data.table::setorderv(panel, c("polity_code", "year"))
  cov <- rep.int("not_reported", nrow(panel))
  if (nrow(reported) > 0L) {
    hit <- panel[reported, on = c("polity_code", "year"), which = TRUE]
    hit <- hit[!is.na(hit)]
    cov[hit] <- "reported"
    # "Lapsed" is absent now, reported in an earlier year of the same polity.
    data.table::setorderv(reported, c("polity_code", "year"))
    first_rep <- reported[!duplicated(reported[["polity_code"]])]
    m_idx <- match(panel[["polity_code"]], first_rep[["polity_code"]])
    has_rep <- !is.na(m_idx)
    is_lapsed <- cov == "not_reported" &
      has_rep &
      panel[["year"]] > first_rep[["year"]][m_idx]
    cov[is_lapsed] <- "lapsed"
  }
  data.table::set(panel, j = "fodder_coverage", value = cov)
  panel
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
  arable <- base[base[["kind"]] == "arable"]
  fodder <- arable[arable[["item_cbs_code"]] %in% fodder_codes]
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
  arable_py <- unique(arable[, c("year", "polity_code"), with = FALSE])
  fod_pi <- unique(fodder[, c("polity_code", "item_cbs_code"), with = FALSE])
  items_by_pol <- split(fod_pi[["item_cbs_code"]], fod_pi[["polity_code"]])
  matched_items <- items_by_pol[arable_py[["polity_code"]]]
  lens <- lengths(matched_items)
  keep <- lens > 0L
  grid <- data.table::data.table(
    year = rep.int(arable_py[["year"]][keep], lens[keep]),
    polity_code = rep.int(arable_py[["polity_code"]][keep], lens[keep]),
    item_cbs_code = unlist(matched_items[keep], use.names = FALSE)
  )
  fod_sub <- fodder[,
    c("year", "polity_code", "item_cbs_code", "physical_ha"),
    with = FALSE
  ]
  grid <- fod_sub[
    grid,
    on = c("year", "polity_code", "item_cbs_code"),
    allow.cartesian = TRUE
  ]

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
  st <- data.table::fifelse(
    is.na(out[["item_cbs_code"]]),
    "unallocated",
    "observed"
  )
  sd_v <- data.table::fifelse(st == "observed", 0, NA_real_)
  if (!is.null(unc) && nrow(unc) > 0L && n > 0L) {
    cand <- which(
      out[["year"]] %in%
        unique(unc[["year"]]) &
        out[["item_cbs_code"]] %in% unique(unc[["item_cbs_code"]])
    )
    if (length(cand) > 0L) {
      k_out <- paste0(
        out[["year"]][cand],
        "\x1f",
        out[["polity_code"]][cand],
        "\x1f",
        out[["item_cbs_code"]][cand]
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
      if (any(has_hit)) {
        tgt <- cand[has_hit]
        st[tgt] <- unc[[".fod_status"]][hit[has_hit]]
        sd_v[tgt] <- unc[[".fod_sd_log"]][hit[has_hit]]
      }
    }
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
  arable <- base[base[["kind"]] == "arable"]
  peren <- base[base[["kind"]] == "perennial"]

  # --- arable: pre-scale overshoot down to FAO arable, then distribute the
  #     remaining slack as fallow across all years in one vectorized pass
  #     (exact arithmetic equivalent of per-year attribute_fallow_to_crops()).
  if (nrow(arable) == 0L) {
    arable_out <- data.table::data.table(
      year = integer(0L),
      polity_code = character(0L),
      item_cbs_code = integer(0L),
      impact_u = numeric(0L)
    )
  } else {
    s_arable <- arable[,
      list(base_arable = sum(physical_ha)),
      by = c("polity_code", "year")
    ]
    ap_ar <- ap[, c("polity_code", "year", "arable_ha"), with = FALSE]
    s_arable <- ap_ar[s_arable, on = c("polity_code", "year")]
    ar_t <- s_arable[["arable_ha"]]
    base_a <- s_arable[["base_arable"]]
    ar_t[is.na(ar_t)] <- base_a[is.na(ar_t)]
    cap_v <- data.table::fifelse(base_a > ar_t & base_a > 0, ar_t / base_a, 1)
    fallow_v <- pmax(ar_t - base_a * cap_v, 0)
    data.table::set(s_arable, j = "arable_ha", value = ar_t)

    s_idx <- s_arable[arable, on = c("polity_code", "year"), which = TRUE]
    phys_scaled <- arable[["physical_ha"]] * cap_v[s_idx]
    fal_row <- fallow_v[s_idx]

    w_vec <- if (is.null(weights)) {
      # Default: distribute each year's fallow by cropped arable physical area.
      phys_scaled
    } else {
      ar_keys <- data.table::data.table(
        .app_rid = seq_len(nrow(arable)),
        polity_code = arable[["polity_code"]],
        year = arable[["year"]],
        item_cbs_code = arable[["item_cbs_code"]],
        fallback_weight = phys_scaled
      )
      w_dt <- if ("year" %in% names(weights)) {
        wy <- weights[,
          c("polity_code", "year", "item_cbs_code", "weight"),
          with = FALSE
        ]
        merge(
          ar_keys,
          wy,
          by = c("polity_code", "year", "item_cbs_code"),
          all.x = TRUE,
          sort = FALSE
        )
      } else {
        # Single audited year-free merge for static fallow_weights.
        merge(
          ar_keys,
          weights,
          by = c("polity_code", "item_cbs_code"),
          all.x = TRUE,
          sort = FALSE
        )
      }
      w_raw <- w_dt[["weight"]]
      bad_w <- as.integer(
        is.nan(w_raw) | (!is.na(w_raw) & (!is.finite(w_raw) | w_raw < 0))
      )
      w_clean <- w_raw
      w_clean[is.na(w_clean)] <- 0
      data.table::set(w_dt, j = "bad_w", value = bad_w)
      data.table::set(w_dt, j = "weight", value = w_clean)
      w_grp <- w_dt[,
        lapply(.SD, sum),
        by = c("polity_code", "year"),
        .SDcols = c("bad_w", "weight")
      ]
      use_fb <- w_grp[["bad_w"]] > 0L |
        !is.finite(w_grp[["weight"]]) |
        w_grp[["weight"]] <= 0
      g_idx <- w_grp[w_dt, on = c("polity_code", "year"), which = TRUE]
      fb_mask <- use_fb[g_idx]
      w_final <- w_dt[["weight"]]
      w_final[fb_mask] <- w_dt[["fallback_weight"]][fb_mask]
      if (nrow(w_dt) > nrow(arable)) {
        keep_first <- !duplicated(w_dt[[".app_rid"]])
        rid <- w_dt[[".app_rid"]][keep_first]
        w_final <- w_final[keep_first]
      } else {
        rid <- w_dt[[".app_rid"]]
      }
      out_w <- numeric(nrow(arable))
      out_w[rid] <- w_final
      out_w
    }
    w_vec[is.na(w_vec)] <- 0

    w_sum_in <- data.table::setDT(list(
      polity_code = arable[["polity_code"]],
      year = arable[["year"]],
      weight = w_vec
    ))
    w_sum_dt <- w_sum_in[,
      list(wsum = sum(weight, na.rm = TRUE)),
      by = c("polity_code", "year")
    ]
    ws_idx <- w_sum_dt[w_sum_in, on = c("polity_code", "year"), which = TRUE]
    wsum_row <- w_sum_dt[["wsum"]][ws_idx]
    added <- data.table::fifelse(wsum_row > 0, fal_row * w_vec / wsum_row, 0)
    impact_ar <- phys_scaled + added

    rec_in <- data.table::setDT(list(
      polity_code = arable[["polity_code"]],
      year = arable[["year"]],
      impact_u = impact_ar
    ))
    rec <- rec_in[,
      list(actual_arable = sum(impact_u)),
      by = c("polity_code", "year")
    ]
    rec <- rec[
      s_arable[, c("polity_code", "year", "arable_ha"), with = FALSE],
      on = c("polity_code", "year")
    ]
    act <- rec[["actual_arable"]]
    tgt <- rec[["arable_ha"]]
    tol <- pmax(1e-8, abs(tgt) * 1e-10)
    fail_idx <- which(is.na(act) | !is.finite(act) | abs(act - tgt) > tol)
    if (length(fail_idx) > 0L) {
      failed <- rec[fail_idx]
      first_yr <- min(failed[["year"]])
      failed_polities <- paste(
        failed[["polity_code"]][failed[["year"]] == first_yr],
        collapse = ", "
      )
      cli::cli_abort(
        "Arable totals do not reconcile for polities: {.val {failed_polities}}."
      )
    }

    arable_out <- data.table::data.table(
      year = arable[["year"]],
      polity_code = arable[["polity_code"]],
      item_cbs_code = arable[["item_cbs_code"]],
      impact_u = impact_ar
    )
  }

  # --- perennial: scale to FAO Permanent crops, preserving within-group pattern.
  if (nrow(peren) == 0L) {
    peren_out <- data.table::data.table(
      year = integer(0L),
      polity_code = character(0L),
      item_cbs_code = integer(0L),
      impact_u = numeric(0L)
    )
  } else {
    s_peren <- peren[,
      list(base_peren = sum(physical_ha)),
      by = c("polity_code", "year")
    ]
    ap_pe <- ap[, c("polity_code", "year", "permanent_ha"), with = FALSE]
    s_peren <- ap_pe[s_peren, on = c("polity_code", "year")]
    sp_idx <- s_peren[peren, on = c("polity_code", "year"), which = TRUE]
    perm_t <- s_peren[["permanent_ha"]][sp_idx]
    base_p <- s_peren[["base_peren"]][sp_idx]
    phys_p <- peren[["physical_ha"]]
    impact_pe <- data.table::fifelse(
      !is.na(perm_t) & base_p > 0,
      phys_p * perm_t / base_p,
      phys_p
    )

    rec_p_in <- data.table::setDT(list(
      polity_code = peren[["polity_code"]],
      year = peren[["year"]],
      impact_u = impact_pe
    ))
    rec_p <- rec_p_in[,
      list(actual_permanent = sum(impact_u)),
      by = c("polity_code", "year")
    ]
    rec_p <- s_peren[, c("polity_code", "year", "permanent_ha"), with = FALSE][
      rec_p,
      on = c("polity_code", "year")
    ]
    act_p <- rec_p[["actual_permanent"]]
    tgt_p <- rec_p[["permanent_ha"]]
    tol_p <- pmax(1e-8, abs(tgt_p) * 1e-10)
    fail_p <- which(
      !is.na(tgt_p) & (!is.finite(act_p) | abs(act_p - tgt_p) > tol_p)
    )
    if (length(fail_p) > 0L) {
      failed_polities <- paste(
        rec_p[["polity_code"]][fail_p],
        collapse = ", "
      )
      cli::cli_abort(
        "Permanent-crop totals do not reconcile for polities: {.val {failed_polities}}."
      )
    }
    peren_out <- data.table::data.table(
      year = peren[["year"]],
      polity_code = peren[["polity_code"]],
      item_cbs_code = peren[["item_cbs_code"]],
      impact_u = impact_pe
    )
  }

  data.table::rbindlist(
    list(arable_out, peren_out, resolved$unallocated),
    use.names = TRUE
  )
}

# Polity-years whose positive FAO land target has no crop row of the matching
# kind to carry it, one row per (polity_code, year, kind) with the hectares at
# stake. `support` is keyed on the crop panel, so a polity-year with no crop
# rows at all never reaches the reconciliation and is not reported here.
.unsupported_targets <- function(base, ap) {
  if (nrow(base) == 0L) {
    return(data.table::data.table(
      polity_code = character(0L),
      year = integer(0L),
      kind = character(0L),
      ha = numeric(0L)
    ))
  }
  is_ar <- base[["kind"]] == "arable"
  is_pe <- base[["kind"]] == "perennial"
  work <- data.table::setDT(list(
    polity_code = base[["polity_code"]],
    year = base[["year"]],
    arable_rows = as.integer(is_ar),
    perennial_base = data.table::fifelse(is_pe, base[["physical_ha"]], 0)
  ))
  support <- work[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = c("arable_rows", "perennial_base")
  ]
  ap_sub <- ap[,
    c("polity_code", "year", "arable_ha", "permanent_ha"),
    with = FALSE
  ]
  support <- ap_sub[support, on = c("polity_code", "year")]
  ar_ha <- support[["arable_ha"]]
  pe_ha <- support[["permanent_ha"]]
  bad_ar <- which(!is.na(ar_ha) & ar_ha > 0 & support[["arable_rows"]] == 0L)
  bad_pe <- which(!is.na(pe_ha) & pe_ha > 0 & support[["perennial_base"]] <= 0)
  data.table::rbindlist(list(
    data.table::data.table(
      polity_code = support[["polity_code"]][bad_ar],
      year = support[["year"]][bad_ar],
      kind = rep.int("arable", length(bad_ar)),
      ha = ar_ha[bad_ar]
    ),
    data.table::data.table(
      polity_code = support[["polity_code"]][bad_pe],
      year = support[["year"]][bad_pe],
      kind = rep.int("perennial", length(bad_pe)),
      ha = pe_ha[bad_pe]
    )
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

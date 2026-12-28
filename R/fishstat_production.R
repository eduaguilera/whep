# FAO FishStat Global Production (1950-present, Capture + Aquaculture) reader,
# ISSCAAP-to-CBS mapper, and pre-1961 production diagnostic (whep#1577).
#
# Official FAO Fisheries and Aquaculture Division bulk archive:
#   https://www.fao.org/fishery/static/Data/GlobalProduction_2026.1.0.zip
#   (GlobalProduction_2026.1.0, published 2026-03-30, covers 1950-2024).
#
# Confirmed archive facts (verified directly on GlobalProduction_2026.1.0.zip):
# - `Global_production_quantity.csv` carries 1,159,616 rows (1950-2024) keyed
#   uniquely on (COUNTRY.UN_CODE, SPECIES.ALPHA_3_CODE, AREA.CODE,
#   PRODUCTION_SOURCE_DET.CODE, MEASURE, PERIOD).
# - `MEASURE` has two values (FSJ_UNIT.csv):
#   * `Q_tlw`: Tonnes - live weight (1,132,117 rows).
#   * `Q_no_1`: Number (27,499 rows: ISSCAAP 61 Blue-whales/fin-whales,
#     62 Sperm-whales/pilot-whales, 63 Eared seals/hair seals/walruses, and
#     73 Crocodiles and alligators).
# - `PRODUCTION_SOURCE_DET.CODE` has four values
#   (CL_FI_PRODUCTION_SOURCE_DET.csv): `CAPTURE` (capture production) and
#   `FRESHWATER`, `BRACKISHWATER`, `MARINE` (aquaculture production).
# - `CL_FI_SPECIES_GROUPS.csv` carries 50 non-empty `ISSCAAP_Group_En` values
#   matching all 50 rows of `inst/extdata/harmonization/fishstat_cbs_bridge.csv`
#   once punctuation is normalised (FAO Yearbook 2021 [2024], Annex A.8,
#   https://doi.org/10.4060/cc9523en).
# - `CL_FI_COUNTRY_GROUPS.csv` carries `UN_Code = "836"` (Zanzibar, ISO3 EAZ)
#   with `Identifier = 276`, which collides with FAOSTAT Sudan (SDN). Nulling
#   out Zanzibar's identifier prevents misattribution while keeping the strict
#   ISO3 clash guard active for all other reporters.
# - Under Policy 1, non-FAOSTAT territories (Isle of Man, Guernsey, Jersey,
#   BES, Saint Martin) and observations outside FAOSTAT's live crosswalk spans
#   (notably USA 1950-1958 -> `USA-1867-1959`, Japan 1950-1951 ->
#   `JPN-1945-1952`, and the 16 verified `fishstat` colonial and trust-territory
#   aliases synced from `whep-polities` 8b0e3247) resolve via
#   `resolve_polity_label(source = "fishstat", back_cast = FALSE)` directly
#   against `whep::polities` and `whep::polity_label_aliases`. Remaining
#   unresolved territories stay visibly labelled (`coverage_status != "adopted"`)
#   rather than being reassigned to contemporary polities.

#' Read FAO FishStat Global Production (1950-present) in tonnes live weight
#'
#' @description
#' Reads a locally extracted FAO FishStat Global Production archive
#' (`GlobalProduction_2026.1.0.zip`, covering capture and aquaculture
#' production from 1950 onward) from `dir` or `WHEP_FISHSTAT_PROD_DIR`.
#' Filters explicitly to live-weight mass rows (`MEASURE == "Q_tlw"`,
#' `"Tonnes - live weight"` in `FSJ_UNIT.csv`), excluding non-mass count rows
#' (`MEASURE == "Q_no_1"`, `"Number"`, reported by FAO for whales, seals, and
#' crocodiles) and recording the excluded counts on the `non_mass_excluded`
#' and `provenance` attributes.
#'
#' Resolves source reporters to year-aware canonical WHEP `polity_code` values
#' at Boundary 1 using `CL_FI_COUNTRY_GROUPS.csv`, [add_polity_code()]
#' (`backcast_anchor = -Inf`), and [resolve_polity_label()] (`source =
#' "fishstat"`, `back_cast = FALSE`) for non-FAOSTAT territories and
#' observations outside FAOSTAT's live crosswalk spans. Unresolved
#' reporter-years stay visibly labelled with `polity_code = NA` and
#' `coverage_status` (`"polity_not_live"` or `"area_unresolved"`) unless
#' `include_unresolved = FALSE`.
#'
#' Obtain the archive reproducibly via
#' `inst/scripts/download/download_fishstat_production.R`.
#'
#' @param dir Character scalar. Path to the extracted FishStat Global
#'   Production directory containing `Global_production_quantity.csv`,
#'   `CL_FI_SPECIES_GROUPS.csv`, and `CL_FI_COUNTRY_GROUPS.csv`. Defaults to
#'   `Sys.getenv("WHEP_FISHSTAT_PROD_DIR")`.
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   retains every year present in the archive.
#' @param sources Character vector selecting production sources to keep: any
#'   non-empty subset of `c("capture", "aquaculture")`. Defaults to both.
#' @param include_unresolved Logical scalar. If `TRUE` (default), retains rows
#'   that do not resolve to a live WHEP polity with `polity_code = NA` and
#'   `coverage_status` set to `"polity_not_live"` or `"area_unresolved"`. If
#'   `FALSE`, drops unresolved rows with a `whep_fishstat_unadopted` warning.
#' @param example Logical scalar. If `TRUE`, returns a small built-in fixture
#'   without reading disk. Defaults to `FALSE`.
#'
#' @return A tibble of live-weight production observations with columns
#'   `year`, `polity_code`, `coverage_status`, `polity_source`,
#'   `reporter_code`, `reporter_name`, `species_code`, `species_name`,
#'   `isscaap_group_name`, `fishing_area_code`, `production_source`,
#'   `production_source_detail`, `value`, `unit`, `source_measure`,
#'   `source_flag`, `source`, and `method_fish_prod`. Carries attributes
#'   `provenance`, `non_mass_excluded`, and `containment_overlaps`.
#'
#' @source
#'   FAO (2026). *Fishery and Aquaculture Statistics. Global production by
#'   production source 1950-2024* (FishStatJ, `GlobalProduction_2026.1.0.zip`).
#'   Food and Agriculture Organization of the United Nations, Rome.
#'   <https://www.fao.org/fishery/static/Data/GlobalProduction_2026.1.0.zip>
#'
#' @export
#'
#' @examples
#' read_fishstat_production(example = TRUE)
read_fishstat_production <- function(
  dir = Sys.getenv("WHEP_FISHSTAT_PROD_DIR"),
  years = NULL,
  sources = c("capture", "aquaculture"),
  include_unresolved = TRUE,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_fishstat_production())
  }
  sources <- rlang::arg_match(sources, multiple = TRUE)
  if (length(sources) == 0L) {
    cli::cli_abort(
      paste(
        "{.arg sources} must be a non-empty subset of",
        "{.val {c('capture', 'aquaculture')}}."
      ),
      class = "whep_fishstat_prod_invalid_sources"
    )
  }
  if (!is.null(years)) {
    years <- .fsp_validate_years(years, "years")
  }
  paths <- .fsp_validate_dir(dir)
  raw <- .fsp_read_raw_tables(paths, years = years)
  filtered <- .fsp_filter_mass_and_source(raw$qty, raw$species, sources)
  resolved <- .fsp_resolve_reporters(filtered$rows, raw$countries)
  containment <- .fsp_check_containment(resolved)
  out <- .fsp_finalize_production(
    resolved,
    include_unresolved = include_unresolved
  )
  attr(out, "non_mass_excluded") <- filtered$non_mass
  attr(out, "containment_overlaps") <- containment
  attr(out, "provenance") <- .fsp_provenance(
    dir = paths$dir,
    years = years,
    sources = sources,
    out = out,
    non_mass = filtered$non_mass
  )
  out
}

#' Map FAO FishStat Global Production rows to WHEP CBS fish items
#'
#' @description
#' Maps FishStat Global Production observations onto WHEP Commodity Balance
#' Sheet (CBS) fish items (`2761` through `2767`, `2769`, and `2775`) via the
#' verified FAO ISSCAAP concordance in
#' `inst/extdata/harmonization/fishstat_cbs_bridge.csv` (FAO Yearbook 2021
#' (published 2024), Annex A.8, \doi{10.4060/cc9523en}).
#'
#' Primary live-weight capture and aquaculture cover the nine primary CBS fish
#' and aquatic-plant items. Processed fish oils (`2781` Fish, Body Oil and
#' `2782` Fish, Liver Oil) are secondary products with no primary ISSCAAP
#' live-weight series. Non-food or out-of-CBS ISSCAAP groups (aquatic mammals
#' `61`-`64`, turtles `72`, crocodiles `73`, pearls and shells `81`, corals
#' `82`, and sponges `83`) are classified as `"held_scope"`. Any observation
#' whose ISSCAAP group is missing or absent from `bridge` is classified as
#' `"unmapped"` and triggers a `whep_fishstat_unmapped_species` warning.
#'
#' @param fishstat Data frame or tibble from [read_fishstat_production()] (or
#'   a compatible table with `value` and either `isscaap_group_name` or
#'   `isscaap_group`).
#' @param bridge Optional data frame overriding the default ISSCAAP-to-CBS
#'   bridge table (`inst/extdata/harmonization/fishstat_cbs_bridge.csv`).
#' @param aggregate Logical scalar. If `TRUE` (default), sums live-weight
#'   tonnes by `year`, `polity_code`, `coverage_status` (when present),
#'   `item_cbs_code`, `item_cbs_name`, and `mapping_status`, also reporting
#'   `capture_tonnes` and `aquaculture_tonnes` when `production_source` is
#'   present. If `FALSE`, keeps observation-level rows.
#' @param keep_unmapped Logical scalar. If `FALSE` (default), drops
#'   `"held_scope"` and `"unmapped"` rows from the returned tibble while
#'   recording them in `attr(result, "unmapped_report")`. If `TRUE`, retains
#'   all rows with `item_cbs_code = NA_integer_` for non-mapped rows.
#'
#' @return A tibble with `item_cbs_code`, `item_cbs_name`, `mapping_status`,
#'   and live-weight mass (`value`). Always carries an `unmapped_report`
#'   attribute summarizing every `"held_scope"` and `"unmapped"` ISSCAAP group
#'   (row counts and live-weight tonnes).
#'
#' @export
#'
#' @examples
#' prod_ex <- read_fishstat_production(example = TRUE)
#' mapped <- map_fishstat_to_cbs(prod_ex)
#' mapped
#' attr(mapped, "unmapped_report")
map_fishstat_to_cbs <- function(
  fishstat,
  bridge = NULL,
  aggregate = TRUE,
  keep_unmapped = FALSE
) {
  .fsp_validate_map_input(fishstat)
  bridge_tbl <- .fsp_load_bridge(bridge)
  joined <- .fsp_join_bridge(fishstat, bridge_tbl)
  unmapped_report <- .fsp_unmapped_summary(joined)
  .fsp_warn_unmapped(unmapped_report)
  out <- if (isTRUE(keep_unmapped)) {
    joined
  } else {
    dplyr::filter(joined, .data$mapping_status == "mapped")
  }
  if (isTRUE(aggregate)) {
    out <- .fsp_aggregate_cbs(out)
  }
  attr(out, "unmapped_report") <- unmapped_report
  out
}

#' Diagnose pre-1961 FishStat production against 1961 CBS/FBS anchors
#'
#' @description
#' Compares pre-1961 FAO FishStat live-weight production (default `1950:1960`)
#' against a 1961 CBS or FAOSTAT Food Balance Sheet (FBS) anchor table and an
#' optional pre-1961 proxy baseline (such as a supply-ratio or
#' population-scaled back-cast). Purely diagnostic: changes no published CBS
#' or production values (`whep#1577`).
#'
#' Reconciles `anchor_year` (`1961`) totals item by item, including processed
#' fish-oil items (`2781`, `2782`) when present in `cbs_anchor`, and resolves
#' pre-1961 historical polities (such as `USA-1867-1959` and `JPN-1945-1952`)
#' to their deterministic `anchor_year` successor in [polities] for baseline
#' comparison without overwriting each row's historical `polity_code`.
#'
#' @param fishstat_cbs Data frame or tibble of CBS-mapped FishStat live-weight
#'   production from [map_fishstat_to_cbs()], carrying `year`, `polity_code`,
#'   `item_cbs_code`, and `value` (tonnes live weight).
#' @param cbs_anchor Data frame or tibble of `anchor_year` CBS/FBS fish
#'   production carrying `year`, `polity_code`, `item_cbs_code`, and `value`
#'   (or `production`) in tonnes.
#' @param baseline Optional data frame or tibble of pre-1961 proxy/back-cast
#'   production (`year`, `polity_code`, `item_cbs_code`, `value` in tonnes).
#'   When `NULL` (default), constructs a constant `anchor_year` baseline by
#'   holding each `(polity_code, item_cbs_code)` at its `cbs_anchor` level
#'   across `pre_years`.
#' @param pre_years Integer vector of pre-1961 years to diagnose. Default
#'   `1950L:1960L`.
#' @param anchor_year Integer scalar reference year. Default `1961L`.
#' @param top_n Positive numeric scalar giving the maximum number of fishing
#'   polities returned in `by_polity` (`Inf` for all). Default `15L`.
#'
#' @return A named list of five tibbles:
#'   - `anchor_reconciliation`: per-CBS-item comparison of FishStat and
#'     `cbs_anchor` in `anchor_year`.
#'   - `by_year`: annual global live-weight totals across `c(pre_years,
#'     anchor_year)` comparing FishStat against `baseline`, with unresolved
#'     tonnage shown separately.
#'   - `by_item`: per-CBS-item comparison of pre-1961 FishStat totals and
#'     means against `baseline` and `anchor_year`.
#'   - `by_polity`: top `top_n` fishing polities comparing start, end, and
#'     pre-1961 cumulative FishStat production against `baseline` and
#'     `anchor_year`.
#'   - `summary`: one-row global summary with mass-conservation verification
#'     (`mass_conserved`).
#'
#' @export
#'
#' @examples
#' mapped <- map_fishstat_to_cbs(read_fishstat_production(example = TRUE))
#' cbs_1961 <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~value,
#'   1961L, "JPN-1952-2025", 2763L,          2733000,
#'   1961L, "PER-1942-2025", 2763L,          5200000,
#'   1961L, "USA-1959-2025", 2762L,          900000,
#'   1961L, "JPN-1952-2025", 2781L,          150000
#' )
#' diag <- diagnose_pre1961_fish_production(
#'   mapped,
#'   cbs_1961,
#'   pre_years = c(1950L, 1955L, 1960L),
#'   anchor_year = 1961L
#' )
#' diag$summary
# nolint start: object_length_linter.
diagnose_pre1961_fish_production <- function(
  # nolint end
  fishstat_cbs,
  cbs_anchor,
  baseline = NULL,
  pre_years = 1950L:1960L,
  anchor_year = 1961L,
  top_n = 15L
) {
  pre_years <- .fsp_validate_years(pre_years, "pre_years")
  anchor_year <- .fsp_validate_years(anchor_year, "anchor_year")
  if (length(anchor_year) != 1L) {
    cli::cli_abort(
      "{.arg anchor_year} must be a single integer year.",
      class = "whep_fishstat_diag_args"
    )
  }
  if (!is.numeric(top_n) || length(top_n) != 1L || is.na(top_n) || top_n < 1) {
    cli::cli_abort(
      "{.arg top_n} must be a single number >= 1 (or Inf).",
      class = "whep_fishstat_diag_args"
    )
  }
  fs_tbl <- .fsp_norm_diag_fs(fishstat_cbs)
  cbs_tbl <- .fsp_norm_diag_cbs(cbs_anchor, anchor_year, "cbs_anchor")
  base_info <- .fsp_build_baseline(baseline, cbs_tbl, pre_years, anchor_year)

  anchor_pols <- unique(c(cbs_tbl$polity_code, base_info$tbl$polity_code))
  fs_linked <- .fsp_attach_anchor_polity(fs_tbl, anchor_pols, anchor_year)

  anchor_rec <- .fsp_diag_anchor_item(fs_linked, cbs_tbl, anchor_year)
  by_year <- .fsp_diag_by_year(
    fs_linked,
    base_info$tbl,
    pre_years,
    anchor_year
  )
  by_item <- .fsp_diag_by_item(
    fs_linked,
    cbs_tbl,
    base_info$tbl,
    pre_years,
    anchor_year
  )
  by_polity <- .fsp_diag_by_polity(
    fs_linked,
    cbs_tbl,
    base_info$tbl,
    pre_years,
    anchor_year,
    top_n
  )
  summary_tbl <- .fsp_diag_summary(
    fs_linked,
    cbs_tbl,
    by_year,
    by_item,
    pre_years,
    anchor_year,
    base_info$mode
  )

  list(
    anchor_reconciliation = anchor_rec,
    by_year = by_year,
    by_item = by_item,
    by_polity = by_polity,
    summary = summary_tbl
  )
}

# Private helpers (.fsp_*) ---------------------------------------------------

.fsp_validate_years <- function(years, arg) {
  if (
    !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(abs(years) > .Machine$integer.max) ||
      any(years != floor(years))
  ) {
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty vector of whole calendar years.",
      class = "whep_fishstat_prod_invalid_years"
    )
  }
  sort(unique(as.integer(years)))
}

.fsp_validate_dir <- function(dir) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) {
    cli::cli_abort(
      c(
        "FishStat Global Production directory is not configured.",
        "i" = paste(
          "Download the official archive with",
          "{.code source('inst/scripts/download/",
          "download_fishstat_production.R');",
          "download_fishstat_production('<dest_dir>')}"
        ),
        "i" = paste(
          "Then set {.envvar WHEP_FISHSTAT_PROD_DIR} in {.file ~/.Renviron}",
          "to {.path <dest_dir>/FISHSTAT_PROD} or pass {.arg dir} explicitly."
        )
      ),
      class = "whep_fishstat_prod_dir_missing"
    )
  }
  if (!dir.exists(dir)) {
    cli::cli_abort(
      c(
        "FishStat Global Production directory does not exist: {.path {dir}}.",
        "i" = paste(
          "Run {.file inst/scripts/download/download_fishstat_production.R}",
          "and point {.envvar WHEP_FISHSTAT_PROD_DIR} to the extracted folder."
        )
      ),
      class = "whep_fishstat_prod_dir_missing"
    )
  }
  needed <- c(
    qty = "Global_production_quantity.csv",
    species = "CL_FI_SPECIES_GROUPS.csv",
    countries = "CL_FI_COUNTRY_GROUPS.csv"
  )
  paths <- stats::setNames(file.path(dir, needed), names(needed))
  missing <- needed[!file.exists(paths)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "FishStat Global Production directory is missing required CSV files.",
        "x" = "Missing in {.path {dir}}: {.val {unname(missing)}}."
      ),
      class = "whep_fishstat_prod_files_missing"
    )
  }
  c(list(dir = dir), as.list(paths))
}

.fsp_read_raw_tables <- function(paths, years = NULL) {
  qty_cols <- c(
    "COUNTRY.UN_CODE",
    "SPECIES.ALPHA_3_CODE",
    "AREA.CODE",
    "PRODUCTION_SOURCE_DET.CODE",
    "MEASURE",
    "STATUS"
  )
  qty <- data.table::fread(
    paths$qty,
    colClasses = list(character = qty_cols),
    showProgress = FALSE
  )
  species <- data.table::fread(
    paths$species,
    colClasses = "character",
    showProgress = FALSE
  )
  countries <- data.table::fread(
    paths$countries,
    colClasses = "character",
    showProgress = FALSE
  )
  .fsp_check_raw_schema(qty, species, countries)
  if (!is.null(years)) {
    qty <- qty[as.integer(qty[["PERIOD"]]) %in% years]
  }
  list(qty = qty, species = species, countries = countries)
}

.fsp_check_raw_schema <- function(qty, species, countries) {
  req_qty <- c(
    "COUNTRY.UN_CODE",
    "SPECIES.ALPHA_3_CODE",
    "AREA.CODE",
    "PRODUCTION_SOURCE_DET.CODE",
    "MEASURE",
    "PERIOD",
    "VALUE",
    "STATUS"
  )
  req_sp <- c("3A_Code", "Name_En", "ISSCAAP_Group_En")
  req_cty <- c("UN_Code", "Identifier", "ISO3_Code", "Name_En")
  miss_qty <- setdiff(req_qty, names(qty))
  miss_sp <- setdiff(req_sp, names(species))
  miss_cty <- setdiff(req_cty, names(countries))
  if (length(miss_qty) > 0L || length(miss_sp) > 0L || length(miss_cty) > 0L) {
    cli::cli_abort(
      c(
        "FishStat Global Production CSV schema is incomplete.",
        if (length(miss_qty) > 0L) {
          c("x" = "Quantity CSV missing: {.val {miss_qty}}.")
        },
        if (length(miss_sp) > 0L) {
          c("x" = "Species CSV missing: {.val {miss_sp}}.")
        },
        if (length(miss_cty) > 0L) {
          c("x" = "Country CSV missing: {.val {miss_cty}}.")
        }
      ),
      class = "whep_fishstat_prod_schema"
    )
  }
  if (nrow(qty) > 0L) {
    key_cols <- c(
      "COUNTRY.UN_CODE",
      "SPECIES.ALPHA_3_CODE",
      "AREA.CODE",
      "PRODUCTION_SOURCE_DET.CODE",
      "MEASURE",
      "PERIOD"
    )
    if (anyDuplicated(qty[, key_cols, with = FALSE]) > 0L) {
      cli::cli_abort(
        paste(
          "FishStat Global Production contains duplicate",
          "country-species-area-source-measure-period rows."
        ),
        class = "whep_fishstat_prod_schema"
      )
    }
  }
  invisible(NULL)
}

.fsp_filter_mass_and_source <- function(qty, species, sources) {
  known_measures <- c("Q_tlw", "Q_no_1")
  bad_meas <- setdiff(unique(qty[["MEASURE"]]), known_measures)
  if (length(bad_meas) > 0L) {
    cli::cli_abort(
      c(
        "FishStat Global Production contains unsupported MEASURE codes.",
        "x" = "Unexpected measure{?s}: {.val {bad_meas}}.",
        "i" = "Supported measures are {.val Q_tlw} and {.val Q_no_1}."
      ),
      class = "whep_fishstat_prod_measure"
    )
  }
  det_map <- c(
    CAPTURE = "capture",
    FRESHWATER = "aquaculture",
    BRACKISHWATER = "aquaculture",
    MARINE = "aquaculture"
  )
  bad_src <- setdiff(
    unique(qty[["PRODUCTION_SOURCE_DET.CODE"]]),
    names(det_map)
  )
  if (length(bad_src) > 0L) {
    cli::cli_abort(
      c(
        "FishStat Global Production contains unknown source codes.",
        "x" = "Unexpected code{?s}: {.val {bad_src}}."
      ),
      class = "whep_fishstat_prod_schema"
    )
  }

  sp_tbl <- tibble::as_tibble(species) |>
    dplyr::transmute(
      species_code = stringr::str_trim(.data$`3A_Code`),
      species_name = dplyr::na_if(stringr::str_trim(.data$Name_En), ""),
      isscaap_group_name = dplyr::na_if(
        stringr::str_trim(.data$ISSCAAP_Group_En),
        ""
      )
    ) |>
    dplyr::distinct(.data$species_code, .keep_all = TRUE)

  qty_tbl <- tibble::as_tibble(qty) |>
    dplyr::transmute(
      year = as.integer(.data$PERIOD),
      reporter_code = .fsp_pad_un_code(.data$COUNTRY.UN_CODE),
      species_code = stringr::str_trim(.data$SPECIES.ALPHA_3_CODE),
      fishing_area_code = stringr::str_trim(.data$AREA.CODE),
      production_source = unname(det_map[.data$PRODUCTION_SOURCE_DET.CODE]),
      production_source_detail = tolower(.data$PRODUCTION_SOURCE_DET.CODE),
      source_measure = .data$MEASURE,
      source_flag = .data$STATUS,
      value = as.numeric(.data$VALUE)
    ) |>
    dplyr::left_join(
      sp_tbl,
      by = "species_code",
      relationship = "many-to-one"
    )

  non_mass <- qty_tbl |>
    dplyr::filter(.data$source_measure != "Q_tlw") |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      sum_count = sum(.data$value, na.rm = TRUE),
      .by = c("source_measure", "isscaap_group_name")
    ) |>
    dplyr::arrange(.data$source_measure, .data$isscaap_group_name)

  kept <- qty_tbl |>
    dplyr::filter(
      .data$source_measure == "Q_tlw",
      .data$production_source %in% sources
    )

  list(rows = kept, non_mass = non_mass)
}

.fsp_pad_un_code <- function(codes) {
  nums <- suppressWarnings(as.integer(stringr::str_trim(as.character(codes))))
  if (anyNA(nums)) {
    cli::cli_abort(
      "FishStat reporter UN codes must be non-missing integers.",
      class = "whep_fishstat_prod_schema"
    )
  }
  sprintf("%03d", nums)
}

.fsp_resolve_reporters <- function(rows, countries) {
  if (nrow(rows) == 0L) {
    return(dplyr::mutate(
      rows,
      reporter_name = character(),
      area_code = integer(),
      polity_code = character(),
      coverage_status = character(),
      polity_source = character()
    ))
  }
  rep_codes <- unique(rows$reporter_code)
  reporters <- .fsp_reporter_areas(countries, rep_codes)
  missing_rep <- setdiff(rep_codes, reporters$reporter_code)
  if (length(missing_rep) > 0L) {
    cli::cli_abort(
      c(
        "FishStat Global Production names reporters absent from country list.",
        "x" = "Reporter code{?s}: {.val {missing_rep}}."
      ),
      class = "whep_fishstat_prod_schema"
    )
  }
  joined <- rows |>
    dplyr::left_join(
      reporters,
      by = "reporter_code",
      relationship = "many-to-one"
    )
  resolved <- .fsp_resolve_polities(joined)
  .fsp_check_polity_overlap(resolved)
  resolved
}

# Build verified FishStat reporter-to-FAOSTAT area adapter.
# Reuses `.fishstat_area_overrides()` (286->279 CUW, 290->277 SSD, 298->276
# SDN) and nulls out Zanzibar (UN_Code "836", ISO3 "EAZ") whose FAO codelist
# Identifier 276 collides with FAOSTAT Sudan (SDN) before running the strict
# `.check_fishstat_area_iso3()` clash guard.
.fsp_reporter_areas <- function(countries, reporter_codes) {
  overrides <- .fishstat_area_overrides()
  areas <- tibble::as_tibble(countries) |>
    dplyr::transmute(
      reporter_code = .fsp_pad_un_code(.data$UN_Code),
      reporter_iso3c = dplyr::na_if(
        stringr::str_trim(as.character(.data$ISO3_Code)),
        ""
      ),
      raw_id = suppressWarnings(as.integer(.data$Identifier)),
      reporter_name = dplyr::na_if(
        stringr::str_trim(as.character(.data$Name_En)),
        ""
      )
    ) |>
    dplyr::distinct(.data$reporter_code, .keep_all = TRUE) |>
    dplyr::filter(.data$reporter_code %in% reporter_codes) |>
    dplyr::left_join(
      overrides,
      by = c(raw_id = "fishstat_identifier"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      area_code = dplyr::case_when(
        .data$reporter_code == "836" ~ NA_integer_,
        !is.na(.data$faostat_area_code) ~ .data$faostat_area_code,
        .default = .data$raw_id
      )
    ) |>
    dplyr::select(
      "reporter_code",
      "reporter_iso3c",
      "area_code",
      "reporter_name"
    )
  .check_fishstat_area_iso3(areas)
}

# Resolve each (area_code, reporter_name, year) to its year-true WHEP polity.
# Step 1: Boundary-1 FAOSTAT area crosswalk (`add_polity_code(backcast_anchor
#   = -Inf)`), accepting only `matched` / `manual` live-polity hits.
# Step 2 (Policy 1): Direct `resolve_polity_label(source = "fishstat",
#   back_cast = FALSE)` against `whep::polities` and
#   `whep::polity_label_aliases` for non-FAOSTAT territories (`area_unresolved`)
#   and observations outside FAOSTAT's live crosswalk spans (`polity_not_live`,
#   including pre-1961 colonial periods and post-1960 trust territories such as
#   `CAR-1945-1978` and `MNP-1899-1986`).
.fsp_resolve_polities <- function(rows) {
  keys <- rows |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::distinct(.data$area_code, .data$year)

  if (nrow(keys) > 0L) {
    resolved_area <- add_polity_code(keys, backcast_anchor = -Inf) |>
      dplyr::transmute(
        .data$area_code,
        .data$year,
        polity_code = dplyr::if_else(
          .data$mapping_status %in% c("matched", "manual"),
          .data$polity_code,
          NA_character_
        ),
        coverage_status = dplyr::case_when(
          .data$mapping_status %in% c("matched", "manual") ~ "adopted",
          is.na(.data$mapping_status) |
            .data$mapping_status == "unmapped" ~ "area_unresolved",
          .default = "polity_not_live"
        )
      )
    out <- rows |>
      dplyr::left_join(
        resolved_area,
        by = c("area_code", "year"),
        relationship = "many-to-one"
      ) |>
      dplyr::mutate(
        coverage_status = dplyr::coalesce(
          .data$coverage_status,
          "area_unresolved"
        )
      )
  } else {
    out <- dplyr::mutate(
      rows,
      polity_code = NA_character_,
      coverage_status = "area_unresolved"
    )
  }

  out <- dplyr::mutate(
    out,
    polity_source = dplyr::if_else(
      .data$coverage_status == "adopted",
      "area_crosswalk",
      "unresolved"
    )
  )

  .fsp_apply_label_fallback(out)
}

.fsp_apply_label_fallback <- function(rows) {
  need <- rows$coverage_status %in%
    c("area_unresolved", "polity_not_live") &
    !is.na(rows$reporter_name)
  if (!any(need)) {
    return(rows)
  }
  uniq <- rows[need, c("reporter_name", "year"), drop = FALSE] |>
    dplyr::distinct(.data$reporter_name, .data$year)
  uniq$label_polity <- resolve_polity_label(
    uniq$reporter_name,
    source = "fishstat",
    year = uniq$year,
    back_cast = FALSE
  )
  hits <- uniq[!is.na(uniq$label_polity), , drop = FALSE]
  if (nrow(hits) == 0L) {
    return(rows)
  }
  rows <- rows |>
    dplyr::left_join(
      hits,
      by = c("reporter_name", "year"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      use_label = need & !is.na(.data$label_polity),
      polity_code = dplyr::if_else(
        .data$use_label,
        .data$label_polity,
        .data$polity_code
      ),
      coverage_status = dplyr::if_else(
        .data$use_label,
        "adopted",
        .data$coverage_status
      ),
      polity_source = dplyr::if_else(
        .data$use_label,
        "polity_label",
        .data$polity_source
      )
    ) |>
    dplyr::select(-"label_polity", -"use_label")
  rows
}

.fsp_check_polity_overlap <- function(rows) {
  shared <- rows |>
    dplyr::filter(
      .data$coverage_status == "adopted",
      !is.na(.data$value),
      .data$value != 0
    ) |>
    dplyr::distinct(.data$polity_code, .data$year, .data$reporter_code) |>
    dplyr::filter(dplyr::n() > 1L, .by = c("polity_code", "year"))
  if (nrow(shared) > 0L) {
    labels <- unique(paste0(shared$polity_code, " (", shared$year, ")"))
    cli::cli_abort(
      c(
        "Multiple FishStat reporters resolve to one polity in one year.",
        "x" = "{labels}."
      ),
      class = "whep_fishstat_double_count"
    )
  }
  invisible(rows)
}

.fsp_check_containment <- function(
  rows,
  containment = whep::polity_containment
) {
  empty <- tibble::tibble(
    member_reporter = character(),
    member_polity = character(),
    container_reporter = character(),
    container_polity = character(),
    year = integer()
  )
  live <- rows |>
    dplyr::filter(
      .data$coverage_status == "adopted",
      !is.na(.data$value),
      .data$value != 0
    ) |>
    dplyr::distinct(.data$reporter_code, .data$polity_code, .data$year)
  if (nrow(live) == 0L || nrow(containment) == 0L) {
    return(empty)
  }
  edges <- tibble::as_tibble(containment) |>
    dplyr::select(
      member_polity = "member_code",
      container_polity = "container_code",
      "start_year",
      "end_year"
    ) |>
    .fishstat_transitive_edges()
  live_yr <- dplyr::mutate(live, member_polity = .data$polity_code)
  containers <- dplyr::transmute(
    live,
    container_reporter = .data$reporter_code,
    container_polity = .data$polity_code,
    year = .data$year
  )
  nested <- live_yr |>
    dplyr::inner_join(
      edges,
      by = "member_polity",
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$year >= .data$start_year,
      .data$year < .data$end_year
    ) |>
    dplyr::inner_join(
      containers,
      by = c("container_polity", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::anti_join(
      .fishstat_excluded_members(),
      by = c(
        reporter_code = "member_code",
        container_reporter = "container_code"
      )
    ) |>
    dplyr::transmute(
      member_reporter = .data$reporter_code,
      member_polity = .data$member_polity,
      container_reporter = .data$container_reporter,
      container_polity = .data$container_polity,
      year = .data$year
    ) |>
    dplyr::arrange(.data$year, .data$container_polity, .data$member_polity)

  if (nrow(nested) > 0L) {
    pairs <- unique(paste0(
      nested$member_polity,
      " in ",
      nested$container_polity,
      " (",
      nested$year,
      ")"
    ))
    cli::cli_warn(
      c(
        "FishStat production reports both a container and a nested polity.",
        "x" = "{pairs}.",
        "i" = "Inspect {.code attr(x, 'containment_overlaps')} before summing."
      ),
      class = "whep_fishstat_containment_overlap"
    )
  }
  nested
}

.fsp_finalize_production <- function(rows, include_unresolved) {
  if (!isTRUE(include_unresolved)) {
    held <- dplyr::filter(rows, .data$coverage_status != "adopted")
    if (nrow(held) > 0L) {
      .fsp_warn_dropped_unresolved(held)
    }
    rows <- dplyr::filter(rows, .data$coverage_status == "adopted")
  }
  rows |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      coverage_status = .data$coverage_status,
      polity_source = .data$polity_source,
      reporter_code = .data$reporter_code,
      reporter_name = .data$reporter_name,
      species_code = .data$species_code,
      species_name = .data$species_name,
      isscaap_group_name = .data$isscaap_group_name,
      fishing_area_code = .data$fishing_area_code,
      production_source = .data$production_source,
      production_source_detail = .data$production_source_detail,
      value = .data$value,
      unit = "tonnes_live_weight",
      source_measure = .data$source_measure,
      source_flag = .data$source_flag,
      source = "fishstat_global_production",
      method_fish_prod = "fishstat_live_weight"
    ) |>
    dplyr::arrange(
      .data$year,
      .data$reporter_code,
      .data$species_code,
      .data$fishing_area_code,
      .data$production_source_detail
    )
}

.fsp_warn_dropped_unresolved <- function(held) {
  by_rep <- split(held, held$reporter_code)
  labels <- vapply(
    by_rep,
    function(g) {
      paste0(
        g$reporter_code[[1L]],
        " (",
        g$coverage_status[[1L]],
        ", ",
        min(g$year),
        "-",
        max(g$year),
        ", ",
        format(round(sum(g$value, na.rm = TRUE)), big.mark = ","),
        " t)"
      )
    },
    character(1L)
  )
  cli::cli_warn(
    c(
      "Dropped FishStat production rows with no live WHEP polity.",
      "x" = "{unname(labels)}."
    ),
    class = "whep_fishstat_unadopted"
  )
}

.fsp_provenance <- function(dir, years, sources, out, non_mass) {
  unres <- out$coverage_status != "adopted"
  list(
    source = "FAO FishStat Global Production",
    dir = dir,
    years_requested = years,
    years_present = if (nrow(out) > 0L) range(out$year) else integer(),
    sources = sources,
    weight_basis = "live_weight",
    kept_rows = nrow(out),
    excluded_non_mass_rows = sum(non_mass$n_rows),
    excluded_measures = unique(non_mass$source_measure),
    unresolved_rows = sum(unres),
    unresolved_tonnes = sum(out$value[unres], na.rm = TRUE)
  )
}

.fsp_norm_isscaap <- function(x) {
  cleaned <- stringr::str_replace_all(as.character(x), "[^A-Za-z0-9]+", " ")
  dplyr::na_if(tolower(stringr::str_squish(cleaned)), "")
}

.fsp_validate_map_input <- function(fishstat) {
  if (!is.data.frame(fishstat)) {
    cli::cli_abort(
      "{.arg fishstat} must be a data frame or tibble.",
      class = "whep_fishstat_map_schema"
    )
  }
  has_key <- rlang::has_name(fishstat, "isscaap_group_name") ||
    rlang::has_name(fishstat, "isscaap_group")
  if (!has_key || !rlang::has_name(fishstat, "value")) {
    cli::cli_abort(
      paste(
        "{.arg fishstat} requires {.col value} and either",
        "{.col isscaap_group_name} or {.col isscaap_group}."
      ),
      class = "whep_fishstat_map_schema"
    )
  }
  invisible(fishstat)
}

.fsp_load_bridge <- function(bridge) {
  if (is.null(bridge)) {
    path <- system.file(
      "extdata",
      "harmonization",
      "fishstat_cbs_bridge.csv",
      package = "whep"
    )
    if (!nzchar(path) || !file.exists(path)) {
      cli::cli_abort(
        "Package file {.file fishstat_cbs_bridge.csv} is missing.",
        class = "whep_fishstat_map_bridge"
      )
    }
    bridge <- utils::read.csv(path, stringsAsFactors = FALSE)
  }
  req <- c("isscaap_group", "isscaap_description", "item_cbs_code")
  if (!is.data.frame(bridge) || !all(rlang::has_name(bridge, req))) {
    cli::cli_abort(
      "{.arg bridge} requires columns {.val {req}}.",
      class = "whep_fishstat_map_bridge"
    )
  }
  tbl <- tibble::as_tibble(bridge) |>
    ensure_columns(tibble::tibble(classification_status = character())) |>
    dplyr::transmute(
      isscaap_group = as.integer(.data$isscaap_group),
      isscaap_description = as.character(.data$isscaap_description),
      isscaap_key = .fsp_norm_isscaap(.data$isscaap_description),
      item_cbs_code = suppressWarnings(as.integer(
        dplyr::na_if(as.character(.data$item_cbs_code), "")
      )),
      bridge_status = dplyr::coalesce(
        .data$classification_status,
        dplyr::if_else(is.na(.data$item_cbs_code), "held_scope", "classified")
      )
    )
  if (
    anyNA(tbl$isscaap_group) ||
      anyNA(tbl$isscaap_key) ||
      anyDuplicated(tbl$isscaap_group) > 0L ||
      anyDuplicated(tbl$isscaap_key) > 0L
  ) {
    cli::cli_abort(
      paste(
        "{.arg bridge} must have unique non-missing ISSCAAP groups",
        "and descriptions."
      ),
      class = "whep_fishstat_map_bridge"
    )
  }
  valid_cbs <- as.integer(whep::items_cbs$item_cbs_code)
  bad_cbs <- setdiff(stats::na.omit(tbl$item_cbs_code), valid_cbs)
  if (length(bad_cbs) > 0L) {
    cli::cli_abort(
      c(
        "{.arg bridge} contains CBS item codes absent from {.obj items_cbs}.",
        "x" = "Unknown item code{?s}: {.val {bad_cbs}}."
      ),
      class = "whep_fishstat_map_bridge"
    )
  }
  cbs_names <- tibble::as_tibble(whep::items_cbs) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs_name = as.character(.data$item_cbs_name)
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE)
  dplyr::left_join(
    tbl,
    cbs_names,
    by = "item_cbs_code",
    relationship = "many-to-one"
  )
}

.fsp_join_bridge <- function(fishstat, bridge_tbl) {
  df <- tibble::as_tibble(fishstat)
  if (rlang::has_name(df, "isscaap_group")) {
    df <- dplyr::mutate(df, isscaap_group = as.integer(.data$isscaap_group))
    joined <- dplyr::left_join(
      df,
      dplyr::select(
        bridge_tbl,
        "isscaap_group",
        "isscaap_description",
        "item_cbs_code",
        "item_cbs_name",
        "bridge_status"
      ),
      by = "isscaap_group",
      relationship = "many-to-one",
      na_matches = "never"
    )
    if (!rlang::has_name(joined, "isscaap_group_name")) {
      joined$isscaap_group_name <- joined$isscaap_description
    }
  } else {
    df <- dplyr::mutate(
      df,
      isscaap_key = .fsp_norm_isscaap(.data$isscaap_group_name)
    )
    joined <- dplyr::left_join(
      df,
      dplyr::select(
        bridge_tbl,
        "isscaap_key",
        "isscaap_group",
        "item_cbs_code",
        "item_cbs_name",
        "bridge_status"
      ),
      by = "isscaap_key",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
      dplyr::select(-"isscaap_key")
  }
  joined |>
    dplyr::mutate(
      mapping_status = dplyr::case_when(
        .data$bridge_status == "classified" &
          !is.na(.data$item_cbs_code) ~ "mapped",
        .data$bridge_status == "held_scope" ~ "held_scope",
        .default = "unmapped"
      ),
      item_cbs_code = dplyr::if_else(
        .data$mapping_status == "mapped",
        .data$item_cbs_code,
        NA_integer_
      ),
      item_cbs_name = dplyr::if_else(
        .data$mapping_status == "mapped",
        .data$item_cbs_name,
        NA_character_
      )
    ) |>
    dplyr::select(-dplyr::any_of(c("bridge_status", "isscaap_description")))
}

.fsp_unmapped_summary <- function(joined) {
  sub <- dplyr::filter(joined, .data$mapping_status != "mapped")
  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      mapping_status = character(),
      isscaap_group = integer(),
      isscaap_group_name = character(),
      n_rows = integer(),
      tonnes = numeric()
    ))
  }
  sub |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      tonnes = sum(.data$value, na.rm = TRUE),
      .by = c("mapping_status", "isscaap_group", "isscaap_group_name")
    ) |>
    dplyr::arrange(.data$mapping_status, dplyr::desc(.data$tonnes))
}

.fsp_warn_unmapped <- function(report) {
  unmapped <- dplyr::filter(report, .data$mapping_status == "unmapped")
  if (nrow(unmapped) == 0L) {
    return(invisible(NULL))
  }
  labels <- paste0(
    dplyr::coalesce(unmapped$isscaap_group_name, "<missing ISSCAAP>"),
    " (",
    unmapped$n_rows,
    " row",
    ifelse(unmapped$n_rows == 1L, "", "s"),
    ", ",
    format(round(unmapped$tonnes), big.mark = ","),
    " t)"
  )
  cli::cli_warn(
    c(
      "FishStat production contains species groups absent from the CBS bridge.",
      "x" = "{labels}.",
      "i" = "Inspect {.code attr(x, 'unmapped_report')} for full details."
    ),
    class = "whep_fishstat_unmapped_species"
  )
  invisible(NULL)
}

.fsp_aggregate_cbs <- function(tbl) {
  if (!rlang::has_name(tbl, "year") || !rlang::has_name(tbl, "polity_code")) {
    return(tbl)
  }
  grp_cols <- intersect(
    c(
      "year",
      "polity_code",
      "coverage_status",
      "item_cbs_code",
      "item_cbs_name",
      "mapping_status"
    ),
    names(tbl)
  )
  has_src <- rlang::has_name(tbl, "production_source")
  if (has_src) {
    out <- tbl |>
      dplyr::summarise(
        capture_tonnes = sum(
          .data$value[.data$production_source == "capture"],
          na.rm = TRUE
        ),
        aquaculture_tonnes = sum(
          .data$value[.data$production_source == "aquaculture"],
          na.rm = TRUE
        ),
        value = sum(.data$value, na.rm = TRUE),
        n_obs = dplyr::n(),
        .by = dplyr::all_of(grp_cols)
      ) |>
      dplyr::relocate("value", .before = "capture_tonnes")
  } else {
    out <- tbl |>
      dplyr::summarise(
        value = sum(.data$value, na.rm = TRUE),
        n_obs = dplyr::n(),
        .by = dplyr::all_of(grp_cols)
      )
  }
  out |>
    dplyr::mutate(
      unit = "tonnes_live_weight",
      source = "fishstat_global_production",
      method_fish_prod = "fishstat_live_weight"
    ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
}

.fsp_norm_diag_fs <- function(df) {
  req <- c("year", "polity_code", "item_cbs_code", "value")
  if (!is.data.frame(df) || !all(rlang::has_name(df, req))) {
    cli::cli_abort(
      "{.arg fishstat_cbs} requires columns {.val {req}}.",
      class = "whep_fishstat_diag_schema"
    )
  }
  tbl <- tibble::as_tibble(df)
  if (rlang::has_name(tbl, "mapping_status")) {
    tbl <- dplyr::filter(tbl, .data$mapping_status == "mapped")
  }
  has_cov <- rlang::has_name(tbl, "coverage_status")
  tbl |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      coverage_status = if (has_cov) {
        as.character(.data$coverage_status)
      } else {
        dplyr::if_else(is.na(.data$polity_code), "area_unresolved", "adopted")
      },
      item_cbs_code = as.integer(.data$item_cbs_code),
      value = as.numeric(.data$value)
    ) |>
    dplyr::filter(!is.na(.data$item_cbs_code), !is.na(.data$year))
}

.fsp_norm_diag_cbs <- function(df, years_keep, arg) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame or tibble.",
      class = "whep_fishstat_diag_schema"
    )
  }
  val_col <- if (rlang::has_name(df, "value")) {
    "value"
  } else if (rlang::has_name(df, "production")) {
    "production"
  } else {
    NA_character_
  }
  req <- c("year", "polity_code", "item_cbs_code")
  if (is.na(val_col) || !all(rlang::has_name(df, req))) {
    cli::cli_abort(
      paste(
        "{.arg {arg}} requires columns {.val {req}} plus",
        "{.col value} or {.col production}."
      ),
      class = "whep_fishstat_diag_schema"
    )
  }
  tibble::as_tibble(df) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      value = as.numeric(.data[[val_col]])
    ) |>
    dplyr::filter(
      .data$year %in% years_keep,
      !is.na(.data$polity_code),
      !is.na(.data$item_cbs_code)
    ) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "item_cbs_code")
    )
}

.fsp_build_baseline <- function(baseline, cbs_tbl, pre_years, anchor_year) {
  if (!is.null(baseline)) {
    tbl <- .fsp_norm_diag_cbs(
      baseline,
      c(pre_years, anchor_year),
      "baseline"
    )
    return(list(tbl = tbl, mode = "supplied_baseline"))
  }
  all_yrs <- sort(unique(c(pre_years, anchor_year)))
  anchor_rows <- dplyr::filter(cbs_tbl, .data$year == anchor_year)
  if (nrow(anchor_rows) == 0L) {
    empty <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      value = numeric()
    )
    return(list(tbl = empty, mode = "constant_anchor"))
  }
  expanded <- purrr::map(all_yrs, function(yr) {
    dplyr::mutate(anchor_rows, year = yr)
  }) |>
    dplyr::bind_rows()
  list(tbl = expanded, mode = "constant_anchor")
}

# Walk deterministic whep::polities lineage from a pre-1961 polity forward to
# its anchor_year polity (for example USA-1867-1959 -> USA-1959-2025,
# JPN-1945-1952 -> JPN-1952-2025, VNM-1887-1954 -> F237-1954-1975).
.fsp_attach_anchor_polity <- function(fs_tbl, anchor_pols, anchor_year) {
  pol_df <- as.data.frame(
    whep::polities[, c(
      "polity_code",
      "start_year",
      "end_year",
      "predecessor",
      "successor"
    )]
  )
  obs_pols <- unique(stats::na.omit(fs_tbl$polity_code))
  mapped <- vapply(
    obs_pols,
    .fsp_walk_to_anchor,
    character(1L),
    anchor_pols = anchor_pols,
    anchor_year = anchor_year,
    pol_df = pol_df
  )
  idx <- match(fs_tbl$polity_code, obs_pols)
  fs_tbl$anchor_polity_code <- ifelse(
    is.na(idx),
    NA_character_,
    unname(mapped[idx])
  )
  fs_tbl
}

.fsp_walk_to_anchor <- function(code, anchor_pols, anchor_year, pol_df) {
  if (code %in% anchor_pols) {
    return(code)
  }
  cur <- code
  for (step in seq_len(6L)) {
    row_i <- match(cur, pol_df$polity_code)
    if (is.na(row_i)) {
      return(code)
    }
    succ <- pol_df$successor[[row_i]]
    if (!is.na(succ) && nzchar(succ) && !grepl(";", succ, fixed = TRUE)) {
      nxt <- trimws(succ)
      if (nxt %in% anchor_pols) {
        return(nxt)
      }
      cur <- nxt
      next
    }
    # Handle cases such as F237-1954-1975 naming VNM-1887-1954 as predecessor.
    rev_hits <- pol_df$polity_code[
      !is.na(pol_df$predecessor) &
        pol_df$predecessor == cur &
        pol_df$polity_code %in% anchor_pols &
        pol_df$start_year <= anchor_year &
        pol_df$end_year >= anchor_year
    ]
    if (length(rev_hits) == 1L) {
      return(rev_hits[[1L]])
    }
    return(code)
  }
  code
}

.fsp_cbs_item_names <- function(codes) {
  ref <- whep::items_cbs
  idx <- match(as.integer(codes), as.integer(ref$item_cbs_code))
  as.character(ref$item_cbs_name[idx])
}

.fsp_diag_anchor_item <- function(fs_linked, cbs_tbl, anchor_year) {
  fs_a <- fs_linked |>
    dplyr::filter(.data$year == anchor_year) |>
    dplyr::summarise(
      fishstat_tonnes = sum(.data$value, na.rm = TRUE),
      in_fishstat_polities = dplyr::n_distinct(
        stats::na.omit(.data$anchor_polity_code[.data$value > 0])
      ),
      .by = "item_cbs_code"
    )
  cbs_a <- cbs_tbl |>
    dplyr::filter(.data$year == anchor_year) |>
    dplyr::summarise(
      cbs_anchor_tonnes = sum(.data$value, na.rm = TRUE),
      in_cbs_polities = dplyr::n_distinct(.data$polity_code[.data$value > 0]),
      .by = "item_cbs_code"
    )
  dplyr::full_join(fs_a, cbs_a, by = "item_cbs_code") |>
    dplyr::mutate(
      year = anchor_year,
      item_cbs_name = .fsp_cbs_item_names(.data$item_cbs_code),
      fishstat_tonnes = dplyr::coalesce(.data$fishstat_tonnes, 0),
      cbs_anchor_tonnes = dplyr::coalesce(.data$cbs_anchor_tonnes, 0),
      in_fishstat_polities = dplyr::coalesce(.data$in_fishstat_polities, 0L),
      in_cbs_polities = dplyr::coalesce(.data$in_cbs_polities, 0L),
      diff_tonnes = .data$fishstat_tonnes - .data$cbs_anchor_tonnes,
      ratio_fishstat_to_cbs = dplyr::if_else(
        .data$cbs_anchor_tonnes > 0,
        .data$fishstat_tonnes / .data$cbs_anchor_tonnes,
        NA_real_
      )
    ) |>
    dplyr::arrange(.data$item_cbs_code) |>
    dplyr::select(
      "item_cbs_code",
      "item_cbs_name",
      "year",
      "fishstat_tonnes",
      "cbs_anchor_tonnes",
      "diff_tonnes",
      "ratio_fishstat_to_cbs",
      "in_fishstat_polities",
      "in_cbs_polities"
    )
}

.fsp_diag_by_year <- function(fs_linked, base_tbl, pre_years, anchor_year) {
  all_yrs <- sort(unique(c(pre_years, anchor_year)))
  fs_y <- fs_linked |>
    dplyr::filter(.data$year %in% all_yrs) |>
    dplyr::summarise(
      fishstat_tonnes = sum(.data$value, na.rm = TRUE),
      unresolved_tonnes = sum(
        .data$value[.data$coverage_status != "adopted"],
        na.rm = TRUE
      ),
      n_adopted_polities = dplyr::n_distinct(
        stats::na.omit(.data$polity_code[
          .data$coverage_status == "adopted" & .data$value > 0
        ])
      ),
      .by = "year"
    )
  base_y <- base_tbl |>
    dplyr::filter(.data$year %in% all_yrs) |>
    dplyr::summarise(
      baseline_tonnes = sum(.data$value, na.rm = TRUE),
      .by = "year"
    )
  grid <- tibble::tibble(year = all_yrs) |>
    dplyr::left_join(fs_y, by = "year") |>
    dplyr::left_join(base_y, by = "year") |>
    dplyr::mutate(
      fishstat_tonnes = dplyr::coalesce(.data$fishstat_tonnes, 0),
      baseline_tonnes = dplyr::coalesce(.data$baseline_tonnes, 0),
      unresolved_tonnes = dplyr::coalesce(.data$unresolved_tonnes, 0),
      n_adopted_polities = dplyr::coalesce(.data$n_adopted_polities, 0L),
      diff_tonnes = .data$fishstat_tonnes - .data$baseline_tonnes,
      ratio_to_baseline = dplyr::if_else(
        .data$baseline_tonnes > 0,
        .data$fishstat_tonnes / .data$baseline_tonnes,
        NA_real_
      )
    )
  anchor_tot <- grid$fishstat_tonnes[grid$year == anchor_year]
  anchor_val <- if (length(anchor_tot) == 1L && anchor_tot > 0) {
    anchor_tot
  } else {
    NA_real_
  }
  dplyr::mutate(
    grid,
    ratio_to_anchor_fishstat = .data$fishstat_tonnes / anchor_val
  )
}

.fsp_diag_by_item <- function(
  fs_linked,
  cbs_tbl,
  base_tbl,
  pre_years,
  anchor_year
) {
  n_pre <- length(pre_years)
  start_yr <- min(pre_years)
  end_yr <- max(pre_years)

  fs_pre <- fs_linked |>
    dplyr::filter(.data$year %in% pre_years) |>
    dplyr::summarise(
      fishstat_pre_total_t = sum(.data$value, na.rm = TRUE),
      fishstat_start_t = sum(.data$value[.data$year == start_yr], na.rm = TRUE),
      fishstat_end_t = sum(.data$value[.data$year == end_yr], na.rm = TRUE),
      .by = "item_cbs_code"
    )
  fs_anc <- fs_linked |>
    dplyr::filter(.data$year == anchor_year) |>
    dplyr::summarise(
      fishstat_anchor_t = sum(.data$value, na.rm = TRUE),
      .by = "item_cbs_code"
    )
  cbs_anc <- cbs_tbl |>
    dplyr::filter(.data$year == anchor_year) |>
    dplyr::summarise(
      cbs_anchor_t = sum(.data$value, na.rm = TRUE),
      .by = "item_cbs_code"
    )
  base_pre <- base_tbl |>
    dplyr::filter(.data$year %in% pre_years) |>
    dplyr::summarise(
      baseline_pre_total_t = sum(.data$value, na.rm = TRUE),
      .by = "item_cbs_code"
    )

  codes <- sort(unique(c(
    fs_pre$item_cbs_code,
    fs_anc$item_cbs_code,
    cbs_anc$item_cbs_code,
    base_pre$item_cbs_code
  )))
  tibble::tibble(item_cbs_code = codes) |>
    dplyr::left_join(fs_pre, by = "item_cbs_code") |>
    dplyr::left_join(base_pre, by = "item_cbs_code") |>
    dplyr::left_join(fs_anc, by = "item_cbs_code") |>
    dplyr::left_join(cbs_anc, by = "item_cbs_code") |>
    dplyr::mutate(
      item_cbs_name = .fsp_cbs_item_names(.data$item_cbs_code),
      fishstat_pre_total_t = dplyr::coalesce(.data$fishstat_pre_total_t, 0),
      fishstat_pre_mean_t = .data$fishstat_pre_total_t / n_pre,
      baseline_pre_total_t = dplyr::coalesce(.data$baseline_pre_total_t, 0),
      baseline_pre_mean_t = .data$baseline_pre_total_t / n_pre,
      diff_pre_total_t = .data$fishstat_pre_total_t -
        .data$baseline_pre_total_t,
      ratio_pre_to_baseline = dplyr::if_else(
        .data$baseline_pre_total_t > 0,
        .data$fishstat_pre_total_t / .data$baseline_pre_total_t,
        NA_real_
      ),
      fishstat_anchor_t = dplyr::coalesce(.data$fishstat_anchor_t, 0),
      cbs_anchor_t = dplyr::coalesce(.data$cbs_anchor_t, 0),
      fishstat_start_t = dplyr::coalesce(.data$fishstat_start_t, 0),
      fishstat_end_t = dplyr::coalesce(.data$fishstat_end_t, 0),
      ratio_start_to_anchor = dplyr::if_else(
        .data$fishstat_anchor_t > 0,
        .data$fishstat_start_t / .data$fishstat_anchor_t,
        NA_real_
      )
    ) |>
    dplyr::select(
      "item_cbs_code",
      "item_cbs_name",
      "fishstat_pre_mean_t",
      "fishstat_pre_total_t",
      "baseline_pre_mean_t",
      "baseline_pre_total_t",
      "diff_pre_total_t",
      "ratio_pre_to_baseline",
      "fishstat_anchor_t",
      "cbs_anchor_t",
      "fishstat_start_t",
      "fishstat_end_t",
      "ratio_start_to_anchor"
    )
}

# Uses base split() for cross-year polity diagnostics so no year-free
# territorial grouping is added to `test_join_audit.R`.
.fsp_diag_by_polity <- function(
  fs_linked,
  cbs_tbl,
  base_tbl,
  pre_years,
  anchor_year,
  top_n
) {
  n_pre <- length(pre_years)
  start_yr <- min(pre_years)
  end_yr <- max(pre_years)

  fs_ad <- fs_linked[!is.na(fs_linked$anchor_polity_code), , drop = FALSE]
  all_pols <- sort(unique(c(
    fs_ad$anchor_polity_code,
    cbs_tbl$polity_code,
    base_tbl$polity_code
  )))
  if (length(all_pols) == 0L) {
    return(.fsp_empty_polity_diag())
  }
  fs_pre_g <- split(
    fs_ad[fs_ad$year %in% pre_years, , drop = FALSE],
    fs_ad$anchor_polity_code[fs_ad$year %in% pre_years]
  )
  fs_anc_g <- split(
    fs_ad[fs_ad$year == anchor_year, , drop = FALSE],
    fs_ad$anchor_polity_code[fs_ad$year == anchor_year]
  )
  cbs_anc_g <- split(
    cbs_tbl[cbs_tbl$year == anchor_year, , drop = FALSE],
    cbs_tbl$polity_code[cbs_tbl$year == anchor_year]
  )
  base_pre_g <- split(
    base_tbl[base_tbl$year %in% pre_years, , drop = FALSE],
    base_tbl$polity_code[base_tbl$year %in% pre_years]
  )

  rows <- lapply(all_pols, function(pol) {
    g_pre <- fs_pre_g[[pol]]
    g_anc <- fs_anc_g[[pol]]
    g_cbs <- cbs_anc_g[[pol]]
    g_bas <- base_pre_g[[pol]]

    pre_tot <- if (is.null(g_pre)) 0 else sum(g_pre$value, na.rm = TRUE)
    st_val <- if (is.null(g_pre)) {
      0
    } else {
      sum(g_pre$value[g_pre$year == start_yr], na.rm = TRUE)
    }
    en_val <- if (is.null(g_pre)) {
      0
    } else {
      sum(g_pre$value[g_pre$year == end_yr], na.rm = TRUE)
    }
    fs_a <- if (is.null(g_anc)) 0 else sum(g_anc$value, na.rm = TRUE)
    cbs_a <- if (is.null(g_cbs)) 0 else sum(g_cbs$value, na.rm = TRUE)
    bas_tot <- if (is.null(g_bas)) 0 else sum(g_bas$value, na.rm = TRUE)
    obs_codes <- sort(unique(c(
      if (!is.null(g_pre)) g_pre$polity_code,
      if (!is.null(g_anc)) g_anc$polity_code
    )))
    tibble::tibble(
      anchor_polity_code = pol,
      polity_codes_observed = paste(obs_codes, collapse = "; "),
      fishstat_start_t = st_val,
      fishstat_end_t = en_val,
      fishstat_pre_mean_t = pre_tot / n_pre,
      fishstat_pre_total_t = pre_tot,
      baseline_pre_total_t = bas_tot,
      diff_pre_total_t = pre_tot - bas_tot,
      ratio_pre_to_baseline = if (bas_tot > 0) pre_tot / bas_tot else NA_real_,
      fishstat_anchor_t = fs_a,
      cbs_anchor_t = cbs_a,
      ratio_start_to_anchor = if (fs_a > 0) st_val / fs_a else NA_real_
    )
  })
  out <- dplyr::bind_rows(rows) |>
    dplyr::arrange(
      dplyr::desc(pmax(.data$fishstat_anchor_t, .data$cbs_anchor_t)),
      dplyr::desc(.data$fishstat_pre_total_t),
      .data$anchor_polity_code
    )
  if (is.finite(top_n) && nrow(out) > top_n) {
    out <- out[seq_len(as.integer(top_n)), , drop = FALSE]
  }
  out
}

.fsp_empty_polity_diag <- function() {
  tibble::tibble(
    anchor_polity_code = character(),
    polity_codes_observed = character(),
    fishstat_start_t = numeric(),
    fishstat_end_t = numeric(),
    fishstat_pre_mean_t = numeric(),
    fishstat_pre_total_t = numeric(),
    baseline_pre_total_t = numeric(),
    diff_pre_total_t = numeric(),
    ratio_pre_to_baseline = numeric(),
    fishstat_anchor_t = numeric(),
    cbs_anchor_t = numeric(),
    ratio_start_to_anchor = numeric()
  )
}

.fsp_diag_summary <- function(
  fs_linked,
  cbs_tbl,
  by_year,
  by_item,
  pre_years,
  anchor_year,
  baseline_mode
) {
  pre_rows <- dplyr::filter(by_year, .data$year %in% pre_years)
  anc_row <- dplyr::filter(by_year, .data$year == anchor_year)

  w_fs_anc <- sum(anc_row$fishstat_tonnes, na.rm = TRUE)
  w_cbs_anc <- sum(
    cbs_tbl$value[cbs_tbl$year == anchor_year],
    na.rm = TRUE
  )
  w_fs_pre <- sum(pre_rows$fishstat_tonnes, na.rm = TRUE)
  w_bas_pre <- sum(pre_rows$baseline_tonnes, na.rm = TRUE)
  w_unres_pre <- sum(pre_rows$unresolved_tonnes, na.rm = TRUE)
  w_item_pre <- sum(by_item$fishstat_pre_total_t, na.rm = TRUE)
  w_raw_pre <- sum(
    fs_linked$value[fs_linked$year %in% pre_years],
    na.rm = TRUE
  )

  tol <- max(1e-6 * max(1, abs(w_raw_pre)), 1e-6)
  conserved <- abs(w_fs_pre - w_raw_pre) <= tol &&
    abs(w_item_pre - w_raw_pre) <= tol

  tibble::tibble(
    pre_year_start = min(pre_years),
    pre_year_end = max(pre_years),
    anchor_year = anchor_year,
    baseline_mode = baseline_mode,
    world_fishstat_anchor_t = w_fs_anc,
    world_cbs_anchor_t = w_cbs_anc,
    anchor_diff_t = w_fs_anc - w_cbs_anc,
    anchor_ratio = if (w_cbs_anc > 0) w_fs_anc / w_cbs_anc else NA_real_,
    world_fishstat_pre_total_t = w_fs_pre,
    world_baseline_pre_total_t = w_bas_pre,
    world_pre_diff_t = w_fs_pre - w_bas_pre,
    world_pre_ratio = if (w_bas_pre > 0) w_fs_pre / w_bas_pre else NA_real_,
    world_unresolved_pre_t = w_unres_pre,
    unresolved_pre_share = if (w_fs_pre > 0) w_unres_pre / w_fs_pre else 0,
    mass_conserved = conserved
  )
}

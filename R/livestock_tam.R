#' Return Policy-18 typical animal mass catalog by CBS item and IPCC region
#'
#' @description
#' Builds WHEP's policy-aware typical animal mass (TAM) catalog covering all 22
#' live-animal items in [animals_codes] across all 9 IPCC Tier 1 regions (198
#' rows total), keyed on unique integer `item_cbs_code` and `ipcc_region`.
#'
#' Primary-source masses are read from the single curated table returned by
#' [get_typical_animal_mass()] (`inst/extdata/coefs/typical_animal_mass.csv`),
#' so no coefficient is duplicated across files:
#'
#' - **15 core livestock items**: IPCC (2019) Refinement to the 2006 IPCC
#'   Guidelines, Vol. 4, Ch. 10, Annex 10A.2, Table 10A.5 (New), p. 10.117
#'   (PDF md5 `c1784e747af9bb307e93f4170c12679a`). `Buffalo` in North America
#'   and Oceania is printed `NA` in Table 10A.5 and marked `"missing"`.
#' - **Rabbits and hares** (`item_cbs_code = 1140`): `1.60` kg globally from
#'   IPCC (2006) Guidelines, Vol. 4, Ch. 10, Annex 10A.2, Table 10A-9
#'   (continued), p. 10.83, row `"Rabbits"`, column `"Mass (kg)"` (footnote c:
#'   GHG inventory of Italy, 2004; PDF md5 `97b97e8d0e4ca101c77fac2d63a0cb86`).
#' - **Camelids, other** (`item_cbs_code = 1157`): controlled explicitly by
#'   `camelid_policy` under standing methodological Policy 18:
#'   - `"legacy_camel_borrow"` (default): records the legacy
#'     `.get_general_species()` mapping onto `"Camels"` (`217` kg, IPCC (2019)
#'     Table 10A.5, p. 10.117) with `tam_status = "borrowed"` and
#'     `borrowed_from = "Camels"` so the `3.34x` borrow over Table 10.10 is
#'     explicit rather than silent.
#'   - `"sourced_llama_alpaca"`: uses `65` kg from IPCC (2019) Refinement,
#'     Vol. 4, Ch. 10, Table 10.10 (Updated), p. 10.38, row
#'     `"Llamas and Alpacas"`, column `"Liveweight"` (citing Pinares-Patino et
#'     al., 2003 for alpacas; enteric-scaling liveweight rather than a Table
#'     10A.5 herd-mean TAM).
#'   - `"missing"`: keeps `tam_kg = NA_real_` and `tam_status = "missing"` to
#'     reflect the absence of a Table 10A.5 herd-mean TAM for non-camel
#'     camelids.
#' - **Geese** (`1072`), **Rodents, other** (`1150`), **Animals live nes**
#'   (`1171`), **Bees** (`1181`), and **Game** (`1190`): no IPCC Vol. 4 Ch. 10
#'   TAM row exists, so `tam_kg` stays `NA_real_` with `tam_status = "missing"`
#'   rather than borrowing another species or inventing a slaughter-to-flock
#'   conversion factor.
#'
#' This function is pure offline and never modifies `.get_general_species()` or
#' any default published build output (`eduaguilera/whep#1935`).
#'
#' @param camelid_policy Character scalar selecting how `"Camelids, other"`
#'   (`item_cbs_code = 1157`) is represented: `"legacy_camel_borrow"`
#'   (default), `"sourced_llama_alpaca"`, or `"missing"`.
#' @param item_cbs_code Optional integer or numeric vector of `item_cbs_code`
#'   values matching [animals_codes]`$item_cbs_code`. `NULL` (default) returns
#'   all 22 live-animal items.
#' @param item_cbs Optional character vector of `item_cbs` names matching
#'   [animals_codes]`$item_cbs`. `NULL` (default) returns all items.
#' @param ipcc_region Optional character vector of IPCC Tier 1 region names
#'   matching [ipcc_n_excretion_tier1]`$region`. `NULL` (default) returns all 9
#'   regions.
#' @param include_missing Logical scalar. If `TRUE` (default), retains rows
#'   with `tam_status == "missing"` and `tam_kg = NA_real_`; if `FALSE`, keeps
#'   only rows with a positive numeric `tam_kg`.
#'
#' @return A tibble with columns `item_cbs_code`, `item_code`, `item_cbs`,
#'   `ipcc_region`, `tam_kg`, `tam_status` (`"sourced"`, `"borrowed"`, or
#'   `"missing"`), `borrowed_from`, `source`, `source_table`, `page`,
#'   `table_row`, `method_tam`, and `notes`.
#' @export
#' @examples
#' animal_mass_table(
#'   camelid_policy = "legacy_camel_borrow",
#'   item_cbs_code = c(1072L, 1140L, 1150L, 1157L),
#'   ipcc_region = "Latin America"
#' )
#' animal_mass_table(
#'   camelid_policy = "sourced_llama_alpaca",
#'   item_cbs_code = 1157L,
#'   ipcc_region = "Latin America"
#' )
animal_mass_table <- function(
  camelid_policy = c(
    "legacy_camel_borrow",
    "sourced_llama_alpaca",
    "missing"
  ),
  item_cbs_code = NULL,
  item_cbs = NULL,
  ipcc_region = NULL,
  include_missing = TRUE
) {
  camelid_policy <- rlang::arg_match(camelid_policy)
  if (!rlang::is_bool(include_missing)) {
    cli::cli_abort(
      "{.arg include_missing} must be a single non-missing logical value.",
      class = "whep_error_tam_input"
    )
  }

  catalog <- .tam_base_catalog() |>
    .tam_apply_camelid_policy(camelid_policy) |>
    .tam_validate_catalog()

  .tam_filter_catalog(
    catalog,
    item_cbs_code = item_cbs_code,
    item_cbs = item_cbs,
    ipcc_region = ipcc_region,
    include_missing = include_missing
  )
}

#' Diagnose typical animal mass coverage and borrowing on a livestock herd table
#'
#' @description
#' Pure offline Policy-18 diagnostic (`eduaguilera/whep#1935`) that joins any
#' livestock herd table against [animal_mass_table()] and flags every missing
#' typical animal mass (`Geese`, `Rodents, other`, `Animals live nes`, `Bees`,
#' `Game`, and North America/Oceania `Buffalo`) and every borrowed mass
#' (`"Camelids, other"` taking `"Camels"` at `217` kg versus the primary-sourced
#' IPCC (2019) Table 10.10 `"Llamas and Alpacas"` liveweight of `65` kg).
#'
#' Computes live-weight biomass under the requested `camelid_policy` alongside
#' the primary-sourced baseline (`sourced_tam_kg`), reporting the exact per-row
#' and aggregate biomass inflation (`borrow_biomass_delta_kg`,
#' `borrow_biomass_delta_kt`, `borrow_mass_ratio`) and uncovered head shares.
#' Restricted-board provenance (`whep_restricted_tbl`) is preserved on every
#' returned tibble via [whep_carry_access()].
#'
#' @param herds Data frame or tibble of livestock head counts. Must supply:
#'   - a count column: either `heads` (single animals) or `value` plus `unit`
#'     (`"An"`, `"Head"`, `"1000 An"`, `"1000 Head"`, or `"No"`);
#'   - an item key: `item_cbs_code` (preferred unique integer key from
#'     [animals_codes]`$item_cbs_code`), `item_code` + `item_cbs`, unambiguous
#'     `item_code`, or `item_cbs` / `species`;
#'   - a region or territory key: `ipcc_region`, `region`, `polity_code`,
#'     `reporting_polity_code`, `iso3`, or `area_code` (with optional `year`).
#' @param camelid_policy Character scalar passed to [animal_mass_table()]:
#'   `"legacy_camel_borrow"` (default), `"sourced_llama_alpaca"`, or
#'   `"missing"`.
#' @param warn_on_issues Logical scalar. If `TRUE` (default), emits typed
#'   warnings (`whep_warning_tam_borrowed` and `whep_warning_tam_missing`) when
#'   positive-head rows carry borrowed or missing masses. Set to `FALSE` for
#'   silent inspection.
#'
#' @return A named list of three tibbles (each preserving restricted access via
#'   [whep_carry_access()]):
#'   \describe{
#'     \item{`by_row`}{Row-level diagnostic with `ipcc_region`,
#'       `item_cbs_code`, `item_cbs`, `heads`, `tam_kg`, `tam_status`,
#'       `borrowed_from`, `method_tam`, `biomass_kg`, `sourced_tam_kg`,
#'       `sourced_biomass_kg`, `borrow_biomass_delta_kg`, `borrow_mass_ratio`,
#'       `is_missing_tam`, `is_borrowed_tam`, `source`, `source_table`, `page`,
#'       and `table_row` (plus `polity_code` and `year` when present in
#'       `herds`).}
#'     \item{`by_item`}{Aggregated counts, head shares, and live-weight biomass
#'       (kt) per item and `tam_status` (grouped by `year` when present).}
#'     \item{`summary`}{Overall (or per-year) head counts, coverage shares,
#'       live-weight biomass totals (kt), borrow inflation (kt), and lists of
#'       flagged items.}
#'   }
#' @export
#' @examples
#' herds <- tibble::tribble(
#'   ~polity_code,    ~year, ~item_cbs_code, ~heads,
#'   "PER-1942-2025", 2020L, 1157L,          5535972,
#'   "PER-1942-2025", 2020L, 1150L,          18512000,
#'   "CHN-1950-2025", 2020L, 1072L,          324000000,
#'   "CHN-1950-2025", 2020L, 1140L,          109000000
#' )
#' diag <- diagnose_animal_mass_coverage(herds, warn_on_issues = FALSE)
#' diag$summary
#' diag$by_item
diagnose_animal_mass_coverage <- function(
  herds,
  camelid_policy = c(
    "legacy_camel_borrow",
    "sourced_llama_alpaca",
    "missing"
  ),
  warn_on_issues = TRUE
) {
  camelid_policy <- rlang::arg_match(camelid_policy)
  if (!is.data.frame(herds)) {
    cli::cli_abort(
      "{.arg herds} must be a data frame or tibble.",
      class = "whep_error_tam_input"
    )
  }
  if (!rlang::is_bool(warn_on_issues)) {
    cli::cli_abort(
      "{.arg warn_on_issues} must be a single non-missing logical value.",
      class = "whep_error_tam_input"
    )
  }

  has_polity <- rlang::has_name(herds, "polity_code")
  has_year <- rlang::has_name(herds, "year")
  if (
    has_year &&
      (!is.numeric(herds$year) ||
        any(!is.finite(herds$year)) ||
        any(abs(herds$year) > .Machine$integer.max))
  ) {
    cli::cli_abort(
      paste(
        "{.field year} in {.arg herds} must be finite numeric values",
        "without {.code NA}."
      ),
      class = "whep_error_tam_value"
    )
  }

  heads_vec <- .tam_extract_heads(herds)
  item_tbl <- .tam_resolve_item_key(herds)
  reg_vec <- .tam_resolve_ipcc_region(herds)

  if (nrow(herds) == 0L) {
    empty <- .tam_empty_diag(has_polity = has_polity, has_year = has_year)
    return(list(
      by_row = whep_carry_access(empty$by_row, herds),
      by_item = whep_carry_access(empty$by_item, herds),
      summary = whep_carry_access(empty$summary, herds)
    ))
  }

  active_cat <- animal_mass_table(
    camelid_policy = camelid_policy,
    include_missing = TRUE
  )
  ref_cat <- animal_mass_table(
    camelid_policy = "sourced_llama_alpaca",
    include_missing = TRUE
  )

  by_row <- .tam_build_row_diag(
    herds = herds,
    heads_vec = heads_vec,
    item_tbl = item_tbl,
    reg_vec = reg_vec,
    active_cat = active_cat,
    ref_cat = ref_cat,
    has_polity = has_polity,
    has_year = has_year
  )
  by_item <- .tam_summarise_by_item(by_row, has_year = has_year)
  summary_tbl <- .tam_summarise_overall(
    by_row,
    camelid_policy = camelid_policy,
    has_year = has_year
  )

  if (warn_on_issues) {
    .tam_warn_issues(by_row)
  }

  list(
    by_row = whep_carry_access(by_row, herds),
    by_item = whep_carry_access(by_item, herds),
    summary = whep_carry_access(summary_tbl, herds)
  )
}

# Private helpers (.tam_*) ----

.tam_base_catalog <- function() {
  raw <- get_typical_animal_mass(include_unsourced = TRUE)
  ac <- tibble::as_tibble(whep::animals_codes) |>
    dplyr::mutate(
      item_code = as.integer(.data$Item_Code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs = as.character(.data$item_cbs)
    ) |>
    dplyr::select("item_code", "item_cbs_code", "item_cbs")

  raw_key <- paste(raw$item_code, raw$item_cbs, sep = "\r")
  ac_key <- paste(ac$item_code, ac$item_cbs, sep = "\r")
  idx <- match(raw_key, ac_key)
  if (anyNA(idx)) {
    cli::cli_abort(
      "Typical animal mass table contains items absent from {.var animals_codes}.",
      class = "whep_error_tam_catalog"
    )
  }

  status <- ifelse(
    raw$coverage_status == "unsourced",
    "missing",
    raw$coverage_status
  )
  method_tam <- .tam_method_label(status, raw$source_table)

  tibble::tibble(
    item_cbs_code = ac$item_cbs_code[idx],
    item_code = as.integer(raw$item_code),
    item_cbs = as.character(raw$item_cbs),
    ipcc_region = as.character(raw$region),
    tam_kg = as.double(raw$tam_kg),
    tam_status = as.character(status),
    borrowed_from = as.character(raw$borrowed_from),
    source = as.character(raw$source),
    source_table = as.character(raw$source_table),
    page = as.character(raw$source_page),
    table_row = as.character(raw$source_row),
    method_tam = as.character(method_tam),
    notes = as.character(raw$notes)
  ) |>
    dplyr::arrange(.data$item_cbs_code, .data$ipcc_region)
}

.tam_method_label <- function(status, source_table) {
  dplyr::case_when(
    status == "missing" ~ "missing",
    status == "borrowed" ~ "borrowed",
    stringr::str_detect(source_table, "10A\\.5") ~ "ipcc_2019_table_10a5",
    stringr::str_detect(source_table, "10A-9") ~ "ipcc_2006_table_10a9",
    stringr::str_detect(source_table, "10\\.10") ~
      "ipcc_2019_table_10_10_liveweight",
    .default = "sourced_other"
  )
}

.tam_apply_camelid_policy <- function(tbl, camelid_policy) {
  if (identical(camelid_policy, "sourced_llama_alpaca")) {
    return(tbl)
  }

  is_cam_other <- tbl$item_cbs_code == 1157L
  if (!any(is_cam_other)) {
    cli::cli_abort(
      "Catalog is missing {.val Camelids, other} (item_cbs_code 1157).",
      class = "whep_error_tam_catalog"
    )
  }

  if (identical(camelid_policy, "missing")) {
    tbl$tam_kg[is_cam_other] <- NA_real_
    tbl$tam_status[is_cam_other] <- "missing"
    tbl$borrowed_from[is_cam_other] <- NA_character_
    tbl$source[is_cam_other] <- NA_character_
    tbl$source_table[is_cam_other] <- NA_character_
    tbl$page[is_cam_other] <- NA_character_
    tbl$table_row[is_cam_other] <- NA_character_
    tbl$method_tam[is_cam_other] <- "missing"
    tbl$notes[is_cam_other] <- paste0(
      "No IPCC Table 10A.5 herd-mean typical animal mass for other camelids; ",
      "IPCC (2019) Table 10.10 p. 10.38 prints 65 kg enteric-scaling ",
      "liveweight for Llamas and Alpacas."
    )
    return(tbl)
  }

  camels <- tbl[tbl$item_cbs_code == 1126L, , drop = FALSE]
  reg_idx <- match(tbl$ipcc_region[is_cam_other], camels$ipcc_region)
  if (anyNA(reg_idx)) {
    cli::cli_abort(
      "Catalog is missing {.val Camels} (item_cbs_code 1126) for borrow.",
      class = "whep_error_tam_catalog"
    )
  }

  tbl$tam_kg[is_cam_other] <- camels$tam_kg[reg_idx]
  tbl$tam_status[is_cam_other] <- "borrowed"
  tbl$borrowed_from[is_cam_other] <- "Camels"
  tbl$source[is_cam_other] <- camels$source[reg_idx]
  tbl$source_table[is_cam_other] <- camels$source_table[reg_idx]
  tbl$page[is_cam_other] <- camels$page[reg_idx]
  tbl$table_row[is_cam_other] <- camels$table_row[reg_idx]
  tbl$method_tam[is_cam_other] <- "legacy_camel_borrow"
  tbl$notes[is_cam_other] <- paste0(
    "Legacy .get_general_species() borrow from Camels (217 kg, IPCC 2019 ",
    "Table 10A.5 p. 10.117); 3.34x higher than IPCC 2019 Table 10.10 p. 10.38 ",
    "Llamas and Alpacas liveweight (65 kg)."
  )
  tbl
}

.tam_validate_catalog <- function(tbl) {
  valid_status <- c("sourced", "borrowed", "missing")
  if (
    anyNA(tbl$item_cbs_code) ||
      anyNA(tbl$item_cbs) ||
      anyNA(tbl$ipcc_region) ||
      any(!(tbl$tam_status %in% valid_status))
  ) {
    cli::cli_abort(
      "Animal mass catalog has invalid key or {.field tam_status} values.",
      class = "whep_error_tam_catalog"
    )
  }

  dup_key <- anyDuplicated(tbl[, c("item_cbs_code", "ipcc_region")]) > 0L
  if (dup_key) {
    cli::cli_abort(
      "Animal mass catalog has duplicate ({.field item_cbs_code},
       {.field ipcc_region}) keys.",
      class = "whep_error_tam_catalog"
    )
  }

  is_src <- tbl$tam_status == "sourced"
  is_bor <- tbl$tam_status == "borrowed"
  is_mis <- tbl$tam_status == "missing"

  bad_src <- is_src &
    (is.na(tbl$tam_kg) |
      !is.finite(tbl$tam_kg) |
      tbl$tam_kg <= 0 |
      !is.na(tbl$borrowed_from) |
      .tam_blank_chr(tbl$source) |
      .tam_blank_chr(tbl$page) |
      .tam_blank_chr(tbl$table_row))
  bad_bor <- is_bor &
    (is.na(tbl$tam_kg) |
      !is.finite(tbl$tam_kg) |
      tbl$tam_kg <= 0 |
      .tam_blank_chr(tbl$borrowed_from) |
      .tam_blank_chr(tbl$source) |
      .tam_blank_chr(tbl$page) |
      .tam_blank_chr(tbl$table_row))
  bad_mis <- is_mis & (!is.na(tbl$tam_kg) | !is.na(tbl$borrowed_from))

  if (any(bad_src) || any(bad_bor) || any(bad_mis)) {
    cli::cli_abort(
      "Animal mass catalog violates {.field tam_status} provenance invariants.",
      class = "whep_error_tam_catalog"
    )
  }
  tbl
}

.tam_filter_catalog <- function(
  tbl,
  item_cbs_code,
  item_cbs,
  ipcc_region,
  include_missing
) {
  valid_codes <- unique(tbl$item_cbs_code)
  valid_items <- unique(tbl$item_cbs)
  valid_regs <- unique(tbl$ipcc_region)

  if (!is.null(item_cbs_code)) {
    if (!is.numeric(item_cbs_code) || anyNA(item_cbs_code)) {
      cli::cli_abort(
        "{.arg item_cbs_code} must be numeric/integer without {.code NA}.",
        class = "whep_error_tam_filter"
      )
    }
    codes <- as.integer(item_cbs_code)
    unknown <- setdiff(codes, valid_codes)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg item_cbs_code} value{?s}: {.val {unknown}}.",
          i = "Valid codes come from {.var animals_codes$item_cbs_code}."
        ),
        class = "whep_error_tam_filter"
      )
    }
    tbl <- dplyr::filter(tbl, .data$item_cbs_code %in% .env$codes)
  }

  if (!is.null(item_cbs)) {
    if (!is.character(item_cbs) || anyNA(item_cbs)) {
      cli::cli_abort(
        "{.arg item_cbs} must be a character vector without {.code NA}.",
        class = "whep_error_tam_filter"
      )
    }
    unknown <- setdiff(item_cbs, valid_items)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg item_cbs} value{?s}: {.val {unknown}}.",
          i = "Valid names come from {.var animals_codes$item_cbs}."
        ),
        class = "whep_error_tam_filter"
      )
    }
    tbl <- dplyr::filter(tbl, .data$item_cbs %in% .env$item_cbs)
  }

  if (!is.null(ipcc_region)) {
    if (!is.character(ipcc_region) || anyNA(ipcc_region)) {
      cli::cli_abort(
        "{.arg ipcc_region} must be a character vector without {.code NA}.",
        class = "whep_error_tam_filter"
      )
    }
    unknown <- setdiff(ipcc_region, valid_regs)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg ipcc_region} value{?s}: {.val {unknown}}.",
          i = "Valid IPCC regions are {.val {valid_regs}}."
        ),
        class = "whep_error_tam_filter"
      )
    }
    tbl <- dplyr::filter(tbl, .data$ipcc_region %in% .env$ipcc_region)
  }

  if (!include_missing) {
    tbl <- dplyr::filter(tbl, .data$tam_status != "missing")
  }
  tbl
}

.tam_extract_heads <- function(herds) {
  if (rlang::has_name(herds, "heads")) {
    vals <- herds$heads
    if (!is.numeric(vals)) {
      cli::cli_abort(
        "{.field heads} in {.arg herds} must be numeric.",
        class = "whep_error_tam_value"
      )
    }
    non_na <- vals[!is.na(vals)]
    if (any(is.nan(vals)) || any(!is.finite(non_na)) || any(non_na < 0)) {
      cli::cli_abort(
        "{.field heads} in {.arg herds} must be finite and non-negative.",
        class = "whep_error_tam_value"
      )
    }
    return(as.double(vals))
  }

  if (!rlang::has_name(herds, "value")) {
    cli::cli_abort(
      c(
        "{.arg herds} must contain {.field heads} or both {.field value} and
         {.field unit}.",
        i = "Pass single-animal counts in {.field heads}, or FAOSTAT counts in
             {.field value} with explicit {.field unit} ({.val An},
             {.val 1000 An}, {.val Head}, {.val 1000 Head}, or {.val No})."
      ),
      class = "whep_error_tam_schema"
    )
  }

  if (!rlang::has_name(herds, "unit")) {
    cli::cli_abort(
      c(
        "{.arg herds} with {.field value} requires an explicit {.field unit}
         column.",
        i = "FAOSTAT mixes {.val An} and {.val 1000 An} across species; supply
             {.field unit} or pass single-animal counts in {.field heads}."
      ),
      class = "whep_error_tam_schema"
    )
  }

  vals <- herds$value
  if (!is.numeric(vals)) {
    cli::cli_abort(
      "{.field value} in {.arg herds} must be numeric.",
      class = "whep_error_tam_value"
    )
  }
  non_na <- vals[!is.na(vals)]
  if (any(is.nan(vals)) || any(!is.finite(non_na)) || any(non_na < 0)) {
    cli::cli_abort(
      "{.field value} in {.arg herds} must be finite and non-negative.",
      class = "whep_error_tam_value"
    )
  }

  units_raw <- herds$unit
  if (!is.character(units_raw)) {
    cli::cli_abort(
      "{.field unit} in {.arg herds} must be a character vector.",
      class = "whep_error_tam_unit"
    )
  }
  if (nrow(herds) == 0L) {
    return(double(0L))
  }
  if (anyNA(units_raw) || any(!nzchar(trimws(units_raw)))) {
    cli::cli_abort(
      "{.field unit} in {.arg herds} must not contain {.code NA} or blank
       values.",
      class = "whep_error_tam_unit"
    )
  }

  unit_map <- c(
    "an" = 1,
    "head" = 1,
    "no" = 1,
    "1000 an" = 1000,
    "1000 head" = 1000
  )
  norm <- stringr::str_to_lower(trimws(units_raw))
  mult <- unname(unit_map[norm])
  bad <- unique(units_raw[is.na(mult)])
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unsupported head-count {.field unit} value{?s}: {.val {bad}}.",
        i = "Allowed units are {.val An}, {.val Head}, {.val 1000 An},
             {.val 1000 Head}, and {.val No}."
      ),
      class = "whep_error_tam_unit"
    )
  }

  as.double(vals) * mult
}

.tam_resolve_item_key <- function(herds) {
  ac <- tibble::as_tibble(whep::animals_codes) |>
    dplyr::mutate(
      item_code = as.integer(.data$Item_Code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs = as.character(.data$item_cbs)
    ) |>
    dplyr::select("item_code", "item_cbs_code", "item_cbs")

  if (rlang::has_name(herds, "item_cbs_code")) {
    if (!is.numeric(herds$item_cbs_code)) {
      cli::cli_abort(
        "{.field item_cbs_code} in {.arg herds} must be integer or numeric.",
        class = "whep_error_tam_value"
      )
    }
    codes <- as.integer(herds$item_cbs_code)
    idx <- match(codes, ac$item_cbs_code)
    lbl <- ac$item_cbs[idx]
    if (rlang::has_name(herds, "item_cbs")) {
      lbl <- dplyr::coalesce(lbl, as.character(herds$item_cbs))
    }
    return(tibble::tibble(item_cbs_code = codes, item_cbs = lbl))
  }

  has_code <- rlang::has_name(herds, "item_code")
  has_name <- rlang::has_name(herds, "item_cbs")
  if (has_code && has_name) {
    if (!is.numeric(herds$item_code) || !is.character(herds$item_cbs)) {
      cli::cli_abort(
        "{.field item_code} must be numeric and {.field item_cbs} character.",
        class = "whep_error_tam_value"
      )
    }
    h_key <- paste(as.integer(herds$item_code), herds$item_cbs, sep = "\r")
    a_key <- paste(ac$item_code, ac$item_cbs, sep = "\r")
    idx <- match(h_key, a_key)
    return(tibble::tibble(
      item_cbs_code = ac$item_cbs_code[idx],
      item_cbs = dplyr::coalesce(ac$item_cbs[idx], herds$item_cbs)
    ))
  }

  if (has_code) {
    if (!is.numeric(herds$item_code)) {
      cli::cli_abort(
        "{.field item_code} in {.arg herds} must be integer or numeric.",
        class = "whep_error_tam_value"
      )
    }
    codes <- as.integer(herds$item_code)
    split_codes <- unique(ac$item_code[duplicated(ac$item_code)])
    ambig <- sort(unique(codes[codes %in% split_codes]))
    if (length(ambig) > 0L) {
      cli::cli_abort(
        c(
          "Ambiguous FAOSTAT {.field item_code} value{?s} in {.arg herds}:
           {.val {ambig}}.",
          i = "FAOSTAT codes 866 (Cattle), 1034 (Swine), and 1057 (Chickens)
               each split across two {.var animals_codes} rows; supply
               {.field item_cbs_code} or {.field item_cbs}."
        ),
        class = "whep_error_tam_ambiguous_item"
      )
    }
    uniq_ac <- ac[!(ac$item_code %in% split_codes), , drop = FALSE]
    idx <- match(codes, uniq_ac$item_code)
    lbl <- uniq_ac$item_cbs[idx]
    if (rlang::has_name(herds, "item")) {
      lbl <- dplyr::coalesce(lbl, as.character(herds$item))
    }
    return(tibble::tibble(
      item_cbs_code = uniq_ac$item_cbs_code[idx],
      item_cbs = lbl
    ))
  }

  name_col <- if (has_name) {
    "item_cbs"
  } else if (rlang::has_name(herds, "species")) {
    "species"
  } else {
    NULL
  }
  if (is.null(name_col)) {
    cli::cli_abort(
      "{.arg herds} must contain an item key ({.field item_cbs_code},
       {.field item_code}, {.field item_cbs}, or {.field species}).",
      class = "whep_error_tam_schema"
    )
  }
  nms <- herds[[name_col]]
  if (!is.character(nms)) {
    cli::cli_abort(
      "{.field {name_col}} in {.arg herds} must be a character vector.",
      class = "whep_error_tam_value"
    )
  }
  idx <- match(nms, ac$item_cbs)
  tibble::tibble(
    item_cbs_code = ac$item_cbs_code[idx],
    item_cbs = nms
  )
}

.tam_resolve_ipcc_region <- function(herds) {
  if (rlang::has_name(herds, "ipcc_region")) {
    if (!is.character(herds$ipcc_region)) {
      cli::cli_abort(
        "{.field ipcc_region} in {.arg herds} must be character.",
        class = "whep_error_tam_value"
      )
    }
    return(herds$ipcc_region)
  }
  if (rlang::has_name(herds, "region")) {
    if (!is.character(herds$region)) {
      cli::cli_abort(
        "{.field region} in {.arg herds} must be character.",
        class = "whep_error_tam_value"
      )
    }
    return(herds$region)
  }
  if (.has_gleam_region_key(herds)) {
    return(as.character(.lve_ipcc_region_of(herds)))
  }
  cli::cli_abort(
    "{.arg herds} must contain {.field ipcc_region}, {.field region}, or a
     territory key ({.field polity_code}, {.field reporting_polity_code},
     {.field iso3}, or {.field area_code}).",
    class = "whep_error_tam_schema"
  )
}

.tam_build_row_diag <- function(
  herds,
  heads_vec,
  item_tbl,
  reg_vec,
  active_cat,
  ref_cat,
  has_polity,
  has_year
) {
  valid_codes <- unique(active_cat$item_cbs_code)
  valid_regs <- unique(active_cat$ipcc_region)

  codes <- item_tbl$item_cbs_code
  known_item <- !is.na(codes) & codes %in% valid_codes
  known_reg <- !is.na(reg_vec) & reg_vec %in% valid_regs

  row_key <- paste(codes, reg_vec, sep = "\r")
  act_key <- paste(active_cat$item_cbs_code, active_cat$ipcc_region, sep = "\r")
  ref_key <- paste(ref_cat$item_cbs_code, ref_cat$ipcc_region, sep = "\r")
  idx_act <- match(row_key, act_key)
  idx_ref <- match(row_key, ref_key)

  tam_status <- dplyr::case_when(
    !known_item ~ "unmapped_item",
    !known_reg ~ "unmapped_region",
    .default = active_cat$tam_status[idx_act]
  )

  tam_kg <- ifelse(known_item & known_reg, active_cat$tam_kg[idx_act], NA_real_)
  src_tam_kg <- ifelse(
    known_item & known_reg,
    ref_cat$tam_kg[idx_ref],
    NA_real_
  )
  biomass_kg <- heads_vec * tam_kg
  src_biomass_kg <- heads_vec * src_tam_kg
  delta_kg <- ifelse(
    !is.na(biomass_kg) & !is.na(src_biomass_kg),
    biomass_kg - src_biomass_kg,
    NA_real_
  )
  mass_ratio <- ifelse(
    !is.na(tam_kg) & !is.na(src_tam_kg) & src_tam_kg > 0,
    tam_kg / src_tam_kg,
    NA_real_
  )

  out <- tibble::tibble(
    ipcc_region = as.character(reg_vec),
    item_cbs_code = as.integer(codes),
    item_cbs = as.character(item_tbl$item_cbs),
    heads = heads_vec,
    tam_kg = tam_kg,
    tam_status = tam_status,
    borrowed_from = ifelse(
      known_item & known_reg,
      active_cat$borrowed_from[idx_act],
      NA_character_
    ),
    method_tam = ifelse(
      known_item & known_reg,
      active_cat$method_tam[idx_act],
      tam_status
    ),
    biomass_kg = biomass_kg,
    sourced_tam_kg = src_tam_kg,
    sourced_biomass_kg = src_biomass_kg,
    borrow_biomass_delta_kg = delta_kg,
    borrow_mass_ratio = mass_ratio,
    is_missing_tam = tam_status == "missing",
    is_borrowed_tam = tam_status == "borrowed",
    source = ifelse(
      known_item & known_reg,
      active_cat$source[idx_act],
      NA_character_
    ),
    source_table = ifelse(
      known_item & known_reg,
      active_cat$source_table[idx_act],
      NA_character_
    ),
    page = ifelse(
      known_item & known_reg,
      active_cat$page[idx_act],
      NA_character_
    ),
    table_row = ifelse(
      known_item & known_reg,
      active_cat$table_row[idx_act],
      NA_character_
    )
  )

  if (has_year) {
    out <- dplyr::bind_cols(
      tibble::tibble(year = as.integer(herds$year)),
      out
    )
  }
  if (has_polity) {
    out <- dplyr::bind_cols(
      tibble::tibble(polity_code = as.character(herds$polity_code)),
      out
    )
  }
  out
}

.tam_summarise_by_item <- function(by_row, has_year) {
  grp_cols <- c("item_cbs_code", "item_cbs", "tam_status", "borrowed_from")
  if (has_year) {
    grp_cols <- c("year", grp_cols)
  }

  agg <- by_row |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      heads = sum(.data$heads, na.rm = TRUE),
      biomass_kt = .tam_sum_finite(.data$biomass_kg) / 1e6,
      sourced_biomass_kt = .tam_sum_finite(.data$sourced_biomass_kg) / 1e6,
      borrow_biomass_delta_kt = .tam_sum_finite(
        .data$borrow_biomass_delta_kg
      ) /
        1e6,
      .by = dplyr::all_of(grp_cols)
    )

  if (has_year) {
    yr_tot <- by_row |>
      dplyr::summarise(
        yr_heads = sum(.data$heads, na.rm = TRUE),
        .by = "year"
      )
    den <- yr_tot$yr_heads[match(agg$year, yr_tot$year)]
  } else {
    den <- rep(sum(by_row$heads, na.rm = TRUE), nrow(agg))
  }

  agg |>
    dplyr::mutate(
      share_of_total_heads = dplyr::if_else(
        den > 0,
        .data$heads / den,
        NA_real_
      ),
      borrow_mass_ratio = dplyr::if_else(
        !is.na(.data$biomass_kt) &
          !is.na(.data$sourced_biomass_kt) &
          .data$sourced_biomass_kt > 0,
        .data$biomass_kt / .data$sourced_biomass_kt,
        NA_real_
      )
    ) |>
    dplyr::select(
      dplyr::all_of(grp_cols),
      "n_rows",
      "heads",
      "share_of_total_heads",
      "biomass_kt",
      "sourced_biomass_kt",
      "borrow_biomass_delta_kt",
      "borrow_mass_ratio"
    ) |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(intersect(
        c("year", "item_cbs_code", "item_cbs", "tam_status"),
        names(agg)
      )))
    )
}

.tam_summarise_overall <- function(by_row, camelid_policy, has_year) {
  grp_cols <- if (has_year) "year" else character(0L)

  agg <- by_row |>
    dplyr::summarise(
      camelid_policy = camelid_policy,
      n_rows = dplyr::n(),
      n_missing_rows = as.integer(sum(.data$is_missing_tam)),
      n_borrowed_rows = as.integer(sum(.data$is_borrowed_tam)),
      n_unmapped_rows = as.integer(sum(
        .data$tam_status %in% c("unmapped_item", "unmapped_region")
      )),
      total_heads = sum(.data$heads, na.rm = TRUE),
      sourced_heads = sum(
        .data$heads[.data$tam_status == "sourced"],
        na.rm = TRUE
      ),
      borrowed_heads = sum(.data$heads[.data$is_borrowed_tam], na.rm = TRUE),
      missing_heads = sum(.data$heads[.data$is_missing_tam], na.rm = TRUE),
      unmapped_heads = sum(
        .data$heads[
          .data$tam_status %in% c("unmapped_item", "unmapped_region")
        ],
        na.rm = TRUE
      ),
      biomass_kt = .tam_sum_finite(.data$biomass_kg) / 1e6,
      sourced_biomass_kt = .tam_sum_finite(.data$sourced_biomass_kg) / 1e6,
      borrow_biomass_delta_kt = .tam_sum_finite(
        .data$borrow_biomass_delta_kg
      ) /
        1e6,
      missing_items = .tam_collapse_items(.data$item_cbs, .data$is_missing_tam),
      borrowed_items = .tam_collapse_items(
        .data$item_cbs,
        .data$is_borrowed_tam
      ),
      .by = dplyr::all_of(grp_cols)
    ) |>
    dplyr::mutate(
      share_sourced_heads = dplyr::if_else(
        .data$total_heads > 0,
        .data$sourced_heads / .data$total_heads,
        NA_real_
      ),
      share_borrowed_heads = dplyr::if_else(
        .data$total_heads > 0,
        .data$borrowed_heads / .data$total_heads,
        NA_real_
      ),
      share_missing_heads = dplyr::if_else(
        .data$total_heads > 0,
        .data$missing_heads / .data$total_heads,
        NA_real_
      )
    ) |>
    dplyr::select(
      dplyr::all_of(grp_cols),
      "camelid_policy",
      "n_rows",
      "n_missing_rows",
      "n_borrowed_rows",
      "n_unmapped_rows",
      "total_heads",
      "sourced_heads",
      "borrowed_heads",
      "missing_heads",
      "unmapped_heads",
      "share_sourced_heads",
      "share_borrowed_heads",
      "share_missing_heads",
      "biomass_kt",
      "sourced_biomass_kt",
      "borrow_biomass_delta_kt",
      "missing_items",
      "borrowed_items"
    )

  if (has_year) {
    agg <- dplyr::arrange(agg, .data$year)
  }
  agg
}

.tam_warn_issues <- function(by_row) {
  pos <- !is.na(by_row$heads) & by_row$heads > 0
  bor_mask <- by_row$is_borrowed_tam & pos
  if (any(bor_mask)) {
    items <- sort(unique(stats::na.omit(by_row$item_cbs[bor_mask])))
    sources <- sort(unique(stats::na.omit(by_row$borrowed_from[bor_mask])))
    n_bor <- sum(bor_mask)
    delta_kt <- .tam_sum_finite(by_row$borrow_biomass_delta_kg[bor_mask]) / 1e6
    cli::cli_warn(
      c(
        "Borrowed typical animal mass applied to {n_bor} row{?s} for
         {.val {items}} (borrowed from {.val {sources}}).",
        i = "Implied live-weight biomass delta vs primary-sourced TAM:
             {round(delta_kt, 2)} kt."
      ),
      class = "whep_warning_tam_borrowed"
    )
  }

  mis_mask <- by_row$is_missing_tam & pos
  if (any(mis_mask)) {
    items <- sort(unique(stats::na.omit(by_row$item_cbs[mis_mask])))
    n_mis <- sum(mis_mask)
    mis_heads <- sum(by_row$heads[mis_mask])
    cli::cli_warn(
      c(
        "Missing typical animal mass on {n_mis} row{?s} ({format(mis_heads,
         big.mark = ',')} heads) for {.val {items}}.",
        i = "Mass stays {.code NA} rather than silently borrowing another
             species."
      ),
      class = "whep_warning_tam_missing"
    )
  }
  invisible(NULL)
}

.tam_empty_diag <- function(has_polity, has_year) {
  by_row <- tibble::tibble(
    ipcc_region = character(),
    item_cbs_code = integer(),
    item_cbs = character(),
    heads = double(),
    tam_kg = double(),
    tam_status = character(),
    borrowed_from = character(),
    method_tam = character(),
    biomass_kg = double(),
    sourced_tam_kg = double(),
    sourced_biomass_kg = double(),
    borrow_biomass_delta_kg = double(),
    borrow_mass_ratio = double(),
    is_missing_tam = logical(),
    is_borrowed_tam = logical(),
    source = character(),
    source_table = character(),
    page = character(),
    table_row = character()
  )
  if (has_year) {
    by_row <- dplyr::bind_cols(tibble::tibble(year = integer()), by_row)
  }
  if (has_polity) {
    by_row <- dplyr::bind_cols(
      tibble::tibble(polity_code = character()),
      by_row
    )
  }

  by_item <- tibble::tibble(
    item_cbs_code = integer(),
    item_cbs = character(),
    tam_status = character(),
    borrowed_from = character(),
    n_rows = integer(),
    heads = double(),
    share_of_total_heads = double(),
    biomass_kt = double(),
    sourced_biomass_kt = double(),
    borrow_biomass_delta_kt = double(),
    borrow_mass_ratio = double()
  )
  if (has_year) {
    by_item <- dplyr::bind_cols(tibble::tibble(year = integer()), by_item)
  }

  summary_tbl <- tibble::tibble(
    camelid_policy = character(),
    n_rows = integer(),
    n_missing_rows = integer(),
    n_borrowed_rows = integer(),
    n_unmapped_rows = integer(),
    total_heads = double(),
    sourced_heads = double(),
    borrowed_heads = double(),
    missing_heads = double(),
    unmapped_heads = double(),
    share_sourced_heads = double(),
    share_borrowed_heads = double(),
    share_missing_heads = double(),
    biomass_kt = double(),
    sourced_biomass_kt = double(),
    borrow_biomass_delta_kt = double(),
    missing_items = character(),
    borrowed_items = character()
  )
  if (has_year) {
    summary_tbl <- dplyr::bind_cols(
      tibble::tibble(year = integer()),
      summary_tbl
    )
  }

  list(by_row = by_row, by_item = by_item, summary = summary_tbl)
}

.tam_collapse_items <- function(items, mask) {
  vals <- sort(unique(stats::na.omit(items[mask])))
  if (length(vals) == 0L) {
    NA_character_
  } else {
    paste(vals, collapse = "; ")
  }
}

.tam_blank_chr <- function(x) {
  is.na(x) | !nzchar(trimws(x))
}

.tam_sum_finite <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    sum(x, na.rm = TRUE)
  }
}

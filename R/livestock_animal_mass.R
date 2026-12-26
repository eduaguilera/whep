#' Get typical animal mass by live-animal item and IPCC region.
#'
#' @description
#' Reads and validates WHEP's unified typical animal mass (TAM) table
#' (`inst/extdata/coefs/typical_animal_mass.csv`), providing one row per
#' `(item_code, item_cbs, region)` across all 22 live-animal items in
#' [animals_codes] and all 9 IPCC Tier 1 regions.
#'
#' Primary sources, verified directly against the published PDFs:
#' - **15 core livestock items** (`Cattle, dairy`, `Cattle, non-dairy`,
#'   `Buffalo`, `Sheep`, `Goats`, `Pigs`, `Hogs`, `Chickens, broilers`,
#'   `Chickens, layers`, `Ducks`, `Turkeys`, `Horses`, `Asses`, `Mules`,
#'   `Camels`): IPCC (2019) Refinement to the 2006 IPCC Guidelines, Vol. 4,
#'   Ch. 10, Annex 10A.2, Table 10A.5 (New), p. 10.117 (Tier 1 Mean column;
#'   PDF md5 `c1784e747af9bb307e93f4170c12679a`). `Buffalo` in North America
#'   and Oceania is printed `NA` in Table 10A.5 and marked `"unsourced"`.
#' - **Rabbits and hares** (`item_code = 1140`): 1.60 kg globally from
#'   IPCC (2006) Guidelines, Vol. 4, Ch. 10, Annex 10A.2, Table 10A-9
#'   (continued), p. 10.83, row `"Rabbits"`, column `"Mass (kg)"` (footnote c:
#'   GHG inventory of Italy, 2004; PDF md5 `97b97e8d0e4ca101c77fac2d63a0cb86`).
#' - **Camelids, other** (`item_code = 1157`): 65 kg globally from
#'   IPCC (2019) Refinement, Vol. 4, Ch. 10, Table 10.10 (Updated), p. 10.38,
#'   row `"Llamas and Alpacas"`, column `"Liveweight"` (citing Pinares-Patino
#'   et al., 2003 for alpacas; PDF md5 `c1784e747af9bb307e93f4170c12679a`).
#'   Note that Table 10.10 reports enteric-scaling liveweights rather than
#'   Table 10A.5 herd-mean masses.
#' - **Explicitly unsourced items** (`Geese`, `Rodents, other`,
#'   `Animals live nes`, `Bees`, `Game`): carry `tam_kg = NA_real_` and
#'   `coverage_status = "unsourced"` with notes recording why no IPCC mass is
#'   available rather than silently borrowing another species.
#'
#' @param item_cbs Optional character vector of live-animal item names
#'   matching [animals_codes]`$item_cbs`. `NULL` (default) returns all items.
#' @param region Optional character vector of IPCC Tier 1 region names
#'   (matching [ipcc_n_excretion_tier1]`$region`). `NULL` (default) returns
#'   all 9 regions.
#' @param include_unsourced Logical scalar; if `TRUE` (default), includes rows
#'   with `coverage_status == "unsourced"` and `tam_kg = NA_real_`. Set to
#'   `FALSE` to return only rows with a numeric typical animal mass.
#'
#' @return A tibble with columns `item_code`, `item_cbs`, `region`, `tam_kg`,
#'   `coverage_status` (`"sourced"`, `"borrowed"`, or `"unsourced"`),
#'   `borrowed_from`, `source`, `source_table`, `source_page`, `source_row`,
#'   and `notes`.
#' @export
#'
#' @examples
#' get_typical_animal_mass(
#'   item_cbs = c("Rabbits and hares", "Camelids, other", "Geese"),
#'   region = "Western Europe"
#' )
get_typical_animal_mass <- function(
  item_cbs = NULL,
  region = NULL,
  include_unsourced = TRUE
) {
  if (!rlang::is_bool(include_unsourced)) {
    cli::cli_abort(
      "{.arg include_unsourced} must be a single non-missing logical value."
    )
  }
  tbl <- whep_coef_table("typical_animal_mass") |>
    .coerce_tam_types() |>
    .validate_typical_animal_mass()

  .filter_tam_rows(
    tbl,
    item_cbs = item_cbs,
    region = region,
    include_unsourced = include_unsourced
  )
}

# Private helpers ----

#' Coerce typical animal mass table columns to their canonical types.
#' @noRd
.coerce_tam_types <- function(tbl) {
  .tam_check_df(tbl)
  .tam_check_cols(tbl)
  cols <- list(
    item_code = .tam_parse_item_code(tbl$item_code),
    item_cbs = .tam_to_chr(tbl$item_cbs),
    region = .tam_to_chr(tbl$region),
    tam_kg = .tam_parse_mass(tbl$tam_kg),
    coverage_status = .tam_to_chr(tbl$coverage_status),
    borrowed_from = .tam_to_chr(tbl$borrowed_from),
    source = .tam_to_chr(tbl$source),
    source_table = .tam_to_chr(tbl$source_table),
    source_page = .tam_to_chr(tbl$source_page),
    source_row = .tam_to_chr(tbl$source_row),
    notes = .tam_to_chr(tbl$notes)
  )
  tibble::new_tibble(cols, nrow = nrow(tbl)) |>
    whep_carry_access(tbl)
}

#' Validate schema and provenance invariants on typical animal mass rows.
#' @noRd
.validate_typical_animal_mass <- function(tbl) {
  .tam_check_df(tbl)
  .tam_check_cols(tbl)
  orig <- tbl
  tbl <- .tam_as_tibble(tbl)
  .tam_check_types(tbl)
  valid_status <- c("sourced", "borrowed", "unsourced")
  if (
    anyNA(tbl$item_code) ||
      any(tbl$item_code <= 0L) ||
      any(.tam_is_blank_chr(tbl$item_cbs)) ||
      any(.tam_is_blank_chr(tbl$region)) ||
      any(!tbl$coverage_status %in% valid_status)
  ) {
    cli::cli_abort(
      "Typical animal mass table has invalid key or {.field coverage_status} \\
       values.",
      class = "whep_invalid_tam_table"
    )
  }
  key_tbl <- tibble::new_tibble(
    .subset(tbl, c("item_cbs", "region")),
    nrow = nrow(tbl)
  )
  if (vctrs::vec_duplicate_any(key_tbl)) {
    cli::cli_abort(
      "Typical animal mass table has duplicate {.field (item_cbs, region)} \\
       keys.",
      class = "whep_invalid_tam_table"
    )
  }
  pair_tbl <- tibble::new_tibble(
    .subset(tbl, c("item_code", "item_cbs")),
    nrow = nrow(tbl)
  )
  pairs <- vctrs::vec_unique(pair_tbl)
  if (vctrs::vec_duplicate_any(pairs$item_cbs)) {
    cli::cli_abort(
      "Typical animal mass table maps {.field item_cbs} to conflicting \\
       {.field item_code} values.",
      class = "whep_invalid_tam_table"
    )
  }
  is_sourced <- tbl$coverage_status == "sourced"
  is_borrowed <- tbl$coverage_status == "borrowed"
  is_unsourced <- tbl$coverage_status == "unsourced"

  bad_sourced <- is_sourced &
    (is.na(tbl$tam_kg) |
      !is.finite(tbl$tam_kg) |
      tbl$tam_kg <= 0 |
      !is.na(tbl$borrowed_from) |
      .tam_is_blank_chr(tbl$source) |
      .tam_is_blank_chr(tbl$source_table) |
      .tam_is_blank_chr(tbl$source_page) |
      .tam_is_blank_chr(tbl$source_row))
  bad_borrowed <- is_borrowed &
    (is.na(tbl$tam_kg) |
      !is.finite(tbl$tam_kg) |
      tbl$tam_kg <= 0 |
      .tam_is_blank_chr(tbl$borrowed_from) |
      .tam_is_blank_chr(tbl$source))
  bad_unsourced <- is_unsourced &
    (!is.na(tbl$tam_kg) | is.nan(tbl$tam_kg) | !is.na(tbl$borrowed_from))

  if (
    any(is.nan(tbl$tam_kg)) ||
      any(bad_sourced) ||
      any(bad_borrowed) ||
      any(bad_unsourced)
  ) {
    cli::cli_abort(
      "Typical animal mass table violates {.field coverage_status} provenance \\
       invariants.",
      class = "whep_invalid_tam_table"
    )
  }
  whep_carry_access(tbl, orig)
}

#' Filter validated typical animal mass table by item, region and coverage.
#' @noRd
.filter_tam_rows <- function(tbl, item_cbs, region, include_unsourced) {
  .tam_check_df(tbl)
  .tam_check_cols(tbl)
  if (!rlang::is_bool(include_unsourced)) {
    cli::cli_abort(
      "{.arg include_unsourced} must be a single non-missing logical value."
    )
  }
  orig <- tbl
  tbl <- .tam_as_tibble(tbl)
  if (!is.null(item_cbs)) {
    if (!.tam_is_chr_vec(item_cbs) || anyNA(item_cbs)) {
      cli::cli_abort(
        "{.arg item_cbs} must be a character vector with no missing values."
      )
    }
    valid_items <- unique(tbl$item_cbs)
    unknown_items <- setdiff(item_cbs, valid_items)
    if (length(unknown_items) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg item_cbs} value{?s}: {.val {unknown_items}}.",
          i = "Valid items come from {.var animals_codes$item_cbs}."
        ),
        class = "whep_unknown_tam_item"
      )
    }
    tbl <- dplyr::filter(tbl, .data$item_cbs %in% .env$item_cbs)
  }
  if (!is.null(region)) {
    if (!.tam_is_chr_vec(region) || anyNA(region)) {
      cli::cli_abort(
        "{.arg region} must be a character vector with no missing values."
      )
    }
    valid_regions <- unique(tbl$region)
    unknown_regions <- setdiff(region, valid_regions)
    if (length(unknown_regions) > 0L) {
      cli::cli_abort(
        c(
          "Unknown {.arg region} value{?s}: {.val {unknown_regions}}.",
          i = "Valid IPCC regions: {.val {valid_regions}}."
        ),
        class = "whep_unknown_tam_region"
      )
    }
    tbl <- dplyr::filter(tbl, .data$region %in% .env$region)
  }
  if (!include_unsourced) {
    tbl <- dplyr::filter(tbl, .data$coverage_status != "unsourced")
  }
  .tam_as_tibble(tbl) |>
    whep_carry_access(orig)
}

#' TRUE when a character entry is missing or blank.
#' @noRd
.tam_is_blank_chr <- function(x) {
  is.na(x) | trimws(x) == ""
}

.tam_req_cols <- function() {
  c(
    "item_code",
    "item_cbs",
    "region",
    "tam_kg",
    "coverage_status",
    "borrowed_from",
    "source",
    "source_table",
    "source_page",
    "source_row",
    "notes"
  )
}

.tam_as_tibble <- function(tbl) {
  out <- tibble::new_tibble(.subset(tbl, seq_along(tbl)), nrow = nrow(tbl))
  whep_carry_access(out, tbl)
}

.tam_check_df <- function(tbl) {
  nms <- names(tbl)
  if (
    !is.data.frame(tbl) ||
      is.null(nms) ||
      anyNA(nms) ||
      anyDuplicated(nms) > 0L
  ) {
    cli::cli_abort(
      paste(
        "Typical animal mass table must be a data frame with unique",
        "column names."
      ),
      class = "whep_invalid_tam_table"
    )
  }
  invisible(NULL)
}

.tam_check_cols <- function(tbl) {
  missing_cols <- setdiff(.tam_req_cols(), names(tbl))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Typical animal mass table is missing column{?s} \\
       {.field {missing_cols}}.",
      class = "whep_invalid_tam_table"
    )
  }
  invisible(NULL)
}

.tam_check_types <- function(tbl) {
  chr_cols <- setdiff(.tam_req_cols(), c("item_code", "tam_kg"))
  ok_chr <- all(vapply(.subset(tbl, chr_cols), .tam_is_chr_vec, logical(1)))
  ok_code <- is.integer(tbl$item_code) && is.null(dim(tbl$item_code))
  ok_mass <- is.numeric(tbl$tam_kg) && is.null(dim(tbl$tam_kg))
  if (!ok_chr || !ok_code || !ok_mass) {
    cli::cli_abort(
      "Typical animal mass table has invalid column types.",
      class = "whep_invalid_tam_table"
    )
  }
  invisible(NULL)
}

.tam_is_chr_vec <- function(x) {
  is.character(x) && is.null(dim(x))
}

.tam_to_chr <- function(x) {
  if (is.list(x) || !is.null(dim(x))) {
    cli::cli_abort(
      "Typical animal mass character columns must be atomic vectors.",
      class = "whep_invalid_tam_table"
    )
  }
  as.character(x)
}

.tam_parse_item_code <- function(x) {
  if (is.list(x) || !is.null(dim(x)) || is.logical(x)) {
    cli::cli_abort(
      "Typical animal mass {.field item_code} must be integer values.",
      class = "whep_invalid_tam_table"
    )
  }
  if (is.integer(x)) {
    return(x)
  }
  if (is.numeric(x)) {
    bad <- is.nan(x) |
      (!is.na(x) &
        (!is.finite(x) | x != trunc(x) | abs(x) > .Machine$integer.max))
    if (any(bad)) {
      cli::cli_abort(
        "Typical animal mass {.field item_code} must contain exact integers.",
        class = "whep_invalid_tam_table"
      )
    }
    return(as.integer(x))
  }
  if (is.character(x) || is.factor(x)) {
    raw <- dplyr::na_if(trimws(as.character(x)), "")
    idx <- !is.na(raw)
    if (any(!stringr::str_detect(raw[idx], "\\A[+-]?[0-9]+\\z"))) {
      cli::cli_abort(
        "Typical animal mass {.field item_code} must contain exact integers.",
        class = "whep_invalid_tam_table"
      )
    }
    parsed <- rep(NA_integer_, length(raw))
    parsed[idx] <- suppressWarnings(as.integer(raw[idx]))
    if (anyNA(parsed[idx])) {
      cli::cli_abort(
        "Typical animal mass {.field item_code} overflows integer range.",
        class = "whep_invalid_tam_table"
      )
    }
    return(parsed)
  }
  cli::cli_abort(
    "Typical animal mass {.field item_code} must be integer values.",
    class = "whep_invalid_tam_table"
  )
}

.tam_parse_mass <- function(x) {
  if (is.list(x) || !is.null(dim(x))) {
    cli::cli_abort(
      "Typical animal mass {.field tam_kg} must be numeric.",
      class = "whep_invalid_tam_table"
    )
  }
  if (is.numeric(x)) {
    return(as.double(x))
  }
  if (is.logical(x) && all(is.na(x))) {
    return(rep(NA_real_, length(x)))
  }
  if (is.character(x) || is.factor(x)) {
    raw <- dplyr::na_if(trimws(as.character(x)), "")
    idx <- !is.na(raw)
    parsed <- rep(NA_real_, length(raw))
    parsed[idx] <- suppressWarnings(as.numeric(raw[idx]))
    if (anyNA(parsed[idx])) {
      cli::cli_abort(
        "Typical animal mass {.field tam_kg} contains non-numeric values.",
        class = "whep_invalid_tam_table"
      )
    }
    return(parsed)
  }
  cli::cli_abort(
    "Typical animal mass {.field tam_kg} must be numeric.",
    class = "whep_invalid_tam_table"
  )
}

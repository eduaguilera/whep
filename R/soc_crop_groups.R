# Crop groups for the soil carbon balance (Module B).
#
# The grouping convention is that of an earlier regional historical
# reconstruction, adopted here as a CONVENTION only (nothing is imported from
# it):
#
#   herbaceous crops pool into one group per irrigation regime, because they
#   rotate -- a wheat field this year is a barley field next year, so no
#   land-use-change event happens inside the pool;
#   woody crops keep their species, because an olive grove holds its land
#   from one year to the next;
#   irrigated and rainfed are separate groups throughout.
#
# The vocabulary is `items_prod_full`, which already carries `Herb_Woody`
# and the biomass species name per `item_prod_code` (128 herbaceous, 61
# woody among the primary crops; the three unclassified named items are
# derived products -- palm kernels, palm oil, cotton seed -- that carry no
# harvested area of their own).

#' Assign each crop to its soil-carbon crop group.
#'
#' @description
#' Map `item_prod_code` and an irrigation flag to the crop group the soil
#' carbon balance marches: `cropland_rainfed_herbaceous`,
#' `cropland_irrigated_herbaceous`, or one group per woody species such as
#' `cropland_rainfed_olive` (the species slug comes from `Name_biomass`, the
#' column the source implementation builds its category from, so it is "Olive"
#' rather than the `names_cats` key "Olives"). Every label keeps the `cropland_`
#' prefix, which is what lets the balance recognise a group as cropland for its
#' soil-cover curve, its C:N lookup and its water term without enumerating
#' groups.
#'
#' @param item_prod_code Integer vector of FAOSTAT production item codes.
#' @param irrigated Logical vector, recycled: is the area irrigated?
#' @param vocabulary The crop vocabulary, a tibble with `item_prod_code`,
#'   `Herb_Woody` and `Name_biomass`. Defaults to [items_prod_full].
#' @return A character vector of group labels, one per input element. An
#'   item with no `Herb_Woody` classification aborts, naming it: an
#'   unclassified crop silently pooled into the wrong group would move
#'   carbon between groups with nothing recording it.
#' @export
#' @examples
#' soc_crop_group(c(15L, 260L, 260L), irrigated = c(FALSE, FALSE, TRUE))
soc_crop_group <- function(
  item_prod_code,
  irrigated = FALSE,
  vocabulary = whep::items_prod_full
) {
  if (!is.data.frame(vocabulary)) {
    cli::cli_abort("{.arg vocabulary} must be a data frame.")
  }
  .check_columns(
    vocabulary,
    c("item_prod_code", "Herb_Woody", "Name_biomass"),
    "vocabulary"
  )
  if (!is.logical(irrigated) || anyNA(irrigated)) {
    cli::cli_abort(
      "{.arg irrigated} must be a logical vector with no {.code NA} values."
    )
  }
  code_in <- .soc_parse_crop_codes(item_prod_code)
  n <- .soc_recycle_len(length(code_in), length(irrigated))
  if (n == 0L) {
    return(character(0L))
  }
  code <- rep_len(code_in, n)
  irrig <- rep_len(irrigated, n)
  # items_prod_full stores the code as CHARACTER and carries a "Fallow" row
  # (data-raw/harmonization_tables.R), so the key is coerced explicitly here
  # rather than left to match()'s implicit coercion. Building a fresh ungrouped
  # tibble keeps grouped_df / data.table vocabularies from skewing distinct().
  voc <- tibble::new_tibble(
    .subset(vocabulary, c("item_prod_code", "Herb_Woody", "Name_biomass")),
    nrow = nrow(vocabulary)
  ) |>
    dplyr::mutate(
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code))
    ) |>
    dplyr::filter(!is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE)
  idx <- match(code, voc$item_prod_code)
  kind <- voc$Herb_Woody[idx]
  missing <- unique(code[is.na(idx) | is.na(kind) | !nzchar(kind)])
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "{length(missing)} crop{?s} ha{?s/ve} no {.field Herb_Woody} class:
       {.val {missing}}.",
      i = "Every crop in the carbon-input layer must be classified; an
           unclassified crop silently pooled into a group would move carbon
           between groups with nothing recording it.",
      i = "Add the row to {.file inst/extdata/harmonization/names_cats.csv}
           and rebuild with {.file data-raw/harmonization_tables.R}."
    ))
  }
  bad_kind <- !(kind %in% c("Herbaceous", "Woody"))
  if (any(bad_kind)) {
    cli::cli_abort(c(
      "Unrecognised {.field Herb_Woody} class for crop{?s}
       {.val {unique(code[bad_kind])}}.",
      x = "Found {.val {unique(kind[bad_kind])}}.",
      i = "Expected {.val Herbaceous} or {.val Woody}."
    ))
  }
  raw_slug <- .soc_species_slug(voc$Name_biomass[idx])
  bad_woody <- kind == "Woody" & (is.na(raw_slug) | !nzchar(raw_slug))
  if (any(bad_woody)) {
    cli::cli_abort(
      "Woody crop{?s} {.val {unique(code[bad_woody])}} ha{?s/ve} missing or
       empty {.field Name_biomass}."
    )
  }
  slug <- dplyr::if_else(kind == "Woody", raw_slug, "herbaceous")
  rainfed_lab <- paste0("cropland_rainfed_", slug, recycle0 = TRUE)
  irrig_lab <- paste0("cropland_irrigated_", slug, recycle0 = TRUE)
  data.table::fifelse(irrig, irrig_lab, rainfed_lab)
}

# Parse integer or whole-number numeric/character crop codes without warnings.
.soc_parse_crop_codes <- function(codes) {
  if (is.integer(codes)) {
    return(codes)
  }
  if (is.numeric(codes)) {
    non_na <- !is.na(codes)
    bad <- any(is.nan(codes)) ||
      any(
        !is.finite(codes[non_na]) |
          codes[non_na] != trunc(codes[non_na]) |
          abs(codes[non_na]) > .Machine$integer.max
      )
    if (bad) {
      cli::cli_abort("{.arg item_prod_code} must contain integer crop codes.")
    }
    return(as.integer(codes))
  }
  if (is.character(codes)) {
    non_na <- !is.na(codes)
    trimmed <- trimws(codes[non_na])
    ok_pat <- grepl("^[+-]?\\d+$", trimmed)
    parsed <- rep(NA_real_, length(trimmed))
    if (any(ok_pat)) {
      parsed[ok_pat] <- as.double(trimmed[ok_pat])
    }
    bad <- any(
      !ok_pat | !is.finite(parsed) | abs(parsed) > .Machine$integer.max
    )
    if (bad) {
      cli::cli_abort("{.arg item_prod_code} must contain integer crop codes.")
    }
    out <- rep(NA_integer_, length(codes))
    out[non_na] <- as.integer(parsed)
    return(out)
  }
  cli::cli_abort(
    "{.arg item_prod_code} must be an integer or character vector of crop
     codes."
  )
}

# Strict tidyverse scalar recycling length between item_prod_code and irrigated.
.soc_recycle_len <- function(n_code, n_irrig) {
  if (n_code == 0L && n_irrig <= 1L) {
    return(0L)
  }
  if (n_irrig == 0L && n_code <= 1L) {
    return(0L)
  }
  if (
    n_code > 0L &&
      n_irrig > 0L &&
      (n_code == n_irrig || n_code == 1L || n_irrig == 1L)
  ) {
    return(max(n_code, n_irrig))
  }
  cli::cli_abort(
    "Cannot recycle {.arg item_prod_code} (length {n_code}) with
     {.arg irrigated} (length {n_irrig})."
  )
}

# A species name as a label slug: lowercase, non-alphanumerics folded to one
# underscore, so "Peaches_nectarines" and "Peaches nectarines" agree and
# nothing downstream has to know the vocabulary's own spelling rules.
.soc_species_slug <- function(name) {
  name |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_+|_+$", "")
}

# Is a land-use label a crop group (or plain cropland)? The balance's cropland
# predicates key on this rather than on `== "cropland"`, so a grouped run and
# an ungrouped one flow through the same seams.
.soc_is_cropland <- function(land_use) {
  stringr::str_detect(stringr::str_to_lower(land_use), "^cropland")
}

# Is a class an IRRIGATED crop group? Only groups carry a regime; plain
# cropland has none, so it is never irrigated here.
.soc_is_irrigated_class <- function(land_use) {
  stringr::str_starts(stringr::str_to_lower(land_use), "cropland_irrigated_")
}

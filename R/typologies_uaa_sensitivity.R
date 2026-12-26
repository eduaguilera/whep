#' Reclassify typologies with Julia's and Josette's thresholds, on both area
#' bases
#'
#' @description Julia's and Josette's own typology methods
#'   (`Typologies_Julia.R`, `Typologies_Josette.R`) use published
#'   livestock-density thresholds of 0.5 and 1 LU/ha respectively, against
#'   utilised agricultural area (UAA: cropland, permanent pasture/shrubland
#'   and dehesa). `create_typologies_spain()` instead divides by the whole
#'   province area, with its own empirically-fit thresholds (0.25/0.3) --
#'   the two are not directly comparable as published.
#'
#'   This reclassifies the baseline typology with each literature threshold
#'   in turn (applied uniformly to `livestock_density_int`/`ext_lo`/
#'   `ext_hi`, since neither Julia's nor Josette's method draws Alice's
#'   intensive/extensive distinction within "specialized livestock"), on
#'   **both** area bases -- the whole-province `Livestock_density`
#'   `create_typologies_spain()` already computes, and a UAA-recomputed one
#'   -- so the two effects can be told apart: applying a literature
#'   threshold to the *wrong* (whole-province) denominator on its own is not
#'   the same test as applying it together with the UAA basis it was
#'   published against. Every other threshold (crop productivity, synthetic
#'   share, connected/disconnected) stays at its `.typology_thresholds()`
#'   value throughout, so only the livestock-density basis varies.
#'
#' These are sensitivity scenarios, not reproductions of the complete
#' published decision trees: the other WHEP rules stay fixed. Threshold
#' sources are Le Noe et al. (2017), section 3.2.2, p.49,
#' \doi{10.1016/j.scitotenv.2017.02.040}, and Garnier et al.
#' (2023), Figure 2a, \doi{10.1016/j.jenvman.2023.117732}.
#' Both use agricultural area; neither validates the empirically selected
#' WHEP whole-province thresholds. The studies share authors and should
#' not be counted as independent validation of the WHEP calibration.
#'
#' @param n_prov_destiny Nitrogen flows tibble, passed to
#'   `create_typologies_spain()` when `baseline` is `NULL`. If `NULL`,
#'   loaded automatically (slow).
#' @param npp_ygpit Land-use area tibble with `Year`, `Province_name`,
#'   `LandUse` and `Area_ygpit_ha`. If `NULL`, read from the `npp_ygpit` pin.
#' @param baseline Pre-computed indicator table from
#'   `create_typologies_spain()`, carrying `year`, `province_name`,
#'   `LU_total`, `Typology_base` and the other indicator columns
#'   `.classify_typology_base()` acts on. If `NULL`, computed automatically
#'   (slow).
#'
#' Inputs must resolve to dated polity identities. Duplicate aliases within a
#' source polity-year, missing/non-finite UAA, zero UAA and unresolved
#' territories abort with diagnostic rows; they never become classifications.
#'
#' @return A tibble with columns `source` (`"Julia"`/`"Josette"`),
#'   `uaa_threshold`, `area_basis` (`"whole_province"`/`"uaa"`),
#'   `agreement_pct` (share of province-years keeping the baseline's
#'   `Typology_base`), and `n_specialized_livestock` (province-years
#'   classified as either specialized-livestock category under that
#'   source/basis combination).
#' @export
#'
#' @examples
#' # A tiny fixture: two provinces/years, one clearly cropping-specialized
#' # (low density either way) and one where the UAA/whole-province area
#' # difference changes which side of a literature threshold it lands on.
#' baseline <- tibble::tribble(
#'   ~year, ~province_name, ~production_seminatural, ~production_crops,
#'   ~animal_ingestion, ~synthetic_share, ~crop_productivity, ~LU_total,
#'   ~Livestock_density, ~imported_feed_share, ~feed_from_seminatural_share,
#'   ~local_feed_share, ~Manure_share, ~Typology_base,
#'   2000, "Huesca", 1, 100, 5, 0.8, 40, 500,
#'   0.1, 0.1, 0.1,
#'   0.1, 0.1, "Specialized cropping systems (intensive)",
#'   2000, "Zaragoza", 1, 10, 50, 0.1, 40, 6000,
#'   0.4, 0.8, 0.1,
#'   0.1, 0.1, "Specialized livestock systems (extensive)"
#' )
#' npp_ygpit <- tibble::tribble(
#'   ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
#'   2000, "Huesca", "Cropland", 8000,
#'   2000, "Huesca", "Forest_high", 2000,
#'   2000, "Zaragoza", "Cropland", 4000,
#'   2000, "Zaragoza", "Pasture_Shrubland", 2000,
#'   2000, "Zaragoza", "Forest_high", 9000
#' )
#' sensitivity <- run_typology_area_sensitivity(
#'   npp_ygpit = npp_ygpit,
#'   baseline = baseline
#' )
run_typology_area_sensitivity <- function(
  n_prov_destiny = NULL,
  npp_ygpit = NULL,
  baseline = NULL
) {
  baseline <- baseline %||%
    create_typologies_spain(
      n_prov_destiny = n_prov_destiny,
      make_map = FALSE
    )
  baseline <- .uaa_key_panel(dplyr::ungroup(baseline))
  .uaa_require_columns(baseline, .uaa_classifier_columns())
  npp_ygpit <- npp_ygpit %||% whep_read_file("npp_ygpit")

  known_keys <- data.table::setDT(list(
    Year = as.double(baseline[["year"]]),
    Province_name = baseline[["province_name"]],
    reporting_polity_code = baseline[["reporting_polity_code"]]
  ))
  baseline_uaa <- .attach_uaa_density(
    baseline,
    npp_ygpit,
    known_keys = known_keys
  )

  area_bases <- list(whole_province = baseline, uaa = baseline_uaa)
  base_typ <- baseline[["Typology_base"]]
  base_th <- .typology_thresholds()
  sources_tbl <- .literature_livestock_sources()
  grid <- tidyr::expand_grid(sources_tbl, area_basis = names(area_bases))

  rows <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    u_th <- grid[["uaa_threshold"]][[i]]
    ab <- grid[["area_basis"]][[i]]
    th <- base_th
    th$livestock_density_int <- u_th
    th$livestock_density_ext_lo <- u_th
    th$livestock_density_ext_hi <- u_th
    result <- .classify_typology_base(area_bases[[ab]], th)
    rows[[i]] <- .compute_uaa_agreement_keyed(
      base_typ,
      result[["Typology_base"]],
      grid[["source"]][[i]],
      u_th,
      ab
    )
  }
  out <- tibble::new_tibble(
    as.list(data.table::rbindlist(rows)),
    nrow = nrow(grid)
  )
  whep_carry_access(out, baseline, npp_ygpit)
}

# --- Private helpers ---------------------------------------------------------

#' @title Literature livestock-density thresholds to test ---------------------
#' @description Julia's and Josette's published UAA-based livestock-density
#' thresholds (see `run_typology_area_sensitivity()`'s description for why
#' these particular values, not the 0.4 `Typologies_Julia.R` itself codes).
#'
#' @return A tibble with `source` and `uaa_threshold`.
#' @keywords internal
#' @noRd
.literature_livestock_sources <- function() {
  tibble::tribble(
    ~source, ~uaa_threshold,
    "Julia", 0.5,
    "Josette", 1
  )
}

#' @title UAA (utilised agricultural area) per province-year ------------------
#' @description Cropland plus permanent pasture/shrubland plus dehesa,
#' matching the agricultural-area filter already used for kgN/ha indicators
#' (`typologies_kgN_ha.R`) -- unlike `create_typologies_spain()`'s own
#' `Area_ha`, which sums every `LandUse` including forest.
#'
#' @param npp_ygpit Output of `whep_read_file("npp_ygpit")`.
#'
#' @return A tibble with `Year`, `reporting_polity_code`, `Area_ha_uaa`.
#' @keywords internal
#' @noRd
.calculate_uaa_area <- function(npp_ygpit, known_keys = NULL) {
  .uaa_require_columns(
    npp_ygpit,
    c("Year", "Province_name", "LandUse", "Area_ygpit_ha")
  )
  lu_col <- npp_ygpit[["LandUse"]]
  if (is.factor(lu_col)) {
    lu_col <- as.character(lu_col)
  }
  if (!is.character(lu_col) || anyNA(lu_col) || any(!nzchar(lu_col))) {
    cli::cli_abort(
      "UAA source rows require explicit land-use categories.",
      class = "whep_uaa_missing_support"
    )
  }
  yr_col <- npp_ygpit[["Year"]]
  if (
    !is.numeric(yr_col) ||
      any(!is.finite(yr_col)) ||
      any(yr_col != floor(yr_col))
  ) {
    cli::cli_abort(
      "UAA source years must be supplied finite integers.",
      class = "whep_grafs_geography"
    )
  }
  keep <- which(lu_col %in% c("Cropland", "Pasture_Shrubland", "Dehesa"))
  sub_cols <- intersect(
    c("Year", "Province_name", "Area_ygpit_ha", "reporting_polity_code"),
    names(npp_ygpit)
  )
  sub_lst <- lapply(sub_cols, function(nm) npp_ygpit[[nm]][keep])
  names(sub_lst) <- sub_cols
  rows <- tibble::new_tibble(sub_lst, nrow = length(keep)) |>
    .uaa_polity_rows(known_keys = known_keys)

  area_v <- rows[["Area_ygpit_ha"]]
  if (!is.numeric(area_v) || any(!is.finite(area_v) | area_v < 0)) {
    cli::cli_abort(
      "UAA requires finite, non-negative supplied area values.",
      class = "whep_uaa_missing_support"
    )
  }

  if (nrow(rows) == 0L) {
    empty <- tibble::tibble(
      Year = rows[["Year"]][0L],
      reporting_polity_code = character(0L),
      Area_ha_uaa = double(0L)
    )
    return(whep_carry_access(empty, npp_ygpit))
  }

  dt <- data.table::setDT(list(
    year = rows[["Year"]],
    reporting_polity_code = rows[["reporting_polity_code"]],
    Province_name = rows[["Province_name"]],
    Area_ha_uaa = as.double(area_v)
  ))
  by_alias <- dt[,
    lapply(.SD, sum),
    by = c("year", "reporting_polity_code", "Province_name"),
    .SDcols = "Area_ha_uaa"
  ]
  if (anyDuplicated(by_alias, by = c("year", "reporting_polity_code")) > 0L) {
    cnt <- by_alias[,
      list(uaa_source_labels = .N),
      by = c("year", "reporting_polity_code")
    ]
    cnt <- cnt[cnt[["uaa_source_labels"]] > 1L, ]
    aliases <- tibble::new_tibble(as.list(cnt), nrow = nrow(cnt))
    cli::cli_abort(
      "Multiple source aliases supply the same polity-year UAA.",
      class = "whep_uaa_duplicate_identity",
      unresolved = aliases
    )
  }

  out <- tibble::new_tibble(
    list(
      Year = by_alias[["year"]],
      reporting_polity_code = by_alias[["reporting_polity_code"]],
      Area_ha_uaa = by_alias[["Area_ha_uaa"]]
    ),
    nrow = nrow(by_alias)
  )
  whep_carry_access(out, npp_ygpit)
}

.compute_uaa_agreement_keyed <- function(
  base_typ,
  res_typ,
  source,
  uaa_threshold,
  area_basis
) {
  if (anyNA(base_typ) || anyNA(res_typ)) {
    cli::cli_abort(
      "Agreement requires complete classifications on identical polity-years.",
      class = "whep_uaa_missing_support"
    )
  }
  specialized <- c(
    "Specialized livestock systems (intensive)",
    "Specialized livestock systems (extensive)"
  )
  data.table::data.table(
    source = source,
    uaa_threshold = uaa_threshold,
    area_basis = area_basis,
    agreement_pct = mean(base_typ == res_typ) * 100,
    n_specialized_livestock = sum(res_typ %in% specialized)
  )
}

#' @title Agreement and specialized-livestock count for one source/basis -----
#' @description Compares one literature-threshold reclassification (on
#' either area basis) against the baseline `Typology_base`, alongside how
#' many province-years land in either specialized-livestock category under
#' the tested combination -- the count `run_typology_sensitivity()` doesn't
#' need, since this comparison is specifically about that category shifting.
#'
#' @param baseline Original `create_typologies_spain()` output.
#' @param result `baseline` reclassified with the tested threshold, on
#' either area basis.
#' @param source `"Julia"` or `"Josette"`.
#' @param uaa_threshold The literature threshold tested.
#' @param area_basis `"whole_province"` or `"uaa"`.
#'
#' @return A one-row tibble with `source`, `uaa_threshold`, `area_basis`,
#' `agreement_pct` and `n_specialized_livestock`.
#' @keywords internal
#' @noRd
.compute_uaa_agreement <- function(
  baseline,
  result,
  source,
  uaa_threshold,
  area_basis
) {
  baseline <- .uaa_key_panel(baseline)
  result <- .uaa_key_panel(result)

  b_dt <- data.table::setDT(list(
    year = as.double(baseline[["year"]]),
    reporting_polity_code = baseline[["reporting_polity_code"]]
  ))
  r_dt <- data.table::setDT(list(
    year = as.double(result[["year"]]),
    reporting_polity_code = result[["reporting_polity_code"]]
  ))
  idx <- r_dt[
    b_dt,
    on = c("year", "reporting_polity_code"),
    which = TRUE
  ]
  miss_mask <- is.na(idx)
  has_extra <- nrow(r_dt) != nrow(b_dt) || any(miss_mask)
  if (
    any(miss_mask) ||
      has_extra ||
      anyNA(baseline[["Typology_base"]]) ||
      anyNA(result[["Typology_base"]])
  ) {
    missing <- baseline[miss_mask, , drop = FALSE]
    cli::cli_abort(
      "Agreement requires complete classifications on identical polity-years.",
      class = "whep_uaa_missing_support",
      unresolved = missing
    )
  }

  row_dt <- .compute_uaa_agreement_keyed(
    baseline[["Typology_base"]],
    result[["Typology_base"]][idx],
    source,
    uaa_threshold,
    area_basis
  )
  out <- tibble::new_tibble(as.list(row_dt), nrow = 1L)
  whep_carry_access(out, baseline, result)
}


.uaa_classifier_columns <- function() {
  c(
    "production_seminatural",
    "production_crops",
    "animal_ingestion",
    "synthetic_share",
    "crop_productivity",
    "LU_total",
    "Livestock_density",
    "imported_feed_share",
    "feed_from_seminatural_share",
    "local_feed_share",
    "Manure_share"
  )
}

.uaa_require_columns <- function(rows, columns) {
  if (!all(rlang::has_name(rows, columns))) {
    cli::cli_abort(
      "UAA input requires columns {.val {columns}}.",
      class = "whep_uaa_missing_support"
    )
  }
}

# Source names are resolved only at ingestion. No unknown label is used as a
# substitute identity: the pre-1927 Canary source territories remain subject
# to whep-polities#741. Expose the unresolved observations instead of silently
# classifying a missing denominator or matching historical names.
.uaa_polity_rows <- function(rows, known_keys = NULL) {
  .uaa_require_columns(rows, c("Year", "Province_name"))
  rows_in <- rows
  if (data.table::is.data.table(rows)) {
    rows <- tibble::new_tibble(
      as.list(data.table::copy(rows)),
      nrow = nrow(rows)
    )
  }
  supplied <- if (rlang::has_name(rows, "reporting_polity_code")) {
    rows[["reporting_polity_code"]]
  }

  prov <- rows[["Province_name"]]
  if (is.factor(prov)) {
    prov <- as.character(prov)
    rows[["Province_name"]] <- prov
  }
  yr <- rows[["Year"]]
  if (
    !is.character(prov) ||
      anyNA(prov) ||
      any(!nzchar(prov)) ||
      !is.numeric(yr) ||
      any(!is.finite(yr)) ||
      any(yr != floor(yr))
  ) {
    cli::cli_abort(
      "GRAFS province labels and integer years must be supplied.",
      class = "whep_grafs_geography"
    )
  }

  n_rows <- nrow(rows)
  if (n_rows == 0L) {
    rows[["reporting_polity_code"]] <- character(0L)
    if (rlang::has_name(rows, "grafs_geography_key")) {
      rows[["grafs_geography_key"]] <- NULL
    }
    return(whep_carry_access(rows, rows_in))
  }

  key_dt <- data.table::setDT(list(Year = as.double(yr), Province_name = prov))
  uniq_dt <- unique(key_dt)
  n_uniq <- nrow(uniq_dt)
  uniq_rpc <- rep(NA_character_, n_uniq)
  need_res <- seq_len(n_uniq)
  if (!is.null(known_keys) && nrow(known_keys) > 0L) {
    hit <- known_keys[uniq_dt, on = c("Year", "Province_name"), which = TRUE]
    found <- !is.na(hit)
    if (any(found)) {
      uniq_rpc[found] <- known_keys[["reporting_polity_code"]][hit[found]]
      need_res <- which(!found)
    }
  }
  if (length(need_res) > 0L) {
    miss_tbl <- tibble::new_tibble(
      list(
        Year = uniq_dt[["Year"]][need_res],
        Province_name = uniq_dt[["Province_name"]][need_res]
      ),
      nrow = length(need_res)
    )
    miss_res <- .grafs_province_keys(miss_tbl)
    uniq_rpc[need_res] <- miss_res[["reporting_polity_code"]]
  }

  idx <- uniq_dt[key_dt, on = c("Year", "Province_name"), which = TRUE]
  resolved_rpc <- uniq_rpc[idx]

  invalid <- is.na(resolved_rpc)
  if (!is.null(supplied)) {
    invalid <- invalid | is.na(supplied) | supplied != resolved_rpc
  }
  if (any(invalid)) {
    rows[["reporting_polity_code"]] <- resolved_rpc
    rows[["grafs_geography_key"]] <- dplyr::coalesce(
      resolved_rpc,
      paste0("unresolved:nitrogen-spain:", prov)
    )
    unresolved <- rows[invalid, , drop = FALSE]
    if (!is.null(supplied)) {
      unresolved[["supplied_polity_code"]] <- supplied[invalid]
    }
    cli::cli_abort(
      "UAA sensitivity requires consistent, resolved dated polity identities.",
      class = "whep_uaa_unresolved_identity",
      unresolved = unresolved
    )
  }
  rows[["reporting_polity_code"]] <- resolved_rpc
  if (rlang::has_name(rows, "grafs_geography_key")) {
    rows[["grafs_geography_key"]] <- NULL
  }
  whep_carry_access(rows, rows_in)
}

.uaa_key_panel <- function(rows) {
  .uaa_require_columns(rows, c("year", "province_name", "Typology_base"))
  typ <- rows[["Typology_base"]]
  if (
    nrow(rows) == 0L ||
      anyNA(typ) ||
      any(!nzchar(as.character(typ)))
  ) {
    cli::cli_abort(
      "Typology sensitivity requires a non-empty classified panel.",
      class = "whep_uaa_missing_support"
    )
  }
  rows_in <- rows
  if (data.table::is.data.table(rows)) {
    rows <- tibble::new_tibble(
      as.list(data.table::copy(rows)),
      nrow = nrow(rows)
    )
  }
  nms <- names(rows)
  nms[nms == "year"] <- "Year"
  nms[nms == "province_name"] <- "Province_name"
  names(rows) <- nms
  rows <- .uaa_polity_rows(rows)
  nms <- names(rows)
  nms[nms == "Year"] <- "year"
  nms[nms == "Province_name"] <- "province_name"
  names(rows) <- nms

  k_dt <- data.table::setDT(list(
    year = rows[["year"]],
    reporting_polity_code = rows[["reporting_polity_code"]]
  ))
  if (anyDuplicated(k_dt) > 0L) {
    cnt <- k_dt[, list(n = .N), by = c("year", "reporting_polity_code")]
    cnt <- cnt[cnt[["n"]] > 1L, ]
    data.table::setorderv(cnt, c("year", "reporting_polity_code"))
    duplicates <- tibble::new_tibble(as.list(cnt), nrow = nrow(cnt))
    cli::cli_abort(
      "Typology panel has repeated dated polity identities.",
      class = "whep_uaa_duplicate_identity",
      unresolved = duplicates
    )
  }
  whep_carry_access(rows, rows_in)
}

.attach_uaa_density <- function(baseline, npp_ygpit, known_keys = NULL) {
  .uaa_require_columns(baseline, c("LU_total", "Livestock_density"))
  lu_v <- baseline[["LU_total"]]
  ld_v <- baseline[["Livestock_density"]]
  if (
    !is.numeric(lu_v) ||
      any(!is.finite(lu_v) | lu_v < 0) ||
      !is.numeric(ld_v) ||
      any(!is.finite(ld_v) | ld_v < 0)
  ) {
    cli::cli_abort(
      "Sensitivity requires finite, non-negative livestock indicators.",
      class = "whep_uaa_missing_support"
    )
  }
  .uaa_require_columns(npp_ygpit, "Year")
  npp_yr <- npp_ygpit[["Year"]]
  if (
    !is.numeric(npp_yr) ||
      any(!is.finite(npp_yr)) ||
      any(npp_yr != floor(npp_yr))
  ) {
    cli::cli_abort(
      "UAA source years must be supplied finite integers.",
      class = "whep_grafs_geography"
    )
  }

  keep_yr <- which(npp_yr %in% baseline[["year"]])
  npp_sub <- npp_ygpit[keep_yr, , drop = FALSE]
  area <- .calculate_uaa_area(npp_sub, known_keys = known_keys)

  b_dt <- data.table::setDT(list(
    year = as.double(baseline[["year"]]),
    reporting_polity_code = baseline[["reporting_polity_code"]]
  ))
  a_dt <- data.table::setDT(list(
    year = as.double(area[["Year"]]),
    reporting_polity_code = area[["reporting_polity_code"]]
  ))
  idx <- a_dt[b_dt, on = c("year", "reporting_polity_code"), which = TRUE]
  area_uaa <- area[["Area_ha_uaa"]][idx]

  result <- baseline
  result[["Area_ha_uaa"]] <- area_uaa
  bad <- !is.finite(area_uaa) | area_uaa <= 0
  if (any(bad)) {
    unresolved <- result[bad, , drop = FALSE]
    cli::cli_abort(
      "Every classified polity-year requires supplied positive UAA.",
      class = "whep_uaa_missing_support",
      unresolved = unresolved
    )
  }
  result[["Livestock_density"]] <- lu_v / area_uaa
  whep_carry_access(result, baseline, npp_ygpit)
}

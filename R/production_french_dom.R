# French overseas departments (DOM) crop coverage gap diagnostic and opt-in
# external supplement folding (whep#1596).
#
# From 2007 onward, FAOSTAT folds Guadeloupe (87, GLP-1816-2025), Martinique
# (135, MTQ-1816-2025), French Guiana (69, GUF-1946-2025), and Reunion (182,
# REU-1946-2025) into France (68, FRA-1919-2025) rather than publishing them
# separately. On the cached faostat-production pin (2000-2024), all four DOM
# stop reporting after 2006 (zero rows in 2007-2024). France's livestock totals
# include the DOM from 2007 (Agreste "France entiere"), whereas DOM crops are
# absent from FAOSTAT France across 2007-2023 for 18 crops led by sugar cane
# (2,841,615 t on 41,839 ha in 2006) and delayed until 2018 for bananas
# (311,630 t on 11,365 ha in 2006; absent 2007-2017, present 2018-2023).
#
# Default production stays unchanged per Policy 18: `supplement_french_dom_crops`
# defaults to `method = "none"`, and `method = "fold_into_france"` is strictly
# opt-in with overlap guards so years FAOSTAT France already reports (such as
# bananas 2018-2023) are never double-counted.

.fdom_france_polity <- "FRA-1919-2025"
.fdom_france_area_code <- 68L
.fdom_polities <- c(
  "GUF-1946-2025",
  "GLP-1816-2025",
  "MTQ-1816-2025",
  "REU-1946-2025"
)

.fdom_methods <- function() {
  c("none", "fold_into_france")
}

.fdom_overlap_policies <- function() {
  c("keep_france", "abort")
}

.fdom_status_levels <- function() {
  c("absent_in_france", "delayed_in_france", "present_in_france")
}

.fdom_mass_units <- function() {
  c("tonnes", "t", "kt", "1000 t", "1000 tonnes", "kg", "g", "mg")
}

.fdom_area_units <- function() {
  c("ha", "kha", "1000 ha", "km2", "m2")
}

#' Diagnose French overseas departments crop gap in primary production
#'
#' @description
#' Measures the post-cutover crop coverage gap for the four French overseas
#' departments (`GUF-1946-2025` French Guiana, `GLP-1816-2025` Guadeloupe,
#' `MTQ-1816-2025` Martinique, and `REU-1946-2025` Reunion) relative to France
#' (`FRA-1919-2025`) in a primary production table (`whep#1596`).
#'
#' From `cutover_year` (`2007L`), FAOSTAT stops reporting the four departments
#' separately and folds them into France (`68`). Livestock stocks switch to
#' "France entiere" coverage immediately, whereas DOM crops such as sugar cane
#' (`156`) remain absent from France (`absent_in_france`) and bananas (`486`)
#' are missing in `2007-2017` before appearing in `2018-2023`
#' (`delayed_in_france`).
#'
#' Non-mutating diagnostic. Alters no published production value.
#'
#' @param production Data frame, tibble, or `data.table` carrying primary
#'   production rows with `year`, `item_prod_code`, `value`, a territorial key
#'   (`polity_code`, `reporting_polity_code`, or legacy `area_code` resolved
#'   year-aware via [add_polity_code()]), and at least one of `element`
#'   (`"production"` / `"area_harvested"`) or `unit` (`"tonnes"` / `"t"` /
#'   `"ha"`). Non-crop items and ratio or livestock units are ignored.
#' @param cutover_year Single integer calendar year when separate DOM reporting
#'   ends and France coverage begins. Defaults to `2007L`.
#' @param baseline_years Non-empty integer vector of pre-cutover years strictly
#'   before `cutover_year` used to measure baseline DOM crop output. Defaults
#'   to `2004L:2006L`.
#'
#' @returns A named list with two tibbles:
#'   - `by_item`: one row per active DOM `(item_prod_code, element)` with
#'     `item_prod_code`, `item_prod_name`, `element`, `unit`,
#'     `dom_baseline_mean`, `dom_baseline_years_n`, `dom_n_polities_baseline`,
#'     `dom_last_pre_year`, `dom_last_pre_value`, `dom_post_n_years`,
#'     `dom_post_total`, `dom_has_post_residual`, `france_pre_n_years`,
#'     `france_pre_mean`, `france_post_n_years`, `france_post_first_year`,
#'     `france_post_last_year`, `france_post_missing_years`,
#'     `france_post_mean`, and `status` (`"absent_in_france"`,
#'     `"delayed_in_france"`, or `"present_in_france"`).
#'   - `summary`: aggregated totals by `(element, unit, status)` with
#'     `n_items`, `dom_baseline_mean_total`, `dom_last_pre_total`,
#'     `dom_post_residual_total`, `n_items_post_residual`, and
#'     `share_of_dom_baseline`.
#'
#' @export
#'
#' @examples
#' prod_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
#'   2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1882261,
#'   2006L, "GLP-1816-2025", 486L,            "production", "tonnes",  110000,
#'   2007L, "FRA-1919-2025", 15L,             "production", "tonnes", 32000000,
#'   2018L, "FRA-1919-2025", 486L,            "production", "tonnes",  190750
#' )
#' diag <- diagnose_french_dom_crop_gap(prod_ex)
#' diag$by_item[, c("item_prod_code", "status", "dom_last_pre_value")]
diagnose_french_dom_crop_gap <- function(
  production,
  cutover_year = 2007L,
  baseline_years = 2004L:2006L
) {
  .fdom_validate_frame(production, arg = "production")
  cutover <- .fdom_validate_cutover(cutover_year)
  base_yrs <- .fdom_validate_baseline(baseline_years, cutover)

  norm <- .fdom_normalise_measure(
    production,
    arg = "production",
    allow_non_crop = TRUE
  )
  pol_df <- .ensure_polity_key(production)

  dt <- .fdom_build_diag_dt(pol_df, norm)
  if (nrow(dt) == 0L) {
    res <- .fdom_diag_empty_result()
    return(lapply(res, whep_carry_access, production))
  }

  u_yrs <- unique(pol_df[["year"]])
  all_years <- sort(as.integer(u_yrs[!is.na(u_yrs)]))
  base_present <- intersect(base_yrs, all_years)
  base_denom <- max(length(base_present), 1L)
  post_years <- all_years[all_years >= cutover]

  by_item <- whep_carry_access(
    .fdom_build_diag_items(
      dt = dt,
      cutover = cutover,
      base_yrs = base_yrs,
      base_denom = base_denom,
      post_years = post_years
    ),
    production
  )
  summary_tbl <- whep_carry_access(
    .fdom_build_diag_summary(by_item),
    production
  )
  list(by_item = by_item, summary = summary_tbl)
}

#' Fold external French overseas departments crop supplement into France
#'
#' @description
#' Optionally folds external crop production or harvested-area rows for the
#' four French overseas departments (`GUF-1946-2025`, `GLP-1816-2025`,
#' `MTQ-1816-2025`, `REU-1946-2025`, or pre-aggregated `FRA-1919-2025` DOM
#' totals from Agreste, DAAF, or Eurostat) into France's active polity
#' (`FRA-1919-2025`) (`whep#1596`).
#'
#' Default `method = "none"` returns `production` unchanged (Policy 18).
#' Opt-in `method = "fold_into_france"` aggregates positive external rows per
#' `(year, item_prod_code, element)` into `FRA-1919-2025`, stamps provenance in
#' `method_french_dom`, enforces `overlap_policy` so cells where France (or a
#' separate DOM row) already has positive output are never double-counted
#' (for example bananas in `2018-2023`), and verifies exact mass conservation
#' (`abs((after - before) - added) <= 1e-12 * max(1, added)`).
#'
#' @param production Data frame, tibble, or `data.table` of primary production
#'   rows carrying `year`, `item_prod_code`, `value`, a territorial key
#'   (`polity_code`, `reporting_polity_code`, or `area_code`), and at least one
#'   of `element` or `unit`.
#' @param dom_supplement Data frame, tibble, or `data.table` of external DOM
#'   crop rows to fold into `FRA-1919-2025`. Required when
#'   `method = "fold_into_france"`; ignored when `method = "none"`. Every row
#'   must resolve to one of the four DOM polities (`GUF-1946-2025`,
#'   `GLP-1816-2025`, `MTQ-1816-2025`, `REU-1946-2025`) or `FRA-1919-2025`,
#'   carry non-negative finite `value`, and use crop total elements/units
#'   compatible with `production`.
#' @param method Character string selecting the handling mode:
#'   - `"none"` (default): returns `production` unchanged.
#'   - `"fold_into_france"`: aggregates non-overlapping positive
#'     `dom_supplement` rows into `FRA-1919-2025` and records provenance in
#'     `method_french_dom`.
#' @param overlap_policy Character string controlling behaviour when a positive
#'   `dom_supplement` `(year, item_prod_code, element)` cell overlaps an
#'   existing positive row in France (`FRA-1919-2025`) or in any DOM polity:
#'   - `"keep_france"` (default): skips overlapping supplement cells without
#'     altering existing rows and records skipped counts in the
#'     `"french_dom_summary"` attribute.
#'   - `"abort"`: raises a classed error (`whep_error_french_dom_overlap`).
#'
#' @returns When `method = "none"`, returns `production` unchanged. When
#'   `method = "fold_into_france"`, returns a tibble preserving the columns of
#'   `production` (adding `polity_code` if absent on legacy input) plus
#'   `method_french_dom` (`"none"` for untouched rows, `"fold_into_france"` for
#'   folded rows), with audit metadata attached in the `"french_dom_summary"`
#'   attribute.
#'
#' @export
#'
#' @examples
#' prod_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
#'   2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1882261,
#'   2018L, "FRA-1919-2025", 486L,            "production", "tonnes",  190750
#' )
#' supp_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
#'   2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1850000,
#'   2007L, "GLP-1816-2025", 156L,            "production", "tonnes",  760000,
#'   2018L, "GLP-1816-2025", 486L,            "production", "tonnes",   65000
#' )
#' folded <- supplement_french_dom_crops(
#'   prod_ex,
#'   supp_ex,
#'   method = "fold_into_france",
#'   overlap_policy = "keep_france"
#' )
#' folded[folded$polity_code == "FRA-1919-2025", ]
supplement_french_dom_crops <- function(
  production,
  dom_supplement = NULL,
  method = c("none", "fold_into_france"),
  overlap_policy = c("keep_france", "abort")
) {
  method <- rlang::arg_match(method, .fdom_methods())
  overlap_policy <- rlang::arg_match(overlap_policy, .fdom_overlap_policies())

  .fdom_validate_frame(production, arg = "production")
  prod_norm <- .fdom_normalise_measure(
    production,
    arg = "production",
    allow_non_crop = TRUE
  )

  if (method == "none") {
    return(production)
  }

  supp_prep <- .fdom_prepare_supplement(
    dom_supplement = dom_supplement,
    prod_norm = prod_norm
  )
  out <- .fdom_apply_supplement(
    production = production,
    prod_norm = prod_norm,
    supp_prep = supp_prep,
    overlap_policy = overlap_policy
  )
  whep_carry_access(out, production, dom_supplement)
}

# -- Validation and measure normalisation -------------------------------------

.fdom_validate_frame <- function(df, arg) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_error_french_dom_input"
    )
  }
  req <- c("year", "item_prod_code", "value")
  miss <- req[!rlang::has_name(df, req)]
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} is missing required {cli::qty(miss)}column{?s}: {.field {miss}}.",
      class = "whep_error_french_dom_input"
    )
  }
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(rlang::has_name(df, geo_cols))) {
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must carry a territorial key column ",
        "({.field polity_code}, {.field reporting_polity_code}, or ",
        "{.field area_code})."
      ),
      class = "whep_error_french_dom_input"
    )
  }
  if (!rlang::has_name(df, "element") && !rlang::has_name(df, "unit")) {
    cli::cli_abort(
      "{.arg {arg}} must carry at least one of {.field element} or {.field unit}.",
      class = "whep_error_french_dom_input"
    )
  }
  .fdom_validate_numeric_cols(df, arg)
  invisible(TRUE)
}

.fdom_validate_numeric_cols <- function(df, arg) {
  if (nrow(df) == 0L) {
    return(invisible(TRUE))
  }
  vals <- df[["value"]]
  if (!is.numeric(vals)) {
    cli::cli_abort(
      "{.arg {arg}} column {.field value} must be numeric.",
      class = "whep_error_french_dom_input"
    )
  }
  if (!is.integer(vals) && any(is.infinite(vals))) {
    cli::cli_abort(
      "{.arg {arg}} column {.field value} contains non-finite values.",
      class = "whep_error_french_dom_input"
    )
  }
  yr_raw <- df[["year"]]
  if (!is.numeric(yr_raw)) {
    cli::cli_abort(
      "{.arg {arg}} column {.field year} must be numeric.",
      class = "whep_error_french_dom_input"
    )
  }
  if (!is.integer(yr_raw) && any(is.infinite(yr_raw))) {
    cli::cli_abort(
      "{.arg {arg}} column {.field year} contains non-finite values.",
      class = "whep_error_french_dom_input"
    )
  }
  invisible(TRUE)
}

.fdom_validate_cutover <- function(cutover_year) {
  ok <- is.numeric(cutover_year) &&
    length(cutover_year) == 1L &&
    !is.na(cutover_year) &&
    is.finite(cutover_year) &&
    cutover_year == as.integer(cutover_year)
  if (!ok) {
    cli::cli_abort(
      "{.arg cutover_year} must be a single finite integer year.",
      class = "whep_error_french_dom_input"
    )
  }
  as.integer(cutover_year)
}

.fdom_validate_baseline <- function(baseline_years, cutover_year) {
  ok <- is.numeric(baseline_years) &&
    length(baseline_years) >= 1L &&
    all(!is.na(baseline_years) & is.finite(baseline_years)) &&
    all(baseline_years == as.integer(baseline_years))
  if (!ok) {
    cli::cli_abort(
      "{.arg baseline_years} must be a non-empty vector of finite integer years.",
      class = "whep_error_french_dom_input"
    )
  }
  yrs <- sort(unique(as.integer(baseline_years)))
  if (any(yrs >= cutover_year)) {
    cli::cli_abort(
      paste0(
        "Every year in {.arg baseline_years} must be strictly earlier than ",
        "{.arg cutover_year} ({.val {cutover_year}})."
      ),
      class = "whep_error_french_dom_input"
    )
  }
  yrs
}

.fdom_catalog_cache <- new.env(parent = emptyenv())

.fdom_ensure_catalog_cache <- function() {
  ipf <- whep::items_prod_full
  ac <- whep::animals_codes
  if (
    identical(.fdom_catalog_cache$ipf_src, ipf) &&
      identical(.fdom_catalog_cache$ac_src, ac)
  ) {
    return(.fdom_catalog_cache)
  }
  codes <- suppressWarnings(as.integer(ipf[["item_prod_code"]]))
  non_prim <- codes[
    !is.na(codes) & (is.na(ipf[["group"]]) | ipf[["group"]] != "Primary crops")
  ]
  anim_codes <- suppressWarnings(as.integer(ac[["Item_Code"]]))
  anim_codes <- anim_codes[!is.na(anim_codes)]
  # FAOSTAT QCL aggregate totals absent from `items_prod_full`
  fao_agg_extra <- c(2029L, 17530L)
  keep <- !is.na(codes) & !duplicated(codes)
  code_keys <- as.character(codes[keep])

  .fdom_catalog_cache$ipf_src <- ipf
  .fdom_catalog_cache$ac_src <- ac
  .fdom_catalog_cache$non_crop <- unique(c(non_prim, anim_codes, fao_agg_extra))
  .fdom_catalog_cache$name_lut <- stats::setNames(
    as.character(ipf[["item_prod"]][keep]),
    code_keys
  )
  .fdom_catalog_cache$cbs_lut <- stats::setNames(
    as.integer(ipf[["item_cbs_code"]][keep]),
    code_keys
  )
  .fdom_catalog_cache
}

.fdom_map_elem_levels <- function(el_low) {
  out <- rep(NA_character_, length(el_low))
  out[!is.na(el_low) & el_low == "production"] <- "production"
  out[
    !is.na(el_low) &
      el_low %in% c("area harvested", "area_harvested", "area")
  ] <- "area_harvested"
  out
}

.fdom_map_unit_levels <- function(u_low) {
  out <- rep(NA_character_, length(u_low))
  out[!is.na(u_low) & u_low %in% .fdom_mass_units()] <- "production"
  out[!is.na(u_low) & u_low %in% .fdom_area_units()] <- "area_harvested"
  out
}

.fdom_normalise_measure <- function(df, arg, allow_non_crop = TRUE) {
  has_el <- rlang::has_name(df, "element")
  has_u <- rlang::has_name(df, "unit")
  n <- nrow(df)

  if (n == 0L) {
    return(list(
      element = character(0L),
      raw_unit = character(0L),
      has_element = has_el,
      has_unit = has_u,
      unit_map = c(production = NA_character_, area_harvested = NA_character_),
      elem_style = c(
        production = "production",
        area_harvested = "area_harvested"
      )
    ))
  }

  raw_u <- if (has_u) as.character(df[["unit"]]) else rep(NA_character_, n)
  u_uniq <- if (has_u) unique(raw_u) else NA_character_
  u_idx <- if (has_u) match(raw_u, u_uniq) else rep(1L, n)
  u_trim_u <- stringr::str_trim(u_uniq)
  u_low_u <- tolower(u_trim_u)

  if (has_el) {
    raw_el <- as.character(df[["element"]])
    el_uniq <- unique(raw_el)
    el_idx <- match(raw_el, el_uniq)
    el_low_u <- stringr::str_trim(tolower(el_uniq))
    el_norm_u <- .fdom_map_elem_levels(el_low_u)
    if (!allow_non_crop && any(!is.na(el_uniq) & is.na(el_norm_u))) {
      bad <- sort(unique(el_uniq[!is.na(el_uniq) & is.na(el_norm_u)]))
      cli::cli_abort(
        paste0(
          "{.arg {arg}} contains unsupported {cli::qty(bad)}crop element{?s}: ",
          "{.val {bad}}."
        ),
        class = "whep_error_french_dom_input"
      )
    }

    if (has_u) {
      n_u <- length(u_uniq)
      if (as.double(length(el_uniq)) * as.double(n_u) <= .Machine$integer.max) {
        pcode <- (el_idx - 1L) * n_u + u_idx
        up <- unique(pcode)
        pe <- ((up - 1L) %/% n_u) + 1L
        pu <- ((up - 1L) %% n_u) + 1L
      } else {
        pdt <- unique(data.table::data.table(e = el_idx, u = u_idx))
        pe <- pdt[["e"]]
        pu <- pdt[["u"]]
      }
      p_elem <- el_norm_u[pe]
      .fdom_check_elem_unit_dim(p_elem, u_low_u[pu], u_uniq[pu], arg)
      unit_map <- .fdom_check_units_per_elem(p_elem, u_trim_u[pu], arg)
    } else {
      unit_map <- c(production = NA_character_, area_harvested = NA_character_)
    }

    elem <- el_norm_u[el_idx]
    el_style <- .fdom_capture_elem_style(el_norm_u, el_uniq)
  } else {
    el_norm_u <- .fdom_map_unit_levels(u_low_u)
    if (!allow_non_crop && any(!is.na(u_uniq) & is.na(el_norm_u))) {
      bad <- sort(unique(u_uniq[!is.na(u_uniq) & is.na(el_norm_u)]))
      cli::cli_abort(
        paste0(
          "{.arg {arg}} contains unsupported {cli::qty(bad)}crop unit{?s}: ",
          "{.val {bad}}."
        ),
        class = "whep_error_french_dom_input"
      )
    }
    unit_map <- .fdom_check_units_per_elem(el_norm_u, u_trim_u, arg)
    elem <- el_norm_u[u_idx]
    el_style <- c(production = "production", area_harvested = "area_harvested")
  }

  list(
    element = elem,
    raw_unit = raw_u,
    u_trim_u = u_trim_u,
    u_idx = u_idx,
    has_element = has_el,
    has_unit = has_u,
    unit_map = unit_map,
    elem_style = el_style
  )
}

.fdom_check_elem_unit_dim <- function(elem, u_low, raw_u, arg) {
  bad_prod <- !is.na(elem) &
    elem == "production" &
    !is.na(u_low) &
    !(u_low %in% .fdom_mass_units())
  if (any(bad_prod)) {
    bad <- sort(unique(raw_u[bad_prod]))
    cli::cli_abort(
      paste0(
        "{.arg {arg}} has {cli::qty(bad)}non-mass unit{?s} ({.val {bad}}) ",
        "under {.val production}."
      ),
      class = "whep_error_french_dom_mixed_units"
    )
  }
  bad_area <- !is.na(elem) &
    elem == "area_harvested" &
    !is.na(u_low) &
    !(u_low %in% .fdom_area_units())
  if (any(bad_area)) {
    bad <- sort(unique(raw_u[bad_area]))
    cli::cli_abort(
      paste0(
        "{.arg {arg}} has {cli::qty(bad)}non-area unit{?s} ({.val {bad}}) ",
        "under {.val area_harvested}."
      ),
      class = "whep_error_french_dom_mixed_units"
    )
  }
  invisible(TRUE)
}

.fdom_check_units_per_elem <- function(elem, trimmed_u, arg) {
  out <- c(production = NA_character_, area_harvested = NA_character_)
  for (el in names(out)) {
    idx <- !is.na(elem) & elem == el & !is.na(trimmed_u)
    if (!any(idx)) {
      next
    }
    u_vals <- sort(unique(trimmed_u[idx]))
    if (length(u_vals) > 1L) {
      cli::cli_abort(
        paste0(
          "{.arg {arg}} mixes multiple units ({.val {u_vals}}) within ",
          "{.val {el}}."
        ),
        class = "whep_error_french_dom_mixed_units"
      )
    }
    out[[el]] <- u_vals[[1L]]
  }
  out
}

.fdom_capture_elem_style <- function(elem, raw_el) {
  out <- c(production = "production", area_harvested = "area_harvested")
  for (el in names(out)) {
    idx <- !is.na(elem) & elem == el & !is.na(raw_el)
    if (any(idx)) {
      out[[el]] <- raw_el[idx][[1L]]
    }
  }
  out
}

.fdom_non_crop_codes <- function() {
  .fdom_ensure_catalog_cache()$non_crop
}

.fdom_item_name_lookup <- function() {
  .fdom_ensure_catalog_cache()$name_lut
}

.fdom_item_cbs_lookup <- function() {
  .fdom_ensure_catalog_cache()$cbs_lut
}

# -- Diagnostic helpers -------------------------------------------------------

.fdom_build_diag_dt <- function(pol_df, norm) {
  if (nrow(pol_df) == 0L) {
    return(data.table::data.table())
  }
  pol_chr <- as.character(pol_df[["polity_code"]])
  # Pre-filter to France + 4 DOM polities (~1-3% of global primary production)
  # before parsing item codes or resolving units.
  cand <- which(
    !is.na(pol_chr) &
      pol_chr %in% c(.fdom_france_polity, .fdom_polities) &
      !is.na(norm$element) &
      !is.na(pol_df[["year"]])
  )
  if (length(cand) == 0L) {
    return(data.table::data.table())
  }
  item_int <- suppressWarnings(as.integer(pol_df[["item_prod_code"]][cand]))
  keep_sub <- !is.na(item_int) & !(item_int %in% .fdom_non_crop_codes())
  if (rlang::has_name(pol_df, "live_anim_code")) {
    keep_sub <- keep_sub & is.na(pol_df[["live_anim_code"]][cand])
  }
  if (!any(keep_sub)) {
    return(data.table::data.table())
  }
  keep <- cand[keep_sub]
  el_k <- norm$element[keep]
  u_k <- if (norm$has_unit) {
    norm$u_trim_u[norm$u_idx[keep]]
  } else {
    rep(NA_character_, length(keep))
  }
  na_u <- is.na(u_k)
  if (any(na_u)) {
    defaults <- c(production = "tonnes", area_harvested = "ha")
    el_na <- el_k[na_u]
    u_k[na_u] <- dplyr::coalesce(
      unname(norm$unit_map[el_na]),
      unname(defaults[el_na])
    )
  }
  data.table::data.table(
    year = as.integer(pol_df[["year"]][keep]),
    polity_code = pol_chr[keep],
    item_prod_code = item_int[keep_sub],
    element = el_k,
    unit = u_k,
    value = as.double(pol_df[["value"]][keep])
  )
}

.fdom_build_diag_items <- function(
  dt,
  cutover,
  base_yrs,
  base_denom,
  post_years
) {
  dom_dt <- dt[polity_code %in% .fdom_polities]
  dom_pos <- dom_dt[!is.na(value) & value > 0]
  active_keys <- unique(
    dom_pos[
      year %in% base_yrs | year >= cutover,
      list(item_prod_code, element, unit)
    ]
  )
  if (nrow(active_keys) == 0L) {
    return(.fdom_diag_empty_items())
  }
  # Deduplicate unit per (item_prod_code, element) deterministically
  active_keys <- active_keys[
    !duplicated(active_keys[, list(item_prod_code, element)])
  ]

  dom_base <- .fdom_agg_dom_base(dom_pos[year %in% base_yrs], base_denom)
  dom_pre <- .fdom_agg_dom_pre(dom_pos[year < cutover])
  dom_post <- .fdom_agg_dom_post(dom_pos[year >= cutover])

  fra_pos <- dt[polity_code == .fdom_france_polity & !is.na(value) & value > 0]
  fra_pre <- .fdom_agg_fra_pre(fra_pos[year %in% base_yrs], base_denom)
  fra_post <- .fdom_agg_fra_post(fra_pos[year >= cutover], post_years)

  # Convert via new_tibble() so data.table's .internal.selfref never leaks.
  out <- tibble::new_tibble(
    list(
      item_prod_code = active_keys[["item_prod_code"]],
      element = active_keys[["element"]],
      unit = active_keys[["unit"]]
    ),
    nrow = nrow(active_keys)
  ) |>
    dplyr::left_join(dom_base, by = c("item_prod_code", "element")) |>
    dplyr::left_join(dom_pre, by = c("item_prod_code", "element")) |>
    dplyr::left_join(dom_post, by = c("item_prod_code", "element")) |>
    dplyr::left_join(fra_pre, by = c("item_prod_code", "element")) |>
    dplyr::left_join(fra_post, by = c("item_prod_code", "element"))

  .fdom_finalise_diag_items(out, cutover, length(post_years))
}

.fdom_agg_dom_base <- function(dt, base_denom) {
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      item_prod_code = integer(),
      element = character(),
      dom_baseline_mean = double(),
      dom_baseline_years_n = integer(),
      dom_n_polities_baseline = integer()
    ))
  }
  dt[,
    list(
      dom_baseline_mean = sum(value) / base_denom,
      dom_baseline_years_n = data.table::uniqueN(year),
      dom_n_polities_baseline = data.table::uniqueN(polity_code)
    ),
    by = c("item_prod_code", "element")
  ] |>
    tibble::as_tibble()
}

.fdom_agg_dom_pre <- function(dt) {
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      item_prod_code = integer(),
      element = character(),
      dom_last_pre_year = integer(),
      dom_last_pre_value = double()
    ))
  }
  dt[,
    list(
      dom_last_pre_year = max(year),
      dom_last_pre_value = sum(value[year == max(year)])
    ),
    by = c("item_prod_code", "element")
  ] |>
    tibble::as_tibble()
}

.fdom_agg_dom_post <- function(dt) {
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      item_prod_code = integer(),
      element = character(),
      dom_post_n_years = integer(),
      dom_post_total = double()
    ))
  }
  dt[,
    list(
      dom_post_n_years = data.table::uniqueN(year),
      dom_post_total = sum(value)
    ),
    by = c("item_prod_code", "element")
  ] |>
    tibble::as_tibble()
}

.fdom_agg_fra_pre <- function(dt, base_denom) {
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      item_prod_code = integer(),
      element = character(),
      france_pre_n_years = integer(),
      france_pre_mean = double()
    ))
  }
  dt[,
    list(
      france_pre_n_years = data.table::uniqueN(year),
      france_pre_mean = sum(value) / base_denom
    ),
    by = c("item_prod_code", "element")
  ] |>
    tibble::as_tibble()
}

.fdom_agg_fra_post <- function(dt, post_years) {
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      item_prod_code = integer(),
      element = character(),
      france_post_n_years = integer(),
      france_post_first_year = integer(),
      france_post_last_year = integer(),
      france_post_mean = double(),
      france_post_missing_years = integer()
    ))
  }
  dt[,
    list(
      france_post_n_years = data.table::uniqueN(year),
      france_post_first_year = min(year),
      france_post_last_year = max(year),
      france_post_mean = sum(value) / data.table::uniqueN(year),
      france_post_missing_years = sum(!(post_years %in% unique(year)))
    ),
    by = c("item_prod_code", "element")
  ] |>
    tibble::as_tibble()
}

.fdom_finalise_diag_items <- function(out, cutover, n_post_years) {
  name_lut <- .fdom_item_name_lookup()
  out <- out |>
    dplyr::mutate(
      item_prod_name = unname(name_lut[as.character(.data$item_prod_code)]),
      dom_baseline_mean = tidyr::replace_na(.data$dom_baseline_mean, 0),
      dom_baseline_years_n = tidyr::replace_na(
        as.integer(.data$dom_baseline_years_n),
        0L
      ),
      dom_n_polities_baseline = tidyr::replace_na(
        as.integer(.data$dom_n_polities_baseline),
        0L
      ),
      dom_last_pre_year = as.integer(.data$dom_last_pre_year),
      dom_last_pre_value = tidyr::replace_na(.data$dom_last_pre_value, 0),
      dom_post_n_years = tidyr::replace_na(
        as.integer(.data$dom_post_n_years),
        0L
      ),
      dom_post_total = tidyr::replace_na(.data$dom_post_total, 0),
      dom_has_post_residual = .data$dom_post_n_years > 0L,
      france_pre_n_years = tidyr::replace_na(
        as.integer(.data$france_pre_n_years),
        0L
      ),
      france_pre_mean = tidyr::replace_na(.data$france_pre_mean, 0),
      france_post_n_years = tidyr::replace_na(
        as.integer(.data$france_post_n_years),
        0L
      ),
      france_post_first_year = as.integer(.data$france_post_first_year),
      france_post_last_year = as.integer(.data$france_post_last_year),
      france_post_missing_years = tidyr::replace_na(
        as.integer(.data$france_post_missing_years),
        as.integer(n_post_years)
      ),
      france_post_mean = tidyr::replace_na(.data$france_post_mean, 0),
      status = dplyr::case_when(
        .data$france_post_n_years == 0L ~ "absent_in_france",
        .data$france_post_first_year > cutover ~ "delayed_in_france",
        .default = "present_in_france"
      )
    )

  status_ord <- match(out[["status"]], .fdom_status_levels())
  ord <- order(
    out[["element"]],
    status_ord,
    -out[["dom_baseline_mean"]],
    out[["item_prod_code"]]
  )
  out[
    ord,
    c(
      "item_prod_code",
      "item_prod_name",
      "element",
      "unit",
      "dom_baseline_mean",
      "dom_baseline_years_n",
      "dom_n_polities_baseline",
      "dom_last_pre_year",
      "dom_last_pre_value",
      "dom_post_n_years",
      "dom_post_total",
      "dom_has_post_residual",
      "france_pre_n_years",
      "france_pre_mean",
      "france_post_n_years",
      "france_post_first_year",
      "france_post_last_year",
      "france_post_missing_years",
      "france_post_mean",
      "status"
    )
  ]
}

.fdom_build_diag_summary <- function(by_item) {
  if (nrow(by_item) == 0L) {
    return(.fdom_diag_empty_summary())
  }
  out <- by_item |>
    dplyr::summarise(
      n_items = dplyr::n(),
      dom_baseline_mean_total = sum(.data$dom_baseline_mean),
      dom_last_pre_total = sum(.data$dom_last_pre_value),
      dom_post_residual_total = sum(.data$dom_post_total),
      n_items_post_residual = sum(.data$dom_has_post_residual),
      .by = c("element", "unit", "status")
    ) |>
    dplyr::mutate(
      .el_tot = sum(.data$dom_baseline_mean_total),
      share_of_dom_baseline = ifelse(
        .data$.el_tot > 0,
        .data$dom_baseline_mean_total / .data$.el_tot,
        0
      ),
      .by = "element"
    ) |>
    dplyr::select(-".el_tot")

  ord <- order(
    out[["element"]],
    match(out[["status"]], .fdom_status_levels())
  )
  out[ord, ]
}

.fdom_diag_empty_items <- function() {
  tibble::tibble(
    item_prod_code = integer(),
    item_prod_name = character(),
    element = character(),
    unit = character(),
    dom_baseline_mean = double(),
    dom_baseline_years_n = integer(),
    dom_n_polities_baseline = integer(),
    dom_last_pre_year = integer(),
    dom_last_pre_value = double(),
    dom_post_n_years = integer(),
    dom_post_total = double(),
    dom_has_post_residual = logical(),
    france_pre_n_years = integer(),
    france_pre_mean = double(),
    france_post_n_years = integer(),
    france_post_first_year = integer(),
    france_post_last_year = integer(),
    france_post_missing_years = integer(),
    france_post_mean = double(),
    status = character()
  )
}

.fdom_diag_empty_summary <- function() {
  tibble::tibble(
    element = character(),
    unit = character(),
    status = character(),
    n_items = integer(),
    dom_baseline_mean_total = double(),
    dom_last_pre_total = double(),
    dom_post_residual_total = double(),
    n_items_post_residual = integer(),
    share_of_dom_baseline = double()
  )
}

.fdom_diag_empty_result <- function() {
  list(
    by_item = .fdom_diag_empty_items(),
    summary = .fdom_diag_empty_summary()
  )
}

# -- Supplement folding helpers -----------------------------------------------

.fdom_prepare_supplement <- function(dom_supplement, prod_norm) {
  if (is.null(dom_supplement)) {
    cli::cli_abort(
      paste0(
        "{.arg dom_supplement} must be supplied when ",
        "{.arg method} = {.val fold_into_france}."
      ),
      class = "whep_error_french_dom_input"
    )
  }
  .fdom_validate_frame(dom_supplement, arg = "dom_supplement")
  raw_items <- dom_supplement[["item_prod_code"]]
  parsed_items <- suppressWarnings(as.integer(raw_items))
  if (any(!is.na(raw_items) & is.na(parsed_items))) {
    cli::cli_abort(
      paste0(
        "{.arg dom_supplement} column {.field item_prod_code} contains ",
        "non-integer values."
      ),
      class = "whep_error_french_dom_input"
    )
  }
  vals <- as.double(dom_supplement[["value"]])
  if (any(!is.na(vals) & vals < 0)) {
    cli::cli_abort(
      "{.arg dom_supplement} column {.field value} must be non-negative.",
      class = "whep_error_french_dom_input"
    )
  }
  supp_norm <- .fdom_normalise_measure(
    dom_supplement,
    arg = "dom_supplement",
    allow_non_crop = FALSE
  )
  .fdom_check_cross_units(prod_norm, supp_norm)

  pol_supp <- .ensure_polity_key(dom_supplement)
  allowed <- c(.fdom_polities, .fdom_france_polity)
  if (nrow(pol_supp) > 0L) {
    pol_chr <- as.character(pol_supp[["polity_code"]])
    bad_pol <- is.na(pol_chr) | !(pol_chr %in% allowed)
    if (any(bad_pol)) {
      bad_vals <- unique(pol_chr[bad_pol])
      cli::cli_abort(
        c(
          paste0(
            "{.arg dom_supplement} contains unsupported ",
            "{cli::qty(bad_vals)}polity code{?s}: {.val {bad_vals}}."
          ),
          "i" = "Allowed polities: {.val {allowed}}."
        ),
        class = "whep_error_french_dom_input"
      )
    }
  }

  agg <- .fdom_aggregate_supplement(pol_supp, supp_norm)
  list(agg = agg, supp_norm = supp_norm)
}

.fdom_check_cross_units <- function(prod_norm, supp_norm) {
  if (!prod_norm$has_unit || !supp_norm$has_unit) {
    return(invisible(TRUE))
  }
  for (el in names(supp_norm$unit_map)) {
    su <- supp_norm$unit_map[[el]]
    pu <- prod_norm$unit_map[[el]]
    if (!is.na(su) && !is.na(pu) && su != pu) {
      cli::cli_abort(
        paste0(
          "Unit mismatch for {.val {el}}: {.arg production} uses ",
          "{.val {pu}} while {.arg dom_supplement} uses {.val {su}}."
        ),
        class = "whep_error_french_dom_mixed_units"
      )
    }
  }
  invisible(TRUE)
}

.fdom_aggregate_supplement <- function(pol_supp, supp_norm) {
  if (nrow(pol_supp) == 0L) {
    return(.fdom_empty_supp_agg())
  }
  vals <- as.double(pol_supp[["value"]])
  yr <- as.integer(pol_supp[["year"]])
  item <- suppressWarnings(as.integer(pol_supp[["item_prod_code"]]))
  keep <- !is.na(vals) &
    vals > 0 &
    !is.na(yr) &
    !is.na(item) &
    !is.na(supp_norm$element)
  if (!any(keep)) {
    return(.fdom_empty_supp_agg())
  }
  src_vec <- if (rlang::has_name(pol_supp, "source")) {
    as.character(pol_supp[["source"]][keep])
  } else {
    rep("french_dom_supplement", sum(keep))
  }
  dt <- data.table::data.table(
    year = yr[keep],
    item_prod_code = item[keep],
    element = supp_norm$element[keep],
    value = vals[keep],
    source = src_vec
  )
  dt[,
    list(
      supp_value = sum(value),
      supp_source = .fdom_collapse_source(source)
    ),
    by = c("year", "item_prod_code", "element")
  ] |>
    tibble::as_tibble()
}

.fdom_collapse_source <- function(x) {
  vals <- sort(unique(x[!is.na(x) & nzchar(x)]))
  if (length(vals) == 0L) {
    return("french_dom_supplement")
  }
  paste(vals, collapse = "; ")
}

.fdom_empty_supp_agg <- function() {
  tibble::tibble(
    year = integer(),
    item_prod_code = integer(),
    element = character(),
    supp_value = double(),
    supp_source = character()
  )
}

.fdom_apply_supplement <- function(
  production,
  prod_norm,
  supp_prep,
  overlap_policy
) {
  base_pol <- .ensure_polity_key(production)
  base_out <- .fdom_as_tibble(base_pol)
  base_out <- .fdom_stamp_existing(base_out)

  agg <- supp_prep$agg
  if (nrow(agg) == 0L) {
    attr(base_out, "french_dom_summary") <- .fdom_empty_summary_attr(
      overlap_policy
    )
    return(base_out)
  }

  ov <- .fdom_classify_overlaps(base_out, prod_norm, agg)
  if (any(ov$is_overlap) && overlap_policy == "abort") {
    .fdom_abort_overlap(ov)
  }

  to_add <- ov[!ov$is_overlap, , drop = FALSE]
  skipped <- ov[ov$is_overlap, , drop = FALSE]

  dropped <- .fdom_drop_zero_placeholders(base_out, prod_norm, to_add)
  base_clean <- dropped$df
  after_elem <- c(dropped$elem, to_add[["element"]])
  new_rows <- .fdom_build_new_rows(
    template = base_clean,
    to_add = to_add,
    prod_norm = prod_norm,
    supp_norm = supp_prep$supp_norm
  )
  out <- dplyr::bind_rows(base_clean, new_rows)

  by_el <- .fdom_verify_conservation(
    before_df = production,
    before_norm = prod_norm,
    after_df = out,
    after_elem = after_elem,
    to_add = to_add,
    skipped = skipped,
    supp_norm = supp_prep$supp_norm
  )
  attr(out, "french_dom_summary") <- list(
    method = "fold_into_france",
    overlap_policy = overlap_policy,
    target_polity_code = .fdom_france_polity,
    n_supplement_cells = nrow(agg),
    n_added = nrow(to_add),
    n_skipped = nrow(skipped),
    n_skipped_france_overlap = sum(ov$is_france_overlap),
    n_skipped_dom_overlap = sum(ov$is_dom_overlap & !ov$is_france_overlap),
    by_element = by_el
  )
  out
}

.fdom_stamp_existing <- function(df) {
  if (!rlang::has_name(df, "method_french_dom")) {
    df[["method_french_dom"]] <- rep("none", nrow(df))
    return(df)
  }
  df[["method_french_dom"]] <- dplyr::coalesce(
    as.character(df[["method_french_dom"]]),
    "none"
  )
  df
}

.fdom_classify_overlaps <- function(base_out, prod_norm, agg) {
  if (nrow(base_out) == 0L) {
    agg[["is_france_overlap"]] <- rep(FALSE, nrow(agg))
    agg[["is_dom_overlap"]] <- rep(FALSE, nrow(agg))
    agg[["is_overlap"]] <- rep(FALSE, nrow(agg))
    return(agg)
  }
  pol <- as.character(base_out[["polity_code"]])
  rel <- which(!is.na(pol) & pol %in% c(.fdom_france_polity, .fdom_polities))
  if (length(rel) == 0L) {
    agg[["is_france_overlap"]] <- rep(FALSE, nrow(agg))
    agg[["is_dom_overlap"]] <- rep(FALSE, nrow(agg))
    agg[["is_overlap"]] <- rep(FALSE, nrow(agg))
    return(agg)
  }
  yr <- as.integer(base_out[["year"]][rel])
  item <- suppressWarnings(as.integer(base_out[["item_prod_code"]][rel]))
  el <- prod_norm$element[rel]
  val <- as.double(base_out[["value"]][rel])
  pol_r <- pol[rel]
  pos <- !is.na(val) & val > 0 & !is.na(yr) & !is.na(item) & !is.na(el)

  fra_idx <- pos & pol_r == .fdom_france_polity
  dom_idx <- pos & pol_r != .fdom_france_polity

  fra_keys <- paste(yr[fra_idx], item[fra_idx], el[fra_idx], sep = "|")
  dom_keys <- paste(yr[dom_idx], item[dom_idx], el[dom_idx], sep = "|")
  agg_keys <- paste(
    agg[["year"]],
    agg[["item_prod_code"]],
    agg[["element"]],
    sep = "|"
  )

  agg[["is_france_overlap"]] <- agg_keys %in% fra_keys
  agg[["is_dom_overlap"]] <- agg_keys %in% dom_keys
  agg[["is_overlap"]] <- agg[["is_france_overlap"]] | agg[["is_dom_overlap"]]
  agg
}

.fdom_abort_overlap <- function(ov) {
  bad <- ov[ov$is_overlap, , drop = FALSE]
  items <- sort(unique(bad[["item_prod_code"]]))
  yr_min <- min(bad[["year"]])
  yr_max <- max(bad[["year"]])
  cli::cli_abort(
    c(
      paste0(
        "Found {nrow(bad)} overlapping DOM supplement ",
        "{cli::qty(nrow(bad))}cell{?s} already present with positive values ",
        "in {.arg production}."
      ),
      "i" = "Overlapping {cli::qty(items)}item code{?s}: {.val {items}}.",
      "i" = "Overlapping year range: {.val {yr_min}} to {.val {yr_max}}.",
      "i" = paste0(
        "Use {.code overlap_policy = \"keep_france\"} to skip already-",
        "reported cells without double-counting."
      )
    ),
    class = "whep_error_french_dom_overlap"
  )
}

.fdom_drop_zero_placeholders <- function(base_out, prod_norm, to_add) {
  if (nrow(base_out) == 0L || nrow(to_add) == 0L) {
    return(list(df = base_out, elem = prod_norm$element))
  }
  pol <- as.character(base_out[["polity_code"]])
  val <- as.double(base_out[["value"]])
  cand <- which(
    !is.na(pol) & pol == .fdom_france_polity & (is.na(val) | val == 0)
  )
  if (length(cand) == 0L) {
    return(list(df = base_out, elem = prod_norm$element))
  }
  yr_c <- as.integer(base_out[["year"]][cand])
  item_c <- suppressWarnings(as.integer(base_out[["item_prod_code"]][cand]))
  el_c <- prod_norm$element[cand]

  add_keys <- paste(
    to_add[["year"]],
    to_add[["item_prod_code"]],
    to_add[["element"]],
    sep = "|"
  )
  cand_keys <- paste(yr_c, item_c, el_c, sep = "|")
  drop_sub <- cand_keys %in% add_keys
  if (!any(drop_sub)) {
    return(list(df = base_out, elem = prod_norm$element))
  }
  keep <- rep(TRUE, nrow(base_out))
  keep[cand[drop_sub]] <- FALSE
  list(df = base_out[keep, , drop = FALSE], elem = prod_norm$element[keep])
}

.fdom_build_new_rows <- function(template, to_add, prod_norm, supp_norm) {
  n <- nrow(to_add)
  if (n == 0L) {
    return(template[0L, , drop = FALSE])
  }
  proto <- template[0L, , drop = FALSE]
  out <- vctrs::vec_init(proto, n)

  out[["year"]] <- .fdom_cast_like(to_add[["year"]], proto[["year"]])
  out[["polity_code"]] <- rep(.fdom_france_polity, n)
  out[["item_prod_code"]] <- .fdom_cast_like(
    to_add[["item_prod_code"]],
    proto[["item_prod_code"]]
  )
  out[["value"]] <- .fdom_cast_like(to_add[["supp_value"]], proto[["value"]])
  out[["method_french_dom"]] <- rep("fold_into_france", n)

  out <- .fdom_fill_optional_cols(out, proto, to_add, prod_norm, supp_norm)
  tibble::as_tibble(out)
}

.fdom_fill_optional_cols <- function(out, proto, to_add, prod_norm, supp_norm) {
  n <- nrow(to_add)
  if (rlang::has_name(out, "element")) {
    out[["element"]] <- unname(prod_norm$elem_style[to_add[["element"]]])
  }
  if (rlang::has_name(out, "unit")) {
    out[["unit"]] <- .fdom_resolve_out_units(
      to_add[["element"]],
      prod_norm$unit_map,
      supp_norm$unit_map
    )
  }
  if (rlang::has_name(out, "reporting_polity_code")) {
    out[["reporting_polity_code"]] <- rep(.fdom_france_polity, n)
  }
  if (rlang::has_name(out, "reporting_polity_name")) {
    out[["reporting_polity_name"]] <- rep("France", n)
  }
  if (rlang::has_name(out, "reporting_polity_has_geometry")) {
    out[["reporting_polity_has_geometry"]] <- rep(TRUE, n)
  }
  if (rlang::has_name(out, "area_code")) {
    out[["area_code"]] <- .fdom_cast_like(
      rep(.fdom_france_area_code, n),
      proto[["area_code"]]
    )
  }
  if (rlang::has_name(out, "polity_area_code")) {
    out[["polity_area_code"]] <- .fdom_cast_like(
      rep(.fdom_france_area_code, n),
      proto[["polity_area_code"]]
    )
  }
  if (rlang::has_name(out, "item_cbs_code")) {
    cbs_lut <- .fdom_item_cbs_lookup()
    cbs_vals <- unname(cbs_lut[as.character(to_add[["item_prod_code"]])])
    out[["item_cbs_code"]] <- .fdom_cast_like(
      cbs_vals,
      proto[["item_cbs_code"]]
    )
  }
  if (rlang::has_name(out, "source")) {
    out[["source"]] <- as.character(to_add[["supp_source"]])
  }
  out
}

.fdom_resolve_out_units <- function(elems, prod_map, supp_map) {
  defaults <- c(production = "tonnes", area_harvested = "ha")
  vapply(
    elems,
    function(el) {
      if (!is.na(prod_map[[el]])) {
        return(prod_map[[el]])
      }
      if (!is.na(supp_map[[el]])) {
        return(supp_map[[el]])
      }
      defaults[[el]]
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

.fdom_as_tibble <- function(df) {
  if (data.table::is.data.table(df)) {
    out <- tibble::new_tibble(.subset(df, seq_along(df)), nrow = nrow(df))
    return(whep_carry_access(out, df))
  }
  tibble::as_tibble(df)
}

.fdom_cast_like <- function(x, prototype) {
  if (is.integer(prototype)) {
    if (is.integer(x)) {
      return(x)
    }
    num <- as.double(x)
    ok <- num[!is.na(num)]
    can_int <- all(
      is.finite(ok) &
        ok >= -.Machine$integer.max &
        ok <= .Machine$integer.max &
        ok == trunc(ok)
    )
    return(if (can_int) as.integer(num) else num)
  }
  if (is.double(prototype)) {
    return(as.double(x))
  }
  if (is.character(prototype)) {
    return(as.character(x))
  }
  x
}

.fdom_verify_conservation <- function(
  before_df,
  before_norm,
  after_df,
  after_elem,
  to_add,
  skipped,
  supp_norm
) {
  elems <- sort(unique(c(to_add[["element"]], skipped[["element"]])))
  if (length(elems) == 0L) {
    return(.fdom_empty_by_element())
  }
  before_vals <- as.double(before_df[["value"]])
  after_vals <- as.double(after_df[["value"]])

  rows <- lapply(elems, function(el) {
    b_tot <- sum(
      before_vals[!is.na(before_norm$element) & before_norm$element == el],
      na.rm = TRUE
    )
    a_tot <- sum(
      after_vals[!is.na(after_elem) & after_elem == el],
      na.rm = TRUE
    )
    add_tot <- sum(to_add[["supp_value"]][to_add[["element"]] == el])
    skip_tot <- sum(skipped[["supp_value"]][skipped[["element"]] == el])
    err <- abs((a_tot - b_tot) - add_tot)
    tol <- 1e-12 * max(1, abs(add_tot), abs(a_tot))
    if (err > tol) {
      cli::cli_abort(
        paste0(
          "French DOM supplement conservation failed for {.val {el}}: ",
          "residual {.val {err}} exceeds tolerance {.val {tol}}."
        ),
        class = "whep_error_french_dom_conservation"
      )
    }
    tibble::tibble(
      element = el,
      unit = .fdom_resolve_out_units(
        el,
        before_norm$unit_map,
        supp_norm$unit_map
      ),
      supplement_total = add_tot + skip_tot,
      added_total = add_tot,
      skipped_total = skip_tot,
      conservation_abs_error = err
    )
  })
  dplyr::bind_rows(rows)
}

.fdom_empty_by_element <- function() {
  tibble::tibble(
    element = character(),
    unit = character(),
    supplement_total = double(),
    added_total = double(),
    skipped_total = double(),
    conservation_abs_error = double()
  )
}

.fdom_empty_summary_attr <- function(overlap_policy) {
  list(
    method = "fold_into_france",
    overlap_policy = overlap_policy,
    target_polity_code = .fdom_france_polity,
    n_supplement_cells = 0L,
    n_added = 0L,
    n_skipped = 0L,
    n_skipped_france_overlap = 0L,
    n_skipped_dom_overlap = 0L,
    by_element = .fdom_empty_by_element()
  )
}

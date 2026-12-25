#' Build origin-weighted dry-matter content for composite crop-residue feed
#'
#' @description
#' Computes per-`(year, polity_code, item_cbs_code)` dry-matter content
#' (`residue_kgdm_kgfm`, kg dry matter per kg fresh matter) for composite
#' Commodity Balance Sheet crop-residue items (`2105` Straw and `2106` Other
#' crop residues) by combining each polity's domestic recovered crop mix with
#' bilateral origin-weighted imports (whep#1608).
#'
#' Purely domestic supply (`import == 0`) uses the polity's own crop-mix
#' content from `.residue_feed_kgdm()` (`method_residue_dm = "domestic_mix"`).
#' Imported-only supply (`production == 0`, `import > 0`) weights donor
#' polities' domestic dry-matter content by bilateral trade shares
#' (`method_residue_dm = "import_origin_mix"`), resolving one-hop re-exports
#' from pure entrepot exporters without following cycles. Mixed domestic and
#' imported supply blends domestic and origin-weighted import dry-matter
#' contents by supply share (`method_residue_dm = "mixed_origin_mix"`).
#'
#' When a supply fraction cannot be resolved from domestic crop mixes or
#' bilateral origins (for example before FAOSTAT's bilateral trade matrix
#' begins in 1986, or when every bilateral exporter is itself unresolved),
#' `unresolved_policy` makes the handling explicit rather than silently
#' substituting an item-level default.
#'
#' @param cbs A tibble of Commodity Balance Sheet rows carrying `year`,
#'   `item_cbs_code`, `production`, `import`, and a territorial key
#'   (`polity_code`, `reporting_polity_code`, or legacy `area_code`). An
#'   optional `feed` column restricts resolution to positive-feed rows and
#'   populates `feed_fm_t` and `feed_dm_t` for mass-conservation checks.
#' @param domestic_kgdm A tibble of domestic residue dry-matter contents
#'   (as produced by `.residue_feed_kgdm()`) with unique keys
#'   `(year, polity_code, item_cbs_code)` (or Boundary-1 resolvable
#'   territorial key) and `residue_kgdm_kgfm` in `(0, 1]`.
#' @param bilateral_trade Optional tibble of bilateral residue trade flows in
#'   fresh tonnes, or `NULL` (default) when no bilateral flows are available.
#'   Accepts either directed edges (`year`, `item_cbs_code`,
#'   `exporter_polity_code` or `from_polity_code`, `importer_polity_code` or
#'   `to_polity_code`, `value`) or the `bilateral_trade` pin schema (`year`,
#'   `item_cbs_code`, `reporting_polity_code`, `partner_polity_code`,
#'   `element`, `value`, and optional `unit`), which is deduplicated with
#'   export preference. Joins strictly on `polity_code`, never on names.
#' @param item_kgdm Optional tibble (`item_cbs_code`, `product_kgdm_kgfm`)
#'   giving item-level fallback coefficients used only under
#'   `unresolved_policy = "item_fallback"`. When `NULL` (default), derived
#'   from [items_full] and [biomass_coefs] (`0.876` for Straw `2105`, `0.900`
#'   for Other crop residues `2106`).
#' @param unresolved_policy How to handle rows with an unresolved domestic or
#'   imported origin fraction:
#'   - `"item_fallback"` (default): substitute the item-level coefficient from
#'     `item_kgdm` for the unresolved supply fraction, emit a classed warning
#'     (`whep_unresolved_residue_dm_fallback`), and stamp
#'     `method_residue_dm = "item_fallback"`.
#'   - `"abort"`: abort loudly with class `whep_unresolved_residue_dm` naming
#'     the affected `(polity_code, year, item_cbs_code)` rows.
#'   - `"na"`: keep `residue_kgdm_kgfm = NA_real_` and stamp
#'     `method_residue_dm = "unresolved_na"`.
#' @param feed_items Integer vector of composite residue `item_cbs_code` values
#'   to resolve. Defaults to `c(2105L, 2106L)` (Straw and Other crop residues).
#'
#' @return A tibble with one row per resolved or unresolved residue row and
#'   columns:
#'   - `year`, `polity_code`, `item_cbs_code`: Year-aware territorial and item
#'     keys.
#'   - `residue_kgdm_kgfm`: Effective dry-matter content (kg DM / kg FM),
#'     strictly in `(0, 1]` on every resolved row and `NA_real_` under
#'     `unresolved_policy = "na"`.
#'   - `method_residue_dm`: Provenance label: `"domestic_mix"`,
#'     `"import_origin_mix"`, `"mixed_origin_mix"`, `"item_fallback"`, or
#'     `"unresolved_na"`.
#'   - `domestic_share`, `import_share`: Supply shares of domestic production
#'     and imports (`domestic_share + import_share == 1` whenever
#'     `production + import > 0`).
#'   - `domestic_kgdm_kgfm`, `import_kgdm_kgfm`: Component dry-matter contents
#'     before blending (`NA_real_` where absent).
#'   - `bilateral_import_t`, `bilateral_direct_t`, `bilateral_reexport_t`,
#'     `bilateral_resolved_share`: Bilateral fresh-matter volume traced from
#'     direct producers, one-hop re-exporters, and the resolved fraction.
#'   - `feed_fm_t`, `feed_dm_t`: Fresh and dry feed mass when `cbs` supplies
#'     `feed` (`feed_dm_t == feed_fm_t * residue_kgdm_kgfm`), or `NA_real_`
#'     otherwise.
#'
#' @export
#'
#' @examples
#' cbs <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
#'   2015L, "FRA-1800-2025", 2105L,          10000,       0,       2000,
#'   2015L, "SGP-1965-2025", 2105L,          0,           500,     300,
#'   2015L, "BHR-1800-2025", 2105L,          100,         900,     400
#' )
#' domestic_kgdm <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
#'   2015L, "FRA-1800-2025", 2105L,          0.870,
#'   2015L, "BHR-1800-2025", 2105L,          0.900
#' )
#' bilateral <- tibble::tribble(
#'   ~year, ~item_cbs_code, ~from_polity_code, ~to_polity_code, ~value,
#'   2015L, 2105L,          "FRA-1800-2025",   "SGP-1965-2025", 500,
#'   2015L, 2105L,          "FRA-1800-2025",   "BHR-1800-2025", 900
#' )
#' build_origin_residue_kgdm(cbs, domestic_kgdm, bilateral_trade = bilateral)
build_origin_residue_kgdm <- function(
  cbs,
  domestic_kgdm,
  bilateral_trade = NULL,
  item_kgdm = NULL,
  unresolved_policy = c("item_fallback", "abort", "na"),
  feed_items = c(2105L, 2106L)
) {
  unresolved_policy <- rlang::arg_match(unresolved_policy)
  feed_items <- .validate_residue_feed_items(feed_items)
  cbs_norm <- .normalise_origin_cbs(cbs, feed_items)
  dom_norm <- .normalise_domestic_kgdm(domestic_kgdm, feed_items)
  item_norm <- .normalise_origin_item_kgdm(item_kgdm)
  bilat_norm <- .normalise_origin_bilateral(bilateral_trade, feed_items)

  if (nrow(cbs_norm) == 0L) {
    return(.empty_origin_residue_kgdm())
  }

  traced_imp <- .trace_import_residue_kgdm(bilat_norm, dom_norm)
  resolved <- .resolve_origin_residue_kgdm(
    cbs_norm = cbs_norm,
    dom_norm = dom_norm,
    traced_imp = traced_imp,
    item_norm = item_norm,
    unresolved_policy = unresolved_policy
  )
  .assert_origin_residue_bounds(resolved)
  resolved
}

# Dry-matter content of the residue the commodity balance feeds (whep#1215).
#
# The CBS residue items are composites. "Other crop residues" (2106) is the
# haulm, vines and pods of vegetables, melons, roots and pulses, whose residue
# dry-matter contents in `biomass_coefs` run from 0.13 (tomato) to 0.93
# (lentil). The feed allocator used to convert the whole item with the one
# `Product_kgDM_kgFM` of the `Name_biomass` "Other crop residues", 0.90, so a
# tonne of fresh tomato haulm was booked as 0.9 t of feed dry matter where its
# own coefficient gives 0.13. Measured on the pin at 2010, the crops behind
# 2106 average 0.50 weighted by residue mass and 0.46 weighted by the mass that
# is actually fed, so 2106 feed dry matter was overstated 1.94x; straw (2105)
# averages 0.885 against the 0.876 applied, so it barely moves.
#
# The crop behind each tonne is known where the CBS residue rows are made, and
# lost once they are summed into the item, so the content is computed here from
# the same split: each crop's feed share of its recovered residue
# (`.residue_recovered_split()`, the function `.read_crop_residues()` builds the
# CBS `feed` element with), converted with that crop's `Residue_kgDM_kgFM` and
# summed onto the CBS polity bucket exactly as `.read_crop_residues()` sums it.
# The result is the identity DM(feed) / FM(feed) for each CBS row, not a new
# coefficient.

# Per `(year, polity_code, item_cbs_code)` dry-matter content of the residue
# feed element. `residues` is the output of `get_primary_residues()`, carrying
# both the fresh `value` and its `value_dm`. Legacy `(area_code, year)` frames
# are resolved once at Boundary 1 via `.ensure_polity_key()`.
.residue_feed_kgdm <- function(residues, feed_items = c(2105L, 2106L)) {
  if (!rlang::has_name(residues, "value_dm")) {
    cli::cli_abort(
      c(
        "The crop residues carry no {.field value_dm} column.",
        i = "Pass the output of {.fn get_primary_residues}."
      ),
      class = "whep_residue_no_dry_matter"
    )
  }
  residues <- .ensure_residue_dm_polity(residues)
  feed <- residues |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "value",
      "value_dm"
    ) |>
    dplyr::filter(
      as.integer(.data$item_cbs_code_residue) %in% feed_items,
      !is.na(.data$polity_code)
    )
  if (nrow(feed) == 0L) {
    return(.empty_residue_kgdm())
  }
  split_feed <- feed |>
    .residue_recovered_split(warn = FALSE) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code_residue),
      # `feed_dm_t` is named for dry matter but carries the pin's fresh mass:
      # the destiny rates are unitless, so the split keeps the input's unit.
      feed_fm_t = .data$feed_dm_t,
      feed_true_dm_t = .data$feed_dm_t * .data$value_dm / .data$value
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "feed_fm_t",
      "feed_true_dm_t"
    ) |>
    dplyr::filter(.data$feed_fm_t > 0)
  if (nrow(split_feed) == 0L) {
    return(.empty_residue_kgdm())
  }
  dt <- data.table::as.data.table(split_feed)
  agg <- dt[,
    .(
      feed_fm_t = sum(feed_fm_t),
      feed_true_dm_t = sum(feed_true_dm_t)
    ),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  agg |>
    tibble::as_tibble() |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      residue_kgdm_kgfm = .data$feed_true_dm_t / .data$feed_fm_t
    ) |>
    dplyr::filter(!is.na(.data$residue_kgdm_kgfm))
}

# Boundary-1 territorial key normaliser for residue dry-matter tables: trusts
# populated `polity_code` / `reporting_polity_code`, resolves legacy
# `(area_code, year)` once via `.ensure_polity_key()`, and allows all-NA
# unresolved `polity_code` frames through so missing keys filter out cleanly.
.ensure_residue_dm_polity <- function(df) {
  tryCatch(
    .ensure_polity_key(df),
    whep_missing_polity_key = function(e) {
      if (is.data.frame(df) && rlang::has_name(df, "polity_code")) {
        .validate_polity_key_vec(df$polity_code, "polity_code")
        return(df)
      }
      if (is.data.frame(df) && rlang::has_name(df, "reporting_polity_code")) {
        .validate_polity_key_vec(
          df$reporting_polity_code,
          "reporting_polity_code"
        )
        out <- tibble::as_tibble(df)
        out$polity_code <- out$reporting_polity_code
        return(out)
      }
      rlang::cnd_signal(e)
    }
  )
}

.empty_residue_kgdm <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    residue_kgdm_kgfm = numeric()
  )
}

.empty_origin_residue_kgdm <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    residue_kgdm_kgfm = numeric(),
    method_residue_dm = character(),
    domestic_share = numeric(),
    import_share = numeric(),
    domestic_kgdm_kgfm = numeric(),
    import_kgdm_kgfm = numeric(),
    bilateral_import_t = numeric(),
    bilateral_direct_t = numeric(),
    bilateral_reexport_t = numeric(),
    bilateral_resolved_share = numeric(),
    feed_fm_t = numeric(),
    feed_dm_t = numeric()
  )
}

.empty_origin_bilateral <- function() {
  tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    exporter_polity_code = character(),
    importer_polity_code = character(),
    value = numeric()
  )
}

.validate_residue_feed_items <- function(feed_items) {
  if (!is.numeric(feed_items) || length(feed_items) == 0L) {
    cli::cli_abort(
      "{.arg feed_items} must be a non-empty integer vector of CBS item codes."
    )
  }
  out <- unique(as.integer(feed_items[!is.na(feed_items)]))
  if (length(out) == 0L) {
    cli::cli_abort(
      "{.arg feed_items} must contain at least one non-missing item code."
    )
  }
  out
}

# Boundary-1 validation and standardisation of CBS residue supply rows.
.normalise_origin_cbs <- function(cbs, feed_items) {
  if (!is.data.frame(cbs)) {
    cli::cli_abort(
      "{.arg cbs} must be a data frame.",
      class = "whep_invalid_residue_supply"
    )
  }
  req <- c("year", "item_cbs_code", "production", "import")
  missing_cols <- setdiff(req, names(cbs))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg cbs} is missing required column{?s}: {.field {missing_cols}}.",
      class = "whep_invalid_residue_supply"
    )
  }
  keyed <- .ensure_residue_dm_polity(cbs)
  has_feed <- rlang::has_name(keyed, "feed")
  df <- tibble::tibble(
    year = as.integer(keyed$year),
    polity_code = as.character(keyed$polity_code),
    item_cbs_code = as.integer(keyed$item_cbs_code),
    production = dplyr::coalesce(as.numeric(keyed$production), 0),
    import = dplyr::coalesce(as.numeric(keyed$import), 0),
    feed_fm_t = if (has_feed) {
      as.numeric(keyed$feed)
    } else {
      rep(NA_real_, nrow(keyed))
    }
  ) |>
    dplyr::filter(
      .data$item_cbs_code %in% feed_items,
      !is.na(.data$year),
      !is.na(.data$polity_code)
    )
  if (nrow(df) == 0L) {
    return(df)
  }
  bad_neg <- df$production < 0 |
    df$import < 0 |
    (has_feed & !is.na(df$feed_fm_t) & df$feed_fm_t < 0)
  if (any(bad_neg, na.rm = TRUE)) {
    cli::cli_abort(
      "{.arg cbs} contains negative residue production, import or feed mass.",
      class = "whep_invalid_residue_supply"
    )
  }
  keep <- if (has_feed) {
    !is.na(df$feed_fm_t) & df$feed_fm_t > 0
  } else {
    df$production > 0 | df$import > 0
  }
  df <- df[keep, , drop = FALSE]
  if (anyDuplicated(df[c("year", "polity_code", "item_cbs_code")]) > 0L) {
    cli::cli_abort(
      "{.arg cbs} has duplicate {.field (year, polity_code, item_cbs_code)} \\
       residue keys.",
      class = "whep_duplicate_residue_cbs"
    )
  }
  df
}

# Boundary-1 validation of domestic crop-mix dry-matter table.
.normalise_domestic_kgdm <- function(domestic_kgdm, feed_items) {
  if (!is.data.frame(domestic_kgdm)) {
    cli::cli_abort(
      "{.arg domestic_kgdm} must be a data frame.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  req <- c("year", "item_cbs_code", "residue_kgdm_kgfm")
  missing_cols <- setdiff(req, names(domestic_kgdm))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg domestic_kgdm} is missing required column{?s}: \\
       {.field {missing_cols}}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  keyed <- .ensure_residue_dm_polity(domestic_kgdm)
  out <- tibble::tibble(
    year = as.integer(keyed$year),
    polity_code = as.character(keyed$polity_code),
    item_cbs_code = as.integer(keyed$item_cbs_code),
    domestic_kgdm_kgfm = as.numeric(keyed$residue_kgdm_kgfm)
  ) |>
    dplyr::filter(
      .data$item_cbs_code %in% feed_items,
      !is.na(.data$year),
      !is.na(.data$polity_code),
      !is.na(.data$domestic_kgdm_kgfm)
    )
  if (nrow(out) == 0L) {
    return(out)
  }
  bad_val <- !is.finite(out$domestic_kgdm_kgfm) |
    out$domestic_kgdm_kgfm <= 0 |
    out$domestic_kgdm_kgfm > 1
  if (any(bad_val)) {
    cli::cli_abort(
      "{.arg domestic_kgdm} contains {.field residue_kgdm_kgfm} outside \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  if (anyDuplicated(out[c("year", "polity_code", "item_cbs_code")]) > 0L) {
    cli::cli_abort(
      "{.arg domestic_kgdm} has duplicate \\
       {.field (year, polity_code, item_cbs_code)} keys.",
      class = "whep_duplicate_residue_kgdm"
    )
  }
  out
}

# Boundary-1 validation of item-level fallback dry-matter coefficients.
.normalise_origin_item_kgdm <- function(item_kgdm) {
  if (is.null(item_kgdm)) {
    return(.default_residue_item_kgdm())
  }
  if (!is.data.frame(item_kgdm)) {
    cli::cli_abort(
      "{.arg item_kgdm} must be a data frame or {.code NULL}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  req <- c("item_cbs_code", "product_kgdm_kgfm")
  missing_cols <- setdiff(req, names(item_kgdm))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg item_kgdm} is missing required column{?s}: \\
       {.field {missing_cols}}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  out <- tibble::tibble(
    item_cbs_code = as.integer(item_kgdm$item_cbs_code),
    item_kgdm_kgfm = as.numeric(item_kgdm$product_kgdm_kgfm)
  ) |>
    dplyr::filter(!is.na(.data$item_cbs_code), !is.na(.data$item_kgdm_kgfm))
  bad_val <- !is.finite(out$item_kgdm_kgfm) |
    out$item_kgdm_kgfm <= 0 |
    out$item_kgdm_kgfm > 1
  if (any(bad_val)) {
    cli::cli_abort(
      "{.arg item_kgdm} contains {.field product_kgdm_kgfm} outside \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  if (anyDuplicated(out$item_cbs_code) > 0L) {
    cli::cli_abort(
      "{.arg item_kgdm} has duplicate {.field item_cbs_code} keys.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  out
}

.default_residue_item_kgdm <- function(
  items_full = whep::items_full,
  biomass_coefs = whep::biomass_coefs
) {
  items <- tibble::as_tibble(items_full) |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      Name_biomass = as.character(.data$Name_biomass)
    )
  bm <- tibble::as_tibble(biomass_coefs) |>
    dplyr::filter(!is.na(.data$Name_biomass)) |>
    dplyr::distinct(.data$Name_biomass, .keep_all = TRUE) |>
    dplyr::transmute(
      Name_biomass = as.character(.data$Name_biomass),
      item_kgdm_kgfm = as.numeric(.data$Product_kgDM_kgFM)
    )
  items |>
    dplyr::left_join(bm, by = "Name_biomass") |>
    dplyr::select("item_cbs_code", "item_kgdm_kgfm") |>
    dplyr::filter(!is.na(.data$item_kgdm_kgfm))
}

# Boundary-1 validation and direction normalisation for bilateral residue flows.
# Accepts either directed polity edges (`exporter_polity_code` /
# `from_polity_code` -> `importer_polity_code` / `to_polity_code`) or the
# `bilateral_trade` pin schema (`reporting_polity_code`, `partner_polity_code`,
# `element`), deduplicated with export preference matching
# `R/bilateral_trade.R::.prefer_flow_direction("export")`.
.normalise_origin_bilateral <- function(bilateral_trade, feed_items) {
  if (is.null(bilateral_trade)) {
    return(.empty_origin_bilateral())
  }
  if (!is.data.frame(bilateral_trade)) {
    cli::cli_abort(
      "{.arg bilateral_trade} must be a data frame or {.code NULL}.",
      class = "whep_invalid_bilateral_trade"
    )
  }
  req <- c("year", "item_cbs_code", "value")
  missing_cols <- setdiff(req, names(bilateral_trade))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg bilateral_trade} is missing required column{?s}: \\
       {.field {missing_cols}}.",
      class = "whep_invalid_bilateral_trade"
    )
  }
  bt <- tibble::as_tibble(bilateral_trade)
  if (rlang::has_name(bt, "unit")) {
    u_low <- tolower(as.character(bt$unit))
    bt <- bt[is.na(u_low) | u_low %in% c("tonnes", "t"), , drop = FALSE]
  }
  bt$year <- as.integer(bt$year)
  bt$item_cbs_code <- as.integer(bt$item_cbs_code)
  bt$value <- as.numeric(bt$value)
  bt <- bt[
    !is.na(bt$year) & bt$item_cbs_code %in% feed_items,
    ,
    drop = FALSE
  ]
  if (any(!is.na(bt$value) & bt$value < 0)) {
    cli::cli_abort(
      "{.arg bilateral_trade} contains negative trade flows.",
      class = "whep_invalid_bilateral_trade"
    )
  }
  if (nrow(bt) == 0L) {
    return(.empty_origin_bilateral())
  }
  if (
    all(rlang::has_name(
      bt,
      c("exporter_polity_code", "importer_polity_code")
    )) ||
      all(rlang::has_name(bt, c("from_polity_code", "to_polity_code")))
  ) {
    exp_col <- if (rlang::has_name(bt, "exporter_polity_code")) {
      "exporter_polity_code"
    } else {
      "from_polity_code"
    }
    imp_col <- if (rlang::has_name(bt, "importer_polity_code")) {
      "importer_polity_code"
    } else {
      "to_polity_code"
    }
    return(.collapse_directed_bilateral(
      year = bt$year,
      item_cbs_code = bt$item_cbs_code,
      exporter = as.character(bt[[exp_col]]),
      importer = as.character(bt[[imp_col]]),
      value = bt$value
    ))
  }
  if (
    all(rlang::has_name(
      bt,
      c("reporting_polity_code", "partner_polity_code", "element")
    ))
  ) {
    return(.normalise_pin_bilateral(bt))
  }
  cli::cli_abort(
    c(
      "{.arg bilateral_trade} must carry year-aware polity columns.",
      i = "Supply directed edges ({.field exporter_polity_code}, \\
           {.field importer_polity_code}) or pin columns \\
           ({.field reporting_polity_code}, {.field partner_polity_code}, \\
           {.field element})."
    ),
    class = "whep_invalid_bilateral_trade"
  )
}

.collapse_directed_bilateral <- function(
  year,
  item_cbs_code,
  exporter,
  importer,
  value
) {
  keep <- !is.na(exporter) &
    !is.na(importer) &
    exporter != importer &
    !is.na(value) &
    value > 0
  if (!any(keep)) {
    return(.empty_origin_bilateral())
  }
  tibble::tibble(
    year = year[keep],
    item_cbs_code = item_cbs_code[keep],
    exporter_polity_code = exporter[keep],
    importer_polity_code = importer[keep],
    value = value[keep]
  ) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c(
        "year",
        "item_cbs_code",
        "exporter_polity_code",
        "importer_polity_code"
      )
    )
}

.normalise_pin_bilateral <- function(bt) {
  el <- tolower(trimws(as.character(bt$element)))
  bt <- bt[el %in% c("export", "import"), , drop = FALSE]
  el <- el[el %in% c("export", "import")]
  if (nrow(bt) == 0L) {
    return(.empty_origin_bilateral())
  }
  rep_pol <- as.character(bt$reporting_polity_code)
  par_pol <- as.character(bt$partner_polity_code)
  is_exp <- el == "export"
  exp_edges <- .collapse_directed_bilateral(
    year = bt$year[is_exp],
    item_cbs_code = bt$item_cbs_code[is_exp],
    exporter = rep_pol[is_exp],
    importer = par_pol[is_exp],
    value = bt$value[is_exp]
  )
  imp_edges <- .collapse_directed_bilateral(
    year = bt$year[!is_exp],
    item_cbs_code = bt$item_cbs_code[!is_exp],
    exporter = par_pol[!is_exp],
    importer = rep_pol[!is_exp],
    value = bt$value[!is_exp]
  )
  dplyr::bind_rows(
    exp_edges,
    dplyr::anti_join(
      imp_edges,
      exp_edges,
      by = c(
        "year",
        "item_cbs_code",
        "exporter_polity_code",
        "importer_polity_code"
      )
    )
  )
}

# Resolve importer-level origin-weighted dry-matter content from bilateral
# flows: Pass 1 attaches direct domestic donors; Pass 2 resolves pure
# re-exporters (exporters lacking a domestic mix) one hop from their own
# direct domestic donors. Non-producer cycles carry no direct donors and remain
# cleanly unresolved without looping.
.trace_import_residue_kgdm <- function(bilat_norm, dom_norm) {
  empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    import_kgdm_kgfm = numeric(),
    bilateral_import_t = numeric(),
    bilateral_direct_t = numeric(),
    bilateral_reexport_t = numeric(),
    bilateral_resolved_share = numeric()
  )
  if (nrow(bilat_norm) == 0L) {
    return(empty)
  }
  edges <- bilat_norm |>
    dplyr::left_join(
      dom_norm |>
        dplyr::transmute(
          year = .data$year,
          item_cbs_code = .data$item_cbs_code,
          exporter_polity_code = .data$polity_code,
          direct_donor_kgdm = .data$domestic_kgdm_kgfm
        ),
      by = c("year", "item_cbs_code", "exporter_polity_code"),
      relationship = "many-to-one",
      na_matches = "never"
    )

  # One-hop re-export composition for exporters without a domestic crop mix:
  # weighted strictly across their incoming edges from direct domestic donors.
  reexp <- edges |>
    dplyr::filter(!is.na(.data$direct_donor_kgdm)) |>
    dplyr::summarise(
      reexp_donor_kgdm = sum(.data$value * .data$direct_donor_kgdm) /
        sum(.data$value),
      .by = c("year", "item_cbs_code", "importer_polity_code")
    ) |>
    dplyr::rename(exporter_polity_code = "importer_polity_code")

  edges |>
    dplyr::left_join(
      reexp,
      by = c("year", "item_cbs_code", "exporter_polity_code"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      eff_donor_kgdm = dplyr::coalesce(
        .data$direct_donor_kgdm,
        .data$reexp_donor_kgdm
      ),
      direct_t = dplyr::if_else(
        !is.na(.data$direct_donor_kgdm),
        .data$value,
        0
      ),
      reexp_t = dplyr::if_else(
        is.na(.data$direct_donor_kgdm) & !is.na(.data$reexp_donor_kgdm),
        .data$value,
        0
      ),
      resolved_t = .data$direct_t + .data$reexp_t,
      resolved_dm_t = dplyr::if_else(
        !is.na(.data$eff_donor_kgdm),
        .data$value * .data$eff_donor_kgdm,
        0
      )
    ) |>
    dplyr::summarise(
      bilateral_import_t = sum(.data$value),
      bilateral_direct_t = sum(.data$direct_t),
      bilateral_reexport_t = sum(.data$reexp_t),
      resolved_t = sum(.data$resolved_t),
      resolved_dm_t = sum(.data$resolved_dm_t),
      .by = c("year", "item_cbs_code", "importer_polity_code")
    ) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$importer_polity_code,
      item_cbs_code = .data$item_cbs_code,
      import_kgdm_kgfm = dplyr::if_else(
        .data$resolved_t > 0,
        .data$resolved_dm_t / .data$resolved_t,
        NA_real_
      ),
      bilateral_import_t = .data$bilateral_import_t,
      bilateral_direct_t = .data$bilateral_direct_t,
      bilateral_reexport_t = .data$bilateral_reexport_t,
      bilateral_resolved_share = dplyr::if_else(
        .data$bilateral_import_t > 0,
        .data$resolved_t / .data$bilateral_import_t,
        NA_real_
      )
    )
}

# Blend domestic and origin-weighted import dry-matter content per supply pool,
# stamping explicit provenance and applying `unresolved_policy`.
.resolve_origin_residue_kgdm <- function(
  cbs_norm,
  dom_norm,
  traced_imp,
  item_norm,
  unresolved_policy
) {
  # Live balanced CBS tables carry IEEE-754 float64 cancellation dust on
  # zero-trade domestic rows (measured up to 4.2e-16 of supply vs >= 6.2e-8
  # for real trade). Clamp sub-1e-12 relative shares to zero so balancing
  # dust never turns a pure domestic producer unresolved.
  share_tol <- 1e-12
  joined <- cbs_norm |>
    dplyr::left_join(
      dom_norm,
      by = c("year", "polity_code", "item_cbs_code"),
      relationship = "one-to-one",
      na_matches = "never"
    ) |>
    dplyr::left_join(
      traced_imp,
      by = c("year", "polity_code", "item_cbs_code"),
      relationship = "one-to-one",
      na_matches = "never"
    ) |>
    dplyr::left_join(
      item_norm,
      by = "item_cbs_code",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      bilateral_import_t = dplyr::coalesce(.data$bilateral_import_t, 0),
      bilateral_direct_t = dplyr::coalesce(.data$bilateral_direct_t, 0),
      bilateral_reexport_t = dplyr::coalesce(.data$bilateral_reexport_t, 0),
      total_supply = .data$production + .data$import,
      raw_dom_share = dplyr::case_when(
        .data$total_supply > 0 ~ .data$production / .data$total_supply,
        !is.na(.data$domestic_kgdm_kgfm) ~ 1,
        TRUE ~ 0
      ),
      raw_imp_share = dplyr::if_else(
        .data$total_supply > 0,
        .data$import / .data$total_supply,
        0
      ),
      domestic_share = dplyr::case_when(
        .data$raw_imp_share <= share_tol & .data$raw_dom_share > share_tol ~ 1,
        .data$raw_dom_share <= share_tol & .data$raw_imp_share > share_tol ~ 0,
        TRUE ~ .data$raw_dom_share
      ),
      import_share = dplyr::case_when(
        .data$raw_imp_share <= share_tol & .data$raw_dom_share > share_tol ~ 0,
        .data$raw_dom_share <= share_tol & .data$raw_imp_share > share_tol ~ 1,
        TRUE ~ .data$raw_imp_share
      ),
      has_dom = !is.na(.data$domestic_kgdm_kgfm),
      has_imp = !is.na(.data$import_kgdm_kgfm),
      dom_needed = .data$domestic_share > 0,
      imp_needed = .data$import_share > 0,
      dom_unresolved = .data$dom_needed & !.data$has_dom,
      imp_unresolved = .data$imp_needed & !.data$has_imp,
      zero_supply_unresolved = .data$total_supply == 0 & !.data$has_dom,
      is_unresolved = .data$dom_unresolved |
        .data$imp_unresolved |
        .data$zero_supply_unresolved
    )

  .handle_unresolved_residue_dm(joined, unresolved_policy)
}

.handle_unresolved_residue_dm <- function(joined, unresolved_policy) {
  unres_idx <- which(joined$is_unresolved)
  if (length(unres_idx) > 0L) {
    if (unresolved_policy == "abort") {
      .abort_unresolved_residue_dm(joined[unres_idx, , drop = FALSE])
    }
    if (unresolved_policy == "item_fallback") {
      missing_item <- is.na(joined$item_kgdm_kgfm[unres_idx])
      if (any(missing_item)) {
        .abort_unresolved_residue_dm(
          joined[unres_idx[missing_item], , drop = FALSE],
          reason = paste0(
            "No item-level fallback coefficient exists in {.arg item_kgdm}."
          )
        )
      }
      .warn_unresolved_origin_dm(joined[unres_idx, , drop = FALSE])
    }
  }

  out <- joined |>
    dplyr::mutate(
      eff_dom = dplyr::coalesce(.data$domestic_kgdm_kgfm, .data$item_kgdm_kgfm),
      eff_imp = dplyr::coalesce(.data$import_kgdm_kgfm, .data$item_kgdm_kgfm),
      blended_resolved = dplyr::case_when(
        !.data$imp_needed & .data$has_dom ~ .data$domestic_kgdm_kgfm,
        !.data$dom_needed & .data$imp_needed & .data$has_imp ~
          .data$import_kgdm_kgfm,
        .data$dom_needed & .data$imp_needed & .data$has_dom & .data$has_imp ~
          .data$domestic_share *
          .data$domestic_kgdm_kgfm +
          .data$import_share * .data$import_kgdm_kgfm,
        TRUE ~ NA_real_
      ),
      fallback_kgdm = dplyr::if_else(
        .data$total_supply > 0,
        .data$domestic_share *
          .data$eff_dom +
          .data$import_share * .data$eff_imp,
        .data$item_kgdm_kgfm
      ),
      residue_kgdm_kgfm = dplyr::case_when(
        !.data$is_unresolved ~ .data$blended_resolved,
        unresolved_policy == "item_fallback" ~ .data$fallback_kgdm,
        TRUE ~ NA_real_
      ),
      method_residue_dm = dplyr::case_when(
        !.data$is_unresolved & !.data$imp_needed ~ "domestic_mix",
        !.data$is_unresolved & !.data$dom_needed ~ "import_origin_mix",
        !.data$is_unresolved ~ "mixed_origin_mix",
        unresolved_policy == "item_fallback" ~ "item_fallback",
        TRUE ~ "unresolved_na"
      ),
      feed_dm_t = dplyr::if_else(
        !is.na(.data$feed_fm_t),
        .data$feed_fm_t * .data$residue_kgdm_kgfm,
        NA_real_
      )
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "residue_kgdm_kgfm",
      "method_residue_dm",
      "domestic_share",
      "import_share",
      "domestic_kgdm_kgfm",
      "import_kgdm_kgfm",
      "bilateral_import_t",
      "bilateral_direct_t",
      "bilateral_reexport_t",
      "bilateral_resolved_share",
      "feed_fm_t",
      "feed_dm_t"
    )
  out
}

.assert_origin_residue_bounds <- function(tbl) {
  resolved <- !is.na(tbl$residue_kgdm_kgfm)
  if (!any(resolved)) {
    return(invisible(tbl))
  }
  vals <- tbl$residue_kgdm_kgfm[resolved]
  if (any(!is.finite(vals) | vals <= 0 | vals > 1)) {
    cli::cli_abort(
      "Resolved {.field residue_kgdm_kgfm} values must lie strictly in \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  invisible(tbl)
}

.format_residue_dm_keys <- function(df, max_show = 10L) {
  keys <- sprintf(
    "(%s, %d, %d)",
    as.character(df$polity_code),
    as.integer(df$year),
    as.integer(df$item_cbs_code)
  )
  keys <- unique(keys)
  n <- length(keys)
  if (n <= max_show) {
    return(paste(keys, collapse = ", "))
  }
  paste0(
    paste(keys[seq_len(max_show)], collapse = ", "),
    sprintf(", ... (%d more)", n - max_show)
  )
}

.abort_unresolved_residue_dm <- function(df, reason = NULL) {
  n_rows <- nrow(df)
  preview <- .format_residue_dm_keys(df)
  msg <- c(
    "{n_rows} residue row{?s} have unresolved dry-matter origin/composition.",
    x = "Affected (polity_code, year, item_cbs_code): {preview}."
  )
  if (!is.null(reason)) {
    msg <- c(msg, i = reason)
  } else {
    msg <- c(
      msg,
      i = "Supply bilateral trade flows covering the imported supply, or set \\
           {.arg unresolved_policy} to {.val item_fallback} or {.val na}."
    )
  }
  cli::cli_abort(msg, class = "whep_unresolved_residue_dm")
}

.warn_unresolved_origin_dm <- function(df) {
  n_rows <- nrow(df)
  preview <- .format_residue_dm_keys(df)
  has_feed <- rlang::has_name(df, "feed_fm_t") && any(!is.na(df$feed_fm_t))
  mass_note <- if (has_feed) {
    sprintf(" (%.0f t fresh feed)", sum(df$feed_fm_t, na.rm = TRUE))
  } else {
    sprintf(" (%.0f t imports)", sum(df$import, na.rm = TRUE))
  }
  cli::cli_warn(
    c(
      "!" = "{n_rows} residue row{?s}{mass_note} have unresolved origin \\
         dry-matter composition and fell back to the item-level coefficient.",
      i = "Affected (polity_code, year, item_cbs_code): {preview}."
    ),
    class = "whep_unresolved_residue_dm_fallback"
  )
  invisible(NULL)
}

# Replace the item-level dry-matter content of the residue rows with their own
# crop-mix content, where one is supplied. `x` carries `year`, `polity_code`
# (or a Boundary-1 resolvable key), `item_cbs_code` and `product_kgdm_kgfm`.
# `residue_kgdm = NULL` leaves `x` untouched: a caller that supplies no residue
# table has no residue crop mix to apply, which is the case only for hand-built
# fixtures.
#
# By default (`unresolved_policy = "item_fallback"`, `add_provenance = FALSE`),
# a residue row the table does not cover keeps the item coefficient and is
# named, with its mass, when `mass_col` is given -- preserving exact existing
# output and column schema (Policy 18). Opt-in callers may set
# `unresolved_policy` to `"abort"` or `"na"`, and `add_provenance = TRUE` to
# carry `method_residue_dm` onto `x`.
.apply_residue_kgdm <- function(
  x,
  residue_kgdm,
  mass_col = NULL,
  unresolved_policy = c("item_fallback", "abort", "na"),
  add_provenance = FALSE,
  feed_items = c(2105L, 2106L)
) {
  unresolved_policy <- rlang::arg_match(unresolved_policy)
  if (is.null(residue_kgdm)) {
    return(x)
  }
  x_pol <- .ensure_residue_dm_polity(x)$polity_code
  kgdm_keyed <- .ensure_residue_dm_polity(residue_kgdm)
  has_method <- rlang::has_name(kgdm_keyed, "method_residue_dm")
  kgdm_join <- tibble::tibble(
    .year = as.integer(kgdm_keyed$year),
    .polity_key = as.character(kgdm_keyed$polity_code),
    .item_cbs_code = as.integer(kgdm_keyed$item_cbs_code),
    residue_kgdm_kgfm = as.numeric(kgdm_keyed$residue_kgdm_kgfm),
    .matched_method = if (has_method) {
      as.character(kgdm_keyed$method_residue_dm)
    } else {
      dplyr::if_else(
        !is.na(kgdm_keyed$residue_kgdm_kgfm),
        "domestic_mix",
        NA_character_
      )
    }
  )
  out <- x |>
    dplyr::mutate(
      .year = as.integer(.data$year),
      .polity_key = as.character(x_pol),
      .item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::left_join(
      kgdm_join,
      by = c(".year", ".polity_key", ".item_cbs_code"),
      relationship = "many-to-one",
      na_matches = "never"
    )
  is_res <- out$.item_cbs_code %in% as.integer(feed_items)
  gap <- is_res & is.na(out$residue_kgdm_kgfm)
  if (any(gap)) {
    if (unresolved_policy == "abort") {
      gap_keys <- tibble::tibble(
        polity_code = out$.polity_key[gap],
        year = out$.year[gap],
        item_cbs_code = out$.item_cbs_code[gap]
      )
      .abort_unresolved_residue_dm(gap_keys)
    }
    if (unresolved_policy == "item_fallback" && !is.null(mass_col)) {
      .warn_residue_kgdm_gap(out, mass_col, feed_items = feed_items)
    }
  }
  if (unresolved_policy == "na") {
    out$product_kgdm_kgfm[is_res] <- out$residue_kgdm_kgfm[is_res]
  } else {
    out$product_kgdm_kgfm <- dplyr::coalesce(
      out$residue_kgdm_kgfm,
      out$product_kgdm_kgfm
    )
  }
  if (isTRUE(add_provenance)) {
    out$method_residue_dm <- dplyr::case_when(
      !is_res ~ NA_character_,
      !is.na(out$residue_kgdm_kgfm) ~ out$.matched_method,
      unresolved_policy == "item_fallback" ~ "item_fallback",
      TRUE ~ "unresolved_na"
    )
  }
  out |>
    dplyr::select(
      -".year",
      -".polity_key",
      -".item_cbs_code",
      -"residue_kgdm_kgfm",
      -".matched_method"
    )
}

# Residue feed the crop-mix table did not cover keeps the item coefficient;
# name how much, so a desync between the table and the CBS is visible.
.warn_residue_kgdm_gap <- function(
  out,
  mass_col,
  feed_items = c(2105L, 2106L)
) {
  gap <- out$.item_cbs_code %in% feed_items & is.na(out$residue_kgdm_kgfm)
  if (!any(gap)) {
    return(invisible(NULL))
  }
  mass_t <- round(sum(out[[mass_col]][gap], na.rm = TRUE))
  n_rows <- sum(gap)
  cli::cli_warn(
    c(
      "!" = "{n_rows} residue feed rows ({mass_t} t fresh) have no crop-mix
       dry-matter content, so they keep the item's single coefficient.",
      "i" = "That coefficient is the one whep#1215 replaced; for
       {.val Other crop residues} it overstates dry matter about 1.9x."
    ),
    class = "whep_unresolved_residue_dm_fallback"
  )
  invisible(NULL)
}

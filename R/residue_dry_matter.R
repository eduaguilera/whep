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
    return(whep_carry_access(
      .empty_origin_residue_kgdm(),
      cbs,
      domestic_kgdm,
      bilateral_trade,
      item_kgdm
    ))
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
  whep_carry_access(resolved, cbs, domestic_kgdm, bilateral_trade, item_kgdm)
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
  if (!is.data.frame(residues)) {
    cli::cli_abort(
      "{.arg residues} must be a data frame.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  if (!rlang::has_name(residues, "value_dm")) {
    cli::cli_abort(
      c(
        "The crop residues carry no {.field value_dm} column.",
        i = "Pass the output of {.fn get_primary_residues}."
      ),
      class = "whep_residue_no_dry_matter"
    )
  }
  if (!rlang::has_name(residues, "value")) {
    cli::cli_abort(
      "{.arg residues} is missing required column {.field value}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  feed_items <- .validate_residue_feed_items(feed_items)
  keyed <- .ensure_residue_dm_polity(residues)
  item_res <- as.integer(keyed$item_cbs_code_residue)
  keep_in <- !is.na(keyed$polity_code) &
    !is.na(item_res) &
    item_res %in% feed_items
  if (!any(keep_in)) {
    return(whep_carry_access(.empty_residue_kgdm(), residues))
  }
  val <- as.numeric(keyed$value[keep_in])
  val_dm <- as.numeric(keyed$value_dm[keep_in])
  bad_nonfin <- .is_nonfinite_val(val) | .is_nonfinite_val(val_dm)
  bad_neg <- (!is.na(val) & val < 0) | (!is.na(val_dm) & val_dm < 0)
  both_present <- !is.na(val) & !is.na(val_dm)
  bad_bounds <- both_present & (val_dm > val | (val > 0 & val_dm <= 0))
  if (any(bad_nonfin | bad_neg | bad_bounds)) {
    cli::cli_abort(
      c(
        "{.arg residues} contains invalid {.field value} or \\
         {.field value_dm} mass.",
        i = "Every non-missing residue row must be finite with \\
             {.code 0 < value_dm <= value} (or both zero)."
      ),
      class = "whep_invalid_residue_kgdm"
    )
  }
  feed <- tibble::new_tibble(
    list(
      year = keyed$year[keep_in],
      polity_code = keyed$polity_code[keep_in],
      item_cbs_code_crop = keyed$item_cbs_code_crop[keep_in],
      item_cbs_code_residue = keyed$item_cbs_code_residue[keep_in],
      value = val,
      value_dm = val_dm
    ),
    nrow = sum(keep_in)
  )
  split_res <- .residue_recovered_split(feed, warn = FALSE)
  # `feed_dm_t` is named for dry matter but carries the pin's fresh mass:
  # the destiny rates are unitless, so the split keeps the input's unit.
  fm <- split_res$feed_dm_t
  pos <- !is.na(fm) & fm > 0
  if (!any(pos)) {
    return(whep_carry_access(.empty_residue_kgdm(), residues))
  }
  dt <- data.table::setDT(list(
    year = as.integer(split_res$year[pos]),
    polity_code = as.character(split_res$polity_code[pos]),
    item_cbs_code = as.integer(split_res$item_cbs_code_residue[pos]),
    feed_fm_t = fm[pos],
    feed_true_dm_t = fm[pos] * (split_res$value_dm[pos] / split_res$value[pos])
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = c("feed_fm_t", "feed_true_dm_t")
  ]
  kgdm <- agg[["feed_true_dm_t"]] / agg[["feed_fm_t"]]
  ok <- !is.na(kgdm)
  if (any(!is.finite(kgdm[ok]) | kgdm[ok] <= 0 | kgdm[ok] > 1)) {
    cli::cli_abort(
      "Computed {.field residue_kgdm_kgfm} must lie strictly in {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  tibble::new_tibble(
    list(
      year = agg[["year"]][ok],
      polity_code = agg[["polity_code"]][ok],
      item_cbs_code = agg[["item_cbs_code"]][ok],
      residue_kgdm_kgfm = kgdm[ok]
    ),
    nrow = sum(ok)
  ) |>
    whep_carry_access(residues)
}

.is_nonfinite_val <- function(x) {
  is.infinite(x) | is.nan(x)
}

.as_clean_tibble <- function(x) {
  if (tibble::is_tibble(x)) {
    return(x)
  }
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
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
  yr <- as.integer(keyed$year)
  pol <- as.character(keyed$polity_code)
  item <- as.integer(keyed$item_cbs_code)
  in_scope <- !is.na(item) & item %in% feed_items & !is.na(yr) & !is.na(pol)
  if (!any(in_scope)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      production = numeric(),
      import = numeric(),
      feed_fm_t = numeric()
    ))
  }
  prod_raw <- as.numeric(keyed$production[in_scope])
  imp_raw <- as.numeric(keyed$import[in_scope])
  feed_v <- if (has_feed) {
    as.numeric(keyed$feed[in_scope])
  } else {
    rep.int(NA_real_, sum(in_scope))
  }
  bad_nonfin <- .is_nonfinite_val(prod_raw) |
    .is_nonfinite_val(imp_raw) |
    (has_feed & .is_nonfinite_val(feed_v))
  if (any(bad_nonfin)) {
    cli::cli_abort(
      "{.arg cbs} contains non-finite residue production, import or feed mass.",
      class = "whep_invalid_residue_supply"
    )
  }
  prod_v <- prod_raw
  prod_v[is.na(prod_v)] <- 0
  imp_v <- imp_raw
  imp_v[is.na(imp_v)] <- 0
  bad_neg <- prod_v < 0 |
    imp_v < 0 |
    (has_feed & !is.na(feed_v) & feed_v < 0)
  if (any(bad_neg, na.rm = TRUE)) {
    cli::cli_abort(
      "{.arg cbs} contains negative residue production, import or feed mass.",
      class = "whep_invalid_residue_supply"
    )
  }
  keep <- if (has_feed) {
    !is.na(feed_v) & feed_v > 0
  } else {
    prod_v > 0 | imp_v > 0
  }
  yr_k <- yr[in_scope][keep]
  pol_k <- pol[in_scope][keep]
  item_k <- item[in_scope][keep]
  if (
    length(yr_k) > 1L &&
      anyDuplicated(data.table::setDT(list(
        year = yr_k,
        polity_code = pol_k,
        item_cbs_code = item_k
      ))) >
        0L
  ) {
    cli::cli_abort(
      "{.arg cbs} has duplicate {.field (year, polity_code, item_cbs_code)} \\
       residue keys.",
      class = "whep_duplicate_residue_cbs"
    )
  }
  tibble::new_tibble(
    list(
      year = yr_k,
      polity_code = pol_k,
      item_cbs_code = item_k,
      production = prod_v[keep],
      import = imp_v[keep],
      feed_fm_t = feed_v[keep]
    ),
    nrow = length(yr_k)
  )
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
  yr <- as.integer(keyed$year)
  pol <- as.character(keyed$polity_code)
  item <- as.integer(keyed$item_cbs_code)
  val <- as.numeric(keyed$residue_kgdm_kgfm)
  in_scope <- !is.na(item) &
    item %in% feed_items &
    !is.na(yr) &
    !is.na(pol)
  if (any(is.nan(val[in_scope]))) {
    cli::cli_abort(
      "{.arg domestic_kgdm} contains {.field residue_kgdm_kgfm} outside \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  keep <- in_scope & !is.na(val)
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      domestic_kgdm_kgfm = numeric()
    ))
  }
  yr_k <- yr[keep]
  pol_k <- pol[keep]
  item_k <- item[keep]
  val_k <- val[keep]
  bad_val <- !is.finite(val_k) | val_k <= 0 | val_k > 1
  if (any(bad_val)) {
    cli::cli_abort(
      "{.arg domestic_kgdm} contains {.field residue_kgdm_kgfm} outside \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  if (
    length(yr_k) > 1L &&
      anyDuplicated(data.table::setDT(list(
        year = yr_k,
        polity_code = pol_k,
        item_cbs_code = item_k
      ))) >
        0L
  ) {
    cli::cli_abort(
      "{.arg domestic_kgdm} has duplicate \\
       {.field (year, polity_code, item_cbs_code)} keys.",
      class = "whep_duplicate_residue_kgdm"
    )
  }
  tibble::new_tibble(
    list(
      year = yr_k,
      polity_code = pol_k,
      item_cbs_code = item_k,
      domestic_kgdm_kgfm = val_k
    ),
    nrow = length(yr_k)
  )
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
  ic_raw <- as.integer(item_kgdm$item_cbs_code)
  ik_raw <- as.numeric(item_kgdm$product_kgdm_kgfm)
  if (any(is.nan(ik_raw[!is.na(ic_raw)]))) {
    cli::cli_abort(
      "{.arg item_kgdm} contains {.field product_kgdm_kgfm} outside \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }
  out <- tibble::tibble(
    item_cbs_code = ic_raw,
    item_kgdm_kgfm = ik_raw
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
    u_chr <- as.character(bt$unit)
    u_uniq <- unique(u_chr)
    u_ok <- is.na(u_uniq) | tolower(u_uniq) %in% c("tonnes", "t")
    if (!all(u_ok)) {
      bt <- bt[u_ok[data.table::chmatch(u_chr, u_uniq)], , drop = FALSE]
    }
  }
  bt$year <- as.integer(bt$year)
  bt$item_cbs_code <- as.integer(bt$item_cbs_code)
  bt$value <- as.numeric(bt$value)
  bt <- bt[
    !is.na(bt$year) & bt$item_cbs_code %in% feed_items,
    ,
    drop = FALSE
  ]
  if (any(.is_nonfinite_val(bt$value))) {
    cli::cli_abort(
      "{.arg bilateral_trade} contains non-finite trade flows.",
      class = "whep_invalid_bilateral_trade"
    )
  }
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
  dt <- data.table::setDT(list(
    year = year[keep],
    item_cbs_code = item_cbs_code[keep],
    exporter_polity_code = exporter[keep],
    importer_polity_code = importer[keep],
    value = value[keep]
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c(
      "year",
      "item_cbs_code",
      "exporter_polity_code",
      "importer_polity_code"
    ),
    .SDcols = "value"
  ]
  if (any(!is.finite(agg[["value"]]))) {
    cli::cli_abort(
      "{.arg bilateral_trade} summed trade flows overflowed to non-finite \\
       values.",
      class = "whep_invalid_bilateral_trade"
    )
  }
  tibble::new_tibble(
    list(
      year = agg[["year"]],
      item_cbs_code = agg[["item_cbs_code"]],
      exporter_polity_code = agg[["exporter_polity_code"]],
      importer_polity_code = agg[["importer_polity_code"]],
      value = agg[["value"]]
    ),
    nrow = nrow(agg)
  )
}

.normalise_pin_bilateral <- function(bt) {
  el_chr <- as.character(bt$element)
  el_uniq <- unique(el_chr)
  el_norm <- tolower(trimws(el_uniq))
  el_id <- data.table::chmatch(el_chr, el_uniq)
  el <- el_norm[el_id]
  valid_el <- el %in% c("export", "import")
  if (!any(valid_el)) {
    return(.empty_origin_bilateral())
  }
  yr <- bt$year[valid_el]
  item <- bt$item_cbs_code[valid_el]
  val <- bt$value[valid_el]
  rep_pol <- as.character(bt$reporting_polity_code[valid_el])
  par_pol <- as.character(bt$partner_polity_code[valid_el])
  is_exp <- el[valid_el] == "export"
  exp_edges <- .collapse_directed_bilateral(
    year = yr[is_exp],
    item_cbs_code = item[is_exp],
    exporter = rep_pol[is_exp],
    importer = par_pol[is_exp],
    value = val[is_exp]
  )
  imp_edges <- .collapse_directed_bilateral(
    year = yr[!is_exp],
    item_cbs_code = item[!is_exp],
    exporter = par_pol[!is_exp],
    importer = rep_pol[!is_exp],
    value = val[!is_exp]
  )
  if (nrow(exp_edges) == 0L) {
    return(imp_edges)
  }
  if (nrow(imp_edges) == 0L) {
    return(exp_edges)
  }
  key_cols <- c(
    "year",
    "item_cbs_code",
    "exporter_polity_code",
    "importer_polity_code"
  )
  exp_dt <- data.table::as.data.table(exp_edges)
  imp_dt <- data.table::as.data.table(imp_edges)
  imp_only <- imp_dt[!exp_dt, on = key_cols]
  if (nrow(imp_only) == 0L) {
    return(exp_edges)
  }
  comb <- data.table::rbindlist(list(exp_dt, imp_only))
  tibble::new_tibble(
    list(
      year = comb[["year"]],
      item_cbs_code = comb[["item_cbs_code"]],
      exporter_polity_code = comb[["exporter_polity_code"]],
      importer_polity_code = comb[["importer_polity_code"]],
      value = comb[["value"]]
    ),
    nrow = nrow(comb)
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
  n_e <- nrow(bilat_norm)
  edges_dt <- data.table::setDT(list(
    year = bilat_norm$year,
    item_cbs_code = bilat_norm$item_cbs_code,
    exporter_polity_code = bilat_norm$exporter_polity_code,
    importer_polity_code = bilat_norm$importer_polity_code
  ))
  val <- bilat_norm$value

  direct_kgdm <- if (nrow(dom_norm) > 0L) {
    dom_dt <- data.table::setDT(list(
      year = dom_norm$year,
      item_cbs_code = dom_norm$item_cbs_code,
      exporter_polity_code = dom_norm$polity_code
    ))
    d_hit <- dom_dt[
      edges_dt,
      on = c("year", "item_cbs_code", "exporter_polity_code"),
      which = TRUE
    ]
    dom_norm$domestic_kgdm_kgfm[d_hit]
  } else {
    rep.int(NA_real_, n_e)
  }

  has_dir <- !is.na(direct_kgdm)
  reexp_kgdm <- if (any(has_dir)) {
    r_in <- data.table::setDT(list(
      year = edges_dt[["year"]][has_dir],
      item_cbs_code = edges_dt[["item_cbs_code"]][has_dir],
      exporter_polity_code = edges_dt[["importer_polity_code"]][has_dir],
      val_w = val[has_dir] * direct_kgdm[has_dir],
      val = val[has_dir]
    ))
    reexp_agg <- r_in[,
      lapply(.SD, sum),
      by = c("year", "item_cbs_code", "exporter_polity_code"),
      .SDcols = c("val_w", "val")
    ]
    if (any(!is.finite(reexp_agg[["val"]]))) {
      cli::cli_abort(
        "{.arg bilateral_trade} re-export flows overflowed to non-finite \\
         values.",
        class = "whep_invalid_bilateral_trade"
      )
    }
    reexp_vec <- reexp_agg[["val_w"]] / reexp_agg[["val"]]
    r_hit <- reexp_agg[
      edges_dt,
      on = c("year", "item_cbs_code", "exporter_polity_code"),
      which = TRUE
    ]
    reexp_vec[r_hit]
  } else {
    rep.int(NA_real_, n_e)
  }

  has_re <- !has_dir & !is.na(reexp_kgdm)
  eff_kgdm <- dplyr::if_else(has_dir, direct_kgdm, reexp_kgdm)
  direct_t <- dplyr::if_else(has_dir, val, 0)
  reexp_t <- dplyr::if_else(has_re, val, 0)
  resolved_t <- direct_t + reexp_t
  resolved_dm_t <- dplyr::if_else(!is.na(eff_kgdm), val * eff_kgdm, 0)

  agg_dt <- data.table::setDT(list(
    year = edges_dt[["year"]],
    item_cbs_code = edges_dt[["item_cbs_code"]],
    importer_polity_code = edges_dt[["importer_polity_code"]],
    bilateral_import_t = val,
    bilateral_direct_t = direct_t,
    bilateral_reexport_t = reexp_t,
    resolved_t = resolved_t,
    resolved_dm_t = resolved_dm_t
  ))[,
    lapply(.SD, sum),
    by = c("year", "item_cbs_code", "importer_polity_code"),
    .SDcols = c(
      "bilateral_import_t",
      "bilateral_direct_t",
      "bilateral_reexport_t",
      "resolved_t",
      "resolved_dm_t"
    )
  ]

  imp_t <- agg_dt[["bilateral_import_t"]]
  if (any(!is.finite(imp_t))) {
    cli::cli_abort(
      "{.arg bilateral_trade} importer flows overflowed to non-finite values.",
      class = "whep_invalid_bilateral_trade"
    )
  }
  res_t <- agg_dt[["resolved_t"]]
  res_dm <- agg_dt[["resolved_dm_t"]]
  tibble::new_tibble(
    list(
      year = agg_dt[["year"]],
      polity_code = agg_dt[["importer_polity_code"]],
      item_cbs_code = agg_dt[["item_cbs_code"]],
      import_kgdm_kgfm = dplyr::if_else(res_t > 0, res_dm / res_t, NA_real_),
      bilateral_import_t = imp_t,
      bilateral_direct_t = agg_dt[["bilateral_direct_t"]],
      bilateral_reexport_t = agg_dt[["bilateral_reexport_t"]],
      bilateral_resolved_share = dplyr::if_else(
        imp_t > 0,
        res_t / imp_t,
        NA_real_
      )
    ),
    nrow = nrow(agg_dt)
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
  n_c <- nrow(cbs_norm)
  cbs_dt <- data.table::setDT(list(
    year = cbs_norm$year,
    polity_code = cbs_norm$polity_code,
    item_cbs_code = cbs_norm$item_cbs_code
  ))
  key_cols <- c("year", "polity_code", "item_cbs_code")

  dom_kgdm <- if (nrow(dom_norm) > 0L) {
    dom_dt <- data.table::setDT(list(
      year = dom_norm$year,
      polity_code = dom_norm$polity_code,
      item_cbs_code = dom_norm$item_cbs_code
    ))
    dom_norm$domestic_kgdm_kgfm[dom_dt[cbs_dt, on = key_cols, which = TRUE]]
  } else {
    rep.int(NA_real_, n_c)
  }

  if (nrow(traced_imp) > 0L) {
    imp_dt <- data.table::setDT(list(
      year = traced_imp$year,
      polity_code = traced_imp$polity_code,
      item_cbs_code = traced_imp$item_cbs_code
    ))
    ihit <- imp_dt[cbs_dt, on = key_cols, which = TRUE]
    imp_kgdm <- traced_imp$import_kgdm_kgfm[ihit]
    b_imp_t <- traced_imp$bilateral_import_t[ihit]
    b_imp_t[is.na(b_imp_t)] <- 0
    b_dir_t <- traced_imp$bilateral_direct_t[ihit]
    b_dir_t[is.na(b_dir_t)] <- 0
    b_re_t <- traced_imp$bilateral_reexport_t[ihit]
    b_re_t[is.na(b_re_t)] <- 0
    b_res_sh <- traced_imp$bilateral_resolved_share[ihit]
  } else {
    imp_kgdm <- rep.int(NA_real_, n_c)
    b_imp_t <- numeric(n_c)
    b_dir_t <- numeric(n_c)
    b_re_t <- numeric(n_c)
    b_res_sh <- rep.int(NA_real_, n_c)
  }

  item_kgdm <- item_norm$item_kgdm_kgfm[
    match(cbs_norm$item_cbs_code, item_norm$item_cbs_code)
  ]
  prod_v <- cbs_norm$production
  imp_v <- cbs_norm$import
  total_supply <- prod_v + imp_v
  has_dom <- !is.na(dom_kgdm)
  has_imp <- !is.na(imp_kgdm)
  raw_dom_share <- dplyr::if_else(
    total_supply > 0,
    prod_v / total_supply,
    dplyr::if_else(has_dom, 1, 0)
  )
  raw_imp_share <- dplyr::if_else(total_supply > 0, imp_v / total_supply, 0)
  ovf <- !is.finite(total_supply)
  if (any(ovf)) {
    scale <- pmax(prod_v[ovf], imp_v[ovf])
    p_s <- prod_v[ovf] / scale
    i_s <- imp_v[ovf] / scale
    denom <- p_s + i_s
    raw_dom_share[ovf] <- p_s / denom
    raw_imp_share[ovf] <- i_s / denom
  }
  pure_dom <- raw_imp_share <= share_tol & raw_dom_share > share_tol
  pure_imp <- raw_dom_share <= share_tol & raw_imp_share > share_tol
  domestic_share <- dplyr::if_else(
    pure_dom,
    1,
    dplyr::if_else(pure_imp, 0, raw_dom_share)
  )
  import_share <- dplyr::if_else(
    pure_dom,
    0,
    dplyr::if_else(pure_imp, 1, raw_imp_share)
  )

  dom_needed <- domestic_share > 0
  imp_needed <- import_share > 0
  is_unresolved <- (dom_needed & !has_dom) |
    (imp_needed & !has_imp) |
    (total_supply == 0 & !has_dom)

  unres_idx <- which(is_unresolved)
  if (length(unres_idx) > 0L) {
    unres_df <- tibble::new_tibble(
      list(
        year = cbs_norm$year[unres_idx],
        polity_code = cbs_norm$polity_code[unres_idx],
        item_cbs_code = cbs_norm$item_cbs_code[unres_idx],
        import = imp_v[unres_idx],
        feed_fm_t = cbs_norm$feed_fm_t[unres_idx]
      ),
      nrow = length(unres_idx)
    )
    if (unresolved_policy == "abort") {
      .abort_unresolved_residue_dm(unres_df)
    }
    if (unresolved_policy == "item_fallback") {
      missing_item <- is.na(item_kgdm[unres_idx])
      if (any(missing_item)) {
        .abort_unresolved_residue_dm(
          unres_df[missing_item, , drop = FALSE],
          reason = paste0(
            "No item-level fallback coefficient exists in {.arg item_kgdm}."
          )
        )
      }
      .warn_unresolved_origin_dm(unres_df)
    }
  }

  eff_dom <- dplyr::if_else(has_dom, dom_kgdm, item_kgdm)
  eff_imp <- dplyr::if_else(has_imp, imp_kgdm, item_kgdm)
  blended <- rep.int(NA_real_, n_c)
  m_dom <- !imp_needed & has_dom
  m_imp <- !dom_needed & imp_needed & has_imp
  m_mix <- dom_needed & imp_needed & has_dom & has_imp
  blended[m_dom] <- dom_kgdm[m_dom]
  blended[m_imp] <- imp_kgdm[m_imp]
  blended[m_mix] <- domestic_share[m_mix] *
    dom_kgdm[m_mix] +
    import_share[m_mix] * imp_kgdm[m_mix]

  fallback_kgdm <- dplyr::if_else(
    total_supply > 0,
    domestic_share * eff_dom + import_share * eff_imp,
    item_kgdm
  )
  res_kgdm <- if (unresolved_policy == "item_fallback") {
    dplyr::if_else(is_unresolved, fallback_kgdm, blended)
  } else {
    dplyr::if_else(is_unresolved, NA_real_, blended)
  }
  unres_label <- if (unresolved_policy == "item_fallback") {
    "item_fallback"
  } else {
    "unresolved_na"
  }
  method_dm <- dplyr::if_else(
    is_unresolved,
    unres_label,
    dplyr::if_else(
      !imp_needed,
      "domestic_mix",
      dplyr::if_else(!dom_needed, "import_origin_mix", "mixed_origin_mix")
    )
  )
  feed_fm <- cbs_norm$feed_fm_t
  feed_dm <- dplyr::if_else(!is.na(feed_fm), feed_fm * res_kgdm, NA_real_)

  tibble::new_tibble(
    list(
      year = cbs_norm$year,
      polity_code = cbs_norm$polity_code,
      item_cbs_code = cbs_norm$item_cbs_code,
      residue_kgdm_kgfm = res_kgdm,
      method_residue_dm = method_dm,
      domestic_share = domestic_share,
      import_share = import_share,
      domestic_kgdm_kgfm = dom_kgdm,
      import_kgdm_kgfm = imp_kgdm,
      bilateral_import_t = b_imp_t,
      bilateral_direct_t = b_dir_t,
      bilateral_reexport_t = b_re_t,
      bilateral_resolved_share = b_res_sh,
      feed_fm_t = feed_fm,
      feed_dm_t = feed_dm
    ),
    nrow = n_c
  )
}

.assert_origin_residue_bounds <- function(tbl) {
  if (
    !is.character(tbl$method_residue_dm) ||
      anyNA(tbl$method_residue_dm) ||
      !is.numeric(tbl$domestic_share) ||
      !is.numeric(tbl$import_share) ||
      any(!is.finite(tbl$domestic_share)) ||
      any(!is.finite(tbl$import_share))
  ) {
    cli::cli_abort(
      "Origin residue table has invalid share or provenance column types.",
      class = "whep_invalid_residue_kgdm"
    )
  }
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
    return(.as_clean_tibble(x))
  }
  feed_items_int <- as.integer(feed_items)
  item_int <- as.integer(x$item_cbs_code)
  res_idx <- which(!is.na(item_int) & item_int %in% feed_items_int)
  if (length(res_idx) == 0L) {
    .ensure_residue_dm_polity(x)
    out <- .as_clean_tibble(x)
    if (isTRUE(add_provenance)) {
      out$method_residue_dm <- rep.int(NA_character_, nrow(out))
    }
    return(whep_carry_access(out, x, residue_kgdm))
  }

  x_sub <- x[res_idx, , drop = FALSE]
  sub_pol <- as.character(.ensure_residue_dm_polity(x_sub)$polity_code)
  sub_yr <- as.integer(x_sub$year)
  sub_item <- item_int[res_idx]

  kgdm_keyed <- .ensure_residue_dm_polity(residue_kgdm)
  k_yr <- as.integer(kgdm_keyed$year)
  k_pol <- as.character(kgdm_keyed$polity_code)
  k_item <- as.integer(kgdm_keyed$item_cbs_code)
  k_val <- as.numeric(kgdm_keyed$residue_kgdm_kgfm)
  k_ok <- !is.na(k_yr) & !is.na(k_pol) & !is.na(k_item)
  k_v_ok <- k_val[k_ok]
  bad_k_val <- is.nan(k_v_ok) |
    (!is.na(k_v_ok) & (!is.finite(k_v_ok) | k_v_ok <= 0 | k_v_ok > 1))
  if (any(bad_k_val)) {
    cli::cli_abort(
      "{.arg residue_kgdm} contains {.field residue_kgdm_kgfm} outside \\
       {.val (0, 1]}.",
      class = "whep_invalid_residue_kgdm"
    )
  }

  has_method <- rlang::has_name(kgdm_keyed, "method_residue_dm")
  k_meth <- if (has_method) {
    as.character(kgdm_keyed$method_residue_dm)
  } else {
    dplyr::if_else(!is.na(k_val), "domestic_mix", NA_character_)
  }

  matched_val <- rep.int(NA_real_, length(res_idx))
  matched_meth <- rep.int(NA_character_, length(res_idx))
  sub_ok <- !is.na(sub_yr) & !is.na(sub_pol)
  if (any(k_ok) && any(sub_ok)) {
    k_dt <- data.table::setDT(list(
      year = k_yr[k_ok],
      polity_code = k_pol[k_ok],
      item_cbs_code = k_item[k_ok]
    ))
    if (nrow(k_dt) > 1L && anyDuplicated(k_dt) > 0L) {
      cli::cli_abort(
        "{.arg residue_kgdm} has duplicate {.field (year, polity_code, item_cbs_code)} keys.",
        class = c(
          "whep_duplicate_residue_kgdm",
          "dplyr_error_join_relationship_many_to_one"
        )
      )
    }
    s_dt <- data.table::setDT(list(
      year = sub_yr[sub_ok],
      polity_code = sub_pol[sub_ok],
      item_cbs_code = sub_item[sub_ok]
    ))
    hit <- k_dt[
      s_dt,
      on = c("year", "polity_code", "item_cbs_code"),
      which = TRUE
    ]
    matched_val[sub_ok] <- k_val[k_ok][hit]
    matched_meth[sub_ok] <- k_meth[k_ok][hit]
  }

  gap <- is.na(matched_val)
  if (any(gap)) {
    if (unresolved_policy == "abort") {
      gap_keys <- tibble::new_tibble(
        list(
          polity_code = sub_pol[gap],
          year = sub_yr[gap],
          item_cbs_code = sub_item[gap]
        ),
        nrow = sum(gap)
      )
      .abort_unresolved_residue_dm(gap_keys)
    }
    if (unresolved_policy == "item_fallback" && !is.null(mass_col)) {
      mass_t <- round(sum(x[[mass_col]][res_idx[gap]], na.rm = TRUE))
      .emit_residue_kgdm_gap_warn(sum(gap), mass_t)
    }
  }

  out <- .as_clean_tibble(x)
  if (unresolved_policy == "na") {
    out$product_kgdm_kgfm[res_idx] <- matched_val
  } else {
    hit_ok <- !gap
    if (any(hit_ok)) {
      out$product_kgdm_kgfm[res_idx[hit_ok]] <- matched_val[hit_ok]
    }
  }
  if (isTRUE(add_provenance)) {
    prov <- rep.int(NA_character_, nrow(out))
    unres_lbl <- if (unresolved_policy == "item_fallback") {
      "item_fallback"
    } else {
      "unresolved_na"
    }
    prov[res_idx] <- dplyr::if_else(gap, unres_lbl, matched_meth)
    out$method_residue_dm <- prov
  }
  whep_carry_access(out, x, residue_kgdm)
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
  .emit_residue_kgdm_gap_warn(sum(gap), mass_t)
}

.emit_residue_kgdm_gap_warn <- function(n_rows, mass_t) {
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

# Opt-in diagnostic for subnational admin-shares value provenance (#1341).
#
# Purely diagnostic: mutates no published outputs, pins, or legacy defaults
# (Policy 18). Every dplyr verb references columns through `.data$` or
# `dplyr::all_of()`, so no bare NSE globals are added to `R/utils.R`.

#' Diagnose value provenance across subnational admin-shares tables
#'
#' @description
#' Audit the `treatment_value` provenance channel on any subnational
#' admin-shares table (such as [read_admin_shares()]$shares or
#' [resolve_admin_shares()]$winners) without mutating any data or published
#' defaults (`whep#1341`, Policy 18).
#'
#' The diagnostic separates two distinct views of every row and checks exact
#' row-conservation identities across both:
#'
#' 1. **Stamped provenance**: inspects the existing `treatment_value` column to
#'    detect whether the channel is absent (`"missing_column"`), empty
#'    (`"empty"`), wholly unpopulated (`"all_na"`), partially populated
#'    (`"partial_na"`), or completely populated (`"populated"`), while counting
#'    any out-of-vocabulary strings (`n_stamped_invalid`) without dropping them.
#' 2. **Rule-classified provenance**: applies an explicit, inspectable,
#'    user-overridable source-to-treatment rule table classifying rows into
#'    `"observed"`, `"reconstructed"`, or `"unknown"` without inventing
#'    unverified labels.
#'
#' Built-in default rules mirror the verified panel audit in
#' `inst/scripts/prepare_admin_shares_pin.R` and `.admin_source_registry()`:
#'
#' - Observational-lane tier-2 families (`"admin-stats-japan"`,
#'   `"admin-stats-spain-provinces"`, `"admin-stats-australia"`,
#'   `"admin-stats-france-livestock"`) and official tier-1 agency feeds
#'   (`"USDA_NASS"`, `"IBGE_PAM"`, `"IBGE_PPM"`, `"Eurostat_apro_cpshr"`,
#'   `"Eurostat_apro_cpnhr_h"`, `"Eurostat_apro_mt_ls_r"`,
#'   `"Eurostat_ef_lsk_poultry"`, `"JRC_subnational_crops"`) default to
#'   `"observed"`.
#' - When `use_value_flags = TRUE`, Eurostat rows carrying `value_flag`
#'   observation codes `"e"` or `"f"` (estimated or forecast per Eurostat
#'   `CL_OBS_STATUS`) and JRC rows carrying `calculated_value`,
#'   `calculated_region`, or `calculated_crop` flags refine `"observed"`
#'   baseline rows to `"reconstructed"`.
#' - `"admin-stats-latam"` crop rows default to `"reconstructed"` because all
#'   in-scope upstream Latin American crop rows come from
#'   `lane == "legacy_balanced"`. `"admin-stats-latam"` livestock rows default
#'   to `"unknown"` when no `lane` column is present, because the upstream panel
#'   mixes observational and `legacy_balanced` head counts while the family pin
#'   drops `lane`. Supplying a `lane` column or an explicit `rules` override
#'   resolves them directly.
#' - Any source absent from `rules` and carrying no `lane` is classified as
#'   `"unknown"` and surfaced in `unclassified_sources`; it is never defaulted
#'   to `"observed"`.
#'
#' Classification priority per row is: missing or empty `source` (`"unknown"`),
#' then exact `(source, domain)` and `(source, "all")` user overrides in
#' `rules`, then row-level `lane` when present and non-missing
#' (`"observational"` -> `"observed"`; `"legacy_balanced"`, `"balanced"`,
#' `"interpolated"`, `"reconstructed"` -> `"reconstructed"`; any other lane ->
#' `"unknown"`), then built-in default rules, and finally `"unknown"`
#' (`"not_in_rules"`).
#'
#' @param admin_shares Data frame, tibble, or `data.table` of subnational
#'   administrative rows carrying at least `source` (character) and `year`
#'   (numeric or integer). Optional columns used when present include
#'   `treatment_value`, `polity_code`, `reporting_polity_code`, `area_code`,
#'   `level_polity_code`, `source_native_id`, `source_native_unit_id`,
#'   `species_group`, `indicator_used`, `quantity`, `value`, `share`,
#'   `value_flag`, `tier`, `lane`, `calculated_value`, `calculated_region`,
#'   and `calculated_crop`. Caller `data.table` inputs are never modified in
#'   place.
#' @param rules Optional data frame overriding or extending the built-in
#'   source classification table. Must carry non-missing character `source` and
#'   `treatment_class` in `c("observed", "reconstructed", "unknown")`. May also
#'   carry `domain` in `c("all", "crop", "livestock")` (defaults to `"all"`)
#'   and `rule_basis` (character description, defaults to `"user_override"`).
#'   Duplicate `(source, domain)` pairs (matched case- and
#'   whitespace-insensitively on `source`) abort. Defaults to `NULL`.
#' @param use_value_flags Logical scalar; if `TRUE` (default), Eurostat
#'   `"e"`/`"f"` flags and JRC `calculated_*` flags refine `"observed"`
#'   baseline rows to `"reconstructed"`. Set to `FALSE` to inspect pure
#'   source-level classification without flag refinement.
#'
#' @return A named list of five tibbles, each preserving restricted-input
#'   provenance via [whep_carry_access()]:
#'   - `overall`: One-row summary of total rows, sources, polities, units,
#'     year span, polity-years, stamped `treatment_value` status and counts,
#'     rule-classified counts and shares, stamp-versus-rule reconciliation
#'     buckets, shares-only row count, active `polity_key_col`, and logical
#'     `rows_conserved` verifying all row-conservation identities.
#'   - `by_source`: Per-source summary with row counts, crop versus livestock
#'     counts, polity/unit counts, year span, stamped status, rule-classified
#'     counts and shares, and stamp-versus-rule agreement buckets.
#'   - `by_polity`: Per-polity summary keyed on `polity_key` (preferring
#'     `polity_code`, then `reporting_polity_code`, then `area_code`, then
#'     `level_polity_code`, preserving `NA` visibly so row totals always
#'     conserve).
#'   - `unclassified_sources`: Per-`(source, domain, unclassified_reason)`
#'     breakdown of all rows classified as `"unknown"`, conserving
#'     `sum(n_rows) == overall$n_classified_unknown`.
#'   - `rules`: The effective classification rule table (`source`, `domain`,
#'     `treatment_class`, `rule_origin`, `rule_basis`) applied in this run.
#'
#' @seealso [read_admin_shares()], [admin_shares_schema()],
#'   [resolve_admin_shares()], [diagnose_admin_livestock_drops()]
#' @export
#'
#' @examples
#' shares <- tibble::tribble(
#'   ~area_code, ~year, ~source,                       ~species_group,
#'   ~indicator_used,   ~value,  ~share, ~treatment_value, ~value_flag,
#'   110L,       2000L, "admin-stats-japan",           NA_character_,
#'   "area_harvested",  134900,  NA,     NA_character_,    NA_character_,
#'   19L,        2023L, "admin-stats-latam",           NA_character_,
#'   "area_harvested",  NA,      0.79,   NA_character_,    NA_character_,
#'   19L,        2020L, "admin-stats-latam",           "cattle_dairy",
#'   "head_count",      NA,      0.41,   NA_character_,    NA_character_,
#'   68L,        2020L, "Eurostat_apro_cpshr",         NA_character_,
#'   "area_harvested",  5200,    NA,     NA_character_,    "e"
#' )
#' diag <- diagnose_admin_treatment(shares)
#' diag$overall[, c(
#'   "n_rows",
#'   "treatment_status",
#'   "n_classified_observed",
#'   "n_classified_reconstructed",
#'   "n_classified_unknown",
#'   "rows_conserved"
#' )]
#' diag$unclassified_sources[, c("source", "domain", "unclassified_reason")]
diagnose_admin_treatment <- function(
  admin_shares,
  rules = NULL,
  use_value_flags = TRUE
) {
  .atd_validate_inputs(admin_shares, use_value_flags)
  rule_state <- .atd_prepare_rules(rules)
  pol_info <- .atd_extract_polity(admin_shares)
  has_tv <- rlang::has_name(admin_shares, "treatment_value")

  unit_info <- .atd_extract_units(admin_shares)
  sh_info <- .atd_shares_only_mask(admin_shares)

  if (nrow(admin_shares) == 0L) {
    out <- .atd_empty_result(
      has_tv = has_tv,
      pol_col = pol_info$key_col,
      has_unit = unit_info$has_col,
      has_meas = sh_info$has_measure,
      rules_tbl = rule_state$effective
    )
    return(.atd_carry_all(out, admin_shares, rules))
  }

  work <- .atd_classify_rows(
    df = admin_shares,
    rule_state = rule_state,
    pol_info = pol_info,
    unit_info = unit_info,
    sh_info = sh_info,
    use_value_flags = use_value_flags
  )

  by_source <- .atd_summarise_source(work, has_tv)
  by_polity <- .atd_summarise_polity(work, pol_info$key_col)
  unclassified <- .atd_summarise_unclassified(work)
  overall <- .atd_summarise_overall(
    work = work,
    has_tv = has_tv,
    pol_col = pol_info$key_col,
    by_source = by_source,
    by_polity = by_polity,
    unclassified = unclassified
  )

  out <- list(
    overall = overall,
    by_source = by_source,
    by_polity = by_polity,
    unclassified_sources = unclassified,
    rules = rule_state$effective
  )
  .atd_carry_all(out, admin_shares, rules)
}

# ---- Private helpers: validation and rule registry ---------------------------

.atd_valid_classes <- function() {
  c("observed", "reconstructed", "unknown")
}

.atd_valid_domains <- function() {
  c("all", "crop", "livestock")
}

.atd_reconstructed_lanes <- function() {
  c("legacy_balanced", "balanced", "interpolated", "reconstructed")
}

.atd_canon <- function(x) {
  x <- as.character(x)
  u <- unique(x)
  tolower(trimws(u))[match(x, u)]
}

.atd_validate_inputs <- function(admin_shares, use_value_flags) {
  if (!is.data.frame(admin_shares)) {
    cli::cli_abort(
      "{.arg admin_shares} must be a data frame, not
       {.obj_type_friendly {admin_shares}}.",
      class = "whep_error_admin_treat_input"
    )
  }
  if (
    !is.logical(use_value_flags) ||
      length(use_value_flags) != 1L ||
      is.na(use_value_flags)
  ) {
    cli::cli_abort(
      "{.arg use_value_flags} must be a single non-missing logical value.",
      class = "whep_error_admin_treat_arg"
    )
  }
  req_cols <- c("source", "year")
  missing_cols <- req_cols[!rlang::has_name(admin_shares, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg admin_shares} is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_error_admin_treat_schema"
    )
  }
  if (nrow(admin_shares) == 0L) {
    return(invisible(NULL))
  }
  src_col <- admin_shares[["source"]]
  if (!is.character(src_col) && !all(is.na(src_col))) {
    cli::cli_abort(
      "Column {.field source} must be character, not
       {.obj_type_friendly {src_col}}.",
      class = "whep_error_admin_treat_schema"
    )
  }
  yr_col <- admin_shares[["year"]]
  if (!is.numeric(yr_col) && !all(is.na(yr_col))) {
    cli::cli_abort(
      "Column {.field year} must be numeric or integer, not
       {.obj_type_friendly {yr_col}}.",
      class = "whep_error_admin_treat_schema"
    )
  }
  if (rlang::has_name(admin_shares, "treatment_value")) {
    tv_col <- admin_shares[["treatment_value"]]
    if (!is.character(tv_col) && !all(is.na(tv_col))) {
      cli::cli_abort(
        "Column {.field treatment_value} must be character or all-NA, not
         {.obj_type_friendly {tv_col}}.",
        class = "whep_error_admin_treat_schema"
      )
    }
  }
  invisible(NULL)
}

.atd_default_rules <- function() {
  tibble::tribble(
    ~source,                        ~domain,     ~treatment_class, ~rule_basis,
    "admin-stats-japan",            "all",       "observed",       "Upstream panel 100% observational lane (JPN MAFF/MAF)",
    "admin-stats-spain-provinces",  "all",       "observed",       "Filtered to observational lane in prepare_admin_stats_pins.R",
    "admin-stats-australia",        "all",       "observed",       "Upstream panel 100% observational lane (AUS ABS)",
    "admin-stats-france-livestock", "all",       "observed",       "Upstream panel 100% observational lane (Mediterranean subnational)",
    "admin-stats-latam",            "crop",      "reconstructed",  "Upstream LatAm crop panel 100% legacy_balanced lane",
    "admin-stats-latam",            "livestock", "unknown",        "Upstream LatAm livestock mixes observational and legacy_balanced; lane absent from pin",
    "USDA_NASS",                    "all",       "observed",       "Official USDA NASS subnational agency statistics",
    "IBGE_PAM",                     "all",       "observed",       "Official IBGE PAM municipal crop statistics",
    "IBGE_PPM",                     "all",       "observed",       "Official IBGE PPM municipal livestock statistics",
    "Eurostat_apro_cpshr",          "all",       "observed",       "Official Eurostat regional crop statistics (e/f flags refined)",
    "Eurostat_apro_cpnhr_h",        "all",       "observed",       "Official Eurostat historical crop statistics (e/f flags refined)",
    "Eurostat_apro_mt_ls_r",        "all",       "observed",       "Official Eurostat regional livestock statistics (e/f flags refined)",
    "Eurostat_ef_lsk_poultry",      "all",       "observed",       "Official Eurostat regional poultry statistics (e/f flags refined)",
    "JRC_subnational_crops",        "all",       "observed",       "Official JRC subnational statistics (calculated_* flags refined)"
  ) |>
    dplyr::mutate(rule_origin = "default") |>
    dplyr::select(
      "source",
      "domain",
      "treatment_class",
      "rule_origin",
      "rule_basis"
    )
}

.atd_validate_user_rules <- function(rules) {
  if (!is.data.frame(rules)) {
    cli::cli_abort(
      "{.arg rules} must be a data frame or {.code NULL}, not
       {.obj_type_friendly {rules}}.",
      class = "whep_error_admin_treat_rules"
    )
  }
  req_cols <- c("source", "treatment_class")
  missing_cols <- req_cols[!rlang::has_name(rules, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg rules} is missing required column{?s}: {.field {missing_cols}}.",
      class = "whep_error_admin_treat_rules"
    )
  }
  n_r <- nrow(rules)
  if (n_r == 0L) {
    return(tibble::tibble(
      source = character(),
      domain = character(),
      treatment_class = character(),
      rule_origin = character(),
      rule_basis = character()
    ))
  }
  src <- rules[["source"]]
  if (!is.character(src) || anyNA(src) || any(!nzchar(trimws(src)))) {
    cli::cli_abort(
      "{.arg rules}$source must contain non-missing, non-empty strings.",
      class = "whep_error_admin_treat_rules"
    )
  }
  cls <- rules[["treatment_class"]]
  valid_cls <- .atd_valid_classes()
  if (!is.character(cls) || anyNA(cls) || any(!cls %in% valid_cls)) {
    bad <- unique(as.character(cls[is.na(cls) | !cls %in% valid_cls]))
    cli::cli_abort(
      c(
        "{.arg rules}$treatment_class carries invalid value{?s}: {.val {bad}}.",
        "i" = "Allowed values: {.val {valid_cls}}."
      ),
      class = "whep_error_admin_treat_rules"
    )
  }
  dom <- if (rlang::has_name(rules, "domain")) {
    rules[["domain"]]
  } else {
    rep("all", n_r)
  }
  valid_dom <- .atd_valid_domains()
  if (!is.character(dom) || anyNA(dom) || any(!dom %in% valid_dom)) {
    bad <- unique(as.character(dom[is.na(dom) | !dom %in% valid_dom]))
    cli::cli_abort(
      c(
        "{.arg rules}$domain carries invalid value{?s}: {.val {bad}}.",
        "i" = "Allowed values: {.val {valid_dom}}."
      ),
      class = "whep_error_admin_treat_rules"
    )
  }
  basis <- if (rlang::has_name(rules, "rule_basis")) {
    b <- as.character(rules[["rule_basis"]])
    dplyr::if_else(is.na(b) | !nzchar(trimws(b)), "user_override", b)
  } else {
    rep("user_override", n_r)
  }
  key <- paste(.atd_canon(src), dom, sep = "\r")
  if (anyDuplicated(key) > 0L) {
    dup <- unique(src[duplicated(key)])
    cli::cli_abort(
      "{.arg rules} contains duplicate (source, domain) entries for
       {.val {dup}}.",
      class = "whep_error_admin_treat_rules"
    )
  }
  tibble::tibble(
    source = trimws(src),
    domain = dom,
    treatment_class = cls,
    rule_origin = rep("user_override", n_r),
    rule_basis = basis
  )
}

.atd_prepare_rules <- function(rules) {
  defaults <- .atd_default_rules()
  if (is.null(rules)) {
    return(list(
      defaults = defaults,
      overrides = defaults[0L, , drop = FALSE],
      effective = defaults
    ))
  }
  overrides <- .atd_validate_user_rules(rules)
  if (nrow(overrides) == 0L) {
    return(list(
      defaults = defaults,
      overrides = overrides,
      effective = defaults
    ))
  }
  ov_canon <- .atd_canon(overrides$source)
  ov_all_src <- unique(ov_canon[overrides$domain == "all"])
  ov_keys <- paste(ov_canon, overrides$domain, sep = "\r")

  def_canon <- .atd_canon(defaults$source)
  def_keys <- paste(def_canon, defaults$domain, sep = "\r")
  keep_def <- !(def_canon %in% ov_all_src) & !(def_keys %in% ov_keys)

  effective <- dplyr::bind_rows(defaults[keep_def, , drop = FALSE], overrides)
  list(
    defaults = defaults,
    overrides = overrides,
    effective = effective
  )
}

# ---- Private helpers: feature extraction and classification ------------------

.atd_extract_polity <- function(df) {
  n <- nrow(df)
  candidates <- c(
    "polity_code",
    "reporting_polity_code",
    "area_code",
    "level_polity_code"
  )
  present <- candidates[rlang::has_name(df, candidates)]
  if (length(present) == 0L) {
    return(list(values = rep(NA_character_, n), key_col = "none"))
  }
  if (n == 0L) {
    return(list(values = character(0), key_col = present[[1L]]))
  }
  for (col in present) {
    vals <- df[[col]]
    if (any(!is.na(vals))) {
      return(list(values = as.character(vals), key_col = col))
    }
  }
  list(values = rep(NA_character_, n), key_col = present[[1L]])
}

.atd_extract_units <- function(df) {
  n <- nrow(df)
  candidates <- c(
    "source_native_id",
    "source_native_unit_id",
    "level_polity_code"
  )
  present <- candidates[rlang::has_name(df, candidates)]
  if (length(present) == 0L) {
    return(list(values = rep(NA_character_, n), has_col = FALSE))
  }
  for (col in present) {
    vals <- df[[col]]
    if (n == 0L || any(!is.na(vals))) {
      return(list(values = as.character(vals), has_col = TRUE))
    }
  }
  list(values = rep(NA_character_, n), has_col = TRUE)
}

.atd_row_domain <- function(df) {
  n <- nrow(df)
  is_lsk <- rep(FALSE, n)
  if (rlang::has_name(df, "species_group")) {
    sg <- df[["species_group"]]
    is_lsk <- is_lsk | (!is.na(sg) & nzchar(trimws(as.character(sg))))
  }
  if (rlang::has_name(df, "indicator_used")) {
    ind <- as.character(df[["indicator_used"]])
    is_lsk <- is_lsk | (!is.na(ind) & ind == "head_count")
  }
  if (rlang::has_name(df, "quantity")) {
    qty <- as.character(df[["quantity"]])
    is_lsk <- is_lsk | (!is.na(qty) & qty == "heads")
  }
  ifelse(is_lsk, "livestock", "crop")
}

.atd_shares_only_mask <- function(df) {
  has_val <- rlang::has_name(df, "value")
  has_sh <- rlang::has_name(df, "share")
  n <- nrow(df)
  if (!has_val && !has_sh) {
    return(list(mask = rep(FALSE, n), has_measure = FALSE))
  }
  if (has_val && has_sh) {
    mask <- is.na(df[["value"]]) & !is.na(df[["share"]])
    return(list(mask = mask, has_measure = TRUE))
  }
  if (has_sh) {
    return(list(mask = !is.na(df[["share"]]), has_measure = TRUE))
  }
  list(mask = rep(FALSE, n), has_measure = TRUE)
}

.atd_lookup_rules <- function(src_canon, domain, rules_tbl) {
  n <- length(src_canon)
  if (nrow(rules_tbl) == 0L || n == 0L) {
    return(list(
      matched = rep(FALSE, n),
      cls = rep(NA_character_, n),
      basis = rep(NA_character_, n)
    ))
  }
  r_canon <- .atd_canon(rules_tbl$source)
  is_dom <- rules_tbl$domain != "all"
  is_all <- !is_dom

  cls <- rep(NA_character_, n)
  basis <- rep(NA_character_, n)
  matched <- rep(FALSE, n)

  if (any(is_dom)) {
    dom_tbl <- rules_tbl[is_dom, , drop = FALSE]
    dom_keys <- paste(r_canon[is_dom], dom_tbl$domain, sep = "\r")
    row_keys <- paste(src_canon, domain, sep = "\r")
    hit <- match(row_keys, dom_keys)
    ok <- !is.na(hit)
    if (any(ok)) {
      matched[ok] <- TRUE
      cls[ok] <- dom_tbl$treatment_class[hit[ok]]
      basis[ok] <- dom_tbl$rule_basis[hit[ok]]
    }
  }
  if (any(is_all) && any(!matched)) {
    all_tbl <- rules_tbl[is_all, , drop = FALSE]
    all_keys <- r_canon[is_all]
    rem <- which(!matched)
    hit <- match(src_canon[rem], all_keys)
    ok <- !is.na(hit)
    if (any(ok)) {
      idx <- rem[ok]
      matched[idx] <- TRUE
      cls[idx] <- all_tbl$treatment_class[hit[ok]]
      basis[idx] <- all_tbl$rule_basis[hit[ok]]
    }
  }
  list(matched = matched, cls = cls, basis = basis)
}

.atd_flag_is_true <- function(v) {
  if (is.logical(v)) {
    return(!is.na(v) & v)
  }
  if (is.character(v) || is.factor(v)) {
    vc <- .atd_canon(v)
    return(!is.na(vc) & vc %in% c("true", "t", "yes", "1"))
  }
  lv <- suppressWarnings(as.logical(v))
  !is.na(lv) & lv
}

.atd_flag_reconstructed <- function(df, src_canon) {
  n <- nrow(df)
  out <- rep(FALSE, n)
  has_flag <- rlang::has_name(df, "value_flag")

  eu_idx <- which(!is.na(src_canon) & startsWith(src_canon, "eurostat_"))
  if (length(eu_idx) > 0L && has_flag) {
    flags <- as.character(df[["value_flag"]][eu_idx])
    obs_part <- stringr::str_remove(dplyr::coalesce(flags, ""), "\\|.*$")
    out[eu_idx] <- stringr::str_detect(obs_part, "[ef]")
  }

  jrc_idx <- which(!is.na(src_canon) & src_canon == "jrc_subnational_crops")
  if (length(jrc_idx) > 0L) {
    calc <- rep(FALSE, length(jrc_idx))
    for (col in c("calculated_value", "calculated_region", "calculated_crop")) {
      if (rlang::has_name(df, col)) {
        calc <- calc | .atd_flag_is_true(df[[col]][jrc_idx])
      }
    }
    if (has_flag) {
      flags <- as.character(df[["value_flag"]][jrc_idx])
      by_f <- !is.na(flags) &
        stringr::str_detect(
          flags,
          "(^|\\|)calculated_(value|region|crop)(\\||$)"
        )
      calc <- calc | by_f
    }
    out[jrc_idx] <- calc
  }
  out
}

.atd_classify_rows <- function(
  df,
  rule_state,
  pol_info,
  unit_info,
  sh_info,
  use_value_flags
) {
  n <- nrow(df)
  src_raw <- as.character(df[["source"]])
  src_canon <- .atd_canon(src_raw)
  missing_src <- is.na(src_canon) | !nzchar(src_canon)
  domain <- .atd_row_domain(df)

  ov <- .atd_lookup_rules(src_canon, domain, rule_state$overrides)
  def <- .atd_lookup_rules(src_canon, domain, rule_state$defaults)

  has_lane <- rlang::has_name(df, "lane")
  lane_val <- if (has_lane) {
    as.character(df[["lane"]])
  } else {
    rep(NA_character_, n)
  }
  lane_clean <- .atd_canon(lane_val)
  has_row_lane <- !is.na(lane_clean) & nzchar(lane_clean)

  cls <- rep("unknown", n)
  unk_reason <- rep("not_in_rules", n)
  basis <- rep("Source not declared in classification rules", n)

  # Step 4: built-in defaults (lowest priority among matching rules)
  use_def <- !missing_src & def$matched
  if (any(use_def)) {
    cls[use_def] <- def$cls[use_def]
    basis[use_def] <- def$basis[use_def]
    unk_reason[use_def] <- ifelse(
      def$cls[use_def] == "unknown",
      "rule_marked_unknown",
      NA_character_
    )
  }

  # Step 3: row-level lane overrides defaults when present and non-missing
  use_lane <- !missing_src & !ov$matched & has_row_lane
  if (any(use_lane)) {
    l_obs <- use_lane & lane_clean == "observational"
    l_rec <- use_lane & lane_clean %in% .atd_reconstructed_lanes()
    l_unk <- use_lane & !l_obs & !l_rec
    cls[l_obs] <- "observed"
    unk_reason[l_obs] <- NA_character_
    basis[l_obs] <- "Row lane == observational"
    cls[l_rec] <- "reconstructed"
    unk_reason[l_rec] <- NA_character_
    basis[l_rec] <- "Row lane indicates reconstructed series"
    cls[l_unk] <- "unknown"
    unk_reason[l_unk] <- "unrecognised_lane"
    basis[l_unk] <- "Row carries unrecognised lane value"
  }

  # Step 2: user overrides take precedence over lane and defaults
  use_ov <- !missing_src & ov$matched
  if (any(use_ov)) {
    cls[use_ov] <- ov$cls[use_ov]
    basis[use_ov] <- ov$basis[use_ov]
    unk_reason[use_ov] <- ifelse(
      ov$cls[use_ov] == "unknown",
      "rule_marked_unknown",
      NA_character_
    )
  }

  # Optional row-level flag refinement (Eurostat e/f and JRC calculated_*)
  if (isTRUE(use_value_flags)) {
    flagged <- !missing_src &
      cls == "observed" &
      .atd_flag_reconstructed(df, src_canon)
    if (any(flagged)) {
      cls[flagged] <- "reconstructed"
      unk_reason[flagged] <- NA_character_
      basis[
        flagged
      ] <- "Flagged reconstructed by source value_flag/calculated_*"
    }
  }

  # Step 1: missing or empty source always stays unknown
  if (any(missing_src)) {
    cls[missing_src] <- "unknown"
    unk_reason[missing_src] <- "missing_source"
    basis[missing_src] <- "Row carries missing or empty source label"
  }

  tv_raw <- if (rlang::has_name(df, "treatment_value")) {
    as.character(df[["treatment_value"]])
  } else {
    rep(NA_character_, n)
  }
  st_na <- is.na(tv_raw)
  st_obs <- !st_na & tv_raw == "observed"
  st_rec <- !st_na & tv_raw == "reconstructed"
  st_inv <- !st_na & !st_obs & !st_rec
  st_valid <- st_obs | st_rec

  cl_obs <- cls == "observed"
  cl_rec <- cls == "reconstructed"
  cl_unk <- cls == "unknown"

  tier_val <- if (rlang::has_name(df, "tier")) {
    as.integer(df[["tier"]])
  } else {
    rep(NA_integer_, n)
  }

  tibble::tibble(
    source = src_raw,
    domain = domain,
    polity_key = pol_info$values,
    unit_id = unit_info$values,
    has_unit_col = rep(unit_info$has_col, n),
    year = as.integer(df[["year"]]),
    tier = tier_val,
    is_shares_only = sh_info$mask,
    has_measure_col = rep(sh_info$has_measure, n),
    st_obs = st_obs,
    st_rec = st_rec,
    st_na = st_na,
    st_inv = st_inv,
    cl_obs = cl_obs,
    cl_rec = cl_rec,
    cl_unk = cl_unk,
    cmp_agrees = st_valid & !cl_unk & (tv_raw == cls),
    cmp_conflicts = st_valid & !cl_unk & (tv_raw != cls),
    cmp_stamp_only = st_valid & cl_unk,
    cmp_missing_cl = st_na & !cl_unk,
    cmp_both_unk = st_na & cl_unk,
    unk_reason = unk_reason,
    rule_basis = basis
  )
}

# ---- Private helpers: aggregation and invariants -----------------------------

.atd_safe_min_int <- function(x) {
  vals <- x[!is.na(x)]
  if (length(vals) == 0L) {
    return(NA_integer_)
  }
  as.integer(min(vals))
}

.atd_safe_max_int <- function(x) {
  vals <- x[!is.na(x)]
  if (length(vals) == 0L) {
    return(NA_integer_)
  }
  as.integer(max(vals))
}

.atd_count_non_na <- function(x) {
  ok <- !is.na(x)
  if (is.character(x)) {
    ok <- ok & nzchar(trimws(x))
  }
  if (!any(ok)) {
    return(0L)
  }
  as.integer(vctrs::vec_unique_count(x[ok]))
}

.atd_count_pairs <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  if (is.character(a)) {
    ok <- ok & nzchar(trimws(a))
  }
  if (is.character(b)) {
    ok <- ok & nzchar(trimws(b))
  }
  if (!any(ok)) {
    return(0L)
  }
  as.integer(vctrs::vec_unique_count(
    tibble::new_tibble(list(a = a[ok], b = b[ok]), nrow = sum(ok))
  ))
}

.atd_channel_status <- function(n_rows, n_na, has_tv) {
  if (n_rows == 0L) {
    return("empty")
  }
  if (!isTRUE(has_tv)) {
    return("missing_column")
  }
  if (n_na == n_rows) {
    return("all_na")
  }
  if (n_na > 0L) {
    return("partial_na")
  }
  "populated"
}

.atd_collapse_sources <- function(x) {
  vals <- sort(unique(x[!is.na(x) & nzchar(trimws(x))]))
  if (length(vals) == 0L) {
    return(NA_character_)
  }
  stringr::str_c(vals, collapse = "; ")
}

.atd_summarise_source <- function(work, has_tv) {
  total_n <- nrow(work)
  has_unit <- work$has_unit_col[[1L]]
  has_meas <- work$has_measure_col[[1L]]
  work |>
    dplyr::summarise(
      tier = .atd_safe_min_int(.data$tier),
      n_rows = as.integer(dplyr::n()),
      prop_total_rows = dplyr::n() / total_n,
      n_crop_rows = as.integer(sum(.data$domain == "crop")),
      n_livestock_rows = as.integer(sum(.data$domain == "livestock")),
      n_polities = .atd_count_non_na(.data$polity_key),
      n_units = if (has_unit) {
        .atd_count_non_na(.data$unit_id)
      } else {
        NA_integer_
      },
      year_min = .atd_safe_min_int(.data$year),
      year_max = .atd_safe_max_int(.data$year),
      n_polity_years = .atd_count_pairs(.data$polity_key, .data$year),
      n_rows_shares_only = if (has_meas) {
        as.integer(sum(.data$is_shares_only))
      } else {
        NA_integer_
      },
      n_stamped_observed = as.integer(sum(.data$st_obs)),
      n_stamped_reconstructed = as.integer(sum(.data$st_rec)),
      n_stamped_na = as.integer(sum(.data$st_na)),
      n_stamped_invalid = as.integer(sum(.data$st_inv)),
      n_classified_observed = as.integer(sum(.data$cl_obs)),
      n_classified_reconstructed = as.integer(sum(.data$cl_rec)),
      n_classified_unknown = as.integer(sum(.data$cl_unk)),
      n_stamp_agrees = as.integer(sum(.data$cmp_agrees)),
      n_stamp_conflicts = as.integer(sum(.data$cmp_conflicts)),
      n_stamp_only = as.integer(sum(.data$cmp_stamp_only)),
      n_stamp_missing_classified = as.integer(sum(.data$cmp_missing_cl)),
      n_both_unknown = as.integer(sum(.data$cmp_both_unk)),
      .by = "source"
    ) |>
    dplyr::mutate(
      treatment_status = purrr::map2_chr(
        .data$n_rows,
        .data$n_stamped_na,
        \(nr, na_n) .atd_channel_status(nr, na_n, has_tv)
      ),
      prop_stamped_non_na = (.data$n_rows - .data$n_stamped_na) / .data$n_rows,
      prop_classified_observed = .data$n_classified_observed / .data$n_rows,
      prop_classified_reconstructed = .data$n_classified_reconstructed /
        .data$n_rows,
      prop_classified_unknown = .data$n_classified_unknown / .data$n_rows
    ) |>
    dplyr::arrange(.data$source) |>
    dplyr::select(
      "source",
      "tier",
      "n_rows",
      "prop_total_rows",
      "n_crop_rows",
      "n_livestock_rows",
      "n_polities",
      "n_units",
      "year_min",
      "year_max",
      "n_polity_years",
      "n_rows_shares_only",
      "treatment_status",
      "n_stamped_observed",
      "n_stamped_reconstructed",
      "n_stamped_na",
      "n_stamped_invalid",
      "prop_stamped_non_na",
      "n_classified_observed",
      "n_classified_reconstructed",
      "n_classified_unknown",
      "prop_classified_observed",
      "prop_classified_reconstructed",
      "prop_classified_unknown",
      "n_stamp_agrees",
      "n_stamp_conflicts",
      "n_stamp_only",
      "n_stamp_missing_classified",
      "n_both_unknown"
    )
}

.atd_summarise_polity <- function(work, pol_col) {
  total_n <- nrow(work)
  has_unit <- work$has_unit_col[[1L]]
  work |>
    dplyr::summarise(
      n_rows = as.integer(dplyr::n()),
      prop_total_rows = dplyr::n() / total_n,
      n_sources = .atd_count_non_na(.data$source),
      sources = .atd_collapse_sources(.data$source),
      n_units = if (has_unit) {
        .atd_count_non_na(.data$unit_id)
      } else {
        NA_integer_
      },
      year_min = .atd_safe_min_int(.data$year),
      year_max = .atd_safe_max_int(.data$year),
      n_years = .atd_count_non_na(.data$year),
      n_stamped_observed = as.integer(sum(.data$st_obs)),
      n_stamped_reconstructed = as.integer(sum(.data$st_rec)),
      n_stamped_na = as.integer(sum(.data$st_na)),
      n_stamped_invalid = as.integer(sum(.data$st_inv)),
      n_classified_observed = as.integer(sum(.data$cl_obs)),
      n_classified_reconstructed = as.integer(sum(.data$cl_rec)),
      n_classified_unknown = as.integer(sum(.data$cl_unk)),
      n_stamp_agrees = as.integer(sum(.data$cmp_agrees)),
      n_stamp_conflicts = as.integer(sum(.data$cmp_conflicts)),
      n_stamp_only = as.integer(sum(.data$cmp_stamp_only)),
      n_stamp_missing_classified = as.integer(sum(.data$cmp_missing_cl)),
      n_both_unknown = as.integer(sum(.data$cmp_both_unk)),
      .by = "polity_key"
    ) |>
    dplyr::mutate(
      polity_key_col = pol_col,
      prop_classified_reconstructed = .data$n_classified_reconstructed /
        .data$n_rows,
      prop_classified_unknown = .data$n_classified_unknown / .data$n_rows
    ) |>
    dplyr::arrange(.data$polity_key) |>
    dplyr::select(
      "polity_key",
      "polity_key_col",
      "n_rows",
      "prop_total_rows",
      "n_sources",
      "sources",
      "n_units",
      "year_min",
      "year_max",
      "n_years",
      "n_stamped_observed",
      "n_stamped_reconstructed",
      "n_stamped_na",
      "n_stamped_invalid",
      "n_classified_observed",
      "n_classified_reconstructed",
      "n_classified_unknown",
      "prop_classified_reconstructed",
      "prop_classified_unknown",
      "n_stamp_agrees",
      "n_stamp_conflicts",
      "n_stamp_only",
      "n_stamp_missing_classified",
      "n_both_unknown"
    )
}

.atd_summarise_unclassified <- function(work) {
  unk <- work[work$cl_unk, , drop = FALSE]
  if (nrow(unk) == 0L) {
    return(.atd_empty_unclassified())
  }
  total_n <- nrow(work)
  unk |>
    dplyr::summarise(
      n_rows = as.integer(dplyr::n()),
      prop_total_rows = dplyr::n() / total_n,
      n_polities = .atd_count_non_na(.data$polity_key),
      year_min = .atd_safe_min_int(.data$year),
      year_max = .atd_safe_max_int(.data$year),
      n_stamped_non_na = as.integer(sum(!.data$st_na)),
      rule_basis = .data$rule_basis[[1L]],
      .by = c("source", "domain", "unk_reason")
    ) |>
    dplyr::rename(unclassified_reason = "unk_reason") |>
    dplyr::arrange(
      .data$source,
      .data$domain,
      .data$unclassified_reason
    )
}

.atd_summarise_overall <- function(
  work,
  has_tv,
  pol_col,
  by_source,
  by_polity,
  unclassified
) {
  n_rows <- as.integer(nrow(work))
  n_st_obs <- as.integer(sum(work$st_obs))
  n_st_rec <- as.integer(sum(work$st_rec))
  n_st_na <- as.integer(sum(work$st_na))
  n_st_inv <- as.integer(sum(work$st_inv))
  n_cl_obs <- as.integer(sum(work$cl_obs))
  n_cl_rec <- as.integer(sum(work$cl_rec))
  n_cl_unk <- as.integer(sum(work$cl_unk))
  n_agrees <- as.integer(sum(work$cmp_agrees))
  n_conflicts <- as.integer(sum(work$cmp_conflicts))
  n_st_only <- as.integer(sum(work$cmp_stamp_only))
  n_miss_cl <- as.integer(sum(work$cmp_missing_cl))
  n_both_unk <- as.integer(sum(work$cmp_both_unk))

  rec_mask <- work$cl_rec
  n_py_rec <- if (any(rec_mask)) {
    .atd_count_pairs(work$polity_key[rec_mask], work$year[rec_mask])
  } else {
    0L
  }
  has_unit <- work$has_unit_col[[1L]]
  has_meas <- work$has_measure_col[[1L]]

  conserved <- identical(
    n_st_obs + n_st_rec + n_st_na + n_st_inv,
    n_rows
  ) &&
    identical(n_cl_obs + n_cl_rec + n_cl_unk, n_rows) &&
    identical(
      n_agrees + n_conflicts + n_st_only + n_miss_cl + n_both_unk + n_st_inv,
      n_rows
    ) &&
    identical(as.integer(sum(by_source$n_rows)), n_rows) &&
    identical(as.integer(sum(by_polity$n_rows)), n_rows) &&
    identical(as.integer(sum(unclassified$n_rows)), n_cl_unk)

  tibble::tibble(
    n_rows = n_rows,
    n_sources = .atd_count_non_na(work$source),
    n_polities = .atd_count_non_na(work$polity_key),
    n_units = if (has_unit) .atd_count_non_na(work$unit_id) else NA_integer_,
    year_min = .atd_safe_min_int(work$year),
    year_max = .atd_safe_max_int(work$year),
    n_polity_years = .atd_count_pairs(work$polity_key, work$year),
    n_polity_years_reconstructed = n_py_rec,
    has_treatment_col = isTRUE(has_tv),
    treatment_status = .atd_channel_status(n_rows, n_st_na, has_tv),
    n_stamped_observed = n_st_obs,
    n_stamped_reconstructed = n_st_rec,
    n_stamped_na = n_st_na,
    n_stamped_invalid = n_st_inv,
    prop_stamped_non_na = (n_rows - n_st_na) / n_rows,
    n_classified_observed = n_cl_obs,
    n_classified_reconstructed = n_cl_rec,
    n_classified_unknown = n_cl_unk,
    prop_classified_observed = n_cl_obs / n_rows,
    prop_classified_reconstructed = n_cl_rec / n_rows,
    prop_classified_unknown = n_cl_unk / n_rows,
    n_stamp_agrees = n_agrees,
    n_stamp_conflicts = n_conflicts,
    n_stamp_only = n_st_only,
    n_stamp_missing_classified = n_miss_cl,
    n_both_unknown = n_both_unk,
    n_rows_shares_only = if (has_meas) {
      as.integer(sum(work$is_shares_only))
    } else {
      NA_integer_
    },
    polity_key_col = pol_col,
    rows_conserved = conserved
  )
}

# ---- Private helpers: empty prototypes and provenance carry ------------------

.atd_empty_by_source <- function() {
  tibble::tibble(
    source = character(),
    tier = integer(),
    n_rows = integer(),
    prop_total_rows = double(),
    n_crop_rows = integer(),
    n_livestock_rows = integer(),
    n_polities = integer(),
    n_units = integer(),
    year_min = integer(),
    year_max = integer(),
    n_polity_years = integer(),
    n_rows_shares_only = integer(),
    treatment_status = character(),
    n_stamped_observed = integer(),
    n_stamped_reconstructed = integer(),
    n_stamped_na = integer(),
    n_stamped_invalid = integer(),
    prop_stamped_non_na = double(),
    n_classified_observed = integer(),
    n_classified_reconstructed = integer(),
    n_classified_unknown = integer(),
    prop_classified_observed = double(),
    prop_classified_reconstructed = double(),
    prop_classified_unknown = double(),
    n_stamp_agrees = integer(),
    n_stamp_conflicts = integer(),
    n_stamp_only = integer(),
    n_stamp_missing_classified = integer(),
    n_both_unknown = integer()
  )
}

.atd_empty_by_polity <- function() {
  tibble::tibble(
    polity_key = character(),
    polity_key_col = character(),
    n_rows = integer(),
    prop_total_rows = double(),
    n_sources = integer(),
    sources = character(),
    n_units = integer(),
    year_min = integer(),
    year_max = integer(),
    n_years = integer(),
    n_stamped_observed = integer(),
    n_stamped_reconstructed = integer(),
    n_stamped_na = integer(),
    n_stamped_invalid = integer(),
    n_classified_observed = integer(),
    n_classified_reconstructed = integer(),
    n_classified_unknown = integer(),
    prop_classified_reconstructed = double(),
    prop_classified_unknown = double(),
    n_stamp_agrees = integer(),
    n_stamp_conflicts = integer(),
    n_stamp_only = integer(),
    n_stamp_missing_classified = integer(),
    n_both_unknown = integer()
  )
}

.atd_empty_unclassified <- function() {
  tibble::tibble(
    source = character(),
    domain = character(),
    unclassified_reason = character(),
    n_rows = integer(),
    prop_total_rows = double(),
    n_polities = integer(),
    year_min = integer(),
    year_max = integer(),
    n_stamped_non_na = integer(),
    rule_basis = character()
  )
}

.atd_empty_result <- function(has_tv, pol_col, has_unit, has_meas, rules_tbl) {
  overall <- tibble::tibble(
    n_rows = 0L,
    n_sources = 0L,
    n_polities = 0L,
    n_units = if (isTRUE(has_unit)) 0L else NA_integer_,
    year_min = NA_integer_,
    year_max = NA_integer_,
    n_polity_years = 0L,
    n_polity_years_reconstructed = 0L,
    has_treatment_col = isTRUE(has_tv),
    treatment_status = "empty",
    n_stamped_observed = 0L,
    n_stamped_reconstructed = 0L,
    n_stamped_na = 0L,
    n_stamped_invalid = 0L,
    prop_stamped_non_na = NA_real_,
    n_classified_observed = 0L,
    n_classified_reconstructed = 0L,
    n_classified_unknown = 0L,
    prop_classified_observed = NA_real_,
    prop_classified_reconstructed = NA_real_,
    prop_classified_unknown = NA_real_,
    n_stamp_agrees = 0L,
    n_stamp_conflicts = 0L,
    n_stamp_only = 0L,
    n_stamp_missing_classified = 0L,
    n_both_unknown = 0L,
    n_rows_shares_only = if (isTRUE(has_meas)) 0L else NA_integer_,
    polity_key_col = pol_col,
    rows_conserved = TRUE
  )
  list(
    overall = overall,
    by_source = .atd_empty_by_source(),
    by_polity = .atd_empty_by_polity(),
    unclassified_sources = .atd_empty_unclassified(),
    rules = rules_tbl
  )
}

.atd_carry_all <- function(result, admin_shares, rules) {
  purrr::map(
    result,
    \(tbl) whep_carry_access(tbl, admin_shares, rules)
  )
}

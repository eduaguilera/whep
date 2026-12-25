.reg_cache <- new.env(parent = emptyenv())

#' Read the imputation source-to-method provenance registry
#'
#' @description
#' Reads `inst/extdata/imputation_methods.csv`, which maps every provenance
#' label in `inst/extdata/source_flags.csv` to its canonical WHEP method
#' identifier, method class, estimation method, data tier (`"Observed"` or
#' `"Imputed"`), logical observed indicator, and reliability class aligned with
#' [read_flag_reliability()].
#'
#' @param path Optional character scalar giving an alternative CSV file path.
#'   When `NULL` (default), reads the bundled package registry from
#'   `inst/extdata/imputation_methods.csv`.
#'
#' @return A tibble with columns `source`, `method_id`, `method_class`,
#'   `estimation_method`, `data_tier`, `is_observed`, `reliability_class`, and
#'   `notes`.
#'
#' @export
#'
#' @examples
#' read_imputation_methods()
read_imputation_methods <- function(path = NULL) {
  if (is.null(path)) {
    cached <- get0("imputation_methods", envir = .reg_cache, inherits = FALSE)
    if (!is.null(cached)) {
      return(cached)
    }
  }
  file_path <- .reg_resolve_path(path, "imputation_methods.csv")
  col_types <- c(
    source = "character",
    method_id = "character",
    method_class = "character",
    estimation_method = "character",
    data_tier = "character",
    is_observed = "logical",
    reliability_class = "character",
    notes = "character"
  )
  out <- .reg_read_csv(
    file_path = file_path,
    col_types = col_types,
    required_cols = names(col_types),
    na = c("", "NA")
  )
  if (is.null(path)) {
    assign("imputation_methods", out, envir = .reg_cache)
  }
  out
}

#' Read the WHEP imputation method catalogue
#'
#' @description
#' Reads `inst/extdata/imputation_catalogue.csv`, listing WHEP imputation
#' methods (such as `"ssm_proxy"`, `"ssm_peer"`, `"ssm_local"`, `"kalman_llt"`,
#' `"proxy_growth"`, `"donor_share"`, `"monotone_cubic"`, `"interp_log"`,
#' `"linear"`, `"carry_last"`, `"temporal_disagg"`, and `"leave_open"`) with
#' their method family, implementing function, implementation status, domain
#' applicability, supported gap regimes, required covariates, native
#' uncertainty support, and verified bibliographic references.
#'
#' @param path Optional character scalar giving an alternative CSV file path.
#'   When `NULL` (default), reads the bundled package catalogue from
#'   `inst/extdata/imputation_catalogue.csv`.
#' @param only_available Logical scalar; if `TRUE`, filters to rows with
#'   `implementation_status == "available"`. Default: `FALSE`.
#'
#' @return A tibble sorted by `default_priority` with columns `method_id`,
#'   `method_family`, `whep_function`, `implementation_status`, `domains`,
#'   `gap_regimes`, `required_covariates`, `native_uncertainty`,
#'   `preserves_nonnegativity`, `polity_aware`, `default_priority`, and
#'   `reference`.
#'
#' @export
#'
#' @examples
#' read_imputation_catalogue(only_available = TRUE)
read_imputation_catalogue <- function(path = NULL, only_available = FALSE) {
  if (!rlang::is_bool(only_available)) {
    cli::cli_abort("{.arg only_available} must be a single `TRUE` or `FALSE`.")
  }
  out <- if (is.null(path)) {
    get0("imputation_catalogue", envir = .reg_cache, inherits = FALSE)
  } else {
    NULL
  }
  if (is.null(out)) {
    file_path <- .reg_resolve_path(path, "imputation_catalogue.csv")
    col_types <- c(
      method_id = "character",
      method_family = "character",
      whep_function = "character",
      implementation_status = "character",
      domains = "character",
      gap_regimes = "character",
      required_covariates = "character",
      native_uncertainty = "logical",
      preserves_nonnegativity = "logical",
      polity_aware = "logical",
      default_priority = "integer",
      reference = "character"
    )
    out <- .reg_read_csv(
      file_path = file_path,
      col_types = col_types,
      required_cols = names(col_types),
      na = c("", "NA")
    )
    ord <- order(out$default_priority, out$method_id, na.last = TRUE)
    out <- out[ord, , drop = FALSE]
    if (is.null(path)) {
      assign("imputation_catalogue", out, envir = .reg_cache)
    }
  }
  if (only_available) {
    keep <- !is.na(out$implementation_status) &
      out$implementation_status == "available"
    out <- out[keep, , drop = FALSE]
  }
  out
}

#' Read the canonical flag-reliability prior registry
#'
#' @description
#' Reads `inst/extdata/flag_reliability.csv`, storing the log-scale observation
#' standard deviation priors (`obs_sd_log`) and tiers aligned with
#' [default_flag_reliability()], and computes exact inverse-variance weights
#' (`precision_weight = 1 / obs_sd_log^2`) for finite positive standard
#' deviations. Preserves the empty-string official FAOSTAT flag `""` rather
#' than coercing it to `NA`.
#'
#' @param path Optional character scalar giving an alternative CSV file path.
#'   When `NULL` (default), reads the bundled package registry from
#'   `inst/extdata/flag_reliability.csv`.
#'
#' @return A tibble with columns `flag`, `obs_sd_log`, `tier`, `basis`, and
#'   `precision_weight`.
#'
#' @export
#'
#' @examples
#' read_flag_reliability()
read_flag_reliability <- function(path = NULL) {
  if (is.null(path)) {
    cached <- get0("flag_reliability", envir = .reg_cache, inherits = FALSE)
    if (!is.null(cached)) {
      return(cached)
    }
  }
  file_path <- .reg_resolve_path(path, "flag_reliability.csv")
  col_types <- c(
    flag = "character",
    obs_sd_log = "double",
    tier = "character",
    basis = "character"
  )
  out <- .reg_read_csv(
    file_path = file_path,
    col_types = col_types,
    required_cols = names(col_types),
    na = "NA"
  )
  sd_val <- out$obs_sd_log
  out[["precision_weight"]] <- data.table::fifelse(
    is.finite(sd_val) & sd_val > 0,
    1 / (sd_val^2),
    NA_real_
  )
  if (is.null(path)) {
    assign("flag_reliability", out, envir = .reg_cache)
  }
  out
}

#' Read the documented structural-zero and not-applicable domain rules
#'
#' @description
#' Reads `inst/extdata/structural_zeros.csv`, containing curated,
#' polity-keyed (`polity_code`) structural-zero and element-inapplicable rules
#' (such as landlocked marine capture fisheries, sub-arctic tropical perennial
#' crop limits, and processed-oil seed inapplicability), each paired with its
#' explicit decision, rationale, provenance note, and verification status.
#'
#' @param path Optional character scalar giving an alternative CSV file path.
#'   When `NULL` (default), reads the bundled package registry from
#'   `inst/extdata/structural_zeros.csv`.
#' @param domain Optional character vector restricting rows to matching
#'   `domain` values (for example `"production"` or `"cbs"`). Default: `NULL`.
#' @param decision Optional character vector restricting rows to matching
#'   `decision` values (`"structural_zero"` and/or `"not_applicable"`).
#'   Default: `NULL`.
#'
#' @return A tibble with columns `rule_id`, `domain`, `polity_code`,
#'   `item_code_type`, `item_code`, `element`, `start_year`, `end_year`,
#'   `decision`, `rule_type`, `reason`, `evidence_source`, and
#'   `verification_status`.
#'
#' @export
#'
#' @examples
#' read_structural_zeros(domain = "production")
read_structural_zeros <- function(path = NULL, domain = NULL, decision = NULL) {
  if (!is.null(domain)) {
    if (
      !rlang::is_character(domain) ||
        length(domain) == 0L ||
        any(is.na(domain) | !nzchar(domain))
    ) {
      cli::cli_abort(
        "{.arg domain} must be `NULL` or a non-empty character vector."
      )
    }
  }
  if (!is.null(decision)) {
    if (!rlang::is_character(decision) || length(decision) == 0L) {
      cli::cli_abort(
        "{.arg decision} must be `NULL` or a non-empty character vector."
      )
    }
    decision <- unique(rlang::arg_match(
      decision,
      c("structural_zero", "not_applicable"),
      multiple = TRUE
    ))
  }

  out <- if (is.null(path)) {
    get0("structural_zeros", envir = .reg_cache, inherits = FALSE)
  } else {
    NULL
  }
  if (is.null(out)) {
    file_path <- .reg_resolve_path(path, "structural_zeros.csv")
    col_types <- c(
      rule_id = "character",
      domain = "character",
      polity_code = "character",
      item_code_type = "character",
      item_code = "character",
      element = "character",
      start_year = "integer",
      end_year = "integer",
      decision = "character",
      rule_type = "character",
      reason = "character",
      evidence_source = "character",
      verification_status = "character"
    )
    out <- .reg_read_csv(
      file_path = file_path,
      col_types = col_types,
      required_cols = names(col_types),
      na = c("", "NA")
    )
    if (is.null(path)) {
      assign("structural_zeros", out, envir = .reg_cache)
    }
  }
  if (!is.null(domain)) {
    out <- out[out$domain %in% domain, , drop = FALSE]
  }
  if (!is.null(decision)) {
    out <- out[out$decision %in% decision, , drop = FALSE]
  }
  out
}

#' Validate cross-registry integrity of the WHEP imputation registries
#'
#' @description
#' Checks schema, vocabulary, uniqueness, and cross-registry referential
#' integrity across `imputation_methods.csv`, `imputation_catalogue.csv`,
#' `flag_reliability.csv`, and `structural_zeros.csv`:
#' - Every label in `inst/extdata/source_flags.csv` appears in
#'   `imputation_methods.csv`.
#' - Every `reliability_class` in `imputation_methods.csv` matches a tier in
#'   `flag_reliability.csv`.
#' - Every row in `flag_reliability.csv` matches [default_flag_reliability()]
#'   with strictly increasing tier SD priors from `"official"` to `"qc_weak"`.
#' - Every `method_id` and `default_priority` in `imputation_catalogue.csv` is
#'   unique with valid method families and gap regimes.
#' - Every non-wildcard `polity_code` and `item_code` in `structural_zeros.csv`
#'   resolves against [polities], [items_prod_full], or [items_full] with valid
#'   year spans and non-empty provenance notes.
#'
#' @param methods Optional data frame overriding [read_imputation_methods()].
#' @param catalogue Optional data frame overriding
#'   [read_imputation_catalogue()].
#' @param reliability Optional data frame overriding [read_flag_reliability()].
#' @param structural_zeros Optional data frame overriding
#'   [read_structural_zeros()].
#' @param strict Logical scalar; if `TRUE` (default), aborts with condition
#'   class `"whep_registry_validation_error"` when any check fails. If `FALSE`,
#'   returns the full check report tibble without aborting.
#'
#' @return A tibble with one row per invariant check and columns `registry`,
#'   `check`, `status` (`"pass"` or `"fail"`), and `detail`.
#'
#' @export
#'
#' @examples
#' validate_imputation_registries()
validate_imputation_registries <- function(
  methods = NULL,
  catalogue = NULL,
  reliability = NULL,
  structural_zeros = NULL,
  strict = TRUE
) {
  if (!rlang::is_bool(strict)) {
    cli::cli_abort("{.arg strict} must be a single `TRUE` or `FALSE`.")
  }
  methods_tbl <- .reg_resolve_tbl(methods, "methods", read_imputation_methods)
  cat_tbl <- .reg_resolve_tbl(
    catalogue,
    "catalogue",
    read_imputation_catalogue
  )
  rel_tbl <- .reg_resolve_tbl(
    reliability,
    "reliability",
    read_flag_reliability
  )
  sz_tbl <- .reg_resolve_tbl(
    structural_zeros,
    "structural_zeros",
    read_structural_zeros
  )
  src_flags <- .reg_read_source_flags()

  checks <- list(
    .reg_chk_source_coverage(methods_tbl, src_flags),
    .reg_chk_methods_keys(methods_tbl),
    .reg_chk_methods_vocab(methods_tbl),
    .reg_chk_methods_rel_fk(methods_tbl, rel_tbl),
    .reg_chk_cat_keys(cat_tbl),
    .reg_chk_cat_vocab(cat_tbl),
    .reg_chk_rel_default(rel_tbl),
    .reg_chk_rel_monotonic(rel_tbl),
    .reg_chk_sz_unique(sz_tbl),
    .reg_chk_sz_refs(sz_tbl)
  )
  report <- tibble::new_tibble(
    list(
      registry = vapply(checks, `[[`, character(1L), "registry"),
      check = vapply(checks, `[[`, character(1L), "check"),
      status = vapply(checks, `[[`, character(1L), "status"),
      detail = vapply(checks, `[[`, character(1L), "detail")
    ),
    nrow = length(checks)
  )

  fails <- report[report$status == "fail", , drop = FALSE]
  if (strict && nrow(fails) > 0L) {
    bullets <- stats::setNames(
      paste0("[", fails$registry, "/", fails$check, "] ", fails$detail),
      rep("x", nrow(fails))
    )
    cli::cli_abort(
      c(
        "Imputation registry validation failed ({nrow(fails)} check{?s}).",
        bullets
      ),
      class = "whep_registry_validation_error"
    )
  }

  report
}

# Private helpers --------------------------------------------------------------

.reg_resolve_path <- function(path, filename) {
  if (is.null(path)) {
    found <- system.file("extdata", filename, package = "whep")
    if (!nzchar(found) || !file.exists(found)) {
      cli::cli_abort(
        "Bundled registry file {.file {filename}} not found in extdata."
      )
    }
    return(found)
  }
  if (!rlang::is_string(path) || !nzchar(path)) {
    cli::cli_abort("{.arg path} must be `NULL` or a non-empty file path.")
  }
  if (!file.exists(path)) {
    cli::cli_abort("Registry file {.file {path}} does not exist.")
  }
  path
}

.reg_parse_logical <- function(x) {
  if (length(x) == 0L) {
    return(logical(0L))
  }
  u <- toupper(x)
  out <- rep(NA, length(x))
  out[u == "TRUE" | u == "T" | u == "1"] <- TRUE
  out[u == "FALSE" | u == "F" | u == "0"] <- FALSE
  out
}

.reg_read_csv <- function(file_path, col_types, required_cols, na) {
  dt <- data.table::fread(
    file_path,
    colClasses = "character",
    na.strings = na,
    keepLeadingZeros = TRUE,
    showProgress = FALSE,
    encoding = "UTF-8"
  )
  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      c(
        "Registry file {.file {basename(file_path)}} is missing column{?s}.",
        "x" = "Missing: {.field {missing_cols}}."
      ),
      class = "whep_registry_schema_error"
    )
  }
  lst <- as.list(dt)
  for (nm in names(col_types)) {
    tp <- col_types[[nm]]
    if (tp == "integer") {
      lst[[nm]] <- suppressWarnings(as.integer(lst[[nm]]))
    } else if (tp == "double") {
      lst[[nm]] <- suppressWarnings(as.double(lst[[nm]]))
    } else if (tp == "logical") {
      lst[[nm]] <- .reg_parse_logical(lst[[nm]])
    } else if (tp == "character" && !is.character(lst[[nm]])) {
      lst[[nm]] <- as.character(lst[[nm]])
    }
  }
  tibble::new_tibble(lst, nrow = nrow(dt))
}

.reg_resolve_tbl <- function(tbl, arg_name, reader) {
  if (is.null(tbl)) {
    return(reader())
  }
  if (!is.data.frame(tbl)) {
    cli::cli_abort("{.arg {arg_name}} must be `NULL` or a data frame.")
  }
  if (data.table::is.data.table(tbl)) {
    return(tibble::new_tibble(
      as.list(data.table::copy(tbl)),
      nrow = nrow(tbl)
    ))
  }
  tibble::as_tibble(tbl)
}

.reg_read_source_flags <- function() {
  cached <- get0("source_flags", envir = .reg_cache, inherits = FALSE)
  if (!is.null(cached)) {
    return(cached)
  }
  path <- .reg_resolve_path(NULL, "source_flags.csv")
  col_types <- c(
    source = "character",
    description = "character",
    reference = "character"
  )
  out <- .reg_read_csv(
    file_path = path,
    col_types = col_types,
    required_cols = names(col_types),
    na = c("", "NA")
  )
  assign("source_flags", out, envir = .reg_cache)
  out
}

.reg_check_row <- function(registry, check, ok, detail) {
  list(
    registry = registry,
    check = check,
    status = if (isTRUE(ok)) "pass" else "fail",
    detail = detail
  )
}

.reg_chk_source_coverage <- function(methods_tbl, src_flags) {
  if (!rlang::has_name(methods_tbl, "source")) {
    return(.reg_check_row(
      "imputation_methods",
      "source_flags_coverage",
      FALSE,
      "Column `source` is missing from imputation_methods."
    ))
  }
  missing_src <- setdiff(src_flags$source, methods_tbl$source)
  if (length(missing_src) > 0L) {
    return(.reg_check_row(
      "imputation_methods",
      "source_flags_coverage",
      FALSE,
      paste0(
        length(missing_src),
        " source_flags.csv label(s) unmapped: ",
        paste(missing_src, collapse = ", ")
      )
    ))
  }
  .reg_check_row(
    "imputation_methods",
    "source_flags_coverage",
    TRUE,
    paste0("All ", nrow(src_flags), " source_flags.csv labels are mapped.")
  )
}

.reg_chk_methods_keys <- function(methods_tbl) {
  req <- c(
    "source",
    "method_id",
    "method_class",
    "estimation_method",
    "data_tier",
    "is_observed",
    "reliability_class",
    "notes"
  )
  miss <- setdiff(req, names(methods_tbl))
  if (length(miss) > 0L) {
    return(.reg_check_row(
      "imputation_methods",
      "methods_unique_keys",
      FALSE,
      paste("Missing columns:", paste(miss, collapse = ", "))
    ))
  }
  src <- methods_tbl$source
  bad_src <- is.na(src) | !nzchar(src)
  dups <- unique(src[duplicated(src)])
  if (any(bad_src) || length(dups) > 0L) {
    return(.reg_check_row(
      "imputation_methods",
      "methods_unique_keys",
      FALSE,
      paste0(
        "Found ",
        sum(bad_src),
        " missing/empty and ",
        length(dups),
        " duplicate source keys."
      )
    ))
  }
  .reg_check_row(
    "imputation_methods",
    "methods_unique_keys",
    TRUE,
    paste0(nrow(methods_tbl), " unique non-empty source keys.")
  )
}

.reg_chk_methods_vocab <- function(methods_tbl) {
  req <- c("method_class", "estimation_method", "data_tier", "is_observed")
  if (!all(req %in% names(methods_tbl))) {
    return(.reg_check_row(
      "imputation_methods",
      "methods_vocab_consistency",
      FALSE,
      "Required vocabulary columns are missing."
    ))
  }
  valid_class <- c(
    "observed",
    "derived",
    "spliced",
    "interpolated",
    "proxy",
    "ratio"
  )
  valid_est <- c(
    "observed",
    "derived",
    "spliced",
    "interpolated",
    "carried",
    "proxy_backcast",
    "ratio_imputed",
    "balance_residual"
  )
  valid_tier <- c("Observed", "Imputed")

  bad_cls <- setdiff(unique(methods_tbl$method_class), valid_class)
  bad_est <- setdiff(unique(methods_tbl$estimation_method), valid_est)
  bad_tier <- setdiff(unique(methods_tbl$data_tier), valid_tier)
  obs_lgl <- methods_tbl$is_observed
  tier_is_obs <- methods_tbl$data_tier == "Observed"
  bad_obs <- !is.logical(obs_lgl) ||
    anyNA(obs_lgl) ||
    anyNA(tier_is_obs) ||
    any(obs_lgl != tier_is_obs)

  probs <- character(0)
  if (length(bad_cls) > 0L) {
    probs <- c(probs, paste("invalid method_class:", toString(bad_cls)))
  }
  if (length(bad_est) > 0L) {
    probs <- c(probs, paste("invalid estimation_method:", toString(bad_est)))
  }
  if (length(bad_tier) > 0L) {
    probs <- c(probs, paste("invalid data_tier:", toString(bad_tier)))
  }
  if (bad_obs) {
    probs <- c(probs, "is_observed disagrees with data_tier == 'Observed'")
  }
  if (length(probs) > 0L) {
    return(.reg_check_row(
      "imputation_methods",
      "methods_vocab_consistency",
      FALSE,
      paste(probs, collapse = "; ")
    ))
  }
  .reg_check_row(
    "imputation_methods",
    "methods_vocab_consistency",
    TRUE,
    "All method_class, estimation_method, data_tier, and is_observed valid."
  )
}

.reg_chk_methods_rel_fk <- function(methods_tbl, rel_tbl) {
  if (
    !rlang::has_name(methods_tbl, "reliability_class") ||
      !rlang::has_name(rel_tbl, "tier")
  ) {
    return(.reg_check_row(
      "imputation_methods",
      "methods_reliability_fk",
      FALSE,
      "Missing reliability_class or tier column for foreign-key check."
    ))
  }
  valid_tiers <- setdiff(unique(rel_tbl$tier), c(NA_character_, "missing"))
  bad <- setdiff(unique(methods_tbl$reliability_class), valid_tiers)
  if (length(bad) > 0L) {
    return(.reg_check_row(
      "imputation_methods",
      "methods_reliability_fk",
      FALSE,
      paste("Unrecognised reliability_class:", toString(bad))
    ))
  }
  .reg_check_row(
    "imputation_methods",
    "methods_reliability_fk",
    TRUE,
    "All reliability_class values match flag_reliability tiers."
  )
}

.reg_chk_cat_keys <- function(cat_tbl) {
  req <- c(
    "method_id",
    "method_family",
    "whep_function",
    "implementation_status",
    "domains",
    "gap_regimes",
    "required_covariates",
    "native_uncertainty",
    "preserves_nonnegativity",
    "polity_aware",
    "default_priority",
    "reference"
  )
  miss <- setdiff(req, names(cat_tbl))
  if (length(miss) > 0L) {
    return(.reg_check_row(
      "imputation_catalogue",
      "catalogue_unique_keys",
      FALSE,
      paste("Missing columns:", toString(miss))
    ))
  }
  ids <- cat_tbl$method_id
  prio <- cat_tbl$default_priority
  bad_id <- any(is.na(ids) | !nzchar(ids)) || anyDuplicated(ids) > 0L
  bad_prio <- !is.numeric(prio) ||
    any(!is.finite(prio) | prio < 1 | prio != floor(prio)) ||
    anyDuplicated(prio) > 0L
  if (bad_id || bad_prio) {
    return(.reg_check_row(
      "imputation_catalogue",
      "catalogue_unique_keys",
      FALSE,
      "Duplicate or invalid method_id or default_priority values."
    ))
  }
  .reg_check_row(
    "imputation_catalogue",
    "catalogue_unique_keys",
    TRUE,
    paste0(nrow(cat_tbl), " unique catalogued methods with unique priorities.")
  )
}

.reg_chk_cat_vocab <- function(cat_tbl) {
  req <- c(
    "method_family",
    "implementation_status",
    "gap_regimes",
    "native_uncertainty",
    "preserves_nonnegativity",
    "polity_aware",
    "reference"
  )
  if (!all(req %in% names(cat_tbl))) {
    return(.reg_check_row(
      "imputation_catalogue",
      "catalogue_vocab_valid",
      FALSE,
      "Required vocabulary columns are missing."
    ))
  }
  valid_fam <- c(
    "interpolation",
    "state_space",
    "proxy",
    "donor",
    "disaggregation",
    "baseline"
  )
  valid_st <- c("available", "planned")
  valid_reg <- c("interior", "backward", "forward", "unanchored")

  bad_fam <- setdiff(unique(cat_tbl$method_family), valid_fam)
  bad_st <- setdiff(unique(cat_tbl$implementation_status), valid_st)
  reg_tokens <- unlist(
    strsplit(as.character(cat_tbl$gap_regimes), ";", fixed = TRUE),
    use.names = FALSE
  )
  bad_reg <- setdiff(unique(reg_tokens), valid_reg)
  bad_lgl <- anyNA(cat_tbl$native_uncertainty) ||
    anyNA(cat_tbl$preserves_nonnegativity) ||
    anyNA(cat_tbl$polity_aware)
  bad_ref <- any(is.na(cat_tbl$reference) | !nzchar(cat_tbl$reference))

  probs <- character(0)
  if (length(bad_fam) > 0L) {
    probs <- c(probs, paste("invalid method_family:", toString(bad_fam)))
  }
  if (length(bad_st) > 0L) {
    probs <- c(probs, paste("invalid implementation_status:", toString(bad_st)))
  }
  if (length(bad_reg) > 0L) {
    probs <- c(probs, paste("invalid gap_regimes:", toString(bad_reg)))
  }
  if (bad_lgl) {
    probs <- c(probs, "missing logical capability flags")
  }
  if (bad_ref) {
    probs <- c(probs, "missing or empty reference field")
  }
  if (length(probs) > 0L) {
    return(.reg_check_row(
      "imputation_catalogue",
      "catalogue_vocab_valid",
      FALSE,
      paste(probs, collapse = "; ")
    ))
  }
  .reg_check_row(
    "imputation_catalogue",
    "catalogue_vocab_valid",
    TRUE,
    "All catalogue families, statuses, gap regimes, and references valid."
  )
}

.reg_chk_rel_default <- function(rel_tbl) {
  req <- c("flag", "obs_sd_log", "tier", "basis")
  miss <- setdiff(req, names(rel_tbl))
  if (length(miss) > 0L) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_matches_default",
      FALSE,
      paste("Missing columns:", toString(miss))
    ))
  }
  ref <- default_flag_reliability()
  if (anyNA(rel_tbl$flag) || anyDuplicated(rel_tbl$flag) > 0L) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_matches_default",
      FALSE,
      "flag_reliability contains NA or duplicate flag entries."
    ))
  }
  miss_flags <- setdiff(ref$flag, rel_tbl$flag)
  extra_flags <- setdiff(rel_tbl$flag, ref$flag)
  if (length(miss_flags) > 0L || length(extra_flags) > 0L) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_matches_default",
      FALSE,
      paste0(
        "Flag set differs from default_flag_reliability() (missing=",
        length(miss_flags),
        ", extra=",
        length(extra_flags),
        ")."
      )
    ))
  }
  idx <- match(ref$flag, rel_tbl$flag)
  aligned <- rel_tbl[idx, req, drop = FALSE]
  sd_ok <- isTRUE(all.equal(aligned$obs_sd_log, ref$obs_sd_log, tol = 1e-12))
  tier_ok <- identical(aligned$tier, ref$tier)
  basis_ok <- identical(aligned$basis, ref$basis)
  if (!sd_ok || !tier_ok || !basis_ok) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_matches_default",
      FALSE,
      "Values in flag_reliability.csv diverge from default_flag_reliability()."
    ))
  }
  .reg_check_row(
    "flag_reliability",
    "reliability_matches_default",
    TRUE,
    paste0(
      "All ",
      nrow(ref),
      " rows match default_flag_reliability() identically."
    )
  )
}

.reg_chk_rel_monotonic <- function(rel_tbl) {
  if (!all(c("obs_sd_log", "tier") %in% names(rel_tbl))) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_sd_monotonic",
      FALSE,
      "Missing obs_sd_log or tier column."
    ))
  }
  is_miss <- !is.na(rel_tbl$tier) & rel_tbl$tier == "missing"
  non_miss_sd <- rel_tbl$obs_sd_log[!is_miss]
  miss_sd <- rel_tbl$obs_sd_log[is_miss]
  if (
    any(!is.finite(non_miss_sd) | non_miss_sd <= 0) ||
      any(!is.na(miss_sd))
  ) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_sd_monotonic",
      FALSE,
      paste0(
        "Non-missing tiers need positive finite obs_sd_log; ",
        "missing must be NA."
      )
    ))
  }
  tier_order <- c("official", "unofficial", "estimated", "imputed", "qc_weak")
  tier_means <- vapply(
    tier_order,
    function(tr) {
      vals <- rel_tbl$obs_sd_log[!is_miss & rel_tbl$tier == tr]
      if (length(vals) == 0L) NA_real_ else mean(vals)
    },
    numeric(1L)
  )
  if (anyNA(tier_means) || any(diff(tier_means) <= 0)) {
    return(.reg_check_row(
      "flag_reliability",
      "reliability_sd_monotonic",
      FALSE,
      "Mean obs_sd_log must strictly increase from official to qc_weak."
    ))
  }
  if (rlang::has_name(rel_tbl, "precision_weight")) {
    expected_w <- ifelse(
      is.finite(rel_tbl$obs_sd_log) & rel_tbl$obs_sd_log > 0,
      1 / (rel_tbl$obs_sd_log^2),
      NA_real_
    )
    if (!isTRUE(all.equal(rel_tbl$precision_weight, expected_w, tol = 1e-10))) {
      return(.reg_check_row(
        "flag_reliability",
        "reliability_sd_monotonic",
        FALSE,
        "precision_weight does not equal 1 / obs_sd_log^2."
      ))
    }
  }
  .reg_check_row(
    "flag_reliability",
    "reliability_sd_monotonic",
    TRUE,
    "Tier SD priors strictly increase and precision weights are exact."
  )
}

.reg_chk_sz_unique <- function(sz_tbl) {
  req <- c(
    "rule_id",
    "domain",
    "polity_code",
    "item_code_type",
    "item_code",
    "element",
    "start_year",
    "end_year",
    "decision",
    "rule_type",
    "reason",
    "evidence_source",
    "verification_status"
  )
  miss <- setdiff(req, names(sz_tbl))
  if (length(miss) > 0L) {
    return(.reg_check_row(
      "structural_zeros",
      "structural_zeros_unique",
      FALSE,
      paste("Missing columns:", toString(miss))
    ))
  }
  bad_id <- any(is.na(sz_tbl$rule_id) | !nzchar(sz_tbl$rule_id)) ||
    anyDuplicated(sz_tbl$rule_id) > 0L
  comp_key <- paste(
    sz_tbl$polity_code,
    sz_tbl$item_code_type,
    sz_tbl$item_code,
    sz_tbl$element,
    sz_tbl$start_year,
    sz_tbl$end_year,
    sep = "\x1f"
  )
  bad_key <- anyDuplicated(comp_key) > 0L
  bad_yr <- any(
    !is.finite(sz_tbl$start_year) |
      !is.finite(sz_tbl$end_year) |
      sz_tbl$start_year > sz_tbl$end_year
  )
  bad_dec <- any(!sz_tbl$decision %in% c("structural_zero", "not_applicable"))
  bad_ver <- any(
    !sz_tbl$verification_status %in% c("seed_rule", "verified_source")
  )
  bad_txt <- any(is.na(sz_tbl$reason) | !nzchar(sz_tbl$reason)) ||
    any(is.na(sz_tbl$evidence_source) | !nzchar(sz_tbl$evidence_source))

  probs <- character(0)
  if (bad_id) {
    probs <- c(probs, "missing or duplicate rule_id")
  }
  if (bad_key) {
    probs <- c(probs, "duplicate polity-item-element-year rule key")
  }
  if (bad_yr) {
    probs <- c(probs, "invalid start_year / end_year span")
  }
  if (bad_dec) {
    probs <- c(probs, "invalid decision value")
  }
  if (bad_ver) {
    probs <- c(probs, "invalid verification_status value")
  }
  if (bad_txt) {
    probs <- c(probs, "empty reason or evidence_source")
  }
  if (length(probs) > 0L) {
    return(.reg_check_row(
      "structural_zeros",
      "structural_zeros_unique",
      FALSE,
      paste(probs, collapse = "; ")
    ))
  }
  .reg_check_row(
    "structural_zeros",
    "structural_zeros_unique",
    TRUE,
    paste0(nrow(sz_tbl), " unique documented structural-zero rules.")
  )
}

.reg_chk_sz_refs <- function(sz_tbl) {
  req <- c("polity_code", "item_code_type", "item_code")
  if (!all(req %in% names(sz_tbl))) {
    return(.reg_check_row(
      "structural_zeros",
      "structural_zeros_refs",
      FALSE,
      "Missing reference key columns."
    ))
  }
  valid_types <- c("item_prod_code", "item_cbs_code")
  bad_types <- setdiff(unique(sz_tbl$item_code_type), valid_types)

  pols <- setdiff(unique(sz_tbl$polity_code), "*")
  known_pols <- get0("known_pols", envir = .reg_cache, inherits = FALSE)
  if (is.null(known_pols)) {
    known_pols <- as.character(whep::polities$polity_code)
    assign("known_pols", known_pols, envir = .reg_cache)
  }
  bad_pols <- setdiff(pols, known_pols)

  known_prod <- get0("known_prod", envir = .reg_cache, inherits = FALSE)
  if (is.null(known_prod)) {
    known_prod <- as.character(whep::items_prod_full$item_prod_code)
    assign("known_prod", known_prod, envir = .reg_cache)
  }
  known_cbs <- get0("known_cbs", envir = .reg_cache, inherits = FALSE)
  if (is.null(known_cbs)) {
    known_cbs <- as.character(whep::items_full$item_cbs_code)
    assign("known_cbs", known_cbs, envir = .reg_cache)
  }

  prod_rows <- sz_tbl$item_code_type == "item_prod_code"
  cbs_rows <- sz_tbl$item_code_type == "item_cbs_code"
  bad_prod <- setdiff(
    unique(as.character(sz_tbl$item_code[prod_rows])),
    known_prod
  )
  bad_cbs <- setdiff(
    unique(as.character(sz_tbl$item_code[cbs_rows])),
    known_cbs
  )

  probs <- character(0)
  if (length(bad_types) > 0L) {
    probs <- c(probs, paste("invalid item_code_type:", toString(bad_types)))
  }
  if (length(bad_pols) > 0L) {
    probs <- c(probs, paste("unknown polity_code:", toString(bad_pols)))
  }
  if (length(bad_prod) > 0L) {
    probs <- c(probs, paste("unknown item_prod_code:", toString(bad_prod)))
  }
  if (length(bad_cbs) > 0L) {
    probs <- c(probs, paste("unknown item_cbs_code:", toString(bad_cbs)))
  }
  if (length(probs) > 0L) {
    return(.reg_check_row(
      "structural_zeros",
      "structural_zeros_refs",
      FALSE,
      paste(probs, collapse = "; ")
    ))
  }
  .reg_check_row(
    "structural_zeros",
    "structural_zeros_refs",
    TRUE,
    "All polity_code and item_code references resolve against WHEP tables."
  )
}

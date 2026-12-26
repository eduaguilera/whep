#' Default irrigated-to-rainfed crop ratio table
#'
#' @description
#' Returns the legacy 15-class CFT table of irrigated-to-rainfed yield ratios
#' (`yield_ratio`) and nitrogen application rate ratios (`n_rate_ratio`) used
#' by the spatialization pipeline (`inst/scripts/prepare_spatialize_all.R` and
#' `inst/scripts/run_spatialize.R`).
#'
#' Values are ported verbatim from the two spatialization scripts and kept
#' unchanged pending expert review under `whep#1917`. Literature sources cited
#' by those scripts: Siebert & \enc{Döll}{Doll} (2010), Mueller et al. (2012),
#' Lassaletta et al. (2014), AQUASTAT yield tables, and Zhang et al. (2015).
#'
#' @return A 15-row [tibble::tibble()] with columns `cft_name` (character),
#'   `yield_ratio` (double), and `n_rate_ratio` (double).
#'
#' @export
#'
#' @examples
#' default_irrig_rf_ratios()
default_irrig_rf_ratios <- function() {
  tibble::tribble(
    ~cft_name,              ~yield_ratio, ~n_rate_ratio,
    "temperate_cereals",    1.3,          1.3,
    "rice",                 1.6,          1.4,
    "maize",                1.5,          1.4,
    "tropical_cereals",     1.3,          1.3,
    "pulses",               1.3,          1.2,
    "oil_crops_soybean",    1.3,          1.2,
    "oil_crops_groundnut",  1.3,          1.3,
    "oil_crops_sunflower",  1.3,          1.3,
    "oil_crops_rapeseed",   1.3,          1.3,
    "oil_crops_other",      1.3,          1.3,
    "sugarcane",            1.2,          1.3,
    "temperate_roots",      1.3,          1.3,
    "tropical_roots",       1.2,          1.2,
    "others_annual",        1.3,          1.3,
    "others_perennial",     1.2,          1.2
  )
}

#' Map irrigated-to-rainfed CFT ratios onto crop items
#'
#' @description
#' Resolves CFT-level irrigated-to-rainfed yield and nitrogen-rate ratios onto
#' `item_prod_code` rows from [cft_mapping]. Two explicit mapping policies are
#' supported (`whep#1917`):
#'
#' - `"legacy"` (default): inner-joins `cft_mapping$cft_name` against
#'   `irrig_rf_ratios$cft_name`. Items whose granular `cft_name` is absent from
#'   `irrig_rf_ratios` are dropped, matching the pre-existing spatialization
#'   scripts bit-for-bit (54 of 159 crops matched and 105 dropped under
#'   [cft_mapping] and [default_irrig_rf_ratios()]).
#' - `"cft_lpjml"`: validates `cft_lpjml` against the 13 canonical LPJmL CFT
#'   classes, resolves direct `cft_name` matches first, then `cft_lpjml` parent
#'   matches, and splits `cft_lpjml == "others"` via `luh2_type`
#'   (`"c3ann"`, `"c4ann"`, `"c3nfx"` to `"others_annual"`; `"c3per"` to
#'   `"others_perennial"`) when `irrig_rf_ratios` uses the annual/perennial
#'   split instead of a single `"others"` row. Aborts with class
#'   `whep_irrig_rf_unmapped_cft` if any item cannot be mapped.
#'
#' @param cft_mapping Data frame mapping FAOSTAT `item_prod_code` to `cft_name`
#'   (and `cft_lpjml` plus `luh2_type` when `method = "cft_lpjml"`). Defaults
#'   to [cft_mapping].
#' @param irrig_rf_ratios Data frame with columns `cft_name`, `yield_ratio`,
#'   and `n_rate_ratio`. Defaults to [default_irrig_rf_ratios()].
#' @param method Character scalar selecting the mapping policy: `"legacy"`
#'   (default) or `"cft_lpjml"`.
#'
#' @return A [tibble::tibble()] with columns `item_prod_code`, `cft_name`,
#'   `ratio_cft`, `yield_ratio`, `n_rate_ratio`, and `method_irrig_rf_map`.
#'
#' @export
#'
#' @examples
#' legacy_ratios <- map_irrig_rf_ratios(method = "legacy")
#' nrow(legacy_ratios)
#'
#' full_ratios <- map_irrig_rf_ratios(method = "cft_lpjml")
#' nrow(full_ratios)
map_irrig_rf_ratios <- function(
  cft_mapping = whep::cft_mapping,
  irrig_rf_ratios = default_irrig_rf_ratios(),
  method = c("legacy", "cft_lpjml")
) {
  method <- rlang::arg_match(method)
  .validate_irrig_rf_inputs(cft_mapping, irrig_rf_ratios, method)
  resolved <- .resolve_irrig_rf_rows(cft_mapping, irrig_rf_ratios, method)

  if (identical(method, "cft_lpjml") && any(!resolved$matched)) {
    .abort_unmapped_irrig_rf(resolved[!resolved$matched, , drop = FALSE])
  }

  keep <- resolved$matched
  out <- tibble::tibble(
    item_prod_code = resolved$item_prod_code[keep],
    cft_name = resolved$cft_name[keep],
    ratio_cft = resolved$ratio_cft[keep],
    yield_ratio = resolved$yield_ratio[keep],
    n_rate_ratio = resolved$n_rate_ratio[keep],
    method_irrig_rf_map = resolved$method_irrig_rf_map[keep]
  )
  whep_carry_access(out, cft_mapping, irrig_rf_ratios)
}

#' Diagnose irrigated-to-rainfed ratio coverage across crop items
#'
#' @description
#' Non-mutating diagnostic reporting how every row of `cft_mapping` resolves
#' against `irrig_rf_ratios` under a given mapping `method`, without dropping
#' unmapped items or aborting on missing matches. Use this to quantify the
#' granular crop items dropped under `"legacy"` versus recovered under
#' `"cft_lpjml"` (`whep#1917`).
#'
#' @inheritParams map_irrig_rf_ratios
#'
#' @return A [tibble::tibble()] with one row per row of `cft_mapping` and
#'   columns `item_prod_code`, `item_prod_name`, `cft_name`, `cft_lpjml`,
#'   `luh2_type`, `matched`, `match_source`, `ratio_cft`, `yield_ratio`,
#'   `n_rate_ratio`, `unmapped_reason`, and `method_irrig_rf_map`. Carries a
#'   `summary` attribute (`attr(x, "summary")`) listing item counts, CFT class
#'   counts, and the sorted dropped CFT names, item codes, and item names.
#'
#' @export
#'
#' @examples
#' diag <- diagnose_irrig_rf_coverage(method = "legacy")
#' attr(diag, "summary")[c("n_items", "n_matched", "n_dropped")]
diagnose_irrig_rf_coverage <- function(
  cft_mapping = whep::cft_mapping,
  irrig_rf_ratios = default_irrig_rf_ratios(),
  method = c("legacy", "cft_lpjml")
) {
  method <- rlang::arg_match(method)
  .validate_irrig_rf_inputs(cft_mapping, irrig_rf_ratios, method)
  resolved <- .resolve_irrig_rf_rows(cft_mapping, irrig_rf_ratios, method)
  attr(resolved, "summary") <- .irrig_rf_diag_summary(resolved, method)
  whep_carry_access(resolved, cft_mapping, irrig_rf_ratios)
}

.lpjml_cft_classes <- function() {
  c(
    "temperate_cereals",
    "rice",
    "maize",
    "tropical_cereals",
    "pulses",
    "temperate_roots",
    "tropical_roots",
    "oil_crops_sunflower",
    "oil_crops_soybean",
    "oil_crops_groundnut",
    "oil_crops_rapeseed",
    "sugarcane",
    "others"
  )
}

.resolve_irrig_rf_map <- function(method = NULL) {
  if (is.null(method)) {
    opt <- getOption("whep.irrig_rf_map")
    if (!is.null(opt)) {
      method <- opt
    } else {
      env_val <- Sys.getenv("WHEP_IRRIG_RF_MAP", unset = "")
      method <- if (nzchar(env_val)) env_val else "legacy"
    }
  }
  if (!rlang::is_string(method)) {
    cli::cli_abort(
      "{.arg method} must be a single string: {.val legacy} or \\
       {.val cft_lpjml}."
    )
  }
  rlang::arg_match(method, values = c("legacy", "cft_lpjml"))
}

.validate_irrig_rf_inputs <- function(cft_mapping, irrig_rf_ratios, method) {
  if (!is.data.frame(cft_mapping)) {
    cli::cli_abort(
      "{.arg cft_mapping} must be a data frame.",
      class = "whep_irrig_rf_schema"
    )
  }
  if (anyDuplicated(names(cft_mapping)) > 0L) {
    cli::cli_abort(
      "{.arg cft_mapping} must not have duplicate column names.",
      class = "whep_irrig_rf_schema"
    )
  }
  req <- c("item_prod_code", "cft_name")
  if (identical(method, "cft_lpjml")) {
    req <- c(req, "cft_lpjml")
  }
  missing <- setdiff(req, names(cft_mapping))
  if (length(missing) > 0L) {
    cli::cli_abort(
      paste0(
        "{cli::qty(length(missing))}{.arg cft_mapping} is missing ",
        "required column{?s}: {.field {missing}}."
      ),
      class = "whep_irrig_rf_schema"
    )
  }
  codes <- cft_mapping[["item_prod_code"]]
  if (
    !is.numeric(codes) ||
      !is.null(dim(codes)) ||
      anyNA(codes) ||
      any(!is.finite(codes)) ||
      any(codes != floor(codes)) ||
      any(abs(codes) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.field item_prod_code} in {.arg cft_mapping} must be non-NA integers.",
      class = "whep_irrig_rf_schema"
    )
  }
  chr_cols <- intersect(
    c("cft_name", "item_prod_name", "cft_lpjml", "luh2_type"),
    names(cft_mapping)
  )
  for (col in chr_cols) {
    .assert_irrig_rf_chr_col(cft_mapping, col, "cft_mapping")
  }
  .assert_unique_cft_mapping(cft_mapping)
  .validate_irrig_rf_table(irrig_rf_ratios)
  invisible(TRUE)
}

.assert_irrig_rf_chr_col <- function(df, col, arg) {
  vals <- df[[col]]
  ok <- is.null(dim(vals)) &&
    (is.character(vals) ||
      is.factor(vals) ||
      (is.logical(vals) && all(is.na(vals))))
  if (!ok) {
    cli::cli_abort(
      "{.field {col}} in {.arg {arg}} must be a character column.",
      class = "whep_irrig_rf_schema"
    )
  }
  invisible(TRUE)
}

.validate_irrig_rf_table <- function(irrig_rf_ratios) {
  if (!is.data.frame(irrig_rf_ratios)) {
    cli::cli_abort(
      "{.arg irrig_rf_ratios} must be a data frame.",
      class = "whep_irrig_rf_schema"
    )
  }
  if (anyDuplicated(names(irrig_rf_ratios)) > 0L) {
    cli::cli_abort(
      "{.arg irrig_rf_ratios} must not have duplicate column names.",
      class = "whep_irrig_rf_schema"
    )
  }
  req <- c("cft_name", "yield_ratio", "n_rate_ratio")
  missing <- setdiff(req, names(irrig_rf_ratios))
  if (length(missing) > 0L) {
    cli::cli_abort(
      paste0(
        "{cli::qty(length(missing))}{.arg irrig_rf_ratios} is missing ",
        "required column{?s}: {.field {missing}}."
      ),
      class = "whep_irrig_rf_schema"
    )
  }
  keys <- irrig_rf_ratios[["cft_name"]]
  if (
    !is.character(keys) ||
      !is.null(dim(keys)) ||
      anyNA(keys) ||
      any(!nzchar(trimws(keys))) ||
      any(trimws(keys) != keys)
  ) {
    cli::cli_abort(
      "{.field cft_name} in {.arg irrig_rf_ratios} must be trimmed \\
       non-empty strings.",
      class = "whep_irrig_rf_schema"
    )
  }
  dupes <- unique(keys[duplicated(keys)])
  if (length(dupes) > 0L) {
    cli::cli_abort(
      paste0(
        "{cli::qty(length(dupes))}{.arg irrig_rf_ratios} has duplicate ",
        "{.field cft_name} key{?s}: {.val {dupes}}."
      ),
      class = "whep_irrig_rf_schema"
    )
  }
  .assert_positive_ratio(irrig_rf_ratios, "yield_ratio")
  .assert_positive_ratio(irrig_rf_ratios, "n_rate_ratio")
  invisible(TRUE)
}

.assert_positive_ratio <- function(df, col) {
  vals <- df[[col]]
  if (
    !is.numeric(vals) ||
      !is.null(dim(vals)) ||
      anyNA(vals) ||
      any(!is.finite(vals) | vals <= 0)
  ) {
    cli::cli_abort(
      "{.field {col}} in {.arg irrig_rf_ratios} must be positive finite \\
       numbers.",
      class = "whep_irrig_rf_schema"
    )
  }
  invisible(TRUE)
}

.resolve_irrig_rf_rows <- function(cft_mapping, irrig_rf_ratios, method) {
  n <- nrow(cft_mapping)
  item_code <- as.integer(cft_mapping$item_prod_code)
  item_name <- if (rlang::has_name(cft_mapping, "item_prod_name")) {
    as.character(cft_mapping$item_prod_name)
  } else {
    rep(NA_character_, n)
  }
  cft_name <- as.character(cft_mapping$cft_name)
  cft_lpjml <- if (rlang::has_name(cft_mapping, "cft_lpjml")) {
    as.character(cft_mapping$cft_lpjml)
  } else {
    rep(NA_character_, n)
  }
  has_luh2 <- rlang::has_name(cft_mapping, "luh2_type")
  luh2_type <- if (has_luh2) {
    as.character(cft_mapping$luh2_type)
  } else {
    rep(NA_character_, n)
  }

  ratio_keys <- as.character(irrig_rf_ratios$cft_name)
  if (n == 0L) {
    res <- list(
      ratio_cft = character(0L),
      match_source = character(0L),
      unmapped_reason = character(0L)
    )
  } else if (identical(method, "legacy")) {
    direct <- !is.na(cft_name) & cft_name %in% ratio_keys
    res <- list(
      ratio_cft = dplyr::if_else(direct, cft_name, NA_character_),
      match_source = dplyr::if_else(direct, "direct_cft_name", "unmapped"),
      unmapped_reason = dplyr::if_else(
        direct,
        NA_character_,
        "unmatched_cft_name"
      )
    )
  } else {
    res <- .resolve_cft_lpjml_keys(
      cft_name = cft_name,
      cft_lpjml = cft_lpjml,
      luh2_type = luh2_type,
      has_luh2 = has_luh2,
      ratio_keys = ratio_keys
    )
  }

  idx <- match(res$ratio_cft, ratio_keys)
  tibble::tibble(
    item_prod_code = item_code,
    item_prod_name = item_name,
    cft_name = cft_name,
    cft_lpjml = cft_lpjml,
    luh2_type = luh2_type,
    matched = !is.na(res$ratio_cft),
    match_source = res$match_source,
    ratio_cft = res$ratio_cft,
    yield_ratio = as.double(irrig_rf_ratios$yield_ratio[idx]),
    n_rate_ratio = as.double(irrig_rf_ratios$n_rate_ratio[idx]),
    unmapped_reason = res$unmapped_reason,
    method_irrig_rf_map = rep(method, n)
  )
}

.resolve_cft_lpjml_keys <- function(
  cft_name,
  cft_lpjml,
  luh2_type,
  has_luh2,
  ratio_keys
) {
  n <- length(cft_name)
  ratio_cft <- rep(NA_character_, n)
  match_source <- rep("unmapped", n)
  unmapped_reason <- rep(NA_character_, n)

  valid_lpjml <- !is.na(cft_lpjml) & cft_lpjml %in% .lpjml_cft_classes()
  unmapped_reason[!valid_lpjml] <- "unknown_cft_lpjml"

  direct <- valid_lpjml & !is.na(cft_name) & cft_name %in% ratio_keys
  ratio_cft[direct] <- cft_name[direct]
  match_source[direct] <- "direct_cft_name"

  rem <- valid_lpjml & is.na(ratio_cft)
  by_lpjml <- rem & cft_lpjml %in% ratio_keys
  ratio_cft[by_lpjml] <- cft_lpjml[by_lpjml]
  match_source[by_lpjml] <- "cft_lpjml"

  rem <- valid_lpjml & is.na(ratio_cft)
  is_others <- rem & !is.na(cft_lpjml) & cft_lpjml == "others"
  if (any(is_others)) {
    if (!has_luh2) {
      unmapped_reason[is_others] <- "missing_luh2_type"
    } else {
      annual_types <- c("c3ann", "c4ann", "c3nfx")
      cand <- rep(NA_character_, n)
      cand[is_others & luh2_type %in% annual_types] <- "others_annual"
      cand[
        is_others & !is.na(luh2_type) & luh2_type == "c3per"
      ] <- "others_perennial"
      unmapped_reason[is_others & is.na(cand)] <- "unknown_luh2_type"

      hit <- is_others & !is.na(cand) & cand %in% ratio_keys
      ratio_cft[hit] <- cand[hit]
      match_source[hit] <- "luh2_others_group"

      miss_cls <- is_others & !is.na(cand) & !(cand %in% ratio_keys)
      unmapped_reason[miss_cls] <- "missing_ratio_class"
    }
  }

  still_miss <- valid_lpjml & is.na(ratio_cft) & is.na(unmapped_reason)
  unmapped_reason[still_miss] <- "missing_ratio_class"

  list(
    ratio_cft = ratio_cft,
    match_source = match_source,
    unmapped_reason = unmapped_reason
  )
}

.abort_unmapped_irrig_rf <- function(unmapped) {
  n_bad <- nrow(unmapped)
  reasons <- sort(unique(unmapped$unmapped_reason))
  sample_idx <- seq_len(min(n_bad, 10L))
  labels <- dplyr::if_else(
    is.na(unmapped$item_prod_name[sample_idx]),
    unmapped$cft_name[sample_idx],
    unmapped$item_prod_name[sample_idx]
  )
  sample_desc <- paste0(
    unmapped$item_prod_code[sample_idx],
    " (",
    labels,
    ": cft_name=",
    unmapped$cft_name[sample_idx],
    ", cft_lpjml=",
    unmapped$cft_lpjml[sample_idx],
    ")",
    recycle0 = TRUE
  )
  bullets <- c(
    paste0(
      "{cli::qty(n_bad)}{n_bad} crop item{?s} could not be mapped ",
      "to {.arg irrig_rf_ratios} under {.val cft_lpjml}."
    )
  )
  if (length(reasons) > 0L) {
    bullets <- c(
      bullets,
      x = "{cli::qty(length(reasons))}Unmapped reason{?s}: {.val {reasons}}."
    )
  }
  if (length(sample_desc) > 0L) {
    bullets <- c(
      bullets,
      i = paste0(
        "{cli::qty(n_bad)}Unmapped item{?s} ",
        "(first {length(sample_idx)} of {n_bad}): {.val {sample_desc}}."
      )
    )
  }
  cli::cli_abort(
    bullets,
    class = "whep_irrig_rf_unmapped_cft"
  )
}

.irrig_rf_diag_summary <- function(resolved, method) {
  dropped <- resolved[!resolved$matched, , drop = FALSE]
  dropped <- dropped[order(dropped$item_prod_code), , drop = FALSE]
  all_cfts <- unique(resolved$cft_name[!is.na(resolved$cft_name)])
  matched_cfts <- unique(
    resolved$cft_name[resolved$matched & !is.na(resolved$cft_name)]
  )
  dropped_cfts <- sort(unique(dropped$cft_name[!is.na(dropped$cft_name)]))
  list(
    method = method,
    n_items = nrow(resolved),
    n_matched = sum(resolved$matched),
    n_dropped = nrow(dropped),
    n_cft_classes = length(all_cfts),
    n_cft_matched = length(matched_cfts),
    n_cft_dropped = length(dropped_cfts),
    dropped_cft_names = dropped_cfts,
    dropped_item_codes = dropped$item_prod_code,
    dropped_item_names = dropped$item_prod_name
  )
}

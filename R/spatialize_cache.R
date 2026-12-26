# Cache-validity helpers for the spatialize input preparation script.
#
# `.load_or_cache_production()` in `inst/scripts/prepare_spatialize_all.R`
# caches a multi-hour `build_primary_production()` result on disk. It used to
# invalidate on the requested year span only, so a cache written under an
# older area model was silently reused and every pin derived from it inherited
# the stale vocabulary: the deployed `.prod_cache.parquet` predated the polity
# restructure (whep#628, published areas 195 -> 216) yet kept being reused
# because its year span still covered the request (whep#657).
#
# The fingerprint below hashes the package's data payload *by file*, so it
# covers every dataset without enumerating any: a harmonization table that
# becomes a production input later cannot be missed, and neither can an object
# bundled inside a multi-object archive. Hashing the files rather than the
# loaded objects also keeps the hash a pure function of bytes on disk. An
# earlier version loaded the objects by name and was both incomplete (name
# lookups for archive members resolve to nothing, because `utils::data()` keys
# on dataset files, so 45 of 100 objects went unhashed against an installed
# package) and unstable between calls. These helpers live in `R/` -- not in the
# script, which is outside `R CMD check` and `lintr` -- so the invalidation
# logic is testable.

.whep_data_files <- function() {
  dir <- system.file("data", package = "whep")
  if (!nzchar(dir) || !dir.exists(dir)) {
    cli::cli_abort("No {.pkg whep} data directory found; cannot fingerprint.")
  }
  files <- sort(list.files(dir, full.names = TRUE))
  files <- files[!dir.exists(files)]
  if (length(files) == 0L) {
    cli::cli_abort("{.path {dir}} holds no files; cannot fingerprint inputs.")
  }
  files
}

.whep_data_digests <- function(files = .whep_data_files()) {
  if (
    !is.character(files) ||
      length(files) == 0L ||
      anyNA(files) ||
      any(!nzchar(files))
  ) {
    cli::cli_abort("{.arg files} must be a non-empty character vector.")
  }
  missing <- files[!file.exists(files)]
  if (length(missing) > 0L) {
    cli::cli_abort("Cannot fingerprint missing file{?s}: {.path {missing}}.")
  }
  dirs <- files[dir.exists(files)]
  if (length(dirs) > 0L) {
    cli::cli_abort("Cannot fingerprint director{?y/ies}: {.path {dirs}}.")
  }
  nms <- basename(files)
  dups <- unique(nms[duplicated(nms)])
  if (length(dups) > 0L) {
    cli::cli_abort("Duplicate file basename{?s}: {.val {dups}}.")
  }
  digests <- vapply(
    files,
    \(path) rlang::hash(readBin(path, "raw", n = file.size(path))),
    character(1L)
  )
  rlang::set_names(digests, nms)
}

.prod_cache_fingerprint <- function(digests = .whep_data_digests()) {
  if (length(digests) == 0L || anyNA(digests)) {
    cli::cli_abort("Refusing to build a fingerprint from an empty digest set.")
  }
  if (!is.character(digests)) {
    cli::cli_abort("{.arg digests} must be a named character vector.")
  }
  if (any(!nzchar(digests))) {
    cli::cli_abort(
      "Refusing to build a fingerprint from empty digest values."
    )
  }
  nms <- names(digests)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    cli::cli_abort("{.arg digests} must have non-empty names.")
  }
  dups <- unique(nms[duplicated(nms)])
  if (length(dups) > 0L) {
    cli::cli_abort("{.arg digests} contains duplicate name{?s}: {.val {dups}}.")
  }
  rlang::hash(digests[order(nms)])
}

# Column set plus the sorted `polity_code` domain: what a stale polity model
# actually changes in the cache.
.prod_cache_table_digest <- function(prod) {
  if (!is.data.frame(prod)) {
    cli::cli_abort("Cached production table must be a data frame.")
  }
  if (rlang::has_name(prod, "polity_code")) {
    return(rlang::hash(list(
      columns = sort(names(prod)),
      polity_codes = sort(
        unique(as.character(prod$polity_code)),
        na.last = TRUE
      )
    )))
  }
  if (rlang::has_name(prod, "reporting_polity_code")) {
    return(rlang::hash(list(
      columns = sort(names(prod)),
      polity_codes = sort(
        unique(as.character(prod$reporting_polity_code)),
        na.last = TRUE
      )
    )))
  }
  cli::cli_abort(
    "Cached production table has no {.field polity_code} column."
  )
}

.prod_cache_meta <- function(prod, fingerprint) {
  if (!is.data.frame(prod)) {
    cli::cli_abort("{.arg prod} must be a data frame.")
  }
  if (nrow(prod) == 0L) {
    cli::cli_abort("{.arg prod} must have at least one row.")
  }
  if (!rlang::has_name(prod, "year")) {
    cli::cli_abort("{.arg prod} must contain column {.field year}.")
  }
  years <- .validate_cache_years(prod$year, "prod$year")
  if (!rlang::is_string(fingerprint) || !nzchar(fingerprint)) {
    cli::cli_abort("{.arg fingerprint} must be one non-empty string.")
  }
  list(
    whep_version = as.character(utils::packageVersion("whep")),
    written_at = Sys.time(),
    min_year = min(years),
    max_year = max(years),
    n_rows = nrow(prod),
    columns = sort(names(prod)),
    data_fingerprint = fingerprint,
    table_digest = .prod_cache_table_digest(prod)
  )
}

# Returns `NULL` when the cache may be reused, otherwise the reason it is
# stale, for the caller to report before rebuilding.
.prod_cache_stale_reason <- function(meta, year_range, fingerprint, cached) {
  req_years <- .validate_cache_years(year_range, "year_range")
  if (!rlang::is_string(fingerprint) || !nzchar(fingerprint)) {
    cli::cli_abort("{.arg fingerprint} must be one non-empty string.")
  }
  required <- c("min_year", "max_year", "data_fingerprint", "table_digest")
  if (
    !is.list(meta) ||
      is.data.frame(meta) ||
      !all(required %in% names(meta))
  ) {
    return("no fingerprint sidecar (cache predates whep#657)")
  }
  if (!.valid_cache_meta_fields(meta)) {
    return("corrupted fingerprint sidecar")
  }
  requested <- range(req_years)
  meta_min <- as.integer(meta$min_year)
  meta_max <- as.integer(meta$max_year)
  if (requested[1L] < meta_min || requested[2L] > meta_max) {
    return(paste0(
      "covers ",
      meta_min,
      "-",
      meta_max,
      ", request is ",
      requested[1L],
      "-",
      requested[2L]
    ))
  }
  if (!identical(meta$data_fingerprint, fingerprint)) {
    return("package data changed since the cache was written")
  }
  has_polity <- is.data.frame(cached) &&
    (rlang::has_name(cached, "polity_code") ||
      rlang::has_name(cached, "reporting_polity_code"))
  if (!has_polity) {
    return("cached table no longer matches its recorded schema and areas")
  }
  if (
    rlang::has_name(meta, "n_rows") &&
      !identical(as.integer(nrow(cached)), as.integer(meta$n_rows))
  ) {
    return("cached table row count no longer matches its sidecar")
  }
  if (!identical(.prod_cache_table_digest(cached), meta$table_digest)) {
    return("cached table no longer matches its recorded schema and areas")
  }
  NULL
}

.validate_cache_years <- function(years, arg) {
  if (
    !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(years != trunc(years)) ||
      any(abs(years) > .Machine$integer.max)
  ) {
    cli::cli_abort("{.arg {arg}} must contain finite integer years.")
  }
  as.integer(years)
}

.is_whole_scalar <- function(x) {
  is.numeric(x) &&
    length(x) == 1L &&
    is.finite(x) &&
    x == trunc(x) &&
    abs(x) <= .Machine$integer.max
}

.valid_cache_meta_fields <- function(meta) {
  ok_years <- .is_whole_scalar(meta$min_year) &&
    .is_whole_scalar(meta$max_year) &&
    meta$min_year <= meta$max_year
  ok_hashes <- rlang::is_string(meta$data_fingerprint) &&
    nzchar(meta$data_fingerprint) &&
    rlang::is_string(meta$table_digest) &&
    nzchar(meta$table_digest)
  ok_rows <- !rlang::has_name(meta, "n_rows") ||
    (.is_whole_scalar(meta$n_rows) && meta$n_rows >= 0)
  ok_years && ok_hashes && ok_rows
}

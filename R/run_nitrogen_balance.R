# The nitrogen-balance driver's blocking policy
# (inst/scripts/run_nitrogen_balance.R), factored out of the script so it is
# unit-testable: `inst/scripts/` is `.Rbuildignore`d and no test can source
# it directly (the same reason .n_drop_uncelled_fertilizer() lives in
# R/n_balance_spatialize.R rather than in the driver itself).

# Stages the driver tolerates failing: build_n_inputs() answers their
# absence with an empty term rather than an error, so the balance still
# builds, just without that term. carbon_balance is the only one: it is the
# driver's heaviest stage (minutes of runtime, a 537 MB LPJmL pin, and every
# gridded LUH2/HWSD/climate reader build_carbon_balance() touches), and its
# own som_mineralization stream already treats "nothing to report" as a real
# observation rather than only a symptom -- .n_inputs_som() keeps
# son_change_kgn_ha > 0 rows only (R/n_balance_inputs.R), so a cell-year with
# no net mineralization contributes zero whether carbon_balance ran or not.
#
# livestock_intake used to be tolerated for the same shape of reason
# (whep#1025 made get_wide_cbs() unreachable), but that was fixed by
# fdcdf7e2 and the chain has since run to completion (whep#1289): a failure
# is now a real defect, not an expected gap, and must block the balance
# rather than silently zero-filling the manure and intake terms.
.nbd_tolerated_stages <- function() {
  c("carbon_balance")
}

# Input-contract error classes that indicate a schema or territorial-key defect
# rather than a missing optional local surface (#1812). A stage failing with
# one of these classes blocks the run even when listed in
# .nbd_tolerated_stages().
.nbd_fatal_error_classes <- function() {
  c(
    "whep_polity_key",
    "whep_polity_support",
    "whep_crop_allocation_identity",
    "whep_crop_component_coverage",
    "whep_crop_allocation_year",
    "whep_nbd_prebuilt_carbon"
  )
}

.nbd_is_fatal_failure <- function(
  report,
  fatal_classes = .nbd_fatal_error_classes()
) {
  if (nrow(report) == 0L || !rlang::has_name(report, "error_class")) {
    return(rep(FALSE, nrow(report)))
  }
  cls <- as.character(report$error_class)
  is_fail <- !is.na(report$status) & report$status == "FAIL"
  vapply(
    seq_len(nrow(report)),
    function(i) {
      if (!is_fail[[i]] || is.na(cls[[i]]) || !nzchar(cls[[i]])) {
        return(FALSE)
      }
      tokens <- strsplit(cls[[i]], "|", fixed = TRUE)[[1L]]
      any(tokens %in% fatal_classes)
    },
    logical(1L)
  )
}

# The report rows that stop the run: a FAILED stage that is not tolerated, or a
# tolerated stage that failed with a fatal input-contract error class (#1812).
# The single source of truth behind the driver's "5b. Terms this run does
# NOT carry" / blocker split, so a change to the policy is made once and is
# provable by a test rather than only by reading the script.
.nbd_blocking_failures <- function(
  report,
  tolerated = .nbd_tolerated_stages(),
  fatal_classes = .nbd_fatal_error_classes()
) {
  fatal <- .nbd_is_fatal_failure(report, fatal_classes)
  report[
    !is.na(report$status) &
      report$status == "FAIL" &
      (!(report$input %in% tolerated) | fatal),
    ,
    drop = FALSE
  ]
}

# The report rows the balance runs WITHOUT: a tolerated stage that did not
# succeed (excluding fatal input-contract failures, which block), or any stage
# skipped on request (WHEP_NBD_SKIP_HEAVY). A skip is not a failure, so it does
# not block, but it is not an absence to hide either: a skipped
# livestock_intake empties the manure and intake terms exactly as a failed one
# would, and the "5b" section must say so.
.nbd_carried_gaps <- function(
  report,
  tolerated = .nbd_tolerated_stages(),
  fatal_classes = .nbd_fatal_error_classes()
) {
  fatal <- .nbd_is_fatal_failure(report, fatal_classes)
  report[
    !is.na(report$status) &
      report$status != "ok" &
      !fatal &
      (report$input %in% tolerated | report$status == "skip"),
    ,
    drop = FALSE
  ]
}

# The balance terms that are zero when a given stage is missing, for the
# "5b" message. Stages not listed contribute no term of their own.
.nbd_gap_terms <- function(inputs) {
  terms <- c(
    carbon_balance = "som_mineralization",
    livestock_intake = "manure and livestock intake"
  )
  unname(terms[intersect(inputs, names(terms))])
}

# The cell support every country-keyed input of the gridded balance is placed
# on: the crop NPP, and the livestock chain's heads, grass ceiling and the crop
# layer its manure is spread over (whep#1320). One table for all of them, so a
# polity that has cells for its fertiliser also has cells for its animals, and
# a border cell is split between polities the same way for both.
#
# `year_aware` is `cell_polity` itself, the support read at the driven year
# (.nbd_cell_polity() in the driver). Its `cell_area_frac` and `polity_frac`
# are the same value, the polity's share of the cell's measured land, which is
# the share the carbon support carries as `cell_area_frac`; so every consumer
# (.normalize_country_grid(), .sci_cell_crop_area()) reads the right share
# whichever column it looks for first. `constant` is the carbon path's fixed
# 2015 snapshot (.sci_read_country_grid()), which has no cell for any
# dissolved union -- read only when it is the one selected.
.nbd_placement_support <- function(
  mode,
  cell_polity,
  fixed = .sci_read_country_grid
) {
  mode <- rlang::arg_match0(mode, c("year_aware", "constant"))
  if (mode == "year_aware") {
    return(cell_polity)
  }
  fixed()
}

# Per-polycell cropland hectares from build_ag_land_support(), keyed on
# polity_code (#1811).
.nbd_cropland_ha <- function(ag_land_support) {
  .check_columns(
    ag_land_support,
    c("lon", "lat", "polity_code", "year", "land_use", "area_ha"),
    "ag_land_support"
  )
  ag_land_support |>
    dplyr::filter(.data$land_use == "cropland") |>
    dplyr::summarise(
      cropland_ha = sum(.data$area_ha),
      .by = c("lon", "lat", "polity_code", "year")
    )
}

# The crops table the NPP -> BNF -> residue chain descends from, keyed on
# polity_code (#1811).
.nbd_crops_table <- function(primary_prod, year) {
  .sci_crop_prod_wide(primary_prod) |>
    dplyr::filter(.data$year == !!as.integer(year)) |>
    dplyr::mutate(sub_territory = as.character(.data$polity_code))
}

# Spread national per-crop NPP onto cells via the crop allocation. When `npp`
# is keyed on polity_code and `allocation` comes from a legacy area_code
# cell_polity, resolve the allocation onto polity_code at the boundary so
# .n_grid_npp() pairs both tables in polity_code space (#1811).
.nbd_grid_npp <- function(npp, allocation) {
  if (
    .crop_alloc_has_identity(npp) &&
      !.crop_alloc_has_identity(allocation$weights)
  ) {
    allocation <- .n_allocation_to_polity(allocation)
  }
  .n_grid_npp(npp, allocation)
}

# Drop synthetic fertiliser for polities that lack crop shares or a positive
# cropland cell, keyed on (year, polity_code) (#1811).
.nbd_drop_uncelled_fert <- function(
  fertilizer,
  primary_prod,
  cropland_ha = NULL,
  action = "drop",
  coello_rates = NULL
) {
  if (is.null(fertilizer) || is.null(primary_prod)) {
    return(list(fertilizer = fertilizer, removed = NULL))
  }
  shares <- .n_synthetic_crop_shares(primary_prod, "coello", coello_rates)
  supported <- dplyr::distinct(shares, .data$year, .data$polity_code)
  if (!is.null(cropland_ha)) {
    supported <- dplyr::semi_join(
      supported,
      dplyr::distinct(cropland_ha, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    )
  }
  .n_drop_uncelled_fertilizer(fertilizer, supported, action)
}

# Drop FAOSTAT applied manure for polities that lack crop shares or a positive
# cropland cell, keyed on (year, polity_code) (#1811).
.nbd_drop_uncelled_manure <- function(
  manure,
  primary_prod,
  cropland_ha,
  action = "drop"
) {
  if (is.null(manure) || is.null(primary_prod) || is.null(cropland_ha)) {
    return(list(manure = manure, removed = NULL))
  }
  supported <- .n_crop_area_shares(primary_prod) |>
    dplyr::distinct(.data$year, .data$polity_code) |>
    dplyr::semi_join(
      dplyr::distinct(cropland_ha, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    )
  .n_drop_uncelled_manure(manure, supported, action)
}

# Build the crop allocation from an already-built gridded crop layer
# (regime_areas from .sci_engine_crops()) so the driver runs the crop engine
# once instead of three times (#1832).
.nbd_alloc_from_layer <- function(
  years,
  cell_polity,
  regime_areas,
  fodder_patterns = NULL
) {
  .crop_alloc_check_years(years)
  if (is.null(regime_areas)) {
    cli::cli_abort(
      "{.arg regime_areas} is required to build the crop allocation."
    )
  }
  support <- .normalize_carbon_support(cell_polity, "cell_polity")
  fodder <- fodder_patterns %||% .sci_read_fodder_patterns()
  parts <- purrr::map(sort(unique(as.integer(years))), \(yr) {
    .crop_allocation_year(yr, support, NULL, fodder, regime_areas)
  })
  list(
    weights = dplyr::bind_rows(purrr::map(parts, "weights")),
    fallback = dplyr::bind_rows(purrr::map(parts, "fallback")),
    share = .crop_allocation_share(support)
  ) |>
    .crop_allocation_check(years, supplied = FALSE)
}

# Assemble the `data` list passed to build_nitrogen_balance(), forwarding the
# already-built `regime_areas` (to both the regime split and the loss drivers)
# and `regime_production` (to the regime split) so neither reruns upstream
# builders (#1832).
.nbd_balance_data <- function(
  nbd_data,
  n_inputs,
  regime_areas = NULL,
  regime_production = NULL
) {
  out <- nbd_data
  out$n_inputs <- n_inputs
  if (!is.null(regime_areas)) {
    out$regime_areas <- regime_areas
    driver_inputs <- out$n_loss_driver_inputs %||% list()
    driver_inputs$regime_areas <- regime_areas
    out$n_loss_driver_inputs <- driver_inputs
  }
  if (!is.null(regime_production)) {
    out$regime_production <- .nbd_strip_cb_extracts(regime_production)
  }
  out
}

# Runtime paths pkgload::load_all(".") and inst/scripts/run_nitrogen_balance.R
# execute or load: R code, driver scripts, packaged datasets (`data/`), and
# bundled tables/manifests (`inst/extdata/`).
.nbd_whep_paths <- function() {
  c("R", "inst/scripts", "data", "inst/extdata")
}

# Commit and working-tree cleanliness of the WHEP checkout for the nitrogen
# balance march manifest. Uses `git status --porcelain --untracked-files=no`
# across `.nbd_whep_paths()` so both staged (`git add`) and unstaged
# modifications to code or package data mark `clean = FALSE`, and hashes both
# staged and unstaged diffs (including binary `.rda` files via `--binary`).
.nbd_whep_state <- function(repo = ".") {
  sha <- .sjr_git(repo, c("rev-parse", "HEAD"))
  if (
    !is.null(attr(sha, "status")) ||
      length(sha) != 1L ||
      !grepl("^[0-9a-f]{40}$", sha)
  ) {
    cli::cli_abort(
      "Cannot read the WHEP commit of {.file {repo}}; run from a git
       checkout.",
      class = "whep_sjr_no_sha"
    )
  }
  scope <- .nbd_whep_paths()
  status <- .sjr_git(
    repo,
    c("status", "--porcelain", "--untracked-files=no", "--", scope)
  )
  diff_cached <- .sjr_git(repo, c("diff", "--binary", "--cached", "--", scope))
  diff_work <- .sjr_git(repo, c("diff", "--binary", "--", scope))
  if (
    !is.null(attr(status, "status")) ||
      !is.null(attr(diff_cached, "status")) ||
      !is.null(attr(diff_work, "status"))
  ) {
    cli::cli_abort(
      "Cannot read the state of the WHEP tree at {.file {repo}}.",
      class = "whep_sjr_no_sha"
    )
  }
  clean <- length(status) == 0L
  list(
    sha = sha,
    clean = clean,
    dirty_paths = substring(status, 4L),
    diff_sha256 = if (clean) {
      NA_character_
    } else {
      .sjr_text_sha256(c(diff_cached, diff_work))
    }
  )
}

# Build the march identity for inst/scripts/run_nitrogen_balance.R from the
# driver's option set, without the retired placeholder_climate flag (#1813).
.nbd_driver_march_identity <- function(
  config,
  whep_state = .nbd_whep_state()
) {
  required <- c(
    "resolution",
    "loss_methods",
    "unsupported_fertilizer",
    "human_n_basis",
    "manure_method",
    "cell_support",
    "component_policy",
    "skip_heavy"
  )
  missing <- setdiff(required, names(config))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing driver march-identity option{?s}: {.val {missing}}."
    )
  }
  carbon_source <- rlang::arg_match0(
    config$carbon_source %||% "built",
    c("built", "prebuilt"),
    arg_nm = "carbon_source"
  )
  .nbd_march_identity(
    whep_state,
    list(
      resolution = config$resolution,
      regime = config$loss_methods$regime,
      loss_methods = config$loss_methods[c("nh3", "n2o", "leaching")],
      unsupported_fertilizer = config$unsupported_fertilizer,
      human_n_basis = config$human_n_basis,
      manure_method = config$manure_method,
      cell_support = config$cell_support,
      component_policy = config$component_policy,
      skip_heavy = config$skip_heavy,
      carbon_source = carbon_source
    )
  )
}

# Read and validate a pre-built carbon balance table for one year (Option 2 of
# #1826). Accepts a single .rds or .parquet file, or a directory of per-year or
# block-partitioned .parquet / .rds files (including Hive year=<Y>/ layouts).
.nbd_read_prebuilt_carbon <- function(path, year, resolution = "grid") {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  year <- .nbd_prebuilt_year(year)
  .nbd_prebuilt_check_path(path)
  required <- .nbd_prebuilt_required_cols(resolution)
  tbl <- if (dir.exists(path)) {
    .nbd_prebuilt_read_dir(path, year, required)
  } else if (grepl("\\.parquet$", path, ignore.case = TRUE)) {
    .nbd_prebuilt_read_parquet(path, year, required)
  } else if (grepl("\\.rds$", path, ignore.case = TRUE)) {
    .nbd_prebuilt_read_rds(path, year, required)
  } else {
    .nbd_prebuilt_abort(
      "Unsupported pre-built carbon balance format: {.file {path}}. Expected a
       {.val .rds} file, a {.val .parquet} file, or a directory."
    )
  }
  if (nrow(tbl) == 0L) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} contains no rows for year
       {.val {year}}."
    )
  }
  tibble::as_tibble(tbl)
}

.nbd_prebuilt_abort <- function(
  message,
  ...,
  .envir = rlang::caller_env(),
  call = rlang::caller_env()
) {
  cli::cli_abort(
    message,
    ...,
    class = "whep_nbd_prebuilt_carbon",
    .envir = .envir,
    call = call
  )
}

.nbd_prebuilt_year <- function(year) {
  yr <- suppressWarnings(as.integer(year))
  if (length(yr) != 1L || is.na(yr)) {
    .nbd_prebuilt_abort(
      "{.arg year} must be a single valid integer, not {.val {year}}."
    )
  }
  yr
}

.nbd_prebuilt_check_path <- function(path) {
  if (
    !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)
  ) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance path must be a non-empty string."
    )
  }
  if (!file.exists(path) && !dir.exists(path)) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance path does not exist: {.file {path}}."
    )
  }
  invisible(path)
}

.nbd_prebuilt_required_cols <- function(resolution) {
  base <- c("polity_code", "year", "land_use", "son_change_kgn_ha", "area_ha")
  if (resolution == "grid") {
    c("lon", "lat", base)
  } else {
    base
  }
}

.nbd_prebuilt_check_cols <- function(cols, required, path) {
  missing <- setdiff(required, cols)
  if (length(missing) > 0L) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} is missing required
       column{?s}: {.val {missing}}."
    )
  }
  invisible(cols)
}

.nbd_prebuilt_read_parquet <- function(
  files,
  year,
  required,
  path = files[[1L]],
  hive_year = NULL
) {
  ds <- arrow::open_dataset(files, format = "parquet")
  cols <- names(ds)
  if (!is.null(hive_year) && !("year" %in% cols)) {
    .nbd_prebuilt_check_cols(c(cols, "year"), required, path)
    return(
      ds |>
        dplyr::collect() |>
        tibble::as_tibble() |>
        dplyr::mutate(year = as.integer(hive_year))
    )
  }
  .nbd_prebuilt_check_cols(cols, required, path)
  ds |>
    dplyr::filter(.data$year == !!year) |>
    dplyr::collect() |>
    tibble::as_tibble()
}

.nbd_prebuilt_read_rds <- function(path, year, required) {
  obj <- readRDS(path)
  if (!is.data.frame(obj)) {
    .nbd_prebuilt_abort(
      "Pre-built carbon balance at {.file {path}} must be a data frame, not
       {.obj_type_friendly {obj}}."
    )
  }
  .nbd_prebuilt_check_cols(names(obj), required, path)
  tibble::as_tibble(obj) |>
    dplyr::filter(.data$year == !!year)
}

.nbd_prebuilt_read_dir <- function(path, year, required) {
  pq_rel <- list.files(
    path,
    pattern = "\\.parquet$",
    recursive = TRUE,
    full.names = FALSE,
    ignore.case = TRUE
  )
  if (length(pq_rel) > 0L) {
    return(.nbd_prebuilt_read_pq_dir(path, pq_rel, year, required))
  }
  rds_rel <- list.files(
    path,
    pattern = "\\.rds$",
    recursive = TRUE,
    full.names = FALSE,
    ignore.case = TRUE
  )
  if (length(rds_rel) > 0L) {
    return(.nbd_prebuilt_read_rds_dir(path, rds_rel, year, required))
  }
  .nbd_prebuilt_abort(
    "Pre-built carbon balance directory {.file {path}} contains no
     {.val .parquet} or {.val .rds} files."
  )
}

.nbd_prebuilt_read_pq_dir <- function(path, pq_rel, year, required) {
  hive_any <- grepl("(^|/)year=[0-9]{4}(/|$)", pq_rel)
  if (all(hive_any)) {
    hive_pat <- paste0("(^|/)year=", year, "(/|$)")
    picked <- pq_rel[grepl(hive_pat, pq_rel)]
    if (length(picked) == 0L) {
      .nbd_prebuilt_abort(
        "Pre-built carbon balance at {.file {path}} contains no rows for year
         {.val {year}}."
      )
    }
    return(.nbd_prebuilt_read_parquet(
      file.path(path, picked),
      year,
      required,
      path = path,
      hive_year = year
    ))
  }
  .nbd_prebuilt_read_parquet(
    file.path(path, pq_rel),
    year,
    required,
    path = path
  )
}

.nbd_prebuilt_read_rds_dir <- function(path, rds_rel, year, required) {
  year_pat <- paste0("(^|[^0-9])", year, "([^0-9]|$)")
  matched <- rds_rel[grepl(year_pat, rds_rel)]
  picked <- if (length(matched) > 0L) matched else rds_rel
  parts <- purrr::map(
    file.path(path, picked),
    \(f) .nbd_prebuilt_read_rds(f, year, required)
  )
  dplyr::bind_rows(parts)
}

# Run `fn` with `args` in-process (`isolate = FALSE`) or in a fresh callr
# subprocess (`isolate = TRUE`) so transient allocator pools (~19 GB from
# primary production / wide CBS builds, #777) return to the OS when the child
# exits.
.nbd_run_isolated <- function(fn, args = list(), isolate = FALSE) {
  if (!is.function(fn)) {
    cli::cli_abort("{.arg fn} must be a function.")
  }
  if (!is.list(args)) {
    cli::cli_abort("{.arg args} must be a list.")
  }
  if (!is.logical(isolate) || length(isolate) != 1L || is.na(isolate)) {
    cli::cli_abort("{.arg isolate} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!isolate) {
    return(do.call(fn, args))
  }
  if (!.nbd_has_callr()) {
    cli::cli_abort(
      c(
        "Package {.pkg callr} is required when {.arg isolate} is {.code TRUE}.",
        i = "Install {.pkg callr} or unset {.envvar WHEP_NBD_ISOLATE_BUILD} to
             run in-process."
      ),
      class = "whep_nbd_callr_required"
    )
  }
  payload_path <- tempfile(pattern = "whep_nbd_", fileext = ".rds")
  on.exit(unlink(payload_path), add = TRUE)
  saveRDS(list(fn = fn, args = args), payload_path)
  dev_path <- if (.nbd_needs_whep_dev(fn)) .nbd_whep_dev_path() else NULL
  tryCatch(
    callr::r(
      .nbd_run_isolated_child,
      args = list(payload_path = payload_path, dev_path = dev_path),
      libpath = .libPaths()
    ),
    callr_error = .nbd_rethrow_callr
  )
}

.nbd_has_callr <- function() {
  rlang::is_installed("callr")
}

.nbd_needs_whep_dev <- function(fn) {
  ns <- tryCatch(asNamespace("whep"), error = function(e) NULL)
  !is.null(ns) && identical(environment(fn), ns)
}

.nbd_whep_dev_path <- function() {
  ns <- tryCatch(asNamespace("whep"), error = function(e) NULL)
  if (is.null(ns)) {
    return(NULL)
  }
  path <- tryCatch(getNamespaceInfo(ns, "path"), error = function(e) NULL)
  if (
    is.character(path) &&
      length(path) == 1L &&
      nzchar(path) &&
      !file.exists(file.path(path, "Meta", "package.rds")) &&
      file.exists(file.path(path, "DESCRIPTION"))
  ) {
    return(path)
  }
  NULL
}

.nbd_run_isolated_child <- function(payload_path, dev_path = NULL) {
  if (!is.null(dev_path) && rlang::is_installed("pkgload")) {
    load_all <- getExportedValue("pkgload", "load_all")
    suppressMessages(load_all(dev_path, quiet = TRUE))
  }
  payload <- readRDS(payload_path)
  do.call(payload$fn, payload$args)
}

.nbd_rethrow_callr <- function(cnd) {
  if (inherits(cnd$parent, "error")) {
    rlang::cnd_signal(cnd$parent)
  }
  rlang::cnd_signal(cnd)
}

# Parse a boolean environment flag (default FALSE; "1"/"true" enables,
# "0"/"false"/"" disables, anything else aborts).
.nbd_parse_flag <- function(value, name) {
  raw <- tolower(trimws(as.character(value %||% "")))
  if (length(raw) != 1L || is.na(raw) || raw %in% c("", "0", "false")) {
    return(FALSE)
  }
  if (raw %in% c("1", "true")) {
    return(TRUE)
  }
  cli::cli_abort(
    "{.envvar {name}} must be {.val 1}, {.val true}, {.val 0}, {.val false}, or
     empty, not {.val {value}}."
  )
}

# Strip the ~1.5 GB `.cb_extracts` CBS-only attribute from primary production
# so it is neither retained in memory nor serialised across subprocesses
# (#777, #1832).
.nbd_strip_cb_extracts <- function(x) {
  if (!is.null(x)) {
    attr(x, ".cb_extracts") <- NULL
  }
  x
}

.nbd_primary_prod <- function(year) {
  get_primary_production(years = year) |>
    .nbd_strip_cb_extracts()
}

# Build the wide CBS for `year` and, when the run needs a rainfed/irrigated
# split, trim the 1961-2023 yield-bound production slice from the full
# primary-production build CBS already populated in `.build_cache`, so an
# isolated subprocess returns both and build_nitrogen_balance() never rebuilds
# primary production in-process (#1832).
.nbd_cbs_with_regime_prod <- function(year, include_regime = TRUE) {
  cbs <- get_wide_cbs(years = year)
  regime_prod <- if (isTRUE(include_regime)) {
    .cached_cbs_primary_prod() |>
      .ryr_trim_production()
  } else {
    NULL
  }
  list(cbs = cbs, regime_production = regime_prod)
}

# Build and trim the 1961-2023 yield-bound production slice alone (used when
# CBS was skipped via WHEP_NBD_SKIP_HEAVY and a regime split runs) (#1832).
.nbd_regime_prod <- function() {
  get_primary_production(years = .ryr_bound_years()) |>
    .ryr_trim_production()
}

# Summarise boundary exceedance mass columns in Tg N/yr for Section 8 of the
# driver. Prefers crop-attributed columns when present (avoiding double
# counting repeated cell totals on "grid" rows), and otherwise sums the
# cell-resolution totals (`cell_*_n_t`).
.nbd_exceedance_totals <- function(exceedance) {
  crop_cols <- intersect(
    c(
      "actual_n_t",
      "critical_n_t",
      "signed_margin_n_t",
      "positive_overshoot_n_t",
      "exceedance_n_t",
      "within_boundary_n_t"
    ),
    names(exceedance)
  )
  cols <- if (length(crop_cols) > 0L) {
    crop_cols
  } else {
    intersect(
      c(
        "cell_actual_n_t",
        "cell_critical_n_t",
        "cell_signed_margin_n_t",
        "cell_positive_overshoot_n_t"
      ),
      names(exceedance)
    )
  }
  dplyr::summarise(
    exceedance,
    dplyr::across(dplyr::all_of(cols), \(v) sum(v, na.rm = TRUE) / 1e6)
  )
}

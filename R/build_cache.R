# Session-level cache for expensive build pipeline results.
#
# The full build pipeline (primary production -> CBS -> processing
# coefficients) takes several minutes.  This cache stores the
# intermediate tibbles so that repeated calls within the same R
# session (e.g. build_io_model() calling both build_supply_use()
# and get_wide_cbs()) reuse already-computed results.
#
# Use whep_clear_cache() to force a fresh rebuild.

.build_cache <- new.env(parent = emptyenv())

#' Clear the build pipeline cache
#'
#' @description
#' Removes cached results from [build_primary_production()],
#' [build_commodity_balances()], and [build_processing_coefs()]
#' so that the next call rebuilds from scratch.
#'
#' @section Memory that clearing the cache does not return:
#' Clearing the cache releases the cached tibbles to R, but the process may
#' keep far more resident memory than it holds. That excess is not held by
#' the cache or by any reachable object, so neither this function nor
#' `gc()` recovers it (whep#777).
#'
#' It is memory R has already freed and the C allocator keeps. On Linux,
#' glibc serves a large allocation with its own mapping, which goes back to
#' the operating system on free, only while it is bigger than the "mmap
#' threshold". Each such free raises that threshold (up to 32 MB), so later
#' vectors below it come from the heap, and freed heap blocks stay resident.
#' The build chain frees many vectors of that size.
#'
#' Measured with `get_primary_production()` and `get_wide_cbs()` for
#' 2008-2012, after `gc()`, holding 1.17 GB of live R objects: 5.5-5.8 GB
#' resident by default, 3.3 GB with a fixed threshold, identical outputs.
#' Fixing the threshold switches the raising off. glibc reads it when the
#' process starts, so it must be set in the shell that launches R, not in
#' `.Renviron`:
#'
#' ```sh
#' GLIBC_TUNABLES=glibc.malloc.mmap_threshold=131072 Rscript build.R
#' ```
#'
#' Other platforms and allocators are unaffected by the variable.
#'
#' @return Invisible `NULL`.
#' @export
#'
#' @examples
#' whep_clear_cache()
whep_clear_cache <- function() {
  rm(list = ls(.build_cache), envir = .build_cache)
  cli::cli_alert_success("Build cache cleared.")
  invisible(NULL)
}

# Retrieve a cached value or compute and store it.
# key: character name for the cache slot
# expr: expression to evaluate if not cached (must be a call, not a symbol)
#
# The hit test is `exists()`, not `!is.null(.build_cache[[key]])`: assigning
# NULL into an environment removes the binding rather than storing it
# (`?assign`), so a NULL result was indistinguishable from an empty slot and
# was recomputed on every call (whep#172). `exists(inherits = FALSE)` and
# `get0()` see the binding regardless of what it holds.
.cache_get <- function(key, expr) {
  if (exists(key, envir = .build_cache, inherits = FALSE)) {
    cli::cli_alert_info("Using cached {key}.")
    return(get0(key, envir = .build_cache, inherits = FALSE))
  }
  result <- expr
  assign(key, result, envir = .build_cache)
  result
}

# --- Year-scoped cache keys --------------------------------------------------

# Cache slot name for a year-scoped build. A NULL window keeps the bare key, so
# callers asking for the full range share one slot and nothing that pre-dates
# year scoping changes behaviour. Without the window in the key, a request for
# 2000-2003 would be served to a caller that asked for everything (cf. #243).
#
# `method` qualifies the slot the same way for a build method that changes the
# result. A NULL method adds nothing, so the slots a default build uses are the
# ones it has always used; any other method gets its own slot, because serving
# one method's CBS to a caller that asked for the other is silent and
# unrecoverable (whep#762).
.cache_key <- function(key, years, method = NULL) {
  key <- paste(c(key, method), collapse = "__")
  if (is.null(years)) {
    return(key)
  }
  paste(
    key,
    min(years, na.rm = TRUE),
    max(years, na.rm = TRUE),
    sep = "__"
  )
}

# The cache-slot qualifier for a CBS build method. `"none"` returns NULL, so it
# keeps the slot names it had when it was the default; every other method,
# including today's default `"byproduct_residual"` (whep#1450), gets its own
# suffix. When `options` carries any non-default `cbs_options()` field besides
# `trade_recovery`, a deterministic suffix separates that slot without altering
# any default slot name.
.cbs_cache_method <- function(trade_recovery, options = NULL) {
  base <- if (identical(trade_recovery, "none")) {
    NULL
  } else {
    trade_recovery
  }
  if (is.null(options)) {
    return(base)
  }
  tag <- .cbs_options_cache_tag(options)
  if (is.null(tag)) {
    return(base)
  }
  c(base, tag)
}

.cbs_options_cache_tag <- function(options) {
  opts <- .validate_cbs_options(options)
  defaults <- cbs_options()
  check_names <- sort(setdiff(names(defaults), "trade_recovery"))
  diffs <- vapply(
    check_names,
    function(nm) !identical(opts[[nm]], defaults[[nm]]),
    logical(1L)
  )
  if (!any(diffs)) {
    return(NULL)
  }
  changed <- check_names[diffs]
  vals <- vapply(changed, function(nm) as.character(opts[[nm]]), character(1L))
  paste(paste0(changed, "=", vals), collapse = "__")
}

# Collapse a requested year window to the contiguous range the builds work on.
.build_years <- function(years) {
  if (is.null(years)) {
    return(NULL)
  }
  seq.int(min(years, na.rm = TRUE), max(years, na.rm = TRUE))
}

# The first year the series covers, matching the `start_year` default of
# build_primary_production() and build_commodity_balances().
.whep_first_year <- 1850L

# --- Why a scoped CBS is cut from the full-range one (whep#833) --------------
#
# A year window asks for a subset, so the contract is an identity: a scoped
# get_wide_cbs() must equal the full-range one restricted to the same years.
#
# The CBS chain cannot be built over a window and keep it. Two fills inside
# `.fix_cbs()` carry a single observation across the whole year axis, however
# far away it is, and both decide whether a processing output EXISTS:
#
# * `.correct_processed()`'s `scaling_raw`: with no anchor in the frame the
#   scaling collapses to 0 and the output row is deleted. Italy's Ricebran Oil
#   at 2010 rests on its only observation, 1961.
# * `.interpolate_destiny_shares()`'s `dest_share`: with no anchor in the frame
#   the key falls back to the world-average split, takes a `processing` share
#   it never reported, and `.cbs_second_processed_round()` manufactures the
#   oil and cake that crush implies (Malta coconuts, anchored in 1990-1994).
#
# Measured at 2010 on the old wiring (a +/-5-year margin around the window),
# that was 14 keys lost and 30 invented, with anchors 7 to 49 years away; a
# margin of 20 still left 6 broken and only ~50 closed them all. The trade and
# stock imputation reads neighbouring years too, which is what the margin was
# for (9.2e-03 relative error with none, 3.8e-04 at +/-5).
#
# No finite margin is safe, because how far a fill reaches is set by the data.
# So a scoped request builds the full-range CBS once, caches it under the
# full-range slot, and filters it: exact by construction, the same answer
# whep#834 reached for the production yield chain. The price is that a scoped
# CBS costs what a full one does (the `.fix_cbs()` chain was measured at 35 s
# scoped against 254 s full-range at 2010), paid once per session, after which
# every window is a filter of the cached build.
#
# The alternative is to bound how far those two fills may carry. It keeps
# scoped builds cheap but moves full-range published values, so it is a
# science decision left open in whep#833.

# --- The shared build chain -------------------------------------------------

# All three build functions already accept start_year/end_year. These wrappers
# only translate a year vector into that pair, so a scoped request stops
# rebuilding 1850-2023 and discarding it.
.build_primary_prod_years <- function(years) {
  if (is.null(years)) {
    return(build_primary_production())
  }
  # Scoped cached production builds are never fed into the full-range CBS
  # chain (whep#833), so building and retaining the ~460 MB-1.5 GB
  # `.cb_extracts` attribute on a scoped cache slot is wasted work (whep#777).
  .with_prod_extracts(
    FALSE,
    build_primary_production(
      start_year = min(years, na.rm = TRUE),
      end_year = max(years, na.rm = TRUE)
    )
  )
}

.build_proc_coefs_years <- function(cbs_built, years) {
  if (is.null(years)) {
    return(build_processing_coefs(cbs_built))
  }
  build_processing_coefs(
    cbs_built,
    start_year = min(years, na.rm = TRUE),
    end_year = max(years, na.rm = TRUE)
  )
}

# Remove unreachable scoped `primary_prod__<lo>__<hi>` cache slots once the
# full-range `primary_prod` slot covers their year range (whep#777).
.evict_covered_primary_prod <- function(full_pp) {
  if (
    !is.data.frame(full_pp) ||
      nrow(full_pp) == 0L ||
      !rlang::has_name(full_pp, "year")
  ) {
    return(invisible(character()))
  }
  full_min <- min(full_pp[["year"]], na.rm = TRUE)
  full_max <- max(full_pp[["year"]], na.rm = TRUE)
  slots <- ls(.build_cache, pattern = "^primary_prod__-?[0-9]+__-?[0-9]+$")
  evicted <- character()
  for (slot in slots) {
    bounds <- as.integer(strsplit(
      sub("^primary_prod__", "", slot),
      "__",
      fixed = TRUE
    )[[1L]])
    if (
      length(bounds) == 2L &&
        !anyNA(bounds) &&
        bounds[[1L]] >= full_min &&
        bounds[[2L]] <= full_max
    ) {
      rm(list = slot, envir = .build_cache)
      evicted <- c(evicted, slot)
    }
  }
  invisible(evicted)
}

# Remove only CBS slots (`cbs_built*`, `cbs_wide*`) from `.build_cache`,
# leaving `primary_prod` cached for downstream spatializers that still read it
# (whep#777).
.clear_cbs_cache <- function() {
  slots <- ls(.build_cache, pattern = "^cbs_")
  if (length(slots) > 0L) {
    rm(list = slots, envir = .build_cache)
  }
  invisible(slots)
}

# Release the ~1.5 GB CBS-only `.cb_extracts` attribute from the cached
# full-range `primary_prod` slot once `build_commodity_balances()` has
# consumed it (whep#777).
.strip_cached_primary_extracts <- function() {
  if (!exists("primary_prod", envir = .build_cache, inherits = FALSE)) {
    return(invisible(NULL))
  }
  cached <- get0("primary_prod", envir = .build_cache, inherits = FALSE)
  if (is.data.frame(cached) && !is.null(attr(cached, ".cb_extracts"))) {
    attr(cached, ".cb_extracts") <- NULL
    assign("primary_prod", cached, envir = .build_cache)
  }
  invisible(NULL)
}

# Primary production, cached under its context window. When the full-range
# build is already cached (e.g. built for the CBS chain), any narrower window
# reuses it rather than rebuilding primary production a second time; callers
# that need the requested window only .filter_years() the result themselves.
.cached_primary_prod <- function(years) {
  if (
    !is.null(years) &&
      exists("primary_prod", envir = .build_cache, inherits = FALSE)
  ) {
    cached <- get0("primary_prod", envir = .build_cache, inherits = FALSE)
    if (
      is.data.frame(cached) &&
        nrow(cached) > 0L &&
        rlang::has_name(cached, "year") &&
        min(years, na.rm = TRUE) >= min(cached$year, na.rm = TRUE) &&
        max(years, na.rm = TRUE) <= max(cached$year, na.rm = TRUE)
    ) {
      cli::cli_alert_info("Using cached primary_prod.")
      return(cached)
    }
  }
  result <- .cache_get(
    .cache_key("primary_prod", years),
    .build_primary_prod_years(years)
  )
  if (is.null(years)) {
    .evict_covered_primary_prod(result)
  }
  result
}

# The long CBS built from primary production, cached under the trade-recovery
# method. This is the single copy of the wiring that get_wide_cbs(),
# get_processing_coefs() and build_io_model() all share, so the method has to
# travel with it: a build under one method served to a caller that asked for
# the other would be invisible downstream.
#
# A scoped request is cut from the full-range build, never built on its own
# window: see "Why a scoped CBS is cut from the full-range one" above.
.cached_cbs_built <- function(
  years,
  trade_recovery = .cbs_trade_recovery_choices()[[1]],
  options = NULL
) {
  opts <- if (is.null(options)) {
    cbs_options(trade_recovery = trade_recovery)
  } else {
    .validate_cbs_options(options)
  }
  method <- .cbs_cache_method(opts$trade_recovery, options)
  key <- .cache_key("cbs_built", NULL, method)
  full <- .cache_get(key, {
    pp_box <- new.env(parent = emptyenv())
    pp_box$primary_all <- .take_cached_cbs_primary_prod()
    cli::cli_h1("Building commodity balance sheets")
    build_commodity_balances(
      .cbs_pop_primary(pp_box),
      options = opts
    )
  })
  if (is.null(years)) {
    return(full)
  }
  dplyr::filter(full, .data$year %in% years)
}

# Fetch full-range primary production for the CBS build and immediately strip
# the ~1.5 GB `.cb_extracts` attribute from the cache slot so the passed-in
# handle is the sole reference and `.read_cbs()` can free it before
# `.cbs_extend_historical()` and `.fix_cbs()` run (whep#777).
.take_cached_cbs_primary_prod <- function() {
  pp <- .cached_cbs_primary_prod()
  .strip_cached_primary_extracts()
  pp
}

# The primary production the CBS chain is built on: the full range, for the
# same reason the CBS is (whep#833). Callers that pair a scoped CBS with its
# production take it from here too, so a session builds production once.
.cached_cbs_primary_prod <- function() {
  .cached_primary_prod(NULL)
}

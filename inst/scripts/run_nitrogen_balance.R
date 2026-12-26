# Driver for the gridded nitrogen balance (#446).
#
# build_nitrogen_balance() takes a `data` list of a dozen upstream inputs, and
# nothing in the repository assembled it. That is why the chain from the balance
# through the surplus, the boundary classification and the footprint had never
# run on real data, and why every test on that path is fixture-driven.
#
# This script is that assembly. It is deliberately STAGED and self-reporting
# rather than one call: each input is built independently, timed and recorded,
# so a machine missing one local surface gets a named blocker instead of an
# error thrown from somewhere inside the balance. Read the coverage table, then
# the blockers.
#
# Usage:
#   Rscript --no-init-file inst/scripts/run_nitrogen_balance.R [years] [resolution]
#
#   [years] accepts a single year (2010, default), a colon or hyphen range
#   (1961:2023, 1961-2023), or a comma-separated list (1961,1990,2010).
#   Multi-year runs share one continuous soil carbon march, one primary
#   production build, and one CBS / regime_production build across the series
#   (whep#1826).
#
#   NOT `--vanilla`: that implies `--no-environ`, so R never reads
#   `~/.Renviron` -- which is exactly where
#   agent-reference/build-verification-notes.md says every `WHEP_*` path
#   belongs, and the only place a working checkout may keep them (a `.Renviron`
#   at the repo root would hide the home one, whep#456). Run this way, the very
#   first stage that needs a raster died with "No WHEP_TYPE_CROPLAND_PATH input
#   available" on a machine where the variable was set. `--no-init-file` skips
#   the repo `.Rprofile`'s `devtools::load_all()` (this script loads the
#   package itself) while still reading the environment file.
#
#   WHEP_NBD_SKIP_HEAVY=1   skip the two multi-minute stages (the SOC carbon
#                           balance and the feed redistribution) to get a fast
#                           coverage report of everything else.
#   WHEP_NBD_OUT=<file.rds> save the coverage report, the synthetic N removed
#                           for want of a cropland cell, balance, surplus and
#                           boundary exceedance, so
#                           `validation/n_balance_gridded.R` can check them
#                           without re-running the assembly. For multi-year
#                           runs, writes one file per year (<stem>_<year>.rds,
#                           substituting `{year}` if present, or
#                           <dir>/nitrogen_balance_<year>.rds for a directory).
#   WHEP_NBD_MARCH_ROOT=<dir>
#                           also write each balance year into the
#                           year-partitioned gridded balance the SJOS-N driver
#                           reads (inst/scripts/run_sjos_nitrogen.R):
#                           <dir>/whep_n_balance_grid/year=<Y>/part.parquet
#                           and <dir>/whep_n_balance_run_manifest.json, with
#                           every stage's counted warnings and captured
#                           conditions (R/nbd_march.R, whep#1411). Grid
#                           resolution only. Under `WHEP_NBD_CARBON_MODE=continuous`
#                           (default), the shared carbon march writes per-year
#                           slices to <dir>/carbon_march/year=<Y>.parquet so a
#                           resumed run reuses both already-written balance
#                           years and cached carbon slices:
#                             WHEP_NBD_MARCH_ROOT=<dir> Rscript \
#                               --no-init-file \
#                               inst/scripts/run_nitrogen_balance.R \
#                               1961:2023 grid
#                           A root written from another commit, option set
#                           (including carbon_mode or carbon_spinup_start), or
#                           pre-built carbon table checksum is refused before
#                           anything is built.
#   WHEP_NBD_MARCH_FORCE=1  rebuild and replace years and cached carbon slices
#                           already written (clearing stale cache metadata and
#                           slices before rewriting).
#   WHEP_NBD_REGIME=yield_split|area_split|none
#                           rainfed/irrigated split of the balance rows
#                           (default yield_split; see build_nitrogen_balance()).
#   WHEP_NBD_SHARED_RATIO=separate|shared_from_carbon
#                           whether the carbon and nitrogen chains build their
#                           own regime yield ratios (`separate`, default,
#                           bit-for-bit identical to prior runs) or share ONE
#                           ratio table built on the carbon chain's crop-cell
#                           support (`shared_from_carbon`, whep#1537).
#   WHEP_NBD_UNCOVERED_RATIO=area_split|abort
#                           what to do under `yield_split` when a dual-regime
#                           cell-crop-year lacks a ratio (`area_split`,
#                           default, keeps equal densities/area share stamped
#                           `no_ratio`; `abort` fails loudly with
#                           `whep_regime_ratio_uncovered`, whep#1537).
#   WHEP_NBD_LEACHING=ipcc_fracleach|meisinger_drainage|fracleach_surplus|image_gnm
#                           leaching method (default `ipcc_fracleach`). Under
#                           `meisinger_drainage`, each year persists its
#                           end-of-year retained-nitrate pool atomically to
#                           <march_root>/retained_n_pool/year_<Y>.parquet (or a
#                           temp dir for multi-year runs without a march root)
#                           and year <Y> reads year_<Y-1>.parquet as
#                           `data$initial_retained_pool` (whep#1532). Under
#                           `ipcc_fracleach`, no pool state is read or written.
#   WHEP_NBD_UNSUPPORTED_FERTILIZER=drop|abort
#                           what to do with synthetic N of polities that have
#                           no cropland cell (default `drop`; see
#                           .nbd_drop_unsupported_fertilizer() below).
#   WHEP_NBD_HUMAN_N_BASIS=total|urban
#                           the human-population N term's population basis
#                           (build_human_n()'s `population_basis`). "total"
#                           (default) is the UN WPP total on HYDE's popc
#                           pattern (build_total_population_grid()) with the
#                           rate per inhabitant, and needs the WPP file
#                           read_wpp_population() caches; "urban" is HYDE's
#                           urban count with the rate per urban inhabitant.
#   WHEP_NBD_MANURE_METHOD=livestock_intake|faostat
#                           source of the three manure terms (default
#                           `livestock_intake`, the manure engine). `faostat`
#                           is the opt-in cross-check of build_n_inputs()'s
#                           `manure_method`; only then are the `manure` and
#                           `livestock_spatial` stages built (whep#1197).
#   WHEP_NBD_CELL_SUPPORT=year_aware|constant
#                           which cell support every country-keyed input is
#                           placed on (default `year_aware`; see
#                           .nbd_cell_polity() below).
#   WHEP_NBD_COMPONENT_POLICY=pool_missing|error|legacy_pool
#                           how spatialize_country_n_to_crops() handles crops
#                           lacking spatial support in partly represented CBS
#                           groups (default `pool_missing`: pools only
#                           `missing_component` spatial gaps with a warning
#                           while still aborting on mapping and target faults;
#                           see whep#1833).
#   WHEP_NBD_CARBON_MODE=continuous|rolling_30yr
#                           how the soil carbon balance is marched across
#                           years (whep#1826). `continuous` (default) runs ONE
#                           continuous build_carbon_balance() from
#                           (min(years) - 30) through max(years), caches
#                           per-year parquet slices under
#                           <march_root>/carbon_march/year=<Y>.parquet (or a
#                           temp dir when WHEP_NBD_MARCH_ROOT is unset), and
#                           reads one year at a time into
#                           build_nitrogen_balance(). For a single year this
#                           is identical to (year - 30):year. `rolling_30yr`
#                           preserves the legacy per-year (y - 30):y spin-up
#                           for sensitivity comparisons.
#   WHEP_NBD_CARBON_BALANCE_PATH=<path>
#                           optional path to a pre-built carbon balance (.rds,
#                           .parquet, or directory of per-year/block files) to
#                           reuse instead of running the SOC spin-up
#                           (Option 2 of whep#1826). Validated for year and
#                           required columns; aborts on mismatch and records
#                           `carbon_source = "prebuilt"`,
#                           `carbon_mode = "prebuilt"`, and content SHA-256
#                           checksums in the march identity and stage log.
#   WHEP_NBD_ISOLATE_BUILD=1|true
#                           run the heavy `primary_prod` and `cbs` builds in
#                           fresh callr subprocesses so their transient
#                           allocator pools (whep#777) return to the OS on
#                           exit (default `FALSE`, in-process).
#   ARROW_DEFAULT_MEMORY_POOL
#                           arrow's C++ memory pool (defaults to `"system"` in
#                           this driver when unset so arrow's ~1.5 GB mimalloc
#                           segments stay reclaimable rather than sitting
#                           under the gridded phase; whep#777). Set explicitly
#                           in the shell or `~/.Renviron` to override.
#   GLIBC_TUNABLES=glibc.malloc.mmap_threshold=131072
#                           optional shell-level glibc knob for in-process runs
#                           on Linux (glibc reads it before R starts, so
#                           `~/.Renviron` cannot set it; see `?whep_clear_cache`
#                           and `validation/README.md`).
#   WHEP_NBD_PRE1961_SYNTH=none|smil_2001
#                           how national synthetic fertiliser is obtained
#                           before 1961 (whep#1827). `none` (default, Policy
#                           18) reads only `faostat-fertilizer-nutrients` for
#                           the driven year, preserving the loud
#                           `whep_absent_input` abort before 1961. `smil_2001`
#                           uses `backcast_synthetic_n_smil()` (1913-1960 Smil
#                           2001 backcast; <1913 zero pre-Haber-Bosch) while
#                           keeping 1961+ FAOSTAT values untouched.
#   WHEP_NBD_PRE1950_POP=wpp|historical_panel
#                           national population level source before 1950
#                           (whep#1827). `wpp` (default, Policy 18) uses UN
#                           WPP 2024 only and preserves the loud
#                           `whep_total_population_uncovered` abort before
#                           1950. `historical_panel` passes
#                           `pop_source = "historical_panel"` to
#                           `build_total_population_grid()`, reading
#                           `read_population()` before 1950 and UN WPP from
#                           1950 onward.
#
# Requires the local surfaces (AGENTS.md, "Where input data comes from"):
#   WHEP_TYPE_CROPLAND_PATH   WHEP_GRIDDED_PASTURE_PATH
#   WHEP_HANI_DIR             WHEP_HYDE_DIR
# plus cached pins for production, fertiliser and the commodity balances.
# The year-aware cell support is read from the `polycell_support` pin. Under
# `constant`, `WHEP_POLITY_FRACTION_PATH` is only an override: the cell-polity
# crosswalk is WHEP-built and comes from the `spatialize-cell-polity-fraction`
# pin (whep#694).

# Default arrow to the system allocator before `pkgload::load_all()` loads the
# arrow namespace so parquet reads do not leave ~1.5 GB of unreclaimable
# mimalloc segments underneath the gridded phase (whep#777).
if (!nzchar(Sys.getenv("ARROW_DEFAULT_MEMORY_POOL"))) {
  Sys.setenv(ARROW_DEFAULT_MEMORY_POOL = "system")
}

suppressMessages(pkgload::load_all(".", quiet = TRUE))

.nbd_env_or <- function(name, default) {
  val <- trimws(Sys.getenv(name, unset = ""))
  if (nzchar(val)) val else default
}

.nbd_save_rds_atomic <- function(object, path) {
  out_dir <- dirname(path)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".nbd.", tmpdir = out_dir, fileext = ".rds")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  saveRDS(object, tmp)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Failed to write {.file {path}}.")
  }
  invisible(path)
}

NBD_SPINUP_YEARS <- 30L
args <- commandArgs(trailingOnly = TRUE)
year_spec <- if (length(args) >= 1L) args[[1L]] else "2010"
years <- whep:::.nbd_parse_years(year_spec)
multi_year <- length(years) > 1L
resolution <- if (length(args) >= 2L) args[[2L]] else "grid"
skip_heavy <- whep:::.nbd_parse_flag(
  Sys.getenv("WHEP_NBD_SKIP_HEAVY"),
  "WHEP_NBD_SKIP_HEAVY"
)
out_path <- Sys.getenv("WHEP_NBD_OUT")
march_root <- Sys.getenv("WHEP_NBD_MARCH_ROOT")
march_force <- whep:::.nbd_parse_flag(
  Sys.getenv("WHEP_NBD_MARCH_FORCE"),
  "WHEP_NBD_MARCH_FORCE"
)
unsupported_fertilizer <- rlang::arg_match0(
  .nbd_env_or("WHEP_NBD_UNSUPPORTED_FERTILIZER", "drop"),
  c("drop", "abort"),
  arg_nm = "WHEP_NBD_UNSUPPORTED_FERTILIZER"
)
human_n_basis <- rlang::arg_match0(
  .nbd_env_or("WHEP_NBD_HUMAN_N_BASIS", "total"),
  c("total", "urban"),
  arg_nm = "WHEP_NBD_HUMAN_N_BASIS"
)
manure_method <- rlang::arg_match0(
  .nbd_env_or("WHEP_NBD_MANURE_METHOD", "livestock_intake"),
  whep:::.ni_manure_methods(),
  arg_nm = "WHEP_NBD_MANURE_METHOD"
)
cell_support_mode <- rlang::arg_match0(
  .nbd_env_or("WHEP_NBD_CELL_SUPPORT", "year_aware"),
  c("year_aware", "constant"),
  arg_nm = "WHEP_NBD_CELL_SUPPORT"
)
component_policy <- rlang::arg_match0(
  .nbd_env_or("WHEP_NBD_COMPONENT_POLICY", "pool_missing"),
  whep:::.crop_component_policies(),
  arg_nm = "WHEP_NBD_COMPONENT_POLICY"
)
carbon_cfg <- whep:::.nbd_resolve_carbon_config(
  years,
  carbon_mode_env = Sys.getenv("WHEP_NBD_CARBON_MODE"),
  carbon_path_env = Sys.getenv("WHEP_NBD_CARBON_BALANCE_PATH"),
  spinup_years = NBD_SPINUP_YEARS
)
carbon_balance_path <- carbon_cfg$carbon_path
carbon_source <- carbon_cfg$carbon_source
carbon_mode <- carbon_cfg$carbon_mode
carbon_spinup_start <- carbon_cfg$carbon_spinup_start
isolate_build <- whep:::.nbd_parse_flag(
  Sys.getenv("WHEP_NBD_ISOLATE_BUILD"),
  "WHEP_NBD_ISOLATE_BUILD"
)
regime_ratio_policy <- whep:::.nbd_regime_ratio_policy()
uncovered_ratio <- whep:::.nbd_uncovered_ratio_policy()
pre1961_synth <- whep:::.nbd_pre1961_synth_policy()
pre1950_pop <- whep:::.nbd_pre1950_pop_policy()

# ---- staging ----------------------------------------------------------------

.nbd_log <- new.env(parent = emptyenv())
.nbd_log$rows <- list()

# Build one input, recording the outcome instead of aborting: a missing input is
# a fact to report, not a reason to lose the other twelve. Each stage's
# warnings and messages are captured rather than suppressed
# (.nbd_capture_conditions(), R/nbd_stage.R) so a noisy input cannot drown the
# coverage table below without also losing what it said -- see
# .nbd_print_conditions() (whep#1288).
nbd_stage <- function(label, expr, heavy = FALSE, detail = NA_character_) {
  if (heavy && skip_heavy) {
    .nbd_record(label, "skip", 0, NA_integer_, "WHEP_NBD_SKIP_HEAVY set")
    cli::cli_inform("skip {label}")
    return(NULL)
  }
  started <- proc.time()
  captured <- whep:::.nbd_capture_conditions(expr)
  elapsed <- round((proc.time() - started)[["elapsed"]], 1)
  counts <- captured[c("warnings", "messages")]
  if (inherits(captured$value, "error")) {
    .nbd_record(
      label,
      "FAIL",
      elapsed,
      NA_integer_,
      conditionMessage(captured$value),
      captured$conditions,
      counts,
      error_class = paste(class(captured$value), collapse = "|")
    )
    cli::cli_inform("{cli::col_red('FAIL')} {label} ({elapsed}s)")
    return(NULL)
  }
  .nbd_record(
    label,
    "ok",
    elapsed,
    .nbd_size(captured$value),
    detail,
    captured$conditions,
    counts
  )
  cli::cli_inform("{cli::col_green('ok')}   {label} ({elapsed}s)")
  captured$value
}

.nbd_record <- function(
  label,
  status,
  seconds,
  rows,
  detail,
  conditions = NULL,
  counts = NULL,
  error_class = NA_character_
) {
  row <- whep:::.nbd_stage_row(
    label,
    status,
    seconds,
    rows,
    detail,
    conditions,
    counts
  )
  row$error_class <- as.character(error_class)
  .nbd_log$rows[[length(.nbd_log$rows) + 1L]] <- row
}

# Run a stage once for a whole multi-year series (primary_prod, cbs, or the
# continuous carbon march) and capture its result, conditions, and any error so
# every year's coverage table records it consistently without rebuilding.
.nbd_run_series_stage <- function(
  label,
  expr,
  heavy = FALSE,
  detail = NA_character_
) {
  if (heavy && skip_heavy) {
    cli::cli_inform("skip {label} (series)")
    return(list(
      label = label,
      status = "skip",
      seconds = 0,
      detail = "WHEP_NBD_SKIP_HEAVY set",
      value = NULL,
      conditions = NULL,
      counts = NULL,
      error_class = NA_character_
    ))
  }
  started <- proc.time()
  captured <- whep:::.nbd_capture_conditions(expr)
  elapsed <- round((proc.time() - started)[["elapsed"]], 1)
  counts <- captured[c("warnings", "messages")]
  if (inherits(captured$value, "error")) {
    cli::cli_inform("{cli::col_red('FAIL')} {label} (series, {elapsed}s)")
    return(list(
      label = label,
      status = "FAIL",
      seconds = elapsed,
      detail = conditionMessage(captured$value),
      value = NULL,
      conditions = captured$conditions,
      counts = counts,
      error_class = paste(class(captured$value), collapse = "|")
    ))
  }
  cli::cli_inform("{cli::col_green('ok')}   {label} (series, {elapsed}s)")
  list(
    label = label,
    status = "ok",
    seconds = elapsed,
    detail = detail,
    value = captured$value,
    conditions = captured$conditions,
    counts = counts,
    error_class = NA_character_
  )
}

# Record a shared series stage into the current year's .nbd_log. On the first
# built year, carry the series build's elapsed seconds and captured conditions;
# on later years, mark it reused so warnings are neither lost nor double-counted.
.nbd_record_series_stage <- function(
  stage,
  value,
  first_year,
  reuse_detail,
  ok_detail = NULL
) {
  if (stage$status == "skip") {
    .nbd_record(stage$label, "skip", 0, NA_integer_, stage$detail)
    cli::cli_inform("skip {stage$label}")
    return(invisible(NULL))
  }
  if (stage$status == "FAIL") {
    .nbd_record(
      stage$label,
      "FAIL",
      if (first_year) stage$seconds else 0,
      NA_integer_,
      stage$detail,
      stage$conditions,
      stage$counts,
      error_class = stage$error_class
    )
    cli::cli_inform("{cli::col_red('FAIL')} {stage$label} (series failed)")
    return(invisible(NULL))
  }
  secs <- if (first_year) stage$seconds else 0
  det <- if (first_year) {
    if (!is.null(ok_detail)) ok_detail else stage$detail
  } else {
    reuse_detail
  }
  .nbd_record(
    stage$label,
    "ok",
    secs,
    .nbd_size(value),
    det,
    if (first_year) stage$conditions else NULL,
    if (first_year) stage$counts else NULL
  )
  cli::cli_inform("{cli::col_green('ok')}   {stage$label} ({secs}s)")
  invisible(value)
}

# Merge the upfront continuous carbon march's elapsed time and captured
# conditions into the first built year's `carbon_balance` stage row so no
# warning raised by build_carbon_balance() is lost in the manifest.
.nbd_merge_carbon_stage <- function(series_carbon) {
  n <- length(.nbd_log$rows)
  if (n == 0L || is.null(series_carbon) || series_carbon$status != "ok") {
    return(invisible(NULL))
  }
  row <- .nbd_log$rows[[n]]
  row$seconds <- round(row$seconds + series_carbon$seconds, 1)
  if (!is.null(series_carbon$counts)) {
    row$warnings <- as.integer(row$warnings + series_carbon$counts$warnings)
    row$messages <- as.integer(row$messages + series_carbon$counts$messages)
  }
  if (
    !is.null(series_carbon$conditions) && nrow(series_carbon$conditions) > 0L
  ) {
    row$conditions <- list(dplyr::bind_rows(
      series_carbon$conditions,
      row$conditions[[1L]]
    ))
  }
  .nbd_log$rows[[n]] <- row
  invisible(row)
}

# Printed after the coverage table (never before or inside a stage), so a
# stage's report stays visible without drowning that table -- the same
# trade-off the old suppression comment named, kept true instead of discarded.
# Warnings are rare enough per run (a handful, not one per row: see
# .ni_report_reallocated(), .ni_warn_stranded_dropped(),
# .warn_unclassified_feed()) to print in full; messages are listed the same
# way rather than only counted, because the number IS the report --
# ".ni_report_reallocated()" exists to say how much nitrogen moved.
.nbd_print_conditions <- function(report) {
  by_condition <- report |>
    dplyr::select("input", "conditions") |>
    tidyr::unnest("conditions")
  if (nrow(by_condition) == 0L) {
    return(invisible(NULL))
  }
  warned <- dplyr::filter(by_condition, .data$class == "warning")
  messaged <- dplyr::filter(by_condition, .data$class == "message")
  if (nrow(warned) > 0L) {
    cli::cli_h3("Warnings")
    for (i in seq_len(nrow(warned))) {
      cli::cli_alert_warning("{warned$input[i]}: {warned$message[i]}")
    }
  }
  if (nrow(messaged) > 0L) {
    cli::cli_h3("Messages")
    for (i in seq_len(nrow(messaged))) {
      cli::cli_alert_info("{messaged$input[i]}: {messaged$message[i]}")
    }
  }
  invisible(by_condition)
}

.nbd_size <- function(x) {
  if (is.data.frame(x)) {
    nrow(x)
  } else if (is.list(x)) {
    length(x)
  } else {
    NA_integer_
  }
}

# The crops table the whole NPP -> BNF -> residue chain descends from.
# .sci_crop_prod_wide() (R/soil_carbon_inputs.R) already reshapes primary
# production into exactly the columns calculate_crop_npp() wants, plus the
# Krausmann/HANPP regions, so it is reused rather than reimplemented.
.nbd_crops_table <- function(primary_prod, year) {
  whep:::.nbd_crops_table(primary_prod, year)
}

# Spread the national per-crop NPP chain onto cells.
#
# .n_inputs_bnf() and .n_inputs_recycling() read lon/lat off this table, and a
# crops table built from country production has neither. The chain is spread
# by the crop allocation the soil carbon inputs place the same crops by
# (R/crop_allocation.R, whep#1002): the spatialization engine's cell shares of
# each polity-crop, the fodder layer for fodder the engine leaves out, the
# polity's cropland for any other crop. Every extensive column is scaled by
# that share, so cell values sum back to the national ones. Per-hectare
# densities such as yield_dm_t_ha remain whole in every cell. The package's
# .n_npp_extensive_columns() retains main's explicit unit classification.
#
# METHOD NOTE: distributing NPP by harvested-area share is the same assumption
# the soil-carbon inputs make for the same crops, not a new one, but it is an
# assumption and belongs to the scientific sign-off for #446, not to this
# driver. What the driver owes is the arithmetic and the loss report below.
#
# The residual is polity-crops of polities with no cropland cell in the
# allocation, so nothing to spread onto. It is reported rather than silently
# absorbed.
#
# The allocation sits on the same cell support as every other input of the run
# (.nbd_cell_polity()): under `year_aware` the 1961 USSR's NPP lands on the
# cells that carry 228 in 1961. Under `constant` it is the carbon path's 2015
# snapshot, which has no cell for any dissolved union.
.nbd_grid_npp <- function(npp, allocation) {
  whep:::.nbd_grid_npp(npp, allocation)
}

# What the gridding could not place, as a share of the national total. A silent
# 0.1% is fine; a silent 30% would not be, and neither is distinguishable from
# an arithmetic error once it reaches the surplus.
.nbd_report_unspatialized <- function(npp, gridded) {
  for (column in intersect(c("crop_npp_n_t", "product_n_t"), names(npp))) {
    national <- sum(npp[[column]], na.rm = TRUE)
    placed <- sum(gridded[[column]], na.rm = TRUE)
    if (!is.finite(national) || national == 0) {
      next
    }
    lost <- (national - placed) / national
    cli::cli_inform(c(
      i = "{column}: {round(100 * lost, 3)}% not spatialized
           ({signif(national - placed, 3)} of {signif(national, 4)} t)."
    ))
  }
  invisible(NULL)
}

# The BNF input needs three columns the NPP chain does not produce, and which
# nothing in the package supplies: land_use, legumes_seeded and
# seeded_cover_crop_share. calculate_weed_bnf() aborts without them.
#
# land_use is not a choice here -- these rows are crop NPP, so "cropland".
#
# ASSUMPTION, for #446's scientific sign-off to replace: no seeded cover crops
# (legumes_seeded = 0, seeded_cover_crop_share = 0). That leaves weed BNF coming
# only from spontaneous weeds via calculate_weed_bnf()'s own land-use default,
# and it is deliberately the LOW end -- a wrong non-zero cover-crop share would
# inflate fixation and therefore the surplus, whereas zero can only understate
# it. It is not a claim that cover cropping is absent globally.
.nbd_bnf_input <- function(npp) {
  if (is.null(npp)) {
    return(NULL)
  }
  cli::cli_inform(c(
    "!" = "bnf_input: assuming no seeded cover crops (legumes_seeded = 0,
           seeded_cover_crop_share = 0). Weed BNF is a lower bound (#446)."
  ))
  npp |>
    dplyr::mutate(
      land_use = "cropland",
      legumes_seeded = 0,
      seeded_cover_crop_share = 0
    )
}

# Drop fertiliser for polities that have no cropland cell to spread it on.
#
# spatialize_country_n_to_crops() aborts rather than lose that nitrogen
# silently, which is right. This driver instead removes it before the balance,
# and records each dropped polity (per year and polity_code, tonnes N and share
# of global synthetic N) in the run's `unsupported_fertilizer` output table and
# in the `unsupported_fertilizer` row of `report`, both saved by WHEP_NBD_OUT.
# WHEP_NBD_UNSUPPORTED_FERTILIZER=abort refuses the run instead (whep#1196).
#
# What is removed depends on the cell support (WHEP_NBD_CELL_SUPPORT) and the
# current polycell support vintage, so read the live `unsupported_fertilizer`
# table of the run rather than a static snapshot (#1834).
.nbd_drop_unsupported_fertilizer <- function(
  fertilizer,
  primary_prod,
  year,
  cropland_ha = NULL,
  action = "drop"
) {
  out <- whep:::.nbd_drop_uncelled_fert(
    fertilizer,
    primary_prod,
    cropland_ha = cropland_ha,
    action = action
  )
  removed <- out$removed
  if (is.null(removed)) {
    return(out)
  }
  if (nrow(removed) > 0L) {
    cli::cli_inform(c(
      "!" = "Dropping {nrow(removed)} polit{?y/ies} with fertiliser but no
             cropland cell: {signif(sum(removed$synthetic_n_t), 4)} t,
             {signif(100 * sum(removed$share_of_global), 3)}% of {year}
             synthetic N. Codes: {removed$polity_code}.",
      i = "Recorded per code in the result's {.field unsupported_fertilizer}."
    ))
  }
  .nbd_record(
    "unsupported_fertilizer",
    if (nrow(removed) > 0L) "drop" else "ok",
    0,
    nrow(removed),
    if (nrow(removed) > 0L) {
      paste0(
        signif(sum(removed$synthetic_n_t), 4),
        " t synthetic N removed (",
        signif(100 * sum(removed$share_of_global), 3),
        "% of global); polity codes ",
        paste(removed$polity_code, collapse = ", ")
      )
    } else {
      NA_character_
    }
  )
  out
}

# The same rule for the FAOSTAT applied manure of the opt-in manure source
# (WHEP_NBD_MANURE_METHOD=faostat): polities with no crop share or no cropland
# cell cannot take it, spatialize_country_n_to_crops() would abort, and the
# removal is recorded as an `unsupported_manure` row of `report` under the
# same WHEP_NBD_UNSUPPORTED_FERTILIZER action.
.nbd_drop_unsupported_manure <- function(
  manure,
  primary_prod,
  cropland_ha,
  action = "drop"
) {
  out <- whep:::.nbd_drop_uncelled_manure(
    manure,
    primary_prod,
    cropland_ha,
    action = action
  )
  removed <- out$removed
  if (is.null(removed)) {
    return(out$manure)
  }
  .nbd_record(
    "unsupported_manure",
    if (nrow(removed) > 0L) "drop" else "ok",
    0,
    nrow(removed),
    if (nrow(removed) > 0L) {
      paste0(
        signif(sum(removed$manure_applied_n_t), 4),
        " t applied manure N removed (",
        signif(100 * sum(removed$share_of_global), 3),
        "% of global); polity codes ",
        paste(removed$polity_code, collapse = ", ")
      )
    } else {
      NA_character_
    }
  )
  out$manure
}

# The cell support every country-keyed input is placed on (whep#1196).
#
# `year_aware` (default) reads the polycell support at the driven year, so the
# cells carry the polity the grid holds that year: in 1961 the former-USSR
# cells carry 228, which is the code FAOSTAT reports the USSR's fertiliser and
# production under. The recorded mapping in build_cell_polity() handles the
# aggregates (Belgium-Luxembourg, Viet Nam, Yemen) and the folds (the Baltic
# SSRs, the 1991 successors), and an overlapping cell drops the polities with
# no national data from its share denominator, which is why the national codes
# are passed in. `polity_frac` is then the polity's share of the cell's
# measured land, as on the carbon path. Keyed on the matrix bucket, like the
# national tables, so Sudan's 206 has cells too.
#
# `constant` is the year-invariant crosswalk the driver used before, kept
# selectable so the two supports can be compared on the same run.
.nbd_cell_polity <- function(support, year, primary_prod, fertilizer) {
  if (support == "constant") {
    return(build_cell_polity())
  }
  build_cell_polity(
    area_key = "polity_area",
    year = year,
    reporting_areas = .nbd_reporting_areas(primary_prod, fertilizer)
  )
}

# The area codes carrying national data in the driven year: any positive
# production row, or positive synthetic nitrogen. Delegates to the package
# helper so both raw FAOSTAT and polity-keyed Smil backcast tables work
# identically (#1827).
.nbd_reporting_areas <- function(primary_prod, fertilizer) {
  whep:::.nbd_reporting_areas(primary_prod, fertilizer)
}

# What the support did, for the saved result: the polycells it removed from
# overlapping cells and the claimants it left sharing one.
.nbd_cell_support_report <- function(cell_polity, support) {
  list(
    method = support,
    deduplicated = attr(cell_polity, "deduplicated"),
    overlap_kept = attr(cell_polity, "overlap_kept")
  )
}

# The loss cascade's method set.
#
# build_nitrogen_balance()'s defaults are MANNER ammonia and the Meisinger
# drainage cascade. Both were ported from an earlier regional historical
# reconstruction and both need per-cell driver columns that nothing in the
# package produces globally yet (#359): MANNER wants `manner_fertiliser` plus
# soil pH, application rate, rainfall, irrigation, wind, technique, system,
# temperature and incorporation delay; Meisinger wants `drainage_mm` plus
# tillage, irrigation category, SOM share and C:N. The IPCC Tier 1
# alternatives are globally applicable by construction and are stamped into
# `method_nh3` / `method_leaching`, so a balance built this way says which it
# used.
#
# Their drivers are WHEP-built: with no `n_balance_drivers` or
# `n_balance_leaching_drivers` in `data`, build_nitrogen_balance() calls
# build_n_loss_drivers() on the split balance's own rows. Every row gets the
# IPCC 2019 wet/dry class of its cell, crop and water regime
# (build_cell_moisture_regime(): CRU climate on precipitation alone, the
# trailing 30-year window), says in `method_moisture_regime` how it was
# obtained, and `method_drivers` is "whep_built". That needs the grid split
# (WHEP_NBD_REGIME other than `none`) and grid resolution: a polity balance
# refuses to build drivers.
# WHEP_NBD_REGIME selects the rainfed/irrigated split (#1233):
# yield_split (default), area_split or none (the unsplit balance).
# WHEP_NBD_LEACHING selects the leaching method (default ipcc_fracleach;
# meisinger_drainage persists retained_n_pool/year_<Y>.parquet across years,
# whep#1532).
NBD_LOSS_METHODS <- list(
  nh3 = "ipcc",
  n2o = "ipcc2019",
  leaching = whep:::.nbd_leaching_method(),
  regime = .nbd_env_or("WHEP_NBD_REGIME", "yield_split"),
  uncovered_ratio = uncovered_ratio
)

# The harvest-removal surplus re-derived from the balance's own pre-loss
# columns. If this matches calculate_n_surplus() to floating point, the
# surplus this run reports is untouched by the loss drivers and by every loss
# method choice.
.nbd_check_surplus_is_lossfree <- function(surplus) {
  recomputed <- surplus$n_input_std_t -
    (surplus$prod_n_t + surplus$used_residue_n_t + surplus$grazed_weeds_n_t)
  gap <- max(abs(recomputed - surplus$surplus_n_t), na.rm = TRUE)
  cli::cli_inform(c(
    i = "Surplus recomputed from the pre-loss columns differs by
         {signif(gap, 3)} t N at worst, so no loss method or driver reaches
         it."
  ))
  invisible(gap)
}

# ---- 0. the balance root and shared series inputs ---------------------------

# Checked before anything is built, so a root holding another commit's or
# option set's years (including carbon_mode, carbon_spinup_start, or prebuilt
# carbon checksum) fails in seconds rather than after a two-hour build, and
# years the root already holds are skipped (whep#1411, whep#1826, whep#1863).
whep_state <- NULL
march_identity <- NULL
pending_years <- years
if (nzchar(march_root)) {
  whep_state <- whep:::.nbd_whep_state()
  march_identity <- whep:::.nbd_driver_march_identity(
    list(
      resolution = resolution,
      loss_methods = NBD_LOSS_METHODS,
      unsupported_fertilizer = unsupported_fertilizer,
      human_n_basis = human_n_basis,
      manure_method = manure_method,
      cell_support = cell_support_mode,
      component_policy = component_policy,
      skip_heavy = skip_heavy,
      carbon_source = carbon_source,
      carbon_mode = carbon_mode,
      carbon_spinup_start = carbon_spinup_start,
      carbon_path = if (nzchar(carbon_balance_path)) {
        carbon_balance_path
      } else {
        NULL
      },
      regime_ratio_policy = regime_ratio_policy,
      uncovered_ratio = uncovered_ratio,
      pre1961_synth = pre1961_synth,
      pre1950_pop = pre1950_pop
    ),
    whep_state = whep_state
  )
  already_written <- vapply(
    years,
    \(yr) {
      !march_force &&
        whep:::.nbd_driver_march_has_year(
          march_root,
          yr,
          march_identity,
          carbon_path = carbon_balance_path
        )
    },
    logical(1L)
  )
  for (yr in years[already_written]) {
    cli::cli_alert_success(
      "skip {yr}: already written to {.file {march_root}}"
    )
  }
  pending_years <- years[!already_written]
  if (length(pending_years) == 0L) {
    quit(save = "no", status = 0L)
  }
}

need_regime <- identical(resolution, "grid") &&
  !identical(NBD_LOSS_METHODS$regime, "none")

if (multi_year) {
  cli::cli_h1(
    "Nitrogen balance driver: {min(years)}-{max(years)} ({length(years)} years,
     {length(pending_years)} pending), resolution = {resolution},
     carbon_mode = {carbon_mode}"
  )
} else {
  cli::cli_h1(
    "Nitrogen balance driver: {years[[1L]]}, resolution = {resolution},
     carbon_mode = {carbon_mode}"
  )
}

# Build inputs shared across the requested series once: primary_prod, wide CBS
# + trimmed 1961-2023 regime_production, and (under carbon_mode = "continuous")
# ONE continuous soil-carbon march from (min(years) - NBD_SPINUP_YEARS) through
# max(years) persisted as per-year parquet slices so peak memory stays low and
# resumed runs reuse cached slices without recomputing (#1826, #1832).
cli::cli_h2("0. Shared series inputs")

series_pp <- .nbd_run_series_stage(
  "primary_prod",
  whep:::.nbd_run_isolated(
    whep:::.nbd_primary_prod,
    args = list(year = pending_years),
    isolate = isolate_build
  )
)
series_pp$value <- whep:::.nbd_strip_cb_extracts(series_pp$value)

series_cbs <- .nbd_run_series_stage(
  "cbs",
  whep:::.nbd_run_isolated(
    whep:::.nbd_cbs_with_regime_prod,
    args = list(year = pending_years, include_regime = need_regime),
    isolate = isolate_build
  ),
  heavy = TRUE
)
series_cbs_tbl <- if (!is.null(series_cbs$value)) {
  series_cbs$value$cbs
} else {
  NULL
}
series_cache <- new.env(parent = emptyenv())
series_cache$regime_production <- if (!is.null(series_cbs$value)) {
  series_cbs$value$regime_production
} else {
  NULL
}
series_cbs$value <- NULL

carbon_dir <- NULL
ephemeral_carbon_dir <- FALSE
series_carbon <- NULL
series_shared_ratio <- NULL
if (carbon_mode == "continuous") {
  if (nzchar(march_root)) {
    carbon_dir <- file.path(march_root, "carbon_march")
  } else {
    carbon_dir <- tempfile("whep_nbd_carbon_march_")
    ephemeral_carbon_dir <- TRUE
  }
}

use_retained_pool <- identical(NBD_LOSS_METHODS$leaching, "meisinger_drainage")
pool_root <- NULL
ephemeral_pool_root <- FALSE
if (use_retained_pool) {
  if (nzchar(march_root)) {
    pool_root <- march_root
  } else if (multi_year) {
    pool_root <- tempfile("whep_nbd_pool_march_")
    ephemeral_pool_root <- TRUE
  }
}

# ---- per-year balance assembly ----------------------------------------------

.nbd_run_year <- function(year, idx, total) {
  year_started <- proc.time()
  .nbd_log$rows <- list()
  first_year <- idx == 1L

  if (multi_year) {
    cli::cli_h1(
      "[{idx}/{total}] Year {year}, resolution = {resolution},
       carbon_mode = {carbon_mode}"
    )
  }

  # ---- 1. country statistics ------------------------------------------------

  cli::cli_h2("1. Country statistics")

  # Scoped to the driven year, like every other input. build_nitrogen_balance()
  # has no `years` argument -- it covers whatever span its inputs do -- so an
  # unscoped production table made it compare 2010 crop shares against country
  # totals for 2002-2023 and abort on every year that did not line up.
  primary_prod <- if (series_pp$status == "ok" && !is.null(series_pp$value)) {
    dplyr::filter(series_pp$value, .data$year == !!year)
  } else {
    NULL
  }
  .nbd_record_series_stage(
    series_pp,
    primary_prod,
    first_year = first_year,
    reuse_detail = "sliced from shared series primary_prod build"
  )
  # Same reason: the raw pin carries every year, and the synthetic-N country
  # totals derived from it must cover the same span as the crop shares. Under
  # WHEP_NBD_PRE1961_SYNTH=smil_2001, pre-1961 years use
  # backcast_synthetic_n_smil() (#1827).
  fertilizer <- nbd_stage(
    "fertilizer",
    whep:::.nbd_driver_fertilizer(
      year = year,
      pre1961_synth = pre1961_synth
    ),
    detail = if (year < 1961L && identical(pre1961_synth, "smil_2001")) {
      if (year < 1913L) "zero_pre_haber_bosch" else "smil_2001_backcast"
    } else {
      NA_character_
    }
  )

  # ---- 2. spatial and land surfaces -----------------------------------------

  cli::cli_h2("2. Spatial and land surfaces ({cell_support_mode} cell support)")

  # Built after the country statistics because the year-aware support needs the
  # codes that carry national data this year (.nbd_cell_polity()).
  cell_polity <- nbd_stage(
    "cell_polity",
    .nbd_cell_polity(cell_support_mode, year, primary_prod, fertilizer)
  )
  cell_support_report <- .nbd_cell_support_report(
    cell_polity,
    cell_support_mode
  )
  # The cell support the crop NPP and the livestock chain are placed on: the
  # heads, the grass ceiling, and the crop layer the manure is spread over
  # (whep#1300). One table for all of them, so a polity with cells for its
  # fertiliser has cells for its animals (the USSR in 1961), and a border cell's
  # animals and the hectares their manure lands on cannot be split between
  # polities differently. Under `year_aware` it is cell_polity above; under
  # `constant`, the carbon path's fixed 2015 polycell snapshot, as before
  # (.nbd_placement_support(), R/run_nitrogen_balance.R; whep#1320).
  cell_support <- nbd_stage(
    "cell_support",
    whep:::.nbd_placement_support(cell_support_mode, cell_polity)
  )
  # The gridded crop layer built once on the run's cell support (#1832):
  # reused by crop_allocation below and passed as data$regime_areas and
  # data$n_loss_driver_inputs$regime_areas so build_nitrogen_balance() does not
  # rerun the spatialization engine.
  regime_areas <- nbd_stage(
    "regime_areas",
    whep:::.sci_engine_crops(
      year,
      whep:::.normalize_carbon_support(cell_polity, "cell_polity")
    )
  )
  # The crop allocation every crop term of the run is placed by, derived from
  # regime_areas without rerunning the engine (R/crop_allocation.R, whep#1002):
  # the synthetic and FAOSTAT-manure spread, the crop NPP, BNF and recycling,
  # the manure crop layer and the land support's crop composition all read this
  # one table, the one the soil carbon inputs place the same crops by.
  crop_allocation <- nbd_stage(
    "crop_allocation",
    whep:::.nbd_alloc_from_layer(year, cell_polity, regime_areas)
  )
  # The livestock chain and the crop NPP sit on cell_support, which is
  # cell_polity under `year_aware`; under `constant` they need the allocation on
  # that support instead.
  placement_allocation <- if (identical(cell_support, cell_polity)) {
    crop_allocation
  } else {
    nbd_stage(
      "placement_allocation",
      whep:::.crop_allocation(
        year,
        whep:::.normalize_carbon_support(cell_support, "cell_support")
      )
    )
  }
  ag_land_support <- nbd_stage(
    "ag_land_support",
    build_ag_land_support(
      years = year,
      data = list(
        cell_polity = cell_polity,
        crop_allocation = crop_allocation,
        primary_prod = primary_prod
      )
    )
  )
  cropland_ha <- nbd_stage(
    "cropland_ha",
    whep:::.nbd_cropland_ha(ag_land_support)
  )

  fertilizer_support <- .nbd_drop_unsupported_fertilizer(
    fertilizer,
    primary_prod,
    year,
    cropland_ha,
    action = unsupported_fertilizer
  )
  fertilizer <- fertilizer_support$fertilizer
  unsupported_fertilizer_n <- fertilizer_support$removed

  # ---- 3. the crop NPP chain ------------------------------------------------

  cli::cli_h2("3. Crop NPP -> carbon/nitrogen -> BNF -> residue destinies")

  crops <- nbd_stage("crops", .nbd_crops_table(primary_prod, year))
  # No residue destinies here: the balance applies them itself, to
  # `npp_n_input` for the recycled residue (only the residue left on the field
  # returns to the soil) and to `residue_destiny_input` for the used, bedding
  # and burnt residue outputs, both with the one argument set given in
  # `nbd_data` below.
  # `.sci_crop_npp()` is the soil carbon chain's crop NPP: cereal straw and the
  # IPCC-lined non-cereals on the commodity balance's residue methods and rice
  # on paddy (whep#1519, whep#1609), so the recycled residue is the residue the
  # CBS books, and the regime split (`.rr_part_factors()`) evaluates the same
  # model.
  npp_national <- nbd_stage(
    "npp_n_input (national)",
    crops |> whep:::.sci_crop_npp() |> calculate_npp_carbon_nitrogen()
  )
  npp <- nbd_stage(
    "npp_n_input",
    .nbd_grid_npp(npp_national, placement_allocation)
  )
  # Reported here, not inside the stage: this compares npp_national and npp
  # AFTER both stages finish, so it can never be a condition either stage raises
  # for nbd_stage() to capture (whep#1288) -- there is nothing to catch until
  # both values already exist.
  if (!is.null(npp) && !is.null(npp_national)) {
    .nbd_report_unspatialized(npp_national, npp)
  }

  # ---- 4. upstream models ---------------------------------------------------

  cli::cli_h2("4. Upstream models")

  # The population the human-N term is generated from, on the selected basis.
  # The per-capita rate is chosen with it inside build_human_n(), so the two
  # cannot be mixed here. The total basis is levelled per polycell on the same
  # crosswalk the balance uses, and its coverage (held or interpolated HYDE
  # pattern, unplaced people) is kept for the saved result.
  urban_population <- NULL
  total_population <- NULL
  if (human_n_basis == "urban") {
    urban_population <- nbd_stage(
      "urban_population",
      read_hyde_population(years = year, variable = "urban")
    )
  } else {
    total_population <- nbd_stage(
      "total_population",
      whep:::.nbd_build_total_population(
        year = year,
        cell_polity = cell_polity,
        pop_source = pre1950_pop
      ),
      detail = if (year < 1950L && identical(pre1950_pop, "historical_panel")) {
        "pop_source = historical_panel"
      } else {
        NA_character_
      }
    )
  }
  total_population_coverage <- attr(total_population, "coverage")
  # nbd_stage() suppresses warnings, so say here what the total basis could not
  # place and whether the pattern was held, rather than lose it.
  if (!is.null(total_population_coverage)) {
    pattern <- if (length(total_population_coverage$held) > 0L) {
      paste("held at", total_population_coverage$held_at)
    } else {
      "exact or interpolated"
    }
    unplaced <- total_population_coverage$unplaced
    unmatched <- total_population_coverage$unmatched_hyde
    pop_src <- total_population_coverage$pop_source %||% "wpp"
    cli::cli_inform(c(
      i = "total population ({pop_src}): HYDE pattern {pattern};
           {signif(sum(unplaced$wpp_population), 4)} persons in
           {nrow(unplaced)} countr{?y/ies} not placed;
           {nrow(unmatched)} HYDE countr{?y/ies} without national level."
    ))
  }
  nhx <- nbd_stage("nhx", read_n_deposition("nhx", years = year))
  noy <- nbd_stage("noy", read_n_deposition("noy", years = year))
  # Marched, not single-year. build_carbon_balance() defaults to
  # `init = "own_equilibrium"`, which starts each land use at equilibrium with
  # its own inputs, so a single-year run has no history of land-use change or
  # input drift and emits near-zero soil nitrogen release (#1834).
  #
  # Under `carbon_mode = "continuous"` (default, #1826), ONE continuous march
  # from `(min(years) - NBD_SPINUP_YEARS):max(years)` was built and sliced to
  # per-year parquet files before the year loop, so every year of a series
  # shares one spin-up start and one pool history while each year loads only
  # its own slice. Under `carbon_mode = "rolling_30yr"`, each year runs its
  # own `(year - NBD_SPINUP_YEARS):year` march for sensitivity comparison.
  #
  # method_grazing: "whep" needs BOTH data$livestock_intake and data$excreta
  # for EVERY year the march covers, and refuses to run without them
  # (whep#1120, .gn_check_grazing_years()). FAOSTAT CBS begins at 1961, so
  # "lpjml" supplies grassland offtake across pre-1961 spin-up years and is
  # recorded in the output's method_grazing column.
  # Opt-in shared regime_ratio under WHEP_NBD_SHARED_RATIO=shared_from_carbon
  # (#1537): under rolling_30yr, build once on the year's carbon spin-up span
  # and pass the same table to build_carbon_balance() and
  # build_nitrogen_balance(); under continuous/prebuilt, reuse the series table.
  yr_shared_ratio <- NULL
  if (
    identical(regime_ratio_policy, "shared_from_carbon") &&
      need_regime
  ) {
    if (carbon_mode == "rolling_30yr") {
      yr_shared_ratio <- nbd_stage(
        "shared_regime_ratio",
        whep:::.nbd_build_shared_regime_ratio(
          years = seq.int(year - NBD_SPINUP_YEARS, year)
        ),
        heavy = FALSE,
        detail = paste0(
          "regime_ratio_policy = shared_from_carbon (",
          year - NBD_SPINUP_YEARS,
          ":",
          year,
          ")"
        )
      )
    } else if (!is.null(series_shared_ratio)) {
      yr_shared_ratio <- if (series_shared_ratio$status == "ok") {
        series_shared_ratio$value
      } else {
        NULL
      }
      .nbd_record_series_stage(
        series_shared_ratio,
        yr_shared_ratio,
        first_year = first_year,
        reuse_detail = "reused from shared series shared_regime_ratio build"
      )
    }
  }
  carbon_balance <- if (carbon_mode == "prebuilt") {
    nbd_stage(
      "carbon_balance",
      {
        cb <- whep:::.nbd_build_carbon_year(
          year = year,
          mode = "prebuilt",
          resolution = resolution,
          carbon_path = carbon_balance_path
        )
        cli::cli_inform(
          "carbon_source = prebuilt: loaded {nrow(cb)} row{?s} for {year} from
           {.file {carbon_balance_path}}."
        )
        cb
      },
      heavy = FALSE,
      detail = whep:::.nbd_prebuilt_carbon_detail(carbon_balance_path, year)
    )
  } else if (carbon_mode == "continuous") {
    if (series_carbon$status != "ok") {
      .nbd_record_series_stage(
        series_carbon,
        NULL,
        first_year = first_year,
        reuse_detail = NA_character_
      )
      NULL
    } else {
      cb_reused <- isTRUE(series_carbon$value$reused) || !first_year
      cb_detail <- paste0(
        "carbon_mode = continuous (spinup_start = ",
        carbon_spinup_start,
        if (cb_reused) "; cached slice)" else "; shared march)"
      )
      cb <- nbd_stage(
        "carbon_balance",
        whep:::.nbd_build_carbon_year(
          year = year,
          mode = "continuous",
          resolution = "grid",
          carbon_dir = carbon_dir
        ),
        heavy = FALSE,
        detail = cb_detail
      )
      if (first_year) {
        .nbd_merge_carbon_stage(series_carbon)
      }
      cb
    }
  } else {
    if (
      identical(regime_ratio_policy, "shared_from_carbon") &&
        need_regime &&
        is.null(yr_shared_ratio)
    ) {
      NULL
    } else {
      nbd_stage(
        "carbon_balance",
        whep:::.nbd_build_carbon_year(
          year = year,
          mode = "rolling_30yr",
          resolution = "grid",
          spinup_years = NBD_SPINUP_YEARS,
          method_grazing = "lpjml",
          regime_ratio = yr_shared_ratio,
          uncovered_ratio = uncovered_ratio
        ),
        heavy = TRUE,
        detail = paste0(
          "carbon_mode = rolling_30yr (",
          year - NBD_SPINUP_YEARS,
          ":",
          year,
          ")"
        )
      )
    }
  }
  # Wide CBS and trimmed 1961-2023 yield-bound production were built once for
  # the series above (optionally in an isolated subprocess, #777, #1832);
  # slice this year's CBS rows here and reuse regime_production unchanged.
  cbs <- if (series_cbs$status == "ok" && !is.null(series_cbs_tbl)) {
    dplyr::filter(series_cbs_tbl, .data$year == !!year)
  } else {
    NULL
  }
  .nbd_record_series_stage(
    series_cbs,
    cbs,
    first_year = first_year,
    reuse_detail = "sliced from shared series cbs build"
  )
  regime_production <- series_cache$regime_production
  # The realised feed intake behind the manure and grazed-forage terms, at the
  # grain the resolution needs (.n_livestock_intake(), R/n_balance_grid_manure.R).
  # At "grid" it is the local grain: national demand spread to cells by the
  # gridded heads on `cell_support`, so the manure lands on cells. National intake
  # carries no cell, and build_n_inputs(resolution = "grid") aborts on it with
  # "missing spatial keys" (whep#1300). At "polity" it is the national grain.
  livestock_intake <- if (!skip_heavy && is.null(cbs)) {
    NULL
  } else {
    nbd_stage(
      "livestock_intake",
      whep:::.n_livestock_intake(
        resolution,
        production = primary_prod,
        cbs = cbs,
        country_grid = cell_support
      ),
      heavy = TRUE
    )
  }
  # The crop layer that manure is spread over, on the same grain and support.
  manure_crops <- nbd_stage(
    "manure_crops",
    whep:::.n_manure_crop_layer(
      resolution,
      primary_prod,
      cell_support,
      placement_allocation
    )
  )
  # Outside the stage, which suppresses messages (see the NPP report above).
  if (!is.null(manure_crops) && resolution == "grid") {
    whep:::.n_report_unplaced_crop_area(
      whep:::.sci_manure_crop_layer(primary_prod),
      manure_crops
    )
  }

  # The FAOSTAT manure source's own inputs, built only when it is selected: under
  # the default they are neither built nor able to block the balance, and when it
  # is selected a failure in either is a blocker like any other used input.
  manure_stages <- whep:::.ni_manure_stages(manure_method)
  manure_inputs <- list()
  if ("manure" %in% manure_stages) {
    manure_inputs$manure <- nbd_stage(
      "manure",
      whep_read_file("faostat-emissions-livestock") |>
        dplyr::filter(as.integer(.data$Year) == year)
    ) |>
      .nbd_drop_unsupported_manure(
        primary_prod,
        cropland_ha,
        action = unsupported_fertilizer
      )
  }
  if ("livestock_spatial" %in% manure_stages) {
    manure_inputs$livestock_spatial <- nbd_stage(
      "livestock_spatial",
      whep:::.ni_read_livestock_spatial(year)
    )
  }

  # ---- 5. coverage and blockers ---------------------------------------------

  cli::cli_h2("5. Coverage")
  report <- dplyr::bind_rows(.nbd_log$rows)
  print(as.data.frame(report[, c("input", "status", "seconds", "rows")]))

  # The NPP chain must be GRIDDED: .n_inputs_bnf() and .n_inputs_recycling()
  # (R/n_balance_inputs.R) both read lon/lat off it. A crops table built from
  # country production has neither, so the balance cannot consume it however
  # complete the rest of the list is. This is checked explicitly because it is
  # the blocker most easily mistaken for a missing input.
  gridded_npp <- !is.null(npp) && all(c("lon", "lat") %in% names(npp))
  if (!is.null(npp) && !gridded_npp) {
    .nbd_record(
      "npp_n_input (gridded)",
      "FAIL",
      0,
      NA_integer_,
      paste(
        "NPP built from country production has no lon/lat.",
        ".n_inputs_bnf() and .n_inputs_recycling() require them, so gridded",
        "per-crop production is needed first (run_spatialize() /",
        "build_gridded_landuse())."
      )
    )
  }

  report <- dplyr::bind_rows(.nbd_log$rows)
  NBD_TOLERATED <- whep:::.nbd_tolerated_stages()
  gaps <- whep:::.nbd_carried_gaps(report, NBD_TOLERATED)
  if (nrow(gaps) > 0L) {
    cli::cli_h2("5b. Terms this run does NOT carry")
    for (i in seq_len(nrow(gaps))) {
      cli::cli_alert_warning("{gaps$input[i]} ({gaps$status[i]})")
      if (!is.na(gaps$detail[i])) {
        cli::cli_bullets(c(" " = gaps$detail[i]))
      }
    }
    gap_terms <- whep:::.nbd_gap_terms(gaps$input)
    cli::cli_alert_info(
      "The balance runs without them; its {gap_terms} term{?s} {?is/are} then
       zero, and every total below excludes {?it/them}."
    )
  }
  blockers <- whep:::.nbd_blocking_failures(report, NBD_TOLERATED)
  if (nrow(blockers) > 0L) {
    cli::cli_h2("Blockers")
    for (i in seq_len(nrow(blockers))) {
      cli::cli_alert_danger("{blockers$input[i]}")
      cli::cli_bullets(c(" " = blockers$detail[i]))
    }
    cli::cli_alert_info(
      "{nrow(blockers)} blocker{?s}; the balance is not attempted. See #446."
    )
    .nbd_print_conditions(report)
    if (nzchar(march_root)) {
      cli::cli_abort(
        "No {year} balance was built, so nothing was written to
         {.file {march_root}}.",
        class = "whep_nbd_march_no_balance"
      )
    }
    return(list(
      summary = tibble::tibble(
        year = year,
        status = "blocked",
        input_tg = NA_real_,
        surplus_tg = NA_real_,
        seconds = round((proc.time() - year_started)[["elapsed"]], 1)
      ),
      result = report
    ))
  }

  cli::cli_h2("6. Nitrogen balance")
  nbd_data <- list(
    cell_polity = cell_polity,
    crop_allocation = crop_allocation,
    ag_land_support = ag_land_support,
    cropland_ha = cropland_ha,
    primary_prod = primary_prod,
    fertilizer = whep:::.nbd_fertilizer_for_balance(
      fertilizer,
      pre1961_synth = pre1961_synth,
      year = year
    ),
    # No `primary_residues` here: the residue recycling comes from
    # `npp_n_input` (.ni_stream_inputs()). `manure` enters only through
    # `manure_inputs` below, when WHEP_NBD_MANURE_METHOD selects the FAOSTAT
    # source; by default the manure terms come from `livestock_intake`
    # (#1197).
    manure_method = manure_method,
    # The residue of `npp` is split once into what stays on the field (the
    # recycled residue N) and what leaves it (used, bedding and burnt
    # residue N), both with these arguments; they are the package defaults,
    # written out so a run states them. The rainfed/irrigated split
    # re-evaluates each part's residue and root at the part's yield from
    # split_regime_yield(), never from `npp`'s `yield_dm_t_ha`, the national
    # crop's yield, which .nbd_grid_npp() carries to every cell unscaled.
    npp_n_input = npp,
    recycling_residue_basis = "residue_soil_returned",
    residue_destiny_method = "recovery_regional",
    residue_destiny_recovery = "wirsenius",
    residue_bedding_fraction = 0,
    bnf_input = .nbd_bnf_input(npp),
    residue_destiny_input = npp,
    carbon_balance = carbon_balance,
    livestock_intake = livestock_intake,
    # build_livestock_nutrient_flows() needs the land surface its manure is
    # spread over as well as the intake. manure_crops is the harvested-area
    # layer build_soil_carbon_inputs() gives it (.sci_manure_crop_layer()),
    # spread onto cell_support at "grid" so it meets the cell intake.
    gridded = list(crops = manure_crops),
    # The default allocation cap, "potential_uptake", needs a precomputed
    # crop_n_cap that this crops layer does not carry. build_soil_carbon_
    # inputs() hits the same wall and answers it with "fixed_ceiling", so
    # use that here too: the manure entering the nitrogen balance is then
    # allocated exactly as the manure entering the carbon balance, rather
    # than the two disagreeing about the same animals. A method choice, and
    # one for #446's sign-off to confirm.
    methods = list(allocation = list(cap_method = "fixed_ceiling")),
    # Non-item nitrogen whose own cell carries no cropland. build_human_n()
    # returns the nitrogen its transport step could not deliver AT THE
    # SOURCE CELL, and on the 2010 global grid (urban basis) 1985 of those
    # cells hold no cropland: 38,425 t of 4.02 Mt, enough to abort the whole
    # assembly under the default "abort" rule. "reallocate_drop" keeps the mass
    # on the polity's other cropland cells -- the same rule the synthetic path
    # already applies to a crop with no pattern cell -- and discards only what
    # no polity can carry at all: 51 rows, 834 t N, 0.021% of human N, in
    # polities with population and no cropland anywhere in the year. Refusing a
    # global build over that is disproportionate; losing it unremarked is what
    # the guard exists to prevent, so the rule is named and the cost printed.
    # Recorded in method_unsupported.
    method_unsupported = "reallocate_drop",
    component_policy = component_policy,
    human_n_population_basis = human_n_basis,
    urban_population = urban_population,
    total_population = total_population,
    nhx = nhx,
    noy = noy
  ) |>
    c(manure_inputs)

  # Built here rather than inside build_nitrogen_balance() so the input
  # streams can be reported before the balance runs.
  n_inputs <- nbd_stage(
    "n_inputs",
    build_n_inputs(resolution = resolution, data = nbd_data)
  )
  if (!is.null(n_inputs)) {
    by_stream <- n_inputs |>
      dplyr::summarise(
        tg_n = sum(.data$n_input_t, na.rm = TRUE) / 1e6,
        .by = "fert_type"
      ) |>
      dplyr::arrange(dplyr::desc(.data$tg_n))
    print(as.data.frame(by_stream))
  }
  # The balance would rebuild the inputs itself from the same `data`, so a
  # failure here is a failure there: say so once instead of paying for it twice.
  if (is.null(n_inputs)) {
    failure <- dplyr::last(dplyr::bind_rows(.nbd_log$rows))
    cli::cli_h2("6b. Why the balance did not run")
    cli::cli_inform(c(x = "{failure$detail}"))
  }
  if (!is.null(n_inputs) && need_regime && is.null(regime_production)) {
    regime_production <- nbd_stage(
      "regime_production",
      whep:::.nbd_run_isolated(
        whep:::.nbd_regime_prod,
        isolate = isolate_build
      )
    )
    if (!is.null(regime_production)) {
      series_cache$regime_production <- regime_production
    }
  }
  initial_retained_pool <- if (
    !is.null(n_inputs) && use_retained_pool && !is.null(pool_root)
  ) {
    whep:::.nbd_read_retained_pool(
      pool_root,
      year,
      march_root = if (nzchar(march_root)) march_root else NULL,
      identity = march_identity
    )
  } else {
    NULL
  }
  if (!is.null(initial_retained_pool)) {
    cli::cli_inform(
      "retained_n_pool: loaded {nrow(initial_retained_pool)} key{?s} from year
       {year - 1L}."
    )
  }
  balance <- if (is.null(n_inputs)) {
    NULL
  } else {
    nbd_stage(
      "nitrogen_balance",
      build_nitrogen_balance(
        methods = NBD_LOSS_METHODS,
        resolution = resolution,
        # No driver tables: the balance builds them (method_drivers), reusing
        # the already-built regime_areas and trimmed regime_production layers so
        # neither the crop engine nor primary production reruns (#1832).
        data = whep:::.nbd_balance_data(
          nbd_data,
          n_inputs,
          regime_areas,
          regime_production = regime_production,
          initial_retained_pool = initial_retained_pool,
          regime_ratio = whep:::.nbd_slice_regime_ratio(yr_shared_ratio, year)
        )
      )
    )
  }
  # The whole point of the driver is this stage, so when it fails say why here
  # rather than leaving the reason in a column of the coverage table nobody
  # prints. Section 5's blocker list runs before this stage exists.
  if (is.null(balance) && !is.null(n_inputs)) {
    failure <- dplyr::last(dplyr::bind_rows(.nbd_log$rows))
    cli::cli_h2("6b. Why the balance did not run")
    cli::cli_inform(c(x = "{failure$detail}"))
  }
  surplus <- NULL
  exceedance <- NULL
  input_tg <- NA_real_
  surplus_tg <- NA_real_
  if (!is.null(balance)) {
    cli::cli_h2("7. Surplus and plausibility")
    surplus <- nbd_stage("n_surplus", calculate_n_surplus(balance))
  }
  if (!is.null(surplus)) {
    .nbd_check_surplus_is_lossfree(surplus)
    input_tg <- sum(balance$n_input_std_t, na.rm = TRUE) / 1e6
    surplus_tg <- sum(surplus$surplus_n_t, na.rm = TRUE) / 1e6
    cli::cli_inform("standard N input:  {round(input_tg, 1)} Tg N/yr")
    cli::cli_inform("harvest-removal surplus: {round(surplus_tg, 1)} Tg N/yr")
    if (input_tg < 50 || input_tg > 300) {
      cli::cli_warn(
        "Outside the 50-300 Tg N/yr range a global agricultural nitrogen
         input should sit in. Treat the chain as wrong before treating the
         world as surprising (#446 step 3)."
      )
    }
    # The boundary surface is not read for you: build_n_boundary_exceedance()
    # takes both sides and refuses with "Both actual pressure and its boundary
    # surface are required" when either is missing. `land_use = "ara"` matches
    # the cropland support this balance is built on, and the reference year is
    # fixed at 2010 by the deposited surface itself.
    critical <- nbd_stage(
      "critical_n_surplus",
      read_critical_n(
        var = "critical_n_surplus",
        threshold = "mi",
        land_use = "ara"
      )
    )
    exceedance <- nbd_stage(
      "n_boundary_exceedance",
      build_n_boundary_exceedance(
        surplus = surplus,
        critical = critical,
        land_use = "ara",
        resolution = "cell",
        actual_year = year,
        critical_reference_year = 2010L
      )
    )
  }
  if (!is.null(exceedance)) {
    cli::cli_h2("8. Boundary exceedance")
    print(utils::head(as.data.frame(exceedance), 3))
    totals <- whep:::.nbd_exceedance_totals(exceedance)
    cli::cli_inform("Tg N/yr, summed over cells:")
    print(as.data.frame(totals))
  }
  cli::cli_h2("9. Not attempted")
  cli::cli_alert_warning(
    "classify_sjos_n() and build_sjos_n_footprint() are no longer blocked by
     #1025 (fixed by fdcdf7e2), but need inputs this driver does not build:
     a country-resolution exceedance, a nourishment axis from
     build_food_supply() (data$cbs_food), and either an IO model
     (build_io_model()) or pre-traced footprint flows. See
     build_sjos_nitrogen() for the full composition (#446)."
  )
  final_report <- dplyr::bind_rows(.nbd_log$rows)
  .nbd_print_conditions(final_report)
  result <- list(
    year = year,
    resolution = resolution,
    carbon_source = carbon_source,
    carbon_mode = carbon_mode,
    carbon_spinup_start = carbon_spinup_start,
    regime_ratio_policy = regime_ratio_policy,
    uncovered_ratio = uncovered_ratio,
    pre1961_synth = pre1961_synth,
    pre1950_pop = pre1950_pop,
    human_n_population_basis = human_n_basis,
    total_population_coverage = total_population_coverage,
    report = final_report,
    unsupported_fertilizer = unsupported_fertilizer_n,
    cell_support = cell_support_report,
    balance = balance,
    surplus = surplus,
    exceedance = exceedance
  )
  year_out_path <- whep:::.nbd_out_path_for_year(
    out_path,
    year,
    multi_year = multi_year
  )
  if (nzchar(year_out_path)) {
    .nbd_save_rds_atomic(result, year_out_path)
    cli::cli_alert_success("Saved to {.file {year_out_path}}.")
  }
  # Aborts when the balance stage failed, so a span loop stops on that year
  # instead of moving past a year it never wrote. Under meisinger_drainage,
  # persist retained_n_pool/year_<Y>.parquet atomically before updating the
  # manifest so a manifest year never lacks its pool state (#1532).
  if (nzchar(march_root)) {
    if (use_retained_pool && !is.null(balance)) {
      whep:::.nbd_write_retained_pool(march_root, year, balance)
    }
    whep:::.nbd_write_march_year(
      march_root,
      year,
      balance,
      final_report,
      march_identity
    )
    cli::cli_alert_success("Wrote {year} to {.file {march_root}}.")
  } else if (use_retained_pool && !is.null(pool_root) && !is.null(balance)) {
    whep:::.nbd_write_retained_pool(pool_root, year, balance)
  }
  list(
    summary = tibble::tibble(
      year = year,
      status = if (!is.null(balance)) "ok" else "failed",
      input_tg = round(input_tg, 2),
      surplus_tg = round(surplus_tg, 2),
      seconds = round((proc.time() - year_started)[["elapsed"]], 1)
    ),
    result = if (multi_year) NULL else result
  )
}

series_summaries <- list()
last_result <- NULL
tryCatch(
  {
    if (
      identical(regime_ratio_policy, "shared_from_carbon") &&
        need_regime &&
        carbon_mode != "rolling_30yr"
    ) {
      ratio_years <- if (carbon_mode == "continuous") {
        carbon_cfg$plan$march_years
      } else {
        pending_years
      }
      series_shared_ratio <- .nbd_run_series_stage(
        "shared_regime_ratio",
        whep:::.nbd_build_shared_regime_ratio(years = ratio_years),
        heavy = FALSE,
        detail = paste0(
          "regime_ratio_policy = shared_from_carbon (",
          min(ratio_years),
          ":",
          max(ratio_years),
          ")"
        )
      )
    }
    if (carbon_mode == "continuous") {
      series_carbon <- .nbd_run_series_stage(
        "carbon_balance",
        whep:::.nbd_ensure_continuous_carbon(
          years = years,
          carbon_dir = carbon_dir,
          resolution = "grid",
          spinup_years = NBD_SPINUP_YEARS,
          method_grazing = "lpjml",
          force = march_force,
          whep_state = whep_state %||% whep:::.nbd_whep_state(),
          regime_ratio = if (
            !is.null(series_shared_ratio) &&
              identical(series_shared_ratio$status, "ok")
          ) {
            series_shared_ratio$value
          } else {
            NULL
          },
          regime_ratio_policy = if (need_regime) {
            regime_ratio_policy
          } else {
            "separate"
          },
          uncovered_ratio = uncovered_ratio
        ),
        heavy = TRUE
      )
      whep:::.nbd_check_series_carbon(series_carbon)
      if (series_carbon$status == "ok") {
        reused <- isTRUE(series_carbon$value$reused)
        cli::cli_inform(
          "continuous carbon march ({carbon_spinup_start}:{max(years)}):
           {if (reused) 'reused cached slices from' else 'wrote per-year slices to'}
           {.file {carbon_dir}}."
        )
      }
    }
    # Release full-span CBS build cache slots (`cbs_built*`, `cbs_wide*`)
    # before the gridded per-year loop whenever no per-year `rolling_30yr`
    # carbon march needs them, while keeping `primary_prod` cached for
    # `.sci_engine_crops()` (whep#777).
    if (!isolate_build && carbon_mode != "rolling_30yr") {
      whep:::.clear_cbs_cache()
      gc(verbose = FALSE, full = TRUE)
    }
    n_pending <- length(pending_years)
    for (idx in seq_len(n_pending)) {
      yr <- pending_years[[idx]]
      out_yr <- .nbd_run_year(yr, idx, n_pending)
      series_summaries[[idx]] <- out_yr$summary
      if (!multi_year) {
        last_result <- out_yr$result
      }
      rm(out_yr)
      gc(verbose = FALSE)
    }
  },
  finally = {
    if (
      ephemeral_carbon_dir && !is.null(carbon_dir) && dir.exists(carbon_dir)
    ) {
      unlink(carbon_dir, recursive = TRUE)
    }
    if (ephemeral_pool_root && !is.null(pool_root) && dir.exists(pool_root)) {
      unlink(pool_root, recursive = TRUE)
    }
  }
)

if (multi_year) {
  series_summary <- dplyr::bind_rows(series_summaries)
  cli::cli_h1("Series summary ({min(years)}-{max(years)}, {carbon_mode})")
  print(as.data.frame(series_summary))
  invisible(series_summary)
} else {
  invisible(last_result)
}

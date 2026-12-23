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
#   Rscript --no-init-file inst/scripts/run_nitrogen_balance.R [year] [resolution]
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
#                           without re-running the assembly.
#   WHEP_NBD_MARCH_ROOT=<dir>
#                           also write the balance as one year of the
#                           year-partitioned gridded balance the SJOS-N driver
#                           reads (inst/scripts/run_sjos_nitrogen.R):
#                           <dir>/whep_n_balance_grid/year=<Y>/part.parquet
#                           and <dir>/whep_n_balance_run_manifest.json, with
#                           every stage's counted warnings and captured
#                           conditions (R/nbd_march.R, whep#1411). Grid
#                           resolution only. A year already written is
#                           skipped, so a span is a loop that resumes where
#                           it stopped:
#                             for y in $(seq 1961 2023); do
#                               WHEP_NBD_MARCH_ROOT=<dir> Rscript \
#                                 --no-init-file \
#                                 inst/scripts/run_nitrogen_balance.R $y grid \
#                                 || break
#                             done
#                           A root written from another commit or option set
#                           is refused before anything is built.
#   WHEP_NBD_MARCH_FORCE=1  rebuild and replace a year already written.
#   WHEP_NBD_REGIME=yield_split|area_split|none
#                           rainfed/irrigated split of the balance rows
#                           (default yield_split; see build_nitrogen_balance()).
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
#   WHEP_NBD_CARBON_BALANCE_PATH=<path>
#                           optional path to a pre-built carbon balance (.rds,
#                           .parquet, or directory of per-year/block files) to
#                           reuse instead of running the 31-year SOC spin-up
#                           (Option 2 of whep#1826). Validated for year and
#                           required columns; aborts on mismatch and records
#                           `carbon_source = "prebuilt"` in the march identity
#                           and stage log.
#   WHEP_NBD_ISOLATE_BUILD=1|true
#                           run the heavy `primary_prod` and `cbs` builds in
#                           fresh callr subprocesses so their transient
#                           allocator pools (~19 GB, whep#777) return to the OS
#                           on exit (default `FALSE`, in-process).
#
# Requires the local surfaces (AGENTS.md, "Where input data comes from"):
#   WHEP_TYPE_CROPLAND_PATH   WHEP_GRIDDED_PASTURE_PATH
#   WHEP_HANI_DIR             WHEP_HYDE_DIR
# plus cached pins for production, fertiliser and the commodity balances.
# The year-aware cell support is read from the `polycell_support` pin. Under
# `constant`, `WHEP_POLITY_FRACTION_PATH` is only an override: the cell-polity
# crosswalk is WHEP-built and comes from the `spatialize-cell-polity-fraction`
# pin (whep#694).

suppressMessages(pkgload::load_all(".", quiet = TRUE))

args <- commandArgs(trailingOnly = TRUE)
year <- as.integer(if (length(args) >= 1L) args[[1L]] else "2010")
resolution <- if (length(args) >= 2L) args[[2L]] else "grid"
skip_heavy <- nzchar(Sys.getenv("WHEP_NBD_SKIP_HEAVY"))
out_path <- Sys.getenv("WHEP_NBD_OUT")
march_root <- Sys.getenv("WHEP_NBD_MARCH_ROOT")
march_force <- nzchar(Sys.getenv("WHEP_NBD_MARCH_FORCE"))
unsupported_fertilizer <- rlang::arg_match0(
  Sys.getenv("WHEP_NBD_UNSUPPORTED_FERTILIZER", "drop"),
  c("drop", "abort"),
  arg_nm = "WHEP_NBD_UNSUPPORTED_FERTILIZER"
)
human_n_basis <- rlang::arg_match0(
  Sys.getenv("WHEP_NBD_HUMAN_N_BASIS", "total"),
  c("total", "urban"),
  arg_nm = "WHEP_NBD_HUMAN_N_BASIS"
)
manure_method <- rlang::arg_match0(
  Sys.getenv("WHEP_NBD_MANURE_METHOD", "livestock_intake"),
  whep:::.ni_manure_methods(),
  arg_nm = "WHEP_NBD_MANURE_METHOD"
)
cell_support_mode <- rlang::arg_match0(
  Sys.getenv("WHEP_NBD_CELL_SUPPORT", "year_aware"),
  c("year_aware", "constant"),
  arg_nm = "WHEP_NBD_CELL_SUPPORT"
)
component_policy <- rlang::arg_match0(
  Sys.getenv("WHEP_NBD_COMPONENT_POLICY", "pool_missing"),
  whep:::.crop_component_policies(),
  arg_nm = "WHEP_NBD_COMPONENT_POLICY"
)
carbon_balance_path <- trimws(Sys.getenv("WHEP_NBD_CARBON_BALANCE_PATH"))
carbon_source <- if (nzchar(carbon_balance_path)) "prebuilt" else "built"
isolate_build <- whep:::.nbd_parse_flag(
  Sys.getenv("WHEP_NBD_ISOLATE_BUILD"),
  "WHEP_NBD_ISOLATE_BUILD"
)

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
# production row, or positive synthetic nitrogen. Both tables are already on
# the polity bucket the support is keyed on.
.nbd_reporting_areas <- function(primary_prod, fertilizer) {
  produced <- primary_prod |>
    dplyr::filter(is.finite(.data$value), .data$value > 0) |>
    dplyr::pull("area_code")
  fertilised <- whep:::.synthetic_n_country(fertilizer) |>
    dplyr::filter(.data$synthetic_n_t > 0) |>
    dplyr::pull("area_code")
  sort(unique(as.integer(c(produced, fertilised))))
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
NBD_LOSS_METHODS <- list(
  nh3 = "ipcc",
  n2o = "ipcc2019",
  leaching = "ipcc_fracleach",
  regime = Sys.getenv("WHEP_NBD_REGIME", "yield_split")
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

# ---- 0. the balance root ----------------------------------------------------

# Checked before anything is built, so a root holding another commit's or
# option set's years fails in seconds rather than after a two-hour build, and
# a year the root already holds is skipped (whep#1411).
march_identity <- NULL
if (nzchar(march_root)) {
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
      carbon_source = carbon_source
    )
  )
  if (
    !march_force &&
      whep:::.nbd_march_has_year(march_root, year, march_identity)
  ) {
    cli::cli_alert_success(
      "skip {year}: already written to {.file {march_root}}"
    )
    quit(save = "no", status = 0L)
  }
}

# ---- 1. country statistics --------------------------------------------------

cli::cli_h1("Nitrogen balance driver: {year}, resolution = {resolution}")
cli::cli_h2("1. Country statistics")

# Scoped to the driven year, like every other input. build_nitrogen_balance()
# has no `years` argument -- it covers whatever span its inputs do -- so an
# unscoped production table made it compare 2010 crop shares against country
# totals for 2002-2023 and abort on every year that did not line up.
primary_prod <- nbd_stage(
  "primary_prod",
  whep:::.nbd_run_isolated(
    whep:::.nbd_primary_prod,
    args = list(year = year),
    isolate = isolate_build
  )
)
primary_prod <- whep:::.nbd_strip_cb_extracts(primary_prod)
# Same reason: the raw pin carries every year, and the synthetic-N country
# totals derived from it must cover the same span as the crop shares.
fertilizer <- nbd_stage(
  "fertilizer",
  whep_read_file("faostat-fertilizer-nutrients") |>
    dplyr::filter(as.integer(.data$Year) == year)
)

# ---- 2. spatial and land surfaces -------------------------------------------

cli::cli_h2("2. Spatial and land surfaces ({cell_support_mode} cell support)")

# Built after the country statistics because the year-aware support needs the
# codes that carry national data this year (.nbd_cell_polity()).
cell_polity <- nbd_stage(
  "cell_polity",
  .nbd_cell_polity(cell_support_mode, year, primary_prod, fertilizer)
)
cell_support_report <- .nbd_cell_support_report(cell_polity, cell_support_mode)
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

# ---- 3. the crop NPP chain ---------------------------------------------------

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

# ---- 4. upstream models ------------------------------------------------------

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
    build_total_population_grid(
      years = year,
      data = list(cell_polity = cell_polity)
    )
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
  cli::cli_inform(c(
    i = "total population: HYDE pattern {pattern};
         {signif(sum(unplaced$wpp_population), 4)} persons in
         {nrow(unplaced)} countr{?y/ies} not placed."
  ))
}
nhx <- nbd_stage("nhx", read_n_deposition("nhx", years = year))
noy <- nbd_stage("noy", read_n_deposition("noy", years = year))
# Marched, not single-year. build_carbon_balance() defaults to
# `init = "own_equilibrium"`, which starts each land use at equilibrium with
# its own inputs, so a single-year run has no history of land-use change or
# input drift and emits near-zero soil nitrogen release (#1834). Marching for
# NBD_SPINUP_YEARS before the driven year builds pool history before slicing
# to the driven year; re-measuring the converged spin-up length and sharing a
# single carbon march across multi-year series is tracked in #1826.
NBD_SPINUP_YEARS <- 30L
#
# Marched over the spin-up, then SLICED to the driven year, like every other
# input. build_nitrogen_balance() has no `years` argument, so a whole marched
# balance handed to it makes .n_inputs_som() emit thirty-one years of soil
# mineralization against a land support built for one -- thirty years of it
# then has no support row at all, is dropped by the allocation join, and takes
# the mass check down with it. That would have hidden the very factor this
# spin-up removes: the source mass reaching the guard would be the whole span's
# nitrogen, not the driven year's.
#
# method_grazing: "whep" needs BOTH data$livestock_intake and data$excreta
# for EVERY year the march covers, and refuses to run without them
# (whep#1120, .gn_check_grazing_years()). This driver cannot supply that
# today: the "livestock_intake" stage below builds it for the single driven
# year only, AFTER this stage runs, not for the whole
# (year - NBD_SPINUP_YEARS):year span the carbon march needs. Even a driver
# that built it for every marched year would still be bounded: FAOSTAT's
# commodity balances, which livestock_intake descends from, begin at 1961
# (get_wide_cbs()), so "whep" could never serve a spin-up that reaches before
# it. "lpjml" needs neither input -- LPJmL's own livestock module supplies
# the grassland offtake instead -- and is recorded in the output's
# method_grazing column, so a balance built this way says so.
carbon_balance <- if (carbon_source == "prebuilt") {
  nbd_stage(
    "carbon_balance",
    {
      cb <- whep:::.nbd_read_prebuilt_carbon(
        carbon_balance_path,
        year = year,
        resolution = resolution
      )
      cli::cli_inform(
        "carbon_source = prebuilt: loaded {nrow(cb)} row{?s} for {year} from
         {.file {carbon_balance_path}}."
      )
      cb
    },
    heavy = FALSE,
    detail = paste0("carbon_source = prebuilt (", carbon_balance_path, ")")
  )
} else {
  nbd_stage(
    "carbon_balance",
    build_carbon_balance(
      resolution = "grid",
      years = (year - NBD_SPINUP_YEARS):year,
      method_grazing = "lpjml"
    ) |>
      dplyr::filter(.data$year == !!year),
    heavy = TRUE
  )
}
# Wide CBS built separately so WHEP_NBD_ISOLATE_BUILD can isolate its ~19 GB
# transient allocator footprint in a child process (whep#777). When a regime
# split will run, the same child trims the 1961-2023 yield-bound production
# slice (~50 MB) from the full primary production CBS already built so
# build_nitrogen_balance() never rebuilds primary production in-process
# (#1832).
need_regime <- identical(resolution, "grid") &&
  !identical(NBD_LOSS_METHODS$regime, "none")
cbs_state <- new.env(parent = emptyenv())
cbs <- nbd_stage(
  "cbs",
  {
    cbs_out <- whep:::.nbd_run_isolated(
      whep:::.nbd_cbs_with_regime_prod,
      args = list(year = year, include_regime = need_regime),
      isolate = isolate_build
    )
    cbs_state$regime_production <- cbs_out$regime_production
    cbs_out$cbs
  },
  heavy = TRUE
)
regime_production <- cbs_state$regime_production
rm(cbs_state)
primary_prod <- whep:::.nbd_strip_cb_extracts(primary_prod)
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

# ---- 5. coverage and blockers -------------------------------------------------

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
# build_n_inputs() answers a NULL carbon_balance with an EMPTY
# som_mineralization term, not an error (.n_inputs_som()), so a run without
# it is a partial balance rather than a failed one. carbon_balance stays
# tolerated for two reasons that hold today, independent of #1025: it is the
# driver's heaviest stage -- minutes of runtime, a 537 MB LPJmL pin, and
# every gridded LUH2/HWSD/climate reader build_carbon_balance() touches --
# and its own stream already treats "nothing to report" as a real
# observation rather than only a symptom: .n_inputs_som() keeps
# son_change_kgn_ha > 0 rows only (R/n_balance_inputs.R), so a cell-year with
# no net mineralization contributes zero whether carbon_balance ran or not.
# livestock_intake is different and is NO LONGER tolerated: #1025, which made
# get_wide_cbs() unreachable, was fixed by fdcdf7e2, and the chain has since
# run to completion (whep#1289), so a failure now is a real defect, not an
# expected gap, and must block the balance rather than silently zero-filling
# the manure and intake terms.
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
  invisible(report)
} else {
  cli::cli_h2("6. Nitrogen balance")
  nbd_data <- list(
    cell_polity = cell_polity,
    crop_allocation = crop_allocation,
    ag_land_support = ag_land_support,
    cropland_ha = cropland_ha,
    primary_prod = primary_prod,
    fertilizer = fertilizer,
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
          regime_production = regime_production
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
  # classify_sjos_n() takes a country-resolution exceedance (this driver only
  # builds "cell", one step finer) and a nourishment axis --
  # normalize_nourishment() over build_food_supply()'s output, which needs
  # data$cbs_food, the commodity balances reshaped to food, and this driver
  # does not build. build_sjos_n_footprint() takes the same
  # country-resolution exceedance plus either a build_io_model() result or
  # pre-traced data$fp_flows, and this driver builds neither: an IO model
  # needs bilateral trade and supply-use tables over every traced year, a
  # separate, heavier build than the single-year balance above. Neither
  # function is blocked by #1025 any more -- that was fixed by fdcdf7e2 --
  # the gap is that this driver's scope (build_nitrogen_balance()'s inputs
  # for one year) stops short of theirs; the full composition is
  # build_sjos_nitrogen(), which this script does not call. Say so rather
  # than leaving the last two steps of #446 silently unattempted.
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
    human_n_population_basis = human_n_basis,
    total_population_coverage = total_population_coverage,
    report = final_report,
    unsupported_fertilizer = unsupported_fertilizer_n,
    cell_support = cell_support_report,
    balance = balance,
    surplus = surplus,
    exceedance = exceedance
  )
  if (nzchar(out_path)) {
    saveRDS(result, out_path)
    cli::cli_alert_success("Saved to {.file {out_path}}.")
  }
  # Aborts when the balance stage failed, so a span loop stops on that year
  # instead of moving past a year it never wrote.
  if (nzchar(march_root)) {
    whep:::.nbd_write_march_year(
      march_root,
      year,
      balance,
      final_report,
      march_identity
    )
    cli::cli_alert_success("Wrote {year} to {.file {march_root}}.")
  }
  invisible(result)
}

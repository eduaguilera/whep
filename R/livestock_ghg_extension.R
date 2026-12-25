#' Build the livestock greenhouse-gas emissions extension.
#'
#' @description
#' Aggregate per-animal IPCC livestock emissions into a footprint extension
#' keyed by `(year, polity_code, item_cbs_code)`, expressed in kilograms of
#' carbon-dioxide equivalent (CO2e). This bridges the cohort-level emissions
#' pipeline ([calculate_livestock_emissions()]) to the input-output grain used
#' by [build_io_model()] and [compute_footprint()], exactly like
#' [build_grassland_land_extension()] does for land.
#'
#' Live-animal head counts come from [get_primary_production()], are bridged to
#' IPCC species with [prepare_livestock_emissions()], and the resulting enteric
#' and manure emissions are converted to CO2e and summed back to the
#' live-animal commodity sector (`item_cbs_code`, e.g. 961 for non-dairy
#' cattle), which is itself a sector in [build_io_model()].
#'
#' Two IPCC tiers are available, selected with `tier`:
#' - `1` (default): Tier 1 regional emission factors (IPCC 2019). It needs only
#'   species, country and head counts, so it is complete for every country in
#'   [get_primary_production()]. It covers enteric and manure **methane** and
#'   manure **N2O** (direct and indirect, from default per-head nitrogen
#'   excretion rates).
#' - `2`: Tier 2 cohort energy balance (IPCC 2019). It derives enteric CH4 and
#'   manure N2O from a per-animal energy and nitrogen balance, for finer
#'   resolution, but requires cohort weight and diet inputs. It covers cattle,
#'   buffalo, sheep and goats; swine, poultry, horses, mules and asses and
#'   camels, for which the IPCC suggests Tier 1, take Tier 1 by default (see
#'   `tier2_uncovered` under `options`), so their sectors show
#'   `"IPCC_2019_Tier1"` in `method_manure_ch4`. Rows that still cannot be
#'   resolved (missing diet data) are dropped with a warning rather than
#'   entering the footprint as `NA`. Its per-head enteric
#'   and manure emissions now sit in the same range as the Tier 1 regional
#'   factors. Tier 1 remains the default because it is complete for every
#'   country in [get_primary_production()], whereas Tier 2 needs cohort and
#'   diet inputs.
#'
#' The CO2e conversion uses 100-year global warming potentials selected with
#' `gwp`:
#' - `"ar6"` (default): IPCC AR6 (2021) Table 7.15, biogenic CH4 = 27,
#'   N2O = 273.
#' - `"ar5"`: IPCC AR5 (2013), CH4 = 28, N2O = 265 (no climate-carbon
#'   feedback).
#' - `"ar4"`: IPCC AR4 (2007), CH4 = 25, N2O = 298.
#'
#' `options` is handed to [calculate_livestock_emissions()] unchanged, so the
#' manure engine's method levers (which half of the manure-management table is
#' read and how it is keyed, and which methane conversion factor table is read
#' at which climate zone) are selectable from here too; passing none takes the
#' engine's own defaults, so this entry point publishes what the engine does.
#' `mms_shares`, `mms_region` and `ef3_source` bite at both tiers and
#' `enteric_ef_source` at Tier 1; the `tier = 1` default
#' here is unaffected by `mcf_source` and by the climate options, because Tier
#' 1 manure CH4 comes from regional emission factors rather than a
#' climate-zone MCF and both reach the MCF on the Tier 2 path only. Whichever
#' choice each row took is recorded in `method_mms` and `method_manure_ch4`,
#' which the extension carries into its own output.
#'
#' @param tier IPCC tier, `1` (default) or `2`.
#' @param gwp 100-year global warming potential standard, `"ar6"` (default),
#'   `"ar5"` or `"ar4"`.
#' @param method_diet How Tier 2 resolves each herd's `diet_quality`, which
#'   sets DE% and so gross energy, enteric CH4, volatile solids and nitrogen
#'   excretion at once. `"per_cell_feed"` (default) derives it from the feed
#'   mix of the cell the herd is in; `"national_feed"` from the country's own
#'   mix; `"uniform_medium"` assumes the IPCC `"Medium"` diet for every herd.
#'   The gridded rung is the default because WHEP resolves a diet per cell and
#'   a diet varies within a country, so a national mix is a coarsening and an
#'   assumed Medium is coarser still. Both remain selectable. The assumption is
#'   never chosen implicitly, and the rung used is recorded in `method_ghg`.
#'   Ignored at Tier 1, whose emission factors carry no diet dimension.
#' @inheritParams manure_engine_options
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `primary_prod` (the [get_primary_production()] output) and, for Tier 2
#'   with either feed-derived diet, `feed_intake` (the
#'   `get_feed_intake(format = "cbs")` output). `primary_prod` falls back to its
#'   reader when absent; `feed_intake` does not, because [get_feed_intake()]
#'   rebuilds the whole feed allocation and would silently turn this extension
#'   into an hours-long build. Supply it, or choose
#'   `method_diet = "uniform_medium"`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (livestock emissions in kilograms CO2e), `method_ghg` (the
#'   chosen tier and GWP standard, e.g. `"IPCC_2019_Tier1_AR6"`), `method_mms`
#'   and `method_manure_ch4` (the manure-engine choices the summed rows took,
#'   `NA` when nothing reached the manure engine), plus the polity columns
#'   below.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_livestock_ghg_extension(example = TRUE)
build_livestock_ghg_extension <- function(
  tier = 1,
  gwp = c("ar6", "ar5", "ar4"),
  method_diet = c("per_cell_feed", "national_feed", "uniform_medium"),
  options = list(),
  data = list(),
  example = FALSE
) {
  tier <- .check_ghg_tier(tier)
  gwp <- match.arg(gwp)
  method_diet <- rlang::arg_match(method_diet)
  # Validated here so an unknown or misspelled option aborts before the
  # primary-production read, not minutes later inside the manure engine.
  .manure_options(options)
  if (isTRUE(example)) {
    return(.example_ghg_extension())
  }

  primary_prod <- if (is.null(data$primary_prod)) {
    get_primary_production()
  } else {
    data$primary_prod
  }
  primary_prod <- .ensure_polity_key(primary_prod) |>
    dplyr::select(-dplyr::any_of(c("area_code", "polity_area_code")))

  primary_prod |>
    .livestock_emissions_by_sector(
      tier,
      method_diet,
      data$feed_intake,
      options
    ) |>
    .ghg_co2e_extension(tier, gwp, method_diet) |>
    .attach_polity_label_meta() |>
    whep_carry_access(primary_prod, data$feed_intake)
}

# Run the cohort emissions pipeline, expanding to cohorts only for Tier 2 so
# Tier 1 stays at the lighter species grain. The IO-grain keys (year,
# polity_code, item_cbs_code) are carried through unchanged.
#
# Tier 2 needs a diet before it can solve its energy balance, and it no longer
# invents one: the requested rung of the diet ladder is applied here, on the
# same national grain the extension reports on. Tier 1 needs none.
.livestock_emissions_by_sector <- function(
  primary_prod,
  tier,
  method_diet,
  feed_intake,
  options = list()
) {
  if (tier != 2L) {
    prepared <- prepare_livestock_emissions(
      primary_prod,
      expand_cohorts = FALSE
    )
    return(calculate_livestock_emissions(
      prepared,
      tier = tier,
      options = options
    ))
  }
  if (method_diet != "uniform_medium" && is.null(feed_intake)) {
    cli::cli_abort(c(
      "Tier 2 with {.arg method_diet} {.val {method_diet}} needs a
       feed-intake table.",
      i = "Pass it as {.code data$feed_intake}, e.g. from
           {.code get_feed_intake(format = \"cbs\")} -- which rebuilds the whole
           feed allocation and is not read for you, because that would turn this
           extension into an hours-long build without saying so.",
      i = "Or select {.val uniform_medium} to assume the IPCC {.val Medium}
           diet explicitly."
    ))
  }
  primary_prod |>
    prepare_livestock_emissions(expand_cohorts = TRUE) |>
    .resolve_diet_quality(method_diet, feed_intake) |>
    calculate_livestock_emissions(tier = tier, options = options)
}

# Convert enteric + manure CH4 (and Tier 2 manure N2O) to CO2e with the chosen
# GWP100 factors, then sum to (year, polity_code, item_cbs_code).
.ghg_co2e_extension <- function(emissions, tier, gwp, method_diet = NULL) {
  emissions <- .ensure_polity_key(emissions)
  .check_emission_keys(emissions)
  factors <- .ghg_gwp_factors(gwp)
  ch4 <- .sum_emission_cols(
    emissions,
    paste0(c("enteric_ch4_tier", "manure_ch4_tier"), tier)
  )
  n2o <- .sum_emission_cols(emissions, "manure_n2o_total")
  co2e <- ch4 * factors[["ch4"]] + n2o * factors[["n2o"]]
  .warn_dropped_ghg(co2e, emissions, tier)

  keep <- !is.na(co2e)
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      impact_u = numeric(),
      method_ghg = character(),
      method_mms = character(),
      method_manure_ch4 = character()
    )
    return(whep_carry_access(empty, emissions))
  }

  yr <- as.integer(emissions[["year"]][keep])
  pol <- as.character(emissions[["polity_code"]][keep])
  item <- as.integer(emissions[["item_cbs_code"]][keep])
  dt <- data.table::data.table(
    year = yr,
    polity_code = pol,
    item_cbs_code = item,
    value = co2e[keep]
  )
  agg <- dt[,
    .(impact_u = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  n_grp <- nrow(agg)
  mms_vec <- .fep_collapse_ghg_method(emissions, "method_mms", keep, dt, n_grp)
  ch4_vec <- .fep_collapse_ghg_method(
    emissions,
    "method_manure_ch4",
    keep,
    dt,
    n_grp
  )

  pos <- agg[["impact_u"]] > 0
  n_out <- sum(pos)
  out <- tibble::new_tibble(
    list(
      year = agg[["year"]][pos],
      polity_code = agg[["polity_code"]][pos],
      item_cbs_code = agg[["item_cbs_code"]][pos],
      impact_u = agg[["impact_u"]][pos],
      method_ghg = rep.int(.ghg_method_label(tier, gwp, method_diet), n_out),
      method_mms = mms_vec[pos],
      method_manure_ch4 = ch4_vec[pos]
    ),
    nrow = n_out
  )
  whep_carry_access(out, emissions)
}

# Collapse a character method column to one sorted "|"-joined label per
# (year, polity_code, item_cbs_code) group via GForce min/max on integer codes,
# avoiding per-group R evaluation when every row in a group shares one label.
.fep_collapse_ghg_method <- function(emissions, col, keep, dt, n_grp) {
  if (!rlang::has_name(emissions, col)) {
    return(rep.int(NA_character_, n_grp))
  }
  vals <- as.character(emissions[[col]][keep])
  non_na <- !is.na(vals)
  if (!any(non_na)) {
    return(rep.int(NA_character_, n_grp))
  }
  u_vals <- sort(unique(vals[non_na]))
  if (length(u_vals) == 1L && all(non_na)) {
    return(rep.int(u_vals, n_grp))
  }
  code <- data.table::chmatch(vals, u_vals)
  code_lo <- data.table::fcoalesce(code, 2147483647L)
  code_hi <- data.table::fcoalesce(code, 0L)
  work <- data.table::data.table(
    year = dt[["year"]],
    polity_code = dt[["polity_code"]],
    item_cbs_code = dt[["item_cbs_code"]],
    fep_lo = code_lo,
    fep_hi = code_hi
  )
  lo_dt <- work[,
    lapply(.SD, min),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "fep_lo"
  ]
  lo_agg <- lo_dt[["fep_lo"]]
  hi_agg <- work[,
    lapply(.SD, max),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "fep_hi"
  ][["fep_hi"]]

  out <- rep.int(NA_character_, n_grp)
  single <- hi_agg > 0L & lo_agg == hi_agg
  if (any(single)) {
    out[single] <- u_vals[lo_agg[single]]
  }
  mixed <- which(hi_agg > 0L & lo_agg < hi_agg)
  if (length(mixed) > 0L) {
    key_cols <- c("year", "polity_code", "item_cbs_code")
    row_g <- vctrs::vec_match(
      as.data.frame(dt)[key_cols],
      as.data.frame(lo_dt)[key_cols]
    )
    in_mixed <- row_g %in% mixed & non_na
    by_g <- split(code[in_mixed], row_g[in_mixed])
    for (g_str in names(by_g)) {
      g <- as.integer(g_str)
      out[g] <- paste(u_vals[sort(unique(by_g[[g_str]]))], collapse = "|")
    }
  }
  out
}

# Row-wise sum of the requested emission columns. An absent column now aborts:
# it used to contribute zero, so a renamed or dropped emission column would
# quietly remove a whole gas from the footprint while every total still
# reconciled. Both tiers produce all three columns (Tier 1 manure N2O writes
# into the same `manure_n2o_total`), so nothing legitimately arrives without
# them. An NA within a present column still propagates, so unresolved rows can
# be detected and dropped rather than silently zeroed.
.sum_emission_cols <- function(emissions, cols) {
  missing <- setdiff(cols, names(emissions))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "Livestock emissions are missing column{?s}: {.field {missing}}.",
      i = "An absent emission column is a missing gas, not a zero one."
    ))
  }
  Reduce(`+`, lapply(cols, function(col) emissions[[col]]))
}

# IPCC 100-year global warming potentials (kg CO2e per kg gas).
.ghg_gwp_factors <- function(gwp) {
  switch(
    gwp,
    ar6 = c(ch4 = 27, n2o = 273),
    ar5 = c(ch4 = 28, n2o = 265),
    ar4 = c(ch4 = 25, n2o = 298)
  )
}

# Tier 1 emission factors carry no diet dimension, so only the Tier 2 label
# records which rung of the diet ladder produced the numbers.
.ghg_method_label <- function(tier, gwp, method_diet = NULL) {
  label <- paste0("IPCC_2019_Tier", tier, "_", toupper(gwp))
  if (tier != 2L || is.null(method_diet)) {
    return(label)
  }
  paste0(label, "_diet_", method_diet)
}

.warn_dropped_ghg <- function(co2e, emissions, tier) {
  n_na <- sum(is.na(co2e))
  if (n_na == 0L) {
    return(invisible())
  }

  systematic_species <- .species_with_no_tier_coefs(co2e, emissions)
  n_systematic <- sum(
    is.na(co2e) & emissions$species_gen %in% systematic_species
  )
  n_partial <- n_na - n_systematic

  if (length(systematic_species) > 0L) {
    demonstrative <- if (length(systematic_species) == 1L) "this" else "these"
    cli::cli_warn(c(
      "!" = "Dropping {n_systematic} livestock row{?s} for
        {.val {systematic_species}}: no Tier {tier} coefficients exist for
        {demonstrative} species.",
      "i" = "This is a systematic gap (the whole species has no matching
        coefficient row), not a missing-data one -- Tier 1 (the package
        default) still covers {demonstrative} species."
    ))
  }

  if (n_partial > 0L) {
    cli::cli_warn(c(
      "!" = "Dropping {n_partial} livestock row{?s} with unresolved emissions.",
      "i" = "These rows lack the cohort or diet inputs the Tier 2 energy
        balance needs."
    ))
  }
}

# Species where EVERY row lacking co2e is missing (as opposed to some rows of
# a species resolving fine and others not, which points to a per-row data gap
# rather than a species entirely absent from the tier's coefficient tables).
.species_with_no_tier_coefs <- function(co2e, emissions) {
  if (!rlang::has_name(emissions, "species_gen")) {
    return(character())
  }
  sp <- emissions[["species_gen"]]
  na_mask <- is.na(co2e)
  u_na <- unique(sp[na_mask])
  if (length(u_na) == 0L) {
    return(character())
  }
  has_ok <- unique(sp[!na_mask])
  u_sp <- unique(sp)
  u_sp[u_sp %in% u_na & !(u_sp %in% has_ok)]
}

.check_ghg_tier <- function(tier) {
  if (
    !is.numeric(tier) ||
      length(tier) != 1L ||
      is.na(tier) ||
      !tier %in% c(1, 2)
  ) {
    cli::cli_abort("{.arg tier} must be 1 or 2.")
  }
  as.integer(tier)
}

.check_emission_keys <- function(emissions) {
  keys <- c("year", "polity_code", "item_cbs_code")
  missing <- keys[!keys %in% names(emissions)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Livestock emissions input is missing required column{?s}:
      {.field {missing}}."
    )
  }
}

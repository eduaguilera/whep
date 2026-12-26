# LPJmL grass-availability method (grass_method = "lpjml").
#
# Reads managed-grassland net primary production from pinned LPJmL-derived
# artifacts by default, or from an explicitly supplied finished LPJmL run. It
# converts NPP to grazable above-ground dry-matter availability: the supply
# ceiling that feeds allocation. Availability is the PRODUCTION flux (pft_npp),
# not the realised grazing off-take (uptakec / pft_harvestc) which is instead
# the intake-validation target (Herrero 2013 ~2.3 Pg DM).

#' Build grazable grass availability.
#'
#' Wrapper for the grass forage supply ceiling that feeds allocation. The
#' `lpjml` method reads pinned LPJmL-derived managed-grassland net primary
#' production/availability unless custom artifact data, a custom artifact path,
#' or `run_dir` points to local inputs.
#'
#' @param method Grass-availability method; currently `"lpjml"`.
#' @param ... Passed to [build_grass_availability_lpjml()].
#' @return A tibble of grass availability with a `method_grass` column
#'   recording the method used.
#' @export
#' @examples
#' build_grass_availability(method = "lpjml", example = TRUE)
build_grass_availability <- function(
  method = "lpjml",
  ...
) {
  method <- rlang::arg_match(method)
  out <- switch(
    method,
    lpjml = build_grass_availability_lpjml(...)
  )
  out$method_grass <- rep.int(method, nrow(out))
  out
}

#' Build grazable grass availability from an LPJmL run.
#'
#' Reads managed-grassland net primary production/availability (the LPJmL
#' grassland CFT) from the pinned WHEP artifact by default. Pass
#' `availability` or `availability_path` to use a custom already-derived
#' artifact; pass `run_dir` to read a finished local LPJmL run instead and
#' convert NPP to grazable above-ground dry-matter availability, the forage
#' supply ceiling for feed allocation. Availability is the production flux, not
#' the realised grazing off-take (the off-take is the intake-validation target,
#' not the supply).
#'
#' @param run_dir Path to the LPJmL run output directory holding `pft_npp.nc`
#'   and `cftfrac.nc` (the `scenario_*` output folder). If unset, the pinned
#'   `lpjml-grass-availability` artifact is used.
#' @param years Integer vector of calendar years to read.
#' @param first_year First calendar year of the run's output time axis.
#' @param shares Accessibility and conversion parameters from
#'   [grass_access_shares()].
#' @param example If `TRUE`, return a small fixture instead of reading a run.
#' @param availability Optional already-derived grass availability tibble/data
#'   frame. Takes precedence over pinned data and `run_dir`.
#' @param availability_path Optional path to an already-derived grass
#'   availability artifact (`.parquet`, `.csv`, or `.rds`). Takes precedence over
#'   pinned data and `run_dir`.
#' @return A tibble with `lon`, `lat`, `year`, `grass_npp_gc_m2`,
#'   `grass_avail_dm_t_ha` and `grass_avail_dm_t`.
#' @export
#' @examples
#' build_grass_availability_lpjml(example = TRUE)
build_grass_availability_lpjml <- function(
  run_dir = NULL,
  years = NULL,
  first_year = NULL,
  shares = grass_access_shares(),
  example = FALSE,
  availability = NULL,
  availability_path = NULL
) {
  if (example) {
    return(.example_grass_avail_lpjml())
  }
  if (!is.null(availability) || !is.null(availability_path)) {
    if (!is.null(run_dir)) {
      cli::cli_abort(
        "Use either a custom availability artifact or {.arg run_dir}, not both."
      )
    }
    return(.read_custom_grass_avail(
      availability,
      availability_path,
      years,
      shares
    ))
  }
  if (!.has_path(run_dir)) {
    return(.read_pin_grass_avail(years, shares))
  }
  rlang::check_installed("ncdf4", "to read the LPJmL run.")
  # Force the default-argument promise here, not lazily inside dplyr's
  # data-masked mutate (forcing it there is unstable).
  force(shares)
  npp <- .read_lpjml_grass_npp(run_dir, years, first_year)
  dm_ha <- .lpjml_grass_to_dm(npp$grass_npp_gc_m2, shares)
  tibble::new_tibble(
    list(
      lon = npp$lon,
      lat = npp$lat,
      year = npp$year,
      grass_npp_gc_m2 = npp$grass_npp_gc_m2,
      grass_avail_dm_t_ha = dm_ha,
      grass_avail_dm_t = dm_ha * npp$cell_area_ha
    ),
    nrow = nrow(npp)
  )
}

#' Accessibility and conversion parameters for grazable grass availability.
#'
#' @description
#' Build the validated parameter list passed to
#' [build_grass_availability_lpjml()] to convert whole-plant LPJmL grassland net
#' primary production (`pft_npp`, g C m-2 yr-1) into a grazable aboveground
#' dry-matter forage supply ceiling (t DM ha-1 yr-1).
#'
#' @details
#' The conversion in `.lpjml_grass_to_dm()` computes
#' `grass_npp_gc_m2 * aboveground * grazable * 0.01 / w_c_dm`. Direct inspection
#' of LPJmL 6.1.1 (`src/landuse/daily_grassland.c` and `src/grass/npp_grass.c`)
#' confirms that `pft_npp` is whole-plant net primary production
#' (`assim - mresp - gresp`), later partitioned between aboveground leaf
#' (`src/grass/agb_grass.c`) and belowground root pools
#' (`src/grass/allocation_grass.c`).
#'
#' All three defaults remain **assumed, unverified** global constants retained
#' for continuity while a domain decision on eduaguilera/whep#1636 is open:
#'
#' - `aboveground = 0.46`: assumed, unverified single global constant introduced
#'   without a citation in commit `43b10c37`. It matches the global mean
#'   aboveground NPP fraction implied by Sun et al. (2021; `f_BNPP = 0.54 +/-
#'   0.02`, 1,467 field measurements; global totals `6.84 / 15.46 = 0.442`), but
#'   field syntheses span `0.14` to `0.60` across biomes (Hui and Jackson 2006;
#'   Fetzel et al. 2017 apply `0.60`). Inside LPJmL 6.1.1 (`par/pft.cjson`,
#'   `src/grass/allocation_grass.c`), target standing leaf-to-root ratios yield
#'   aboveground biomass shares of `0.23` to `0.38` (Tropical C4 and Polar C3
#'   grass) and `0.29` to `0.44` (Temperate C3 grass). Because LPJmL root
#'   turnover (`2.0 yr-1`) exceeds leaf turnover (`1.0` to `1.2 yr-1`), ungrazed
#'   steady-state aboveground NPP flux shares are `0.13` to `0.32`, rising under
#'   grazing because defoliation kills half the proportional root fraction
#'   (`rootreduction = 0.5` in `par/lpjparam.cjson`). Note that IPCC (2006, Vol.
#'   4 Ch. 6 Table 6.1) and Mokany et al. (2006) report standing-biomass
#'   root-to-shoot stock ratios (`1.6`, `2.8`, `4.0`), not NPP flux ratios.
#' - `grazable = 1`: assumed, unverified upper-bound modeling convention
#'   representing the gross aboveground forage supply ceiling (100 percent of
#'   estimated ANPP), with no deduction for unpalatable species, trampling,
#'   senescence, terrain inaccessibility, or residual cover. Rangeland syntheses
#'   place sustainable utilization well below `1`: Holechek et al. (1999) report
#'   `0.30` to `0.35` (conservative), `0.40` to `0.45` (moderate), and `>= 0.50`
#'   (heavy) on semiarid rangelands, and Fetzel et al. (2017) estimate global
#'   realized consumption around `0.15` of ANPP (range `0.06` to `0.30`). Note
#'   that `.potential_npp_lpjml()` in `R/crop_npp.R` calls
#'   `grass_access_shares()` expecting `grazable = 1` for gross aboveground NPP.
#' - `w_c_dm = 0.45`: assumed, unverified round biogeochemical midpoint for
#'   forage carbon mass fraction (kg C per kg DM). LPJmL 6.1.1's grazing module
#'   (`src/landuse/harvest_stand.c`, Heinke et al. 2023 Eq. 23) uses `0.424` (SD
#'   `0.01`), IPCC (2006, Vol. 4 Ch. 6 Sec. 6.3.1.2) uses `0.47` for herbaceous
#'   grassland biomass, LPJmL4 leaf dry matter uses `0.4763` (Schaphoff et al.
#'   2018), and Fetzel et al. (2017) use `0.50`.
#'
#' This constant-share conversion of whole-plant LPJmL NPP is a forage supply
#' proxy. It does not reproduce the grazing-intensity-optimized maximum biomass
#' yield method of Heinke et al. (2020).
#'
#' @param aboveground Fraction of total whole-plant grass NPP that is above
#'   ground, strictly in `(0, 1]`. Default `0.46` (assumed, unverified global
#'   constant; see Details).
#' @param grazable Fraction of aboveground forage counted as grazable supply, in
#'   `[0, 1]`. Default `1` (assumed, unverified gross aboveground ceiling; set
#'   below `1` to impose a sustainable-offtake share).
#' @param w_c_dm Carbon-to-dry-matter mass fraction, strictly in `(0, 1]`.
#'   Default `0.45` (assumed, unverified midpoint; see Details).
#' @return A named list with numeric scalars `aboveground`, `grazable`, and
#'   `w_c_dm`.
#' @references
#' Fetzel, T., Havlik, P., Herrero, M., Kaplan, J. O., Kastner, T.,
#' Kroisleitner, C., Rolinski, S., Searchinger, T., Van Bodegom, P. M.,
#' Wirsenius, S., and Erb, K.-H. (2017). Quantification of uncertainties in
#' global grazing systems assessment. *Global Biogeochemical Cycles*, 31,
#' 1089-1102. \doi{10.1002/2016GB005601}
#'
#' Heinke, J., Lannerstad, M., Gerten, D., Havlik, P., Herrero, M., Notenbaert,
#' A. M. O., Hoff, H., and Mueller, C. (2020). Water use in global livestock
#' production: opportunities and constraints for increasing water productivity.
#' *Water Resources Research*, 56(12), e2019WR026995.
#' \doi{10.1029/2019WR026995}
#'
#' Heinke, J., Rolinski, S., and Mueller, C. (2023). Modelling the role of
#' livestock grazing in C and N cycling in grasslands with LPJmL5.0-grazing.
#' *Geoscientific Model Development*, 16, 2455-2475.
#' \doi{10.5194/gmd-16-2455-2023}
#'
#' Holechek, J. L., Gomez, H., Molinar, F., and Galt, D. (1999). Grazing
#' studies: what we've learned. *Rangelands*, 21(2), 12-16.
#'
#' Hui, D., and Jackson, R. B. (2006). Geographical and interannual variability
#' in biomass partitioning in grassland ecosystems: a synthesis of field data.
#' *New Phytologist*, 169(1), 85-93. \doi{10.1111/j.1469-8137.2005.01569.x}
#'
#' IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas Inventories*,
#' Volume 4: Agriculture, Forestry and Other Land Use, Chapter 6: Grassland
#' (Table 6.1 and Section 6.3.1.2). IGES, Japan.
#'
#' Mokany, K., Raison, R. J., and Prokushkin, A. S. (2006). Critical analysis of
#' root:shoot ratios in terrestrial biomes. *Global Change Biology*, 12(1),
#' 84-96. \doi{10.1111/j.1365-2486.2005.001043.x}
#'
#' Rolinski, S., Mueller, C., Heinke, J., Weindl, I., Biewald, A., Bodirsky, B.
#' L., Bondeau, A., Boons-Prins, E. R., Bouwman, A. F., Leffelaar, P. A., te
#' Roller, J. A., Schaphoff, S., and Thonicke, K. (2018). Modeling vegetation
#' and carbon dynamics of managed grasslands at the global scale with LPJmL 3.6.
#' *Geoscientific Model Development*, 11, 429-451.
#' \doi{10.5194/gmd-11-429-2018}
#'
#' Schaphoff, S., von Bloh, W., Rammig, A., Thonicke, K., Biemans, H., Forkel,
#' M., Gerten, D., Heinke, J., Jaegermeyr, J., Knauer, J., Langerwisch, F.,
#' Lucht, W., Mueller, C., Rolinski, S., and Waha, K. (2018). LPJmL4: a dynamic
#' global vegetation model with managed land, Part 1: model description.
#' *Geoscientific Model Development*, 11, 1343-1375.
#' \doi{10.5194/gmd-11-1343-2018}
#'
#' Sun, Y., Feng, Y., Wang, Y., Zhao, X., Yang, Y., Tang, Z., Wang, S., Su, H.,
#' Zhu, J., Chang, J., and Fang, J. (2021). Field-based estimation of net
#' primary productivity and its above- and belowground partitioning in global
#' grasslands. *Journal of Geophysical Research: Biogeosciences*, 126,
#' e2021JG006472. \doi{10.1029/2021JG006472}
#' @export
#' @examples
#' grass_access_shares(grazable = 0.6)
grass_access_shares <- function(
  # Assumed, unverified global constant (commit 43b10c37; whep#1636). Matches
  # Sun et al. (2021) global mean ANPP share (1 - 0.54 = 0.46), but site values
  # span 0.14-0.60 (Hui & Jackson 2006) and LPJmL 6.1.1 leaf allocation varies
  # dynamically by PFT, water/N stress, and grazing intensity.
  aboveground = 0.46,
  # Assumed, unverified upper-bound convention (100% gross aboveground NPP
  # ceiling; whep#1636). Rangeland sustainable utilization is ~0.30-0.50
  # (Holechek et al. 1999). Also relied on by .potential_npp_lpjml().
  grazable = 1,
  # Assumed, unverified biogeochemical midpoint (whep#1636). Compare LPJmL
  # grazing module 0.424 (Heinke et al. 2023) and IPCC 2006 Ch. 6 0.47.
  w_c_dm = 0.45
) {
  list(
    aboveground = .validate_grass_share(
      aboveground,
      "aboveground",
      lower_inclusive = FALSE
    ),
    grazable = .validate_grass_share(
      grazable,
      "grazable",
      lower_inclusive = TRUE
    ),
    w_c_dm = .validate_grass_share(
      w_c_dm,
      "w_c_dm",
      lower_inclusive = FALSE
    )
  )
}

#' Aggregate gridded grass availability to polity totals.
#'
#' Sums gridded grass availability to polity (country, or subnational where
#' available) totals, splitting each cell's grass by the cell's land-area share
#' in each polity so border cells are attributed proportionally. The polity
#' grass supply ceiling for feed allocation.
#'
#' @param grass Gridded grass availability from [build_grass_availability()],
#'   with `lon`, `lat`, `year` and `grass_avail_dm_t`.
#' @param cell_polity Cell-to-polity mapping with `lon`, `lat`, `polity_code`
#'   (or `reporting_polity_code`) and `polity_frac` (the cell's land-area
#'   fraction in the polity; pass 1 for a majority assignment, e.g. from
#'   `country_grid`).
#' @inheritParams build_water_balance
#' @return A tibble with `polity_code`, `year` and `grass_avail_dm_t`, plus
#'   `reporting_polity_out_of_span` when `polity_validity = "flag"`. This
#'   output carries no reporting-polity columns, so the flag is attached
#'   directly rather than derived from them.
#' @export
#' @examples
#' grass <- build_grass_availability(method = "lpjml", example = TRUE)
#' cp <- tibble::tibble(
#'   lon = grass$lon,
#'   lat = grass$lat,
#'   polity_code = "ARM-1991-2025",
#'   polity_frac = 1
#' )
#' aggregate_grass_to_polity(grass, cp)
aggregate_grass_to_polity <- function(
  grass,
  cell_polity,
  polity_validity = c("keep", "flag", "drop")
) {
  polity_validity <- rlang::arg_match(polity_validity)
  .check_columns(
    grass,
    c("lon", "lat", "year", "grass_avail_dm_t"),
    "grass"
  )
  .check_columns(
    cell_polity,
    c("lon", "lat", "polity_frac"),
    "cell_polity"
  )
  if (
    !any(
      c("polity_code", "reporting_polity_code", "area_code") %in%
        names(cell_polity)
    )
  ) {
    .check_columns(cell_polity, "polity_code", "cell_polity")
  }
  has_direct_pol <- (.has_populated_polity_key(cell_polity, "polity_code") &&
    !anyNA(cell_polity$polity_code)) ||
    (.has_populated_polity_key(cell_polity, "reporting_polity_code") &&
      !anyNA(cell_polity$reporting_polity_code))

  g_dt <- data.table::setDT(list(
    .fi_mid = as.integer(round(round(as.numeric(grass$lon), 2) * 100)),
    .fi_n = as.integer(round(round(as.numeric(grass$lat), 2) * 100)),
    year = grass$year,
    grass_avail_dm_t = as.numeric(grass$grass_avail_dm_t)
  ))

  if (has_direct_pol) {
    cp_res <- .ensure_polity_key(cell_polity)
    cp_dt <- data.table::setDT(list(
      .fi_mid = as.integer(round(round(as.numeric(cp_res$lon), 2) * 100)),
      .fi_n = as.integer(round(round(as.numeric(cp_res$lat), 2) * 100)),
      polity_code = as.character(cp_res$polity_code),
      polity_frac = as.numeric(cp_res$polity_frac)
    ))
    joined <- cp_dt[
      g_dt,
      on = c(".fi_mid", ".fi_n"),
      allow.cartesian = TRUE,
      nomatch = NULL
    ]
  } else {
    cp_list <- list(
      .fi_mid = as.integer(round(round(as.numeric(cell_polity$lon), 2) * 100)),
      .fi_n = as.integer(round(round(as.numeric(cell_polity$lat), 2) * 100)),
      polity_frac = as.numeric(cell_polity$polity_frac)
    )
    for (col in intersect(
      c("polity_code", "reporting_polity_code", "area_code"),
      names(cell_polity)
    )) {
      cp_list[[col]] <- cell_polity[[col]]
    }
    cp_dt <- data.table::setDT(cp_list)
    joined <- cp_dt[
      g_dt,
      on = c(".fi_mid", ".fi_n"),
      allow.cartesian = TRUE,
      nomatch = NULL
    ]
    joined <- data.table::as.data.table(.ensure_polity_key(joined))
  }

  if (nrow(joined) == 0L) {
    agg <- tibble::tibble(
      polity_code = character(),
      year = grass$year[0L],
      grass_avail_dm_t = numeric()
    )
    return(whep_carry_access(
      .grass_polity_validity(agg, polity_validity),
      grass,
      cell_polity
    ))
  }
  data.table::set(
    joined,
    j = ".fi_x",
    value = joined$grass_avail_dm_t * joined$polity_frac
  )
  if (!anyNA(joined$.fi_x)) {
    agg_dt <- joined[,
      .(grass_avail_dm_t = sum(.fi_x)),
      by = c("polity_code", "year")
    ]
  } else {
    agg_dt <- joined[,
      .(
        grass_avail_dm_t = if (all(is.na(.fi_x))) {
          NA_real_
        } else {
          sum(.fi_x, na.rm = TRUE)
        }
      ),
      by = c("polity_code", "year")
    ]
  }
  out <- .grass_polity_validity(.rf_dt_to_tibble(agg_dt), polity_validity)
  whep_carry_access(out, grass, cell_polity)
}

#' Read natural-grass productivity from an LPJmL run.
#'
#' Sums the natural-grass PFT net primary production bands (the ungrazed
#' natural stand, climate-driven) into a per-cell productivity layer used to
#' distribute grazing livestock by grass production rather than pasture area.
#' The pinned WHEP artifact is used by default; pass `run_dir` to read a local
#' finished LPJmL run, or pass `productivity` / `productivity_path` to use an
#' already-derived custom artifact. Natural-grass NPP is exogenous to the
#' grazing density, so it avoids the livestock to grassland_lsuha to grass-NPP
#' circularity.
#'
#' @param run_dir Path to the LPJmL run output directory holding `pft_npp.nc`.
#'   If unset, the pinned `lpjml-grass-productivity` artifact is used.
#' @param years Integer vector of calendar years to read.
#' @param first_year First calendar year of the run's output time axis.
#' @param example If `TRUE`, return a small fixture instead of reading a run.
#' @param productivity Optional already-derived natural-grass productivity
#'   tibble/data frame. Takes precedence over pinned data and `run_dir`.
#' @param productivity_path Optional path to an already-derived natural-grass
#'   productivity artifact (`.parquet`, `.csv`, or `.rds`). Takes precedence
#'   over pinned data and `run_dir`.
#' @return A tibble with `lon`, `lat`, `year` and `grass_npp` (gC/m2/yr).
#' @export
#' @examples
#' read_lpjml_grass_productivity(example = TRUE)
read_lpjml_grass_productivity <- function(
  run_dir = NULL,
  years = NULL,
  first_year = NULL,
  example = FALSE,
  productivity = NULL,
  productivity_path = NULL
) {
  if (example) {
    return(.example_grass_productivity())
  }
  if (!is.null(productivity) || !is.null(productivity_path)) {
    if (!is.null(run_dir)) {
      cli::cli_abort(
        "Use either a custom productivity artifact or {.arg run_dir}, not both."
      )
    }
    return(.read_custom_grass_prod(
      productivity,
      productivity_path,
      years
    ))
  }
  if (!.has_path(run_dir)) {
    return(.read_pin_grass_prod(years))
  }
  rlang::check_installed("ncdf4", "to read the LPJmL run.")
  .read_lpjml_grass_prod_nc(
    file.path(run_dir, "pft_npp.nc"),
    c("Tropical C4 grass", "Temperate C3 grass", "Polar C3 grass"),
    years,
    first_year
  )
}

# ---- Private helpers --------------------------------------------------

.grass_polity_validity <- function(agg, polity_validity) {
  pol <- whep::polities
  idx <- match(agg$polity_code, pol$polity_code)
  open <- agg$polity_code %in% .open_polity_codes()
  end_yr <- .polity_join_end_year(pol$end_year[idx], NA_integer_, open)
  out_of_span <- !is.na(idx) &
    (agg$year < pol$start_year[idx] | agg$year >= end_yr)
  if (any(out_of_span)) {
    bad <- sort(unique(agg$polity_code[out_of_span]))
    fate <- c(
      keep = "kept as-is",
      flag = "kept and flagged in reporting_polity_out_of_span",
      drop = "dropped"
    )[[polity_validity]]
    cli::cli_warn(
      c(
        "!" = "{sum(out_of_span)} row{?s} name a polity that did not exist in
               that row's year ({fate}).",
        "i" = "Polity code{cli::qty(length(bad))}{?s}: {.val {bad}}."
      ),
      class = "whep_report"
    )
  }
  if (polity_validity == "drop") {
    return(agg[!out_of_span, , drop = FALSE])
  }
  if (polity_validity == "flag") {
    agg$reporting_polity_out_of_span <- out_of_span
  }
  agg
}

.has_path <- function(path) {
  !is.null(path) && !is.na(path) && nzchar(path)
}

# Read an LPJmL-derived pinned artifact, naming BOTH ways out when it cannot be
# reached. Without this the failure surfaces as a pins/board error, which hides
# the fact that a local run directory is an equally valid answer -- the whole
# point of pinning these layers is that a user has a choice, so the error has to
# state both options.
.read_lpjml_pin <- function(
  alias,
  envvar = "WHEP_LPJML_RUN_DIR",
  years = NULL
) {
  tryCatch(
    whep_read_file(alias, years = years),
    error = function(e) {
      # A `years` wiring mistake is NOT a missing pin, so it passes through
      # untouched rather than being relabelled as a network failure.
      #
      # This test lives INSIDE the `error` handler on purpose. Catching the
      # class in a sibling handler and re-signalling with `cnd_signal()` does
      # NOT work: the enclosing `tryCatch()`'s own `error` handler is still
      # established while a sibling handler runs, so the re-signalled condition
      # is caught by it and rewritten anyway -- which is exactly what the
      # previous version of this function did while claiming otherwise.
      if (inherits(e, "whep_year_filter_error")) {
        stop(e)
      }
      cli::cli_abort(
        c(
          "Could not read the pinned {.val {alias}} artifact.",
          i = "It is derived from an LPJmL run, so either fetch the pin
               (network access required) or point {.envvar {envvar}} at a
               finished local run to derive the layer instead.",
          x = conditionMessage(e)
        ),
        call = NULL
      )
    }
  )
}

.lpjml_grass_avail_alias <- function() {
  "lpjml-grass-availability"
}

.lpjml_grass_prod_alias <- function() {
  "lpjml-grass-productivity"
}

.read_pin_grass_avail <- function(years, shares) {
  .normalise_grass_avail(
    whep_read_file(.lpjml_grass_avail_alias(), years = years),
    years,
    shares,
    .lpjml_grass_avail_alias()
  )
}

.read_custom_grass_avail <- function(
  availability,
  availability_path,
  years,
  shares
) {
  out <- .read_custom_artifact(
    availability,
    availability_path,
    "availability"
  )
  .normalise_grass_avail(out, years, shares, "custom availability")
}

.validate_grass_share <- function(value, arg_name, lower_inclusive) {
  ok_scalar <- is.numeric(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    is.finite(value)
  in_bounds <- ok_scalar &&
    value <= 1 &&
    if (lower_inclusive) value >= 0 else value > 0
  if (!in_bounds) {
    interval <- if (lower_inclusive) "[0, 1]" else "(0, 1]"
    cli::cli_abort(
      "{.arg {arg_name}} must be a single finite number in {interval}.",
      class = "whep_invalid_grass_shares"
    )
  }
  as.numeric(value)
}

.normalise_grass_avail <- function(out, years, shares, source) {
  .check_columns(
    out,
    c("lon", "lat", "year"),
    source
  )
  out_in <- out
  out <- .filter_years_if_present(tibble::as_tibble(out), years)
  custom_shares <- !identical(shares, grass_access_shares())
  has_npp <- rlang::has_name(out, "grass_npp_gc_m2") &&
    (nrow(out) == 0L || !all(is.na(out$grass_npp_gc_m2)))
  if (custom_shares && !has_npp) {
    cli::cli_abort(
      c(
        "Cannot apply custom {.arg shares} to {source} without
         {.field grass_npp_gc_m2}.",
        i = "Supply an artifact containing {.field grass_npp_gc_m2} or use
             the default {.fn grass_access_shares}."
      ),
      class = "whep_grass_shares_no_npp"
    )
  }
  n_rows <- nrow(out)
  recompute <- custom_shares || !rlang::has_name(out, "grass_avail_dm_t_ha")
  if (recompute) {
    .check_columns(
      out,
      "grass_npp_gc_m2",
      source
    )
    dm_ha <- .lpjml_grass_to_dm(out$grass_npp_gc_m2, shares)
  } else {
    dm_ha <- out$grass_avail_dm_t_ha
  }
  if (recompute || !rlang::has_name(out, "grass_avail_dm_t")) {
    cell_area <- if (rlang::has_name(out, "cell_area_ha")) {
      out$cell_area_ha
    } else {
      .cell_area_ha_lat(out$lat)
    }
    dm_t <- dm_ha * cell_area
  } else {
    dm_t <- out$grass_avail_dm_t
  }
  npp_v <- if (rlang::has_name(out, "grass_npp_gc_m2")) {
    out$grass_npp_gc_m2
  } else {
    rep.int(NA_real_, n_rows)
  }
  res <- tibble::new_tibble(
    list(
      lon = out$lon,
      lat = out$lat,
      year = out$year,
      grass_npp_gc_m2 = npp_v,
      grass_avail_dm_t_ha = dm_ha,
      grass_avail_dm_t = dm_t
    ),
    nrow = n_rows
  )
  whep_carry_access(res, out_in, out)
}

.read_pin_grass_prod <- function(years) {
  .normalise_grass_prod(
    whep_read_file(.lpjml_grass_prod_alias(), years = years),
    years,
    .lpjml_grass_prod_alias()
  )
}

.read_custom_grass_prod <- function(productivity, productivity_path, years) {
  out <- .read_custom_artifact(
    productivity,
    productivity_path,
    "productivity"
  )
  .normalise_grass_prod(out, years, "custom productivity")
}

.lpjml_clean_tibble <- function(x) {
  x_in <- x
  if (data.table::is.data.table(x)) {
    x <- data.table::copy(x)
  }
  res <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  whep_carry_access(res, x_in)
}

.normalise_grass_prod <- function(out, years, source) {
  .check_columns(
    out,
    c("lon", "lat", "year", "grass_npp"),
    source
  )
  out_in <- out
  out <- .filter_years_if_present(.lpjml_clean_tibble(out), years)
  keep <- !is.na(out$grass_npp) & out$grass_npp > 0
  if (all(keep)) {
    return(whep_carry_access(out, out_in))
  }
  whep_carry_access(out[keep, , drop = FALSE], out_in)
}

.read_custom_artifact <- function(data, path, label) {
  if (!is.null(data) && !is.null(path)) {
    cli::cli_abort(
      "Use either {.arg {label}} data or {.arg {paste0(label, '_path')}}, not both."
    )
  }
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      cli::cli_abort("{.arg {label}} must be a data frame or tibble.")
    }
    return(.lpjml_clean_tibble(data))
  }
  if (is.null(path) || !file.exists(path)) {
    cli::cli_abort("{.arg {paste0(label, '_path')}} must be an existing file.")
  }
  ext <- tolower(fs::path_ext(path))
  switch(
    ext,
    parquet = nanoparquet::read_parquet(path) |> .lpjml_clean_tibble(),
    csv = readr::read_csv(path, show_col_types = FALSE),
    rds = readRDS(path) |> .lpjml_clean_tibble(),
    cli::cli_abort(
      "{.arg {paste0(label, '_path')}} must be a .parquet, .csv, or .rds file."
    )
  )
}

.filter_years_if_present <- function(data, years, year_col = "year") {
  if (is.null(years)) {
    return(data)
  }
  # `year_col` is honoured rather than assumed: `whep_read_file()` exposes it,
  # and hardcoding `year` here meant a caller naming another column had the
  # range pushed down on THEIR column and the exact set applied to `year` --
  # an abort when only theirs existed, and a wrong subset when both did.
  if (!rlang::has_name(data, year_col)) {
    cli::cli_abort(
      "No {.field {year_col}} column to filter {.arg years} on.",
      class = "whep_year_filter_error"
    )
  }
  keep <- as.integer(data[[year_col]]) %in% as.integer(years)
  if (all(keep)) {
    return(data)
  }
  data[keep, , drop = FALSE]
}

# gC/m2/yr -> grazable t DM/ha/yr. 1 gC/m2 = 0.01 tC/ha; / w_c_dm -> t DM/ha.
.lpjml_grass_to_dm <- function(grass_npp_gc_m2, shares) {
  grass_npp_gc_m2 * shares$aboveground * shares$grazable * 0.01 / shares$w_c_dm
}

# Spherical area (ha) of a square `step_deg`-degree cell centred at latitude
# `lat` (defaults to the 0.5-degree WHEP grid; LUH2 native cells pass 0.25).
.cell_area_ha_lat <- function(lat, step_deg = 0.5) {
  earth_radius_m <- 6371000
  half_step_rad <- (step_deg / 2) * pi / 180
  lon_step_rad <- step_deg * pi / 180
  band <- sin(lat * pi / 180 + half_step_rad) -
    sin(lat * pi / 180 - half_step_rad)
  earth_radius_m^2 * lon_step_rad * band / 1e4
}

# Read grassland-CFT NPP (rainfed + irrigated) weighted by its area fraction,
# returning per-cell production in gC/m2/yr. Accumulates slabs directly per
# year to avoid materialising ocean NAs or running a full-grid merge.
.read_lpjml_grass_npp <- function(run_dir, years, first_year) {
  rlang::check_installed("ncdf4", "to read the LPJmL run.")
  bands <- c("rainfed grassland", "irrigated grassland")
  npp_path <- file.path(run_dir, "pft_npp.nc")
  frac_path <- file.path(run_dir, "cftfrac.nc")
  nc_npp <- ncdf4::nc_open(npp_path)
  on.exit(ncdf4::nc_close(nc_npp), add = TRUE)
  nc_frac <- ncdf4::nc_open(frac_path)
  on.exit(ncdf4::nc_close(nc_frac), add = TRUE)

  .check_lpjml_band_dims(nc_npp, "NPP")
  .check_lpjml_band_dims(nc_frac, "CFTfrac")
  b_npp <- match(bands, as.character(ncdf4::ncvar_get(nc_npp, "NamePFT")))
  if (anyNA(b_npp)) {
    cli::cli_abort("Band(s) not in {.file {npp_path}}: {bands[is.na(b_npp)]}.")
  }
  b_frac <- match(bands, as.character(ncdf4::ncvar_get(nc_frac, "NamePFT")))
  if (anyNA(b_frac)) {
    cli::cli_abort(
      "Band(s) not in {.file {frac_path}}: {bands[is.na(b_frac)]}."
    )
  }

  fy_npp <- .lpjml_resolve_first_year(nc_npp, first_year, basename(npp_path))
  fy_frac <- .lpjml_resolve_first_year(nc_frac, first_year, basename(frac_path))
  y_npp <- .clip_run_years(years, fy_npp, nc_npp$dim[["time"]]$len, npp_path)
  y_frac <- .clip_run_years(
    years,
    fy_frac,
    nc_frac$dim[["time"]]$len,
    frac_path
  )
  valid_years <- intersect(y_npp, y_frac)
  if (length(valid_years) == 0L) {
    return(tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      year = integer(),
      grass_npp_gc_m2 = numeric(),
      cell_area_ha = numeric()
    ))
  }

  lon <- ncdf4::ncvar_get(nc_npp, "lon")
  lat <- ncdf4::ncvar_get(nc_npp, "lat")
  lon_f <- ncdf4::ncvar_get(nc_frac, "lon")
  lat_f <- ncdf4::ncvar_get(nc_frac, "lat")
  if (!identical(lon, lon_f) || !identical(lat, lat_f)) {
    npp <- .read_lpjml_bands(npp_path, "NPP", bands, years, first_year)
    frac <- .read_lpjml_bands(frac_path, "CFTfrac", bands, years, first_year)
    data.table::setnames(frac, "value", "cft_frac")
    m <- merge(npp, frac, by = c("lon", "lat", "year", "band"))
    out <- m[,
      .(grass_npp_gc_m2 = sum(value * cft_frac, na.rm = TRUE)),
      by = .(lon, lat, year)
    ]
    out[, cell_area_ha := .cell_area_ha_lat(lat)]
    return(.rf_dt_to_tibble(out[grass_npp_gc_m2 > 0]))
  }

  n_lon <- length(lon)
  n_lat <- length(lat)
  n_cell <- n_lon * n_lat
  lon_grid <- rep(lon, times = n_lat)
  lat_grid <- rep(lat, each = n_lon)
  area_grid <- rep(.cell_area_ha_lat(lat), each = n_lon)
  parts <- vector("list", length(valid_years))
  for (yi in seq_along(valid_years)) {
    yr <- valid_years[[yi]]
    acc <- numeric(n_cell)
    for (bi in seq_along(bands)) {
      s_npp <- as.vector(ncdf4::ncvar_get(
        nc_npp,
        "NPP",
        start = c(1L, 1L, b_npp[[bi]], yr - fy_npp + 1L),
        count = c(n_lon, n_lat, 1L, 1L)
      ))
      s_frac <- as.vector(ncdf4::ncvar_get(
        nc_frac,
        "CFTfrac",
        start = c(1L, 1L, b_frac[[bi]], yr - fy_frac + 1L),
        count = c(n_lon, n_lat, 1L, 1L)
      ))
      prod_v <- s_npp * s_frac
      ok <- which(!is.na(prod_v) & prod_v != 0)
      if (length(ok) > 0L) {
        acc[ok] <- acc[ok] + prod_v[ok]
      }
    }
    keep <- which(acc > 0)
    if (length(keep) > 0L) {
      parts[[yi]] <- list(
        lon = lon_grid[keep],
        lat = lat_grid[keep],
        year = rep.int(as.integer(yr), length(keep)),
        grass_npp_gc_m2 = acc[keep],
        cell_area_ha = area_grid[keep]
      )
    }
  }
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      year = integer(),
      grass_npp_gc_m2 = numeric(),
      cell_area_ha = numeric()
    ))
  }
  .rf_dt_to_tibble(data.table::rbindlist(parts))
}

# Sum named natural-grass NPP bands directly per year in array arithmetic,
# extracting only cells with positive total productivity.
.read_lpjml_grass_prod_nc <- function(path, band_names, years, first_year) {
  rlang::check_installed("ncdf4", "to read the LPJmL run.")
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  .check_lpjml_band_dims(nc, "NPP")
  pft <- as.character(ncdf4::ncvar_get(nc, "NamePFT"))
  band_idx <- match(band_names, pft)
  if (anyNA(band_idx)) {
    cli::cli_abort(
      "Band(s) not in {.file {path}}: {band_names[is.na(band_idx)]}."
    )
  }
  first_year <- .lpjml_resolve_first_year(nc, first_year, basename(path))
  valid_years <- .clip_run_years(years, first_year, nc$dim[["time"]]$len, path)
  if (length(valid_years) == 0L) {
    return(tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      year = integer(),
      grass_npp = numeric()
    ))
  }
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  n_lon <- length(lon)
  n_lat <- length(lat)
  n_cell <- n_lon * n_lat
  lon_grid <- rep(lon, times = n_lat)
  lat_grid <- rep(lat, each = n_lon)
  parts <- vector("list", length(valid_years))
  for (yi in seq_along(valid_years)) {
    yr <- valid_years[[yi]]
    acc <- numeric(n_cell)
    for (bi in seq_along(band_idx)) {
      slab <- as.vector(ncdf4::ncvar_get(
        nc,
        "NPP",
        start = c(1L, 1L, band_idx[[bi]], yr - first_year + 1L),
        count = c(n_lon, n_lat, 1L, 1L)
      ))
      ok <- which(!is.na(slab) & slab != 0)
      if (length(ok) > 0L) {
        acc[ok] <- acc[ok] + slab[ok]
      }
    }
    keep <- which(acc > 0)
    if (length(keep) > 0L) {
      parts[[yi]] <- list(
        lon = lon_grid[keep],
        lat = lat_grid[keep],
        year = rep.int(as.integer(yr), length(keep)),
        grass_npp = acc[keep]
      )
    }
  }
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      year = integer(),
      grass_npp = numeric()
    ))
  }
  .rf_dt_to_tibble(data.table::rbindlist(parts))
}

# Read named PFT bands of one LPJmL output variable for the requested years,
# returning a long data.table (lon, lat, year, band, value).
.read_lpjml_bands <- function(path, var_name, band_names, years, first_year) {
  rlang::check_installed("ncdf4", "to read the LPJmL run.")
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  .check_lpjml_band_dims(nc, var_name)
  pft <- as.character(ncdf4::ncvar_get(nc, "NamePFT"))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  band_idx <- match(band_names, pft)
  if (anyNA(band_idx)) {
    cli::cli_abort(
      "Band(s) not in {.file {path}}: {band_names[is.na(band_idx)]}."
    )
  }
  # bef4be1c made `first_year` default to NULL so a run's start year is read
  # from the file rather than assumed to be 1901, but this reader was left
  # passing the NULL straight through. `.clip_run_years()` then evaluated
  # `NULL + seq_len(n_time) - 1L`, which is `numeric(0)`, so EVERY requested
  # year was "outside coverage": the warning printed the coverage as Inf-Inf
  # and the read returned zero rows, silently, for any caller that did not
  # pass the year explicitly. Resolve it here, as the other LPJmL readers do.
  first_year <- .lpjml_resolve_first_year(nc, first_year, basename(path))
  years <- .clip_run_years(years, first_year, nc$dim[["time"]]$len, path)
  if (length(years) == 0) {
    return(.empty_lpjml_bands())
  }
  combos <- tidyr::expand_grid(b = seq_along(band_names), y = seq_along(years))
  rows <- purrr::pmap(combos, function(b, y) {
    slab <- ncdf4::ncvar_get(
      nc,
      var_name,
      start = c(1L, 1L, band_idx[b], years[y] - first_year + 1L),
      count = c(length(lon), length(lat), 1L, 1L)
    )
    data.table::data.table(
      lon = rep(lon, times = length(lat)),
      lat = rep(lat, each = length(lon)),
      year = years[y],
      band = band_names[b],
      value = as.vector(slab)
    )
  })
  data.table::rbindlist(rows)
}

# Slab indexing below is positional. Equal-sized axes can swap cell values
# without changing totals, so establish their names and order before reading.
.check_lpjml_band_dims <- function(nc, var_name) {
  dims <- vapply(nc$var[[var_name]]$dim, `[[`, character(1), "name")
  expected <- c("lon", "lat", "pft", "time")
  if (!identical(dims, expected)) {
    cli::cli_abort(
      c(
        "LPJmL variable {.val {var_name}} has unsupported dimensions.",
        i = "Expected {.val {expected}} in that order; found {.val {dims}}."
      ),
      class = "whep_lpjml_band_dimensions"
    )
  }
}

# Axis-order guard shared by the hydrology and all-PFT NPP readers (#1643).
# Both read positionally as [lon, lat, (band,) time]; the band axis may carry
# any name (pft, npft, layer, ...) but lon/lat/time must be named and ordered
# as the decoders assume. `n_dims` lists the accepted ranks (3 = no band axis).
.check_lpjml_axes <- function(nc, var_name, n_dims = c(3L, 4L)) {
  dims <- vapply(nc$var[[var_name]]$dim, `[[`, character(1), "name")
  n <- length(dims)
  band <- if (n == 4L) dims[[3]] else character()
  ok <- n %in%
    n_dims &&
    identical(dims[c(1L, 2L, n)], c("lon", "lat", "time")) &&
    !any(band %in% c("lon", "lat", "time"))
  if (!ok) {
    cli::cli_abort(
      c(
        "LPJmL variable {.val {var_name}} has unsupported dimensions.",
        i = "Expected lon, lat, then (for per-band cubes) a band axis, then
             time, in that order; found {.val {dims}}."
      ),
      class = "whep_lpjml_band_dimensions"
    )
  }
  invisible(dims)
}

# Restrict requested years to the run's output time axis, warning about (and
# skipping) any outside it, so an out-of-coverage year does not abort the read
# with an out-of-bounds index. Skipped years simply carry no LPJmL grass.
.clip_run_years <- function(years, first_year, n_time, path) {
  avail <- if (length(n_time) == 1L && !is.na(n_time) && n_time > 0L) {
    as.integer(first_year) + seq_len(n_time) - 1L
  } else {
    integer(0L)
  }
  if (is.null(years)) {
    return(avail)
  }
  dropped <- setdiff(years, avail)
  if (length(dropped) > 0L) {
    n <- length(dropped)
    cov_txt <- if (length(avail) == 0L) {
      "no time steps"
    } else {
      paste0(min(avail), "-", max(avail))
    }
    cli::cli_warn(c(
      "{n} requested year{?s} fall outside the run's coverage
       ({cov_txt}) in {.file {basename(path)}} and are skipped.",
      i = "Cells in {cli::qty(n)}{?that year/those years} carry no LPJmL grass."
    ))
  }
  intersect(years, avail)
}

.empty_lpjml_bands <- function() {
  data.table::data.table(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    band = character(),
    value = numeric()
  )
}

# Toy fixture for the runnable example (sampled from a real read-back).
.example_grass_avail_lpjml <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~grass_npp_gc_m2, ~grass_avail_dm_t_ha, ~grass_avail_dm_t,
    9.25, 47.75, 2000L, 612.4, 6.258, 16980,
    -55.25, -12.25, 2000L, 488.1, 4.988, 15640,
    35.75, -1.25, 2000L, 421.7, 4.310, 13110
  )
}

# Toy fixture for the runnable example (sampled from a real read-back).
.example_grass_productivity <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~grass_npp,
    9.25, 47.75, 2000L, 412.7,
    35.75, -1.25, 2000L, 631.4,
    -55.25, -12.25, 2000L, 348.9
  )
}

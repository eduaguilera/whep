# nolint start: object_length_linter.
# Grassland and natural-land soil carbon inputs from the LPJmL run (Module B,
# Task B2c-2). The carbon returned to soil under grassland and natural
# vegetation is the LPJmL net primary production minus harvested carbon,
# floored at zero, per the RESOLVED phase-2C spec (F1/F2). This is the
# per-land-use-class counterpart of build_soil_carbon_inputs() (which handles
# cropland per crop). The two feed the c_inputs contract of
# build_carbon_balance().
#
# PER-STAND VS PER-CELL (resolved empirically, not guessed): pft_npp values are
# PER PFT STAND (gC per m2 of the PFT's own stand), verified by reconstructing
# mnpp.nc's annual total as natfrac*sum(natural pft NPP) + sum(cftfrac*cft NPP)
# to within 0.1% at sampled land cells (the naive 43-band sum overshoots
# 2-20x). The per-stand density IS the per-hectare-of-that-land-use value the
# carbon balance needs, so:
#   - natural: the 14 natural PFTs coexist in one natural stand, so their
#     per-m2 densities ADD -> sum over bands 1-14 (they are not harvested).
#   - grassland: rainfed and irrigated grassland are SEPARATE stands, so the
#     per-hectare-of-grassland density is the stand-area-weighted mean of their
#     densities (weights from the cftfrac stand fractions), carried both whole
#     and net of LPJmL's own grazing so `method_grazing` can pick between the
#     model's herd and WHEP's.
# No litterfall coefficient is applied: production minus grazing IS the mass
# returned.

#' Build grassland and natural-land soil carbon inputs from LPJmL
#'
#' @description
#' Assemble the carbon returned to soil under grassland and natural vegetation
#' as the layer the soil-organic-carbon turnover models consume. The
#' LPJmL-derived net carbon density is read from the pinned
#' `lpjml-grass-natural-net-c` artifact by default, so running LPJmL is not a
#' prerequisite; pass `run_dir` (or set `WHEP_LPJML_RUN_DIR`) to derive it from
#' a finished local run instead, or `data$net_c` to supply it directly. The
#' pin holds only LPJmL-derived quantities: the grazing excreta, both
#' humification fractions and the polity attachment are always computed here,
#' so they never differ between the pinned and the run-derived path.
#' The class carbon input is the net primary production
#' minus harvested carbon (both per-plant-functional-type, [read_lpjml_npp()]),
#' floored at zero and converted to megagrams of carbon per hectare per year
#' (1 gC/m2 = 0.01 MgC/ha). Natural land sums the eleven natural
#' plant-functional-types (they coexist in one stand); grassland takes the
#' stand-area-weighted mean of the rainfed and irrigated grassland stands and
#' charges them one grazing removal and one excreta return, from WHEP's own
#' livestock chain by default and from LPJmL's livestock module on request
#' (`method_grazing`), spread uniformly over the polity's grassland area. The
#' humification fraction is the
#' spontaneous-grass value for grassland and the woody-residue value for
#' natural land (both from [residue_humification]).
#'
#' @param method_natural_c Which LPJmL quantity is natural land's carbon
#'   input. `"litterfall"` (default) is `litfallc_nv`, what the model
#'   actually returns to the soil, excluding the increment retained in living
#'   biomass and what fire and land conversion remove; `"npp"` is the natural
#'   PFTs' whole primary production, the previous default. Litterfall is the
#'   physically correct soil input, and it is a good deal smaller than
#'   production where it matters: on the published pin at 2010 the per-cell
#'   ratio has a median of 0.844 across cells carrying natural vegetation,
#'   but weighted by LUH2 natural area the litter MASS is 0.648 of the
#'   production mass (0.632 at 2000), because the most productive cells
#'   retain the largest share of their production as growing biomass. The
#'   natural class's area-weighted mean input therefore falls from 8.1 to
#'   5.2 MgC/ha/yr, and its equilibrium soil carbon with it. The per-cell
#'   ratio declines from 0.902 in the 1750s to 0.838 in the 2000s, so
#'   production as the input would carry a CO2-fertilisation trend into the
#'   soil. A tail of cells with almost no production carries litter above
#'   production (ratio above 2 on 3.2% of natural area, holding 0.7% of the
#'   litter mass); it is left as the run wrote it. The
#'   `lpjml-grass-natural-net-c` pin carries litterfall since its 2026-09-03
#'   version (the 1750-2023 run); an older pin or run aborts naming the
#'   missing column rather than falling back. Recorded in `method_c_input`.
#'
#'   Litterfall **includes root turnover**, so natural land must not receive a
#'   separate root term on top, and does not: LPJmL adds each PFT's root
#'   turnover carbon to the belowground litter pool and to the same
#'   `LITFALLC` accumulator as leaf litter (`src/grass/turnover_grass.c`
#'   lines 130-131 and `src/tree/turnover_tree.c` lines 162-163 at
#'   PIK-LPJmL/LPJmL, plus tree root exudates at lines 143-144). The run
#'   confirms it: at 1760 over 31,889 near-pure natural cells the
#'   litterfall/NPP median is 0.894, and **0.965 on grass-dominated cells**,
#'   which allocate roughly half their production below ground -- an
#'   above-ground-only litterfall would sit near 0.5 there. Adding fire
#'   closes the pre-industrial steady state at 0.930. Cropland is the
#'   opposite case: [build_soil_carbon_inputs()] assembles residues, roots
#'   and manure as separate terms, because a crop stand's roots are not an
#'   LPJmL litterfall flux.
#'
#'   It is a gross accumulator, not a residual: LPJmL increments it wherever
#'   carbon enters the litter pools (turnover, phenological shedding, root
#'   exudates, reproduction, mortality, fire-killed but uncombusted biomass,
#'   harvest residues). It excludes what land-use conversion releases, which
#'   the model books separately as `litfallc_luc` and which is far from
#'   small: on the same near-pure natural cells at 1755-1765 it is 14.3% of
#'   natural NPP against litterfall's 88.2%. Excluding it is what WHEP
#'   needs, because the balance derives its own land-use-change transfer
#'   from LUH2 areas and its own stocks; counting the model's conversion
#'   litter as a soil input as well would book that carbon twice.
#' @param method_grazing Whose grazing removes carbon from grassland and
#'   returns it as excreta. `"whep"` (default) uses WHEP's own estimates: the
#'   realised grass intake of [redistribute_feed()] is the removal, converted
#'   from dry matter at the package's carbon fraction
#'   ([grass_access_shares()]`$w_c_dm`), and the grassland `applied` stream of
#'   [build_livestock_nutrient_flows()] is the return. LPJmL's own grazing is
#'   backed out in full: the class starts from the whole grassland production
#'   (`npp_c_mgc_ha_yr`), not from what LPJmL left after grazing it, so no
#'   carbon is counted twice. Both `data$livestock_intake` and `data$excreta`
#'   are then required, and a requested year the intake table does not cover
#'   aborts rather than passing silently as an ungrazed year.
#'
#'   `"lpjml"` uses the model's own livestock module instead
#'   (`npp_c_mgc_ha_yr - net_c_mgc_ha_yr`, the `pft_harvestc` grassland bands),
#'   and refuses WHEP's excreta with a warning, because that return is already
#'   inside the layer. LPJmL 6.1 grazes `UptakeC` off the managed-grassland
#'   stand, returns `FecesC` and `UrineC` to it, and books the difference as
#'   `pft_harvestc`: on the 1750-2023 run
#'   `pft_harvestc = UptakeC - FecesC - UrineC` holds cell by cell to machine
#'   precision (maximum relative difference 0 at 1900, 1960 and 2010), so
#'   `NPP - pft_harvestc` already carries an excreta return worth 5.9% of
#'   grassland production in 1900, 3.8% in 1960 and 4.5% in 2010. Adding
#'   WHEP's excreta on top of it, which the `excreta` argument used to do,
#'   books that return twice.
#'
#'   The two are alternatives, not tiers: `"whep"` is the default because
#'   WHEP's livestock chain, not LPJmL's, is what the rest of the package
#'   charges for feed, excretion and manure, so a grassland input built on
#'   LPJmL's herd would not reconcile with the manure the same herd applies to
#'   cropland. Backing LPJmL's grazing out recovers the carbon MASS but not
#'   its dynamics: the production the model simulated was itself shaped by the
#'   defoliation it applied, so the whole-production starting point is a known
#'   approximation, not an ungrazed counterfactual. Where WHEP's grazing
#'   removal exceeds a cell's production the input is floored at zero and the
#'   floored carbon is reported in a warning. Recorded in `method_c_input`.
#' @param method_natural_hf How natural land's humification fraction is set.
#'   `"woody_share"` (default) carbon-weights the [residue_humification]
#'   woody and herbaceous coefficients by the share of each cell-year's
#'   natural production that the woody PFTs made; `"woody"` applies the
#'   woody coefficient everywhere, which was the previous behaviour. Five of
#'   the fourteen natural PFTs are not woody and carry 28.1% of natural
#'   production at 2010. Falls back to `"woody"`, with a warning, when the
#'   net-carbon layer has no `woody_share` column.
#' @param resolution `"grid"` (default, per cell and class) or `"polity"`
#'   (aggregated to `area_code`, area-weighting the per-hectare densities).
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the inputs cover. Threaded into the default
#'   LPJmL NPP, stand-fraction and land-use readers so they slice to the
#'   requested years; ignored for inputs supplied via `data`.
#' @param run_dir Path to a finished LPJmL run output directory holding
#'   `pft_npp.nc`, `pft_harvestc.nc` and `cftfrac.nc` (the `scenario_*` output
#'   folder). `NULL` (default) uses `WHEP_LPJML_RUN_DIR` when set, and the
#'   pinned artifact otherwise.
#' @param data Named list of pre-loaded inputs, each falling back to its reader
#'   when absent: `net_c` (the LPJmL net carbon density, `lon`, `lat`, `year`,
#'   `land_use`, `npp_c_mgc_ha_yr`; takes precedence over both `run_dir` and
#'   the pin); `npp` and `harvestc` (per cell, PFT and year, the
#'   [read_lpjml_npp()] output); `stand_frac` (per cell, year and PFT name the
#'   managed-grassland stand fractions with columns `lon`, `lat`, `year`,
#'   `name_pft`, `stand_frac`). Supplying all three of `npp`, `harvestc` and
#'   `stand_frac` derives `net_c` without needing a run directory or the pin.
#'   Also: `country_grid`, the polycell support resolved to one row per cell and
#'   `area_code` (`lon`, `lat`, `area_code`, `cell_area_frac`), refused when a
#'   cell-`area_code` group is duplicated or `NA` (DA-23);
#'   `land_use` (per-cell class `area_ha`, used to spread
#'   excreta and to area-weight polity output); `excreta` (the `applied` tibble
#'   of [build_livestock_nutrient_flows()], grassland rows carry `applied_c`
#'   tonnes C); `livestock_intake` (the [redistribute_feed()] result, the same
#'   tibble the nitrogen path takes as `data$livestock_intake`, whose
#'   `feed_quality == "grass"` rows carry the grazed dry matter);
#'   `residue_humification` (defaults to [residue_humification]).
#' @param excreta_area_basis Which grassland hectares the polity's grazing
#'   excreta carbon is divided by: `"luh2_grassland"` (default),
#'   `"charged_grassland"` or `"luh2_all_grassland"`. See the section below;
#'   the choice is recorded in `method_excreta_area`. Only bites under
#'   `method_grazing = "whep"`; `"lpjml"` returns no WHEP excreta to divide.
#' @param grazed_area_basis Which grassland hectares the polity's grass intake
#'   carbon is divided by: `"luh2_grassland"` (default) or
#'   `"charged_grassland"`. See the section below; the choice is recorded in
#'   `method_grazed_area`. Only bites under `method_grazing = "whep"`;
#'   `"lpjml"` takes the run's own harvest, which is already per cell.
#' @param humified_weighting How `humified_fraction` is aggregated across cells
#'   within each `(polity_code, year, land_use)` group when
#'   `resolution = "polity"` (whep#2002). `"area"` (default) retains the legacy
#'   area-weighted mean (`sum(humified_fraction * area_ha) / sum(area_ha)`),
#'   held unchanged until validation review (Policy 18). `"c_mass"` weights
#'   `humified_fraction` by per-cell total carbon input mass
#'   (`c_input_mgc_ha_yr * area_ha`), strictly conserving total humified carbon
#'   input `sum(humified_fraction * c_input_mgc_ha_yr * area_ha)` across cells
#'   and falling back to the area-weighted mean when total carbon mass is zero
#'   (or an equal-weight carbon/plain mean when total land-use area is zero,
#'   returning `0` rather than `NaN` when all fractions are `NA`). Recorded in
#'   `method_humified_weighting`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#' @return A tibble keyed by `(lon, lat, area_code, year, land_use)` at `"grid"`
#'   resolution (or `(area_code, year, land_use)` at `"polity"`), with
#'   `c_input_mgc_ha_yr`, `humified_fraction`, `method_c_input`,
#'   `method_excreta_area`, `method_grazed_area` and
#'   `method_humified_weighting`, for `land_use` in `"grassland"` and
#'   `"natural"`, plus the polity columns below.
#' @section Which grassland hectares the grazing excreta is divided by:
#' The excreta carbon is a polity total, so it becomes a per-hectare density by
#' division, and `excreta_area_basis` picks the hectares to divide by. It
#' matters because the density is charged only to cells where LPJmL wrote a
#' grassland stand, while the divisor has always been the polity's **whole**
#' LUH2 grassland area, and [build_carbon_balance()] then multiplies the
#' density by the LUH2 grassland area of each charged cell. Whatever the
#' uncharged hectares would have received is therefore lost.
#'
#' Measured on the `lpjml-grass-natural-net-c` pin against
#' [read_luh2_landuse()], the cells with a grassland stand hold 98.6% of the
#' LUH2 grassland area at 2010 (98.4% at 1960, 98.6% at 2020), leaving 46.6 Mha
#' uncharged at 2010. How much excreta carbon that loses depends on where the
#' herds are: 1.4% if excreta is proportional to grassland area, 13.8% under an
#' equal-carbon-per-polity probe, because the shortfall is concentrated in
#' small polities -- 101 of 188 lose more than 1%, 53 more than 10%, 7 more than
#' half, and 13 (islands and city states, each under 0.01 Mha of grassland)
#' have no grassland stand at all and lose everything. The reverse gap is
#' negligible: 6 of 42,391 grassland cell-rows at 2010 have no LUH2 grassland
#' row.
#'
#' The three bases are alternatives, not fallbacks, and the chosen one is
#' recorded in `method_excreta_area`:
#'
#' - `"luh2_grassland"` (default, the published behaviour): divide by the
#'   polity's whole LUH2 grassland area. Does **not** conserve the polity's
#'   excreta carbon whenever a grassland hectare carries no LPJmL stand.
#' - `"charged_grassland"`: divide by the LUH2 grassland area of the cells the
#'   density is actually charged to, so every polity that has a grassland stand
#'   keeps its whole excreta carbon by construction. Raises the density on
#'   those cells by the reciprocal of the coverage above (1.4% globally on an
#'   area weighting, up to 17x in the worst measured polity) and leaves the
#'   uncovered hectares at zero, as they already are for net primary
#'   production. A polity with no grassland stand anywhere still loses all of
#'   its excreta -- there is nowhere to charge it -- which on the probe above
#'   is 13 polities and 6.9% of the carbon.
#' - `"luh2_all_grassland"`: keep the whole-area divisor and emit a grassland
#'   row for every LUH2 grassland cell instead, carrying zero net primary
#'   production where LPJmL has no stand (4,117 extra rows at 2010, 8.8% more
#'   grassland rows). The only basis that conserves the excreta carbon
#'   globally, and it keeps the original spatial spread, at the cost of
#'   grassland rows in cells the LPJmL run does not simulate as grassland.
#'
#' Dividing by the LPJmL grassland **stand** area is deliberately not offered.
#' It would conserve nothing under the area basis [build_carbon_balance()]
#' actually uses, and it would buy little: measured at 1901 the stand area and
#' the LUH2 grassland area agree to a median 0.1% per cell (95.5% of shared
#' cells within 10%, global totals 1560.5 against 1576.0 Mha), because WHEP's
#' LPJmL land-use forcing is itself LUH2-derived.
#' @section Which grassland hectares the grazing removal is divided by:
#' `grazed_area_basis` is the same question for the flux that leaves the
#' grassland. WHEP's grass intake is a polity total too, so it also becomes a
#' density by division and is also charged only to cells with an LPJmL
#' grassland stand. Under the default divisor the polity's grassland gives up
#' the coverage share of what its herd ate, and the rest is grazed off nothing.
#'
#' The coverage is the same one measured for the excreta above: 98.6% of the
#' LUH2 grassland area globally at 2010, but 0.68 for Greece, 0.77 for Somalia,
#' 0.82 for Indonesia and 0.87 for the United Kingdom. Weighting each polity by
#' LPJmL's own grazing removal as a stand-in for WHEP's intake (1,100 Tg C at
#' 2010, against the 1,188 Tg C the SOC branch reports at 2020), 1.8% of the
#' grazed carbon is removed from nothing; 50 of 175 polities lose more than 1%
#' of their grassland carbon input to the choice and 11 more than 5%.
#'
#' The two bases are alternatives, not fallbacks, and the chosen one is
#' recorded in `method_grazed_area`:
#'
#' - `"luh2_grassland"` (default, the published behaviour): divide by the
#'   polity's whole LUH2 grassland area. The density on a charged cell is then
#'   the polity's true mean grazing pressure, but the polity gives up less
#'   carbon than its herd ate.
#' - `"charged_grassland"`: divide by the LUH2 grassland area of the cells the
#'   density is charged to, so the grassland gives up exactly the carbon the
#'   herd removed. The cost is that the whole national herd is then charged to
#'   the modelled subset of the pasture, raising the removal density there by
#'   the reciprocal of the coverage (1.46x for Greece, 1.29x for Somalia).
#'
#' The two are not a strict improvement on one another, which is why the
#' default is unchanged: the first conserves the per-hectare density, the
#' second conserves the mass. On the probe above, switching lowers the global
#' grassland plant carbon input by 20.2 Tg C at 2010 (-0.13%; -0.13% at 1960
#' and -0.14% at 2020) and by up to 8.2% for a single polity. Neither basis
#' reaches the uncovered hectares themselves: [build_carbon_balance()] gives
#' them a grassland pool with a zero carbon input, which is the larger defect
#' of the two and is tracked separately (whep#1146).
#' @inheritSection whep_polity_columns Polity columns
#' @source LPJmL run net primary production and harvested carbon; grassland and
#'   natural carbon inputs per the WHEP historical carbon-balance design.
#' @export
#' @examples
#' build_grass_natural_carbon_inputs(example = TRUE)
build_grass_natural_carbon_inputs <- function(
  resolution = c("grid", "polity"),
  method_grazing = c("whep", "lpjml"),
  method_natural_hf = c("woody_share", "woody"),
  method_natural_c = c("litterfall", "npp"),
  data = list(),
  years = NULL,
  run_dir = NULL,
  excreta_area_basis = c(
    "luh2_grassland",
    "charged_grassland",
    "luh2_all_grassland"
  ),
  grazed_area_basis = c("luh2_grassland", "charged_grassland"),
  humified_weighting = c("area", "c_mass"),
  example = FALSE
) {
  resolution <- rlang::arg_match(resolution)
  method_grazing <- rlang::arg_match(method_grazing)
  method_natural_hf <- rlang::arg_match(method_natural_hf)
  method_natural_c <- rlang::arg_match(method_natural_c)
  basis <- rlang::arg_match(excreta_area_basis)
  grazed_basis <- rlang::arg_match(grazed_area_basis)
  humified_weighting <- rlang::arg_match(humified_weighting)
  if (isTRUE(example)) {
    return(.example_grass_natural_carbon_inputs())
  }
  d <- .gn_resolve_inputs(data, years, run_dir)
  natural <- .gn_natural_input(d, method_natural_hf, method_natural_c)
  grassland <- .gn_grassland_input(d, method_grazing, basis, grazed_basis)
  out <- dplyr::bind_rows(natural, grassland) |>
    dplyr::mutate(
      method_excreta_area = basis,
      method_grazed_area = grazed_basis,
      method_humified_weighting = humified_weighting
    ) |>
    .gn_finalise(
      resolution,
      d$land_use,
      humified_weighting = humified_weighting
    ) |>
    tibble::as_tibble()
  .scip_carry_list(out, c(d, data))
}

# -- Input resolution ---------------------------------------------------------

# `excreta` alone has no reader fallback: the `applied` stream is a livestock
# pipeline output, not a readable input, so the grazing-excreta term is live
# only when a caller injects it. Nothing in the package does -- neither
# build_carbon_inputs() nor build_carbon_balance() passes one -- so the
# excreta-area choice below is dormant on the in-repo pipelines and reaches a
# published number only through a caller that supplies the stream.
.gn_resolve_inputs <- function(data, years = NULL, run_dir = NULL) {
  cg <- data$country_grid %||% .sci_read_country_grid(geographic_key = "polity")
  lu <- data$land_use %||% .cb_read_land_use(years)
  cg <- .cb_to_polity_only(cg, allow_static = TRUE)
  lu <- .cb_to_polity_only(lu)
  list(
    net_c = .gn_resolve_net_c(data, years, run_dir),
    country_grid = cg,
    land_use = lu,
    excreta = .gn_ensure_territory(data$excreta),
    livestock_intake = .gn_ensure_territory(data$livestock_intake),
    residue_humification = data$residue_humification %||%
      whep::residue_humification
  )
}

# The pin seam. Everything that needs the LPJmL run -- the three NetCDF reads
# and the per-stand PFT algebra -- lives behind this one helper, and its output
# schema IS the pinned artifact's schema. That is deliberate: the pin then
# carries only LPJmL-derived quantities, so nothing downstream (the grazing
# excreta, either humification fraction, the polity attachment) is silently
# baked into it. A caller-supplied table always wins; a resolvable run
# directory is read next; the pin is the default so a user who has never run
# LPJmL still gets the real layer.
.gn_resolve_net_c <- function(data, years, run_dir = NULL) {
  if (!is.null(data$net_c)) {
    return(.gn_check_net_c(data$net_c, "data$net_c"))
  }
  if (.gn_can_read_run(data, run_dir)) {
    return(.gn_net_c_from_lpjml(data, years, run_dir))
  }
  # Deliberately NOT year-filtered at the read. `.gn_check_grassland_schema()`
  # is a VINTAGE guard on the artifact -- it refuses a pin that predates the
  # grazing split -- and it can only fire when it can see grassland rows.
  # Handed a year slice instead of the whole pin, a request for years the pin
  # thinly covers (or does not cover at all) would present as "no grassland
  # rows", skip the refusal, and accept the very layer whose acceptance
  # double-subtracts LPJmL's grazing. The pin is ~537 MB, so reading it whole
  # costs seconds; the guard is worth more than that.
  .read_lpjml_pin(.gn_net_c_alias()) |>
    .gn_check_net_c(.gn_net_c_alias()) |>
    .filter_years_if_present(years)
}

# RESOLVED 2026-08-25. This note previously said the shipped pin was an
# eleven-band sum missing three natural PFTs, and that the pin path therefore
# returned numbers ~7% below the run path (whep#807, established 2026-08-18).
# That was true of the pin as it stood then and is no longer true: the four
# LPJmL-derived pins were regenerated together from the 6.1.1 socn_diag run,
# and `lpjml-grass-natural-net-c` rose +7.12% at 2010 as the fix reached pin
# users (see NEWS).
#
# Re-measured 2026-08-25 against the run: the pin equals the FOURTEEN-band
# natural sum with a maximum absolute difference of 0 across 56,008 matched
# cells at 2010. Pin and run paths now agree exactly.
#
# Left in place rather than deleted because the stale version of this comment
# was itself cited as evidence that the pin is still eleven-band, so a reader
# arriving from that claim needs to find the correction here.
.gn_net_c_alias <- function() {
  "lpjml-grass-natural-net-c"
}

# A run is readable when the caller passed a run directory, the shared env var
# is set, or every per-PFT input was supplied directly (the injected-data path
# the tests use, which needs no run at all).
.gn_can_read_run <- function(data, run_dir) {
  supplied <- !is.null(data$npp) &&
    !is.null(data$harvestc) &&
    !is.null(data$stand_frac)
  supplied ||
    !is.null(.resolve_whep_path(
      run_dir,
      "WHEP_LPJML_RUN_DIR",
      required = FALSE
    ))
}

.gn_check_net_c <- function(x, source) {
  .check_columns(
    x,
    c("lon", "lat", "year", "land_use", "npp_c_mgc_ha_yr"),
    source
  )
  .gn_check_grassland_schema(x, source)
  tibble::as_tibble(x)
}

# On grassland rows `npp_c_mgc_ha_yr` is the WHOLE production of the grassland
# stands, and `net_c_mgc_ha_yr` is what LPJmL's own grazing left of it. Before
# the grazing split there was one column, `npp_c_mgc_ha_yr`, and it held the
# net quantity -- so the same name means two different things either side of
# that change, differing by exactly the flux `method_grazing` chooses between.
# A grassland layer without `net_c_mgc_ha_yr` is therefore refused rather than
# read under either meaning: taken as gross it would double-subtract the
# grazing, taken as net it would drop WHEP's.
.gn_check_grassland_schema <- function(x, source) {
  no_grass <- !rlang::has_name(x, "land_use") ||
    !any(x$land_use == "grassland", na.rm = TRUE)
  if (no_grass || rlang::has_name(x, "net_c_mgc_ha_yr")) {
    return(invisible(x))
  }
  alias <- .gn_net_c_alias()
  cli::cli_abort(c(
    "The grassland rows of {.field {source}} carry no
     {.field net_c_mgc_ha_yr}.",
    i = "That layer predates the grazing split, so its
         {.field npp_c_mgc_ha_yr} is already net of LPJmL's grazing and
         cannot be told apart from the whole production.",
    i = "Regenerate {.val {alias}}, or pass {.arg run_dir}, to get both
         columns."
  ))
}

# Derive the net carbon density per cell, year and land-use class from the run:
# natural sums the fourteen natural PFT densities (one shared stand, never
# harvested); grassland takes the stand-area-weighted mean of the rainfed and
# irrigated net (NPP - harvest) densities.
.gn_net_c_from_lpjml <- function(data, years, run_dir = NULL) {
  # Whether this call is actually reading a run. A caller that injected npp
  # is not, so the litterfall layer must be injected too rather than fetched
  # from whatever WHEP_LPJML_RUN_DIR happens to point at -- which would make
  # an injected-data path, and every test using one, read a real NetCDF.
  read_run <- is.null(data$npp)
  npp <- data$npp %||% read_lpjml_npp("npp", years = years, run_dir = run_dir)
  harvestc <- data$harvestc %||%
    read_lpjml_npp("harvestc", years = years, run_dir = run_dir)
  stand_frac <- data$stand_frac %||%
    .gn_read_stand_frac(run_dir = run_dir, years = years)
  .gn_check_natural_pfts(npp)
  natural <- .scip_gn_natural_agg(npp) |>
    .gn_attach_litterfall(data, years, run_dir, read_run)
  grassland <- .gn_grassland_net(npp, harvestc, stand_frac)
  grassland$land_use <- rep("grassland", nrow(grassland))
  out <- data.table::rbindlist(
    list(natural, grassland),
    use.names = TRUE,
    fill = TRUE
  )
  keep_cols <- c(
    "lon",
    "lat",
    "year",
    "land_use",
    "npp_c_mgc_ha_yr",
    intersect(
      c("net_c_mgc_ha_yr", "litterfall_c_mgc_ha_yr", "woody_share"),
      names(out)
    )
  )
  out <- out[, keep_cols, with = FALSE]
  data.table::setDF(out)
  .scip_carry_list(
    tibble::as_tibble(out),
    list(npp, harvestc, stand_frac, data$litterfall_nv, data$natural_cover)
  )
}

.scip_gn_natural_agg <- function(npp) {
  keep <- npp$name_pft %in% .gn_natural_pfts()
  if (!any(keep)) {
    return(tibble::tibble(
      lon = npp$lon[0L],
      lat = npp$lat[0L],
      year = npp$year[0L],
      npp_c_mgc_ha_yr = numeric(),
      woody_share = numeric(),
      land_use = character()
    ))
  }
  val <- pmax(npp$value[keep], 0)
  is_woody <- npp$name_pft[keep] %in% .gn_woody_natural_pfts()
  dt <- data.table::setDT(list(
    lon = npp$lon[keep],
    lat = npp$lat[keep],
    year = npp$year[keep],
    .tot = val,
    .w = data.table::fifelse(is_woody, val, 0)
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year"),
    .SDcols = c(".tot", ".w")
  ]
  tot <- agg[[".tot"]]
  w <- agg[[".w"]]
  tibble::tibble(
    lon = agg$lon,
    lat = agg$lat,
    year = agg$year,
    npp_c_mgc_ha_yr = tot * 0.01,
    woody_share = data.table::fifelse(tot <= 0, 1, w / tot),
    land_use = rep("natural", nrow(agg))
  )
}

# Per-STAND natural litterfall, attached when the run carries it.
#
# litfallc_nv is a whole-CELL density and pft_npp is per-stand, so the two
# only sit in one table after dividing by the natural stand fraction. That
# division is self-limiting on the 1750-2023 run -- the largest per-stand
# value is 44.5 MgC/ha/yr and it falls at stand fraction 0.74, not at a small
# one -- so no floor is imposed.
#
# Runs before 2026-08-27 wrote neither litfallc_nv nor fpc, so the column is
# simply absent there and `method_natural_c = "litterfall"` says so rather
# than quietly using production instead.
.gn_attach_litterfall <- function(
  natural,
  data,
  years,
  run_dir,
  read_run = TRUE
) {
  litterfall <- data$litterfall_nv
  cover <- data$natural_cover
  if (is.null(litterfall) || is.null(cover)) {
    if (!read_run || !.gn_has_litterfall_outputs(run_dir)) {
      return(natural)
    }
    litterfall <- litterfall %||%
      read_lpjml_litterfall("nv", years = years, run_dir = run_dir)
    cover <- cover %||%
      read_lpjml_natural_cover(years = years, run_dir = run_dir)
  }
  key <- c("lon", "lat", "year")
  lit_dt <- data.table::setDT(list(
    lon = litterfall$lon,
    lat = litterfall$lat,
    year = litterfall$year,
    .lit = litterfall$litterfall_c_mgc_ha_yr
  ))
  cov_keep <- !is.na(cover$natural_stand_frac) & cover$natural_stand_frac > 0
  cov_dt <- data.table::setDT(list(
    lon = cover$lon[cov_keep],
    lat = cover$lat[cov_keep],
    year = cover$year[cov_keep],
    .frac = cover$natural_stand_frac[cov_keep]
  ))
  joined <- cov_dt[lit_dt, on = key, nomatch = NULL, allow.cartesian = TRUE]
  per_stand <- data.table::setDT(list(
    lon = joined$lon,
    lat = joined$lat,
    year = joined$year,
    litterfall_c_mgc_ha_yr = joined[[".lit"]] / joined[[".frac"]]
  ))
  nat_dt <- data.table::setDT(as.list(natural))
  out <- per_stand[nat_dt, on = key, allow.cartesian = TRUE]
  out_cols <- c(
    key,
    "litterfall_c_mgc_ha_yr",
    setdiff(names(natural), c(key, "litterfall_c_mgc_ha_yr"))
  )
  data.table::setcolorder(out, out_cols)
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# Both files, or neither: the per-cell to per-stand conversion needs the
# stand fraction, so litterfall without fpc is not usable.
.gn_has_litterfall_outputs <- function(run_dir) {
  dir <- tryCatch(.resolve_run_dir(run_dir), error = function(e) NULL)
  if (is.null(dir)) {
    return(FALSE)
  }
  all(file.exists(file.path(dir, c("litfallc_nv.nc", "fpc.nc"))))
}

# The nine natural PFTs that are woody. The remaining five of
# `.gn_natural_pfts()` -- three grasses, a flood-tolerant graminoid and
# Sphagnum moss -- are not, and they carry 28.1% of natural net primary
# production at 2010, so a single woody humification coefficient is applied
# to more than a quarter of a flux that is not wood.
.gn_woody_natural_pfts <- function() {
  c(
    "tropical broadleaved evergreen tree",
    "tropical broadleaved evergreen tree floodtolerant",
    "tropical broadleaved raingreen tree",
    "temperate needleleaved evergreen tree",
    "temperate broadleaved evergreen tree",
    "temperate broadleaved summergreen tree",
    "boreal needleleaved evergreen tree",
    "boreal broadleaved summergreen tree",
    "boreal needleleaved summergreen tree"
  )
}

# Woody share of a cell-year's natural production, by CARBON. Weighting by
# area instead would understate it, because forest out-produces the
# non-forest it would be weighted against. A cell with no production at all
# gets 1, which reproduces the previous woody constant rather than inventing
# a split for a stand that is not growing.
.gn_woody_share <- function(value, woody) {
  total <- sum(value)
  if (total <= 0) {
    return(1)
  }
  sum(value[woody]) / total
}

.gn_net_c_class <- function(net_c, class) {
  net_c |>
    dplyr::filter(.data$land_use == class) |>
    dplyr::select(
      "lon",
      "lat",
      "year",
      "npp_c_mgc_ha_yr",
      dplyr::any_of("net_c_mgc_ha_yr"),
      dplyr::any_of("litterfall_c_mgc_ha_yr"),
      dplyr::any_of("woody_share")
    )
}

# The natural-land PFT names (natural stand: trees plus the natural grasses and
# moss), matching pft_npp.nc bands 1-14 in LPJmL 6.x. Joined by name, never band
# index, because pft_npp.nc and pft_harvestc.nc order their bands differently.
#
# LPJmL 5.x had eleven; 6.x adds the flood-tolerant tropical tree, the
# flood-tolerant C3 graminoid and Sphagnum moss. Measured on
# global_1901-2023_spinup_300_our_inputs_lpjml611, the three carry 7.30% of
# natural net primary production at 2010 (7.85 of 107.53 PgC) in 35,639 of
# 56,008 land cells, rising from 3.31% in 1901 to 8.92% in 2023.
.gn_natural_pfts <- function() {
  c(
    "tropical broadleaved evergreen tree",
    "tropical broadleaved raingreen tree",
    "temperate needleleaved evergreen tree",
    "temperate broadleaved evergreen tree",
    "temperate broadleaved summergreen tree",
    "boreal needleleaved evergreen tree",
    "boreal broadleaved summergreen tree",
    "boreal needleleaved summergreen tree",
    "Tropical C4 grass",
    "Temperate C3 grass",
    "Polar C3 grass",
    "tropical broadleaved evergreen tree floodtolerant",
    "C3 graminoid flood tolerant",
    "Sphagnum moss"
  )
}

.gn_grassland_pfts <- function() {
  c("rainfed grassland", "irrigated grassland")
}

# The natural PFT bands a per-PFT LPJmL file actually carries. LPJmL writes the
# natural PFTs first and every managed band is prefixed "rainfed " or
# "irrigated ", so the natural block is whatever precedes the first managed
# band. Used only to compare the file against .gn_natural_pfts().
.gn_natural_bands_present <- function(npp) {
  dt <- unique(data.table::setDT(list(
    npft = npp$npft,
    name_pft = npp$name_pft
  )))
  names_in_order <- dt$name_pft[order(dt$npft)]
  managed <- stringr::str_detect(
    names_in_order,
    "^(rainfed|irrigated) "
  )
  if (!any(managed)) {
    return(names_in_order)
  }
  names_in_order[seq_len(which(managed)[1] - 1L)]
}

# Guard the name-keyed natural-PFT selection against an LPJmL run whose natural
# PFT set is wider than .gn_natural_pfts(). The selection is a `%in%` filter, so
# a band the run writes but the list omits contributes zero carbon with no error
# and no warning. That is how 6.x's three additions went unnoticed after the 5.x
# list stopped matching the run (whep#400); the list now covers 6.x, and this
# guard is what makes the next such divergence visible instead of silent.
# Warns rather than aborts so a newer LPJmL still runs, just loudly.
#
# Deliberately does NOT check the reverse direction. A caller may legitimately
# pass a subset of bands (every test fixture does), so a name in the list with
# no matching band is not evidence of a rename at this seam.
.gn_check_natural_pfts <- function(npp) {
  extra <- setdiff(.gn_natural_bands_present(npp), .gn_natural_pfts())
  if (length(extra) > 0) {
    cli::cli_warn(c(
      "Ignoring {length(extra)} natural PFT
       band{cli::qty(length(extra))}{?s} the LPJmL run writes but
       {.fun .gn_natural_pfts} does not list: {.val {extra}}.",
      i = "Their net primary production is excluded from the natural-land
           carbon input."
    ))
  }
  invisible(npp)
}

# -- Natural-land carbon input ------------------------------------------------

# Natural land is not harvested, so its input is the sum of the natural PFT
# NPP densities (they coexist in one stand), converted to MgC/ha.
.gn_natural_input <- function(
  d,
  method_natural_hf = "woody_share",
  method_natural_c = "litterfall"
) {
  hf_woody <- .gn_humified(d$residue_humification, "woody_residue")
  hf_herb <- .gn_humified(d$residue_humification, "weed")
  rows <- .gn_net_c_class(d$net_c, "natural")
  hf <- .gn_natural_hf(rows, method_natural_hf, hf_woody, hf_herb)
  column <- .gn_natural_c_column(rows, method_natural_c)
  rows |>
    .gn_zero_litter_no_prod(column) |>
    dplyr::rename(c_input_mgc_ha_yr = dplyr::all_of(column)) |>
    dplyr::select(
      -dplyr::any_of(
        setdiff(c("npp_c_mgc_ha_yr", "litterfall_c_mgc_ha_yr"), column)
      )
    ) |>
    dplyr::mutate(humified_fraction = hf) |>
    dplyr::select(-dplyr::any_of("woody_share")) |>
    .gn_attach_polity(d$country_grid) |>
    dplyr::mutate(
      land_use = "natural",
      # Not "..._minus_harvest": `harvestc` is read for the grassland branch
      # only, and natural land is never harvested, so nothing is subtracted
      # here. The old label claimed a subtraction that does not happen, which
      # obscured that this class receives the whole of its PFTs' primary
      # production -- the term that sets its equilibrium (whep#799).
      method_c_input = paste0("lpjml_", method_natural_c)
    )
}

# A natural stand that produced nothing dropped nothing. The pin's litterfall
# is NA, not zero, on the cells whose natural NPP is zero (612 of 58,795
# natural rows at 2000, every one of them at zero production; none with
# production and no litter), because the run masks its litter output where
# no natural PFT grows. Left as NA, those cells would carry an NA input into
# the balance where production books a zero. So the NA is closed to zero
# ONLY where production is exactly zero; a missing litter value on a cell
# that did produce stays NA, as a gap to be seen rather than absorbed.
.gn_zero_litter_no_prod <- function(rows, column) {
  if (
    column != "litterfall_c_mgc_ha_yr" ||
      !rlang::has_name(rows, "npp_c_mgc_ha_yr")
  ) {
    return(rows)
  }
  dplyr::mutate(
    rows,
    litterfall_c_mgc_ha_yr = dplyr::if_else(
      is.na(.data$litterfall_c_mgc_ha_yr) &
        !is.na(.data$npp_c_mgc_ha_yr) &
        .data$npp_c_mgc_ha_yr == 0,
      0,
      .data$litterfall_c_mgc_ha_yr
    )
  )
}

# Which column carries natural land's carbon input.
#
# `"npp"` is the whole of the natural PFTs' primary production.
# `"litterfall"` is what LPJmL actually returns to the soil, which is the
# physically right quantity: production also contains the increment that stays
# in living biomass, plus what fire and land conversion remove. Measured at
# 2010, litterfall is 0.917 times production on near-pure natural cells and
# 0.844 across all cells carrying natural vegetation, so the choice moves
# natural equilibrium carbon by that factor.
#
# Asking for litterfall when the layer has none aborts. Falling back to
# production would be a silent method substitution, and the two differ by far
# more than a rounding.
.gn_natural_c_column <- function(rows, method_natural_c) {
  if (identical(method_natural_c, "npp")) {
    return("npp_c_mgc_ha_yr")
  }
  if (!rlang::has_name(rows, "litterfall_c_mgc_ha_yr")) {
    cli::cli_abort(c(
      "The natural carbon layer carries no {.field litterfall_c_mgc_ha_yr}.",
      i = "Only runs from 2026-08-27 write {.val litfallc_nv} and {.val fpc}.",
      i = "Regenerate {.val lpjml-grass-natural-net-c} from such a run, pass",
      i = "{.arg run_dir}, or use {.code method_natural_c = 'npp'}."
    ))
  }
  "litterfall_c_mgc_ha_yr"
}
# The natural class's humification fraction.
#
# `"woody_share"` (default) carbon-weights the tabulated woody and
# herbaceous coefficients by the share of natural production the run's woody
# PFTs actually made, per cell and per year. HSOC's residence time is
# (1 - hf) / 0.48 + hf / 0.02, so this one scalar is the largest single lever
# on natural-land equilibrium carbon: 0.325 holds 17.7 years of input where
# the herbaceous 0.1153 holds 7.6. Carbon-weighted it becomes 0.266 at 2010
# (woody share 0.719), for 14.8 years and a 0.84x equilibrium.
#
# Sphagnum moss is grouped with the herbaceous PFTs because
# [residue_humification] has no peat coefficient. Peat stabilises carbon far
# more efficiently than grass, so that grouping errs low -- but moss is only
# 0.73% of natural production, so it cannot matter either way. Flagged rather
# than filled with an invented value.
#
# `"woody"` is the previous behaviour: the woody constant everywhere.
#
# A net-carbon layer with no `woody_share` column -- a pin built before this
# existed -- falls back to the constant and says so. Guessing a share would
# be worse than keeping a documented constant.
.gn_natural_hf <- function(rows, method_natural_hf, hf_woody, hf_herb) {
  if (identical(method_natural_hf, "woody")) {
    return(hf_woody)
  }
  if (!rlang::has_name(rows, "woody_share")) {
    cli::cli_warn(c(
      "!" = "The natural carbon layer carries no {.field woody_share}, so",
      " " = "the humification fraction stays at the woody constant",
      " " = "{.val {hf_woody}}.",
      "i" = "Regenerate {.val lpjml-grass-natural-net-c}, or supply",
      " " = "{.code data$net_c} from a run directory, to carbon-weight it."
    ))
    return(hf_woody)
  }
  share <- dplyr::coalesce(rows$woody_share, 1)
  share * hf_woody + (1 - share) * hf_herb
}
# -- Grassland carbon input ---------------------------------------------------

# Grassland input: the plant carbon the grazers left on the stand, plus the
# excreta they returned to it. Which grazers those are is `method_grazing`;
# which grassland hectares the excreta total is divided by is `basis`, which
# only bites under `"whep"` -- `"lpjml"` returns no WHEP excreta to divide.
.gn_grassland_input <- function(
  d,
  method_grazing = "whep",
  basis = "luh2_grassland",
  grazed_basis = "luh2_grassland"
) {
  # Grass litter (weed coefficient) and grazing excreta (excreta coefficient,
  # ~2.2x higher) humify differently; carbon-weight the two so each stream keeps
  # its own humification fraction, matching the crop path (.sci_humified_fraction).
  hf_plant <- .gn_humified(d$residue_humification, "weed")
  hf_excreta <- .gn_humified(d$residue_humification, "excreta")
  net <- .gn_net_c_class(d$net_c, "grassland") |>
    .gn_attach_polity(d$country_grid) |>
    .gn_extend_to_luh2(d$land_use, d$excreta, basis)
  net |>
    .gn_grazing_terms(d, method_grazing, basis, grazed_basis) |>
    dplyr::mutate(
      c_input_mgc_ha_yr = .data$plant_c + .data$excreta_c,
      humified_fraction = dplyr::if_else(
        .data$c_input_mgc_ha_yr > 0,
        (.data$plant_c * hf_plant + .data$excreta_c * hf_excreta) /
          .data$c_input_mgc_ha_yr,
        hf_plant
      ),
      land_use = "grassland",
      method_c_input = .gn_grassland_method(method_grazing)
    ) |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "year",
      "land_use",
      "c_input_mgc_ha_yr",
      "humified_fraction",
      "method_c_input"
    )
}

# The two grazing methods, as the plant and excreta carbon densities each
# leaves on the grassland. They differ in whose herd eats and whose herd
# defecates, and in nothing else: both start from the same LPJmL layer and
# both return one `plant_c` plus one `excreta_c` per cell-year.
.gn_grazing_terms <- function(net, d, method_grazing, basis, grazed_basis) {
  # A layer with no grassland has nothing to charge, so it must not demand
  # the grazing inputs either -- the natural-land tests build exactly that.
  if (nrow(net) == 0) {
    return(dplyr::mutate(net, plant_c = .data$npp_c_mgc_ha_yr, excreta_c = 0))
  }
  if (identical(method_grazing, "lpjml")) {
    .gn_warn_unused_whep_grazing(d)
    return(dplyr::mutate(
      net,
      plant_c = .data$net_c_mgc_ha_yr,
      excreta_c = 0
    ))
  }
  .gn_check_whep_grazing(d, net$year)
  areas <- .gn_grass_area(d$land_use, d$country_grid, net, return_both = TRUE)
  grazed <- .gn_grazed_density(
    d$livestock_intake,
    d$land_use,
    d$country_grid,
    net,
    grazed_basis,
    areas = areas
  )
  excreta <- .gn_excreta_density(
    d$excreta,
    d$land_use,
    d$country_grid,
    net,
    basis,
    areas = areas
  )
  key <- c("polity_code", "year")
  net_cols <- names(net)
  n_dt <- data.table::setDT(as.list(net))
  g_dt <- data.table::setDT(as.list(grazed))
  e_dt <- data.table::setDT(as.list(excreta))
  out <- g_dt[n_dt, on = key, allow.cartesian = TRUE]
  out <- e_dt[out, on = key, allow.cartesian = TRUE]
  out_cols <- c(
    net_cols,
    setdiff(c("grazed_c_mgc_ha_yr", "excreta_c_mgc_ha_yr"), net_cols)
  )
  data.table::setcolorder(out, out_cols)
  gc_val <- out[["grazed_c_mgc_ha_yr"]]
  gc_val <- data.table::fifelse(is.na(gc_val), 0, as.numeric(gc_val))
  ec_val <- out[["excreta_c_mgc_ha_yr"]]
  ec_val <- data.table::fifelse(is.na(ec_val), 0, as.numeric(ec_val))
  data.table::set(out, j = "grazed_c", value = gc_val)
  data.table::set(
    out,
    j = "plant_c",
    value = pmax(out[["npp_c_mgc_ha_yr"]] - gc_val, 0)
  )
  data.table::set(out, j = "excreta_c", value = ec_val)
  data.table::setDF(out)
  .gn_warn_grazing_over_prod(tibble::as_tibble(out), d$land_use)
}

# Grassland hectares per CELL, for weighting the floored-carbon report. The
# sibling `.gn_grass_area()` totals per polity-year, which is the denominator
# the density is built on; this is the area each cell contributes, which is
# what turns a per-hectare shortfall back into a mass.
.gn_cell_grass_area <- function(land_use) {
  keep <- .scip_tolower_fast(land_use$land_use) == "grassland"
  keep <- keep %in% TRUE
  if (!any(keep)) {
    return(tibble::tibble(
      lon = land_use$lon[0L],
      lat = land_use$lat[0L],
      year = land_use$year[0L],
      cell_grass_ha = numeric()
    ))
  }
  dt <- data.table::setDT(list(
    lon = land_use$lon[keep],
    lat = land_use$lat[keep],
    year = land_use$year[keep],
    cell_grass_ha = land_use$area_ha[keep]
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year"),
    .SDcols = "cell_grass_ha"
  ]
  data.table::setDF(agg)
  tibble::as_tibble(agg)
}

.gn_grassland_method <- function(method_grazing) {
  if (identical(method_grazing, "lpjml")) {
    "lpjml_npp_minus_harvest"
  } else {
    "lpjml_npp_minus_whep_grazing"
  }
}

# WHEP's grazing is a polity total spread uniformly over the polity's
# grassland, so a cell less productive than the polity mean can be asked for
# more carbon than it grew. The excess is not removable and the input is
# floored at zero, which breaks the removal's mass balance -- so say how much
# rather than absorbing it silently. A large share here means the grazing
# estimate and the production layer disagree, which is a finding, not a
# rounding.
.gn_warn_grazing_over_prod <- function(rows, land_use = NULL) {
  over <- rows$grazed_c > rows$npp_c_mgc_ha_yr
  if (!any(over, na.rm = TRUE)) {
    return(rows)
  }
  short <- rows$grazed_c - rows$npp_c_mgc_ha_yr
  # Weight by each cell's grassland hectares. Unweighted, these are per-hectare
  # DENSITIES, so a 1 ha cell short by 4 MgC/ha and a 10,000 ha cell short by
  # 0.01 counted the same -- and the quantity a reader needs is the mass that
  # did not get removed, not a mean of densities.
  area <- if (is.null(land_use)) NULL else .gn_cell_grass_area(land_use)
  mass <- NULL
  if (!is.null(area)) {
    r_dt <- data.table::setDT(list(
      lon = rows$lon,
      lat = rows$lat,
      year = rows$year
    ))
    a_dt <- data.table::setDT(as.list(area))
    w <- a_dt[r_dt, on = c("lon", "lat", "year"), allow.cartesian = TRUE]
    ha <- w[["cell_grass_ha"]]
    ha <- data.table::fifelse(is.na(ha), 0, as.numeric(ha))
    mass <- list(
      unremoved = sum(pmax(short, 0) * ha, na.rm = TRUE),
      asked = sum(rows$grazed_c * ha, na.rm = TRUE),
      area_over = sum(ha[over], na.rm = TRUE),
      area_all = sum(ha, na.rm = TRUE)
    )
  }
  msg <- c(
    "!" = "WHEP's grazing exceeds grassland production on
           {sum(over, na.rm = TRUE)} of {nrow(rows)} cell-year{?s}."
  )
  if (is.null(mass)) {
    lost <- sum(short[over], na.rm = TRUE)
    asked <- sum(rows$grazed_c, na.rm = TRUE)
    msg <- c(
      msg,
      "i" = "Their input is floored at zero, leaving
             {round(100 * lost / max(asked, .Machine$double.eps), 2)}% of the
             grazed carbon DENSITY unremoved (no land-use layer supplied, so
             this is unweighted by area and is not a mass)."
    )
  } else {
    pct <- 100 * mass$unremoved / max(mass$asked, .Machine$double.eps)
    pct_area <- 100 * mass$area_over / max(mass$area_all, .Machine$double.eps)
    msg <- c(
      msg,
      "i" = "Their input is floored at zero, leaving
             {round(mass$unremoved / 1e6, 1)} Tg C unremoved, which is
             {round(pct, 2)}% of the grazed carbon.",
      "i" = "Those cells hold {round(mass$area_over / 1e6, 1)} Mha,
             {round(pct_area, 2)}% of the grassland area."
    )
  }
  cli::cli_warn(msg)
  rows
}

# Under LPJmL's own grazing module the feces and urine are already inside the
# layer (pft_harvestc is uptake NET of them), so WHEP's excreta must not be
# added on top. Refusing it loudly is the point: adding it was a silent
# double count of the same return.
.gn_warn_unused_whep_grazing <- function(d) {
  supplied <- c(
    if (!is.null(d$excreta)) "excreta",
    if (!is.null(d$livestock_intake)) "livestock_intake"
  )
  if (length(supplied) == 0) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "Ignoring {.field data${supplied}} under
           {.code method_grazing = \"lpjml\"}.",
    "i" = "LPJmL's own grazing is already in the layer: its
           {.val pft_harvestc} is the uptake net of the feces and urine it
           returned to the stand, so adding WHEP's excreta would count that
           return twice.",
    "i" = "Use {.code method_grazing = \"whep\"} to charge the grassland
           WHEP's own grazing and excreta instead."
  ))
}

# The "whep" method has no fallback: it needs WHEP's removal AND WHEP's
# return. With only one of them the class would be biased by the whole of the
# other, and with neither it would silently become ungrazed grassland -- an
# input LPJmL's own grazing was, at least, subtracted from.
.gn_check_whep_grazing <- function(d, years) {
  missing <- .gn_missing_grazing_inputs(d)
  if (length(missing) > 0) {
    .gn_abort_missing_grazing(missing)
  }
  .check_columns(
    d$livestock_intake,
    c("year", "territory", "feed_quality", "intake_dm_t"),
    "data$livestock_intake"
  )
  .gn_check_grazing_years(d$livestock_intake, years)
}

# Which of the two the caller did not supply. Split out of the check above so
# an entry point can ask the same question before it reads anything: the check
# above is unavoidably late, because it sits behind the grassland layer (a
# layer with no grassland must not demand grazing inputs at all), and
# `build_carbon_balance()` on its own defaults therefore spent 5m37s reading
# the cropland inputs, the LUH2 areas and the 537 MB grassland pin before
# reaching it (whep#1120). Neither input has a reader to fall back on --
# `excreta` is a livestock-pipeline output, not a readable one -- so absence
# is decidable from `data` alone.
.gn_missing_grazing_inputs <- function(data) {
  c(
    if (is.null(data$livestock_intake)) "livestock_intake",
    if (is.null(data$excreta)) "excreta"
  )
}

# One wording for the refusal, wherever it is raised, so an early entry check
# and the late layer check cannot drift into two different remedies.
.gn_abort_missing_grazing <- function(missing, call = rlang::caller_env()) {
  # Prefix each name, not just the first: `data${missing}` put the `data$`
  # outside cli's collapse, so two missing inputs read "data$livestock_intake
  # and excreta" and named only one of them in full.
  wanted <- paste0("data$", missing)
  cli::cli_abort(
    c(
      "{.code method_grazing = \"whep\"} needs {.field {wanted}}.",
      i = "{.field livestock_intake} is the {.fun redistribute_feed} result
           and {.field excreta} the {.field applied} stream of
           {.fun build_livestock_nutrient_flows}. Neither has a reader to
           fall back on, so both must be supplied through {.arg data}.",
      i = "Use {.code method_grazing = \"lpjml\"} to charge the grassland the
           model's own grazing instead."
    ),
    call = call
  )
}

# A year the intake table does not reach at all is a gap in WHEP's feed
# chain, not a year nothing grazed, and the two are indistinguishable once
# the missing rows become a zero removal. A polity with no rows in a year the
# table DOES cover is a genuine zero and passes.
.gn_check_grazing_years <- function(intake, years) {
  gap <- setdiff(
    sort(unique(as.integer(years))),
    unique(as.integer(intake$year))
  )
  if (length(gap) == 0) {
    return(invisible(intake))
  }
  cli::cli_abort(c(
    "{.field data$livestock_intake} covers no row for {length(gap)}
     requested year{?s}: {.val {utils::head(gap, 10)}}.",
    i = "Reading them as ungrazed would make a gap in WHEP's feed chain look
         like grassland nobody grazed.",
    i = "Extend the intake table over the requested years, restrict
         {.arg years}, or use {.code method_grazing = \"lpjml\"}."
  ))
}

# Grazed-biomass carbon density (MgC/ha of grassland), uniform per polity:
# WHEP's realised grass intake over the polity's grassland area. `feed_quality
# == "grass"` is the pasture-grass intake, whether grazed in place or cut and
# carried -- both remove the carbon from the grassland stand. The deficit
# substitute the feed cascade adds when grass runs short carries
# `feed_quality == "substitute"` and is deliberately not counted: it comes out
# of the non-grass supply, not off the sward. Dry matter is converted at the
# package's carbon-to-dry-matter fraction, the same constant
# [build_grass_availability()] uses in the other direction, so the removal is
# on the same basis as the supply it was allocated from.
.gn_grazed_density <- function(
  intake,
  land_use,
  country_grid,
  charged = NULL,
  basis = "luh2_grassland",
  areas = NULL
) {
  grazed_c <- .gn_grazed_mass(intake, grass_access_shares()$w_c_dm)
  if (is.null(areas)) {
    areas <- .gn_grass_area(
      land_use,
      country_grid,
      charged,
      return_both = TRUE
    )
  }
  total_area <- areas$total
  charged_area <- areas$charged
  .gn_report_grazed_area(grazed_c, total_area, charged_area, basis)
  grass_area <- if (basis == "charged_grassland") charged_area else total_area
  grazed_c |>
    dplyr::inner_join(grass_area, by = c("polity_code", "year")) |>
    dplyr::mutate(
      grazed_c_mgc_ha_yr = dplyr::if_else(
        .data$grass_area_ha > 0,
        .data$grazed_c_mg / .data$grass_area_ha,
        0
      )
    ) |>
    dplyr::select("polity_code", "year", "grazed_c_mgc_ha_yr") |>
    .gn_check_grazed_mass(grazed_c, charged_area, basis)
}

# Report the grassland hectares in the LUH2 basis but not in the charged set,
# as the grazed carbon the divisor choice either removes from nothing or
# concentrates on the covered hectares. Silent when the two agree, and silent
# when no grass was grazed at all -- a zero share is not a finding, and a zero
# total would make the percentage NaN.
.gn_report_grazed_area <- function(grazed_c, total_area, charged_area, basis) {
  gap <- total_area |>
    dplyr::inner_join(grazed_c, by = c("polity_code", "year")) |>
    dplyr::left_join(
      dplyr::rename(charged_area, charged_ha = "grass_area_ha"),
      by = c("polity_code", "year")
    ) |>
    dplyr::mutate(charged_ha = dplyr::coalesce(.data$charged_ha, 0)) |>
    dplyr::filter(.data$charged_ha < .data$grass_area_ha)
  lost <- sum(gap$grazed_c_mg * (1 - gap$charged_ha / gap$grass_area_ha))
  if (nrow(gap) == 0 || lost <= 0) {
    return(invisible(gap))
  }
  share <- signif(100 * lost / sum(grazed_c$grazed_c_mg), 3)
  uncovered <- signif(sum(gap$grass_area_ha - gap$charged_ha), 3)
  lost <- signif(lost, 3)
  cli::cli_warn(c(
    "!" = "{nrow(gap)} polity-year{?s} hold {uncovered} ha of LUH2 grassland
      with no LPJmL grassland stand.",
    i = if (basis == "luh2_grassland") {
      "{.val {basis}} divides by those hectares too, so {lost} MgC
       ({share}%) of the grazed carbon is removed from nothing."
    } else {
      "{.val {basis}} removes their {lost} MgC ({share}%) of grazed carbon
       from the covered hectares instead."
    }
  ))
  invisible(gap)
}

# The conservation assertion a mass-conserving basis must satisfy: the carbon
# the charged hectares give up equals the polity's grass intake carbon. It is
# the removal BEFORE the zero floor, which is the quantity the divisor
# controls; how much of it a cell cannot actually give up is
# `.gn_warn_grazing_over_prod()`'s report, a separate defect. A relative
# tolerance, because the density is a division; polities whose charged
# grassland area is zero are excluded (they have nowhere to take it from).
.gn_check_grazed_mass <- function(density, grazed_c, charged_area, basis) {
  if (basis == "luh2_grassland") {
    return(density)
  }
  bad <- density |>
    dplyr::inner_join(grazed_c, by = c("polity_code", "year")) |>
    dplyr::inner_join(charged_area, by = c("polity_code", "year")) |>
    dplyr::filter(.data$grass_area_ha > 0) |>
    dplyr::mutate(
      removed_c_mg = .data$grazed_c_mgc_ha_yr * .data$grass_area_ha
    ) |>
    dplyr::filter(
      abs(.data$removed_c_mg - .data$grazed_c_mg) >
        1e-8 * pmax(abs(.data$grazed_c_mg), 1)
    )
  if (nrow(bad) > 0) {
    cli::cli_abort(c(
      "{.val {basis}} must take from every polity its whole grazed carbon,
       but {nrow(bad)} polity-year{?s} do{?es/} not.",
      i = "Worst: {.val {bad$polity_code[1]}} at {.val {bad$year[1]}},
           {round(bad$removed_c_mg[1], 3)} against
           {round(bad$grazed_c_mg[1], 3)} MgC."
    ))
  }
  density
}

# Total grazed carbon (MgC) per polity-year: tonnes of grass dry matter times
# the carbon fraction (1 t DM = 1 Mg DM, so the product is already MgC).
#
# `"grass"` is redistribute_feed()'s vocabulary. A supplied intake whose label
# has moved matches no row here, the density join below finds nothing, and
# `.gn_grazing_terms()` coalesces the missing density to zero: every grassland
# cell then keeps its whole NPP as litter while `method_c_input` still says
# `"lpjml_npp_minus_whep_grazing"`, and the charged-mass conservation check
# holds vacuously over no rows (whep#1034). So the label is asserted first.
.gn_grazed_mass <- function(intake, w_c_dm) {
  check_labels_supplied(
    intake,
    "feed_quality",
    "grass",
    details = c(
      i = "{.arg data$livestock_intake} is the {.fn redistribute_feed}
           result; its {.val grass} rows are the carbon grazing removes."
    )
  )
  intake <- .gn_ensure_territory(intake)
  out <- intake |>
    dplyr::filter(.data$feed_quality == "grass") |>
    dplyr::summarise(
      grazed_dm_t = sum(.data$intake_dm_t, na.rm = TRUE),
      .by = c("year", "territory")
    )
  pol_val <- .nb_territory_to_polity(out$territory, out$year)
  dplyr::transmute(
    out,
    polity_code = pol_val,
    year = as.integer(.data$year),
    grazed_c_mg = .data$grazed_dm_t * w_c_dm
  )
}

.gn_ensure_territory <- function(tbl) {
  if (!is.data.frame(tbl) || rlang::has_name(tbl, "territory")) {
    return(tbl)
  }
  if (
    .has_populated_polity_key(tbl, "polity_code") ||
      .has_populated_polity_key(tbl, "reporting_polity_code")
  ) {
    resolved <- .ensure_polity_key(tbl)
    return(dplyr::mutate(
      resolved,
      territory = as.character(.data$polity_code)
    ))
  }
  tbl
}

# Per-cell grassland carbon densities (MgC/ha), both per grassland stand,
# floored at zero and area-weighted over the rainfed/irrigated stands by their
# stand fractions: `npp_c_mgc_ha_yr` is the WHOLE production and
# `net_c_mgc_ha_yr` is what LPJmL's own grazing left of it (NPP - harvest).
# Carrying both is what lets `method_grazing` choose whose herd grazes the
# stand; collapsing them here, as this layer used to, baked LPJmL's livestock
# module into the pin. A grassland stand absent from the cell (no stand
# fraction) gets zero weight, so a nominal zero-NPP band does not dilute the
# productive stand's density; when no stand carries a fraction the density is a
# simple mean (see .ci_wmean).
.gn_grassland_net <- function(npp, harvestc, stand_frac) {
  pfts <- .gn_grassland_pfts()
  n_keep <- npp$name_pft %in% pfts
  h_keep <- harvestc$name_pft %in% pfts
  if (!any(n_keep)) {
    return(tibble::tibble(
      lon = npp$lon[0L],
      lat = npp$lat[0L],
      year = npp$year[0L],
      npp_c_mgc_ha_yr = numeric(),
      net_c_mgc_ha_yr = numeric()
    ))
  }
  j_cols <- c("lon", "lat", "year", "name_pft")
  npp_dt <- data.table::setDT(list(
    lon = npp$lon[n_keep],
    lat = npp$lat[n_keep],
    year = npp$year[n_keep],
    name_pft = npp$name_pft[n_keep],
    value = npp$value[n_keep]
  ))
  harv_dt <- data.table::setDT(list(
    lon = harvestc$lon[h_keep],
    lat = harvestc$lat[h_keep],
    year = harvestc$year[h_keep],
    name_pft = harvestc$name_pft[h_keep],
    .harv = harvestc$value[h_keep]
  ))
  sf_dt <- data.table::setDT(list(
    lon = stand_frac$lon,
    lat = stand_frac$lat,
    year = stand_frac$year,
    name_pft = stand_frac$name_pft,
    stand_frac = stand_frac$stand_frac
  ))
  dt <- harv_dt[npp_dt, on = j_cols, allow.cartesian = TRUE]
  dt <- sf_dt[dt, on = j_cols, allow.cartesian = TRUE]
  val <- dt$value
  harv <- dt[[".harv"]]
  harv <- data.table::fifelse(is.na(harv), 0, as.numeric(harv))
  sf <- dt$stand_frac
  sf <- data.table::fifelse(is.na(sf), 0, as.numeric(sf))
  gross_c <- pmax(val, 0)
  net_c <- pmax(val - harv, 0)
  keep <- (sf > 0 | net_c > 0) %in% TRUE
  if (!any(keep)) {
    return(tibble::tibble(
      lon = npp$lon[0L],
      lat = npp$lat[0L],
      year = npp$year[0L],
      npp_c_mgc_ha_yr = numeric(),
      net_c_mgc_ha_yr = numeric()
    ))
  }
  sf_k <- sf[keep]
  gc_k <- gross_c[keep]
  nc_k <- net_c[keep]
  kdt <- data.table::setDT(list(
    lon = dt$lon[keep],
    lat = dt$lat[keep],
    year = dt$year[keep],
    .sf = sf_k,
    .gw = gc_k * sf_k,
    .nw = nc_k * sf_k,
    .gc = gc_k,
    .nc = nc_k
  ))
  g_cols <- c("lon", "lat", "year")
  agg <- kdt[,
    lapply(.SD, sum),
    by = g_cols,
    .SDcols = c(".sf", ".gw", ".nw")
  ]
  sw <- agg[[".sf"]]
  npp_out <- agg[[".gw"]] / sw
  net_out <- agg[[".nw"]] / sw
  zero_w <- which(!is.na(sw) & sw == 0)
  if (length(zero_w) > 0L) {
    zm <- kdt[
      agg[zero_w, g_cols, with = FALSE],
      on = g_cols,
      lapply(.SD, mean),
      by = .EACHI,
      .SDcols = c(".gc", ".nc")
    ]
    npp_out[zero_w] <- zm[[".gc"]]
    net_out[zero_w] <- zm[[".nc"]]
  }
  tibble::tibble(
    lon = agg$lon,
    lat = agg$lat,
    year = agg$year,
    npp_c_mgc_ha_yr = npp_out * 0.01,
    net_c_mgc_ha_yr = net_out * 0.01
  )
}

# Grazing-excreta carbon density (MgC/ha of grassland), uniform per polity:
# total applied grazing-excreta carbon (tonnes C = MgC) over grassland area.
# WHICH grassland area is `excreta_area_basis` (see the exported function's
# documentation section): the polity's whole LUH2 grassland area, or only the
# hectares the density is charged to. `charged` is the grassland cell table the
# density will be joined onto, which is what makes the difference measurable
# here rather than downstream. Returns zero density when no excreta is injected.
.gn_excreta_density <- function(
  excreta,
  land_use,
  country_grid,
  charged = NULL,
  basis = "luh2_grassland",
  areas = NULL
) {
  if (is.null(excreta)) {
    return(tibble::tibble(
      polity_code = character(),
      year = integer(),
      excreta_c_mgc_ha_yr = numeric()
    ))
  }
  grass_c <- .gn_grass_excreta_mass(excreta)
  if (is.null(areas)) {
    areas <- .gn_grass_area(
      land_use,
      country_grid,
      charged,
      return_both = TRUE
    )
  }
  total_area <- areas$total
  charged_area <- areas$charged
  .gn_report_excreta_area(grass_c, total_area, charged_area, basis)
  grass_area <- if (basis == "charged_grassland") charged_area else total_area
  grass_c |>
    dplyr::inner_join(grass_area, by = c("polity_code", "year")) |>
    dplyr::mutate(
      excreta_c_mgc_ha_yr = dplyr::if_else(
        .data$grass_area_ha > 0,
        .data$excreta_c_mg / .data$grass_area_ha,
        0
      )
    ) |>
    dplyr::select("polity_code", "year", "excreta_c_mgc_ha_yr") |>
    .gn_check_excreta_mass(grass_c, charged_area, basis)
}

# Add a grassland row for every LUH2 grassland cell the LPJmL run has no
# grassland stand in, carrying zero net primary production, so the excreta
# density divided by the whole LUH2 grassland area is charged to all of it.
# Only for `excreta_area_basis = "luh2_all_grassland"`, and only when excreta is
# actually supplied: without it these rows would add nothing but zeroes.
.gn_extend_to_luh2 <- function(net, land_use, excreta, basis) {
  if (basis != "luh2_all_grassland" || is.null(excreta)) {
    return(net)
  }
  keep <- (.scip_tolower_fast(land_use$land_use) == "grassland" &
    land_use$area_ha > 0) %in%
    TRUE
  if (!any(keep)) {
    return(net)
  }
  keys <- c("lon", "lat", "polity_code", "year")
  lu_dt <- unique(data.table::setDT(list(
    lon = round(land_use$lon[keep], 2),
    lat = round(land_use$lat[keep], 2),
    polity_code = land_use$polity_code[keep],
    year = land_use$year[keep]
  )))
  net_keys <- data.table::setDT(list(
    lon = net$lon,
    lat = net$lat,
    polity_code = net$polity_code,
    year = net$year
  ))
  extra <- lu_dt[!net_keys, on = keys]
  if (nrow(extra) == 0L) {
    return(net)
  }
  data.table::set(extra, j = "npp_c_mgc_ha_yr", value = 0)
  data.table::setDF(extra)
  dplyr::bind_rows(tibble::as_tibble(extra), net)
}

# Report the grassland hectares in the LUH2 basis but not in the charged set --
# the quantity the divisor choice turns into either lost carbon or a raised
# density. Silent when the two agree, which is what a fully covered polity set
# (and every hand-built fixture) looks like.
.gn_report_excreta_area <- function(grass_c, total_area, charged_area, basis) {
  gap <- total_area |>
    dplyr::inner_join(grass_c, by = c("polity_code", "year")) |>
    dplyr::left_join(
      dplyr::rename(charged_area, charged_ha = "grass_area_ha"),
      by = c("polity_code", "year")
    ) |>
    dplyr::mutate(charged_ha = dplyr::coalesce(.data$charged_ha, 0)) |>
    dplyr::filter(.data$charged_ha < .data$grass_area_ha)
  if (nrow(gap) == 0) {
    return(invisible(gap))
  }
  lost <- sum(gap$excreta_c_mg * (1 - gap$charged_ha / gap$grass_area_ha))
  share <- signif(100 * lost / sum(grass_c$excreta_c_mg), 3)
  uncovered <- signif(sum(gap$grass_area_ha - gap$charged_ha), 3)
  lost <- signif(lost, 3)
  cli::cli_warn(c(
    "!" = "{nrow(gap)} polity-year{?s} hold {uncovered} ha of LUH2 grassland
      with no LPJmL grassland stand.",
    i = if (basis == "luh2_grassland") {
      "{.val {basis}} divides by those hectares too, so {lost} MgC
       ({share}%) of the grazing excreta carbon is charged to nothing."
    } else {
      "{.val {basis}} charges their {lost} MgC ({share}%) of grazing excreta
       carbon to the covered hectares instead."
    }
  ))
  invisible(gap)
}

# The conservation assertion the two mass-conserving bases must satisfy: the
# carbon the charged hectares receive equals the polity's grazing excreta
# carbon. A relative tolerance, because the density is a division; polities
# whose grassland area is zero in the charged set legitimately receive nothing
# and are excluded (they have nowhere to put it).
.gn_check_excreta_mass <- function(density, grass_c, charged_area, basis) {
  if (basis == "luh2_grassland") {
    return(density)
  }
  bad <- density |>
    dplyr::inner_join(grass_c, by = c("polity_code", "year")) |>
    dplyr::inner_join(charged_area, by = c("polity_code", "year")) |>
    dplyr::filter(.data$grass_area_ha > 0) |>
    dplyr::mutate(
      charged_c_mg = .data$excreta_c_mgc_ha_yr * .data$grass_area_ha
    ) |>
    dplyr::filter(
      abs(.data$charged_c_mg - .data$excreta_c_mg) >
        1e-8 * pmax(abs(.data$excreta_c_mg), 1)
    )
  if (nrow(bad) > 0) {
    cli::cli_abort(c(
      "{.val {basis}} must charge every polity its whole grazing excreta
       carbon, but {nrow(bad)} polity-year{?s} do{?es/} not.",
      i = "Worst: {.val {bad$polity_code[1]}} at {.val {bad$year[1]}},
           {round(bad$charged_c_mg[1], 3)} against
           {round(bad$excreta_c_mg[1], 3)} MgC."
    ))
  }
  density
}

# Total grazing-excreta carbon (MgC) applied to grassland per polity-year.
.gn_grass_excreta_mass <- function(excreta) {
  excreta <- .gn_ensure_territory(excreta)
  out <- excreta |>
    dplyr::filter(.data$land_use == "Grassland") |>
    dplyr::summarise(
      excreta_c_mg = sum(.data$applied_c, na.rm = TRUE),
      .by = c("year", "territory")
    )
  pol_val <- .nb_territory_to_polity(out$territory, out$year)
  dplyr::transmute(
    out,
    polity_code = pol_val,
    year = as.integer(.data$year),
    excreta_c_mg = .data$excreta_c_mg
  )
}

# Total grassland area (ha) per polity-year from the land-use layer. The
# read_luh2_landuse() grid contract has already scaled area_ha by the cell's
# polity fraction, so the country-grid join only validates the compartment and
# must not apply that fraction a second time. `cells`, when given, restricts the
# sum to those (lon, lat, polity_code, year) compartments -- the grassland cells
# the excreta density is charged to, as opposed to every grassland hectare LUH2
# reports.
.gn_grass_area <- function(
  land_use,
  country_grid,
  cells = NULL,
  return_both = FALSE
) {
  cg <- .normalize_carbon_support(country_grid) |>
    dplyr::select("lon", "lat", "polity_code")
  keep <- (.scip_tolower_fast(land_use$land_use) == "grassland") %in% TRUE
  grass_raw <- land_use[keep, , drop = FALSE]
  grass <- dplyr::inner_join(
    grass_raw,
    cg,
    by = c("lon", "lat", "polity_code")
  )
  g_dt <- data.table::setDT(list(
    lon = round(grass$lon, 2),
    lat = round(grass$lat, 2),
    polity_code = grass$polity_code,
    year = grass$year,
    grass_area_ha = grass$area_ha
  ))
  if (is.null(cells)) {
    tot <- .scip_gn_sum_grass_pol(g_dt)
    if (return_both) {
      return(list(total = tot, charged = tot))
    }
    return(tot)
  }
  keys <- c("lon", "lat", "polity_code", "year")
  c_dt <- unique(data.table::setDT(list(
    lon = cells$lon,
    lat = cells$lat,
    polity_code = cells$polity_code,
    year = cells$year
  )))
  charged_dt <- g_dt[c_dt, on = keys, nomatch = NULL]
  if (return_both) {
    return(list(
      total = .scip_gn_sum_grass_pol(g_dt),
      charged = .scip_gn_sum_grass_pol(charged_dt)
    ))
  }
  .scip_gn_sum_grass_pol(charged_dt)
}

.scip_gn_sum_grass_pol <- function(dt) {
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      polity_code = dt$polity_code[0L],
      year = dt$year[0L],
      grass_area_ha = numeric()
    ))
  }
  agg <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = "grass_area_ha"
  ]
  data.table::setDF(agg)
  tibble::as_tibble(agg)
}

# -- Shared helpers -----------------------------------------------------------

.scip_tolower_fast <- function(x) {
  if (length(x) == 0L) {
    return(character(0L))
  }
  u <- unique(x)
  stringr::str_to_lower(u)[match(x, u)]
}

# Attach the overlapping polities to each cell via the country grid; a border
# cell keeps every polity it overlaps.
.gn_attach_polity <- function(cells, country_grid) {
  cg <- .normalize_carbon_support(country_grid)
  cg_dt <- data.table::setDT(list(
    lon = round(cg$lon, 2),
    lat = round(cg$lat, 2),
    polity_code = cg$polity_code
  ))
  c_cols <- names(cells)
  c_dt <- data.table::setDT(as.list(cells))
  data.table::set(c_dt, j = "lon", value = round(c_dt$lon, 2))
  data.table::set(c_dt, j = "lat", value = round(c_dt$lat, 2))
  out <- cg_dt[
    c_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  out_cols <- c(c_cols, setdiff("polity_code", c_cols))
  data.table::setcolorder(out, out_cols)
  data.table::setDF(out)
  tibble::as_tibble(out)
}

.gn_humified <- function(residue_humification, input_type) {
  v <- residue_humification$humified_fraction[
    residue_humification$input_type == input_type
  ]
  if (length(v) != 1L) {
    cli::cli_abort(
      "{.field residue_humification} needs one {.val {input_type}} row."
    )
  }
  v
}

# Grid output keeps the per-cell per-class rows; polity output aggregates to
# (polity_code, year, land_use) area-weighting the per-hectare densities by the
# matching land-use area so total carbon mass is conserved. Under
# `humified_weighting = "area"` (default, Policy 18), `humified_fraction` uses
# the legacy area-weighted mean; under `"c_mass"`, it weights by total carbon
# input mass (`c_input * area_ha`) to conserve total humified carbon input.
# A class absent from the supplied land-use layer retains the equal-weight
# fallback.
.gn_finalise <- function(
  x,
  resolution,
  land_use,
  humified_weighting = c("area", "c_mass")
) {
  humified_weighting <- rlang::arg_match(humified_weighting)
  if (resolution == "grid") {
    return(whep_carry_access(tibble::as_tibble(x), x, land_use))
  }
  if (nrow(x) == 0L) {
    empty <- tibble::tibble(
      polity_code = x$polity_code[0L],
      year = x$year[0L],
      land_use = x$land_use[0L],
      c_input_mgc_ha_yr = numeric(),
      humified_fraction = numeric(),
      method_c_input = character(),
      method_excreta_area = character(),
      method_grazed_area = character(),
      method_humified_weighting = character()
    )
    return(whep_carry_access(empty, x, land_use))
  }
  lu_keys <- c("lon", "lat", "polity_code", "year", "land_use")
  lu_dt <- data.table::setDT(list(
    lon = round(land_use$lon, 2),
    lat = round(land_use$lat, 2),
    polity_code = land_use$polity_code,
    year = land_use$year,
    land_use = .scip_tolower_fast(land_use$land_use),
    .area = land_use$area_ha
  ))
  ca_dt <- lu_dt[, lapply(.SD, sum), by = lu_keys, .SDcols = ".area"]
  x_dt <- data.table::setDT(list(
    lon = x$lon,
    lat = x$lat,
    polity_code = x$polity_code,
    year = x$year,
    land_use = x$land_use,
    .c = as.numeric(x$c_input_mgc_ha_yr),
    .hf = as.numeric(x$humified_fraction),
    .mc = x$method_c_input,
    .me = x$method_excreta_area,
    .mg = x$method_grazed_area
  ))
  joined <- ca_dt[x_dt, on = lu_keys, allow.cartesian = TRUE]
  w <- joined[[".area"]]
  w <- data.table::fifelse(is.na(w), 0, as.numeric(w))
  c_val <- joined[[".c"]]
  hf_val <- joined[[".hf"]]
  cw <- c_val * w
  use_cmass <- identical(humified_weighting, "c_mass")
  data.table::set(joined, j = ".w", value = w)
  data.table::set(joined, j = ".cw", value = cw)
  if (use_cmass) {
    hcw <- hf_val * cw
    hfw <- hf_val * w
    data.table::set(
      joined,
      j = ".hcw",
      value = data.table::fifelse(is.na(hcw), 0, hcw)
    )
    data.table::set(
      joined,
      j = ".hfw",
      value = data.table::fifelse(is.na(hfw), 0, hfw)
    )
    data.table::set(
      joined,
      j = ".w_hf",
      value = data.table::fifelse(is.na(hf_val), 0, w)
    )
    sd_cols <- c(".w", ".cw", ".hcw", ".hfw", ".w_hf")
  } else {
    data.table::set(joined, j = ".hfw", value = hf_val * w)
    sd_cols <- c(".w", ".cw", ".hfw")
  }
  pol_keys <- c("polity_code", "year", "land_use")
  agg_s <- joined[,
    lapply(.SD, sum),
    by = pol_keys,
    .SDcols = sd_cols
  ]
  agg_m <- joined[,
    lapply(.SD, `[`, 1L),
    by = pol_keys,
    .SDcols = c(".mc", ".me", ".mg")
  ]
  sw <- agg_s[[".w"]]
  scw <- agg_s[[".cw"]]
  c_out <- scw / sw
  zero_w <- which(!is.na(sw) & sw == 0)
  if (length(zero_w) > 0L) {
    zm <- joined[
      agg_s[zero_w, pol_keys, with = FALSE],
      on = pol_keys,
      lapply(.SD, mean),
      by = .EACHI,
      .SDcols = ".c"
    ]
    c_out[zero_w] <- zm[[".c"]]
  }
  hf_out <- .gn_finalise_hf(
    joined,
    agg_s,
    pol_keys,
    sw,
    scw,
    c_out,
    zero_w,
    use_cmass
  )
  out <- tibble::tibble(
    polity_code = agg_s$polity_code,
    year = agg_s$year,
    land_use = agg_s$land_use,
    c_input_mgc_ha_yr = c_out,
    humified_fraction = hf_out,
    method_c_input = agg_m[[".mc"]],
    method_excreta_area = agg_m[[".me"]],
    method_grazed_area = agg_m[[".mg"]],
    method_humified_weighting = rep(humified_weighting, nrow(agg_s))
  )
  whep_carry_access(out, x, land_use)
}

.gn_finalise_hf <- function(
  joined,
  agg_s,
  pol_keys,
  sw,
  scw,
  c_out,
  zero_w,
  use_cmass
) {
  if (use_cmass) {
    hf_area <- data.table::fifelse(
      agg_s[[".w_hf"]] > 0,
      agg_s[[".hfw"]] / agg_s[[".w_hf"]],
      0
    )
    hf_out <- data.table::fifelse(
      !is.na(scw) & scw > 0,
      agg_s[[".hcw"]] / scw,
      hf_area
    )
    if (length(zero_w) > 0L) {
      hf_out[zero_w] <- .gn_zero_area_hf_cmass(
        joined,
        agg_s[zero_w, pol_keys, with = FALSE],
        pol_keys
      )
    }
    hf_out[is.na(c_out)] <- NA_real_
    return(hf_out)
  }
  hf_out <- agg_s[[".hfw"]] / sw
  zero_hf <- which((!is.na(sw) & sw == 0) | (!is.na(c_out) & c_out == 0))
  if (length(zero_hf) > 0L) {
    zm_hf <- joined[
      agg_s[zero_hf, pol_keys, with = FALSE],
      on = pol_keys,
      lapply(.SD, mean),
      by = .EACHI,
      .SDcols = ".hf"
    ]
    hf_out[zero_hf] <- zm_hf[[".hf"]]
  }
  hf_out[is.na(c_out)] <- NA_real_
  hf_out
}

.gn_zero_area_hf_cmass <- function(joined, keys_dt, pol_keys) {
  sub <- joined[keys_dt, on = pol_keys, nomatch = NULL]
  c_v <- sub[[".c"]]
  hf_v <- sub[[".hf"]]
  hc <- hf_v * c_v
  data.table::set(
    sub,
    j = ".hc0",
    value = data.table::fifelse(is.na(hc), 0, hc)
  )
  data.table::set(
    sub,
    j = ".hf0",
    value = data.table::fifelse(is.na(hf_v), 0, hf_v)
  )
  data.table::set(sub, j = ".n_hf0", value = as.integer(!is.na(hf_v)))
  agg0 <- sub[,
    lapply(.SD, sum),
    by = pol_keys,
    .SDcols = c(".c", ".hc0", ".hf0", ".n_hf0")
  ]
  agg0 <- agg0[keys_dt, on = pol_keys]
  sc <- agg0[[".c"]]
  hf_plain <- data.table::fifelse(
    agg0[[".n_hf0"]] > 0L,
    agg0[[".hf0"]] / agg0[[".n_hf0"]],
    0
  )
  data.table::fifelse(!is.na(sc) & sc > 0, agg0[[".hc0"]] / sc, hf_plain)
}

# -- Default input readers ----------------------------------------------------

# Per-cell managed-grassland stand fractions from the LPJmL run's cftfrac.nc.
# The rainfed and irrigated grassland bands (matched by NamePFT, never band
# index) are sliced per year and reshaped to (lon, lat, year, name_pft,
# stand_frac), keeping only present (finite, positive) stands. The run
# directory follows the shared LPJmL convention (WHEP_LPJML_RUN_DIR).
.gn_read_stand_frac <- function(
  run_dir = NULL,
  years = NULL,
  first_year = NULL
) {
  rlang::check_installed("ncdf4")
  run_dir <- .resolve_run_dir(run_dir)
  path <- file.path(run_dir, "cftfrac.nc")
  if (!file.exists(path)) {
    cli::cli_abort("LPJmL managed-fraction file not found: {.file {path}}.")
  }
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  first_year <- .lpjml_resolve_first_year(nc, first_year, "cftfrac.nc")
  keep <- .lpjml_npp_keep_years(nc, first_year, years)
  parts <- purrr::map(keep, function(ti) {
    .gn_stand_frac_slice(nc, first_year, ti)
  })
  tibble::as_tibble(data.table::rbindlist(parts))
}

# One year's rainfed and irrigated grassland stand fractions, long by name_pft.
.gn_stand_frac_slice <- function(nc, first_year, time_index) {
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  names_pft <- as.character(ncdf4::ncvar_get(nc, "NamePFT"))
  bands <- which(names_pft %in% .gn_grassland_pfts())
  year <- first_year + time_index - 1L
  parts <- purrr::map(bands, function(k) {
    slab <- ncdf4::ncvar_get(
      nc,
      "CFTfrac",
      start = c(1L, 1L, k, time_index),
      count = c(-1L, -1L, 1L, 1L)
    )
    dt <- data.table::data.table(
      lon = rep(lon, times = length(lat)),
      lat = rep(lat, each = length(lon)),
      year = as.integer(year),
      name_pft = names_pft[k],
      stand_frac = as.vector(slab)
    )
    dt[is.finite(stand_frac) & stand_frac > 0]
  })
  data.table::rbindlist(parts)
}
# nolint end

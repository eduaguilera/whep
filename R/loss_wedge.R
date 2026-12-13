# The supply-to-intake loss wedge for the SJOS-N nourishment floor.
#
# The floor asks whether supply CAN meet needs. Food that never reaches a mouth
# has to be allowed for, but only the part that no food system avoids: avoidable
# waste is part of the over-nourishment problem, and inflating the floor by it
# would convert a behaviour problem into an apparent adequacy failure.
#
# omega = 0 is equally wrong. It asserts that 100% of edible loss is eliminable,
# which no food system achieves and which SDG target 12.3 does not even aim at
# (it targets HALVING waste). WRAP's UK household taxonomy shows why the binary
# fails: of 110 kg/person/year, 67 is avoidable, 19 is "possibly avoidable"
# (bread crusts, potato skins) and 25 is unavoidable -- the grey zone is
# comparable in size to the unavoidable class.
#
# Hence the half-of-minimum construction, and hence its framing as a LOWER
# BOUND rather than an estimate of achievable loss. Two things about it must not
# be forgotten, and are repeated in the roxygen because that is where they are
# read:
#
# 1. The two steps do not have the same interpretation. The CONSUMPTION-step
#    minimum is sub-Saharan Africa in every single commodity group (cereals 1%,
#    roots 2%, fruit and vegetables 5%, meat 2%, milk 0.1%), and those are
#    scarcity figures, not efficiency figures. The DISTRIBUTION-step minima are
#    genuine best practice (Europe, North America, and Industrialized Asia for
#    milk and meat).
# 2. Only steps at or after retail are composed. FBS food availability is
#    measured at the retail level and "includes any loss or waste at the retail
#    or consumer level" (FAO, New Food Balances, section II p.4), so the three
#    pre-retail steps of Annex 4 are outside the wedge by construction. FBS
#    element 5123 `Losses` is likewise pre-retail and already netted out of the
#    Food element upstream, so subtracting it would double-count; it is not used
#    here at all.

#' Build the supply-to-intake loss wedge.
#'
#' @description
#' Returns the share of retail-level protein supply that does not become intake,
#' per country and year, and the divisor `1 / (1 - omega)` that turns a
#' requirement into a supply floor. It replaces part of the unsourced 1.35
#' multiplier the SJOS-N axis used to carry (whep#753).
#'
#' Rates come from Gustavsson et al. (2011), *Global food losses and food
#' waste*, FAO, Annex 4, which tabulates loss percentages for seven commodity
#' groups in seven world regions at five food-chain steps. Only the two steps at
#' or after the retail shelf are composed, because FBS food availability is
#' already measured there:
#' `omega_group = 1 - (1 - d/2) * (1 - c/2)`, with `d` and `c` the distribution
#' and consumption rates. Country-year `omega` is the protein-weighted mean of
#' the group values over the supplied food basket, so it varies with a
#' country's diet composition while the underlying rates do not.
#'
#' `method = "gustavsson_half_min"` (default) takes the minimum of each rate
#' across the seven regions and halves it. It is a **deliberate lower bound on
#' unavoidable loss, not an estimate of achievable loss**, for two reasons that
#' the halving does not repair. The consumption-step minimum is sub-Saharan
#' Africa in every commodity group, and those are scarcity figures rather than
#' efficiency figures; the distribution-step minima, by contrast, are genuine
#' best practice. On WHEP's 2010 basket it gives `omega` near 2.5%, which is
#' below FAOSTAT's retail-only median of 2.83% on energy (item 21059) even
#' though this wedge additionally spans the household step -- a different basis
#' and a different statistic, so not a contradiction, but confirmation that the
#' construction is conservative.
#'
#' `"gustavsson_min"` drops the halving and roughly doubles the wedge (near 4.9%
#' on the same basket); `"none"` sets it to zero and makes every floor an
#' explicit lower bound. All are alternatives, never fallbacks: the choice is
#' stamped in `method_loss_wedge`.
#'
#' `"gustavsson_regional_actual"` is the sensitivity arm, and it is **not an
#' unavoidable-loss estimate at all**: it drops both the minimum and the halving
#' and gives each country its Annex 1 region's own observed rates. On the 2010
#' world basket that is 14.2% against the default's 2.5%, a floor divisor of
#' 1.166, spanning 4.1% to 21.4% across countries. Its country structure is
#' contested -- Gustavsson's rich-high gradient is the opposite sign to UNEP's
#' Food Waste Index -- so it quantifies that disagreement rather than resolving
#' it.
#'
#' Annex 1 lists 152 countries, covering 99.0% of 2010 world food protein.
#' Areas outside it take the unweighted mean rate across the seven regions by
#' default (`coverage = "global_mean"`), stamped as such in `method_region`;
#' `"annex1_only"` returns nothing for them instead. Annex 1's "China" does not
#' disambiguate, so both WHEP codes take Industrialized Asia: `CHN` (area 41,
#' "China, mainland") and the aggregate area 351, which carries no `iso3c` and
#' is what the FBS pin reports food on. Keying on `iso3c` alone would drop area
#' 351 and with it a fifth of world food protein.
#'
#' Items that Gustavsson's Annex 2 does not place in a commodity group carry no
#' rate rather than borrowing a neighbour's. They are dropped from the
#' weighting, which gives them the basket's mean wedge implicitly, and their
#' share is reported in `protein_grouped_share` so the choice stays visible. On
#' the 2010 world basket they are 5.0% of food protein, eggs alone being 3.7%;
#' assigning eggs to meat or to dairy instead moves `omega` by less than 0.1
#' percentage points either way.
#'
#' @param data Named list of injected inputs. Supply the basket either as
#'   `protein_supply` (`year`, `polity_code` or legacy `area_code`,
#'   `item_cbs_code`, `protein_t`) or as `cbs_food` (`year`, `polity_code` or
#'   legacy `area_code`, `item_cbs_code`, `food_t`), which is converted through
#'   the same nutrition lookup [build_food_supply()] uses. `biomass_coefs`,
#'   `items_full`, `food_loss_wedge`, `food_loss_item_groups` and
#'   `food_loss_regions` override the packaged tables.
#' @param method `"gustavsson_half_min"` (default), `"gustavsson_min"`,
#'   `"gustavsson_regional_actual"` or `"none"`.
#' @param coverage How areas outside Annex 1's 152 countries are handled by
#'   `"gustavsson_regional_actual"`: `"global_mean"` (default) or
#'   `"annex1_only"`. Ignored by the region-invariant methods.
#' @param protein_basis Passed to the nutrition lookup when the basket is given
#'   as `cbs_food`; see [build_food_supply()]. Defaults to `"edible_portion"`,
#'   matching the supply the floor is compared against.
#' @return A tibble keyed by `year`, `polity_code` (or `area_code` for legacy
#'   callers) with `omega`, `floor_divisor`, `protein_grouped_share`,
#'   `method_loss_wedge` and `method_region`, plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_loss_wedge(
#'   data = list(
#'     protein_supply = tibble::tribble(
#'       ~year, ~area_code, ~item_cbs_code, ~protein_t,
#'       2010L, 10L,        2511L,          100,
#'       2010L, 10L,        2605L,          100
#'     )
#'   )
#' )
build_loss_wedge <- function(
  data = list(),
  method = c(
    "gustavsson_half_min",
    "gustavsson_min",
    "gustavsson_regional_actual",
    "none"
  ),
  coverage = c("global_mean", "annex1_only"),
  protein_basis = c("edible_portion", "whole_commodity", "product_nitrogen")
) {
  method <- rlang::arg_match(method)
  coverage <- rlang::arg_match(coverage)
  protein_basis <- rlang::arg_match(protein_basis)
  groups <- data$food_loss_item_groups %||%
    whep::whep_coef_table("food_loss_item_groups")
  wedge <- data$food_loss_wedge %||% whep::whep_coef_table("food_loss_wedge")
  regions <- data$food_loss_regions

  input <- .lw_protein_supply(data, protein_basis)
  input$supply |>
    .lw_weight(
      groups,
      .lw_region_wedge(wedge, method),
      .lw_assign_regions(
        input$supply,
        regions,
        method,
        coverage,
        input$legacy_map
      )
    ) |>
    dplyr::mutate(
      floor_divisor = 1 / (1 - .data$omega),
      method_loss_wedge = method
    ) |>
    .lw_restore_legacy_area(input$legacy_map) |>
    .add_reporting_polity_columns()
}

# ---- Private helpers -------------------------------------------------------

# The basket, either injected as protein directly or derived from food tonnes
# through the SAME nutrition lookup build_food_supply() uses, so the weights and
# the supply the floor is compared against cannot drift apart. Legacy
# `area_code` inputs are resolved once at Boundary 1 via `.ensure_polity_key()`.
.lw_protein_supply <- function(data, protein_basis) {
  if (!is.null(data$protein_supply)) {
    .check_columns(
      data$protein_supply,
      c("year", "item_cbs_code", "protein_t"),
      "data$protein_supply"
    )
    resolved <- .lw_resolve_boundary(data$protein_supply)
    supply <- dplyr::select(
      resolved$table,
      "year",
      "polity_code",
      "item_cbs_code",
      "protein_t"
    )
    return(list(supply = supply, legacy_map = resolved$legacy_map))
  }
  if (is.null(data$cbs_food)) {
    cli::cli_abort(
      "Supply the basket as {.field data$protein_supply} or
       {.field data$cbs_food}."
    )
  }
  .check_columns(
    data$cbs_food,
    c("year", "item_cbs_code", "food_t"),
    "data$cbs_food"
  )
  resolved <- .lw_resolve_boundary(data$cbs_food)
  supply <- resolved$table |>
    .food_join_nutrition(
      .food_nutrition_lookup(
        data$items_full %||% whep::items_full,
        data$biomass_coefs %||% whep::biomass_coefs,
        protein_basis
      )
    ) |>
    dplyr::summarise(
      protein_t = sum(.data$food_t * .data$protein_frac_kgfm, na.rm = TRUE),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  list(supply = supply, legacy_map = resolved$legacy_map)
}

# Boundary-1 territorial key normalisation. Legacy callers passing `area_code`
# resolve once via `.ensure_polity_key()`; unmapped legacy aggregate codes
# (such as FAOSTAT 351 China) keep a distinct internal key until exit so they
# neither collapse onto one NA bucket nor drop out.
.lw_resolve_boundary <- function(raw) {
  legacy_col <- "area_code"
  has_area <- rlang::has_name(raw, legacy_col)
  resolved <- .ensure_polity_key(raw)
  if (!has_area) {
    return(list(table = resolved, legacy_map = NULL))
  }
  raw_codes <- resolved[[legacy_col]]
  unmapped <- is.na(resolved$polity_code) & !is.na(raw_codes)
  if (any(unmapped)) {
    resolved$polity_code[unmapped] <- .lw_unmapped_key(raw_codes[unmapped])
  }
  legacy_map <- resolved |>
    dplyr::select("year", "polity_code", dplyr::all_of(legacy_col)) |>
    dplyr::distinct(.data$year, .data$polity_code, .keep_all = TRUE)
  list(table = resolved, legacy_map = legacy_map)
}

.lw_unmapped_key <- function(code) {
  paste0("..whep_unmapped_", as.integer(code))
}

.lw_is_unmapped_key <- function(x) {
  !is.na(x) & startsWith(x, "..whep_unmapped_")
}

.lw_restore_legacy_area <- function(out, legacy_map) {
  if (is.null(legacy_map)) {
    return(out)
  }
  out |>
    dplyr::left_join(legacy_map, by = c("year", "polity_code")) |>
    dplyr::select(-"polity_code")
}

# One wedge per region and commodity group. The three region-invariant methods
# collapse to a single pseudo-region so the weighting joins the same way for
# all four; only "gustavsson_regional_actual" keeps Annex 4's regional detail,
# plus a synthesized "global_mean" region for countries Annex 1 omits.
.lw_region_wedge <- function(wedge, method) {
  .check_columns(
    wedge,
    c("region", "loss_group", "step", "loss_pct"),
    "data$food_loss_wedge"
  )
  if (method != "gustavsson_regional_actual") {
    return(dplyr::mutate(
      .lw_group_wedge(method, wedge),
      region = "region_invariant"
    ))
  }
  wedge |>
    dplyr::summarise(
      loss_pct = mean(.data$loss_pct),
      .by = c("loss_group", "step")
    ) |>
    dplyr::mutate(region = "global_mean") |>
    dplyr::bind_rows(
      dplyr::select(wedge, "region", "loss_group", "step", "loss_pct")
    ) |>
    dplyr::summarise(
      omega_group = 1 - prod(1 - .data$loss_pct / 100),
      .by = c("region", "loss_group")
    )
}

# The region each polity-year's rates come from, and where that region came
# from. Never a silent fallback: a polity outside Annex 1 is stamped
# "global_mean", and under `coverage = "annex1_only"` it gets no region and no
# wedge at all.
.lw_assign_regions <- function(
  supply,
  regions,
  method,
  coverage,
  legacy_map = NULL
) {
  polities <- dplyr::distinct(supply, .data$year, .data$polity_code)
  if (method != "gustavsson_regional_actual") {
    return(dplyr::mutate(
      polities,
      region = "region_invariant",
      method_region = "region_invariant"
    ))
  }
  region_vals <- if (is.null(regions)) {
    .lw_default_polity_regions(polities$polity_code, legacy_map)
  } else {
    lookup <- .lw_polity_regions(regions)
    lookup$region[match(polities$polity_code, lookup$polity_code)]
  }
  out <- polities |>
    dplyr::mutate(
      region = region_vals,
      method_region = dplyr::if_else(
        is.na(.data$region),
        NA_character_,
        "annex1"
      )
    )
  if (coverage == "global_mean") {
    out <- dplyr::mutate(
      out,
      method_region = dplyr::coalesce(.data$method_region, "global_mean"),
      region = dplyr::coalesce(.data$region, "global_mean")
    )
  }
  .lw_warn_unregioned(out)
  out
}

# Resolve food-loss regions natively from `whep::polity_regions` on
# `polity_code`. Unmapped legacy aggregate rows (e.g. FAOSTAT 351 China) fall
# back to `.area_region_attributes("food_loss_region")` strictly at Boundary 1.
.lw_default_polity_regions <- function(polity_codes, legacy_map = NULL) {
  pr <- whep::polity_regions
  out <- pr$food_loss_region[match(polity_codes, pr$polity_code)]
  unmapped <- .lw_is_unmapped_key(polity_codes)
  if (any(unmapped) && !is.null(legacy_map)) {
    area_lookup <- .area_region_attributes("food_loss_region")
    raw_codes <- legacy_map$area_code[match(
      polity_codes[unmapped],
      legacy_map$polity_code
    )]
    out[unmapped] <- area_lookup$food_loss_region[match(
      as.integer(raw_codes),
      area_lookup$area_code
    )]
  }
  out
}

# Resolve an injected `data$food_loss_regions` table onto `polity_code`.
# Accepts native `(polity_code, region)` tables directly, or legacy
# `(iso3c, area_code, region)` tables (the packaged `food_loss_regions.csv`
# schema) mapped via `whep::polity_regions` and `whep::polity_area_crosswalk`.
.lw_polity_regions <- function(regions) {
  if (rlang::has_name(regions, "polity_code")) {
    .check_columns(
      regions,
      c("polity_code", "region"),
      "data$food_loss_regions"
    )
    return(
      regions |>
        dplyr::filter(!is.na(.data$polity_code)) |>
        dplyr::transmute(
          polity_code = as.character(.data$polity_code),
          region = .data$region
        ) |>
        dplyr::distinct() |>
        .lw_check_one_region()
    )
  }
  legacy_col <- "area_code"
  .check_columns(
    regions,
    c("iso3c", legacy_col, "region"),
    "data$food_loss_regions"
  )
  pr <- whep::polity_regions
  has_iso <- !is.na(pr$iso3c)
  iso_map <- lapply(split(pr$polity_code[has_iso], pr$iso3c[has_iso]), unique)
  iso_rows <- dplyr::filter(regions, !is.na(.data$iso3c))
  iso_pols <- iso_map[iso_rows$iso3c]
  by_iso <- tibble::tibble(
    polity_code = as.character(unlist(iso_pols, use.names = FALSE)),
    region = rep(iso_rows$region, lengths(iso_pols))
  )

  cw <- whep::polity_area_crosswalk
  cw_codes <- cw[[legacy_col]]
  mapped <- !is.na(cw_codes) & !is.na(cw$polity_code)
  area_map <- lapply(
    split(
      as.character(cw$polity_code[mapped]),
      as.character(as.integer(cw_codes[mapped]))
    ),
    unique
  )
  reg_codes <- regions[[legacy_col]]
  has_code <- !is.na(reg_codes)
  area_codes <- as.integer(reg_codes[has_code])
  area_pols <- purrr::map2(
    area_map[as.character(area_codes)],
    area_codes,
    \(pols, code) if (length(pols) > 0L) pols else .lw_unmapped_key(code)
  )
  by_area <- tibble::tibble(
    polity_code = as.character(unlist(area_pols, use.names = FALSE)),
    region = rep(regions$region[has_code], lengths(area_pols))
  )

  dplyr::bind_rows(by_iso, by_area) |>
    dplyr::distinct() |>
    .lw_check_one_region()
}

# One polity, one region. Two entries placing the same polity in different
# Annex 1 regions would not error downstream: the polity would match both rows
# and its whole basket would be weighted twice, at two different rates.
.lw_check_one_region <- function(polity_regions) {
  codes <- unique(
    polity_regions$polity_code[duplicated(polity_regions$polity_code)]
  )
  if (length(codes) == 0L) {
    return(polity_regions)
  }
  cli::cli_abort(c(
    "{.field data$food_loss_regions} puts {length(codes)} polit{?y/ies} in more
     than one region.",
    "x" = "Polit{cli::qty(length(codes))}{?y/ies}: {codes}.",
    "i" = "Each polity must resolve to one Annex 1 region; two would weight its
           basket twice, at two different rates."
  ))
}

# One wedge per commodity group. The across-region minimum of each step, halved
# for the default method, then composed multiplicatively: the consumption step
# acts on what survives distribution, so adding the two rates would overstate
# the wedge.
.lw_group_wedge <- function(method, wedge) {
  if (method == "none") {
    return(dplyr::mutate(
      dplyr::distinct(wedge, .data$loss_group),
      omega_group = 0
    ))
  }
  halving <- if (method == "gustavsson_half_min") 2 else 1
  wedge |>
    dplyr::summarise(
      rate = min(.data$loss_pct) / 100 / halving,
      .by = c("loss_group", "step")
    ) |>
    dplyr::summarise(
      omega_group = 1 - prod(1 - .data$rate),
      .by = "loss_group"
    )
}

# Protein-weight the group wedges over each polity-year's own basket. Items
# with no Annex 2 group are excluded from both sides of the ratio rather than
# counted at zero loss, and their share is reported.
.lw_weight <- function(supply, groups, region_wedge, polities) {
  .check_columns(
    groups,
    c("item_cbs_code", "loss_group"),
    "data$food_loss_item_groups"
  )
  keyed <- supply |>
    dplyr::left_join(
      dplyr::select(groups, "item_cbs_code", "loss_group"),
      by = "item_cbs_code"
    ) |>
    dplyr::left_join(
      dplyr::select(
        polities,
        "year",
        "polity_code",
        "region",
        "method_region"
      ),
      by = c("year", "polity_code")
    ) |>
    dplyr::left_join(region_wedge, by = c("region", "loss_group")) |>
    dplyr::mutate(grouped = !is.na(.data$omega_group))
  # Distinct output names: reusing `protein_t` here would redefine it before
  # the later expressions read it, and each would then see the polity-year
  # scalar instead of the item column.
  out <- keyed |>
    dplyr::summarise(
      total_t = sum(.data$protein_t, na.rm = TRUE),
      grouped_t = sum(.data$protein_t[.data$grouped], na.rm = TRUE),
      wedge_t = sum(
        (.data$protein_t * .data$omega_group)[.data$grouped],
        na.rm = TRUE
      ),
      .by = c("year", "polity_code", "method_region")
    ) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      omega = dplyr::if_else(
        .data$grouped_t > 0,
        .data$wedge_t / .data$grouped_t,
        NA_real_
      ),
      protein_grouped_share = dplyr::if_else(
        .data$total_t > 0,
        .data$grouped_t / .data$total_t,
        NA_real_
      ),
      method_region = .data$method_region
    )
  .lw_warn_ungrouped(out)
  out
}

# A polity-year whose entire basket falls outside Annex 2 has no basis for a
# wedge at all. That is a mapping failure, not a zero, so it is named. A polity
# that simply has no region is a different problem, reported separately, so it
# is excluded here rather than counted twice.
.lw_warn_ungrouped <- function(out) {
  bad <- dplyr::filter(out, is.na(.data$omega), !is.na(.data$method_region))
  if (nrow(bad) == 0L) {
    return(invisible())
  }
  codes <- unique(bad$polity_code)
  cli::cli_warn(c(
    "!" = "No Annex 2 commodity group covers any protein in {nrow(bad)}
           polity-year{?s}, whose wedge is therefore missing.",
    "i" = "Polit{cli::qty(length(codes))}{?y/ies}: {codes}."
  ))
}

# Under `coverage = "annex1_only"` a polity Annex 1 does not list gets no
# wedge. That is the point of the setting, but it must still be visible.
.lw_warn_unregioned <- function(polities) {
  bad <- dplyr::filter(polities, is.na(.data$region))
  if (nrow(bad) == 0L) {
    return(invisible())
  }
  codes <- unique(bad$polity_code)
  cli::cli_warn(c(
    "!" = "Gustavsson's Annex 1 lists no region for {nrow(bad)}
           polity-year{?s}, whose wedge is therefore missing.",
    "i" = "Polit{cli::qty(length(codes))}{?y/ies}: {codes}.",
    "i" = "Use {.code coverage = \"global_mean\"} to give them the mean rate
           across the seven regions instead."
  ))
}

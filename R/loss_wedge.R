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
#'   `protein_supply` (`year`, `polity_code`, `item_cbs_code`, `protein_t`) or
#'   as `cbs_food` (`year`, `polity_code`, `item_cbs_code`, `food_t`), which is
#'   converted through the same nutrition lookup [build_food_supply()] uses.
#'   `biomass_coefs`, `items_full`, `food_loss_wedge`, `food_loss_item_groups`
#'   and `food_loss_regions` override the packaged tables.
#' @param method `"gustavsson_half_min"` (default), `"gustavsson_min"`,
#'   `"gustavsson_regional_actual"` or `"none"`.
#' @param coverage How areas outside Annex 1's 152 countries are handled by
#'   `"gustavsson_regional_actual"`: `"global_mean"` (default) or
#'   `"annex1_only"`. Ignored by the region-invariant methods.
#' @param protein_basis Passed to the nutrition lookup when the basket is given
#'   as `cbs_food`; see [build_food_supply()]. Defaults to `"edible_portion"`,
#'   matching the supply the floor is compared against.
#' @return A tibble keyed by `year`, `polity_code` with `omega`,
#'   `floor_divisor`, `protein_grouped_share`, `method_loss_wedge` and
#'   `method_region`, plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_loss_wedge(
#'   data = list(
#'     protein_supply = tibble::tribble(
#'       ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
#'       2010L, "AUS-1901-2025", 2511L,          100,
#'       2010L, "AUS-1901-2025", 2605L,          100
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

  supply <- .lw_protein_supply(data, protein_basis)
  supply |>
    .lw_weight(
      groups,
      .lw_region_wedge(wedge, method),
      .lw_assign_regions(supply, regions, method, coverage)
    ) |>
    dplyr::mutate(
      floor_divisor = 1 / (1 - .data$omega),
      method_loss_wedge = method
    ) |>
    .add_reporting_polity_columns()
}

# ---- Private helpers -------------------------------------------------------

# The basket, either injected as protein directly or derived from food tonnes
# through the SAME nutrition lookup build_food_supply() uses, so the weights and
# the supply the floor is compared against cannot drift apart.
.lw_protein_supply <- function(data, protein_basis) {
  if (!is.null(data$protein_supply)) {
    .check_columns(
      data$protein_supply,
      c("year", "item_cbs_code", "protein_t"),
      "data$protein_supply"
    )
    out <- .ensure_polity_key(data$protein_supply) |>
      dplyr::select("year", "polity_code", "item_cbs_code", "protein_t")
    return(whep_carry_access(out, data$protein_supply))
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
  items_in <- data$items_full %||% whep::items_full
  coefs_in <- data$biomass_coefs %||% whep::biomass_coefs
  joined <- .ensure_polity_key(data$cbs_food) |>
    .food_join_nutrition(
      .food_nutrition_lookup(items_in, coefs_in, protein_basis)
    )
  if (nrow(joined) == 0L) {
    out <- tibble::new_tibble(
      list(
        year = .subset2(joined, "year")[0L],
        polity_code = .subset2(joined, "polity_code")[0L],
        item_cbs_code = .subset2(joined, "item_cbs_code")[0L],
        protein_t = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, data$cbs_food, joined, items_in, coefs_in))
  }
  dt <- data.table::setDT(list(
    year = .subset2(joined, "year"),
    polity_code = .subset2(joined, "polity_code"),
    item_cbs_code = .subset2(joined, "item_cbs_code"),
    protein_t = .subset2(joined, "food_t") *
      .subset2(joined, "protein_frac_kgfm")
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "protein_t"
  ]
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, data$cbs_food, joined, items_in, coefs_in)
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
  lp <- as.numeric(.subset2(wedge, "loss_pct"))
  bad_lp <- !is.finite(lp) | lp < 0 | lp >= 100
  if (any(bad_lp)) {
    cli::cli_abort(
      c(
        "{.field data$food_loss_wedge} contains {sum(bad_lp)} invalid
         {.field loss_pct} value{?s}.",
        "x" = "{.field loss_pct} must be finite and in [0, 100).",
        "i" = "Values of 100 or above make the floor divisor infinite or
               negative."
      ),
      class = "whep_loss_wedge_invalid_loss_pct"
    )
  }
  if (method != "gustavsson_regional_actual") {
    out <- dplyr::mutate(
      .lw_group_wedge(method, wedge),
      region = "region_invariant"
    )
    return(whep_carry_access(out, wedge))
  }
  out <- wedge |>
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
  whep_carry_access(out, wedge)
}

# The region each polity-year's rates come from, and where that region came
# from. Never a silent fallback: a polity outside Annex 1 is stamped
# "global_mean", and under `coverage = "annex1_only"` it gets no region and no
# wedge at all.
.lw_assign_regions <- function(
  supply,
  regions,
  method,
  coverage
) {
  yr <- .subset2(supply, "year")
  pol <- .subset2(supply, "polity_code")
  if (length(yr) == 0L) {
    out <- tibble::new_tibble(
      list(
        year = yr[0L],
        polity_code = pol[0L],
        region = character(0L),
        method_region = character(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, supply, regions))
  }
  pol_dt <- unique(data.table::setDT(list(year = yr, polity_code = pol)))
  n_p <- nrow(pol_dt)
  if (method != "gustavsson_regional_actual") {
    out <- tibble::new_tibble(
      list(
        year = pol_dt[["year"]],
        polity_code = pol_dt[["polity_code"]],
        region = rep.int("region_invariant", n_p),
        method_region = rep.int("region_invariant", n_p)
      ),
      nrow = n_p
    )
    return(whep_carry_access(out, supply, regions))
  }
  p_codes <- pol_dt[["polity_code"]]
  region_vals <- if (is.null(regions)) {
    .lw_default_polity_regions(p_codes)
  } else {
    lookup <- .lw_polity_regions(regions)
    lookup$region[data.table::chmatch(p_codes, lookup$polity_code)]
  }
  na_reg <- is.na(region_vals)
  method_vals <- dplyr::if_else(na_reg, NA_character_, "annex1")
  if (coverage == "global_mean" && any(na_reg)) {
    method_vals[na_reg] <- "global_mean"
    region_vals[na_reg] <- "global_mean"
  }
  out <- tibble::new_tibble(
    list(
      year = pol_dt[["year"]],
      polity_code = p_codes,
      region = region_vals,
      method_region = method_vals
    ),
    nrow = n_p
  )
  out <- whep_carry_access(out, supply, regions)
  .lw_warn_unregioned(out)
  out
}

# Resolve food-loss regions natively from `whep::polity_regions` on
# `polity_code`.
.lw_default_polity_regions <- function(polity_codes) {
  pr <- whep::polity_regions
  pr$food_loss_region[data.table::chmatch(polity_codes, pr$polity_code)]
}

# Resolve an injected `data$food_loss_regions` table onto `polity_code`.
# Accepts native `(polity_code, region)` tables directly, or `(iso3c, region)`
# tables (the packaged `food_loss_regions.csv` schema) mapped via
# `whep::polity_regions`.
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
  .check_columns(
    regions,
    c("iso3c", "region"),
    "data$food_loss_regions"
  )
  pr <- whep::polity_regions
  has_iso <- !is.na(pr$iso3c)
  iso_map <- lapply(split(pr$polity_code[has_iso], pr$iso3c[has_iso]), unique)
  iso_rows <- dplyr::filter(regions, !is.na(.data$iso3c))
  iso_pols <- iso_map[iso_rows$iso3c]
  tibble::tibble(
    polity_code = as.character(unlist(iso_pols, use.names = FALSE)),
    region = rep(iso_rows$region, lengths(iso_pols))
  ) |>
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

.lw_check_protein <- function(supply) {
  prot <- as.numeric(.subset2(supply, "protein_t"))
  bad <- is.nan(prot) | (!is.na(prot) & (!is.finite(prot) | prot < 0))
  if (any(bad)) {
    cli::cli_abort(
      c(
        "{.field protein_t} contains {sum(bad)} invalid value{?s}.",
        "x" = "{.field protein_t} weights must be finite and non-negative.",
        "i" = "Negative or infinite protein weights break loss-wedge [0, 1)
               bounds."
      ),
      class = "whep_loss_wedge_invalid_protein"
    )
  }
  invisible(NULL)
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
  .lw_check_protein(supply)
  if (nrow(supply) == 0L) {
    out <- tibble::new_tibble(
      list(
        year = .subset2(supply, "year")[0L],
        polity_code = .subset2(supply, "polity_code")[0L],
        omega = numeric(0L),
        protein_grouped_share = numeric(0L),
        method_region = character(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, supply, groups, region_wedge, polities))
  }

  g_code <- .subset2(groups, "item_cbs_code")
  g_lg <- as.character(.subset2(groups, "loss_group"))
  u_pol_dt <- unique(data.table::setDT(list(
    pol = as.character(.subset2(polities, "polity_code")),
    reg = as.character(.subset2(polities, "region")),
    mr = as.character(.subset2(polities, "method_region"))
  )))
  rw_reg <- as.character(.subset2(region_wedge, "region"))
  rw_lg <- as.character(.subset2(region_wedge, "loss_group"))
  rw_dt <- data.table::setDT(list(reg = rw_reg, lg = rw_lg))

  can_fast <- !anyDuplicated(g_code) &&
    !anyDuplicated(u_pol_dt[["pol"]]) &&
    !anyDuplicated(rw_dt)

  if (!can_fast) {
    return(.lw_weight_fallback(supply, groups, region_wedge, polities))
  }

  rw_regs <- unique(rw_reg)
  rw_lgs <- unique(rw_lg)
  n_reg <- length(rw_regs)
  rw_mat <- matrix(NA_real_, nrow = n_reg, ncol = length(rw_lgs))
  rw_ri <- data.table::chmatch(rw_reg, rw_regs)
  rw_li <- data.table::chmatch(rw_lg, rw_lgs)
  rw_ok <- !is.na(rw_ri) & !is.na(rw_li)
  if (any(rw_ok)) {
    rw_mat[rw_ri[rw_ok] + (rw_li[rw_ok] - 1L) * n_reg] <-
      as.numeric(.subset2(region_wedge, "omega_group"))[rw_ok]
  }

  u_pol <- u_pol_dt[["pol"]]
  u_mr <- u_pol_dt[["mr"]]
  u_reg_id <- data.table::chmatch(u_pol_dt[["reg"]], rw_regs)
  g_lg_id <- data.table::chmatch(g_lg, rw_lgs)

  s_yr <- .subset2(supply, "year")
  s_pol <- as.character(.subset2(supply, "polity_code"))
  s_prot <- as.numeric(.subset2(supply, "protein_t"))

  p_idx <- data.table::chmatch(s_pol, u_pol)
  g_idx <- match(.subset2(supply, "item_cbs_code"), g_code)
  r_id <- u_reg_id[p_idx]
  l_id <- g_lg_id[g_idx]

  ok <- !is.na(r_id) & !is.na(l_id)
  omega_g <- rep(NA_real_, length(s_prot))
  if (any(ok)) {
    omega_g[ok] <- rw_mat[r_id[ok] + (l_id[ok] - 1L) * n_reg]
  }

  grp_ok <- !is.na(omega_g)
  grp_prot <- data.table::fifelse(grp_ok, s_prot, NA_real_)
  wdg_prot <- data.table::fifelse(grp_ok, s_prot * omega_g, NA_real_)

  dt <- data.table::setDT(list(
    year = s_yr,
    polity_code = s_pol,
    total_t = s_prot,
    grouped_t = grp_prot,
    wedge_t = wdg_prot
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code"),
    .SDcols = c("total_t", "grouped_t", "wedge_t")
  ]

  tot <- agg[["total_t"]]
  grp <- agg[["grouped_t"]]
  wdg <- agg[["wedge_t"]]
  agg_pol <- agg[["polity_code"]]
  out <- tibble::new_tibble(
    list(
      year = agg[["year"]],
      polity_code = agg_pol,
      omega = data.table::fifelse(grp > 0, wdg / grp, NA_real_),
      protein_grouped_share = data.table::fifelse(tot > 0, grp / tot, NA_real_),
      method_region = u_mr[data.table::chmatch(agg_pol, u_pol)]
    ),
    nrow = nrow(agg)
  )
  out <- whep_carry_access(out, supply, groups, region_wedge, polities)
  .lw_warn_ungrouped(out)
  out
}

.lw_weight_fallback <- function(supply, groups, region_wedge, polities) {
  .lw_check_protein(supply)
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
  out <- whep_carry_access(out, supply, groups, region_wedge, polities)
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

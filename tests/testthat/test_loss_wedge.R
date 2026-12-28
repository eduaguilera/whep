# Every fixture is injected or reads the PACKAGED coefficient tables, so the
# suite is offline.

.lw_supply <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          100,
    2010L, "AUS-1901-2025", 2605L,          100,
    2010L, "BWA-1966-2025", 2511L,          300
  )
}

testthat::test_that("the half-of-minimum wedge composes the two retail steps", {
  # Cereals take the across-region minimum of Annex 4's Distribution (2%) and
  # Consumption (1%) columns, each halved, composed as
  # 1 - (1 - d/2)(1 - c/2) = 1 - 0.99 * 0.995. Adding the steps instead would
  # give 0.015 and overstate the wedge.
  out <- whep::build_loss_wedge(
    data = list(
      protein_supply = dplyr::filter(
        .lw_supply(),
        .data$polity_code == "BWA-1966-2025"
      )
    )
  )
  testthat::expect_equal(out$omega, 1 - 0.99 * 0.995)
  testthat::expect_false(isTRUE(all.equal(out$omega, 0.01 + 0.005)))
})

testthat::test_that("the wedge is protein-weighted across groups", {
  # Equal protein from cereals (1.495%) and vegetables (6.400%) must give their
  # mean, not either one and not their sum.
  out <- whep::build_loss_wedge(
    data = list(
      protein_supply = dplyr::filter(
        .lw_supply(),
        .data$polity_code == "AUS-1901-2025"
      )
    )
  )
  cereals <- 1 - 0.99 * 0.995
  veg <- 1 - 0.96 * 0.975
  testthat::expect_equal(out$omega, (cereals + veg) / 2)
})

testthat::test_that("gustavsson_min is the unhalved minimum and is larger", {
  half <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_supply())
  )
  full <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_supply()),
    method = "gustavsson_min"
  )
  cereals_full <- 1 - 0.98 * 0.99
  testthat::expect_equal(
    dplyr::filter(full, .data$polity_code == "BWA-1966-2025")$omega,
    cereals_full
  )
  testthat::expect_true(all(full$omega > half$omega))
})

testthat::test_that("none is a real zero, not a missing wedge", {
  out <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_supply()),
    method = "none"
  )
  testthat::expect_equal(unique(out$omega), 0)
  testthat::expect_equal(unique(out$floor_divisor), 1)
  testthat::expect_equal(unique(out$method_loss_wedge), "none")
})

testthat::test_that("the floor divisor inverts the wedge", {
  out <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_supply())
  )
  testthat::expect_equal(out$floor_divisor, 1 / (1 - out$omega))
})

testthat::test_that("items Annex 2 does not name are excluded and reported", {
  # Eggs (2744) carry protein but Gustavsson's Annex 2 gives them no commodity
  # group. They must not silently take a neighbouring group's rate, and their
  # share must be visible rather than absorbed.
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          75,
    2010L, "AUS-1901-2025", 2744L,          25
  )
  out <- whep::build_loss_wedge(data = list(protein_supply = supply))
  testthat::expect_equal(out$omega, 1 - 0.99 * 0.995)
  testthat::expect_equal(out$protein_grouped_share, 0.75)
})

testthat::test_that("a country-year with no grouped protein gets NA, not zero", {
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2744L,          25
  )
  testthat::expect_warning(
    whep::build_loss_wedge(data = list(protein_supply = supply)),
    "commodity group"
  )
  out <- suppressWarnings(
    whep::build_loss_wedge(data = list(protein_supply = supply))
  )
  testthat::expect_true(is.na(out$omega))
  testthat::expect_equal(out$protein_grouped_share, 0)
})

testthat::test_that("food tonnes and injected protein agree", {
  # Deriving the weights from cbs_food must go through the same nutrition
  # lookup build_food_supply() uses, so the wedge is weighted on the very
  # supply the floor is compared against.
  coefs <- tibble::tribble(
    ~Name_biomass, ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM,
    "Wheat",       0.02,        0.02,              0.87,
    "Artichoke",   0.004,       0.004,             0.1
  ) |>
    dplyr::mutate(
      Edible_portion = 1,
      GE_product_edible_portion_MJ_kgFM = 15,
      GE_product_MJ_kgFM = 15
    )
  items <- tibble::tribble(
    ~item_cbs_code, ~Name_biomass,
    2511L,          "Wheat",
    2605L,          "Artichoke"
  )
  food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "AUS-1901-2025", 2511L,          1000,
    2010L, "AUS-1901-2025", 2605L,          1000
  )
  from_food <- whep::build_loss_wedge(
    data = list(cbs_food = food, biomass_coefs = coefs, items_full = items)
  )
  protein <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          1000 * 0.02 * 6.25,
    2010L, "AUS-1901-2025", 2605L,          1000 * 0.004 * 6.25
  )
  from_protein <- whep::build_loss_wedge(
    data = list(protein_supply = protein)
  )
  testthat::expect_equal(from_food$omega, from_protein$omega)
})

testthat::test_that("a missing input column aborts", {
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(protein_supply = dplyr::select(.lw_supply(), -"protein_t"))
    ),
    "protein_t"
  )
  testthat::expect_error(whep::build_loss_wedge(), "protein_supply|cbs_food")
})

testthat::test_that("unknown method values are rejected", {
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(protein_supply = .lw_supply()),
      method = "unep"
    ),
    "arg_match|must be one of|unep"
  )
})

testthat::test_that("the PACKAGED Annex 4 table is locked", {
  # This is the coefficient lock: it reads the shipped CSV, not a fixture, so
  # an edit to inst/extdata/coefs/food_loss_wedge.csv fails here.
  wedge <- whep::whep_coef_table("food_loss_wedge")
  testthat::expect_equal(nrow(wedge), 98L)
  testthat::expect_setequal(wedge$step, c("distribution", "consumption"))
  testthat::expect_equal(dplyr::n_distinct(wedge$region), 7L)
  testthat::expect_equal(dplyr::n_distinct(wedge$loss_group), 7L)
  testthat::expect_true(all(wedge$loss_pct > 0 & wedge$loss_pct <= 100))
  # The seven half-of-minimum group wedges the SJOS-N floor is built on.
  expected <- c(
    cereals = 0.014950,
    roots_tubers = 0.024850,
    oilseeds_pulses = 0.0099750,
    fruits_vegetables = 0.064000,
    meat = 0.029800,
    fish_seafood = 0.054550,
    milk = 0.0029988
  )
  got <- whep:::.lw_group_wedge("gustavsson_half_min", wedge)
  testthat::expect_equal(
    got$omega_group[match(names(expected), got$loss_group)],
    unname(expected),
    tolerance = 1e-6
  )
})

.lw_cereals <- function(polity) {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~protein_t,
    2010L, polity,       2511L,          100
  )
}

testthat::test_that("the regional method uses a region's own unhalved rates", {
  # Spain is Annex 1 Region 1. Europe's cereal rates are 2% distribution and
  # 25% consumption, composed whole -- neither minimised nor halved.
  out <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_cereals("ESP-1800-2025")),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_equal(out$omega, 1 - 0.98 * 0.75)
  testthat::expect_equal(out$method_region, "annex1")
})

testthat::test_that("regional rates differ by region for the same basket", {
  # sub-Saharan Africa's cereal consumption rate is 1% against Europe's 25%.
  # A wedge that did not vary here would not be regional at all.
  spain <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_cereals("ESP-1800-2025")),
    method = "gustavsson_regional_actual"
  )
  nigeria <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_cereals("NGA-1961-2025")),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_equal(nigeria$omega, 1 - 0.98 * 0.99)
  testthat::expect_lt(nigeria$omega, spain$omega)
})

testthat::test_that("China reaches Industrialized Asia natively on polity_code", {
  out <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_cereals("CHN-1950-2025")),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$omega, 1 - 0.98 * 0.80)
  testthat::expect_equal(out$method_region, "annex1")
})

testthat::test_that("areas outside Annex 1 take the global mean, and say so", {
  # Madagascar is in no Annex 1 region. Its wedge must be visibly a fallback,
  # never indistinguishable from a listed country's.
  out <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_cereals("MDG-1882-2025")),
    method = "gustavsson_regional_actual"
  )
  # Mean distribution 2,2,2,2,4,2,4 -> 18/7; mean consumption
  # 25,27,20,1,12,3,10 -> 98/7 = 14.
  mean_dist <- mean(c(2, 2, 2, 2, 4, 2, 4)) / 100
  mean_cons <- mean(c(25, 27, 20, 1, 12, 3, 10)) / 100
  testthat::expect_equal(out$omega, 1 - (1 - mean_dist) * (1 - mean_cons))
  testthat::expect_equal(out$method_region, "global_mean")
})

testthat::test_that("annex1_only refuses to fill instead of filling", {
  testthat::expect_warning(
    whep::build_loss_wedge(
      data = list(protein_supply = .lw_cereals("MDG-1882-2025")),
      method = "gustavsson_regional_actual",
      coverage = "annex1_only"
    ),
    "Annex 1 lists no region"
  )
  out <- suppressWarnings(
    whep::build_loss_wedge(
      data = list(protein_supply = .lw_cereals("MDG-1882-2025")),
      method = "gustavsson_regional_actual",
      coverage = "annex1_only"
    )
  )
  testthat::expect_true(is.na(out$omega))
  testthat::expect_true(is.na(out$method_region))
})

testthat::test_that("the region-invariant methods say they use no region", {
  out <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_cereals("ESP-1800-2025"))
  )
  testthat::expect_equal(out$method_region, "region_invariant")
  testthat::expect_equal(out$omega, 1 - 0.99 * 0.995)
})

testthat::test_that("the PACKAGED region table resolves one region per polity", {
  regions <- whep::whep_coef_table("food_loss_regions")
  wedge <- whep::whep_coef_table("food_loss_wedge")
  testthat::expect_equal(nrow(regions), 153L)
  testthat::expect_setequal(unique(regions$region), unique(wedge$region))
  # Resolution must not hand one polity two regions.
  resolved <- whep:::.lw_polity_regions(regions)
  testthat::expect_equal(anyDuplicated(resolved$polity_code), 0L)
  testthat::expect_true("CHN-1950-2025" %in% resolved$polity_code)
})

testthat::test_that("the PACKAGED item mapping stays inside Annex 2", {
  groups <- whep::whep_coef_table("food_loss_item_groups")
  wedge <- whep::whep_coef_table("food_loss_wedge")
  testthat::expect_equal(anyDuplicated(groups$item_cbs_code), 0L)
  testthat::expect_true(
    all(stats::na.omit(groups$loss_group) %in% unique(wedge$loss_group))
  )
  # A group assignment must carry the Annex 2 clause that licenses it, and an
  # unnamed item must carry no group at all.
  testthat::expect_setequal(
    unique(groups$annex2_basis),
    c("enumerated", "group_title", "not_named")
  )
  testthat::expect_true(
    all(is.na(groups$loss_group[groups$annex2_basis == "not_named"]))
  )
  testthat::expect_false(
    any(is.na(groups$loss_group[groups$annex2_basis != "not_named"]))
  )
})

testthat::test_that("a polity in two Annex 1 regions aborts, not double-weights", {
  regions <- tibble::tribble(
    ~polity_code,    ~region,
    "AUS-1901-2025", "Europe",
    "AUS-1901-2025", "Sub-Saharan Africa"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        protein_supply = tibble::tribble(
          ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
          2010L, "AUS-1901-2025", 2511L,          100
        ),
        food_loss_regions = regions
      ),
      method = "gustavsson_regional_actual"
    ),
    "more than one region"
  )
})

testthat::test_that("two clashing polities are named, not a cli crash", {
  regions <- tibble::tribble(
    ~polity_code,    ~region,
    "AUS-1901-2025", "Europe",
    "AUS-1901-2025", "Sub-Saharan Africa",
    "BWA-1966-2025", "Europe",
    "BWA-1966-2025", "South and Southeast Asia"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        protein_supply = .lw_supply(),
        food_loss_regions = regions
      ),
      method = "gustavsson_regional_actual"
    ),
    "Polities:.*AUS-1901-2025.*BWA-1966-2025"
  )
})

testthat::test_that("two ungrouped polities are named, not a cli crash", {
  # A polity whose whole basket falls outside Annex 2 gets no wedge, and the
  # warning that says so carried the same length-1 pluralisation quantity.
  groups <- tibble::tribble(
    ~item_cbs_code, ~loss_group,
    9999L,          "Cereals"
  )
  testthat::expect_warning(
    whep::build_loss_wedge(
      data = list(
        protein_supply = .lw_supply(),
        food_loss_item_groups = groups
      )
    ),
    "Polities: AUS-1901-2025 and BWA-1966-2025"
  )
})

testthat::test_that("two unregioned polities are named, not a cli crash", {
  # Under `coverage = "annex1_only"` a polity Annex 1 does not list gets no
  # wedge on purpose, and must still be reported. Third instance of the same
  # length-1 quantity.
  regions <- tibble::tribble(
    ~iso3c, ~region,
    "ESP",  "Europe"
  )
  testthat::expect_warning(
    whep::build_loss_wedge(
      data = list(
        protein_supply = .lw_supply(),
        food_loss_regions = regions
      ),
      method = "gustavsson_regional_actual",
      coverage = "annex1_only"
    ),
    "Polities: AUS-1901-2025 and BWA-1966-2025"
  )
})

testthat::test_that("default polity_regions lookup matches food_loss_regions.csv on all mapped polities", {
  from_csv <- whep:::.lw_polity_regions(
    whep::whep_coef_table("food_loss_regions")
  )
  actual <- whep::polity_regions |>
    dplyr::filter(!is.na(.data$food_loss_region)) |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      region = .data$food_loss_region
    )

  testthat::expect_true(all(from_csv$polity_code %in% actual$polity_code))
  cmp <- dplyr::inner_join(
    from_csv,
    actual,
    by = "polity_code",
    suffix = c("_csv", "_pr")
  )
  testthat::expect_identical(cmp$region_pr, cmp$region_csv)
})

testthat::test_that("build_loss_wedge runs natively on pure polity_code", {
  supply_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "ESP-1800-2025", 2511L,          100,
    2010L, "ESP-1800-2025", 2605L,          50,
    2010L, "NGA-1961-2025", 2511L,          100,
    2010L, "MDG-1882-2025", 2511L,          80
  )

  for (m in c("gustavsson_half_min", "gustavsson_regional_actual", "none")) {
    out_pol <- whep::build_loss_wedge(
      data = list(protein_supply = supply_pol),
      method = m
    ) |>
      dplyr::arrange(.data$polity_code)

    testthat::expect_true("polity_code" %in% names(out_pol))
    testthat::expect_false("area_code" %in% names(out_pol))
    testthat::expect_identical(
      out_pol$polity_code,
      out_pol$reporting_polity_code
    )
  }

  # Also verify pure polity_code cbs_food and custom polity_code regions table
  coefs <- tibble::tribble(
    ~Name_biomass, ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM,
    "Wheat",       0.02,        0.02,              0.87
  ) |>
    dplyr::mutate(
      Edible_portion = 1,
      GE_product_edible_portion_MJ_kgFM = 15,
      GE_product_MJ_kgFM = 15
    )
  items <- tibble::tribble(~item_cbs_code, ~Name_biomass, 2511L, "Wheat")
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ESP-1800-2025", 2511L,          1000
  )
  custom_regions <- tibble::tribble(
    ~polity_code,    ~region,
    "ESP-1800-2025", "europe"
  )
  out_cbs <- whep::build_loss_wedge(
    data = list(
      cbs_food = cbs_pol,
      biomass_coefs = coefs,
      items_full = items,
      food_loss_regions = custom_regions
    ),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_false("area_code" %in% names(out_cbs))
  testthat::expect_equal(out_cbs$omega, 1 - 0.98 * 0.75)
  testthat::expect_equal(out_cbs$method_region, "annex1")
})

testthat::test_that("build_loss_wedge handles empty input, NA values, dt immutability, and provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )

  empty_ps <- whep::whep_carry_access(
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      protein_t = numeric()
    ),
    tag
  )
  out_empty <- whep::build_loss_wedge(data = list(protein_supply = empty_ps))
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_true(inherits(out_empty, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_empty, ".internal.selfref"))

  ps_dt <- data.table::data.table(
    year = c(2010L, 2010L, 2010L),
    polity_code = c("AUS-1901-2025", "AUS-1901-2025", "AUS-1901-2025"),
    item_cbs_code = c(2511L, 2605L, NA_integer_),
    protein_t = c(100, NA_real_, 50)
  )
  ps_snap <- data.table::copy(ps_dt)
  r_ps <- whep::whep_carry_access(ps_dt, tag)

  out_dt <- whep::build_loss_wedge(
    data = list(protein_supply = r_ps),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_identical(ps_dt, ps_snap)
  testthat::expect_true(inherits(out_dt, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt$protein_grouped_share, 100 / 150)

  # Empty cbs_food preserves typed schema and restricted provenance
  empty_cbs <- whep::whep_carry_access(
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      food_t = numeric()
    ),
    tag
  )
  out_ecbs <- whep::build_loss_wedge(data = list(cbs_food = empty_cbs))
  testthat::expect_identical(nrow(out_ecbs), 0L)
  testthat::expect_true(inherits(out_ecbs, "whep_restricted_tbl"))
})

# ---- Offline mathematical invariants, edge cases & provenance ---------------

testthat::test_that("loss wedge obeys bounds, method ordering, convex hull, and zero-loss identity", {
  # Basket spanning all 7 Annex 2 groups plus ungrouped eggs across 3 regions
  # (Europe, Sub-Saharan Africa, and outside-Annex-1 Madagascar) and 2 years.
  basket <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "ESP-1800-2025", 2511L,          120,
    2010L, "ESP-1800-2025", 2531L,           30,
    2010L, "ESP-1800-2025", 2546L,           40,
    2010L, "ESP-1800-2025", 2605L,           50,
    2010L, "ESP-1800-2025", 2731L,           90,
    2010L, "ESP-1800-2025", 2761L,           60,
    2010L, "ESP-1800-2025", 2848L,          110,
    2010L, "ESP-1800-2025", 2744L,           25,
    2011L, "NGA-1961-2025", 2511L,          200,
    2011L, "NGA-1961-2025", 2531L,          150,
    2011L, "NGA-1961-2025", 2546L,          100,
    2010L, "MDG-1882-2025", 2511L,          180,
    2010L, "MDG-1882-2025", 2848L,           20
  )

  ord <- function(d) dplyr::arrange(d, .data$year, .data$polity_code)
  out_none <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = basket),
      method = "none"
    )
  )
  out_half <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = basket),
      method = "gustavsson_half_min"
    )
  )
  out_min <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = basket),
      method = "gustavsson_min"
    )
  )
  out_reg <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = basket),
      method = "gustavsson_regional_actual"
    )
  )

  # Strict [0, 1) bounds, floor_divisor >= 1, grouped share in [0, 1].
  for (res in list(out_none, out_half, out_min, out_reg)) {
    testthat::expect_true(all(res$omega >= 0 & res$omega < 1))
    testthat::expect_true(all(
      res$floor_divisor >= 1 & is.finite(res$floor_divisor)
    ))
    testthat::expect_equal(
      res$floor_divisor,
      1 / (1 - res$omega),
      tolerance = 1e-12
    )
    testthat::expect_true(all(
      res$protein_grouped_share >= 0 & res$protein_grouped_share <= 1
    ))
  }

  # Monotone method ordering: 0 = none < half_min < min <= regional_actual.
  testthat::expect_true(all(out_none$omega == 0))
  testthat::expect_true(all(out_none$floor_divisor == 1))
  testthat::expect_true(all(out_half$omega > 0))
  testthat::expect_true(all(out_min$omega > out_half$omega))
  testthat::expect_true(all(out_reg$omega >= out_min$omega - 1e-12))
  testthat::expect_true(all(
    out_reg$floor_divisor >= out_min$floor_divisor - 1e-12
  ))

  # Convex-hull invariant: weighted mean lies within [min(omega_g), max(omega_g)].
  gw <- whep:::.lw_group_wedge(
    "gustavsson_half_min",
    whep::whep_coef_table("food_loss_wedge")
  )
  testthat::expect_true(all(out_half$omega >= min(gw$omega_group) - 1e-12))
  testthat::expect_true(all(out_half$omega <= max(gw$omega_group) + 1e-12))

  # Zero-loss identity: loss_pct == 0 gives omega == 0 & floor_divisor == 1
  # across all four methods.
  zero_wedge <- whep::whep_coef_table("food_loss_wedge") |>
    dplyr::mutate(loss_pct = 0)
  for (m in c(
    "gustavsson_half_min",
    "gustavsson_min",
    "gustavsson_regional_actual",
    "none"
  )) {
    res0 <- whep::build_loss_wedge(
      data = list(protein_supply = basket, food_loss_wedge = zero_wedge),
      method = m
    )
    testthat::expect_equal(res0$omega, rep(0, nrow(res0)))
    testthat::expect_equal(res0$floor_divisor, rep(1, nrow(res0)))
  }

  # Scale invariance (degree 0), duplicate-row additivity, row-order invariance,
  # and idempotency.
  for (k in c(0.01, 17.5, 1e5)) {
    scaled <- dplyr::mutate(basket, protein_t = .data$protein_t * k)
    out_k <- ord(
      whep::build_loss_wedge(
        data = list(protein_supply = scaled),
        method = "gustavsson_regional_actual"
      )
    )
    testthat::expect_equal(out_k$omega, out_reg$omega, tolerance = 1e-12)
    testthat::expect_equal(
      out_k$protein_grouped_share,
      out_reg$protein_grouped_share,
      tolerance = 1e-12
    )
  }

  split_b <- dplyr::bind_rows(
    dplyr::mutate(basket, protein_t = .data$protein_t * 0.3),
    dplyr::mutate(basket, protein_t = .data$protein_t * 0.7)
  )
  out_dup <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = split_b),
      method = "gustavsson_regional_actual"
    )
  )
  testthat::expect_equal(out_dup, out_reg, tolerance = 1e-12)

  rev_b <- basket[rev(seq_len(nrow(basket))), ]
  out_rev <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = rev_b),
      method = "gustavsson_regional_actual"
    )
  )
  testthat::expect_equal(out_rev, out_reg)

  out_again <- ord(
    whep::build_loss_wedge(
      data = list(protein_supply = basket),
      method = "gustavsson_regional_actual"
    )
  )
  testthat::expect_identical(out_again, out_reg)
})

testthat::test_that("cbs_food supports all protein_basis options, duplicate rows, data.table, and legacy area_code", {
  coefs <- tibble::tribble(
    ~Name_biomass, ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM,
    "Wheat",       0.02,        0.025,             0.87,
    "Artichoke",   0.004,       0.030,             0.10
  ) |>
    dplyr::mutate(
      Edible_portion = c(1, 0.5),
      GE_product_edible_portion_MJ_kgFM = 15,
      GE_product_MJ_kgFM = 15
    )
  items <- tibble::tribble(
    ~item_cbs_code, ~Name_biomass,
    2511L,          "Wheat",
    2605L,          "Artichoke"
  )
  food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "AUS-1901-2025", 2511L,          1000,
    2010L, "AUS-1901-2025", 2605L,          1000
  )

  # Distinct protein_basis choices compute different protein weights cleanly.
  w_edible <- whep::build_loss_wedge(
    data = list(cbs_food = food, biomass_coefs = coefs, items_full = items),
    protein_basis = "edible_portion"
  )
  w_whole <- whep::build_loss_wedge(
    data = list(cbs_food = food, biomass_coefs = coefs, items_full = items),
    protein_basis = "whole_commodity"
  )
  w_prodn <- whep::build_loss_wedge(
    data = list(cbs_food = food, biomass_coefs = coefs, items_full = items),
    protein_basis = "product_nitrogen"
  )
  testthat::expect_true(all(
    c(w_edible$omega, w_whole$omega, w_prodn$omega) > 0 &
      c(w_edible$omega, w_whole$omega, w_prodn$omega) < 1
  ))
  # Edible_portion = 0.5 halves Artichoke's weight relative to whole_commodity,
  # lowering omega toward cereals (1.495%) vs vegetables (6.400%).
  testthat::expect_lt(w_edible$omega, w_whole$omega)
  testthat::expect_false(isTRUE(all.equal(w_prodn$omega, w_whole$omega)))

  # Duplicate cbs_food rows sum identically to pre-aggregated rows.
  food_dup <- dplyr::bind_rows(
    dplyr::mutate(food, food_t = .data$food_t * 0.4),
    dplyr::mutate(food, food_t = .data$food_t * 0.6)
  )
  w_dup <- whep::build_loss_wedge(
    data = list(cbs_food = food_dup, biomass_coefs = coefs, items_full = items)
  )
  testthat::expect_equal(w_dup, w_edible, tolerance = 1e-12)

  # data.table cbs_food input is unmutated and emits tibble without selfref.
  food_dt <- data.table::as.data.table(food)
  snap <- serialize(food_dt, NULL)
  w_dt <- whep::build_loss_wedge(
    data = list(cbs_food = food_dt, biomass_coefs = coefs, items_full = items)
  )
  testthat::expect_identical(serialize(food_dt, NULL), snap)
  testthat::expect_s3_class(w_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(w_dt))
  testthat::expect_null(attr(w_dt, ".internal.selfref"))
  testthat::expect_equal(w_dt, w_edible)

  # Legacy area_code input normalizes cleanly to parity with polity_code.
  food_area <- food |>
    dplyr::mutate(area_code = 10L) |>
    dplyr::select(-"polity_code")
  w_area <- whep::build_loss_wedge(
    data = list(cbs_food = food_area, biomass_coefs = coefs, items_full = items)
  )
  testthat::expect_equal(w_area, w_edible)
})

testthat::test_that("loss wedge handles 0-row inputs, empty regions, edge values, and argument/schema guards", {
  empty_ps <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    protein_t = numeric()
  )
  non_empty <- whep::build_loss_wedge(
    data = list(protein_supply = .lw_supply())
  )

  # 0-row supply across all 4 methods and both coverages preserves exact schema.
  for (m in c(
    "gustavsson_half_min",
    "gustavsson_min",
    "gustavsson_regional_actual",
    "none"
  )) {
    for (cov in c("global_mean", "annex1_only")) {
      out0 <- whep::build_loss_wedge(
        data = list(protein_supply = empty_ps),
        method = m,
        coverage = cov
      )
      testthat::expect_identical(nrow(out0), 0L)
      testthat::expect_named(out0, names(non_empty))
      testthat::expect_no_error(dplyr::bind_rows(out0, non_empty))
    }
  }

  # 0-row and unknown-iso3 regions fall back to global_mean or warn under annex1_only.
  one <- .lw_cereals("AUS-1901-2025")
  for (reg_tbl in list(
    tibble::tibble(polity_code = character(), region = character()),
    tibble::tibble(iso3c = character(), region = character()),
    tibble::tibble(
      iso3c = c("ZZZ", NA_character_),
      region = c("europe", "europe")
    )
  )) {
    res_gm <- whep::build_loss_wedge(
      data = list(protein_supply = one, food_loss_regions = reg_tbl),
      method = "gustavsson_regional_actual",
      coverage = "global_mean"
    )
    testthat::expect_identical(res_gm$method_region, "global_mean")
    testthat::expect_warning(
      res_ao <- whep::build_loss_wedge(
        data = list(protein_supply = one, food_loss_regions = reg_tbl),
        method = "gustavsson_regional_actual",
        coverage = "annex1_only"
      ),
      "Annex 1 lists no region"
    )
    testthat::expect_true(is.na(res_ao$omega))
  }

  # Identical duplicate (polity_code, region) rows deduplicate cleanly.
  dup_ok <- tibble::tribble(
    ~polity_code,    ~region,
    "AUS-1901-2025", "europe",
    "AUS-1901-2025", "europe"
  )
  res_dup_ok <- whep::build_loss_wedge(
    data = list(protein_supply = one, food_loss_regions = dup_ok),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_identical(nrow(res_dup_ok), 1L)
  testthat::expect_equal(res_dup_ok$omega, 1 - 0.98 * 0.75)

  # Zero and NA protein_t produce NA omega + warning.
  ps_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          0
  )
  testthat::expect_warning(
    out_z <- whep::build_loss_wedge(data = list(protein_supply = ps_zero)),
    "commodity group"
  )
  testthat::expect_true(is.na(out_z$omega))
  testthat::expect_true(is.na(out_z$protein_grouped_share))

  ps_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "BWA-1966-2025", 2511L,          NA_real_
  )
  testthat::expect_warning(
    out_na <- whep::build_loss_wedge(data = list(protein_supply = ps_na)),
    "BWA-1966-2025"
  )
  testthat::expect_true(is.na(out_na$omega))

  # Argument and schema validation guards.
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(protein_supply = one),
      coverage = "nearest"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(protein_supply = one),
      protein_basis = "crude"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        cbs_food = tibble::tibble(
          year = 2010L,
          polity_code = "AUS-1901-2025",
          item_cbs_code = 2511L
        )
      )
    ),
    "food_t"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        protein_supply = one,
        food_loss_wedge = tibble::tibble(
          region = "europe",
          loss_group = "cereals"
        )
      )
    ),
    "step"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        protein_supply = one,
        food_loss_item_groups = tibble::tibble(item_cbs_code = 2511L)
      )
    ),
    "loss_group"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        protein_supply = one,
        food_loss_regions = tibble::tibble(polity_code = "AUS-1901-2025")
      ),
      method = "gustavsson_regional_actual"
    ),
    "region"
  )
  testthat::expect_error(
    whep::build_loss_wedge(
      data = list(
        protein_supply = one,
        food_loss_regions = tibble::tibble(iso3c = "AUS")
      ),
      method = "gustavsson_regional_actual"
    ),
    "region"
  )
})

testthat::test_that("loss wedge carries provenance on cbs_food/items/wedge/groups and handles fallback weighting", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  one <- .lw_cereals("AUS-1901-2025")

  # Restricted food_loss_wedge and food_loss_item_groups propagate on fast path.
  out_rw <- whep::build_loss_wedge(
    data = list(
      protein_supply = one,
      food_loss_wedge = whep::whep_carry_access(
        whep::whep_coef_table("food_loss_wedge"),
        tag
      )
    )
  )
  out_rg <- whep::build_loss_wedge(
    data = list(
      protein_supply = one,
      food_loss_item_groups = whep::whep_carry_access(
        whep::whep_coef_table("food_loss_item_groups"),
        tag
      )
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_rw), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_rg), "restricted")

  # Restricted cbs_food (non-empty) and items_full propagate through nutrition path.
  coefs <- tibble::tribble(
    ~Name_biomass, ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM,
    "Wheat",       0.02,        0.02,              0.87
  ) |>
    dplyr::mutate(
      Edible_portion = 1,
      GE_product_edible_portion_MJ_kgFM = 15,
      GE_product_MJ_kgFM = 15
    )
  items <- tibble::tribble(~item_cbs_code, ~Name_biomass, 2511L, "Wheat")
  food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "AUS-1901-2025", 2511L,          1000
  )
  out_rcbs <- whep::build_loss_wedge(
    data = list(
      cbs_food = whep::whep_carry_access(food, tag),
      biomass_coefs = coefs,
      items_full = items
    )
  )
  out_ritm <- whep::build_loss_wedge(
    data = list(
      cbs_food = food,
      biomass_coefs = coefs,
      items_full = whep::whep_carry_access(items, tag)
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_rcbs), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_ritm), "restricted")

  # Fallback weighting path (.lw_weight_fallback) when a polity's region varies
  # across years matches exact per-year regional rates and preserves restricted
  # supply provenance without leaking data.table selfref.
  pol_2yr <- tibble::tribble(
    ~year, ~polity_code,    ~region,              ~method_region,
    2010L, "AUS-1901-2025", "europe",             "annex1",
    2011L, "AUS-1901-2025", "sub_saharan_africa", "annex1"
  )
  sup_2yr <- whep::whep_carry_access(
    data.table::data.table(
      year = c(2010L, 2011L),
      polity_code = c("AUS-1901-2025", "AUS-1901-2025"),
      item_cbs_code = c(2511L, 2511L),
      protein_t = c(100, 100)
    ),
    tag
  )
  rw <- whep:::.lw_region_wedge(
    whep::whep_coef_table("food_loss_wedge"),
    "gustavsson_regional_actual"
  )
  grps <- whep::whep_coef_table("food_loss_item_groups")
  out_fb <- whep:::.lw_weight(sup_2yr, grps, rw, pol_2yr) |>
    dplyr::arrange(.data$year)

  testthat::expect_equal(out_fb$omega, c(1 - 0.98 * 0.75, 1 - 0.98 * 0.99))
  testthat::expect_identical(whep::whep_data_access(out_fb), "restricted")
  testthat::expect_false(data.table::is.data.table(out_fb))
  testthat::expect_null(attr(out_fb, ".internal.selfref"))
})

# ---- Regression tests for verified mechanical bugs (W669) -----------------

testthat::test_that("restricted provenance propagates from food_loss_regions, biomass_coefs, and fallback RHS tables", {
  # Bug 6: restricted access on food_loss_regions, biomass_coefs, and
  # right-hand tables in .lw_weight_fallback() used to drop to "unknown".
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  ps <- .lw_cereals("AUS-1901-2025")
  reg_r <- whep::whep_carry_access(
    tibble::tribble(~polity_code, ~region, "AUS-1901-2025", "europe"),
    tag
  )
  out_reg <- whep::build_loss_wedge(
    data = list(protein_supply = ps, food_loss_regions = reg_r),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_identical(whep::whep_data_access(out_reg), "restricted")

  out_reg0 <- whep::build_loss_wedge(
    data = list(protein_supply = ps[0L, ], food_loss_regions = reg_r),
    method = "gustavsson_regional_actual"
  )
  testthat::expect_identical(nrow(out_reg0), 0L)
  testthat::expect_identical(whep::whep_data_access(out_reg0), "restricted")

  coefs_r <- whep::whep_carry_access(
    tibble::tribble(
      ~Name_biomass, ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM,
      "Wheat",       0.02,        0.02,              0.87
    ) |>
      dplyr::mutate(
        Edible_portion = 1,
        GE_product_edible_portion_MJ_kgFM = 15,
        GE_product_MJ_kgFM = 15
      ),
    tag
  )
  items <- tibble::tribble(~item_cbs_code, ~Name_biomass, 2511L, "Wheat")
  food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "AUS-1901-2025", 2511L,          1000
  )
  out_bc <- whep::build_loss_wedge(
    data = list(cbs_food = food, biomass_coefs = coefs_r, items_full = items)
  )
  testthat::expect_identical(whep::whep_data_access(out_bc), "restricted")

  out_bc0 <- whep::build_loss_wedge(
    data = list(
      cbs_food = food[0L, ],
      biomass_coefs = coefs_r,
      items_full = items
    )
  )
  testthat::expect_identical(nrow(out_bc0), 0L)
  testthat::expect_identical(whep::whep_data_access(out_bc0), "restricted")

  # Fallback weighting path: public supply with each RHS table restricted.
  sup_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          100,
    2011L, "AUS-1901-2025", 2511L,          100
  )
  pol_2yr <- tibble::tribble(
    ~year, ~polity_code,    ~region,              ~method_region,
    2010L, "AUS-1901-2025", "europe",             "annex1",
    2011L, "AUS-1901-2025", "sub_saharan_africa", "annex1"
  )
  grps <- whep::whep_coef_table("food_loss_item_groups")
  rw <- whep:::.lw_region_wedge(
    whep::whep_coef_table("food_loss_wedge"),
    "gustavsson_regional_actual"
  )

  out_fb_g <- whep:::.lw_weight(
    sup_pub,
    whep::whep_carry_access(grps, tag),
    rw,
    pol_2yr
  )
  out_fb_rw <- whep:::.lw_weight(
    sup_pub,
    grps,
    whep::whep_carry_access(rw, tag),
    pol_2yr
  )
  out_fb_p <- whep:::.lw_weight(
    sup_pub,
    grps,
    rw,
    whep::whep_carry_access(pol_2yr, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out_fb_g), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_fb_rw), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_fb_p), "restricted")
})

testthat::test_that("negative or infinite protein_t aborts cleanly on fast and fallback paths", {
  # Bug 7: negative protein_t broke omega [0, 1] bounds (omega = 4.92,
  # floor_divisor = -0.255); Inf produced NaN omega silently.
  ps_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          -99,
    2010L, "AUS-1901-2025", 2605L,          100
  )
  ps_neg <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          -10
  )
  ps_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          Inf
  )
  ps_ninf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 2511L,          -Inf
  )

  for (bad in list(ps_mixed, ps_neg, ps_inf, ps_ninf)) {
    testthat::expect_error(
      whep::build_loss_wedge(data = list(protein_supply = bad)),
      class = "whep_loss_wedge_invalid_protein"
    )
  }

  # Also guarded on fallback weighting path.
  pol_2yr <- tibble::tribble(
    ~year, ~polity_code,    ~region,              ~method_region,
    2010L, "AUS-1901-2025", "europe",             "annex1",
    2011L, "AUS-1901-2025", "sub_saharan_africa", "annex1"
  )
  grps <- whep::whep_coef_table("food_loss_item_groups")
  rw <- whep:::.lw_region_wedge(
    whep::whep_coef_table("food_loss_wedge"),
    "gustavsson_regional_actual"
  )
  testthat::expect_error(
    whep:::.lw_weight_fallback(ps_mixed, grps, rw, pol_2yr),
    class = "whep_loss_wedge_invalid_protein"
  )
})

testthat::test_that("out-of-range or non-finite loss_pct in food_loss_wedge aborts cleanly", {
  # Bug 8: loss_pct = 100 produced floor_divisor = Inf, and < 0 / > 100 / NA
  # were unvalidated.
  ps <- .lw_cereals("AUS-1901-2025")
  mk_w <- function(pct) {
    tibble::tribble(
      ~region, ~loss_group, ~step,          ~loss_pct,
      "r1",    "cereals",   "distribution", pct,
      "r1",    "cereals",   "consumption",  0
    )
  }

  for (bad_pct in c(100, -5, 120, NA_real_, Inf, -Inf)) {
    for (m in c(
      "gustavsson_min",
      "gustavsson_half_min",
      "gustavsson_regional_actual",
      "none"
    )) {
      testthat::expect_error(
        whep::build_loss_wedge(
          data = list(protein_supply = ps, food_loss_wedge = mk_w(bad_pct)),
          method = m
        ),
        class = "whep_loss_wedge_invalid_loss_pct"
      )
    }
  }
})

testthat::test_that("build_loss_wedge rejects NaN protein_t like Inf", {
  ps_nan <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "ESP-1800-2025", 2511L,          NaN
  )
  testthat::expect_error(
    whep::build_loss_wedge(data = list(protein_supply = ps_nan)),
    class = "whep_loss_wedge_invalid_protein"
  )
})

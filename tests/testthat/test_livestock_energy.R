# test_livestock_energy.R ------------------------------------------------------

# estimate_energy_demand -------------------------------------------------------

testthat::test_that("estimate_energy_demand returns expected columns", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand()

  result |>
    pointblank::expect_col_exists(
      c(
        "ne_maintenance",
        "ne_activity",
        "ne_lactation",
        "ne_work",
        "ne_pregnancy",
        "ne_growth",
        "ne_total_maintenance",
        "ne_total_growth",
        "rem",
        "reg",
        "gross_energy"
      )
    )
})

testthat::test_that("GE for dairy cattle is in IPCC expected range", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand()

  ge <- result |> dplyr::pull(gross_energy)
  # IPCC Table 10.10 reference range for dairy: ~250-350 MJ/day

  testthat::expect_gt(ge, 200)
  testthat::expect_lt(ge, 400)
})

testthat::test_that("GE for beef is lower than dairy", {
  dairy <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    dplyr::pull(gross_energy)

  beef <- beef_tier2_fixture() |>
    estimate_energy_demand() |>
    dplyr::pull(gross_energy)

  testthat::expect_gt(dairy, beef)
})

testthat::test_that("default weight is used when not provided", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    diet_quality = "High",
    heads = 100
  )
  result <- estimate_energy_demand(input)

  # Should get a GLEAM default weight, not NA
  result |>
    pointblank::expect_col_vals_not_null("weight")
})

# .calc_energy_maintenance ------------------------------------------------------

testthat::test_that("NEm scales with body weight", {
  light <- dairy_tier2_fixture() |>
    dplyr::mutate(weight = 400) |>
    estimate_energy_demand() |>
    dplyr::pull(ne_maintenance)

  heavy <- dairy_tier2_fixture() |>
    dplyr::mutate(weight = 700) |>
    estimate_energy_demand() |>
    dplyr::pull(ne_maintenance)

  testthat::expect_gt(heavy, light)
})

# .calc_energy_lactation --------------------------------------------------------

testthat::test_that("NEl is zero for non-lactating animals", {
  result <- beef_tier2_fixture() |>
    estimate_energy_demand()

  nel <- result |> dplyr::pull(ne_lactation)
  testthat::expect_equal(nel, 0)
})

testthat::test_that("NEl increases with milk yield", {
  low_milk <- dairy_tier2_fixture() |>
    dplyr::mutate(milk_yield_kg_day = 10) |>
    estimate_energy_demand() |>
    dplyr::pull(ne_lactation)

  high_milk <- dairy_tier2_fixture() |>
    dplyr::mutate(milk_yield_kg_day = 30) |>
    estimate_energy_demand() |>
    dplyr::pull(ne_lactation)

  testthat::expect_gt(high_milk, low_milk)
})

# Lactation method (whep#217) --------------------------------------------------

.small_ruminant_milk_fixture <- function() {
  tibble::tibble(
    species = c("Sheep", "Goats"),
    cohort = "Adult Female",
    weight = c(60, 50),
    milk_yield_kg_day = 2,
    diet_quality = "Medium",
    heads = 1
  )
}

testthat::test_that("ipcc2019 lactation uses the Eq 10.9 default EVmilk", {
  testthat::skip_if_not_installed("pointblank")
  # IPCC 2019 Refinement Vol 4 Ch 10, Eq 10.9/10.10: EVmilk 4.6 MJ/kg for
  # sheep (7% fat) and 3 MJ/kg for goats (3.8% fat).
  result <- .small_ruminant_milk_fixture() |>
    estimate_energy_demand(lactation_method = "ipcc2019")

  testthat::expect_equal(result$ne_lactation, c(2 * 4.6, 2 * 3.0))
  result |>
    pointblank::expect_col_vals_equal(
      method_lactation,
      "ipcc2019_eq10_9_default_ev"
    )
})

testthat::test_that("ipcc2019 lactation uses Eq 10.8 for cattle", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand(lactation_method = "ipcc2019")

  testthat::expect_equal(result$ne_lactation, 20 * (1.47 + 0.40 * 4.0))
  testthat::expect_equal(result$method_lactation, "ipcc2019_eq10_8")
})

testthat::test_that("the default lactation method is the milk composition", {
  testthat::skip_if_not_installed("pointblank")
  # Sheep default composition: 7% fat, 5.5% protein, 4.8% lactose.
  # Goats: 4% fat, 3.5% protein, 4.5% lactose.
  result <- .small_ruminant_milk_fixture() |>
    estimate_energy_demand()

  testthat::expect_equal(
    result$ne_lactation,
    2 *
      c(
        0.389 * 7 + 0.229 * 5.5 + 0.165 * 4.8,
        0.389 * 4 + 0.229 * 3.5 + 0.165 * 4.5
      )
  )
  result |>
    pointblank::expect_col_vals_equal(
      method_lactation,
      "nrc2001_milk_composition"
    )
})

testthat::test_that("composition without protein falls back to Eq 10.9", {
  testthat::skip_if_not_installed("pointblank")
  result <- .small_ruminant_milk_fixture() |>
    dplyr::mutate(protein_percent = 0) |>
    estimate_energy_demand()

  testthat::expect_equal(result$ne_lactation, c(2 * 4.6, 2 * 3.0))
  result |>
    pointblank::expect_col_vals_equal(
      method_lactation,
      "ipcc2019_eq10_9_default_ev"
    )
})

testthat::test_that("non-lactating rows are labelled with no lactation", {
  result <- beef_tier2_fixture() |>
    estimate_energy_demand(lactation_method = "ipcc2019")

  testthat::expect_equal(result$ne_lactation, 0)
  testthat::expect_equal(result$method_lactation, "none")
})

testthat::test_that("an unknown lactation method aborts", {
  testthat::expect_error(
    dairy_tier2_fixture() |>
      estimate_energy_demand(lactation_method = "afrc"),
    class = "rlang_error"
  )
})

# .calc_energy_growth -----------------------------------------------------------

testthat::test_that("NEg is zero when weight_gain is zero", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand()

  neg <- result |> dplyr::pull(ne_growth)
  testthat::expect_equal(neg, 0)
})

testthat::test_that("NEg is positive for growing animals", {
  result <- beef_tier2_fixture() |>
    estimate_energy_demand()

  neg <- result |> dplyr::pull(ne_growth)
  testthat::expect_gt(neg, 0)
})

# .calc_energy_maintenance: species-distinct Cfi -------------------------------

testthat::test_that("Goats use IPCC Table 10.4 Cfi (0.315), distinct from sheep", {
  goat <- tibble::tibble(
    species = "Goats",
    cohort = "All",
    weight = 40,
    diet_quality = "Low",
    heads = 1
  ) |>
    estimate_energy_demand()
  sheep <- tibble::tibble(
    species = "Sheep",
    cohort = "All",
    weight = 40,
    diet_quality = "Low",
    heads = 1
  ) |>
    estimate_energy_demand()

  # NEm = Cfi * BW^0.75; at equal weight the goat/sheep ratio is the Cfi ratio.
  testthat::expect_equal(
    goat$ne_maintenance / sheep$ne_maintenance,
    0.315 / 0.217,
    tolerance = 1e-3
  )
})

# .calc_energy_activity: sheep/goats use Eq 10.5 (Ca * BW) ----------------------

testthat::test_that("sheep/goat activity uses Ca * body weight (IPCC Eq 10.5)", {
  ewe <- tibble::tibble(
    species = "Sheep",
    cohort = "All",
    weight = 50,
    diet_quality = "Low",
    heads = 1,
    grazing_distance_km = 0
  ) |>
    estimate_energy_demand()

  # ca_pasture for sheep is 0.0107 MJ day^-1 kg^-1; NEa = 0.0107 * 50 = 0.535,
  # NOT 0.0107 * NEm (~0.041). Guards against reverting to the cattle form.
  testthat::expect_equal(ewe$ne_activity, 0.0107 * 50, tolerance = 1e-6)
  testthat::expect_gt(ewe$ne_activity, ewe$ne_maintenance * 0.0107 * 2)
})

testthat::test_that("goats use the goat-specific Ca (0.019), distinct from sheep", {
  goat <- tibble::tibble(
    species = "Goats",
    cohort = "All",
    weight = 45,
    diet_quality = "Low",
    heads = 1,
    grazing_distance_km = 0
  ) |>
    estimate_energy_demand()

  # IPCC 2019 Table 10.5 goat flat-pasture Ca = 0.019 (NOT the sheep 0.0107).
  # NEa = 0.019 * 45; guards against re-duplicating the sheep activity value.
  testthat::expect_equal(goat$ne_activity, 0.019 * 45, tolerance = 1e-6)
  testthat::expect_gt(goat$ne_activity, 0.0107 * 45)
})

testthat::test_that("cattle activity still uses Ca * NEm (IPCC Eq 10.4)", {
  cow <- beef_tier2_fixture() |>
    dplyr::mutate(grazing_distance_km = 0) |>
    estimate_energy_demand()

  testthat::expect_equal(
    cow$ne_activity,
    cow$activity_coef * cow$ne_maintenance,
    tolerance = 1e-6
  )
})

# .calc_energy_wool -------------------------------------------------------------

testthat::test_that("NEwool is zero for non-sheep", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand()

  newool <- result |> dplyr::pull(ne_wool)
  testthat::expect_equal(newool, 0)
})

# .estimate_gross_energy --------------------------------------------------------

testthat::test_that("REM and REG are between 0 and 1", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand()

  rem <- result |> dplyr::pull(rem)
  reg <- result |> dplyr::pull(reg)

  testthat::expect_gt(rem, 0)
  testthat::expect_lt(rem, 1)
  testthat::expect_gt(reg, 0)
  testthat::expect_lt(reg, 1)
})

testthat::test_that("custom de_percent overrides default", {
  default <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    dplyr::pull(gross_energy)

  custom <- dairy_tier2_fixture() |>
    dplyr::mutate(de_percent = 80) |>
    estimate_energy_demand() |>
    dplyr::pull(gross_energy)

  # Higher DE% means less GE needed for same NE
  testthat::expect_lt(custom, default)
})

testthat::test_that("Beef cattle gets default weight gain", {
  result <- tibble::tibble(
    species = "Beef Cattle",
    cohort = "Fattening",
    weight = 500,
    diet_quality = "Medium",
    heads = 100
  ) |>
    estimate_energy_demand()

  wg <- result |> dplyr::pull(weight_gain_kg_day)
  neg <- result |> dplyr::pull(ne_growth)
  # Should receive default 0.5 kg/day from production defaults.
  testthat::expect_equal(wg, 0.5)
  testthat::expect_gt(neg, 0)
})

# .calc_energy_work / work_coef override -----------------------------------

testthat::test_that("work_coef override activates NE_work for cattle (whep's own cw is 0)", {
  testthat::expect_warning(
    no_override <- working_oxen_tier2_fixture(work_coef = NA_real_) |>
      estimate_energy_demand(),
    "work_hours_day"
  )
  with_override <- working_oxen_tier2_fixture(work_coef = 0.10) |>
    estimate_energy_demand()

  testthat::expect_equal(no_override$ne_work, 0)
  testthat::expect_gt(with_override$ne_work, 0)
  testthat::expect_gt(with_override$gross_energy, no_override$gross_energy)
})

testthat::test_that("work_coef is NA-safe and does not affect rows without it", {
  testthat::expect_warning(
    no_col <- tibble::tibble(
      species = "Beef Cattle",
      cohort = "Adult Male",
      weight = 420,
      work_hours_day = 6,
      diet_quality = "Medium",
      heads = 10
    ) |>
      estimate_energy_demand(),
    "work_hours_day"
  )
  testthat::expect_equal(no_col$ne_work, 0)
})

# .calc_energy_maintenance / cfi override ----------------------------------

testthat::test_that("cfi override lowers NEm and GE for a housed dairy herd", {
  default <- dairy_tier2_fixture() |>
    estimate_energy_demand()
  # 0.332 is the Zootecnicas/NIR housed-dairy maintenance coefficient, below
  # whep's generic dairy default (0.386).
  override <- dairy_tier2_fixture() |>
    dplyr::mutate(cfi = 0.332) |>
    estimate_energy_demand()

  testthat::expect_lt(override$ne_maintenance, default$ne_maintenance)
  testthat::expect_lt(override$gross_energy, default$gross_energy)
  # NEm = cfi * BW^0.75 * (1 + temp_adj); at equal weight/temp the override/
  # default ratio is exactly the Cfi ratio.
  testthat::expect_equal(
    override$ne_maintenance / default$ne_maintenance,
    0.332 / 0.386,
    tolerance = 1e-3
  )
})

testthat::test_that("cfi is NA-safe and does not affect rows without it", {
  with_na <- dairy_tier2_fixture() |>
    dplyr::mutate(cfi = NA_real_) |>
    estimate_energy_demand()
  no_col <- dairy_tier2_fixture() |>
    estimate_energy_demand()
  testthat::expect_equal(with_na$ne_maintenance, no_col$ne_maintenance)
})

# .warn_inert_work_hours (issue #210) ---------------------------------------

testthat::test_that("supplying work_hours_day without work_coef warns", {
  # whep's own cw is 0, so the hours produce nothing. Returning 0 silently is
  # the #210 complaint; the number is unchanged, the silence is not.
  testthat::expect_warning(
    result <- working_oxen_tier2_fixture(work_coef = NA_real_) |>
      estimate_energy_demand(),
    "work_hours_day"
  )
  testthat::expect_equal(result$ne_work, 0)
})

testthat::test_that("the inert-hours warning names work_coef as the remedy", {
  testthat::expect_warning(
    working_oxen_tier2_fixture(work_coef = NA_real_) |>
      estimate_energy_demand(),
    "work_coef"
  )
})

testthat::test_that("supplying work_coef alongside the hours does not warn", {
  testthat::expect_no_warning(
    result <- working_oxen_tier2_fixture(work_coef = 0.10) |>
      estimate_energy_demand()
  )
  testthat::expect_gt(result$ne_work, 0)
})

testthat::test_that("a defaulted work_hours_day never warns", {
  # `livestock_production_defaults` carries non-zero work_hours_day for several
  # species. Those are not a caller mistake, and warning about them would fire
  # on ordinary pipeline runs -- the whole reason the caller-set flag exists.
  testthat::expect_no_warning(
    tibble::tibble(
      species = "Buffalo",
      cohort = "Adult Male",
      weight = 450,
      diet_quality = "Medium",
      heads = 10
    ) |>
      estimate_energy_demand()
  )
})

testthat::test_that("the helper column does not leak into the output", {
  result <- suppressWarnings(
    working_oxen_tier2_fixture(work_coef = NA_real_) |>
      estimate_energy_demand()
  )
  testthat::expect_false(
    rlang::has_name(result, "work_hours_set_by_caller")
  )
  testthat::expect_false(rlang::has_name(result, "cw_effective"))
})

# .join_temperature_adjustment: fail closed on NA -----------------------------

testthat::test_that("a missing temperature is assumed and stamped", {
  # The absent-column case already assumes 15 C and stamps it. A hole inside a
  # supplied column is the same absence: refusing it would drop the row's
  # animals out of the energy balance, which is what this guard was written to
  # prevent in the first place.
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    heads = c(100, 100),
    method_energy = "IPCC_2019_Tier2",
    temperature_c = c(-10, NA_real_)
  )

  testthat::expect_warning(
    result <- whep:::.join_temperature_adjustment(data),
    "temperature_c"
  )

  # 15 C is thermoneutral, so the assumed row takes no adjustment at all.
  testthat::expect_equal(result$temp_adjustment, c(0.2, 0))
  testthat::expect_equal(
    grepl("temp_assumed_15C", result$method_energy),
    c(FALSE, TRUE)
  )
})

testthat::test_that("a fully populated temperature never warns", {
  # Ported from PR #979, which fixed the same defect: the assumption has to be
  # announced only where it is actually made. Nothing else here asserts the
  # silence, so a warning that fired unconditionally would still pass.
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    heads = 100,
    method_energy = "IPCC_2019_Tier2",
    temperature_c = 10
  )

  testthat::expect_no_warning(whep:::.join_temperature_adjustment(data))
})

testthat::test_that("an absent temperature column keeps its declared 15 C", {
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    heads = 100,
    method_energy = "IPCC_2019_Tier2"
  )

  result <- whep:::.join_temperature_adjustment(data)

  testthat::expect_equal(result$temperature_c, 15)
  testthat::expect_match(result$method_energy, "temp_assumed_15C")
})

testthat::test_that("a missing temperature keeps its row in the balance", {
  # The failure this replaces: the bins span the whole real line, so an NA
  # matched none of them and the row left the energy balance without a trace.
  # It must now solve, with the assumption on the row.
  data <- tibble::tibble(
    species = c("Dairy Cattle", "Dairy Cattle"),
    cohort = "Adult Female",
    heads = c(100, 100),
    weight = 600,
    diet_quality = "Medium",
    temperature_c = c(15, NA_real_)
  )

  testthat::expect_warning(
    result <- whep::estimate_energy_demand(data),
    "temperature_c"
  )

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_false(anyNA(result$gross_energy))
  # Both rows solve to the same energy: the assumed 15 C is the measured 15 C.
  testthat::expect_equal(result$gross_energy[1], result$gross_energy[2])
  testthat::expect_equal(
    grepl("temp_assumed_15C", result$method_energy),
    c(FALSE, TRUE)
  )
})

testthat::test_that("no row is lost to the temperature bin lookup", {
  data <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    heads = 100,
    weight = 600,
    diet_quality = "Medium",
    temperature_c = c(-40, 4.9, 5, 24.9, 25, 45)
  )

  result <- whep::estimate_energy_demand(data)

  testthat::expect_equal(nrow(result), 6L)
  testthat::expect_false(anyNA(result$temp_adjustment))
})

testthat::test_that("the bins keep their IPCC half-open bounds", {
  testthat::expect_equal(
    whep:::.temp_adjustment_of(c(-Inf, 4.999, 5, 24.999, 25, 100)),
    c(0.2, 0.2, 0.0, 0.0, 0.1, 0.1)
  )
})

# whep#1136: the real chain reaches this function with a data.table, because
# `get_primary_production(years = ...)` returns one and the livestock bridge
# used to carry that class through. `.ensure_production_cols()` added its
# optional columns with `data[missing] <- NA_real_`, a form `[<-.data.table`
# refuses whatever `missing` holds, so Tier 2 aborted before computing
# anything. Every fixture above is a tibble, which takes that line happily --
# only a data.table can fail here.
testthat::test_that("a data.table input solves the same energy balance", {
  input <- dairy_tier2_fixture()

  from_tibble <- whep::estimate_energy_demand(input)
  from_dt <- whep::estimate_energy_demand(data.table::as.data.table(input))

  testthat::expect_true(tibble::is_tibble(from_dt))
  testthat::expect_false(data.table::is.data.table(from_dt))
  testthat::expect_equal(
    as.data.frame(from_dt),
    as.data.frame(from_tibble)
  )
})

# Cohort life stage: growth and pregnancy (whep#1440) -------------------------

# One row per cattle cohort, no production columns supplied, so every gain and
# pregnancy value is the package default.
cattle_cohort_fixture <- function() {
  tibble::tribble(
    ~species,            ~cohort,              ~weight,
    "Cattle, non-dairy", "Adult Female",       400,
    "Cattle, non-dairy", "Adult Male",         600,
    "Cattle, non-dairy", "Replacement Female", 250,
    "Cattle, non-dairy", "Fattening",          300,
    "Cattle, dairy",     "Adult Female",       550,
    "Cattle, dairy",     "Adult Male",         650,
    "Cattle, dairy",     "Surplus Male",       160
  ) |>
    dplyr::mutate(diet_quality = "Medium", heads = 100)
}

testthat::test_that("mature cohorts gain no weight by default", {
  result <- estimate_energy_demand(cattle_cohort_fixture())
  mature <- result |>
    dplyr::filter(cohort %in% c("Adult Female", "Adult Male"))

  testthat::expect_equal(mature$weight_gain_kg_day, rep(0, nrow(mature)))
  testthat::expect_equal(mature$ne_growth, rep(0, nrow(mature)))
})

testthat::test_that("growing cohorts keep the species growth default", {
  result <- estimate_energy_demand(cattle_cohort_fixture()) |>
    dplyr::filter(
      species == "Cattle, non-dairy",
      cohort %in% c("Replacement Female", "Fattening")
    )

  testthat::expect_equal(result$weight_gain_kg_day, c(0.5, 0.5))
  testthat::expect_true(all(result$ne_growth > 0))
})

testthat::test_that("only mature females carry a pregnancy default", {
  result <- estimate_energy_demand(cattle_cohort_fixture())
  not_cows <- result |>
    dplyr::filter(cohort != "Adult Female")
  dairy_cow <- result |>
    dplyr::filter(species == "Cattle, dairy", cohort == "Adult Female")

  testthat::expect_equal(not_cows$pregnant_fraction, rep(0, nrow(not_cows)))
  testthat::expect_equal(not_cows$ne_pregnancy, rep(0, nrow(not_cows)))
  testthat::expect_equal(dairy_cow$pregnant_fraction, 0.9)
})

testthat::test_that("each row records its cohort life stage", {
  result <- estimate_energy_demand(cattle_cohort_fixture())

  testthat::expect_equal(
    result$cohort_life_stage,
    c(
      "mature_female",
      "mature",
      "growing",
      "growing",
      "mature_female",
      "mature",
      "growing"
    )
  )
})

testthat::test_that("a row with no cohort keeps the species defaults", {
  result <- tibble::tibble(
    species = "Cattle, non-dairy",
    cohort = NA_character_,
    weight = 400,
    diet_quality = "Medium",
    heads = 100
  ) |>
    estimate_energy_demand()

  testthat::expect_equal(result$weight_gain_kg_day, 0.5)
  testthat::expect_true(is.na(result$cohort_life_stage))
})

testthat::test_that("a caller-supplied gain on a mature cohort is kept", {
  result <- tibble::tibble(
    species = "Cattle, non-dairy",
    cohort = "Adult Male",
    weight = 600,
    weight_gain_kg_day = 0.2,
    diet_quality = "Medium",
    heads = 100
  ) |>
    estimate_energy_demand()

  testthat::expect_equal(result$weight_gain_kg_day, 0.2)
})

testthat::test_that("a cohort outside the life-stage table aborts", {
  testthat::expect_error(
    tibble::tibble(
      species = "Cattle, non-dairy",
      cohort = "Heifer",
      weight = 300,
      diet_quality = "Medium",
      heads = 100
    ) |>
      estimate_energy_demand(),
    class = "whep_unknown_cohort"
  )
})

testthat::test_that("every GLEAM cohort has a life stage", {
  cohorts <- unique(gleam_livestock_categories$cohort)
  stages <- whep:::.cohort_life_stages()

  testthat::expect_true(all(cohorts %in% stages$cohort))
  testthat::expect_true(all(
    stages$cohort_life_stage %in% c("mature_female", "mature", "growing")
  ))
})

testthat::test_that("a whole-herd row takes the species defaults", {
  result <- tibble::tibble(
    species = "Sheep",
    cohort = "All",
    weight = 45,
    diet_quality = "Medium",
    heads = 100
  ) |>
    estimate_energy_demand()

  testthat::expect_equal(result$weight_gain_kg_day, 0.1)
  testthat::expect_equal(result$pregnant_fraction, 0.5)
  testthat::expect_true(is.na(result$cohort_life_stage))
})

testthat::test_that("beef cows take the IPCC Table 10A.2 regional rate", {
  result <- tibble::tibble(
    species = "Cattle, non-dairy",
    cohort = "Adult Female",
    iso3 = c("USA", "IND", "KEN", "CHN", "FRA"),
    weight = 400,
    diet_quality = "Medium",
    heads = 100
  ) |>
    estimate_energy_demand()

  testthat::expect_equal(
    result$pregnant_fraction,
    c(0.80, 0.40, (62 * 17 + 54 * 11) / 28 / 100, 53.75 / 100, 0.80)
  )
  testthat::expect_equal(
    result$method_pregnancy,
    c(
      rep("ipcc2019_t10a2", 4),
      "ipcc2019_t10a2_neighbour_assumed"
    )
  )
  testthat::expect_true(all(result$ne_pregnancy > 0))
})

testthat::test_that("a beef cow with no territory takes the declared mean", {
  result <- tibble::tibble(
    species = "Cattle, non-dairy",
    cohort = "Adult Female",
    weight = 400,
    diet_quality = "Medium",
    heads = 100
  ) |>
    estimate_energy_demand()
  published <- c(
    0.80,
    0.80,
    0.81,
    0.63,
    53.75 / 100,
    (62 * 17 + 54 * 11) / 28 / 100,
    0.51,
    0.40
  )

  testthat::expect_equal(result$pregnant_fraction, mean(published))
  testthat::expect_equal(
    result$method_pregnancy,
    "ipcc2019_t10a2_mean_assumed"
  )
})

testthat::test_that("method_pregnancy names the rule each row took", {
  result <- cattle_cohort_fixture() |>
    dplyr::bind_rows(
      tibble::tibble(
        species = "Sheep",
        cohort = "All",
        weight = 45,
        diet_quality = "Medium",
        heads = 100
      ),
      tibble::tibble(
        species = "Cattle, dairy",
        cohort = "Adult Female",
        weight = 550,
        pregnant_fraction = 0.7,
        diet_quality = "Medium",
        heads = 100
      )
    ) |>
    estimate_energy_demand()

  testthat::expect_equal(
    result$method_pregnancy,
    c(
      "ipcc2019_t10a2_mean_assumed",
      "not_mature_female",
      "not_mature_female",
      "not_mature_female",
      "species_default",
      "not_mature_female",
      "not_mature_female",
      "species_default_whole_herd",
      "supplied"
    )
  )
  testthat::expect_equal(dplyr::last(result$pregnant_fraction), 0.7)
})

testthat::test_that("estimate_energy_demand runs natively on polity_code with parity", {
  pol_df <- tibble::tibble(
    year = 2000L,
    polity_code = c(
      "USA-1959-2025",
      "IND-1949-2025",
      "KEN-1963-2025",
      "CHN-1950-2025",
      "FRA-1919-2025"
    ),
    species = "Cattle, non-dairy",
    cohort = "Adult Female",
    diet_quality = "Medium",
    heads = 100
  )
  iso_df <- pol_df |>
    dplyr::mutate(iso3 = c("USA", "IND", "KEN", "CHN", "FRA")) |>
    dplyr::select(-"polity_code")
  area_df <- pol_df |>
    dplyr::mutate(area_code = c(231L, 100L, 114L, 41L, 68L)) |>
    dplyr::select(-"polity_code")
  rep_df <- dplyr::rename(pol_df, reporting_polity_code = "polity_code")

  res_pol <- estimate_energy_demand(pol_df)
  res_iso <- estimate_energy_demand(iso_df)
  res_area <- estimate_energy_demand(area_df)
  res_rep <- estimate_energy_demand(rep_df)

  testthat::expect_true("polity_code" %in% names(res_pol))
  testthat::expect_false("area_code" %in% names(res_pol))
  testthat::expect_false("iso3" %in% names(res_pol))
  testthat::expect_false("polity_code" %in% names(res_area))
  testthat::expect_equal(
    dplyr::select(res_pol, -"polity_code"),
    dplyr::select(res_iso, -"iso3"),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::select(res_pol, -"polity_code"),
    dplyr::select(res_area, -"area_code"),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::select(res_pol, -"polity_code"),
    dplyr::select(res_rep, -"reporting_polity_code"),
    tolerance = 1e-12
  )

  # Invalid non-character polity_code aborts cleanly at Boundary 1.
  bad_pol <- dplyr::mutate(pol_df, polity_code = seq_len(nrow(pol_df)))
  testthat::expect_error(
    estimate_energy_demand(bad_pol),
    class = "whep_invalid_polity_key"
  )
})

# .get_general_species(): anchored word boundaries (whep#1937) -----------------

testthat::test_that(".get_general_species() blocks false substring collisions", {
  canon <- c(
    "Cattle",
    "Buffalo",
    "Sheep",
    "Goats",
    "Swine",
    "Poultry",
    "Horses",
    "Camels",
    "Camelids, other",
    "Mules and Asses"
  )

  pigeon_labels <- c(
    "Pigeons and other birds",
    "Pigeons",
    "Meat of pigeons",
    "Meat of pigeons and other birds n.e.c., fresh, chilled or frozen",
    "Pigeon peas, dry",
    "Pigment"
  )
  pigeon_mapped <- whep:::.get_general_species(pigeon_labels)
  testthat::expect_false(any(pigeon_mapped == "Swine"))
  testthat::expect_identical(pigeon_mapped, pigeon_labels)

  false_hits <- c(
    pigeon_labels,
    "Cassava",
    "Cassava and products",
    "Cassava, fresh",
    "Grass",
    "Grasses",
    "Grassland",
    "Ryegrass",
    "Switchgrass",
    "Molasses",
    "Sugarcane bagasse",
    "Potassium carbonate",
    "Mullet",
    "Gooseberries",
    "VEZA HENO PROMEDIO",
    "Kitchen",
    "Athens",
    "beusen_arrhenius_factor",
    "Duckweed",
    "Geoduck",
    "Horseradish",
    "Scapegoat",
    "Camelina",
    "Camellia",
    "Hedgehog",
    "Warthog",
    "Groundhog",
    "Mahogany",
    "Sheep_goats"
  )

  for (mode in c("legacy_camels", "distinct")) {
    mapped <- whep:::.get_general_species(false_hits, camelid_mapping = mode)
    testthat::expect_false(any(mapped %in% canon))
    testthat::expect_identical(mapped, false_hits)
  }

  # Downstream estimate_energy_demand() must not route pigeons to Swine.
  pigeon_energy <- tibble::tibble(
    species = "Pigeons and other birds",
    cohort = "All",
    weight = 0.4,
    diet_quality = "High",
    heads = 100
  ) |>
    estimate_energy_demand()
  testthat::expect_identical(
    pigeon_energy$species_gen,
    "Pigeons and other birds"
  )
  testthat::expect_equal(pigeon_energy$weight_gain_kg_day, 0)
})

testthat::test_that(".get_general_species() preserves legitimate species forms", {
  expected_legacy <- c(
    "Cattle" = "Cattle",
    "Cattle, dairy" = "Cattle",
    "Cattle, non-dairy" = "Cattle",
    "Dairy Cattle" = "Cattle",
    "Beef cattle" = "Cattle",
    "Other Cattle" = "Cattle",
    "Buffalo" = "Buffalo",
    "Buffaloes" = "Buffalo",
    "Buffalos" = "Buffalo",
    "Sheep" = "Sheep",
    "Goat" = "Goats",
    "Goats" = "Goats",
    "Mutton & Goat Meat" = "Goats",
    "Pig" = "Swine",
    "Pigs" = "Swine",
    "Pigmeat" = "Swine",
    "Pig meat" = "Swine",
    "Swine" = "Swine",
    "Swine, market" = "Swine",
    "Swine, breeding" = "Swine",
    "Hog" = "Swine",
    "Hogs" = "Swine",
    "Poultry" = "Poultry",
    "Chicken" = "Poultry",
    "Chickens" = "Poultry",
    "Chickens, broilers" = "Poultry",
    "Chickens, layers" = "Poultry",
    "Hen" = "Poultry",
    "Hens" = "Poultry",
    "Hen eggs in shell, fresh" = "Poultry",
    "Chicken, Hens >/= 1 yr" = "Poultry",
    "Duck" = "Poultry",
    "Ducks" = "Poultry",
    "Geese" = "Poultry",
    "Goose" = "Poultry",
    "Turkey" = "Poultry",
    "Turkeys" = "Poultry",
    "Horse" = "Horses",
    "Horses" = "Horses",
    "Camel" = "Camels",
    "Camels" = "Camels",
    "Camelids, other" = "Camels",
    "Camelids other" = "Camels",
    "Camelids_other" = "Camels",
    "Mule" = "Mules and Asses",
    "Mules" = "Mules and Asses",
    "Ass" = "Mules and Asses",
    "Asses" = "Mules and Asses",
    "Donkey" = "Mules and Asses",
    "Donkeys" = "Mules and Asses",
    "Mules and Asses" = "Mules and Asses",
    "Donkeys_mules" = "Mules and Asses",
    "Meat of mules, fresh or chilled" = "Mules and Asses",
    "Meat of asses, fresh or chilled" = "Mules and Asses",
    "Rabbits and hares" = "Rabbits and hares",
    "Rodents, other" = "Rodents, other",
    "Llamas" = "Llamas",
    "Bees" = "Bees",
    "Game" = "Game"
  )

  testthat::expect_identical(
    whep:::.get_general_species(names(expected_legacy)),
    unname(expected_legacy)
  )

  expected_distinct <- expected_legacy
  camelid_keys <- c("Camelids, other", "Camelids other", "Camelids_other")
  expected_distinct[camelid_keys] <- "Camelids, other"
  testthat::expect_identical(
    whep:::.get_general_species(
      names(expected_distinct),
      camelid_mapping = "distinct"
    ),
    unname(expected_distinct)
  )

  testthat::expect_identical(
    whep:::.get_general_species(c("Cattle", NA_character_, "Pigs")),
    c("Cattle", NA_character_, "Swine")
  )
  testthat::expect_identical(
    whep:::.get_general_species(
      c("Camelids, other", NA_character_),
      camelid_mapping = "distinct"
    ),
    c("Camelids, other", NA_character_)
  )
})

testthat::test_that(".get_general_species() passes package-wide vocabulary invariant", {
  canon <- c(
    "Cattle",
    "Buffalo",
    "Sheep",
    "Goats",
    "Swine",
    "Poultry",
    "Horses",
    "Camels",
    "Camelids, other",
    "Mules and Asses"
  )
  pkg_labels <- unique(stats::na.omit(c(
    whep::items_full$item_cbs,
    whep::items_full$proc,
    whep::items_full$Name_biomass,
    whep::items_full$FEDNA,
    whep::items_prod$item_prod_name,
    whep::animals_codes$item_cbs,
    whep::animals_codes$Livestock_name,
    whep::biomass_coefs$Name_biomass,
    whep::gleam_dressing_percentages$species,
    whep::ipcc_n_excretion_tier1$category,
    whep::ipcc_n_excretion_tier1$ipcc_category
  )))

  suspect <- pkg_labels[grepl(
    "(?i)pigeon|pigment|gooseberr|cassava|grass|molass|bagass|potassium|heno",
    pkg_labels,
    perl = TRUE
  )]
  testthat::expect_gt(length(suspect), 0L)
  for (mode in c("legacy_camels", "distinct")) {
    mapped <- whep:::.get_general_species(suspect, camelid_mapping = mode)
    testthat::expect_false(any(mapped %in% canon))
    testthat::expect_identical(mapped, suspect)
  }

  # All 22 animals_codes$item_cbs entries keep exact canonical mapping.
  ac <- whep::animals_codes$item_cbs
  expected_ac <- c(
    "Animals live nes",
    "Mules and Asses",
    "Buffalo",
    "Camels",
    "Camels",
    "Cattle",
    "Cattle",
    "Poultry",
    "Poultry",
    "Poultry",
    "Goats",
    "Horses",
    "Mules and Asses",
    "Swine",
    "Swine",
    "Rabbits and hares",
    "Rodents, other",
    "Sheep",
    "Poultry",
    "Poultry",
    "Bees",
    "Game"
  )
  testthat::expect_identical(whep:::.get_general_species(ac), expected_ac)
  expected_ac_dist <- expected_ac
  expected_ac_dist[ac == "Camelids, other"] <- "Camelids, other"
  testthat::expect_identical(
    whep:::.get_general_species(ac, camelid_mapping = "distinct"),
    expected_ac_dist
  )
})

# .join_weights(): omitted cohort and zero-row guard ---------------------------

testthat::test_that("estimate_energy_demand() handles omitted cohort when weight is missing", {
  # Without region key: weight omitted and weight = NA_real_.
  no_reg_no_wt <- tibble::tibble(
    species = "Dairy Cattle",
    heads = 100,
    diet_quality = "High"
  )
  no_reg_ref <- dplyr::mutate(no_reg_no_wt, cohort = NA_character_)

  res_no_reg <- testthat::expect_no_warning(
    whep::estimate_energy_demand(no_reg_no_wt)
  )
  ref_no_reg <- testthat::expect_no_warning(
    whep::estimate_energy_demand(no_reg_ref)
  )

  testthat::expect_false(rlang::has_name(res_no_reg, "cohort"))
  testthat::expect_true(is.na(res_no_reg$weight))
  testthat::expect_true(is.na(res_no_reg$cohort_life_stage))
  testthat::expect_identical(
    res_no_reg$method_pregnancy,
    "species_default_whole_herd"
  )
  testthat::expect_identical(
    res_no_reg,
    dplyr::select(ref_no_reg, -"cohort")
  )

  # With polity_code: exercises the regional key_df + .lve_key_index() branch.
  reg_no_wt <- tibble::tibble(
    species = c("Dairy Cattle", "Beef Cattle"),
    polity_code = c("DEU-1990-2025", "IND-1949-2025"),
    heads = c(100, 50),
    diet_quality = c("High", "Medium")
  )
  reg_ref <- dplyr::mutate(reg_no_wt, cohort = NA_character_)

  res_reg <- testthat::expect_no_warning(
    whep::estimate_energy_demand(reg_no_wt)
  )
  ref_reg <- testthat::expect_no_warning(
    whep::estimate_energy_demand(reg_ref)
  )

  testthat::expect_identical(
    res_reg$gleam_region,
    c("Western Europe", "South Asia")
  )
  testthat::expect_true(all(is.na(res_reg$weight)))
  testthat::expect_identical(res_reg, dplyr::select(ref_reg, -"cohort"))

  # Partial weight with omitted cohort keeps supplied weight and leaves NA row.
  partial_wt <- tibble::tibble(
    species = c("Dairy Cattle", "Dairy Cattle"),
    polity_code = c("DEU-1990-2025", "DEU-1990-2025"),
    heads = c(100, 100),
    weight = c(600, NA_real_),
    diet_quality = c("High", "High")
  )
  supplied_only <- whep::estimate_energy_demand(partial_wt[1L, ])
  res_partial <- testthat::expect_no_warning(
    whep::estimate_energy_demand(partial_wt)
  )

  testthat::expect_equal(
    res_partial$gross_energy[1L],
    supplied_only$gross_energy[1L],
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(res_partial$weight[2L]))
  testthat::expect_true(is.na(res_partial$gross_energy[2L]))
})

testthat::test_that("estimate_energy_demand() and .join_weights() handle 0-row inputs", {
  empty_no_cohort <- tibble::tibble(
    species = character(),
    polity_code = character(),
    heads = numeric(),
    diet_quality = character()
  )
  res_empty <- testthat::expect_no_warning(
    whep::estimate_energy_demand(empty_no_cohort)
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_type(res_empty$weight, "double")
  testthat::expect_type(res_empty$gleam_region, "character")
  testthat::expect_type(res_empty$gross_energy, "double")

  jw_empty <- whep:::.join_weights(
    tibble::tibble(
      species = character(),
      species_gen = character(),
      heads = numeric()
    )
  )
  testthat::expect_equal(nrow(jw_empty), 0L)
  testthat::expect_type(jw_empty$weight, "double")
})

# Mathematical and structural invariants ---------------------------------------

.inv_energy_fixture <- function() {
  tibble::tribble(
    ~species,            ~cohort,              ~weight, ~milk_yield_kg_day, ~wool_production_kg_yr, ~diet_quality, ~temperature_c, ~grazing_distance_km,
    "Cattle, dairy",     "Adult Female",       600,     22,                 0,                      "High",        15,             1.0,
    "Cattle, non-dairy", "Fattening",          350,     0,                  0,                      "Medium",      -5,             2.5,
    "Buffalo, dairy",    "Adult Female",       520,     9,                  0,                      "Medium",      28,             0.5,
    "Buffalo",           "Adult Male",         600,     0,                  0,                      "Low",         20,             1.5,
    "Sheep",             "Adult Female",       60,      1.5,                4.0,                    "Medium",      10,             3.0,
    "Goats",             "Adult Female",       45,      1.8,                2.0,                    "Low",         30,             2.0
  ) |>
    dplyr::mutate(heads = 50)
}

testthat::test_that("IPCC Eq 10.16 algebraic conservation holds across species", {
  for (lm in c("milk_composition", "ipcc2019")) {
    out <- whep::estimate_energy_demand(
      .inv_energy_fixture(),
      lactation_method = lm
    )

    testthat::expect_equal(
      out$ne_total_maintenance,
      out$ne_maintenance +
        out$ne_activity +
        out$ne_lactation +
        out$ne_work +
        out$ne_pregnancy,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      out$ne_total_growth,
      out$ne_growth + out$ne_wool,
      tolerance = 1e-12
    )
    expected_ge <- (out$ne_total_maintenance /
      out$rem +
      out$ne_total_growth / out$reg) /
      (out$de_percent / 100)
    testthat::expect_equal(out$gross_energy, expected_ge, tolerance = 1e-12)
    testthat::expect_true(all(is.finite(out$gross_energy)))
    testthat::expect_true(all(out$gross_energy > 0))
    testthat::expect_true(all(out$ne_maintenance >= 0))
    testthat::expect_true(all(out$ne_activity >= 0))
    testthat::expect_true(all(out$ne_lactation >= 0))
    testthat::expect_true(all(out$ne_work >= 0))
    testthat::expect_true(all(out$ne_pregnancy >= 0))
    testthat::expect_true(all(out$ne_growth >= 0))
    testthat::expect_true(all(out$ne_wool >= 0))
  }
})

testthat::test_that("estimate_energy_demand is permutation and duplication invariant", {
  base_df <- .inv_energy_fixture()
  ref <- whep::estimate_energy_demand(base_df)

  perm <- c(6L, 2L, 5L, 1L, 4L, 3L)
  shuffled <- whep::estimate_energy_demand(base_df[perm, ])
  testthat::expect_equal(shuffled, ref[perm, ], tolerance = 1e-14)

  dup_idx <- c(1L, 1L, 5L, 5L, 5L)
  duped <- whep::estimate_energy_demand(base_df[dup_idx, ])
  testthat::expect_equal(nrow(duped), length(dup_idx))
  testthat::expect_equal(duped, ref[dup_idx, ], tolerance = 1e-14)
})

testthat::test_that("monotonicity and REM/REG bounds hold across valid domains", {
  de_seq <- seq(10, 100, by = 2.5)
  rem_v <- whep:::.calc_rem(de_seq)
  reg_v <- whep:::.calc_reg(de_seq)
  testthat::expect_true(all(is.finite(rem_v) & rem_v >= 0.3 & rem_v <= 0.8))
  testthat::expect_true(all(is.finite(reg_v) & reg_v >= 0.2 & reg_v <= 0.6))

  de_grid <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    heads = 10,
    weight = 600,
    milk_yield_kg_day = 20,
    diet_quality = "Medium",
    temperature_c = 15,
    de_percent = c(45, 55, 65, 75, 85)
  ) |>
    whep::estimate_energy_demand()
  testthat::expect_true(all(diff(de_grid$gross_energy) < 0))

  walk_grid <- tibble::tibble(
    species = "Sheep",
    cohort = "Adult Female",
    heads = 10,
    weight = 50,
    diet_quality = "Medium",
    temperature_c = 15,
    grazing_distance_km = c(0, 2, 5)
  ) |>
    whep::estimate_energy_demand()
  testthat::expect_true(all(diff(walk_grid$ne_activity) > 0))
  testthat::expect_equal(
    diff(walk_grid$ne_activity) / diff(walk_grid$grazing_distance_km),
    rep(0.0019 * 50, 2L),
    tolerance = 1e-12
  )

  sys_grid <- tibble::tibble(
    species = "Beef Cattle",
    cohort = "Fattening",
    heads = 10,
    weight = 400,
    diet_quality = "Medium",
    temperature_c = 15,
    system = c("Feedlot", "Pasture")
  ) |>
    whep::estimate_energy_demand()
  testthat::expect_lt(sys_grid$ne_activity[1L], sys_grid$ne_activity[2L])
  testthat::expect_equal(sys_grid$ne_activity[1L], 0)
})

testthat::test_that("valid boundary, integer, factor, and keyed DT inputs match reference", {
  ref <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    heads = 100,
    weight = 600,
    milk_yield_kg_day = 20,
    diet_quality = "High",
    temperature_c = 15,
    grazing_distance_km = 2,
    de_percent = 75
  ) |>
    whep::estimate_energy_demand()

  int_in <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    heads = 100L,
    weight = 600L,
    milk_yield_kg_day = 20L,
    diet_quality = "High",
    temperature_c = 15L,
    grazing_distance_km = 2L,
    de_percent = 75L
  ) |>
    whep::estimate_energy_demand()
  testthat::expect_equal(
    int_in$gross_energy,
    ref$gross_energy,
    tolerance = 1e-14
  )

  fac_in <- tibble::tibble(
    species = factor("Dairy Cattle"),
    cohort = factor("Adult Female"),
    heads = 100,
    weight = 600,
    milk_yield_kg_day = 20,
    diet_quality = factor("High"),
    temperature_c = 15,
    grazing_distance_km = 2,
    de_percent = 75
  ) |>
    whep::estimate_energy_demand()
  testthat::expect_equal(
    fac_in$gross_energy,
    ref$gross_energy,
    tolerance = 1e-14
  )

  zero_wt <- tibble::tibble(
    species = "Beef Cattle",
    cohort = "Adult Male",
    heads = 10,
    weight = 0,
    diet_quality = "Medium",
    temperature_c = 15
  ) |>
    whep::estimate_energy_demand()
  testthat::expect_equal(zero_wt$ne_maintenance, 0)
  testthat::expect_equal(zero_wt$ne_activity, 0)
  testthat::expect_equal(zero_wt$gross_energy, 0)

  dt_keyed <- data.table::as.data.table(dairy_tier2_fixture())
  dt_keyed[, `extra col` := 7]
  data.table::setkey(dt_keyed, species)
  dt_snap <- data.table::copy(dt_keyed)
  dt_out <- whep::estimate_energy_demand(dt_keyed)
  testthat::expect_identical(dt_keyed, dt_snap)
  testthat::expect_true(tibble::is_tibble(dt_out))
  testthat::expect_false(data.table::is.data.table(dt_out))
  testthat::expect_null(attr(dt_out, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(dt_out, "sorted", exact = TRUE))
  testthat::expect_true("extra col" %in% names(dt_out))
})

# Red-before-fix regressions: input validation (Bug 1) -------------------------

testthat::test_that("estimate_energy_demand rejects unknown method and non-data.frame", {
  testthat::expect_error(
    whep::estimate_energy_demand(dairy_tier2_fixture(), method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(NULL),
    class = "whep_invalid_input"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(
      list(species = "Dairy Cattle", heads = 10, diet_quality = "High")
    ),
    class = "whep_invalid_input"
  )
})

testthat::test_that("estimate_energy_demand validates required species column and type", {
  testthat::expect_error(
    whep::estimate_energy_demand(
      tibble::tibble(
        heads = c(10, 20),
        weight = c(500, 600),
        diet_quality = "High"
      )
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(
      tibble::tibble(heads = numeric(), diet_quality = character())
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(
      tibble::tibble(
        species = 1L,
        heads = 10,
        weight = 500,
        diet_quality = "High"
      )
    ),
    class = "whep_invalid_input"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(
      tibble::tibble(
        species = TRUE,
        heads = 10,
        weight = 500,
        diet_quality = "High"
      )
    ),
    class = "whep_invalid_input"
  )
})

# Red-before-fix regressions: provenance, grouped_df, DT helpers (Bug 2) -------

testthat::test_that("estimate_energy_demand preserves whep_restricted_tbl across input types", {
  restricted_src <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  base_in <- dairy_tier2_fixture()

  cases <- list(
    dt = whep::whep_carry_access(
      data.table::as.data.table(base_in),
      restricted_src
    ),
    df = whep::whep_carry_access(as.data.frame(base_in), restricted_src),
    tbl_selfref = {
      tmp <- whep::whep_carry_access(base_in, restricted_src)
      attr(tmp, ".internal.selfref") <- attr(
        data.table::data.table(a = 1),
        ".internal.selfref"
      )
      tmp
    },
    dt_empty = whep::whep_carry_access(
      data.table::as.data.table(base_in[0L, ]),
      restricted_src
    ),
    col_only = dplyr::mutate(base_in, data_access = "restricted")
  )

  for (nm in names(cases)) {
    out <- whep::estimate_energy_demand(cases[[nm]])
    testthat::expect_s3_class(out, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
    testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
    agg <- dplyr::summarise(out, ge = sum(.data$gross_energy), .by = "species")
    testthat::expect_identical(whep::whep_data_access(agg), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(agg),
      class = "whep_restricted_publish"
    )
  }
})

testthat::test_that("estimate_energy_demand ungroups grouped_df and DT helper does not crash", {
  g_in <- dplyr::group_by(.inv_energy_fixture(), .data$species)
  g_out <- whep::estimate_energy_demand(g_in)
  testthat::expect_false(dplyr::is_grouped_df(g_out))
  testthat::expect_null(attr(g_out, "groups", exact = TRUE))

  dt_in <- data.table::as.data.table(dairy_tier2_fixture())
  dt_snap <- data.table::copy(dt_in)
  ens <- whep:::.ensure_production_cols(dt_in)
  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_true(tibble::is_tibble(ens))
  testthat::expect_false(data.table::is.data.table(ens))
  testthat::expect_true("wool_production_kg_yr" %in% names(ens))
})

# Red-before-fix regressions: de_percent / REM / REG domain (Bug 3) ------------

testthat::test_that("invalid de_percent aborts instead of producing Inf, negative GE, or NaN", {
  base_in <- dairy_tier2_fixture()
  for (bad_de in c(0, -10, 150, Inf, -Inf, NaN)) {
    testthat::expect_error(
      whep::estimate_energy_demand(dplyr::mutate(base_in, de_percent = bad_de)),
      class = "whep_invalid_energy_input"
    )
    testthat::expect_error(
      whep:::.calc_rem(bad_de),
      class = "whep_invalid_energy_input"
    )
    testthat::expect_error(
      whep:::.calc_reg(bad_de),
      class = "whep_invalid_energy_input"
    )
  }
  testthat::expect_identical(whep:::.calc_rem(NA_real_), NA_real_)
  testthat::expect_identical(whep:::.calc_reg(NA_real_), NA_real_)
  testthat::expect_identical(whep:::.calc_rem(numeric()), numeric())
  testthat::expect_identical(whep:::.calc_reg(numeric()), numeric())
})

# Red-before-fix regressions: NaN, Inf, negatives, bounds, types (Bug 4) -------

testthat::test_that("NaN and Inf numeric inputs abort instead of defaulting or leaking NaN", {
  base_in <- dairy_tier2_fixture()
  num_cols <- c(
    "weight",
    "cfi",
    "milk_yield_kg_day",
    "fat_percent",
    "protein_percent",
    "lactose_percent",
    "weight_gain_kg_day",
    "work_hours_day",
    "work_coef",
    "pregnant_fraction",
    "wool_production_kg_yr",
    "grazing_distance_km",
    "temperature_c",
    "de_percent"
  )
  for (col in num_cols) {
    for (bad_val in c(NaN, Inf, -Inf)) {
      bad_df <- base_in
      if (identical(col, "wool_production_kg_yr")) {
        bad_df$species <- "Sheep"
      }
      bad_df[[col]] <- bad_val
      testthat::expect_error(
        whep::estimate_energy_demand(bad_df),
        class = "whep_invalid_energy_input"
      )
    }
  }
})

testthat::test_that("negative and out-of-range physical inputs abort cleanly", {
  base_in <- dairy_tier2_fixture()
  non_neg <- c(
    "weight",
    "cfi",
    "milk_yield_kg_day",
    "fat_percent",
    "protein_percent",
    "lactose_percent",
    "weight_gain_kg_day",
    "work_hours_day",
    "work_coef",
    "pregnant_fraction",
    "wool_production_kg_yr",
    "grazing_distance_km",
    "ndf_percent"
  )
  for (col in non_neg) {
    bad_df <- base_in
    if (identical(col, "wool_production_kg_yr")) {
      bad_df$species <- "Sheep"
    }
    bad_df[[col]] <- -1
    testthat::expect_error(
      whep::estimate_energy_demand(bad_df),
      class = "whep_invalid_energy_input"
    )
  }

  upper_cases <- list(
    list(col = "fat_percent", val = 101),
    list(col = "protein_percent", val = 101),
    list(col = "lactose_percent", val = 101),
    list(col = "ndf_percent", val = 101),
    list(col = "pregnant_fraction", val = 1.5),
    list(col = "work_hours_day", val = 25)
  )
  for (uc in upper_cases) {
    bad_df <- base_in
    bad_df[[uc$col]] <- uc$val
    testthat::expect_error(
      whep::estimate_energy_demand(bad_df),
      class = "whep_invalid_energy_input"
    )
  }

  testthat::expect_error(
    whep::estimate_energy_demand(dplyr::mutate(base_in, weight = "600")),
    class = "whep_invalid_energy_input"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(dplyr::mutate(base_in, weight = TRUE)),
    class = "whep_invalid_energy_input"
  )

  empty_lgl <- tibble::tibble(
    species = character(),
    heads = numeric(),
    diet_quality = character(),
    cfi = logical(),
    de_percent = logical(),
    work_coef = logical()
  )
  res_lgl <- testthat::expect_no_warning(whep::estimate_energy_demand(
    empty_lgl
  ))
  testthat::expect_type(res_lgl$cfi, "double")
  testthat::expect_type(res_lgl$de_percent, "double")
  testthat::expect_type(res_lgl$work_coef, "double")
})

# Red-before-fix regressions: 0-row feed characteristics & ndf_percent (Bug 5) -

testthat::test_that(".join_feed_characteristics handles 0-row data.frame and keeps ndf_percent", {
  df0 <- data.frame(
    species = character(),
    method_energy = character(),
    stringsAsFactors = FALSE
  )
  res0 <- testthat::expect_no_warning(whep:::.join_feed_characteristics(df0))
  testthat::expect_equal(nrow(res0), 0L)
  testthat::expect_type(res0$diet_quality, "character")
  testthat::expect_type(res0$de_percent, "double")
  testthat::expect_type(res0$ndf_percent, "double")

  empty_no_dq <- tibble::tibble(species = character(), heads = numeric())
  res_nodq <- testthat::expect_no_warning(
    whep::estimate_energy_demand(empty_no_dq)
  )
  testthat::expect_equal(nrow(res_nodq), 0L)

  ndf_in <- dplyr::bind_rows(dairy_tier2_fixture(), dairy_tier2_fixture()) |>
    dplyr::mutate(ndf_percent = c(42, NA_real_))
  ndf_out <- whep::estimate_energy_demand(ndf_in)
  testthat::expect_equal(ndf_out$ndf_percent, c(42, 35))
})

# Red-before-fix regressions: non_dairy, Dairy Sheep/Goats, neg milk (Bug 6) ---

testthat::test_that(".is_dairy excludes underscore non_dairy and Dairy Sheep/Goats resolve coefs", {
  testthat::expect_identical(
    whep:::.is_dairy(
      c(
        "Cattle, non_dairy",
        "cattle_non_dairy",
        "Cattle, non-dairy",
        "Cattle, dairy"
      )
    ),
    c(FALSE, FALSE, FALSE, TRUE)
  )

  testthat::expect_identical(
    whep:::.get_subcategory(
      c("Dairy Sheep", "Dairy Goats", "Dairy Cattle", "Dairy Buffalo")
    ),
    c("All", "All", "Dairy", "Dairy")
  )

  dsg <- tibble::tibble(
    species = c("Dairy Sheep", "Dairy Goats"),
    cohort = "Adult Female",
    heads = c(10, 10),
    weight = c(60, 50),
    milk_yield_kg_day = c(2, 2),
    diet_quality = "Medium",
    temperature_c = 15
  )
  plain_sg <- dplyr::mutate(dsg, species = c("Sheep", "Goats"))
  out_dsg <- whep::estimate_energy_demand(dsg)
  out_plain <- whep::estimate_energy_demand(plain_sg)

  testthat::expect_false(anyNA(out_dsg$gross_energy))
  testthat::expect_equal(out_dsg$gross_energy, out_plain$gross_energy)

  testthat::expect_identical(
    whep:::.lactation_equation(
      c(-2, 0, 5),
      c(3, 3, 3),
      c(4, 4, 4),
      c("Cattle", "Cattle", "Cattle"),
      "milk_composition"
    ),
    c("none", "none", "nrc2001_milk_composition")
  )
})

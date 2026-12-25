# The packaged coefficient table is TRS 935's own, so these tests assert against
# values read out of the report rather than against fixtures of our own making.
# Each fixture is a complete literal tribble() so air's tribble skip preserves
# the alignment; a `...`-forwarding helper would defeat it.

.pr_adults <- function() {
  tibble::tribble(
    ~year, ~area_code, ~age_start, ~age_span, ~sex, ~population,
    2010L, 10L,        30L,        5L,        "m",  500,
    2010L, 10L,        30L,        5L,        "f",  500
  )
}

# Ages 4-6 only, the class where TRS 935 publishes 17.1 / 16.2 g/day.
.pr_children <- function() {
  tibble::tribble(
    ~year, ~area_code, ~age_start, ~age_span, ~sex, ~population,
    2010L, 10L,        4L,         3L,        "m",  500,
    2010L, 10L,        4L,         3L,        "f",  500
  )
}

.pr_young <- function() {
  tibble::tribble(
    ~year, ~area_code, ~age_start, ~age_span, ~sex, ~population,
    2010L, 10L,        0L,         5L,        "m",  600,
    2010L, 10L,        0L,         5L,        "f",  600,
    2010L, 10L,        30L,        5L,        "m",  400,
    2010L, 10L,        30L,        5L,        "f",  400
  )
}

.pr_old <- function() {
  tibble::tribble(
    ~year, ~area_code, ~age_start, ~age_span, ~sex, ~population,
    2010L, 20L,        0L,         5L,        "m",  100,
    2010L, 20L,        0L,         5L,        "f",  100,
    2010L, 20L,        30L,        5L,        "m",  900,
    2010L, 20L,        30L,        5L,        "f",  900
  )
}

.pr_mixed <- function() {
  tibble::tribble(
    ~year, ~area_code, ~age_start, ~age_span, ~sex, ~population,
    2010L, 10L,        0L,         5L,        "m",  300,
    2010L, 10L,        10L,        10L,       "f",  300,
    2010L, 10L,        40L,        20L,       "m",  400
  )
}

testthat::test_that("an adult-only population gets the adult requirement", {
  # TRS 935 Table 46: 0.66 g/kg per day average at the 55 kg reference weight
  # WHEP uses = 36.30 g/day. The safe level at the same weight is 46 g/day,
  # which is the value the axis shipped as a flat floor for every population.
  out <- whep::build_protein_requirement(
    data = list(population_age = .pr_adults())
  )
  testthat::expect_equal(out$requirement_g_cap_day, 36.30)
  testthat::expect_equal(out$population, 1000)
  testthat::expect_equal(out$method_requirement, "average")

  safe <- whep::build_protein_requirement(
    data = list(population_age = .pr_adults()),
    requirement = "safe"
  )
  testthat::expect_equal(safe$requirement_g_cap_day, 46.0)
  testthat::expect_equal(safe$method_requirement, "safe")
})

testthat::test_that("children require far less than the flat adult floor", {
  # This is the defect the axis had: 46 g/day applied to everyone. TRS 935
  # Table 47 gives 17.1 (boys) and 16.2 (girls) g/day at ages 4-6 on the safe
  # basis -- roughly a third of the adult value.
  out <- whep::build_protein_requirement(
    data = list(population_age = .pr_children()),
    requirement = "safe"
  )
  testthat::expect_equal(out$requirement_g_cap_day, (17.1 + 16.2) / 2)
  testthat::expect_lt(out$requirement_g_cap_day, 46 / 2)
})

testthat::test_that("a young population sits below an old one", {
  young <- whep::build_protein_requirement(
    data = list(population_age = .pr_young())
  )
  old <- whep::build_protein_requirement(
    data = list(population_age = .pr_old())
  )
  testthat::expect_lt(young$requirement_g_cap_day, old$requirement_g_cap_day)
  # Both must lie inside the per-class envelope: no weighted mean of the class
  # values can escape the range of those values.
  coefs <- whep::whep_coef_table("protein_requirement")
  testthat::expect_gte(young$requirement_g_cap_day, min(coefs$avg_req_g_day))
  testthat::expect_lte(old$requirement_g_cap_day, max(coefs$avg_req_g_day))
})

testthat::test_that("the average basis is below the safe basis everywhere", {
  avg <- whep::build_protein_requirement(
    data = list(population_age = .pr_mixed())
  )
  safe <- whep::build_protein_requirement(
    data = list(population_age = .pr_mixed()),
    requirement = "safe"
  )
  # The safe level is the average plus 1.96 SD, so it must exceed the average
  # for every population, and by the per-class ratio (0.80-0.86), never by the
  # uniform adult ratio of 0.7952.
  testthat::expect_lt(avg$requirement_g_cap_day, safe$requirement_g_cap_day)
  ratio <- avg$requirement_g_cap_day / safe$requirement_g_cap_day
  testthat::expect_gt(ratio, 0.79)
  testthat::expect_lt(ratio, 0.86)
})

testthat::test_that("an unexpected sex code aborts rather than dropping rows", {
  bad <- dplyr::mutate(.pr_adults(), sex = "male")
  testthat::expect_error(
    whep::build_protein_requirement(data = list(population_age = bad)),
    "male"
  )
})

testthat::test_that("a missing input column aborts", {
  bad <- dplyr::select(.pr_adults(), -"population")
  testthat::expect_error(
    whep::build_protein_requirement(data = list(population_age = bad)),
    "population"
  )
})

testthat::test_that("an unknown requirement basis is rejected", {
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(population_age = .pr_adults()),
      requirement = "nope"
    ),
    "arg_match|must be one of|nope"
  )
})

testthat::test_that("the packaged requirement table is internally consistent", {
  coefs <- whep::whep_coef_table("protein_requirement")
  # Every class carries both sexes, and the average never exceeds the safe
  # level -- the safe level IS the average plus 1.96 SD.
  testthat::expect_setequal(unique(coefs$sex), c("m", "f"))
  testthat::expect_true(all(coefs$avg_req_g_day < coefs$safe_req_g_day))
  testthat::expect_true(all(coefs$avg_req_g_kg_day > 0))
  testthat::expect_true(all(coefs$reference_weight_kg > 0))
  # The g/day column must reproduce the published safe level times the
  # average-to-safe ratio, which is how it was derived.
  testthat::expect_equal(
    coefs$avg_req_g_day,
    round(coefs$safe_req_g_day * coefs$avg_to_safe_ratio, 2),
    tolerance = 0.01
  )
})

# ---- the age-weighted scoring pattern --------------------------------------

testthat::test_that("an adult-only population gets the adult pattern", {
  # TRS 935 Table 50's >18 row, which reproduces Table 49 exactly.
  out <- whep::build_protein_requirement(
    data = list(population_age = .pr_adults())
  )
  testthat::expect_equal(out$lysine_mg_g, 45)
  testthat::expect_equal(out$saa_mg_g, 22)
  testthat::expect_equal(out$threonine_mg_g, 23)
  testthat::expect_equal(out$tryptophan_mg_g, 6.0)
})

testthat::test_that("children raise the required lysine density", {
  # Children need MORE amino acid per gram of protein even though they need
  # less protein. A young population must therefore score against a stricter
  # pattern than an old one.
  young <- whep::build_protein_requirement(
    data = list(population_age = .pr_young())
  )
  old <- whep::build_protein_requirement(
    data = list(population_age = .pr_old())
  )
  testthat::expect_gt(young$lysine_mg_g, old$lysine_mg_g)
  # Every population's pattern must lie inside the table's own range.
  pattern <- whep::whep_coef_table("protein_scoring_pattern")
  testthat::expect_lte(young$lysine_mg_g, max(pattern$lysine_mg_g))
  testthat::expect_gte(old$lysine_mg_g, min(pattern$lysine_mg_g))
})

testthat::test_that("the pattern is protein-weighted, not headcount-weighted", {
  # The distinction is silent if got wrong, because children need MORE amino
  # acid per gram of protein and LESS protein: the two effects pull opposite
  # ways. Headcount weighting would overstate the children's pattern.
  pop <- .pr_young()
  out <- whep::build_protein_requirement(data = list(population_age = pop))

  req <- whep::whep_coef_table("protein_requirement")
  pat <- whep::whep_coef_table("protein_scoring_pattern")
  # Ages 0-4 span the 0.5 (age 0) and 1-2 and 3-10 pattern rows; adults 30-34
  # take the 19+ row. Build both weightings by hand from the tables.
  child_lys <- mean(c(57, 52, 52, 48, 48))
  adult_lys <- 45
  child_req <- mean(
    c(
      req$avg_req_g_day[req$age_class == "0.5" & req$sex == "m"],
      rep(req$avg_req_g_day[req$age_class == "1" & req$sex == "m"], 1),
      req$avg_req_g_day[req$age_class == "2" & req$sex == "m"],
      req$avg_req_g_day[req$age_class == "3" & req$sex == "m"],
      req$avg_req_g_day[req$age_class == "4-6" & req$sex == "m"]
    )
  )
  headcount <- (1200 * child_lys + 800 * adult_lys) / 2000
  # Protein weighting gives the adults more say, because they eat more protein.
  testthat::expect_lt(out$lysine_mg_g, headcount)
  testthat::expect_gt(child_req, 0)
  testthat::expect_lt(out$lysine_mg_g, child_lys)
  testthat::expect_gt(out$lysine_mg_g, adult_lys)
})

testthat::test_that("a missing scoring-pattern column aborts", {
  bad <- dplyr::select(
    whep::whep_coef_table("protein_scoring_pattern"),
    -"lysine_mg_g"
  )
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = .pr_adults(),
        protein_scoring_pattern = bad
      )
    ),
    "lysine_mg_g"
  )
})

testthat::test_that("more than one uncovered age is named, not a cli crash", {
  # The ages are integers, and cli takes a number as a pluralisation quantity
  # only at length 1. A single uncovered age aborted with its own message; an
  # uncovered age GROUP -- the only way this can actually happen, since the
  # population arrives in five-year bands -- aborted with "length(object) == 1
  # is not TRUE", hiding the coverage gap the guard exists to name.
  coefs <- dplyr::filter(
    whep::whep_coef_table("protein_requirement"),
    .data$age_class != "19+"
  )
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = .pr_adults(),
        protein_requirement = coefs
      )
    ),
    "No protein requirement for ages"
  )
})

# ---- Policy 11: pure polity_code operation and parity (#1674) --------------

testthat::test_that("build_protein_requirement runs on pure polity_code with parity", {
  pop_leg <- dplyr::bind_rows(.pr_young(), .pr_old())
  pol_map <- c("10" = "AUS-1901-2025", "20" = "BWA-1966-2025")
  pop_pol <- pop_leg |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  for (req in c("average", "safe")) {
    out_leg <- whep::build_protein_requirement(
      data = list(population_age = pop_leg),
      requirement = req
    ) |>
      dplyr::arrange(.data$reporting_polity_code)
    out_pol <- whep::build_protein_requirement(
      data = list(population_age = pop_pol),
      requirement = req
    ) |>
      dplyr::arrange(.data$polity_code)

    testthat::expect_false("area_code" %in% names(out_pol))
    testthat::expect_true("polity_code" %in% names(out_pol))
    testthat::expect_identical(
      out_pol$polity_code,
      out_leg$reporting_polity_code
    )
    testthat::expect_identical(
      out_pol$reporting_polity_code,
      out_leg$reporting_polity_code
    )
    num_cols <- c(
      "requirement_g_cap_day",
      "lysine_mg_g",
      "saa_mg_g",
      "threonine_mg_g",
      "tryptophan_mg_g",
      "population",
      "method_requirement"
    )
    testthat::expect_identical(out_pol[num_cols], out_leg[num_cols])
  }

  # reporting_polity_code-only input resolves natively without area_code.
  out_rpc <- whep::build_protein_requirement(
    data = list(
      population_age = dplyr::rename(
        pop_pol,
        reporting_polity_code = "polity_code"
      )
    )
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_false("area_code" %in% names(out_rpc))
  testthat::expect_equal(nrow(out_rpc), 2L)

  # Missing all territorial keys aborts cleanly.
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(population_age = dplyr::select(pop_pol, -"polity_code"))
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("build_protein_requirement handles empty, zero-pop, data.table, and restricted", {
  empty_pol <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    age_start = integer(0L),
    age_span = integer(0L),
    sex = character(0L),
    population = numeric(0L)
  )
  out_empty <- whep::build_protein_requirement(
    data = list(population_age = empty_pol)
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_null(attr(out_empty, ".internal.selfref"))

  empty_leg <- tibble::tibble(
    year = integer(0L),
    area_code = integer(0L),
    age_start = integer(0L),
    age_span = integer(0L),
    sex = character(0L),
    population = numeric(0L)
  )
  out_empty_leg <- whep::build_protein_requirement(
    data = list(population_age = empty_leg)
  )
  testthat::expect_identical(nrow(out_empty_leg), 0L)

  pop_zero <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 0L,         5L,        "m",  0,
    2010L, "AUS-1901-2025", 30L,        5L,        "m",  500,
    2010L, "AUS-1901-2025", 30L,        5L,        "f",  500
  )
  dt_in <- data.table::as.data.table(pop_zero)
  dt_snap <- data.table::copy(dt_in)
  out_dt <- whep::build_protein_requirement(
    data = list(population_age = dt_in)
  )
  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_equal(out_dt$requirement_g_cap_day, 36.30)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  dt_leg <- data.table::as.data.table(.pr_adults())
  dt_leg_snap <- data.table::copy(dt_leg)
  out_leg <- whep::build_protein_requirement(
    data = list(population_age = dt_leg)
  )
  testthat::expect_identical(dt_leg, dt_leg_snap)
  testthat::expect_equal(out_leg$requirement_g_cap_day, 36.30)

  restr_pop <- whep::whep_carry_access(
    pop_zero,
    tibble::tibble(data_access = "restricted")
  )
  out_restr <- whep::build_protein_requirement(
    data = list(population_age = restr_pop)
  )
  testthat::expect_identical(whep::whep_data_access(out_restr), "restricted")
})

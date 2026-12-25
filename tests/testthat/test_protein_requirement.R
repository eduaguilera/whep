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

# ---- Offline mathematical invariants & edge cases ----------------------------

testthat::test_that("build_protein_requirement conserves population, total protein, total amino acids, and scaling", {
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 0L,         5L,        "m",  200,
    2010L, "AUS-1901-2025", 0L,         5L,        "f",  190,
    2010L, "AUS-1901-2025", 10L,        5L,        "m",  310,
    2010L, "AUS-1901-2025", 30L,        10L,       "f",  800,
    2010L, "BRA-1909-2025", 4L,         3L,        "m",  450,
    2010L, "BRA-1909-2025", 25L,        5L,        "f",  550,
    2011L, "AUS-1901-2025", 60L,        10L,       "m",  600
  )
  aa_cols <- c("lysine_mg_g", "saa_mg_g", "threonine_mg_g", "tryptophan_mg_g")

  for (req_mode in c("average", "safe")) {
    out <- whep::build_protein_requirement(
      data = list(population_age = pop),
      requirement = req_mode
    ) |>
      dplyr::arrange(.data$year, .data$polity_code)

    # Exact population conservation per (year, polity).
    pop_tot <- pop |>
      dplyr::summarise(
        pop_sum = sum(.data$population),
        .by = c("year", "polity_code")
      ) |>
      dplyr::arrange(.data$year, .data$polity_code)
    testthat::expect_equal(out$population, pop_tot$pop_sum, tolerance = 1e-12)

    # Exact conservation of total protein and total amino acids against
    # per-cohort single-row evaluations.
    cohort_res <- purrr::map_dfr(seq_len(nrow(pop)), function(i) {
      whep::build_protein_requirement(
        data = list(population_age = pop[i, , drop = FALSE]),
        requirement = req_mode
      )
    })
    agg_ref <- cohort_res |>
      dplyr::mutate(
        row_prot = .data$population * .data$requirement_g_cap_day
      ) |>
      dplyr::summarise(
        tot_pop = sum(.data$population),
        tot_prot = sum(.data$row_prot),
        tot_lys = sum(.data$row_prot * .data$lysine_mg_g),
        tot_saa = sum(.data$row_prot * .data$saa_mg_g),
        tot_thr = sum(.data$row_prot * .data$threonine_mg_g),
        tot_trp = sum(.data$row_prot * .data$tryptophan_mg_g),
        .by = c("year", "polity_code")
      ) |>
      dplyr::arrange(.data$year, .data$polity_code)

    testthat::expect_equal(
      out$population * out$requirement_g_cap_day,
      agg_ref$tot_prot,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      out$population * out$requirement_g_cap_day * out$lysine_mg_g,
      agg_ref$tot_lys,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      out$population * out$requirement_g_cap_day * out$saa_mg_g,
      agg_ref$tot_saa,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      out$population * out$requirement_g_cap_day * out$threonine_mg_g,
      agg_ref$tot_thr,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      out$population * out$requirement_g_cap_day * out$tryptophan_mg_g,
      agg_ref$tot_trp,
      tolerance = 1e-10
    )

    # Scaling invariance: scaling all populations by k scales population by k
    # and leaves requirement_g_cap_day and all 4 amino acid patterns invariant.
    k <- 12.5
    out_k <- whep::build_protein_requirement(
      data = list(
        population_age = dplyr::mutate(pop, population = .data$population * k)
      ),
      requirement = req_mode
    ) |>
      dplyr::arrange(.data$year, .data$polity_code)
    testthat::expect_equal(
      out_k$population,
      out$population * k,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      out_k$requirement_g_cap_day,
      out$requirement_g_cap_day,
      tolerance = 1e-12
    )
    for (col in aa_cols) {
      testthat::expect_equal(out_k[[col]], out[[col]], tolerance = 1e-12)
    }
  }

  # Duplicate cohort rows sum additively and permutation order is invariant.
  pop_dup <- dplyr::bind_rows(
    dplyr::mutate(pop, population = .data$population * 0.4),
    dplyr::mutate(pop, population = .data$population * 0.6)
  )
  base_avg <- whep::build_protein_requirement(
    data = list(population_age = pop)
  ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  dup_avg <- whep::build_protein_requirement(
    data = list(population_age = pop_dup)
  ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  rev_avg <- whep::build_protein_requirement(
    data = list(population_age = pop[rev(seq_len(nrow(pop))), ])
  ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  testthat::expect_equal(dup_avg, base_avg, tolerance = 1e-12)
  testthat::expect_equal(rev_avg, base_avg, tolerance = 1e-12)
})

testthat::test_that("TRS 935 age-1 averaging, uniform band splitting, age bounds, and all-AA monotonicity hold", {
  coefs <- whep::whep_coef_table("protein_requirement")
  pat <- whep::whep_coef_table("protein_scoring_pattern")

  # Age 1 averages TRS 935 sub-annual classes "1" and "1.5" for both sexes
  # and both requirement bases.
  for (sx in c("m", "f")) {
    pop1 <- tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      age_start = 1L,
      age_span = 1L,
      sex = sx,
      population = 100
    )
    rows_1 <- coefs |>
      dplyr::filter(.data$sex == sx, .data$age_class %in% c("1", "1.5"))
    out_avg <- whep::build_protein_requirement(
      data = list(population_age = pop1),
      requirement = "average"
    )
    out_safe <- whep::build_protein_requirement(
      data = list(population_age = pop1),
      requirement = "safe"
    )
    testthat::expect_equal(
      out_avg$requirement_g_cap_day,
      mean(rows_1$avg_req_g_day),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      out_safe$requirement_g_cap_day,
      mean(rows_1$safe_req_g_day),
      tolerance = 1e-12
    )
  }

  # Uniform age-band splitting: a 5-year band matches five equal 1-year bands
  # on requirement_g_cap_day, and on all 4 AAs when within a uniform-req class.
  band_0_4 <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    age_start = 0L,
    age_span = 5L,
    sex = "m",
    population = 500
  )
  singles_0_4 <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    age_start = 0L:4L,
    age_span = 1L,
    sex = "m",
    population = 100
  )
  out_b <- whep::build_protein_requirement(
    data = list(population_age = band_0_4)
  )
  out_s <- whep::build_protein_requirement(
    data = list(population_age = singles_0_4)
  )
  testthat::expect_equal(
    out_b$requirement_g_cap_day,
    out_s$requirement_g_cap_day,
    tolerance = 1e-12
  )

  band_adult <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    age_start = 30L,
    age_span = 5L,
    sex = "f",
    population = 500
  )
  singles_adult <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    age_start = 30L:34L,
    age_span = 1L,
    sex = "f",
    population = 100
  )
  testthat::expect_equal(
    whep::build_protein_requirement(data = list(population_age = band_adult)),
    whep::build_protein_requirement(
      data = list(population_age = singles_adult)
    ),
    tolerance = 1e-12
  )

  # Boundary ages 0 and 120 succeed; ages -1 and 121 abort with singular label.
  pop_bounds <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 0L,         1L,        "m",  100,
    2010L, "BRA-1909-2025", 120L,       1L,        "f",  100
  )
  res_b <- whep::build_protein_requirement(
    data = list(population_age = pop_bounds)
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(
    res_b$requirement_g_cap_day[[1L]],
    8.72,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    res_b$requirement_g_cap_day[[2L]],
    36.30,
    tolerance = 1e-6
  )

  for (bad_age in c(-1L, 121L)) {
    testthat::expect_error(
      whep::build_protein_requirement(
        data = list(
          population_age = tibble::tibble(
            year = 2010L,
            polity_code = "AUS-1901-2025",
            age_start = bad_age,
            age_span = 1L,
            sex = "m",
            population = 100
          )
        )
      ),
      "No protein requirement for age "
    )
  }

  # All four amino acid scoring columns are strictly higher in young vs old
  # populations and bounded by the TRS 935 Table 50 envelope.
  young <- whep::build_protein_requirement(
    data = list(population_age = .pr_young())
  )
  old <- whep::build_protein_requirement(
    data = list(population_age = .pr_old())
  )
  for (col in c(
    "lysine_mg_g",
    "saa_mg_g",
    "threonine_mg_g",
    "tryptophan_mg_g"
  )) {
    testthat::expect_gt(young[[col]], old[[col]])
    testthat::expect_lte(young[[col]], max(pat[[col]]))
    testthat::expect_gte(old[[col]], min(pat[[col]]))
  }
})

testthat::test_that("build_protein_requirement handles NA pop, age_span clamping, legacy unmapped, errors, and access", {
  # NA population propagates NA only for the affected polity-year.
  pop_na <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 30L,        5L,        "m",  NA_real_,
    2010L, "AUS-1901-2025", 30L,        5L,        "f",  500,
    2010L, "BRA-1909-2025", 30L,        5L,        "m",  500
  )
  out_na <- whep::build_protein_requirement(
    data = list(population_age = pop_na)
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_true(is.na(out_na$requirement_g_cap_day[[1L]]))
  testthat::expect_true(is.na(out_na$lysine_mg_g[[1L]]))
  testthat::expect_true(is.na(out_na$population[[1L]]))
  testthat::expect_equal(out_na$requirement_g_cap_day[[2L]], 36.30)
  testthat::expect_equal(out_na$population[[2L]], 500)

  # age_span = 0 clamps to single year (age_span = 1).
  pop_sp0 <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    age_start = 4L,
    age_span = 0L,
    sex = "m",
    population = 100
  )
  pop_sp1 <- dplyr::mutate(pop_sp0, age_span = 1L)
  testthat::expect_identical(
    whep::build_protein_requirement(data = list(population_age = pop_sp0)),
    whep::build_protein_requirement(data = list(population_age = pop_sp1))
  )

  # Unmapped legacy area_code resolves cleanly through fallback.
  pop_unmap <- tibble::tibble(
    year = 2010L,
    area_code = 999999L,
    age_start = 30L,
    age_span = 5L,
    sex = "m",
    population = 500
  )
  out_unmap <- whep::build_protein_requirement(
    data = list(population_age = pop_unmap)
  )
  testthat::expect_identical(out_unmap$area_code, 999999L)
  testthat::expect_true(is.na(out_unmap$reporting_polity_code))
  testthat::expect_equal(out_unmap$requirement_g_cap_day, 36.30)

  # Validation aborts: missing population_age, missing columns, NA sex.
  testthat::expect_error(
    whep::build_protein_requirement(data = list()),
    "population_age"
  )
  for (col in c("year", "age_start", "age_span", "sex", "population")) {
    testthat::expect_error(
      whep::build_protein_requirement(
        data = list(
          population_age = dplyr::select(.pr_adults(), -dplyr::all_of(col))
        )
      ),
      col
    )
  }
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = dplyr::mutate(.pr_adults(), sex = NA_character_)
      )
    ),
    "sex"
  )

  # data.table coefs and pattern inputs match tibble outputs without mutation.
  pop_pol <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 30L,        5L,        "m",  500,
    2010L, "AUS-1901-2025", 30L,        5L,        "f",  500
  )
  c_dt <- data.table::as.data.table(whep::whep_coef_table(
    "protein_requirement"
  ))
  p_dt <- data.table::as.data.table(whep::whep_coef_table(
    "protein_scoring_pattern"
  ))
  c_snap <- data.table::copy(c_dt)
  p_snap <- data.table::copy(p_dt)
  out_dt <- whep::build_protein_requirement(
    data = list(
      population_age = pop_pol,
      protein_requirement = c_dt,
      protein_scoring_pattern = p_dt
    )
  )
  testthat::expect_identical(c_dt, c_snap)
  testthat::expect_identical(p_dt, p_snap)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt$requirement_g_cap_day, 36.30)

  # Restricted provenance propagates from coefs, pattern, 0-row, and legacy pop.
  tag <- tibble::tibble(data_access = "restricted")
  r_coefs <- whep::whep_carry_access(
    whep::whep_coef_table("protein_requirement"),
    tag
  )
  r_pat <- whep::whep_carry_access(
    whep::whep_coef_table("protein_scoring_pattern"),
    tag
  )
  for (d_in in list(
    list(population_age = pop_pol, protein_requirement = r_coefs),
    list(population_age = pop_pol, protein_scoring_pattern = r_pat),
    list(population_age = whep::whep_carry_access(pop_pol[0L, ], tag)),
    list(population_age = whep::whep_carry_access(.pr_adults(), tag))
  )) {
    out_r <- whep::build_protein_requirement(data = d_in)
    testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
    testthat::expect_null(attr(out_r, ".internal.selfref"))
  }

  # Every required scoring-pattern column is validated.
  pat_pkg <- whep::whep_coef_table("protein_scoring_pattern")
  pat_req <- c(
    "year_from",
    "year_to",
    "lysine_mg_g",
    "saa_mg_g",
    "threonine_mg_g",
    "tryptophan_mg_g"
  )
  for (col in pat_req) {
    testthat::expect_error(
      whep::build_protein_requirement(
        data = list(
          population_age = pop_pol,
          protein_scoring_pattern = dplyr::select(pat_pkg, -dplyr::all_of(col))
        )
      ),
      col
    )
  }

  # Full domain invariant across every single year of age 0..120 and both sexes:
  # average < safe, finite positive requirements and scoring patterns everywhere.
  grid_ages <- tidyr::expand_grid(age_start = 0L:120L, sex = c("m", "f")) |>
    dplyr::mutate(
      year = seq_len(dplyr::n()) + 2000L,
      polity_code = "AUS-1901-2025",
      age_span = 1L,
      population = 100
    )
  all_avg <- whep::build_protein_requirement(
    data = list(population_age = grid_ages),
    requirement = "average"
  ) |>
    dplyr::arrange(.data$year)
  all_safe <- whep::build_protein_requirement(
    data = list(population_age = grid_ages),
    requirement = "safe"
  ) |>
    dplyr::arrange(.data$year)
  testthat::expect_identical(nrow(all_avg), 242L)
  testthat::expect_true(all(is.finite(all_avg$requirement_g_cap_day)))
  testthat::expect_true(all(all_avg$requirement_g_cap_day > 0))
  testthat::expect_true(
    all(all_avg$requirement_g_cap_day < all_safe$requirement_g_cap_day)
  )
  for (col in c(
    "lysine_mg_g",
    "saa_mg_g",
    "threonine_mg_g",
    "tryptophan_mg_g"
  )) {
    testthat::expect_true(all(is.finite(all_avg[[col]]) & all_avg[[col]] > 0))
    testthat::expect_equal(all_avg[[col]], all_safe[[col]], tolerance = 1e-12)
  }
})

# Regression tests for bugs 16-20 cataloged in #2158 --------------------------

testthat::test_that("build_protein_requirement validates protein_requirement columns and 0-row coefs", {
  pop_pol <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 30L,        5L,        "m",  500
  )
  coefs_pkg <- whep::whep_coef_table("protein_requirement")

  for (col in c("year_from", "year_to", "sex", "avg_req_g_day")) {
    testthat::expect_error(
      whep::build_protein_requirement(
        data = list(
          population_age = pop_pol,
          protein_requirement = dplyr::select(coefs_pkg, -dplyr::all_of(col))
        ),
        requirement = "average"
      ),
      col
    )
  }
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = pop_pol,
        protein_requirement = dplyr::select(coefs_pkg, -"safe_req_g_day")
      ),
      requirement = "safe"
    ),
    "safe_req_g_day"
  )

  # 0-row protein_requirement alongside 0-row population_age succeeds cleanly.
  pop0 <- pop_pol[0L, ]
  coefs0 <- coefs_pkg[0L, ]
  out0 <- testthat::expect_no_warning(
    whep::build_protein_requirement(
      data = list(population_age = pop0, protein_requirement = coefs0)
    )
  )
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_null(attr(out0, ".internal.selfref"))

  # 0-row protein_requirement with non-empty population aborts naming ages.
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(population_age = pop_pol, protein_requirement = coefs0)
    ),
    "No protein requirement for ages"
  )
})

testthat::test_that("build_protein_requirement handles 0-row protein_scoring_pattern cleanly", {
  pop0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    age_start = integer(),
    age_span = integer(),
    sex = character(),
    population = numeric()
  )
  pat0 <- whep::whep_coef_table("protein_scoring_pattern")[0L, ]
  out0 <- testthat::expect_no_warning(
    whep::build_protein_requirement(
      data = list(population_age = pop0, protein_scoring_pattern = pat0)
    )
  )
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_null(attr(out0, ".internal.selfref"))
})

testthat::test_that("build_protein_requirement rejects non-finite age_start or age_span cleanly", {
  for (bad_v in c(NA_real_, NaN, Inf, -Inf)) {
    pop_as <- tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      age_start = bad_v,
      age_span = 5L,
      sex = "m",
      population = 500
    )
    testthat::expect_error(
      whep::build_protein_requirement(data = list(population_age = pop_as)),
      class = "whep_pr_invalid_age"
    )

    pop_sp <- tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      age_start = 30L,
      age_span = bad_v,
      sex = "m",
      population = 500
    )
    testthat::expect_error(
      whep::build_protein_requirement(data = list(population_age = pop_sp)),
      class = "whep_pr_invalid_age"
    )
  }
})

testthat::test_that("build_protein_requirement aborts when protein_scoring_pattern omits ages", {
  pop_multi <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    age_start = 30L,
    age_span = 5L,
    sex = "m",
    population = 500
  )
  pop_single <- dplyr::mutate(pop_multi, age_span = 1L)
  pat_short <- dplyr::filter(
    whep::whep_coef_table("protein_scoring_pattern"),
    .data$year_to < 19L
  )

  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = pop_multi,
        protein_scoring_pattern = pat_short
      )
    ),
    class = "whep_pr_uncovered_pattern_age"
  )
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = pop_single,
        protein_scoring_pattern = pat_short
      )
    ),
    class = "whep_pr_uncovered_pattern_age"
  )

  # 0-row scoring pattern with non-empty population also aborts cleanly.
  pat0 <- pat_short[0L, ]
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = pop_multi,
        protein_scoring_pattern = pat0
      )
    ),
    class = "whep_pr_uncovered_pattern_age"
  )

  # NA in a single amino acid column aborts cleanly too.
  pat_na_aa <- whep::whep_coef_table("protein_scoring_pattern") |>
    dplyr::mutate(
      lysine_mg_g = dplyr::if_else(
        .data$year_to >= 19L,
        NA_real_,
        .data$lysine_mg_g
      )
    )
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = pop_single,
        protein_scoring_pattern = pat_na_aa
      )
    ),
    class = "whep_pr_uncovered_pattern_age"
  )
})

testthat::test_that("build_protein_requirement emits NA_real_ on zero population and rejects negative or infinite population", {
  pop_zero_all <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 30L,        5L,        "m",  0,
    2010L, "AUS-1901-2025", 30L,        5L,        "f",  0,
    2010L, "BRA-1909-2025", 30L,        5L,        "m",  500
  )
  out0 <- whep::build_protein_requirement(
    data = list(population_age = pop_zero_all)
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(out0$population, c(0, 500))
  testthat::expect_true(
    is.na(out0$requirement_g_cap_day[[1L]]) &&
      !is.nan(out0$requirement_g_cap_day[[1L]])
  )
  for (col in c(
    "lysine_mg_g",
    "saa_mg_g",
    "threonine_mg_g",
    "tryptophan_mg_g"
  )) {
    testthat::expect_true(
      is.na(out0[[col]][[1L]]) && !is.nan(out0[[col]][[1L]])
    )
  }
  testthat::expect_equal(out0$requirement_g_cap_day[[2L]], 36.30)

  pop_cancel <- tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "AUS-1901-2025", 30L,        5L,        "m",  500,
    2010L, "AUS-1901-2025", 4L,         3L,        "m",  -500
  )
  testthat::expect_error(
    whep::build_protein_requirement(data = list(population_age = pop_cancel)),
    class = "whep_pr_invalid_population"
  )

  for (bad_p in c(-10, Inf, -Inf)) {
    pop_bad <- tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      age_start = 30L,
      age_span = 5L,
      sex = "m",
      population = bad_p
    )
    testthat::expect_error(
      whep::build_protein_requirement(data = list(population_age = pop_bad)),
      class = "whep_pr_invalid_population"
    )
  }
})

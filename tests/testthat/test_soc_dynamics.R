# Tests for the soil-organic-carbon dynamics selector (Module B, Task B5):
# calculate_soc_dynamics. Checks the default model, dispatch to a named model,
# the uniform long output schema shared by all five models, the method_soc
# stamp, invalid-model validation, and that the native climate modifier is
# applied only when the model's climate drivers are present.

test_that("the default model is hsoc and is stamped on every row", {
  out <- whep::calculate_soc_dynamics(
    data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 5)
  )
  testthat::expect_true(all(out$method_soc == "hsoc"))
  testthat::expect_setequal(unique(out$pool), c("fresh", "humus", "iom"))
})

test_that("model = icbm dispatches and returns soc_total", {
  out <- whep::calculate_soc_dynamics(
    model = "icbm",
    data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 5)
  )
  testthat::expect_true(rlang::has_name(out, "soc_total"))
  testthat::expect_true(all(out$method_soc == "icbm"))
  # Two ICBM pools (young, old) over six years, long.
  testthat::expect_equal(nrow(out), 12L)
})

test_that("all five models return exactly the same columns", {
  # Regression test for #350: hsoc (the default) returned long rows with no
  # soc_total while rothc/icbm/amg/century returned wide per-model pool
  # columns, so every caller had to branch on the model. The selector now
  # reshapes whichever model ran to one long schema.
  testthat::skip_if_not_installed("deSolve")
  models <- c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")
  runs <- purrr::map(
    models,
    \(m) {
      whep::calculate_soc_dynamics(
        model = m,
        data = list(
          initial_soc_mgc_ha = 50,
          c_input_mgc_ha_yr = 2,
          years = 5,
          clay_pct = 20,
          # Structural test: it is about the schema, not the climate. "lpjml"
          # now refuses to run without its drivers, and saying `1` explicitly
          # is how a caller declares it meant neutral (whep#1006).
          climate_modifier = 1
        )
      )
    }
  ) |>
    purrr::set_names(models)
  schema <- c("year", "pool", "stock_mgc_ha", "soc_total", "method_soc")
  purrr::walk(runs, \(out) testthat::expect_named(out, schema))
  # Being long in the pool dimension, the five runs stack into one tidy frame
  # instead of a ragged one with mutually exclusive pool columns.
  stacked <- dplyr::bind_rows(runs)
  testthat::expect_named(stacked, schema)
  testthat::expect_setequal(unique(stacked$method_soc), models)
  testthat::expect_equal(nrow(stacked), sum(purrr::map_int(runs, nrow)))
})

test_that("soc_total is the year's pool sum for every model", {
  testthat::skip_if_not_installed("deSolve")
  models <- c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")
  purrr::walk(models, \(m) {
    out <- whep::calculate_soc_dynamics(
      model = m,
      data = list(
        initial_soc_mgc_ha = 50,
        c_input_mgc_ha_yr = 2,
        years = 5,
        clay_pct = 20,
        climate_modifier = 1
      )
    )
    per_year <- out |>
      dplyr::summarise(
        pool_sum = sum(stock_mgc_ha),
        n_totals = dplyr::n_distinct(soc_total),
        reported = dplyr::first(soc_total),
        .by = year
      )
    # One total per year, repeated on each pool row, equal to the pool sum, so
    # a total-only caller needs distinct(year, soc_total) and no pivot.
    testthat::expect_true(all(per_year$n_totals == 1L))
    testthat::expect_equal(per_year$pool_sum, per_year$reported)
  })
})

test_that("an invalid model aborts mentioning the model argument", {
  testthat::expect_error(
    whep::calculate_soc_dynamics(
      model = "bogus",
      data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 5)
    ),
    regexp = "model",
    class = "rlang_error"
  )
})

test_that("climate drivers in data change the trajectory; absence runs at 1", {
  # ICBM drivers: temp_c, theta, t_field, t_wilt, porosity. Supplying them
  # builds a native climate modifier != 1, which moves the old-pool stock away
  # from the modifier-1 run.
  base_data <- list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 20)
  plain <- whep::calculate_soc_dynamics(model = "icbm", data = base_data)
  with_climate <- whep::calculate_soc_dynamics(
    model = "icbm",
    data = c(
      base_data,
      list(
        temp_c = c(5, 15, 25),
        theta = c(0.20, 0.25, 0.30),
        t_field = 0.30,
        t_wilt = 0.10,
        porosity = 0.45
      )
    )
  )
  modifier <- whep::soc_rate_modifier_icbm(
    temp_c = c(5, 15, 25),
    theta = c(0.20, 0.25, 0.30),
    t_field = 0.30,
    t_wilt = 0.10,
    porosity = 0.45
  )
  testthat::expect_gt(abs(modifier - 1), 1e-6)
  testthat::expect_false(
    isTRUE(all.equal(
      utils::tail(plain$soc_total, 1),
      utils::tail(with_climate$soc_total, 1)
    ))
  )
})

test_that("the example fixture returns a tibble stamped icbm", {
  out <- whep::calculate_soc_dynamics(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_true(all(out$method_soc == "icbm"))
  # The fixture carries the same uniform schema as a real run.
  testthat::expect_named(
    out,
    c("year", "pool", "stock_mgc_ha", "soc_total", "method_soc")
  )
})

test_that("model = rothc dispatches with a non-neutral native modifier", {
  base_data <- list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 5)
  out <- whep::calculate_soc_dynamics(
    model = "rothc",
    data = c(
      base_data,
      list(
        temp_c = c(5, 15, 25),
        water_minus_pet_mm = c(-30, 10, 40),
        clay_pct = 20,
        soil_cover = 0.5
      )
    )
  )
  modifier <- whep::soc_rate_modifier_rothc(
    temp_c = c(5, 15, 25),
    water_minus_pet_mm = c(-30, 10, 40),
    clay_pct = 20,
    soil_cover = 0.5
  )
  testthat::expect_gt(abs(modifier - 1), 1e-6)
  testthat::expect_true(all(out$method_soc == "rothc"))
  testthat::expect_true(all(is.finite(out$soc_total)))
})

test_that("model = amg dispatches with a non-neutral native modifier", {
  base_data <- list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 5)
  out <- whep::calculate_soc_dynamics(
    model = "amg",
    data = c(
      base_data,
      list(temp_c = c(8, 15, 22), water_balance_mm = c(-100, 0, 200))
    )
  )
  modifier <- whep::soc_rate_modifier_amg(
    temp_c = c(8, 15, 22),
    water_balance_mm = c(-100, 0, 200)
  )
  testthat::expect_gt(abs(modifier - 1), 1e-6)
  testthat::expect_true(all(out$method_soc == "amg"))
  testthat::expect_true(all(is.finite(out$soc_total)))
})

test_that("model = century dispatches with a non-neutral native modifier", {
  base_data <- list(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 5,
    clay_pct = 20
  )
  out <- whep::calculate_soc_dynamics(
    model = "century",
    data = c(
      base_data,
      list(
        temp_c = c(15, 25, 35),
        precip_mm = c(40, 60, 80),
        pet_mm = c(50, 70, 90)
      )
    )
  )
  modifier <- whep::soc_rate_modifier_century(
    temp_c = c(15, 25, 35),
    precip_mm = c(40, 60, 80),
    pet_mm = c(50, 70, 90)
  )
  testthat::expect_gt(abs(modifier - 1), 1e-6)
  testthat::expect_true(all(out$method_soc == "century"))
  testthat::expect_true(all(is.finite(out$soc_total)))
})

test_that("an already-supplied climate_modifier is honoured when raw drivers are absent", {
  # Regression test: a caller (e.g. the carbon-balance equilibrium spin-up)
  # may compute the model-native modifier itself from real climate data and
  # pass only the resulting scalar, with none of the raw driver columns
  # (temp_c, water_minus_pet_mm, ...) present. calculate_soc_dynamics() must
  # honour that value rather than silently forcing it back to a neutral 1.
  base_data <- list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 20)
  neutral <- whep::calculate_soc_dynamics(
    model = "icbm",
    data = base_data
  )
  supplied <- whep::calculate_soc_dynamics(
    model = "icbm",
    data = c(base_data, list(climate_modifier = 0.5))
  )
  testthat::expect_false(
    isTRUE(all.equal(
      utils::tail(neutral$soc_total, 1),
      utils::tail(supplied$soc_total, 1)
    ))
  )
  # A halved modifier halves the decay+input rate; the analytic ICBM old-pool
  # steady state h*i/k_O scales linearly with the modifier's effect on k_O.
  no_mod <- whep:::.soc_dispatch("icbm", base_data, climate_modifier = 1)
  half_mod <- whep:::.soc_dispatch("icbm", base_data, climate_modifier = 0.5)
  testthat::expect_equal(
    utils::tail(supplied$soc_total, 1),
    utils::tail(half_mod$soc_total, 1),
    tolerance = 1e-9
  )
  testthat::expect_equal(
    utils::tail(neutral$soc_total, 1),
    utils::tail(no_mod$soc_total, 1),
    tolerance = 1e-9
  )
})

testthat::test_that("model = 'lpjml' refuses to run at a neutral modifier", {
  # whep#1006: LPJmL's decomposition IS its temperature and moisture response,
  # so a missing driver resolving to 1 does not give a coarser answer, it
  # deletes the climate response, silently, on every production path.
  base <- list(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 3,
    clay_pct = 20
  )
  testthat::expect_error(
    whep::calculate_soc_dynamics(model = "lpjml", data = base),
    "neutral climate modifier"
  )
  # It names what is still missing when only one driver is supplied.
  testthat::expect_error(
    whep::calculate_soc_dynamics(
      model = "lpjml",
      data = c(base, list(theta = 0.4))
    ),
    "temp_soil_c"
  )
})

testthat::test_that("an explicit climate_modifier is still honoured for lpjml", {
  # Supplying one says you meant it, so the refusal must not fire.
  out <- whep::calculate_soc_dynamics(
    model = "lpjml",
    data = list(
      initial_soc_mgc_ha = 50,
      c_input_mgc_ha_yr = 2,
      years = 3,
      clay_pct = 20,
      climate_modifier = 0.5
    )
  )
  testthat::expect_s3_class(out, "data.frame")
  testthat::expect_equal(unique(out$soc_total[out$year == 0]), 50)
})

testthat::test_that("the other models keep the permissive neutral default", {
  # The refusal is deliberately lpjml-only: for the others the modifier is a
  # refinement on a rate that stands without it, so a missing driver must
  # still give an answer.
  for (m in c("hsoc", "rothc", "icbm", "amg")) {
    out <- whep::calculate_soc_dynamics(
      model = m,
      data = list(
        initial_soc_mgc_ha = 50,
        c_input_mgc_ha_yr = 2,
        years = 3,
        clay_pct = 20
      )
    )
    testthat::expect_equal(
      unique(out$soc_total[out$year == 0]),
      50,
      label = m
    )
  }
})

# whep#1034: a climate that arrives in part is not "no climate". A dropped or
# renamed driver used to take the whole modifier with it, and the run came back
# identical to one nobody gave a climate at all -- a legitimate-looking,
# finite, non-negative trajectory.
.socd_base <- function() {
  list(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 10,
    clay_pct = 20
  )
}

.socd_partial_rothc <- function() {
  # temp_c and soil_cover arrived; water_minus_pet_mm did not.
  c(.socd_base(), list(temp_c = c(5, 15, 25), soil_cover = 0))
}

.socd_unguarded <- function(model, data) {
  testthat::with_mocked_bindings(
    whep::calculate_soc_dynamics(model = model, data = data),
    .soc_refuse_partial_drivers = function(model, drivers, data) NULL
  )
}

testthat::test_that("a partly supplied climate is refused, not run neutral", {
  neutral <- whep::calculate_soc_dynamics(model = "hsoc", data = .socd_base())
  unguarded <- .socd_unguarded("hsoc", .socd_partial_rothc())
  expect_supplied_guard(
    identity = isTRUE(all.equal(unguarded, neutral)),
    guard = whep::calculate_soc_dynamics(
      model = "hsoc",
      data = .socd_partial_rothc()
    )
  )
  err <- testthat::expect_error(
    whep::calculate_soc_dynamics(model = "rothc", data = .socd_partial_rothc()),
    class = "whep_absent_input"
  )
  testthat::expect_equal(err$absent, "water_minus_pet_mm")
})

testthat::test_that("a partial ICBM climate names every missing driver", {
  partial <- c(.socd_base(), list(temp_c = c(5, 15, 25), theta = 0.25))
  err <- testthat::expect_error(
    whep::calculate_soc_dynamics(model = "icbm", data = partial),
    class = "whep_absent_input"
  )
  testthat::expect_setequal(err$absent, c("t_field", "t_wilt", "porosity"))
})

testthat::test_that("soil covariates alone are not a partial climate", {
  # clay_pct is a texture argument of every model and the ICBM references are
  # soil constants: supplying them says nothing about a climate.
  soil_only <- c(
    .socd_base(),
    list(soil_cover = 0.5, t_field = 0.3, t_wilt = 0.1, porosity = 0.45)
  )
  for (m in c("hsoc", "rothc", "icbm")) {
    testthat::expect_no_error(
      whep::calculate_soc_dynamics(model = m, data = soil_only)
    )
  }
})

testthat::test_that("an explicit modifier is honoured over a partial climate", {
  out <- whep::calculate_soc_dynamics(
    model = "rothc",
    data = c(.socd_partial_rothc(), list(climate_modifier = 0.5))
  )
  honoured <- whep::calculate_soc_dynamics(
    model = "rothc",
    data = c(.socd_base(), list(climate_modifier = 0.5))
  )
  testthat::expect_equal(out, honoured)
})

testthat::test_that(".soc_pools_long handles empty, zero-year and restricted input", {
  zero_yr <- whep::calculate_soc_dynamics(
    model = "hsoc",
    data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 0L)
  )
  testthat::expect_equal(nrow(zero_yr), 3L)
  testthat::expect_true(all(zero_yr$year == 0L))
  testthat::expect_null(attr(zero_yr, ".internal.selfref"))

  empty_traj <- tibble::tibble(
    year = integer(0L),
    y = numeric(0L),
    o = numeric(0L),
    soc_total = numeric(0L)
  )
  empty_long <- whep:::.soc_pools_long(empty_traj, method_soc = "icbm")
  testthat::expect_equal(nrow(empty_long), 0L)
  testthat::expect_named(
    empty_long,
    c("year", "pool", "stock_mgc_ha", "soc_total", "method_soc")
  )

  res_traj <- whep::whep_carry_access(
    tibble::tibble(
      year = c(0L, 1L),
      y = c(10, 11),
      o = c(40, 40),
      soc_total = c(50, 51),
      data_access = "restricted"
    )
  )
  res_traj <- dplyr::select(res_traj, -"data_access")
  res_long <- whep:::.soc_pools_long(res_traj, method_soc = "icbm")
  testthat::expect_identical(whep::whep_data_access(res_long), "restricted")
  testthat::expect_s3_class(res_long, "whep_restricted_tbl")
})

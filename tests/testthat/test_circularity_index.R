# .calculate_finn --------------------------------------------------------------

test_that(".calculate_finn returns 0 when nothing cycles", {
  comps <- c("A", "B")
  flow_matrix <- matrix(0, 2, 2, dimnames = list(comps, comps))
  z <- stats::setNames(c(10, 5), comps)

  expect_equal(.calculate_finn(flow_matrix, z), 0)
})

test_that(".calculate_finn matches the analytic Finn index for a two-node cycle", {
  # A receives 10 from outside and 10 back from B; A sends 20 to B; B exports
  # the other 10. Every compartment balances.
  #
  # T_A = 10 + 10 = 20, T_B = 0 + 20 = 20.
  # G[i, j] = f_ij / T_j, so G = [[0, 1], [10/20, 0]].
  # diag((I - G)^-1) = 1 / (1 - 10/20) = 2 for both compartments, hence
  # FCI = sum(T * (1 - 1/2)) / sum(T) = 0.5.
  comps <- c("A", "B")
  # Rows are the source, columns the destination: A -> B is 20, B -> A is 10.
  flow_matrix <- matrix(
    c(
      0,
      20,
      10,
      0
    ),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(comps, comps)
  )
  z <- stats::setNames(c(10, 0), comps)

  expect_equal(.calculate_finn(flow_matrix, z), 0.5)
})

test_that(".calculate_finn matches the analytic index for a single self-loop", {
  # One compartment with external input 10 and a self-loop of s: the index is
  # s / (10 + s), so s = 30 gives 0.75.
  flow_matrix <- matrix(30, 1, 1, dimnames = list("A", "A"))
  z <- stats::setNames(10, "A")

  expect_equal(.calculate_finn(flow_matrix, z), 30 / 40)
})

test_that(".calculate_finn returns NA when a compartment has no throughflow", {
  comps <- c("A", "B")
  flow_matrix <- matrix(0, 2, 2, dimnames = list(comps, comps))
  z <- stats::setNames(c(10, 0), comps)

  expect_true(is.na(.calculate_finn(flow_matrix, z)))
})

test_that(".calculate_finn grows with the amount recycled", {
  comps <- c("A", "B")
  # A -> B fixed at 20; B -> A is the recycled flow. Analytically the index is
  # recycled / (20 + recycled).
  build <- function(recycled) {
    matrix(
      c(0, 20, recycled, 0),
      nrow = 2,
      byrow = TRUE,
      dimnames = list(comps, comps)
    )
  }
  z <- stats::setNames(c(20, 0), comps)

  low <- .calculate_finn(build(2), z)
  high <- .calculate_finn(build(15), z)

  expect_equal(low, 2 / 22)
  expect_equal(high, 15 / 35)
  expect_lt(low, high)
})


# .finn_flow_matrix ------------------------------------------------------------

test_that(".finn_flow_matrix places flows at [from, to] and aggregates", {
  comps <- c("Cropland", "Livestock")
  internal <- tibble::tribble(
    ~from_comp, ~to_comp, ~mg_n,
    "Cropland", "Livestock", 30,
    "Cropland", "Livestock", 20,
    "Livestock", "Cropland", 5
  )

  out <- .finn_flow_matrix(internal, comps)

  expect_equal(out["Cropland", "Livestock"], 50)
  expect_equal(out["Livestock", "Cropland"], 5)
  expect_equal(out["Cropland", "Cropland"], 0)
  expect_equal(dim(out), c(2L, 2L))
})

test_that(".finn_flow_matrix returns a zero matrix for no internal flows", {
  comps <- c("Cropland", "Livestock")
  empty <- tibble::tibble(
    from_comp = character(),
    to_comp = character(),
    mg_n = numeric()
  )

  out <- .finn_flow_matrix(empty, comps)

  expect_true(all(out == 0))
  expect_equal(dimnames(out), list(comps, comps))
})


# .finn_input_vector -----------------------------------------------------------

test_that(".finn_input_vector sums external inputs per compartment", {
  comps <- c("Cropland", "Livestock")
  ext <- tibble::tribble(
    ~to_comp, ~mg_n,
    "Cropland", 100,
    "Cropland", 40,
    "Livestock", 7
  )

  out <- .finn_input_vector(ext, comps)

  expect_equal(out[["Cropland"]], 140)
  expect_equal(out[["Livestock"]], 7)
})

test_that(".finn_input_vector returns zeros when there are no external inputs", {
  comps <- c("Cropland", "Livestock")
  empty <- tibble::tibble(to_comp = character(), mg_n = numeric())

  expect_equal(unname(.finn_input_vector(empty, comps)), c(0, 0))
})


# .finn_mapping ----------------------------------------------------------------

test_that(".finn_mapping keeps compartments and external inputs disjoint", {
  mapping <- .finn_mapping()

  expect_length(intersect(mapping$compartments, mapping$external_inputs), 0)
  # Every mapped destiny must resolve to a declared compartment, or the flow
  # would be silently dropped from the network.
  expect_true(all(mapping$destiny_to_comp$to_comp %in% mapping$compartments))
})


# .finn_for_group --------------------------------------------------------------

test_that(".finn_for_group builds the network and returns one row per group", {
  flows <- tibble::tribble(
    ~origin, ~destiny, ~mg_n,
    "Synthetic", "Cropland", 100,
    "Cropland", "livestock_rum", 40,
    "Livestock", "Cropland", 10,
    "Cropland", "population_food", 20,
    "Deposition", "semi_natural_agroecosystems", 5,
    "semi_natural_agroecosystems", "livestock_rum", 5,
    "People", "Cropland", 2
  )

  out <- .finn_for_group(
    flows,
    tibble::tibble(year = 2000, province_name = "A"),
    .finn_mapping()
  )

  expect_equal(nrow(out), 1)
  expect_equal(out$year, 2000)
  expect_equal(out$province_name, "A")
  expect_gt(out$finn_index, 0)
  expect_lt(out$finn_index, 1)
})

test_that(".finn_for_group measures throughflow as inflow, not outflow", {
  # Cropland takes 100 from outside and 10 back from Livestock, sends 40 to
  # Livestock and 20 to People. Its inflow is 110 but its within-network
  # outflow is only 60, because food and exports leave the four compartments.
  # Building the flow matrix transposed makes colSums() read 60 instead of 110
  # and inflates the index, so pin the analytic inflow-based value here.
  #
  # T_Cropland = 100 + 10 = 110, T_Livestock = 40, T_People = 20.
  # G[i, j] = f_ij / T_j gives a single cycle Cropland -> Livestock -> Cropland
  # with product (40/40) * (10/110) = 1/11, so diag((I - G)^-1) is 11/10 for
  # both cycling compartments and 1 for People.
  # Semi-natural takes 5 from deposition and neither feeds nor is fed by the
  # others, so it only adds to total throughput.
  # FCI = (110 + 40) * (1 - 10/11) / (110 + 5 + 40 + 20).
  flows <- tibble::tribble(
    ~origin, ~destiny, ~mg_n,
    "Synthetic", "Cropland", 100,
    "Cropland", "livestock_rum", 40,
    "Livestock", "Cropland", 10,
    "Cropland", "population_food", 20,
    "Deposition", "semi_natural_agroecosystems", 5
  )

  out <- .finn_for_group(
    flows,
    tibble::tibble(year = 2000, province_name = "A"),
    .finn_mapping()
  )

  expect_equal(out$finn_index, (110 + 40) * (1 - 10 / 11) / 175)
})

test_that(".finn_for_group returns NA if any compartment has no inflow", {
  # All four compartments must receive something, or the whole province-year
  # drops out of the series. Here nothing reaches semi-natural.
  flows <- tibble::tribble(
    ~origin, ~destiny, ~mg_n,
    "Synthetic", "Cropland", 100,
    "Cropland", "livestock_rum", 40,
    "Livestock", "Cropland", 10,
    "Cropland", "population_food", 20
  )

  out <- .finn_for_group(
    flows,
    tibble::tibble(year = 2000, province_name = "A"),
    .finn_mapping()
  )

  expect_true(is.na(out$finn_index))
})

test_that(".finn_for_group counts Fish and Agro-industry as external inputs", {
  # Fish/Agro-industry are pure sources, like Synthetic/Deposition/Fixation.
  flows <- tibble::tribble(
    ~origin, ~destiny, ~mg_n,
    "Fish", "population_food", 50,
    "Agro-industry", "livestock_mono", 20,
    "Synthetic", "Cropland", 100,
    "Deposition", "semi_natural_agroecosystems", 5
  )

  out <- .finn_for_group(
    flows,
    tibble::tibble(year = 2000, province_name = "A"),
    .finn_mapping()
  )

  # Real 0 (nothing cycles), not NA from zero throughflow.
  expect_equal(out$finn_index, 0)
})

test_that(".finn_for_group ignores flows whose origin is not a compartment", {
  # Only external inputs, no compartment-to-compartment flow: nothing cycles.
  flows <- tibble::tribble(
    ~origin, ~destiny, ~mg_n,
    "Synthetic", "Cropland", 100,
    "Deposition", "semi_natural_agroecosystems", 50,
    "Outside", "livestock_mono", 25,
    "Fixation", "population_food", 10
  )

  out <- .finn_for_group(
    flows,
    tibble::tibble(year = 1900, province_name = "B"),
    .finn_mapping()
  )

  expect_equal(out$finn_index, 0)
})


# plotting Suggests guards -----------------------------------------------------

test_that("circularity plots check ggplot2 up front", {
  record <- new.env(parent = emptyenv())
  local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  calls <- list(
    plot_finn_circularity = function() whep::plot_finn_circularity(),
    evolution = function() whep:::.plot_fci_evolution(NULL, c(1860, 2013)),
    periods = function() whep:::.plot_fci_periods(NULL),
    change = function() whep:::.plot_fci_change(NULL)
  )

  calls |>
    purrr::iwalk(\(call, name) {
      record$pkg <- NULL
      expect_error(call(), class = "whep_test_stub_guard")
      expect_equal(record$pkg, "ggplot2")
    })
})


# create_finn_indicator edge cases, immutability, and provenance ---------------

test_that("create_finn_indicator handles empty input, NA keys, dt immutability, and provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )

  empty_in <- whep::whep_carry_access(
    tibble::tibble(
      year = integer(),
      province_name = character(),
      origin = character(),
      destiny = character(),
      mg_n = numeric()
    ),
    tag
  )
  empty_out <- whep::create_finn_indicator(empty_in)
  expect_identical(nrow(empty_out), 0L)
  expect_identical(names(empty_out), c("year", "province_name", "finn_index"))
  expect_true(inherits(empty_out, "whep_restricted_tbl"))
  expect_null(attr(empty_out, ".internal.selfref"))

  dt_in <- data.table::data.table(
    year = c(2000L, 2000L, 2000L, 2000L, 2000L, NA_integer_),
    province_name = c("A", "A", "A", "A", "A", "B"),
    origin = c(
      "Synthetic",
      "Cropland",
      "Livestock",
      "Cropland",
      "Deposition",
      "Synthetic"
    ),
    destiny = c(
      "Cropland",
      "livestock_rum",
      "Cropland",
      "population_food",
      "semi_natural_agroecosystems",
      "Cropland"
    ),
    mg_n = c(100, 40, 10, 20, 5, 10)
  )
  dt_snap <- data.table::copy(dt_in)
  r_dt <- whep::whep_carry_access(dt_in, tag)

  out <- whep::create_finn_indicator(r_dt)
  expect_identical(dt_in, dt_snap)
  expect_true(inherits(out, "whep_restricted_tbl"))
  expect_null(attr(out, ".internal.selfref"))
  expect_identical(nrow(out), 2L)
  expect_equal(out$finn_index[1L], (110 + 40) * (1 - 10 / 11) / 175)
  expect_true(is.na(out$year[2L]))
  expect_true(is.na(out$finn_index[2L]))
})


# create_finn_indicator: example, default loader, parity, invariants ----------

test_that("create_finn_indicator(example = TRUE) returns bounded fixture offline", {
  testthat::local_mocked_bindings(
    create_n_prov_destiny = function(...) {
      cli::cli_abort("Should not read remote data when example = TRUE.")
    },
    .package = "whep"
  )

  ex <- whep::create_finn_indicator(example = TRUE)

  expect_s3_class(ex, "tbl_df")
  expect_identical(names(ex), c("year", "province_name", "finn_index"))
  expect_gt(nrow(ex), 0L)
  expect_false(anyNA(ex$finn_index))
  expect_true(all(ex$finn_index >= 0 & ex$finn_index <= 1))

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(ex, c("year", "province_name", "finn_index"))
  pointblank::expect_col_vals_between(ex, "finn_index", left = 0, right = 1)
})

test_that("create_finn_indicator(NULL) delegates to create_n_prov_destiny", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  stub_flows <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
      2005L, "Zaragoza",     "Synthetic", "Cropland",                    100,
      2005L, "Zaragoza",     "Cropland",  "livestock_rum",                40,
      2005L, "Zaragoza",     "Livestock", "Cropland",                     10,
      2005L, "Zaragoza",     "Cropland",  "population_food",              20,
      2005L, "Zaragoza",     "Deposition","semi_natural_agroecosystems",   5,
      1990L, "Albacete",     "Synthetic", "Cropland",                     50,
      1990L, "Albacete",     "Deposition","semi_natural_agroecosystems",  20,
      1990L, "Albacete",     "Outside",   "livestock_mono",               10,
      1990L, "Albacete",     "Fish",      "population_other_uses",         5
    ),
    tag
  )

  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() stub_flows,
    .package = "whep"
  )

  out <- whep::create_finn_indicator()

  expect_identical(out$year, c(1990L, 2005L))
  expect_identical(out$province_name, c("Albacete", "Zaragoza"))
  expect_equal(out$finn_index[1L], 0)
  expect_equal(out$finn_index[2L], (110 + 40) * (1 - 10 / 11) / 175)
  expect_true(inherits(out, "whep_restricted_tbl"))
  expect_equal(whep::whep_data_access(out), "restricted")
})

test_that("create_finn_indicator matches .finn_for_group across all destinies and cycles", {
  # Unsorted multi-year, multi-province fixture exercising:
  # - 2010 B: 2-cycle + 3-cycle + self-loop + all 7 destinies + duplicate rows
  #   + NA mg_n + ignored external/non-compartment rows.
  # - 2010 A: acyclic internal DAG (Cropland -> Livestock -> People) -> FCI = 0.
  # - 2000 B: external inputs only (no internal flows) -> FCI = 0.
  # - 2000 A: missing People inflow -> FCI = NA.
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,                       ~destiny,                      ~mg_n,
    2010L, "B",            "Synthetic",                   "Cropland",                     60,
    2010L, "B",            "Fixation",                    "Cropland",                     40,
    2010L, "B",            "Cropland",                    "Cropland",                     10,
    2010L, "B",            "Cropland",                    "livestock_rum",                25,
    2010L, "B",            "Cropland",                    "livestock_mono",               15,
    2010L, "B",            "Cropland",                    "livestock_mono",               NA,
    2010L, "B",            "Livestock",                   "Cropland",                     12,
    2010L, "B",            "Livestock",                   "semi_natural_agroecosystems",   8,
    2010L, "B",            "Deposition",                  "semi_natural_agroecosystems",  12,
    2010L, "B",            "semi_natural_agroecosystems", "livestock_rum",                 5,
    2010L, "B",            "Cropland",                    "population_food",              15,
    2010L, "B",            "Cropland",                    "population_food_inedible",      5,
    2010L, "B",            "Livestock",                   "population_other_uses",         4,
    2010L, "B",            "Fish",                        "population_food",               6,
    2010L, "B",            "Agro-industry",               "livestock_mono",               10,
    2010L, "B",            "People",                      "Cropland",                      6,
    2010L, "B",            "Cropland",                    "Export_outside",               99,
    2010L, "B",            "Unlisted_source",             "Cropland",                     99,
    2010L, "A",            "Synthetic",                   "Cropland",                    100,
    2010L, "A",            "Deposition",                  "semi_natural_agroecosystems",  20,
    2010L, "A",            "Cropland",                    "livestock_rum",                30,
    2010L, "A",            "Livestock",                   "population_food_inedible",     10,
    2000L, "B",            "Outside",                     "Cropland",                     40,
    2000L, "B",            "Deposition",                  "semi_natural_agroecosystems",  10,
    2000L, "B",            "Agro-industry",               "livestock_mono",               15,
    2000L, "B",            "Fish",                        "population_other_uses",         5,
    2000L, "A",            "Synthetic",                   "Cropland",                     80,
    2000L, "A",            "Deposition",                  "semi_natural_agroecosystems",  10,
    2000L, "A",            "Cropland",                    "livestock_rum",                20
  )

  out <- whep::create_finn_indicator(flows)
  mapping <- whep:::.finn_mapping()

  ref <- flows |>
    dplyr::group_by(year, province_name) |>
    dplyr::group_map(\(df, keys) whep:::.finn_for_group(df, keys, mapping)) |>
    dplyr::bind_rows() |>
    dplyr::arrange(year, province_name)

  expect_equal(out$year, ref$year)
  expect_equal(out$province_name, ref$province_name)
  expect_equal(out$finn_index, ref$finn_index, tolerance = 1e-12)

  # Exact boundary expectations per group.
  expect_true(is.na(out$finn_index[1L]))
  expect_equal(out$finn_index[2L], 0)
  expect_equal(out$finn_index[3L], 0, tolerance = 1e-12)
  expect_gt(out$finn_index[4L], 0)
  expect_lt(out$finn_index[4L], 1)

  # Scale invariance: multiplying every flow by a positive constant keeps FCI identical.
  scaled <- dplyr::mutate(flows, mg_n = mg_n * 17.5)
  out_scaled <- whep::create_finn_indicator(scaled)
  expect_equal(out_scaled$finn_index, out$finn_index, tolerance = 1e-12)
})

test_that("Finn index satisfies throughput identity and returns NA on singular/non-positive cycles", {
  # Exact throughput identity on a 4-compartment system with self-loop and cycles:
  # FCI == sum(T_i * (1 - 1 / diag((I - G)^-1)_i)) / sum(T_i)
  comps <- c("C", "S", "L", "P")
  fm <- matrix(
    c(
      5,
      0,
      30,
      15,
      0,
      0,
      10,
      0,
      12,
      4,
      0,
      8,
      6,
      0,
      0,
      0
    ),
    nrow = 4L,
    byrow = TRUE,
    dimnames = list(comps, comps)
  )
  z <- stats::setNames(c(80, 16, 10, 7), comps)
  th <- z + colSums(fm)
  g_mat <- sweep(fm, 2L, th, "/")
  l_diag <- diag(solve(diag(4L) - g_mat))
  expected_fci <- sum(th * (1 - 1 / l_diag)) / sum(th)

  got <- whep:::.calculate_finn(fm, z)
  expect_equal(got, expected_fci, tolerance = 1e-12)
  expect_gte(got, 0)
  expect_lt(got, 1)

  # Purely closed loop (z == 0 on cycling pair -> singular I - G) returns NA.
  closed_df <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
    2000L, "Closed",       "Cropland",  "livestock_rum",               10,
    2000L, "Closed",       "Livestock", "Cropland",                    10,
    2000L, "Closed",       "Deposition","semi_natural_agroecosystems",  5,
    2000L, "Closed",       "Fish",      "population_food",              5
  )
  expect_true(is.na(whep::create_finn_indicator(closed_df)$finn_index))

  # Spectral radius > 1 yielding negative Leontief diagonal (d <= 0) returns NA
  # in both .calculate_finn() and create_finn_indicator().
  neg_fm <- matrix(20, 1L, 1L, dimnames = list("A", "A"))
  neg_z <- stats::setNames(-10, "A")
  expect_true(is.na(whep:::.calculate_finn(neg_fm, neg_z)))

  neg_df <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
    2000L, "Neg",          "Synthetic", "Cropland",                   -10,
    2000L, "Neg",          "Cropland",  "Cropland",                    20,
    2000L, "Neg",          "Deposition","semi_natural_agroecosystems",  5,
    2000L, "Neg",          "Outside",   "livestock_rum",                5,
    2000L, "Neg",          "Fish",      "population_food",              5
  )
  expect_true(is.na(whep::create_finn_indicator(neg_df)$finn_index))

  # Negative cancellation yielding zero throughflow returns NA.
  zero_th_df <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
    2000L, "Zero",         "Synthetic", "Cropland",                    10,
    2000L, "Zero",         "Livestock", "Cropland",                   -10,
    2000L, "Zero",         "Deposition","semi_natural_agroecosystems",  5,
    2000L, "Zero",         "Outside",   "livestock_rum",                5,
    2000L, "Zero",         "Fish",      "population_food",              5
  )
  expect_true(is.na(whep::create_finn_indicator(zero_th_df)$finn_index))
})


# period helpers and plot_finn_circularity ------------------------------------

test_that(".assign_period_label enforces exact closed era boundaries", {
  yrs <- tibble::tibble(
    year = c(
      1859L,
      1860L,
      1870L,
      1871L,
      1924L,
      1925L,
      1935L,
      1936L,
      1959L,
      1960L,
      1970L,
      1971L,
      2012L,
      2013L,
      2023L,
      2024L
    )
  )

  out <- whep:::.assign_period_label(yrs)

  expect_equal(
    out$year,
    c(1860L, 1870L, 1925L, 1935L, 1960L, 1970L, 2013L, 2023L)
  )
  expect_equal(
    out$period_label,
    c(
      "1860-1870",
      "1860-1870",
      "1925-1935",
      "1925-1935",
      "1960-1970",
      "1960-1970",
      "2013-2023",
      "2013-2023"
    )
  )
})

test_that(".finn_fci_summary computes exact mean and interquartile bounds", {
  df <- tibble::tribble(
    ~year, ~Typology_base,                ~finn_index,
    1960,  "Semi-natural agroecosystems", 0.10,
    1960,  "Semi-natural agroecosystems", 0.20,
    1960,  "Semi-natural agroecosystems", 0.30,
    1960,  "Semi-natural agroecosystems", NA_real_
  )

  res <- whep:::.finn_fci_summary(df)
  expect_equal(nrow(res), 1L)
  expect_equal(res$mean_fci, 0.20)
  expect_equal(unname(res$q25), 0.15)
  expect_equal(unname(res$q75), 0.25)
})

test_that("plot_finn_circularity builds all three panels, strips suffixes, and handles gaps", {
  testthat::skip_if_not_installed("ggplot2")

  # Typology A has 0 in 1860-1870 (tests prev_fci == 0 -> NA change_pct) and
  # skips 1960-1970 (tests gap -> NA change_pct in 2013-2023, no backward jump).
  # Typology B spans all four eras and carries NA rows that must be filtered.
  finn_df <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1865L, "P1",           0.00,
    1865L, "P2",           0.10,
    1930L, "P1",           0.20,
    1930L, "P2",           0.20,
    1965L, "P2",           0.15,
    2018L, "P1",           0.10,
    2018L, "P2",           0.075,
    2018L, "P3",           NA_real_,
    2018L, "P4",           0.12
  )
  typo_df <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1865L, "P1",           "Specialized cropping systems (intensive)",
    1865L, "P2",           "Semi-natural agroecosystems",
    1930L, "P1",           "Specialized cropping systems (extensive)",
    1930L, "P2",           "Semi-natural agroecosystems",
    1965L, "P2",           "Semi-natural agroecosystems",
    2018L, "P1",           "Specialized cropping systems (intensive)",
    2018L, "P2",           "Semi-natural agroecosystems",
    2018L, "P3",           "Semi-natural agroecosystems",
    2018L, "P4",           NA_character_
  )

  plots <- whep::plot_finn_circularity(
    periods = c(1865, 1930, 1965, 2018),
    finn_data = finn_df,
    typologies = typo_df
  )

  expect_named(plots, c("evolution", "periods", "change"))
  expect_s3_class(plots$evolution, "ggplot")
  expect_s3_class(plots$periods, "ggplot")
  expect_s3_class(plots$change, "ggplot")

  # Intensive/extensive suffixes stripped so P1 collapses into one typology.
  evo_data <- plots$evolution$data
  expect_setequal(
    unique(evo_data$Typology_base),
    c("Specialized cropping systems", "Semi-natural agroecosystems")
  )

  # Verify exact change_pct math and gap/zero-denominator guards.
  chg_data <- plots$change$data
  sn_1930 <- dplyr::filter(
    chg_data,
    .data$Typology_base == "Semi-natural agroecosystems",
    .data$period_label == "1925-1935"
  )
  sn_1965 <- dplyr::filter(
    chg_data,
    .data$Typology_base == "Semi-natural agroecosystems",
    .data$period_label == "1960-1970"
  )
  sn_2018 <- dplyr::filter(
    chg_data,
    .data$Typology_base == "Semi-natural agroecosystems",
    .data$period_label == "2013-2023"
  )
  sc_1930 <- dplyr::filter(
    chg_data,
    .data$Typology_base == "Specialized cropping systems",
    .data$period_label == "1925-1935"
  )
  sc_2018 <- dplyr::filter(
    chg_data,
    .data$Typology_base == "Specialized cropping systems",
    .data$period_label == "2013-2023"
  )
  expect_equal(sn_1930$change_pct, 100)
  expect_equal(sn_1965$change_pct, -25)
  expect_equal(sn_2018$change_pct, -50)
  expect_true(is.na(sc_1930$change_pct))
  expect_true(is.na(sc_2018$change_pct))

  # All three ggplot objects render cleanly via ggplot_build().
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots$evolution)))
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots$periods)))
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots$change)))
})

test_that("plot_finn_circularity computes finn_data and typologies via defaults when NULL", {
  testthat::skip_if_not_installed("ggplot2")

  stub_flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
    1865L, "P1",           "Synthetic", "Cropland",                    100,
    1865L, "P1",           "Cropland",  "livestock_rum",                40,
    1865L, "P1",           "Livestock", "Cropland",                     10,
    1865L, "P1",           "Cropland",  "population_food",              20,
    1865L, "P1",           "Deposition","semi_natural_agroecosystems",   5,
    1930L, "P1",           "Synthetic", "Cropland",                    100,
    1930L, "P1",           "Cropland",  "livestock_rum",                40,
    1930L, "P1",           "Livestock", "Cropland",                      5,
    1930L, "P1",           "Cropland",  "population_food",              20,
    1930L, "P1",           "Deposition","semi_natural_agroecosystems",   5
  )
  stub_typo <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,                ~extra_col,
    1865,  "P1",           "Semi-natural agroecosystems", "keep_ignored",
    1930,  "P1",           "Semi-natural agroecosystems", "keep_ignored"
  )

  testthat::local_mocked_bindings(
    create_typo_ts_plot = function() stub_typo,
    .package = "whep"
  )

  plots <- whep::plot_finn_circularity(
    periods = c(1865, 1930),
    finn_data = NULL,
    n_prov_destiny = stub_flows,
    typologies = NULL
  )

  expect_named(plots, c("evolution", "periods", "change"))
  expect_equal(nrow(plots$evolution$data), 2L)
  expect_gt(
    plots$evolution$data$mean_fci[plots$evolution$data$year == 1865],
    plots$evolution$data$mean_fci[plots$evolution$data$year == 1930]
  )
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots$evolution)))
})

test_that("create_finn_indicator validates input type and required columns", {
  expect_error(
    whep::create_finn_indicator("not_a_df"),
    class = "whep_finn_invalid_input"
  )
  expect_error(
    whep::create_finn_indicator(list(year = 2000L)),
    class = "whep_finn_invalid_input"
  )

  full_df <- tibble::tibble(
    year = 2000L,
    province_name = "A",
    origin = "Synthetic",
    destiny = "Cropland",
    mg_n = 100
  )
  for (col in c("year", "province_name", "origin", "destiny", "mg_n")) {
    expect_error(
      whep::create_finn_indicator(dplyr::select(full_df, -dplyr::all_of(col))),
      class = "whep_finn_missing_cols"
    )
  }
})

test_that("plot_finn_circularity builds cleanly when zero rows fall in the four reference eras", {
  testthat::skip_if_not_installed("ggplot2")

  # Rows only outside the four fixed eras (1860-1870, 1925-1935, 1960-1970, 2013-2023).
  finn_off_era <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1995,  "A",            0.12,
    2000,  "A",            0.10,
    2005,  "B",            0.18
  )
  typo_off_era <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1995,  "A",            "Specialized cropping systems (intensive)",
    2000,  "A",            "Specialized cropping systems (intensive)",
    2005,  "B",            "Semi-natural agroecosystems"
  )

  plots_off <- whep::plot_finn_circularity(
    periods = c(1995, 2005),
    finn_data = finn_off_era,
    typologies = typo_off_era
  )
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots_off$evolution)))
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots_off$periods)))
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots_off$change)))

  # Completely disjoint finn_data and typologies (0-row fci_df).
  typo_disjoint <- tibble::tibble(
    year = 1995,
    province_name = "Z",
    Typology_base = "Semi-natural agroecosystems"
  )
  plots_empty <- whep::plot_finn_circularity(
    periods = c(1995, 2005),
    finn_data = finn_off_era,
    typologies = typo_disjoint
  )
  expect_no_error(
    suppressWarnings(ggplot2::ggplot_build(plots_empty$evolution))
  )
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots_empty$periods)))
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(plots_empty$change)))
})

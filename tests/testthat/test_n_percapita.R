# Tests for R/n_percapita.R (SJOS-N Module 3): build_n_percapita().

# Helper fixtures --------------------------------------------------------------

# The output contract. The reporting-polity columns are part of it since
# whep#424, and they lead the frame because that is where the attach helper puts
# the key.
.npc_contract <- function() {
  c(
    "year",
    "area_code",
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry",
    "n_percapita_kg",
    "framing",
    "method_population"
  )
}

# A build_n_inputs()-style long fixture: synthetic + bnf are the anthropogenic
# reactive-N terms; manure_solid / deposition / human must be excluded. Two
# countries, with country 10's synthetic split across two cells so the grid
# key must collapse to the country total.
.npc_n_inputs <- function() {
  tibble::tribble(
    ~year,
    ~area_code,
    ~lon,
    ~lat,
    ~item_cbs_code,
    ~fert_type,
    ~n_input_t,
    2000L, 10L, 0.25, 0.25, 2511L, "synthetic", 2,
    2000L, 10L, 0.75, 0.25, 2511L, "synthetic", 3,
    2000L, 10L, 0.25, 0.25, 2511L, "bnf", 3,
    2000L, 10L, 0.25, 0.25, 2511L, "manure_solid", 2,
    2000L, 10L, 0.25, 0.25, NA_integer_, "deposition", 1,
    2000L, 20L, 0.25, 0.25, 2511L, "synthetic", 10,
    2000L, 20L, 0.25, 0.25, 2511L, "bnf", 4,
    2000L, 20L, 0.25, 0.25, NA_integer_, "human", 5
  )
}

.npc_population <- function() {
  tibble::tribble(
    ~year,
    ~area_code,
    ~population,
    2000L, 10L, 1000,
    2000L, 20L, 2000
  )
}

# Tests ------------------------------------------------------------------------

testthat::test_that("only synthetic and bnf are summed into the anthropogenic total", {
  out <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  a10 <- dplyr::filter(out, area_code == 10L)
  a20 <- dplyr::filter(out, area_code == 20L)
  ratio <- (109 + 33) / (0.85 * 109)
  # area 10: synthetic (2 + 3) * ratio + bnf (3); manure/deposition excluded.
  testthat::expect_equal(a10$n_percapita_kg, 5 * ratio + 3)
  # area 20: synthetic (10) * ratio + bnf (4); human excluded.
  testthat::expect_equal(a20$n_percapita_kg, (10 * ratio + 4) / 2)
})

testthat::test_that("excluded fert_types do not leak into the per-capita value", {
  out <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  a10 <- dplyr::filter(out, area_code == 10L)
  ratio <- (109 + 33) / (0.85 * 109)
  expected <- 5 * ratio + 3
  testthat::expect_equal(a10$n_percapita_kg, expected)
})

testthat::test_that("the x1000 tonnes->kg over population conversion holds", {
  # Doubling population halves the per-capita value (linear in 1 / population).
  base <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  pop2 <- dplyr::mutate(.npc_population(), population = population * 2)
  halved <- whep::build_n_percapita(.npc_n_inputs(), pop2)
  base <- dplyr::arrange(base, area_code)
  halved <- dplyr::arrange(halved, area_code)
  testthat::expect_equal(halved$n_percapita_kg, base$n_percapita_kg / 2)
})

testthat::test_that("finer grid keys collapse to one country total row", {
  out <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  # Country 10's synthetic is split across two cells (2 + 3); the output has a
  # single country row, not one per cell.
  testthat::expect_equal(sum(out$area_code == 10L), 1L)
})

testthat::test_that("the output contract carries the key, value and framing", {
  out <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  testthat::expect_named(out, .npc_contract())
  testthat::expect_equal(nrow(out), 2L)
  # The chosen framing is provenance, not a silent default (multi-method rule).
  testthat::expect_true(all(out$framing == "synthetic_bnf"))
})

testthat::test_that("country-years without a population row drop out, loudly", {
  pop_partial <- dplyr::filter(.npc_population(), area_code == 10L)
  # Still dropped -- no denominator is invented -- but no longer silently: an
  # area absent from a per-capita output looks exactly like an area with no
  # nitrogen (#543).
  testthat::expect_warning(
    out <- whep::build_n_percapita(.npc_n_inputs(), pop_partial),
    "no population row"
  )
  testthat::expect_equal(out$area_code, 10L)
  testthat::expect_false(20L %in% out$area_code)
})

testthat::test_that("the dropped area and its nitrogen share are named", {
  pop_partial <- dplyr::filter(.npc_population(), area_code == 10L)
  ratio <- (109 + 33) / (0.85 * 109)
  dropped <- (10 * ratio + 4) / (5 * ratio + 3 + 10 * ratio + 4)
  testthat::expect_warning(
    whep::build_n_percapita(.npc_n_inputs(), pop_partial),
    as.character(signif(100 * dropped, 3))
  )
})

testthat::test_that("zero population aborts instead of producing infinity", {
  pop <- dplyr::mutate(
    .npc_population(),
    population = dplyr::if_else(.data$area_code == 10L, 0, .data$population)
  )
  testthat::expect_error(
    whep::build_n_percapita(.npc_n_inputs(), pop),
    "strictly positive"
  )
})

testthat::test_that("build_n_percapita output composes into build_n_boundary_percapita", {
  # The integration seam: build_n_percapita() supplies the n_percapita input
  # that build_n_boundary_percapita() (Module 3) consumes.
  n_percapita <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  nourishment <- tibble::tribble(
    ~year,
    ~area_code,
    ~value_norm,
    ~population,
    2000L, 10L, 0.8, 3e9,
    2000L, 20L, 1.5, 3e9
  )
  scatter <- whep::build_n_boundary_percapita(n_percapita, nourishment)
  testthat::expect_named(
    scatter,
    c("year", "area_code", "nourish_norm", "boundary_norm", "population")
  )
  testthat::expect_setequal(scatter$area_code, c(10L, 20L))
})

testthat::test_that("an unknown framing is rejected", {
  testthat::expect_error(
    whep::build_n_percapita(
      .npc_n_inputs(),
      .npc_population(),
      framing = "all_inputs"
    ),
    "framing"
  )
})

testthat::test_that("build_n_percapita aborts on a missing input column", {
  testthat::expect_error(
    whep::build_n_percapita(
      dplyr::rename(.npc_n_inputs(), ft = fert_type),
      .npc_population()
    ),
    "fert_type"
  )
})

testthat::test_that("the example fixture matches the output contract", {
  out <- whep::build_n_percapita(example = TRUE)
  testthat::expect_named(
    out,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "n_percapita_kg",
      "framing",
      "method_population"
    )
  )
  testthat::expect_true(all(out$n_percapita_kg > 0))
  testthat::expect_true(all(out$framing == "synthetic_bnf"))
})

testthat::test_that("population defaults to read_population() over input years", {
  # #484: the reader existed but nothing called it, so every caller had to
  # hand-assemble the denominator. Mocked: the suite never reads a pin.
  seen <- NULL
  testthat::local_mocked_bindings(
    read_population = function(years = NULL, ...) {
      seen <<- years
      .npc_population()
    }
  )
  defaulted <- whep::build_n_percapita(.npc_n_inputs())
  supplied <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  testthat::expect_equal(seen, 2000L)
  testthat::expect_equal(
    dplyr::select(defaulted, -"method_population"),
    dplyr::select(supplied, -"method_population")
  )
  testthat::expect_true(all(defaulted$method_population == "read_population"))
  testthat::expect_true(all(supplied$method_population == "supplied"))
})

testthat::test_that("a supplied population never reaches read_population()", {
  testthat::local_mocked_bindings(
    read_population = function(...) {
      testthat::fail("read_population() reached with population supplied")
    }
  )
  out <- whep::build_n_percapita(.npc_n_inputs(), .npc_population())
  testthat::expect_equal(nrow(out), 2L)
})

testthat::test_that("build_n_percapita runs natively on polity_code with exact parity", {
  code_map <- c("10" = "AUS-1901-2025", "20" = "BWA-1966-2025")
  inputs_pol <- .npc_n_inputs() |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  pop_pol <- .npc_population() |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  out_legacy <- whep::build_n_percapita(.npc_n_inputs(), .npc_population()) |>
    dplyr::arrange(.data$reporting_polity_code)
  out_pol <- whep::build_n_percapita(inputs_pol, pop_pol) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(out_pol$polity_code, out_legacy$reporting_polity_code)
  testthat::expect_equal(
    out_pol$n_percapita_kg,
    out_legacy$n_percapita_kg,
    tolerance = 1e-12
  )
  testthat::expect_equal(out_pol$framing, out_legacy$framing)

  # Missing population warns with polity label and exact share
  pop_partial <- dplyr::filter(pop_pol, .data$polity_code == "AUS-1901-2025")
  testthat::expect_warning(
    partial_out <- whep::build_n_percapita(inputs_pol, pop_partial),
    "BWA-1966-2025"
  )
  testthat::expect_equal(partial_out$polity_code, "AUS-1901-2025")
  testthat::expect_false("area_code" %in% names(partial_out))

  # Pure polity_code composition into build_n_boundary_percapita()
  nour_pol <- tibble::tribble(
    ~year, ~polity_code,    ~value_norm, ~population,
    2000L, "AUS-1901-2025", 0.8,         3e9,
    2000L, "BWA-1966-2025", 1.5,         3e9
  )
  scatter_pol <- whep::build_n_boundary_percapita(out_pol, nour_pol)
  testthat::expect_named(
    scatter_pol,
    c("year", "polity_code", "nourish_norm", "boundary_norm", "population")
  )
  testthat::expect_false("area_code" %in% names(scatter_pol))

  # Missing territorial key aborts cleanly
  testthat::expect_error(
    whep::build_n_percapita(dplyr::select(inputs_pol, -"polity_code"), pop_pol),
    class = "whep_missing_polity_key"
  )
})

# ---- Mechanical invariants & edge-case guards ------------------------------

testthat::test_that("build_n_percapita propagates restricted access from every input", {
  inp <- tibble::tribble(
    ~year, ~polity_code,    ~fert_type,  ~n_input_t,
    2000L, "AUS-1901-2025", "synthetic", 5
  )
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "AUS-1901-2025", 1000
  )
  marker <- tibble::tibble(data_access = "restricted")
  pop_r <- whep::whep_carry_access(pop, marker)
  params_r <- whep::whep_carry_access(whep::n_boundary_params, marker)

  out_pop_r <- whep::build_n_percapita(inp, pop_r)
  testthat::expect_identical(whep::whep_data_access(out_pop_r), "restricted")

  out_par_r <- whep::build_n_percapita(inp, pop, params = params_r)
  testthat::expect_identical(whep::whep_data_access(out_par_r), "restricted")

  # Legacy path carries restricted access from population too.
  pop_leg_r <- whep::whep_carry_access(.npc_population(), marker)
  out_leg_r <- whep::build_n_percapita(.npc_n_inputs(), pop_leg_r)
  testthat::expect_identical(whep::whep_data_access(out_leg_r), "restricted")
})

testthat::test_that("build_n_percapita handles grouped_df and data.table cleanly", {
  inp <- tibble::tribble(
    ~year, ~polity_code,    ~fert_type,  ~n_input_t,
    2000L, "AUS-1901-2025", "synthetic", 5,
    2000L, "AUS-1901-2025", "bnf",       3
  )
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "AUS-1901-2025", 1000
  )
  expected <- whep::build_n_percapita(inp, pop)

  out_grp <- whep::build_n_percapita(
    dplyr::group_by(inp, .data$fert_type),
    dplyr::group_by(pop, .data$polity_code)
  )
  testthat::expect_false(dplyr::is_grouped_df(out_grp))
  testthat::expect_identical(out_grp, expected)

  out_dt <- whep::build_n_percapita(
    data.table::as.data.table(inp),
    data.table::as.data.table(pop)
  )
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(out_dt, expected)
})

testthat::test_that("0-row or excluded-only n_inputs skips read_population() and keeps schema", {
  testthat::local_mocked_bindings(
    read_population = function(...) {
      testthat::fail("read_population() must not be called on empty inputs")
    }
  )
  empty_pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    fert_type = character(),
    n_input_t = numeric()
  )
  out_empty <- whep::build_n_percapita(empty_pol)
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_named(
    out_empty,
    c(
      "year",
      "polity_code",
      "n_percapita_kg",
      "framing",
      "method_population",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    )
  )

  manure_only <- tibble::tibble(
    year = 2000L,
    polity_code = "AUS-1901-2025",
    fert_type = "manure_solid",
    n_input_t = 5
  )
  out_manure <- whep::build_n_percapita(manure_only)
  testthat::expect_equal(nrow(out_manure), 0L)
})

testthat::test_that("build_n_percapita rejects duplicate population keys, non-finite inputs, and bad params", {
  inp <- tibble::tribble(
    ~year, ~polity_code,    ~fert_type,  ~n_input_t,
    2000L, "AUS-1901-2025", "synthetic", 5
  )
  pop_dup <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "AUS-1901-2025", 1000,
    2000L, "AUS-1901-2025", 2000
  )
  testthat::expect_error(
    whep::build_n_percapita(inp, pop_dup),
    class = "whep_n_percapita_duplicate_population"
  )

  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "AUS-1901-2025", 1000
  )
  inp_inf <- tibble::tribble(
    ~year, ~polity_code,    ~fert_type,  ~n_input_t,
    2000L, "AUS-1901-2025", "synthetic", Inf,
    2000L, "AUS-1901-2025", "synthetic", -Inf
  )
  testthat::expect_error(
    whep::build_n_percapita(inp_inf, pop),
    class = "whep_n_percapita_invalid_input"
  )

  bad_params <- tibble::tibble(parameter = "other", value = 1)
  testthat::expect_error(
    whep::build_n_percapita(inp, pop, params = bad_params),
    class = "whep_n_boundary_invalid_params"
  )

  testthat::expect_error(
    whep::build_n_percapita(inp, pop, example = NA),
    class = "whep_n_percapita_invalid_input"
  )
})

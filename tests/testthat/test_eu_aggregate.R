# `.eu_aggregate_iso3()` replaced a 28-element ISO3 literal that lived in
# `inst/scripts/compare_fabio_footprints.R` (whep#421). Two things have to stay
# true for that replacement to be safe, and they pull in opposite directions:
#
#   * the derivation must still be able to produce exactly the old list, so the
#     numbers the script used to print stay reachable; and
#   * the default must NOT be that list, because it omits the dissolved
#     predecessors `BLX` and `CSK` under which FABIO books four member states
#     before 2000 and 1993 respectively.
#
# The old list is therefore pinned here by identity rather than in the script.

# The literal `compare_fabio_footprints.R` carried before whep#421, verbatim.
.eu28_literal <- function() {
  c(
    "AUT",
    "BEL",
    "BGR",
    "HRV",
    "CYP",
    "CZE",
    "DNK",
    "EST",
    "FIN",
    "FRA",
    "DEU",
    "GRC",
    "HUN",
    "IRL",
    "ITA",
    "LVA",
    "LTU",
    "LUX",
    "MLT",
    "NLD",
    "POL",
    "PRT",
    "ROU",
    "SVK",
    "SVN",
    "ESP",
    "SWE",
    "GBR"
  )
}

test_that("the states basis reproduces the retired 28-element literal", {
  expect_identical(
    whep:::.eu_aggregate_iso3("eu28_states"),
    sort(.eu28_literal())
  )
})

test_that("the territory basis keeps the dissolved predecessors", {
  territory <- whep:::.eu_aggregate_iso3("eu28_territory")

  expect_true(all(c("BLX", "CSK") %in% territory))
  expect_setequal(
    setdiff(territory, .eu28_literal()),
    c("BLX", "CSK")
  )
  expect_length(setdiff(.eu28_literal(), territory), 0L)
})

test_that("the EU27 bases differ from the EU28 ones by exactly GBR", {
  expect_setequal(
    setdiff(
      whep:::.eu_aggregate_iso3("eu28_territory"),
      whep:::.eu_aggregate_iso3("eu27_territory")
    ),
    "GBR"
  )
  expect_setequal(
    setdiff(
      whep:::.eu_aggregate_iso3("eu28_states"),
      whep:::.eu_aggregate_iso3("eu27_states")
    ),
    "GBR"
  )
  expect_false("GBR" %in% whep:::.eu_aggregate_iso3("eu27_territory"))
})

test_that("the EU27 territory basis is the published flag verbatim", {
  flagged <- whep:::.area_region_attributes(c("iso3c", "eu27")) |>
    dplyr::filter(.data$eu27 %in% TRUE, !is.na(.data$iso3c)) |>
    dplyr::pull(.data$iso3c) |>
    unique()

  expect_identical(
    whep:::.eu_aggregate_iso3("eu27_territory"),
    sort(flagged)
  )
  # The flag is the thing being read, so a silently emptied or truncated flag
  # must not pass as "a smaller EU".
  expect_gte(length(flagged), 29L)
})

test_that("every code returned is one the polities database knows", {
  known <- unique(whep::polities$iso3_code)

  purrr::walk(
    c("eu28_territory", "eu27_territory", "eu28_states", "eu27_states"),
    function(basis) {
      expect_length(setdiff(whep:::.eu_aggregate_iso3(basis), known), 0L)
    }
  )
})

test_that("the predecessors dropped by the states bases really are dissolved", {
  dropped <- setdiff(
    whep:::.eu_aggregate_iso3("eu27_territory"),
    whep:::.eu_aggregate_iso3("eu27_states")
  )
  last_open <- max(whep::polities$end_year, na.rm = TRUE)

  expect_setequal(dropped, c("BLX", "CSK"))
  purrr::walk(dropped, function(iso3c) {
    expect_lt(
      max(whep::polities$end_year[whep::polities$iso3_code %in% iso3c]),
      last_open
    )
  })
  # ... and the extant test is not vacuous the other way round: every member
  # state the states basis keeps is still open at the database's last year.
  purrr::walk(whep:::.eu_aggregate_iso3("eu27_states"), function(iso3c) {
    expect_equal(
      max(whep::polities$end_year[whep::polities$iso3_code %in% iso3c]),
      last_open
    )
  })
})

test_that("an unknown basis aborts instead of falling back", {
  expect_error(
    whep:::.eu_aggregate_iso3("eu28"),
    class = "rlang_error"
  )
})

test_that("GBR is stated once, and only the EU28 bases pick it up", {
  expect_identical(whep:::.eu_withdrawn_member_iso3(), "GBR")
  expect_false("GBR" %in% whep:::.eu_aggregate_iso3("eu27_states"))
})

test_that(".iso3_last_polity_year ignores retired and superseded polities", {
  fake_polities <- tibble::tribble(
    ~iso3_code, ~end_year, ~wiki_status,
    "ESP",      2025L,     "published",
    "BLX",      1999L,     "published",
    "BLX",      2025L,     "retired",
    "CSK",      1992L,     "published",
    "CSK",      2025L,     "superseded"
  )
  out <- whep:::.iso3_last_polity_year(fake_polities)
  expect_identical(out$last_year[out$iso3_code == "ESP"], 2025L)
  expect_identical(out$last_year[out$iso3_code == "BLX"], 1999L)
  expect_identical(out$last_year[out$iso3_code == "CSK"], 1992L)
})

test_that(".eu_aggregate_polities derives polity membership from polity_regions", {
  eu27_terr <- whep:::.eu_aggregate_polities("eu27_territory")
  eu27_states <- whep:::.eu_aggregate_polities("eu27_states")
  eu28_terr <- whep:::.eu_aggregate_polities("eu28_territory")
  eu28_states <- whep:::.eu_aggregate_polities("eu28_states")

  expected_eu27 <- sort(
    whep::polity_regions$polity_code[whep::polity_regions$eu27 %in% TRUE]
  )
  expect_identical(eu27_terr, expected_eu27)
  expect_true(all(
    c("ESP-1800-2025", "BLX-1850-1999", "F51-1947-1993") %in% eu27_terr
  ))
  expect_false("GBR-1921-2025" %in% eu27_terr)

  # Dissolved predecessors drop out of the states basis while GBR enters eu28.
  expect_false(any(c("BLX-1850-1999", "F51-1947-1993") %in% eu27_states))
  expect_true("ESP-1800-2025" %in% eu27_states)
  expect_true("GBR-1921-2025" %in% eu28_terr)
  expect_true("GBR-1921-2025" %in% eu28_states)
  expect_false("BRA-1909-2025" %in% eu28_terr)
})

test_that(".eu_aggregate_filter accepts polity_code, reporting_polity_code, and iso3c", {
  by_pol <- tibble::tribble(
    ~polity_code,    ~val,
    "ESP-1800-2025", 10,
    "BLX-1850-1999", 20,
    "GBR-1921-2025", 30,
    "BRA-1909-2025", 40
  )
  expect_identical(
    whep:::.eu_aggregate_filter(by_pol, "eu27_territory")$polity_code,
    c("ESP-1800-2025", "BLX-1850-1999")
  )
  expect_identical(
    whep:::.eu_aggregate_filter(by_pol, "eu27_states")$polity_code,
    "ESP-1800-2025"
  )
  expect_identical(
    whep:::.eu_aggregate_filter(by_pol, "eu28_territory")$polity_code,
    c("ESP-1800-2025", "BLX-1850-1999", "GBR-1921-2025")
  )

  by_rep <- dplyr::rename(by_pol, reporting_polity_code = "polity_code")
  expect_identical(
    whep:::.eu_aggregate_filter(by_rep, "eu27_states")$reporting_polity_code,
    "ESP-1800-2025"
  )

  by_iso <- tibble::tribble(
    ~iso3c, ~val,
    "ESP",  10,
    "BLX",  20,
    "GBR",  30,
    "BRA",  40
  )
  expect_identical(
    whep:::.eu_aggregate_filter(by_iso, "eu27_territory")$iso3c,
    c("ESP", "BLX")
  )
  expect_identical(
    whep:::.eu_aggregate_filter(by_iso, "eu28_states")$iso3c,
    c("ESP", "GBR")
  )

  expect_error(
    whep:::.eu_aggregate_filter(tibble::tibble(other = 1L)),
    class = "whep_missing_column"
  )
})

test_that(".eu_aggregate_filter avoids data.table shadowing and validates", {
  dt_shadow <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "BRA-1909-2025"),
    keep = c("BRA-1909-2025", "BRA-1909-2025"),
    data = c(1L, 2L),
    idx = c(2L, 1L)
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))

  out <- whep:::.eu_aggregate_filter(dt_shadow, "eu27_states")
  expect_true(data.table::is.data.table(out))
  expect_identical(out$polity_code, "ESP-1800-2025")
  expect_identical(whep::whep_data_access(out), "restricted")

  dt_none <- data.table::data.table(
    polity_code = "BRA-1909-2025",
    keep = "BRA-1909-2025"
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))
  out0 <- whep:::.eu_aggregate_filter(dt_none, "eu27_states")
  expect_identical(nrow(out0), 0L)
  expect_identical(whep::whep_data_access(out0), "restricted")

  expect_error(
    whep:::.eu_aggregate_filter(list(polity_code = "ESP-1800-2025")),
    "data frame"
  )
})

test_that(".iso3_last_polity_year handles missing wiki_status and 0-row", {
  no_ws <- tibble::tibble(
    iso3_code = c("ESP", "BLX"),
    end_year = c(2025L, 1999L)
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))

  out_no_ws <- testthat::expect_no_warning(
    whep:::.iso3_last_polity_year(no_ws)
  )
  expect_identical(out_no_ws$last_year[out_no_ws$iso3_code == "ESP"], 2025L)
  expect_identical(out_no_ws$last_year[out_no_ws$iso3_code == "BLX"], 1999L)
  expect_identical(whep::whep_data_access(out_no_ws), "restricted")

  empty_pol <- tibble::tibble(
    iso3_code = character(),
    end_year = integer(),
    wiki_status = character()
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))
  out_empty <- testthat::expect_no_warning(
    whep:::.iso3_last_polity_year(empty_pol)
  )
  expect_identical(nrow(out_empty), 0L)
  expect_identical(out_empty$last_year, integer())
  expect_identical(whep::whep_data_access(out_empty), "restricted")

  all_dead <- tibble::tibble(
    iso3_code = "BLX",
    end_year = 2025L,
    wiki_status = "retired"
  )
  out_dead <- testthat::expect_no_warning(
    whep:::.iso3_last_polity_year(all_dead)
  )
  expect_identical(nrow(out_dead), 0L)
  expect_identical(out_dead$last_year, integer())

  non_fin <- tibble::tibble(
    iso3_code = c("ESP", "ESP"),
    end_year = c(2025, Inf),
    wiki_status = c("published", "published")
  )
  out_fin <- whep:::.iso3_last_polity_year(non_fin)
  expect_identical(out_fin$last_year, 2025)

  expect_error(
    whep:::.iso3_last_polity_year(tibble::tibble(iso3_code = "ESP")),
    class = "whep_missing_column"
  )
})

test_that(".extant_iso3 validates character input and handles empty vector", {
  expect_error(whep:::.extant_iso3(123L), "character")
  expect_error(whep:::.extant_iso3(NULL), "character")
  expect_identical(whep:::.extant_iso3(character(0)), character(0))
})

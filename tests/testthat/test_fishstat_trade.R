# FishStat trade preparation (whep#1618). Fixtures are FishStat's own codes:
# `UN_Code` is the reporter, `Identifier` FAO's country code.

.fishstat_countries <- function() {
  tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code,
    690L,     196L,        "SYC",
    583L,     145L,        "FSM",
    254L,     69L,         "GUF",
    250L,     68L,         "FRA",
    234L,     64L,         "FRO",
    736L,     206L,        "",
    729L,     298L,        "SDN",
    531L,     286L,        "CUW",
    344L,     96L,         "HKG",
    156L,     41L,         "CHN",
    999L,     9999L,       ""
  )
}

.fishstat_trade_raw <- function(rows) {
  rows |>
    dplyr::mutate(
      MEASURE = "Q_tpw",
      COMMODITY.FAO_CODE = "034.1.1.1.10"
    )
}

.fishstat_commodities <- function() {
  tibble::tibble(Code = "034.1.1.1.10", ISSCAAP = 35L)
}

.fishstat_bridge <- function() {
  tibble::tibble(isscaap_group = 35L, item_cbs_code = 2763L)
}

.prepare_fixture <- function(rows, countries = .fishstat_countries()) {
  whep:::.prepare_fishstat_trade(
    .fishstat_trade_raw(rows),
    .fishstat_commodities(),
    countries,
    .fishstat_bridge()
  )
}

.status_of <- function(pin, reporter, year) {
  pin |>
    dplyr::filter(
      .data$`Reporter Code` == reporter,
      .data$Year == year
    ) |>
    dplyr::pull("Coverage Status")
}

testthat::test_that("every source reporter reaches the pin, held or adopted", {
  testthat::skip_if_not_installed("pointblank")
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    690L,                      "I",                    2010L,   100,
    234L,                      "E",                    2010L,   40,
    736L,                      "I",                    1990L,   7,
    583L,                      "I",                    1990L,   3,
    999L,                      "I",                    2010L,   2
  )
  testthat::expect_warning(
    pin <- .prepare_fixture(rows),
    class = "whep_fishstat_unresolved"
  )

  # The identity the old pin satisfied too: what was kept still sums. It holds
  # just as well with a reporter missing, so it is not the test.
  testthat::expect_equal(sum(pin$Value), sum(rows$VALUE))
  testthat::expect_setequal(
    pin$`Reporter Code`,
    sprintf("%03d", rows$COUNTRY_REPORTER.UN_CODE)
  )
  # Seychelles had no row in the lookup the 2026-03-30 pin was built with;
  # the Faroe Islands and the blank-ISO3 `Sudan [former]` were dropped by it.
  testthat::expect_equal(.status_of(pin, "690", 2010L), "adopted")
  testthat::expect_equal(.status_of(pin, "234", 2010L), "adopted")
  testthat::expect_equal(.status_of(pin, "736", 1990L), "adopted")
  testthat::expect_equal(
    pin |>
      dplyr::filter(.data$`Reporter Code` == "736") |>
      dplyr::pull("Polity Code"),
    "SUD-1956-2011"
  )
  testthat::expect_equal(.status_of(pin, "999", 2010L), "area_unresolved")
  pointblank::expect_col_vals_in_set(
    pin,
    "Coverage Status",
    c("adopted", "polity_not_live", "area_unresolved")
  )
})

testthat::test_that("Micronesia before 1978 is held, not given the 1978 polity", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    583L,                      "I",                    1977L,   5,
    583L,                      "I",                    1978L,   6
  )
  testthat::expect_warning(
    pin <- .prepare_fixture(rows),
    class = "whep_fishstat_unresolved"
  )

  testthat::expect_equal(.status_of(pin, "583", 1977L), "polity_not_live")
  testthat::expect_equal(.status_of(pin, "583", 1978L), "adopted")
  held <- dplyr::filter(pin, .data$Year == 1977L)
  testthat::expect_true(is.na(held$`Polity Code`))
  testthat::expect_equal(held$`Area Code`, 145L)
  testthat::expect_equal(held$Value, 5)
})

testthat::test_that("FishStat identifiers FAOSTAT numbers differently map by ISO3", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    729L,                      "E",                    2015L,   1,
    531L,                      "I",                    2015L,   2
  )
  pin <- .prepare_fixture(rows)

  testthat::expect_equal(
    pin |>
      dplyr::arrange(.data$`Reporter Code`) |>
      dplyr::pull("Area Code"),
    c(279L, 276L)
  )
  testthat::expect_true(all(pin$`Coverage Status` == "adopted"))
})

testthat::test_that("a reporter mapped to another country's area aborts", {
  # FishStat gives Zanzibar identifier 276, which is FAOSTAT's Sudan.
  countries <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code,
    836L,     276L,        "EAZ"
  )
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    836L,                      "I",                    2015L,   1
  )
  testthat::expect_error(
    .prepare_fixture(rows, countries),
    class = "whep_fishstat_area_mismatch"
  )
  # Listed but not trading, it is not checked.
  testthat::expect_no_error(
    whep:::.fishstat_reporter_areas(countries, character())
  )
})

testthat::test_that("a reporter missing from the country list aborts", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    123L,                      "I",                    2015L,   1
  )
  testthat::expect_error(.prepare_fixture(rows), "does not carry")
})

testthat::test_that("French Guiana reports to 1995 and is inside France from 1996", {
  ok <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    254L,                      "I",                    1995L,   9,
    250L,                      "I",                    1996L,   50
  )
  pin <- .prepare_fixture(ok)
  testthat::expect_equal(.status_of(pin, "254", 1995L), "adopted")

  twice <- dplyr::bind_rows(
    ok,
    tibble::tibble(
      COUNTRY_REPORTER.UN_CODE = 254L,
      TRADE_FLOW.ALPHA_CODE = "I",
      PERIOD = 1996L,
      VALUE = 4
    )
  )
  testthat::expect_error(
    .prepare_fixture(twice),
    class = "whep_fishstat_double_count"
  )
})

testthat::test_that("Sudan reports separately only from 2012", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    736L,                      "I",                    2011L,   3,
    729L,                      "I",                    2012L,   2
  )
  testthat::expect_no_error(.prepare_fixture(rows))
  rows$PERIOD[[2]] <- 2011L
  testthat::expect_error(
    .prepare_fixture(rows),
    class = "whep_fishstat_double_count"
  )
})

testthat::test_that("two reporters on one polity abort unless one is empty", {
  countries <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code,
    690L,     196L,        "SYC",
    691L,     196L,        ""
  )
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    690L,                      "I",                    2010L,   1,
    691L,                      "I",                    2010L,   0
  )
  # A closing zero row, the shape of `Ethiopia PDR [former]` in 1992.
  testthat::expect_no_error(.prepare_fixture(rows, countries))
  rows$VALUE[[2]] <- 1
  testthat::expect_error(
    .prepare_fixture(rows, countries),
    class = "whep_fishstat_double_count"
  )
})

testthat::test_that("a member and its container may both report only if FAO excludes it", {
  rows <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~year, ~value, ~coverage_status,
    "344",          "HKG-1842-2025", 2010L, 1,      "adopted",
    "156",          "CHN-1950-2025", 2010L, 5,      "adopted"
  )
  edges <- tibble::tribble(
    ~member_code,    ~container_code, ~start_year, ~end_year,
    "HKG-1842-2025", "CHN-1950-2025", 1997L,       2025L
  )
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(rows, edges)
  )
  rows$reporter_code[[1]] <- "345"
  testthat::expect_error(
    whep:::.check_fishstat_containment(rows, edges),
    class = "whep_fishstat_double_count"
  )
  # Outside the edge's years the two are separate territories.
  rows$year <- 1990L
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(rows, edges)
  )
})

testthat::test_that("the CBS reader refuses held rows by name", {
  pin <- data.table::data.table(
    Year = c(1990L, 1991L),
    `Reporter Code` = "583",
    `Area Code` = 145L,
    `Polity Code` = c(NA, "FSM-1991-2025"),
    `Coverage Status` = c("polity_not_live", "adopted"),
    `Item Code` = 2763L,
    Element = "Import quantity",
    Value = c(5, 6),
    Unit = "tonnes"
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(pin)
    },
    .package = "whep"
  )
  testthat::expect_warning(
    out <- whep:::.read_fishstat_trade(),
    class = "whep_fishstat_unadopted"
  )
  testthat::expect_equal(out$year, 1991L)
  testthat::expect_equal(out$value, 6)
})

testthat::test_that("a pin without the coverage column reads as before", {
  pin <- data.table::data.table(
    Year = 2010L,
    `Area Code` = 196L,
    `Item Code` = 2763L,
    Element = "Export quantity",
    Value = 4,
    Unit = "tonnes"
  )
  testthat::expect_identical(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    pin
  )
})

testthat::test_that("the coverage summary names held reporters", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    583L,                      "I",                    1976L,   2,
    583L,                      "E",                    1977L,   3,
    690L,                      "I",                    2010L,   1
  )
  testthat::expect_warning(
    pin <- .prepare_fixture(rows),
    class = "whep_fishstat_unresolved"
  )
  coverage <- whep:::.fishstat_trade_coverage(pin)
  held <- dplyr::filter(coverage, .data$`Coverage Status` != "adopted")
  testthat::expect_equal(held$`Reporter Code`, "583")
  testthat::expect_equal(c(held$first_year, held$last_year), c(1976L, 1977L))
  testthat::expect_equal(held$tonnes, 5)
})

testthat::test_that("data.table inputs, as the script reads them, give a tibble", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    690L,                      "I",                    2010L,   1
  )
  pin <- whep:::.prepare_fishstat_trade(
    data.table::as.data.table(.fishstat_trade_raw(rows)),
    data.table::as.data.table(.fishstat_commodities()),
    data.table::as.data.table(.fishstat_countries()),
    data.table::as.data.table(.fishstat_bridge())
  )
  testthat::expect_s3_class(pin, "tbl_df")
  testthat::expect_false(data.table::is.data.table(pin))
})

.fishstat_coverage_pin <- function() {
  data.table::data.table(
    Year = 1991L,
    `Reporter Code` = "583",
    `Area Code` = 145L,
    `Polity Code` = "FSM-1991-2025",
    `Coverage Status` = "adopted",
    `Item Code` = 2763L,
    Element = "Import quantity",
    Value = 6,
    Unit = "tonnes"
  )
}

testthat::test_that("coverage metadata cannot silently discard malformed rows", {
  pin <- .fishstat_coverage_pin()
  pin[["Coverage Status"]] <- NA_character_
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
  pin[["Coverage Status"]] <- "adoptted"
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
  pin <- .fishstat_coverage_pin()
  pin[["Reporter Code"]] <- NULL
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
})

testthat::test_that("adopted coverage requires its recorded polity identity", {
  pin <- .fishstat_coverage_pin()
  pin[["Polity Code"]] <- NA_character_
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
  pin[["Polity Code"]] <- ""
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
  pin[["Polity Code"]] <- " \t "
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
  pin[["Polity Code"]] <- NULL
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(data.table::copy(pin)),
    class = "whep_fishstat_invalid_coverage"
  )
})

testthat::test_that("a declared coverage schema can represent an empty pin", {
  pin <- .fishstat_coverage_pin()[0]
  testthat::expect_no_error(out <- whep:::.fishstat_adopted_rows(pin))
  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_true(all(c("Year", "Value", "Unit") %in% names(out)))
})

testthat::test_that("FishStat post-ingest helpers run purely on polity_code with parity", {
  # Pure polity_code rows (zero area_code column): live, pre-start, and unknown.
  pol_rows <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~year, ~item_cbs_code, ~flow, ~value,
    "690",          "SYC-1903-2025", 2010L, 2763L,          "I",   100,
    "583",          "FSM-1978-2025", 1977L, 2763L,          "I",   5,
    "583",          "FSM-1978-2025", 1978L, 2763L,          "I",   6,
    "736",          "SUD-1956-2011", 1990L, 2763L,          "I",   7,
    "999",          NA_character_,   2010L, 2763L,          "I",   2
  )

  resolved <- whep:::.fishstat_resolve_polities(pol_rows)
  testthat::expect_false("area_code" %in% names(resolved))
  testthat::expect_equal(
    resolved$coverage_status,
    c("adopted", "polity_not_live", "adopted", "adopted", "area_unresolved")
  )
  testthat::expect_true(is.na(resolved$polity_code[2]))
  testthat::expect_equal(resolved$polity_code[3], "FSM-1978-2025")

  # Pin assembly + coverage summary without Area Code column.
  pol_pin <- whep:::.fishstat_trade_pin_rows(resolved)
  testthat::expect_false("Area Code" %in% names(pol_pin))
  testthat::expect_equal(sum(pol_pin$Value), sum(pol_rows$value))

  cov <- whep:::.fishstat_trade_coverage(pol_pin)
  testthat::expect_false("Area Code" %in% names(cov))
  testthat::expect_equal(sum(cov$tonnes), sum(pol_rows$value))

  # Adopted rows retain Polity Code when Area Code is absent.
  testthat::expect_warning(
    adopted <- whep:::.fishstat_adopted_rows(data.table::as.data.table(
      pol_pin
    )),
    class = "whep_fishstat_unadopted"
  )
  testthat::expect_false("Area Code" %in% names(adopted))
  testthat::expect_true("Polity Code" %in% names(adopted))
  testthat::expect_equal(sum(adopted$Value), 113)

  # Exact parity against Boundary-1 area_code preparation on same reporters.
  testthat::expect_warning(
    area_pin <- .prepare_fixture(tibble::tribble(
      ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
      690L,                      "I",                    2010L,   100,
      583L,                      "I",                    1977L,   5,
      583L,                      "I",                    1978L,   6,
      736L,                      "I",                    1990L,   7,
      999L,                      "I",                    2010L,   2
    )),
    class = "whep_fishstat_unresolved"
  )
  testthat::expect_equal(
    dplyr::select(
      pol_pin,
      "Year",
      "Reporter Code",
      "Polity Code",
      "Coverage Status",
      "Item Code",
      "Element",
      "Value",
      "Unit"
    ),
    dplyr::select(
      area_pin,
      "Year",
      "Reporter Code",
      "Polity Code",
      "Coverage Status",
      "Item Code",
      "Element",
      "Value",
      "Unit"
    )
  )
})

testthat::test_that("all 11 omitted #1618 territories and blank-ISO3 formers adopt cleanly", {
  countries <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    254L,     69L,         "GUF",      "French Guiana",
    690L,     196L,        "SYC",      "Seychelles",
    776L,     219L,        "TON",      "Tonga",
    226L,     61L,         "GNQ",      "Equatorial Guinea",
    174L,     45L,         "COM",      "Comoros",
    584L,     127L,        "MHL",      "Marshall Islands",
    583L,     145L,        "FSM",      "Micronesia (Federated States of)",
    520L,     148L,        "NRU",      "Nauru",
    798L,     227L,        "TUV",      "Tuvalu",
    64L,      18L,         "BTN",      "Bhutan",
    275L,     299L,        "PSE",      "Palestine",
    230L,     62L,         "",         "Ethiopia PDR [former]",
    736L,     206L,        "   ",      "Sudan [former]",
    585L,     180L,        "PLW",      "Palau",
    654L,     187L,        "SHN",      "Ascension, Saint Helena and Tristan da Cunha",
    376L,     105L,        "ISR",      "Israel"
  )
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    254L,                      "I",                    1995L,   10,
    690L,                      "E",                    1976L,   20,
    776L,                      "I",                    1978L,   30,
    226L,                      "I",                    1980L,   40,
    174L,                      "I",                    1981L,   50,
    584L,                      "E",                    1981L,   60,
    583L,                      "E",                    1988L,   70,
    520L,                      "E",                    1988L,   80,
    798L,                      "E",                    1994L,   90,
    64L,                       "I",                    2005L,   100,
    275L,                      "I",                    2007L,   110,
    230L,                      "I",                    1990L,   120,
    736L,                      "I",                    2011L,   130,
    585L,                      "I",                    1981L,   140,
    654L,                      "E",                    1980L,   150,
    376L,                      "I",                    2007L,   160
  )
  testthat::expect_no_warning(pin <- .prepare_fixture(rows, countries))
  testthat::expect_equal(nrow(pin), nrow(rows))
  testthat::expect_equal(sum(pin$Value), sum(rows$VALUE))
  testthat::expect_true(all(pin$`Coverage Status` == "adopted"))

  expected <- tibble::tribble(
    ~`Reporter Code`, ~expected_area, ~expected_polity,
    "254",            69L,            "GUF-1946-2025",
    "690",            196L,           "SYC-1903-2025",
    "776",            219L,           "TON-1800-2025",
    "226",            61L,            "GNQ-1968-2025",
    "174",            45L,            "COM-1975-2025",
    "584",            127L,           "MHL-1874-2025",
    "583",            145L,           "FSM-1978-2025",
    "520",            148L,           "NRU-1888-2025",
    "798",            227L,           "TUV-1800-2025",
    "064",            18L,            "BTN-1800-2025",
    "275",            299L,           "PSE-1948-2025",
    "230",            62L,            "ETH-1952-1993",
    "736",            206L,           "SUD-1956-2011",
    "585",            180L,           "PLW-1953-2025",
    "654",            187L,           "SHN-RA-1938-2025",
    "376",            105L,           "ISR-RA-1967-2025"
  )
  checked <- dplyr::left_join(expected, pin, by = "Reporter Code")
  testthat::expect_equal(checked$`Area Code`, checked$expected_area)
  testthat::expect_equal(checked$`Polity Code`, checked$expected_polity)
})

testthat::test_that("Ethiopia 1991-1993 transition holds 231 in 1992 with loud diagnostic", {
  countries <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    230L,     62L,         "",         "Ethiopia PDR [former]",
    231L,     238L,        "ETH",      "Ethiopia"
  )
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    230L,                      "I",                    1991L,   6,
    230L,                      "I",                    1992L,   0,
    231L,                      "I",                    1992L,   27,
    231L,                      "I",                    1993L,   15
  )
  testthat::expect_warning(
    pin <- .prepare_fixture(rows, countries),
    class = "whep_fishstat_unresolved"
  )
  testthat::expect_equal(.status_of(pin, "230", 1991L), "adopted")
  testthat::expect_equal(.status_of(pin, "230", 1992L), "adopted")
  testthat::expect_equal(.status_of(pin, "231", 1992L), "polity_not_live")
  testthat::expect_equal(.status_of(pin, "231", 1993L), "adopted")
  testthat::expect_equal(
    pin |>
      dplyr::filter(.data$`Reporter Code` == "231", .data$Year == 1993L) |>
      dplyr::pull("Polity Code"),
    "ETH-1993-2025"
  )
})

testthat::test_that("blank-ISO3 reporter without FAOSTAT identifier resolves via canonical label", {
  countries <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    690L,     NA_integer_, "",         "Seychelles",
    999L,     NA_integer_, "",         "Unknown Territory"
  )
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    690L,                      "I",                    2010L,   12,
    999L,                      "I",                    2010L,   4
  )
  testthat::expect_warning(
    pin <- .prepare_fixture(rows, countries),
    class = "whep_fishstat_unresolved"
  )
  testthat::expect_equal(.status_of(pin, "690", 2010L), "adopted")
  testthat::expect_equal(
    pin |>
      dplyr::filter(.data$`Reporter Code` == "690") |>
      dplyr::pull("Polity Code"),
    "SYC-1903-2025"
  )
  testthat::expect_equal(.status_of(pin, "999", 2010L), "area_unresolved")
})

testthat::test_that("legacy adapter drops held_scope NA-item bridge rows instead of emitting NA items", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    ~COMMODITY.FAO_CODE,       ~MEASURE,
    690L,                      "I",                    2010L,   10,
    "034.1.1.1.10",            "Q_tpw",
    690L,                      "I",                    2010L,   99,
    "291.1.5.10",              "Q_tpw"
  )
  commodities <- tibble::tribble(
    ~Code,          ~ISSCAAP,
    "034.1.1.1.10", 35L,
    "291.1.5.10",   82L
  )
  bridge <- tibble::tribble(
    ~isscaap_group, ~item_cbs_code, ~classification_status,
    35L,            2763L,          "classified",
    82L,            NA_integer_,    "held_scope"
  )
  testthat::expect_no_warning(
    pin <- whep:::.prepare_fishstat_trade(
      rows,
      commodities,
      .fishstat_countries(),
      bridge
    )
  )
  testthat::expect_false(anyNA(pin$`Item Code`))
  testthat::expect_equal(pin$`Item Code`, 2763L)
  testthat::expect_equal(pin$Value, 10)
})

testthat::test_that("containment guard catches transitive multi-hop nesting (Policy 12 & 13)", {
  rows <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~year, ~value, ~coverage_status,
    "901",          "SUB-1900-2025", 2010L, 1,      "adopted",
    "903",          "TOP-1900-2025", 2010L, 5,      "adopted"
  )
  edges <- tibble::tribble(
    ~member_code,    ~container_code, ~start_year, ~end_year,
    "SUB-1900-2025", "MID-1900-2025", 1900L,       2025L,
    "MID-1900-2025", "TOP-1900-2025", 1900L,       2025L
  )
  testthat::expect_error(
    whep:::.check_fishstat_containment(rows, edges),
    class = "whep_fishstat_double_count"
  )
  # Non-overlapping edge intervals do not form a live transitive containment.
  disjoint_edges <- tibble::tribble(
    ~member_code,    ~container_code, ~start_year, ~end_year,
    "SUB-1900-2025", "MID-1900-2025", 1900L,       2000L,
    "MID-1900-2025", "TOP-1900-2025", 2000L,       2025L
  )
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(rows, disjoint_edges)
  )
})

testthat::test_that("unresolved diagnostic handles finished Title-Case candidate tables", {
  candidate <- tibble::tribble(
    ~Year, ~`Reporter Code`, ~`Area Code`, ~`Polity Code`,   ~`Coverage Status`, ~Value,
    1992L, "231",            238L,         NA_character_,    "polity_not_live",  27,
    1993L, "231",            238L,         "ETH-1993-2025",  "adopted",          15
  )
  testthat::expect_warning(
    whep:::.warn_fishstat_unresolved(candidate),
    class = "whep_fishstat_unresolved"
  )
  testthat::expect_no_warning(
    whep:::.warn_fishstat_unresolved(
      dplyr::filter(candidate, .data$`Coverage Status` == "adopted")
    )
  )
})

testthat::test_that("FishStat helpers preserve restricted provenance, empty tables, and no selfref", {
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    690L,                      "I",                    2010L,   100,
    690L,                      "E",                    2010L,   25
  )
  r_trade <- whep::whep_carry_access(
    .fishstat_trade_raw(rows),
    tibble::tibble(data_access = "restricted")
  )
  pin <- whep:::.prepare_fishstat_trade(
    r_trade,
    .fishstat_commodities(),
    .fishstat_countries(),
    .fishstat_bridge()
  )
  testthat::expect_identical(whep::whep_data_access(pin), "restricted")
  testthat::expect_null(attr(pin, ".internal.selfref"))

  cov <- whep:::.fishstat_trade_coverage(pin)
  testthat::expect_identical(whep::whep_data_access(cov), "restricted")
  testthat::expect_null(attr(cov, ".internal.selfref"))

  adopted <- whep:::.fishstat_adopted_rows(pin)
  testthat::expect_identical(whep::whep_data_access(adopted), "restricted")

  # Empty inputs return 0-row typed tibbles cleanly.
  empty_pin <- whep:::.prepare_fishstat_trade(
    .fishstat_trade_raw(rows)[0L, ],
    .fishstat_commodities(),
    .fishstat_countries(),
    .fishstat_bridge()
  )
  testthat::expect_s3_class(empty_pin, "tbl_df")
  testthat::expect_equal(nrow(empty_pin), 0L)
  testthat::expect_null(attr(empty_pin, ".internal.selfref"))

  empty_cov <- whep:::.fishstat_trade_coverage(empty_pin)
  testthat::expect_s3_class(empty_cov, "tbl_df")
  testthat::expect_equal(nrow(empty_cov), 0L)
  testthat::expect_null(attr(empty_cov, ".internal.selfref"))
})

# ---- Offline invariants & edge cases ----------------------------------------

testthat::test_that("FishStat trade filters measures/flows and conserves import/export sums", {
  raw <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    ~MEASURE,                  ~COMMODITY.FAO_CODE,
    690L,                      "I",                    2010L,   10.5,
    "Q_tpw",                   "034.1.1.1.10",
    690L,                      "I",                    2010L,   4.5,
    "Q_tpw",                   "034.1.1.1.20",
    690L,                      "E",                    2010L,   7.25,
    "Q_tpw",                   "034.1.1.1.10",
    690L,                      "E",                    2010L,   0,
    "Q_tpw",                   "034.1.1.1.20",
    # Non-tonnes measures, non-I/E flows, and unmapped commodities drop out.
    690L,                      "I",                    2010L,   999,
    "V_usd",                   "034.1.1.1.10",
    690L,                      "I",                    2010L,   888,
    "Q_tlw",                   "034.1.1.1.10",
    690L,                      "R",                    2010L,   777,
    "Q_tpw",                   "034.1.1.1.10",
    690L,                      NA_character_,          2010L,   666,
    "Q_tpw",                   "034.1.1.1.10",
    690L,                      "I",                    2010L,   555,
    NA_character_,             "034.1.1.1.10",
    690L,                      "I",                    2010L,   444,
    "Q_tpw",                   "UNMAPPED"
  )
  commodities <- tibble::tribble(
    ~Code,          ~ISSCAAP,
    "034.1.1.1.10", 35L,
    "034.1.1.1.20", 35L
  )
  pin <- whep:::.prepare_fishstat_trade(
    raw,
    commodities,
    .fishstat_countries(),
    .fishstat_bridge()
  )

  testthat::expect_identical(nrow(pin), 2L)
  testthat::expect_identical(unique(pin$Unit), "tonnes")
  testthat::expect_equal(
    pin$Value[pin$Element == "Import quantity"],
    15
  )
  testthat::expect_equal(
    pin$Value[pin$Element == "Export quantity"],
    7.25
  )
})

testthat::test_that("FishStat item join rejects duplicate keys, deduplicates exact bridge rows, and propagates access", {
  tr_base <- tibble::tibble(
    COUNTRY_REPORTER.UN_CODE = 690L,
    TRADE_FLOW.ALPHA_CODE = "I",
    PERIOD = 2010L,
    VALUE = 12,
    MEASURE = "Q_tpw",
    COMMODITY.FAO_CODE = "034.1"
  )
  cm_dup <- tibble::tibble(Code = c("034.1", "034.1"), ISSCAAP = c(35L, 36L))
  br_two <- tibble::tibble(
    isscaap_group = c(35L, 36L),
    item_cbs_code = c(2763L, 2764L)
  )
  testthat::expect_error(
    whep:::.fishstat_trade_items(tr_base, cm_dup, br_two),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  br_conflict <- tibble::tibble(
    isscaap_group = c(35L, 35L),
    item_cbs_code = c(2763L, 2764L)
  )
  cm_one <- tibble::tibble(Code = "034.1", ISSCAAP = 35L)
  testthat::expect_error(
    whep:::.fishstat_trade_items(tr_base, cm_one, br_conflict),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  # Identical duplicate bridge rows deduplicate cleanly.
  br_exact_dup <- tibble::tibble(
    isscaap_group = c(35L, 35L),
    item_cbs_code = c(2763L, 2763L)
  )
  ok <- whep:::.fishstat_trade_items(tr_base, cm_one, br_exact_dup)
  testthat::expect_identical(nrow(ok), 1L)
  testthat::expect_identical(ok$item_cbs_code, 2763L)

  # Integer commodity codes take the non-character match path cleanly.
  tr_int <- dplyr::mutate(tr_base, COMMODITY.FAO_CODE = 3401L)
  cm_int <- tibble::tibble(Code = 3401L, ISSCAAP = 35L)
  ok_int <- whep:::.fishstat_trade_items(tr_int, cm_int, .fishstat_bridge())
  testthat::expect_identical(nrow(ok_int), 1L)
  testthat::expect_identical(ok_int$fao_code, 3401L)

  # Restricted provenance propagates from commodities, bridge, or countries alone.
  cm_res <- whep::whep_carry_access(
    cm_one,
    tibble::tibble(data_access = "restricted")
  )
  br_res <- whep::whep_carry_access(
    .fishstat_bridge(),
    tibble::tibble(data_access = "restricted")
  )
  ct_res <- whep::whep_carry_access(
    .fishstat_countries(),
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.fishstat_trade_items(tr_base, cm_res, .fishstat_bridge())
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.fishstat_trade_items(tr_base, cm_one, br_res)
    ),
    "restricted"
  )
  pin_ct <- whep:::.prepare_fishstat_trade(
    tr_base,
    cm_one,
    ct_res,
    .fishstat_bridge()
  )
  testthat::expect_identical(whep::whep_data_access(pin_ct), "restricted")
})

testthat::test_that("FishStat handles all 3 overrides, warn_unresolved = FALSE, whitespace, and NA year", {
  countries <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    531L,     286L,        "  CUW ",   "Curacao",
    728L,     290L,        " SSD ",    "South Sudan",
    729L,     298L,        "SDN",      "Sudan",
    231L,     238L,        "ETH",      "Ethiopia",
    690L,     NA_integer_, "",         "  Seychelles  "
  )
  rows <- tibble::tribble(
    ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
    531L,                      "I",                    2015L,   1,
    728L,                      "I",                    2015L,   2,
    729L,                      "E",                    2015L,   3,
    231L,                      "I",                    1992L,   4,
    690L,                      "I",                    2010L,   5
  )

  # warn_unresolved = FALSE suppresses diagnostic while keeping exact labels.
  testthat::expect_no_warning(
    pin_quiet <- whep:::.prepare_fishstat_trade(
      .fishstat_trade_raw(rows),
      .fishstat_commodities(),
      countries,
      .fishstat_bridge(),
      warn_unresolved = FALSE
    )
  )
  testthat::expect_equal(
    pin_quiet$`Area Code`[pin_quiet$`Reporter Code` == "531"],
    279L
  )
  testthat::expect_equal(
    pin_quiet$`Area Code`[pin_quiet$`Reporter Code` == "728"],
    277L
  )
  testthat::expect_equal(
    pin_quiet$`Area Code`[pin_quiet$`Reporter Code` == "729"],
    276L
  )
  # Known area outside its live span (ETH 238 in 1992) stays polity_not_live
  # even with Name_En = "Ethiopia" present.
  testthat::expect_identical(
    .status_of(pin_quiet, "231", 1992L),
    "polity_not_live"
  )
  # Blank-ISO3, NA-Identifier reporter resolves via trimmed Name_En.
  testthat::expect_identical(.status_of(pin_quiet, "690", 2010L), "adopted")

  # Missing Name_En column sets reporter_name = NA_character_ cleanly.
  ct_no_name <- dplyr::select(countries, -"Name_En")
  ra <- whep:::.fishstat_reporter_areas(ct_no_name, "531")
  testthat::expect_true(is.na(ra$reporter_name))

  # NA year with valid area_code leaves polity_code NA and polity_not_live.
  na_yr <- tibble::tibble(
    reporter_code = "690",
    area_code = 196L,
    year = NA_integer_,
    value = 10,
    flow = "I",
    item_cbs_code = 2763L
  )
  res_na <- whep:::.fishstat_resolve_polities(na_yr)
  testthat::expect_true(is.na(res_na$polity_code))
  testthat::expect_identical(res_na$coverage_status, "polity_not_live")
})

testthat::test_that("inclusion and overlap guards enforce exact year boundaries and zero/NA rules", {
  # Year boundaries: Mayotte (175, from 2011), Luxembourg (442, to 1999),
  # Curacao (531, to 2010), South Sudan (728, to 2011), Anguilla (660, open).
  ok_rows <- tibble::tribble(
    ~reporter_code, ~year, ~value,
    "175",          2010L, 5,
    "442",          2000L, 5,
    "531",          2011L, 5,
    "728",          2012L, 5,
    "660",          2010L, 0,
    "492",          2010L, NA_real_
  )
  testthat::expect_no_error(whep:::.check_fishstat_inclusions(ok_rows))

  bad_cases <- list(
    tibble::tibble(reporter_code = "175", year = 2011L, value = 1),
    tibble::tibble(reporter_code = "442", year = 1999L, value = 1),
    tibble::tibble(reporter_code = "531", year = 2010L, value = 1),
    tibble::tibble(reporter_code = "728", year = 2011L, value = -2),
    tibble::tibble(reporter_code = "660", year = 1980L, value = 1),
    tibble::tibble(reporter_code = "492", year = 2020L, value = 1)
  )
  for (case in bad_cases) {
    testthat::expect_error(
      whep:::.check_fishstat_inclusions(case),
      class = "whep_fishstat_double_count"
    )
  }

  # Same reporter with multiple rows, or two reporters in different years, or
  # unadopted rows must not trigger false polity overlap.
  ok_ov <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~year, ~value, ~coverage_status,
    "690",          "SYC-1903-2025", 2010L, 10,     "adopted",
    "690",          "SYC-1903-2025", 2010L, 20,     "adopted",
    "691",          "SYC-1903-2025", 2011L, 5,      "adopted",
    "691",          "SYC-1903-2025", 2010L, 5,      "polity_not_live"
  )
  testthat::expect_no_error(whep:::.check_fishstat_polity_overlap(ok_ov))
})

testthat::test_that("containment guard enforces half-open intervals, 3-hop intersections, exclusions, and cycle termination", {
  # 3-hop chain A -> B -> C -> D with intersection [1980, 2005).
  edges_3 <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "A-1900",     "B-1900",        1900L,       2010L,
    "B-1900",     "C-1900",        1950L,       2020L,
    "C-1900",     "D-1900",        1980L,       2005L
  )
  mk_pair <- function(yr) {
    tibble::tribble(
      ~reporter_code, ~polity_code, ~year, ~value, ~coverage_status,
      "901",          "A-1900",     yr,    1,      "adopted",
      "904",          "D-1900",     yr,    2,      "adopted"
    )
  }
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(mk_pair(1979L), edges_3)
  )
  testthat::expect_error(
    whep:::.check_fishstat_containment(mk_pair(1980L), edges_3),
    class = "whep_fishstat_double_count"
  )
  testthat::expect_error(
    whep:::.check_fishstat_containment(mk_pair(2004L), edges_3),
    class = "whep_fishstat_double_count"
  )
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(mk_pair(2005L), edges_3)
  )

  # Empty containment table passes cleanly.
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(mk_pair(2000L), edges_3[0L, ])
  )

  # All 3 FAO-excluded China pairs (HKG 344, MAC 446, TWN 158) are allowed.
  excl_rows <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~year, ~value, ~coverage_status,
    "344",          "HKG-1842-2025", 2010L, 1,      "adopted",
    "446",          "MAC-1849-2025", 2010L, 2,      "adopted",
    "158",          "TWN-1949-2025", 2010L, 3,      "adopted",
    "156",          "CHN-1950-2025", 2010L, 9,      "adopted"
  )
  excl_edges <- tibble::tribble(
    ~member_code,    ~container_code, ~start_year, ~end_year,
    "HKG-1842-2025", "CHN-1950-2025", 1997L,       2025L,
    "MAC-1849-2025", "CHN-1950-2025", 1999L,       2025L,
    "TWN-1949-2025", "CHN-1950-2025", 1950L,       2025L
  )
  testthat::expect_no_error(
    whep:::.check_fishstat_containment(excl_rows, excl_edges)
  )

  # Cyclic containment graph terminates without infinite loop or self-edges.
  cyc <- tibble::tribble(
    ~member_polity, ~container_polity, ~start_year, ~end_year,
    "X",            "Y",               1900L,       2000L,
    "Y",            "X",               1900L,       2000L
  )
  closed <- whep:::.fishstat_transitive_edges(cyc)
  testthat::expect_identical(nrow(closed), 2L)
  testthat::expect_true(all(closed$member_polity != closed$container_polity))
})

testthat::test_that("adopted-rows gate blocks unconverted candidates, keeps caller DT immutable, and coverage conserves totals", {
  # Candidate markers must abort with whep_fishstat_unconverted.
  for (marker in c("Artifact Type", "Weight Basis", "Source Measure")) {
    cand <- .fishstat_coverage_pin()
    cand[[marker]] <- "net_product_weight"
    testthat::expect_error(
      whep:::.fishstat_adopted_rows(cand),
      class = "whep_fishstat_unconverted"
    )
  }

  # Caller data.table is not mutated in place.
  caller_dt <- data.table::rbindlist(list(
    .fishstat_coverage_pin(),
    data.table::data.table(
      Year = 1977L,
      `Reporter Code` = "583",
      `Area Code` = 145L,
      `Polity Code` = NA_character_,
      `Coverage Status` = "polity_not_live",
      `Item Code` = 2763L,
      Element = "Import quantity",
      Value = 4,
      Unit = "tonnes"
    )
  ))
  snap <- data.table::copy(caller_dt)
  testthat::expect_warning(
    out <- whep:::.fishstat_adopted_rows(caller_dt),
    class = "whep_fishstat_unadopted"
  )
  testthat::expect_identical(caller_dt, snap)
  testthat::expect_identical(nrow(out), 1L)

  # All-held pin warns and returns 0-row table with expected columns.
  all_held <- caller_dt[2L]
  testthat::expect_warning(
    out_zero <- whep:::.fishstat_adopted_rows(all_held),
    class = "whep_fishstat_unadopted"
  )
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_true(all(
    c("Year", "Area Code", "Value") %in% names(out_zero)
  ))

  # Coverage summary conserves tonnes & rows and sorts deterministically.
  cov <- whep:::.fishstat_trade_coverage(caller_dt)
  testthat::expect_equal(sum(cov$tonnes), sum(caller_dt$Value))
  testthat::expect_identical(sum(cov$rows), nrow(caller_dt))
  testthat::expect_true(all(cov$first_year <= cov$last_year))
  testthat::expect_identical(
    cov$`Coverage Status`,
    c("adopted", "polity_not_live")
  )
})

# ---- Regression tests for mechanical fixes ----------------------------------

testthat::test_that(".fishstat_polity_status follows DA-24 succession end_year exclusivity", {
  rows <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~year,       ~value,
    "230",          "ETH-1952-1993", 1992L,       10,
    "230",          "ETH-1952-1993", 1993L,       10,
    "643",          "RUS-1991-2014", 2014L,       10,
    "276",          "DEU-1949-1990", 1990L,       10,
    "231",          "ETH-1993-2025", 2025L,       10,
    "643",          "RUS-2014-2025", 2025L,       10,
    "231",          "ETH-1993-2025", NA_integer_, 10
  )
  res <- whep:::.fishstat_polity_status(rows)
  testthat::expect_identical(
    res$coverage_status,
    c(
      "adopted",
      "polity_not_live",
      "polity_not_live",
      "polity_not_live",
      "adopted",
      "adopted",
      "polity_not_live"
    )
  )
  testthat::expect_true(all(is.na(res$polity_code[c(2L, 3L, 4L, 7L)])))
  testthat::expect_identical(
    res$polity_code[c(1L, 5L, 6L)],
    c("ETH-1952-1993", "ETH-1993-2025", "RUS-2014-2025")
  )

  # Direct parity with Boundary-1 add_polity_code() on ETH-1952-1993 in 1993.
  b1 <- whep::add_polity_code(
    tibble::tibble(area_code = 62L, year = 1993L),
    backcast_anchor = -Inf
  )
  testthat::expect_identical(b1$mapping_status, "out_of_span")
  testthat::expect_identical(res$coverage_status[[2L]], "polity_not_live")

  # 0-row input works cleanly.
  empty_res <- whep:::.fishstat_polity_status(rows[0L, ])
  testthat::expect_identical(nrow(empty_res), 0L)
})

testthat::test_that(".fishstat_trade_coverage handles legacy pins without Coverage Status", {
  leg <- tibble::tribble(
    ~Year, ~`Area Code`, ~`Item Code`, ~Element,          ~Value, ~Unit,
    2010L, 196L,         2763L,        "Import quantity", 10,     "tonnes",
    2011L, 196L,         2763L,        "Export quantity", 5,      "tonnes",
    2010L, 68L,          2763L,        "Import quantity", 50,     "tonnes"
  )
  cov <- whep:::.fishstat_trade_coverage(leg)
  testthat::expect_s3_class(cov, "tbl_df")
  testthat::expect_null(attr(cov, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(cov$`Area Code`, c(68L, 196L))
  testthat::expect_equal(cov$tonnes, c(50, 15))
  testthat::expect_identical(cov$rows, c(1L, 2L))
  testthat::expect_equal(sum(cov$tonnes), sum(leg$Value))

  leg_res <- whep::whep_carry_access(
    leg,
    tibble::tibble(data_access = "restricted")
  )
  cov_res <- whep:::.fishstat_trade_coverage(leg_res)
  testthat::expect_identical(whep::whep_data_access(cov_res), "restricted")
})

testthat::test_that(".fishstat_resolve_reporters preserves restricted provenance on join fallback", {
  c_res <- whep::whep_carry_access(
    tibble::tibble(
      UN_Code = 690L,
      Identifier = 196L,
      ISO3_Code = "SYC",
      Name_En = "Seychelles"
    ),
    tibble::tibble(data_access = "restricted")
  )
  r_in <- tibble::tibble(
    reporter_code = "690",
    year = 2010L,
    value = 10,
    flow = "I",
    item_cbs_code = 2763L,
    reporter_name = "old"
  )
  out <- whep:::.fishstat_resolve_reporters(r_in, c_res)
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_s3_class(out, "whep_restricted_tbl")
})

testthat::test_that("NA UN reporter codes stay NA_character_ and never format to literal ' NA'", {
  tr <- tibble::tibble(
    COUNTRY_REPORTER.UN_CODE = c(690L, NA_integer_),
    TRADE_FLOW.ALPHA_CODE = c("I", "I"),
    PERIOD = c(2010L, 2010L),
    VALUE = c(10, 5),
    MEASURE = c("Q_tpw", "Q_tpw"),
    COMMODITY.FAO_CODE = c("034", "034")
  )
  comm <- tibble::tibble(Code = "034", ISSCAAP = 35L)
  bridge <- tibble::tibble(isscaap_group = 35L, item_cbs_code = 2763L)

  items <- whep:::.fishstat_trade_items(tr, comm, bridge)
  testthat::expect_identical(items$reporter_code, c("690", NA_character_))

  # 0-row trade returns character(0), not logical(0).
  items_0 <- whep:::.fishstat_trade_items(tr[0L, ], comm, bridge)
  testthat::expect_identical(items_0$reporter_code, character())

  # NA UN_Code in countries never formats to " NA" or matches NA in trade.
  ct_na <- tibble::tribble(
    ~UN_Code,    ~Identifier, ~ISO3_Code,
    690L,        196L,        "SYC",
    NA_integer_, 196L,        "SYC"
  )
  ra_lit <- whep:::.fishstat_reporter_areas(ct_na, " NA")
  testthat::expect_identical(nrow(ra_lit), 0L)
  ra_na <- whep:::.fishstat_reporter_areas(ct_na, c("690", NA_character_))
  testthat::expect_identical(ra_na$reporter_code, "690")

  testthat::expect_error(
    whep:::.prepare_fishstat_trade(tr, comm, ct_na, bridge),
    "does not carry"
  )
})

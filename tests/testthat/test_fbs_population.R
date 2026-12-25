# Tests for read_fbs_population(): the FAOSTAT Food Balance Sheet population,
# the one population source WHEP has that is not keyed on a present-day ISO3
# and so can reach a dissolved reporting area (#862, #787).

# The pins' own long FAOSTAT layout. Real `faostat-fbs-old` values (thousands)
# for area 186 Serbia and Montenegro, the territory neither ISO3-keyed source
# reaches, plus Spain as a control, one non-population item that must not be
# counted as one, and one FAOSTAT regional aggregate that must be dropped.
.fbsp_old <- function() {
  tibble::tribble(
    ~`Area Code`, ~Area,                   ~`Item Code`, ~`Element Code`, ~Year,  ~Value,
    186L,         "Serbia and Montenegro", 2501L,        511L,            1992L,  10429,
    186L,         "Serbia and Montenegro", 2501L,        511L,            2000L,  10801,
    186L,         "Serbia and Montenegro", 2501L,        511L,            2005L,  10471,
    203L,         "Spain",                 2501L,        511L,            2000L,  40283,
    203L,         "Spain",                 2501L,        511L,            2010L,  46071,
    203L,         "Spain",                 2901L,        664L,            2000L,  3350,
    5000L,        "World",                 2501L,        511L,            2000L,  6143494
  )
}

# The China block, real `faostat-fbs-old` values (thousands) for 2000: the four
# areas that report separately and the aggregate over them. Area 351 is
# numbered below 5000 and DOES land on a `polity_area_code` of its own, so a
# filter on the bucket alone admitted it beside its own members (#939). Kept out
# of `.fbsp_old()` because area 41 alone is over a billion people, which is what
# the `World` assertion there uses as its tell.
.fbsp_china <- function() {
  tibble::tribble(
    ~`Area Code`, ~Area,                  ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    41L,          "China, mainland",      2501L,        511L,            2000L, 1280429,
    96L,          "China, Hong Kong SAR", 2501L,        511L,            2000L, 6835,
    128L,         "China, Macao SAR",     2501L,        511L,            2000L, 432,
    214L,         "China, Taiwan",        2501L,        511L,            2000L, 21935,
    351L,         "China",                2501L,        511L,            2000L, 1309631
  )
}

.fbsp_new <- function() {
  tibble::tribble(
    ~`Area Code`, ~Area,   ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         "Spain", 2501L,        511L,            2010L, 46840.47,
    203L,         "Spain", 2501L,        511L,            2020L, 47363.80
  )
}

.fbsp_read <- function(...) {
  suppressMessages(
    whep::read_fbs_population(
      data = list(fbs_old = .fbsp_old(), fbs_new = .fbsp_new()),
      ...
    )
  )
}

testthat::test_that("the example fixture matches the documented contract", {
  out <- whep::read_fbs_population(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_true(
    all(
      c("year", "polity_code", "population", "source_pop") %in% names(out)
    )
  )
  testthat::expect_false("area_code" %in% names(out))
  # The reporting polity metadata columns are part of the contract (#424, #1674).
  testthat::expect_true(
    all(
      c(
        "reporting_polity_code",
        "reporting_polity_name",
        "reporting_polity_has_geometry"
      ) %in%
        names(out)
    )
  )
})

testthat::test_that("thousands become persons", {
  # The single conversion the whole reader exists to get right: both pins
  # publish item 2501 in thousands.
  out <- .fbsp_read()
  scg <- dplyr::filter(
    out,
    .data$polity_code == "SCG-XK-1999-2006",
    .data$year == 2000L
  )
  testthat::expect_equal(scg$population, 10801000)
})

testthat::test_that("area 186 is covered for exactly its reporting years", {
  # This is #862: the `gdp-population` pin stops YUG at 1991 and starts
  # SRB/MNE at 2006, and UN WPP has no SCG record ever, so 1992-2005 has no
  # denominator at all. FAOSTAT is keyed on the reporting area, so it does.
  out <- .fbsp_read()
  scg <- dplyr::filter(
    out,
    .data$polity_code %in% c("SCG-1992-2006", "SCG-XK-1999-2006")
  )
  testthat::expect_setequal(scg$year, c(1992L, 2000L, 2005L))
  testthat::expect_equal(unique(scg$source_pop), "FAOSTAT FBS old")
})

testthat::test_that("only the population item and element are read", {
  # Item 2901 element 664 is kcal/capita/day in the same pin. Reading it as a
  # population would put a three-digit denominator under a country's food.
  out <- .fbsp_read()
  esp <- dplyr::filter(
    out,
    .data$polity_code == "ESP-1800-2025",
    .data$year == 2000L
  )
  testthat::expect_equal(nrow(esp), 1L)
  testthat::expect_equal(esp$population, 40283000)
})

testthat::test_that("FAOSTAT's own aggregates are dropped", {
  # `World` (5000) resolves to no polity. Summed into a denominator it would
  # double count every country in the file.
  out <- .fbsp_read()
  testthat::expect_false(anyNA(out$polity_code))
  testthat::expect_false(any(out$population > 1e9))
})

testthat::test_that("the newer pin wins an overlapping year", {
  # 2010 is in both, at different values, because the two vintages differ.
  # `faostat-fbs-new` has to win, matching the order the same two pins get on
  # the food side, or a per-capita ratio mixes two vintages of one year.
  out <- .fbsp_read()
  esp <- dplyr::filter(
    out,
    .data$polity_code == "ESP-1800-2025",
    .data$year == 2010L
  )
  testthat::expect_equal(nrow(esp), 1L)
  testthat::expect_equal(esp$population, 46840470)
  testthat::expect_equal(esp$source_pop, "FAOSTAT FBS new")
})

testthat::test_that("years filters both pins", {
  out <- .fbsp_read(years = 2000L)
  testthat::expect_equal(unique(out$year), 2000L)
})

testthat::test_that("a table missing a required column aborts", {
  testthat::expect_error(
    suppressMessages(
      whep::read_fbs_population(
        data = list(
          fbs_old = dplyr::select(.fbsp_old(), -"Value"),
          fbs_new = .fbsp_new()
        )
      )
    ),
    regexp = "Value"
  )
})

testthat::test_that("an aggregate with a bucket but no polity is dropped", {
  # #939. Area 351 "China" is FAOSTAT's aggregate over 41, 96, 128 and 214. It
  # is numbered below 5000, so the `>= 5000` reasoning this reader documented
  # does not reach it, and it resolves to `polity_area_code` 351 with
  # `polity_code` NA -- the crosswalk marks it "unmapped". Filtering on the
  # bucket alone therefore kept it, and read_population()'s FBS fill then added
  # it beside its four members in every year 1961-2023.
  out <- suppressMessages(
    whep::read_fbs_population(
      data = list(fbs_old = .fbsp_china(), fbs_new = .fbsp_new())
    )
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(
    dplyr::filter(out, .data$year == 2000L)$polity_code,
    c("CHN-1950-2025", "HKG-1898-2025", "MAC-1800-2025", "TWN-1945-2025")
  )
  # The invariant, not a hand-picked equality: what is left sums to EXACTLY the
  # aggregate the dropped row carried, so dropping it removes a duplicate
  # rather than a territory. It holds on the real pins too: exactly in 64 of
  # the 67 raw (area, year) rows, and off by ten persons in the other three
  # (2015, 2016 and 2020 in `faostat-fbs-new`, which publishes the item in
  # thousands), a maximum of 7e-7 per cent.
  testthat::expect_equal(
    sum(dplyr::filter(out, .data$year == 2000L)$population),
    1309631 * 1000
  )
})

testthat::test_that("the dropped aggregate is named, not dropped in silence", {
  testthat::expect_message(
    whep::read_fbs_population(
      data = list(fbs_old = .fbsp_china(), fbs_new = .fbsp_new())
    ),
    "351"
  )
  # And an input with no such aggregate says nothing about one.
  testthat::expect_equal(
    nrow(
      dplyr::filter(
        whep::add_polity_code(
          tibble::tibble(area_code = c(41L, 203L), year = c(2000L, 2000L))
        ),
        !is.na(.data$polity_area_code),
        is.na(.data$polity_code)
      )
    ),
    0L
  )
  testthat::expect_null(
    whep:::.fbs_pop_report_aggregates(
      whep::add_polity_code(
        tibble::tibble(area_code = 203L, year = 2000L)
      )
    )
  )
})

testthat::test_that("an input with no population rows returns no rows", {
  empty <- dplyr::filter(.fbsp_old(), .data$`Item Code` == 2901L)
  out <- suppressMessages(
    whep::read_fbs_population(
      data = list(fbs_old = empty, fbs_new = dplyr::filter(.fbsp_new(), FALSE))
    )
  )
  testthat::expect_equal(nrow(out), 0L)
})

testthat::test_that("read_fbs_population resolves native polity_code and prefers new per polity", {
  out <- .fbsp_read()
  testthat::expect_true("polity_code" %in% names(out))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(
    dplyr::filter(
      out,
      .data$source_pop == "FAOSTAT FBS old",
      .data$year != 2000L
    )$polity_code,
    c("SCG-1992-2006", "SCG-XK-1999-2006")
  )
  testthat::expect_equal(
    dplyr::filter(
      out,
      .data$polity_code == "ESP-1800-2025",
      .data$year == 2010L
    )$population,
    46840470
  )

  # Pure polity_code-only deduplication in .fbs_pop_prefer_new() carries zero
  # area_code and matches legacy area_code deduplication identically.
  stacked_pol <- tibble::tribble(
    ~year, ~polity_code,    ~population, ~source_rank,
    2010L, "ESP-1800-2025", 46071000,    2L,
    2010L, "ESP-1800-2025", 46840470,    1L,
    2000L, "ESP-1800-2025", 40283000,    2L
  )
  stacked_area <- tibble::tribble(
    ~year, ~area_code, ~population, ~source_rank,
    2010L, 203L,       46071000,    2L,
    2010L, 203L,       46840470,    1L,
    2000L, 203L,       40283000,    2L
  )
  pref_pol <- whep:::.fbs_pop_prefer_new(stacked_pol)
  pref_area <- whep:::.fbs_pop_prefer_new(stacked_area)
  testthat::expect_false("area_code" %in% names(pref_pol))
  testthat::expect_equal(
    dplyr::arrange(pref_pol, .data$year)$population,
    dplyr::arrange(pref_area, .data$year)$population
  )
  testthat::expect_equal(
    dplyr::arrange(pref_pol, .data$year)$polity_code,
    dplyr::arrange(pref_area, .data$year)$polity_code
  )
})

testthat::test_that("read_fbs_population preserves dt immutability, NA ranks, and access", {
  dt_old <- data.table::as.data.table(.fbsp_old())
  dt_new <- data.table::as.data.table(.fbsp_new())
  snap_old <- serialize(dt_old, NULL)
  snap_new <- serialize(dt_new, NULL)
  out_dt <- suppressMessages(
    whep::read_fbs_population(data = list(fbs_old = dt_old, fbs_new = dt_new))
  )
  testthat::expect_identical(serialize(dt_old, NULL), snap_old)
  testthat::expect_identical(serialize(dt_new, NULL), snap_new)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  snap_out <- serialize(out_dt, NULL)
  data.table::setorderv(dt_old, "Value")
  testthat::expect_identical(serialize(out_dt, NULL), snap_out)

  # NA source_rank rows are excluded in .fbs_pop_prefer_new()
  na_rank <- tibble::tribble(
    ~year, ~polity_code,    ~population, ~source_rank,
    2010L, "ESP-1800-2025", 46071000,    NA_integer_,
    2010L, "ESP-1800-2025", 46840470,    1L
  )
  pref_na <- whep:::.fbs_pop_prefer_new(na_rank)
  testthat::expect_identical(nrow(pref_na), 1L)
  testthat::expect_equal(pref_na$population, 46840470)

  # Restricted provenance propagation
  r_old <- whep::whep_carry_access(
    .fbsp_old(),
    tibble::tibble(data_access = "restricted")
  )
  r_out <- suppressMessages(
    whep::read_fbs_population(
      data = list(fbs_old = r_old, fbs_new = .fbsp_new())
    )
  )
  testthat::expect_s3_class(r_out, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_out), "restricted")
})

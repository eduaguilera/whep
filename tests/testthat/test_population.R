# Tests for read_population().

.popf_raw <- function() {
  tibble::tribble(
    ~Year,
    ~area,
    ~area_code,
    ~pop,
    2010L,
    "Spain",
    "ESP",
    46.6,
    2010L,
    "Germany",
    "DEU",
    81.8,
    2010L,
    "Ethiopia",
    "ETH",
    87.6,
    2010L,
    "Sudan",
    "SDN",
    35.0,
    2010L,
    "Africa Other",
    "RAFR",
    0.2,
    2011L,
    "Spain",
    "ESP",
    46.7
  )
}

# The rows of the real `gdp-population` pin for 2015 whose ISO3 codes share an
# `area_code` with another, plus Spain as an unfolded control and one regional
# residual. Real pin values (thousands), so the folded totals this fixture
# produces are the ones a real read_population(years = 2015L) prints: 999 =
# 28,278,673 and 206 = 49,365,472.
.popf_folded <- function() {
  tibble::tribble(
    ~Year, ~area,               ~area_code, ~pop,
    2015L, "Spain",             "ESP",      46431.344,
    2015L, "Sudan",             "SDN",      38171.172,
    2015L, "South Sudan",       "SSD",      11194.300,
    2015L, "Syria",             "SYR",      19205.178,
    2015L, "North Macedonia",   "MKD",      2107.965,
    2015L, "Palestine",         "PSE",      4484.615,
    2015L, "Eswatini",          "SWZ",      1133.941,
    2015L, "Equatorial Guinea", "GNQ",      1346.974,
    2015L, "Africa Other",      "RAFR",     2498.894
  )
}

testthat::test_that("the example fixture matches the documented contract", {
  out <- whep::read_population(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  # The polity columns are part of the contract now, not an extra: `read_population()`
  # resolves ISO3 to a numeric `area_code` and carries a `year`, so it is an area-keyed
  # export with a year and #424 requires it to say which polity each row belongs to.
  # `expect_named()` is exact, so it has to name them -- and asserting the exact set is
  # the point: a silently dropped polity column should fail here.
  testthat::expect_named(
    out,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "population",
      "method_territory_overlap"
    )
  )
  testthat::expect_true(all(out$population > 0))
  testthat::expect_type(out$polity_code, "character")
  testthat::expect_false("area_code" %in% names(out))
  # Populated, not merely present.
  testthat::expect_false(anyNA(out$polity_code))
  testthat::expect_false(anyNA(out$reporting_polity_code))
})

testthat::test_that("ISO3 becomes a polity code and thousands persons", {
  testthat::expect_message(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw())
    ),
    "no .*polity_code"
  )
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw())
    )
  )
  esp <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(esp$population, 46600)
  deu <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "DEU-1990-2025"
  )
  testthat::expect_equal(deu$population, 81800)
})

testthat::test_that("historical twin ISO3 codes resolve to one polity each", {
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw())
    )
  )
  testthat::expect_equal(
    sum(out$polity_code == "ETH-1993-2025" & out$year == 2010L),
    1L
  )
  testthat::expect_equal(
    sum(out$polity_code == "SUD-1956-2011" & out$year == 2010L),
    1L
  )
  testthat::expect_false(any(
    out$polity_code %in% c("ETH-1952-1993", "SDN-2011-2025")
  ))
})

testthat::test_that("regional residual aggregates are dropped and reported", {
  testthat::expect_message(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw())
    ),
    "RAFR"
  )
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw())
    )
  )
  testthat::expect_false(anyNA(out$polity_code))
  # The residual's 200 people are gone, so the total is countries-only.
  testthat::expect_equal(sum(out$population[out$year == 2010L]), 251000)
})

testthat::test_that("years filter the result", {
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      years = 2011L,
      data = list(gdp_population = .popf_raw())
    )
  )
  testthat::expect_setequal(out$year, 2011L)
  testthat::expect_equal(nrow(out), 1L)
})

testthat::test_that("missing required columns abort", {
  testthat::expect_error(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = tibble::tibble(x = 1))
    ),
    "gdp_population"
  )
})

# ---- The many-to-one fold onto aggregate buckets ---------------------------
#
# `area_code` is `polity_area_code`, a bucket rather than an identity, so these
# tests pin the aggregation BY VALUE: it has to read as deliberate, and a change
# to which ISO3 codes land on 999 or 206 has to fail something (#482).

testthat::test_that("read_population keeps unfolded territories as separate rows", {
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_folded())
    )
  )
  testthat::expect_equal(nrow(out), 8L)
  testthat::expect_setequal(
    out$polity_code,
    c(
      "GNQ-1968-2025",
      "MKD-1991-2025",
      "ESP-1800-2025",
      "SWZ-1894-2025",
      "SYR-1967-2025",
      "SDN-2011-2025",
      "SSD-2011-2025",
      "PSE-1948-2025"
    )
  )
  testthat::expect_equal(sum(out$population), 28278673 + 49365472 + 46431344)
  # Zero folded cells when every area is unfolded.
  parsed <- whep:::.pop_parse(.popf_folded(), NULL)
  testthat::expect_equal(nrow(whep:::.pop_folded_cells(parsed)), 0L)
  testthat::expect_null(whep:::.pop_report_folded(parsed))
})

# ---- The areas the denominator never covers --------------------------------
#
# The fold above is the small half of #543. The large half is coverage: the pin
# reaches 190 of the 256 area codes the crosswalk resolves, and both per-capita
# consumers inner-join this table, so an uncovered area is missing from their
# output rather than wrong in it. These pin the report that says so.

# Two polities the real pin does not cover (Bhutan, Comoros), one it does
# (Spain), and Bhutan appearing in two years so the polity-year count cannot
# be confused with the polity count.
.popf_agg <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~protein_t,
    2010L, "BTN-1800-2025", 30,
    2010L, "COM-1975-2025", 20,
    2010L, "ESP-1800-2025", 950,
    2011L, "BTN-1800-2025", 10
  )
}

.popf_denominator <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 46431344
  )
}

testthat::test_that("areas with no denominator are named, not dropped silently", {
  testthat::expect_warning(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    ),
    "Bhutan \\(BTN-1800-2025, 2 polity-years\\)"
  )
  testthat::expect_warning(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    ),
    "Comoros \\(COM-1975-2025, 1 polity-year\\)"
  )
  # Three area-years over two areas: counting areas alone would say 2, and the
  # 2011 Bhutan row is a separate loss.
  testthat::expect_warning(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    ),
    "2 areas .* 3 area-years"
  )
})

testthat::test_that("the share is of the quantity in range, not of the world", {
  dropped <- suppressWarnings(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    )
  )
  # Heaviest first, one row per polity, keyed on polity_code and never on a label.
  testthat::expect_equal(
    dropped$polity_code,
    c("BTN-1800-2025", "COM-1975-2025")
  )
  testthat::expect_equal(dropped$mass, c(40, 20))
  testthat::expect_equal(dropped$area_years, c(2L, 1L))
  # 60 of the 1010 protein tonnes in range = 5.94%, the number the message
  # quotes. Measuring it against world population instead is what let a 19%
  # loss read as 0.07% (#543).
  testthat::expect_warning(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    ),
    "5\\.94"
  )
})

testthat::test_that("the coverage warning names the source that reaches more", {
  # #862: area 186 Serbia and Montenegro carries the most food of any area with
  # no denominator on the pin alone, and only the FBS fill reaches it. The
  # warning is the one place a user meets the gap, so it has to say which
  # composition it was read with, not only that the gap is there.
  testthat::expect_warning(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    ),
    "population_source = \"pin\""
  )
})

testthat::test_that("a fully covered denominator says nothing", {
  covered <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "BTN-1800-2025", 750000,
    2010L, "COM-1975-2025", 700000,
    2010L, "ESP-1800-2025", 46431344,
    2011L, "BTN-1800-2025", 755000
  )
  testthat::expect_silent(
    out <- whep:::.warn_missing_population(
      .popf_agg(),
      covered,
      "protein_t",
      "food protein"
    )
  )
  testthat::expect_equal(nrow(out), 0L)
})

testthat::test_that("the coverage warning can be switched off", {
  withr::local_options(whep.warn_missing_population = FALSE)
  testthat::expect_silent(
    whep:::.warn_missing_population(
      .popf_agg(),
      .popf_denominator(),
      "protein_t",
      "food protein"
    )
  )
})

testthat::test_that("unfolded Sudan and South Sudan report zero folded cells", {
  pre <- tibble::tribble(
    ~Year, ~area_code, ~pop,
    2005L, "SDN",      33.0,
    2005L, "ESP",      43.0,
    2015L, "SDN",      38.0,
    2015L, "SSD",      11.0,
    2015L, "ESP",      46.0
  )
  cells <- whep:::.pop_folded_cells(whep:::.pop_parse(pre, NULL))
  testthat::expect_equal(nrow(cells), 0L)
})

# ---- population_source: the UN WPP fallback (#644) --------------------------

.popf_wpp <- function() {
  tibble::tribble(
    ~year, ~area_code, ~iso3c, ~population,
    2010L, 203L,       "ESP",  46000000,
    2010L, 18L,        "BTN",  701633,
    2010L, 45L,        "COM",  654839
  )
}

testthat::test_that("population_source = 'pin' reaches neither fill", {
  # The pin-only table stays reproducible. Readers that error prove neither
  # fill is reached.
  testthat::local_mocked_bindings(
    read_wpp_population = function(...) stop("WPP must not be read"),
    read_fbs_population = function(...) stop("FBS must not be read")
  )
  out <- suppressMessages(
    whep::read_population(
      data = list(gdp_population = .popf_raw()),
      population_source = "pin"
    )
  )
  testthat::expect_false(any(
    out$polity_code %in% c("BTN-1800-2025", "COM-1975-2025")
  ))
  testthat::expect_equal(unique(out$source_pop), "pin")
})

testthat::test_that("the fallback fills areas the pin never covers", {
  out <- suppressMessages(
    whep::read_population(
      data = list(gdp_population = .popf_raw(), wpp_population = .popf_wpp()),
      population_source = "pin_wpp_fallback"
    )
  )
  filled <- dplyr::filter(
    out,
    .data$polity_code %in% c("BTN-1800-2025", "COM-1975-2025")
  )
  testthat::expect_setequal(
    filled$polity_code,
    c("BTN-1800-2025", "COM-1975-2025")
  )
  testthat::expect_equal(unique(filled$source_pop), "UN WPP 2024")
  testthat::expect_equal(
    dplyr::filter(filled, .data$polity_code == "BTN-1800-2025")$population,
    701633
  )
})

testthat::test_that("the fallback never overwrites a pin row", {
  # Spain is in both, at different values. The pin has to win, or turning the
  # fallback on would silently move a published denominator.
  out <- suppressMessages(
    whep::read_population(
      data = list(gdp_population = .popf_raw(), wpp_population = .popf_wpp()),
      population_source = "pin_wpp_fallback"
    )
  )
  esp <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(nrow(esp), 1L)
  testthat::expect_equal(esp$population, 46600)
  testthat::expect_equal(esp$source_pop, "pin")
})

testthat::test_that("the pin's own Source_pop vocabulary is carried", {
  raw <- dplyr::mutate(
    .popf_raw(),
    Source_pop = ifelse(
      .data$area_code == "ESP",
      "Original",
      "Linear
      interpolation"
    )
  )
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = raw)
    )
  )
  esp <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(esp$source_pop, "Original")
})

testthat::test_that("unfolded Sudan and South Sudan each keep their own source_pop", {
  raw <- tibble::tribble(
    ~Year, ~area,         ~area_code, ~pop,  ~Source_pop,
    2015L, "Sudan",       "SDN",      38171, "Original",
    2015L, "South Sudan", "SSD",      11194, "Linear interpolation"
  )
  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = raw)
    )
  )
  testthat::expect_equal(
    out$source_pop[out$polity_code == "SDN-2011-2025"],
    "Original"
  )
  testthat::expect_equal(
    out$source_pop[out$polity_code == "SSD-2011-2025"],
    "Linear interpolation"
  )
})

testthat::test_that("an unknown population_source is rejected", {
  testthat::expect_error(
    whep::read_population(
      data = list(gdp_population = .popf_raw()),
      population_source = "wpp"
    ),
    "arg_match|must be one of|wpp"
  )
})

# ---- population_source: the FAOSTAT FBS fallback (#862) ---------------------

# A read_fbs_population() output. Real `faostat-fbs-old` values for area 186
# Serbia and Montenegro, which neither the pin nor UN WPP can reach, plus Spain
# at a DIFFERENT value from the pin so the precedence is testable.
.popf_fbs <- function() {
  tibble::tribble(
    ~year, ~area_code, ~population, ~source_pop,
    2000L, 186L,       10801000,    "FAOSTAT FBS old",
    2010L, 203L,       46840470,    "FAOSTAT FBS new",
    2010L, 151L,       201000,      "FAOSTAT FBS old"
  )
}

testthat::test_that("the FBS fill is not reached unless it is asked for", {
  # Nothing published may move by default. An injected FBS table carrying
  # areas the pin lacks proves neither of the two other sources reaches it.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = .popf_raw(),
        wpp_population = .popf_wpp(),
        fbs_population = .popf_fbs()
      ),
      population_source = "pin_wpp_fallback"
    )
  )
  testthat::expect_false(any(
    out$polity_code %in% c("SCG-XK-1999-2006", "ANT-1961-2010")
  ))
})

testthat::test_that("the FBS fill closes the dissolved-federation areas", {
  # #862 and #787: area 186 Serbia and Montenegro and area 151 Netherlands
  # Antilles carry commodity-balance food and have no denominator, because both
  # other sources are keyed on a present-day ISO3 that no longer names them.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = .popf_raw(),
        wpp_population = .popf_wpp(),
        fbs_population = .popf_fbs()
      ),
      population_source = "pin_wpp_fbs_fallback"
    )
  )
  filled <- dplyr::filter(
    out,
    .data$polity_code %in% c("SCG-XK-1999-2006", "ANT-1961-2010")
  )
  testthat::expect_setequal(
    filled$polity_code,
    c("SCG-XK-1999-2006", "ANT-1961-2010")
  )
  testthat::expect_equal(unique(filled$source_pop), "FAOSTAT FBS")
  testthat::expect_equal(
    dplyr::filter(filled, .data$polity_code == "SCG-XK-1999-2006")$population,
    10801000
  )
})

testthat::test_that("the FBS fill never overwrites a pin or WPP row", {
  # Spain is in the pin and in the FBS table at different values, and Bhutan is
  # in WPP and could be in neither. Turning the fill on must be incapable of
  # moving a denominator that was already published.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = .popf_raw(),
        wpp_population = .popf_wpp(),
        fbs_population = dplyr::bind_rows(
          .popf_fbs(),
          tibble::tibble(
            year = 2010L,
            area_code = 18L,
            population = 1,
            source_pop = "FAOSTAT FBS old"
          )
        )
      ),
      population_source = "pin_wpp_fbs_fallback"
    )
  )
  esp <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(esp$population, 46600)
  testthat::expect_equal(esp$source_pop, "pin")
  btn <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "BTN-1800-2025"
  )
  testthat::expect_equal(btn$population, 701633)
  testthat::expect_equal(btn$source_pop, "UN WPP 2024")
})

testthat::test_that("the default composes the pin, then WPP, then FBS", {
  # #1133: the default fills what the pin lacks from UN WPP and then from the
  # FAOSTAT Food Balance Sheets, and moves no value the pin already carries.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = .popf_raw(),
        wpp_population = .popf_wpp(),
        fbs_population = .popf_fbs()
      )
    )
  )
  testthat::expect_setequal(
    unique(out$source_pop),
    c("pin", "UN WPP 2024", "FAOSTAT FBS")
  )
  testthat::expect_true(all(
    c(
      "BTN-1800-2025",
      "COM-1975-2025",
      "SCG-XK-1999-2006",
      "ANT-1961-2010"
    ) %in%
      out$polity_code
  ))
  esp <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(esp$population, 46600)
  testthat::expect_equal(esp$source_pop, "pin")
})

testthat::test_that("the WPP fill stops at WPP's last estimate year", {
  # UN WPP 2024 publishes estimates to 2023 and medium-variant projections from
  # 2024 to 2100 in the same file. A projection is not a measured population,
  # and nothing in WHEP has a numerator past 2023, so a fill row past it is
  # either a denominator with no numerator or a 2100-inclusive world sum
  # (#1133).
  wpp <- dplyr::bind_rows(
    .popf_wpp(),
    tibble::tribble(
      ~year, ~area_code, ~iso3c, ~population,
      2023L, 18L,        "BTN",  786385,
      2024L, 18L,        "BTN",  791524,
      2100L, 18L,        "BTN",  637000
    )
  )
  out <- suppressMessages(
    whep::read_population(
      data = list(gdp_population = .popf_raw(), wpp_population = wpp),
      population_source = "pin_wpp_fallback"
    )
  )
  btn <- dplyr::filter(out, .data$polity_code == "BTN-1800-2025")
  testthat::expect_setequal(btn$year, c(2010L, 2023L))
  testthat::expect_lte(max(out$year), 2023L)
  testthat::expect_message(
    whep::read_population(
      data = list(gdp_population = .popf_raw(), wpp_population = wpp),
      population_source = "pin_wpp_fallback"
    ),
    "projection"
  )
})

testthat::test_that("pin_fbs_fallback fills from FAOSTAT and never reads WPP", {
  # The FAO-only composition: pin, then FAOSTAT FBS, skipping UN WPP. A WPP
  # reader that errors proves it is not reached.
  testthat::local_mocked_bindings(
    read_wpp_population = function(...) stop("WPP must not be read")
  )
  out <- suppressMessages(
    whep::read_population(
      data = list(gdp_population = .popf_raw(), fbs_population = .popf_fbs()),
      population_source = "pin_fbs_fallback"
    )
  )
  filled <- dplyr::filter(
    out,
    .data$polity_code %in% c("SCG-XK-1999-2006", "ANT-1961-2010")
  )
  testthat::expect_setequal(
    filled$polity_code,
    c("SCG-XK-1999-2006", "ANT-1961-2010")
  )
  testthat::expect_equal(unique(filled$source_pop), "FAOSTAT FBS")
  testthat::expect_false(any(
    out$polity_code %in% c("BTN-1800-2025", "COM-1975-2025")
  ))
  esp <- dplyr::filter(
    out,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(esp$population, 46600)
  testthat::expect_equal(esp$source_pop, "pin")
})

# ---- Two codes, one territory (#939) ---------------------------------------
#
# Neither fill can overwrite a key the previous source already has, and that is
# verifiable bitwise on the real pins. It does not make the composed table
# duplicate-free: two DIFFERENT area codes can name the same ground in the same
# year, and an anti-join on `(year, area_code)` cannot see it. These pin the
# guard that can, on the three real shapes -- one inside the pin itself, one
# created by the UN WPP fill, one by the FAOSTAT FBS fill.

# Real `gdp-population` values (thousands) for 1961. The pin carries `CSK`
# 1850-1992 AND `CZE` 1850-2021, so Czechia is reported inside Czechoslovakia
# for 143 years by the DEFAULT source, with no fill involved. `SUN` is the
# federation the WPP fill duplicates; Spain is the control that overlaps
# nothing.
.popf_overlap <- function() {
  tibble::tribble(
    ~Year, ~area,            ~area_code, ~pop,
    1961L, "Czechoslovakia", "CSK",      13755.489,
    1961L, "Czechia",        "CZE",      9570.406,
    1961L, "USSR",           "SUN",      214456.648,
    1961L, "Spain",          "ESP",      30711.868
  )
}

# A read_wpp_population() output for the same year: the real WPP 2024 figure for
# Russia in 1961, a successor state the pin has no row for at all, so the fill
# adds it beside the pin's USSR row.
.popf_wpp_successor <- function() {
  tibble::tribble(
    ~year, ~area_code, ~iso3c, ~population,
    1961L, 185L,       "RUS",  121604302
  )
}

.popf_overlap_read <- function(...) {
  suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_overlap()),
      ...
    )
  )
}

testthat::test_that("the pin's own federation-inside-federation row goes", {
  # F51 Czechoslovakia and CZE Czechia are both `Original` rows of the same pin
  # in the same year, so this half of the defect is in the DEFAULT source and no
  # fill has to be switched on to reach it.
  out <- .popf_overlap_read()
  testthat::expect_false(any(out$polity_code == "CZE-1993-2025"))
  testthat::expect_setequal(
    out$polity_code,
    c("F51-1947-1993", "ESP-1800-2025", "F228-1945-1991")
  )
  # The federation's own value is untouched; only the duplicate row went.
  testthat::expect_equal(
    dplyr::pull(
      dplyr::filter(out, .data$polity_code == "F51-1947-1993"),
      "population"
    ),
    13755489
  )
})

testthat::test_that("keeping both is what double counts, and it is measured", {
  # `"none"` is the pre-#939 composition. 9,570,406 of the 268,494,411 persons
  # in the year is 3.56%, which is what the warning has to quote: the guard is
  # only worth having if the number it removes is the number it reports.
  out <- suppressWarnings(.popf_overlap_read(territory_overlap = "none"))
  testthat::expect_true(all(
    c("F51-1947-1993", "CZE-1993-2025") %in% out$polity_code
  ))
  testthat::expect_equal(sum(out$population), 268494411)
  testthat::expect_warning(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_overlap()),
      territory_overlap = "none"
    ),
    "double counts"
  )
  testthat::expect_warning(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_overlap()),
      territory_overlap = "none"
    ),
    "3\\.56"
  )
})

testthat::test_that("the overlap is named, not resolved in silence", {
  testthat::expect_message(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_overlap())
    ),
    "Czechoslovakia.*F51-1947-1993, 1961-1961\\) over CZE-1993-2025"
  )
  testthat::expect_message(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_overlap())
    ),
    "Kept the federation"
  )
})

testthat::test_that("the successors branch drops the federation instead", {
  # The alternative the maintainer may prefer, and the reason it is not the
  # default: F51 covers Slovakia as well as Czechia, so keeping CZE and dropping
  # F51 removes Slovakia's people from the year rather than de-duplicating
  # anything -- 13,755,489 persons out instead of 9,570,406.
  out <- .popf_overlap_read(territory_overlap = "successors")
  testthat::expect_false(any(out$polity_code == "F51-1947-1993"))
  testthat::expect_true(any(out$polity_code == "CZE-1993-2025"))
  testthat::expect_equal(sum(out$population), 254738922)
})

testthat::test_that("the WPP fill cannot add a successor beside its federation", {
  # Russia has no pin row in 1961 at all, so the anti-join lets it in beside
  # the pin's USSR: same ground, two codes, both summed. This is the half of
  # the defect that made the real 1961 world sum 8.2% high.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = .popf_overlap(),
        wpp_population = .popf_wpp_successor()
      ),
      population_source = "pin_wpp_fallback"
    )
  )
  testthat::expect_false(any(out$polity_code == "RUS-1991-2014"))
  testthat::expect_equal(
    dplyr::pull(
      dplyr::filter(out, .data$polity_code == "F228-1945-1991"),
      "population"
    ),
    214456648
  )
})

testthat::test_that("a FAOSTAT-routed part stands in for its parent (#1306)", {
  # Since the whep-polities d45990a3 re-sync, area 272 Serbia resolves before
  # 2008 to `SRB-XK-2006-2008`, Serbia without Kosovo, a part upstream routes
  # FAOSTAT to and publishes with no successor or predecessor. Read off the
  # succession relation alone it descends from nothing, so a WPP Serbia row
  # for 1970 sat beside the pin's Yugoslavia and both were summed. Its
  # containing polity `SRB-2006-2008` does descend from the Yugoslav SFR.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = tibble::tribble(
          ~Year, ~area,          ~area_code, ~pop,
          1970L, "Yugoslav SFR", "YUG",      20371.302
        ),
        wpp_population = tibble::tribble(
          ~year, ~area_code, ~iso3c, ~population,
          1970L, 272L,       "SRB",  7324429
        )
      ),
      population_source = "pin_wpp_fallback"
    )
  )
  testthat::expect_setequal(out$polity_code, "F248-1947-1991")
  testthat::expect_equal(sum(out$population), 20371302)
  testthat::expect_equal(
    whep:::.routed_part_container(
      c(
        "SRB-XK-2006-2008",
        "ISR-RA-1967-2025",
        "ISR-RA-1967-2025",
        "ESP-1800-2025"
      ),
      c(1970L, 1970L, 1990L, 1990L)
    ),
    c("SRB-2006-2008", "ISR-1967-1979", "ISR-1979-2025", "ESP-1800-2025")
  )
})

testthat::test_that("the FBS fill cannot stack a federation on WPP's parts", {
  # 1992-2005 is where the two fills meet: the FBS fill supplies Serbia and
  # Montenegro (the row #862 wants) while the WPP fill has already supplied
  # Serbia and Montenegro separately for the same years. All three describe
  # the same ground.
  out <- suppressMessages(
    whep::read_population(
      data = list(
        gdp_population = tibble::tribble(
          ~Year, ~area,   ~area_code, ~pop,
          2000L, "Spain", "ESP",      40283
        ),
        wpp_population = tibble::tribble(
          ~year, ~area_code, ~iso3c, ~population,
          2000L, 272L,       "SRB",  7694604,
          2000L, 273L,       "MNE",  634195
        ),
        fbs_population = tibble::tribble(
          ~year, ~area_code, ~population, ~source_pop,
          2000L, 186L,       10801000,    "FAOSTAT FBS old"
        )
      ),
      population_source = "pin_wpp_fbs_fallback"
    )
  )
  testthat::expect_setequal(
    out$polity_code,
    c("SCG-XK-1999-2006", "ESP-1800-2025")
  )
  testthat::expect_equal(
    dplyr::pull(
      dplyr::filter(out, .data$polity_code == "SCG-XK-1999-2006"),
      "population"
    ),
    10801000
  )
})

testthat::test_that("a table with no overlap is left alone and says nothing", {
  # The branch that must not fire. Every area in this fixture is disjoint from
  # every other, so the guard has to be a no-op and emit no message of its own.
  before <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw()),
      territory_overlap = "none"
    )
  )
  # No overlap, so `"none"` does not warn either: the warning is the duplicate's
  # and not the mode's.
  testthat::expect_no_warning(suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw()),
      territory_overlap = "none"
    )
  ))
  after <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw())
    )
  )
  testthat::expect_equal(
    dplyr::select(after, -"method_territory_overlap"),
    dplyr::select(before, -"method_territory_overlap")
  )
  testthat::expect_equal(nrow(whep:::.pop_overlap_pairs(after)), 0L)
  testthat::expect_null(
    whep:::.pop_report_overlaps(after, whep:::.pop_overlap_pairs(after), "none")
  )
})

testthat::test_that("the chosen treatment is recorded in the output", {
  out <- .popf_overlap_read(territory_overlap = "successors")
  testthat::expect_equal(unique(out$method_territory_overlap), "successors")
  testthat::expect_equal(
    unique(.popf_overlap_read()$method_territory_overlap),
    "federation"
  )
})

testthat::test_that("an unknown territory_overlap is rejected", {
  testthat::expect_error(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = .popf_raw()),
      territory_overlap = "drop"
    ),
    "arg_match|must be one of|drop"
  )
})


# ---- Pre-1961 & pre-split population conservation under un-fold (#680) ------

testthat::test_that("read_population conserves pre-1961 and pre-split SDN+SSD -> 206 under un-fold", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  raw <- tibble::tribble(
    ~Year, ~area,         ~area_code, ~pop,
    1950L, "Sudan",       "SDN",      6000,
    1950L, "South Sudan", "SSD",      2500,
    2011L, "Sudan",       "SDN",      34000,
    2011L, "South Sudan", "SSD",      10000,
    2012L, "Sudan",       "SDN",      35000,
    2012L, "South Sudan", "SSD",      10500
  )

  out <- suppressMessages(suppressWarnings(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = raw)
    )
  ))

  # Pre-split (1950 and 2011): SDN + SSD sum identically into SUD-1956-2011.
  y1950 <- dplyr::filter(out, .data$year == 1950L)
  testthat::expect_equal(y1950$polity_code, "SUD-1956-2011")
  testthat::expect_equal(y1950$population, (6000 + 2500) * 1000)

  y2011 <- dplyr::filter(out, .data$year == 2011L)
  testthat::expect_equal(y2011$polity_code, "SUD-1956-2011")
  testthat::expect_equal(y2011$population, (34000 + 10000) * 1000)

  # Post-split (2012): separate SDN and SSD with exact total conservation.
  y2012 <- dplyr::filter(out, .data$year == 2012L) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(y2012$polity_code, c("SDN-2011-2025", "SSD-2011-2025"))
  testthat::expect_equal(y2012$population, c(35000, 10500) * 1000)
  testthat::expect_equal(sum(out$population), sum(raw$pop) * 1000)
})

testthat::test_that("read_population sums WPP pre-split SDN+SSD -> SUD-1956-2011 without duplicate rows", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  pin_empty <- tibble::tribble(
    ~Year, ~area,   ~area_code, ~pop,
    1955L, "Spain", "ESP",      29000
  )
  wpp_raw <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "SDN",      "Country/Area", 1955L, 0L,           5L,          3500,     3500,
    "SSD",      "Country/Area", 1955L, 0L,           5L,          1500,     1500,
    "SDN",      "Country/Area", 2012L, 0L,           5L,          17500,    17500,
    "SSD",      "Country/Area", 2012L, 0L,           5L,          5250,     5250
  )
  wpp_parsed <- suppressWarnings(whep::read_wpp_population(data = wpp_raw))

  out <- suppressMessages(suppressWarnings(
    whep::read_population(
      population_source = "pin_wpp_fallback",
      data = list(gdp_population = pin_empty, wpp_population = wpp_parsed)
    )
  ))

  sud_1955 <- dplyr::filter(
    out,
    .data$year == 1955L,
    .data$polity_code == "SUD-1956-2011"
  )
  testthat::expect_equal(nrow(sud_1955), 1L)
  testthat::expect_equal(sud_1955$population, (7000 + 3000) * 1000)

  sud_2012 <- dplyr::filter(out, .data$year == 2012L) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(
    sud_2012$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(sud_2012$population, c(35000, 10500) * 1000)
})

testthat::test_that("read_population conserves pre-1961 ETH+ERI -> ETH-1952-1993 when bucket 238 is unfolded", {
  unfolded_cw <- data.table::copy(data.table::as.data.table(
    whep::polity_area_crosswalk
  ))
  unfolded_cw[area_code == 62L, polity_area_code := 62L]
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      if (!include_unmapped) {
        return(data.table::copy(unfolded_cw[!is.na(polity_code)]))
      }
      data.table::copy(unfolded_cw)
    },
    .package = "whep"
  )

  raw <- tibble::tribble(
    ~Year, ~area,      ~area_code, ~pop,
    1950L, "Ethiopia", "ETH",      18000,
    1950L, "Eritrea",  "ERI",      1100,
    1992L, "Ethiopia", "ETH",      50000,
    1992L, "Eritrea",  "ERI",      3100,
    1993L, "Ethiopia", "ETH",      52000,
    1993L, "Eritrea",  "ERI",      3200
  )

  out <- suppressMessages(
    whep::read_population(
      population_source = "pin",
      data = list(gdp_population = raw)
    )
  )

  y1950 <- dplyr::filter(out, .data$year == 1950L)
  testthat::expect_equal(y1950$polity_code, "ETH-1952-1993")
  testthat::expect_equal(y1950$population, (18000 + 1100) * 1000)

  y1992 <- dplyr::filter(out, .data$year == 1992L)
  testthat::expect_equal(y1992$polity_code, "ETH-1952-1993")
  testthat::expect_equal(y1992$population, (50000 + 3100) * 1000)

  y1993 <- dplyr::filter(out, .data$year == 1993L) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(y1993$polity_code, c("ERI-1993-2025", "ETH-1993-2025"))
  testthat::expect_equal(y1993$population, c(3200, 52000) * 1000)
  testthat::expect_equal(sum(out$population), sum(raw$pop) * 1000)
})

# ---- Native polity_code-only path & parity (Policy 11, whep#1674) -----------

testthat::test_that("read_population runs natively on polity_code with zero area_code and exact parity", {
  testthat::skip_if_not_installed("pointblank")
  pin_pol <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 46600,
    2010L, "DEU-1990-2025", 81800,
    2010L, "ETH-1993-2025", 87600,
    2010L, "SUD-1956-2011", 35000,
    2011L, "ESP-1800-2025", 46700
  )
  wpp_pol <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 46000000,
    2010L, "BTN-1800-2025", 701633,
    2010L, "COM-1975-2025", 654839
  )
  fbs_pol <- tibble::tribble(
    ~year, ~polity_code,       ~population,
    2000L, "SCG-XK-1999-2006", 10801000,
    2010L, "ESP-1800-2025",    46840470,
    2010L, "ANT-1961-2010",    201000
  )

  out_pol <- suppressMessages(whep::read_population(
    data = list(
      gdp_population = pin_pol,
      wpp_population = wpp_pol,
      fbs_population = fbs_pol
    ),
    population_source = "pin_wpp_fbs_fallback"
  ))
  out_legacy <- suppressMessages(whep::read_population(
    data = list(
      gdp_population = .popf_raw(),
      wpp_population = .popf_wpp(),
      fbs_population = .popf_fbs()
    ),
    population_source = "pin_wpp_fbs_fallback"
  ))

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_false("polity_area_code" %in% names(out_pol))
  pointblank::expect_col_exists(
    out_pol,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "population",
      "source_pop",
      "method_territory_overlap"
    )
  )
  testthat::expect_equal(
    dplyr::select(
      out_pol,
      "year",
      "polity_code",
      "population",
      "source_pop",
      "method_territory_overlap"
    ),
    dplyr::select(
      out_legacy,
      "year",
      "polity_code",
      "population",
      "source_pop",
      "method_territory_overlap"
    )
  )

  # Overlap resolution works natively on polity_code with zero area_code.
  ov_pol <- tibble::tribble(
    ~year, ~polity_code,    ~pop,
    1961L, "F51-1947-1993", 13755.489,
    1961L, "CZE-1993-2025", 9570.406,
    1961L, "F228-1945-1991", 214456.648,
    1961L, "ESP-1800-2025", 30711.868
  )
  ov_wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1961L, "RUS-1991-2014", 121604302
  )
  res_ov_pol <- suppressMessages(whep::read_population(
    data = list(gdp_population = ov_pol, wpp_population = ov_wpp),
    population_source = "pin_wpp_fallback"
  ))
  res_ov_leg <- suppressMessages(whep::read_population(
    data = list(
      gdp_population = .popf_overlap(),
      wpp_population = .popf_wpp_successor()
    ),
    population_source = "pin_wpp_fallback"
  ))
  testthat::expect_false("area_code" %in% names(res_ov_pol))
  testthat::expect_equal(
    dplyr::select(res_ov_pol, "year", "polity_code", "population"),
    dplyr::select(res_ov_leg, "year", "polity_code", "population")
  )

  # Native validation aborts cleanly when year or population columns are absent.
  testthat::expect_error(
    whep::read_population(
      population_source = "pin",
      data = list(
        gdp_population = tibble::tibble(polity_code = "ESP-1800-2025")
      )
    ),
    "year"
  )
  testthat::expect_error(
    whep::read_population(
      population_source = "pin",
      data = list(
        gdp_population = tibble::tibble(
          year = 2010L,
          polity_code = "ESP-1800-2025"
        )
      )
    ),
    "population"
  )
})

testthat::test_that(".warn_missing_population defaults to polity_code with zero area_code", {
  agg_pol <- tibble::tribble(
    ~year, ~polity_code,    ~protein_t,
    2010L, "BTN-1800-2025", 30,
    2010L, "COM-1975-2025", 20,
    2010L, "ESP-1800-2025", 950,
    2011L, "BTN-1800-2025", 10
  )
  pop_pol <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 46431344
  )
  testthat::expect_warning(
    dropped <- whep:::.warn_missing_population(
      agg_pol,
      pop_pol,
      "protein_t",
      "food protein"
    ),
    "BTN-1800-2025, 2 polity-years"
  )
  testthat::expect_false("area_code" %in% names(dropped))
  testthat::expect_equal(
    dropped$polity_code,
    c("BTN-1800-2025", "COM-1975-2025")
  )
  testthat::expect_equal(dropped$mass, c(40, 20))
  testthat::expect_equal(dropped$area_years, c(2L, 1L))
})

# ---- Regression guard: Serbia & Montenegro 1992-2005 (#862) ----------------

testthat::test_that("Serbia and Montenegro 1992-2005 carries continuous FBS denominators across both SCG polities without WPP double-count (#862)", {
  # Mirrors the real pin gap: gdp-population stops YUG at 1991 and starts
  # SRB/MNE at 2006; UN WPP reports SRB and MNE throughout 1991-2006 with no
  # SCG; FAOSTAT FBS supplies area 186 over all 14 years (1992-1998 resolving
  # to SCG-1992-2006, 1999-2005 to SCG-XK-1999-2006).
  yrs_all <- 1991L:2006L
  yrs_scg <- 1992L:2005L
  scg_pops_k <- c(
    10429,
    10584,
    10720,
    10819,
    10875,
    10895,
    10883,
    10849,
    10801,
    10738,
    10662,
    10584,
    10517,
    10471
  )

  gdp_pin <- dplyr::bind_rows(
    tibble::tibble(
      Year = yrs_all,
      area = "Spain",
      area_code = "ESP",
      pop = 40000
    ),
    tibble::tribble(
      ~Year, ~area,        ~area_code, ~pop,
      1991L, "Yugoslavia", "YUG",      26453.750,
      2006L, "Serbia",     "SRB",       7794.792,
      2006L, "Montenegro", "MNE",        632.551
    )
  )
  wpp_raw <- dplyr::bind_rows(
    tibble::tibble(
      year = yrs_all,
      area_code = 272L,
      iso3c = "SRB",
      population = 7694604
    ),
    tibble::tibble(
      year = yrs_all,
      area_code = 273L,
      iso3c = "MNE",
      population = 634195
    )
  )
  fbs_old <- tibble::tibble(
    `Area Code` = 186L,
    Area = "Serbia and Montenegro",
    `Item Code` = 2501L,
    `Element Code` = 511L,
    Year = yrs_scg,
    Value = scg_pops_k
  )
  fbs_new <- tibble::tibble(
    `Area Code` = integer(),
    Area = character(),
    `Item Code` = integer(),
    `Element Code` = integer(),
    Year = integer(),
    Value = numeric()
  )
  fbs_parsed <- suppressMessages(whep::read_fbs_population(
    years = yrs_all,
    data = list(fbs_old = fbs_old, fbs_new = fbs_new)
  ))

  out <- suppressMessages(whep::read_population(
    years = yrs_all,
    data = list(
      gdp_population = gdp_pin,
      wpp_population = wpp_raw,
      fbs_population = fbs_parsed
    )
  ))

  # 1991 keeps Yugoslavia (pin) and drops WPP SRB/MNE.
  y91 <- dplyr::filter(out, .data$year == 1991L)
  testthat::expect_setequal(
    y91$polity_code,
    c("ESP-1800-2025", "F248-1991-1992")
  )

  # 1992-1998: SCG-1992-2006 (7 rows), 1999-2005: SCG-XK-1999-2006 (7 rows),
  # zero WPP SRB/MNE leakage in any of the 14 years.
  scg_win <- dplyr::filter(
    out,
    .data$year %in% yrs_scg,
    .data$polity_code != "ESP-1800-2025"
  ) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(nrow(scg_win), 14L)
  testthat::expect_equal(scg_win$year, yrs_scg)
  testthat::expect_equal(
    scg_win$polity_code,
    c(rep("SCG-1992-2006", 7L), rep("SCG-XK-1999-2006", 7L))
  )
  testthat::expect_equal(scg_win$population, scg_pops_k * 1000)
  testthat::expect_equal(unique(scg_win$source_pop), "FAOSTAT FBS")

  # 2006 transitions cleanly to independent MNE and SRB (pin) with zero SCG.
  y06 <- dplyr::filter(out, .data$year == 2006L)
  testthat::expect_setequal(
    y06$polity_code,
    c("ESP-1800-2025", "MNE-2006-2025", "SRB-XK-2006-2008")
  )
  testthat::expect_equal(
    sum(dplyr::filter(out, .data$year == 2000L)$population),
    40000 * 1000 + 10801 * 1000
  )

  # End-to-end per-capita consumers (build_food_supply & build_n_percapita)
  # cover all 14 SCG polity-years with zero missing-denominator warnings.
  scg_pol_by_yr <- c(rep("SCG-1992-2006", 7L), rep("SCG-XK-1999-2006", 7L))
  cbs_food <- tibble::tibble(
    year = yrs_scg,
    polity_code = scg_pol_by_yr,
    item_cbs_code = 2511L,
    food_t = 1e6
  )
  testthat::expect_no_warning(
    fs <- whep::build_food_supply(
      method = "whep_native",
      data = list(cbs_food = cbs_food, population = out)
    )
  )
  testthat::expect_equal(nrow(fs), 14L)
  testthat::expect_equal(
    dplyr::arrange(fs, .data$year)$polity_code,
    scg_pol_by_yr
  )
  testthat::expect_equal(
    dplyr::arrange(fs, .data$year)$population,
    scg_pops_k * 1000
  )

  n_inputs <- tibble::tibble(
    year = yrs_scg,
    polity_code = scg_pol_by_yr,
    fert_type = "bnf",
    n_input_t = 1e5
  )
  testthat::expect_no_warning(
    npc <- whep::build_n_percapita(n_inputs = n_inputs, population = out)
  )
  testthat::expect_equal(nrow(npc), 14L)
  testthat::expect_equal(
    dplyr::arrange(npc, .data$year)$n_percapita_kg,
    1e5 * 1000 / (scg_pops_k * 1000),
    tolerance = 1e-12
  )
})

# ---- Pin integrity diagnostic (.check_gdp_population_pin, #930) ------------

testthat::test_that(".check_gdp_population_pin flags Moldova-in-YUG, Maddison 2x, summed GDPpc and CZE/CSK overlap (#930)", {
  # Mirrors the verified defects in gdp-population 20260325T085548Z-ec5a9
  # (1990 slice, thousands) alongside FAOSTAT FBS reference totals (persons).
  corrupt_pin <- tibble::tribble(
    ~Year, ~area,            ~area_code, ~pop,       ~GDPpc,  ~pop_Madison, ~GD_pc,
    1990L, "Yugoslav SFR",   "YUG",       26487.416,  81301,   48564.163,    9630.628,
    1990L, "USSR",           "SUN",      285424.550, 155547,  572328.468,   10998.143,
    1990L, "Czechoslovakia", "CSK",       15562.500,  40122,   31144.130,   13569.168,
    1990L, "Czechia",        "CZE",       10301.190,  14178,   10309.514,   14178.000,
    1990L, "Sudan",          "SDN",       21090.892,   1211,   20469.270,    1211.000,
    1990L, "Spain",          "ESP",       38889.892,  19660,   38851.000,   19660.000
  )
  fbs_ref <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1990L, "F248-1947-1991",  22817000,
    1990L, "F228-1945-1991", 289736000,
    1990L, "F51-1947-1993",   15562000,
    1990L, "SUD-1956-2011",   26494000,
    1990L, "ESP-1800-2025",   39203000
  )

  diag_bad <- whep:::.check_gdp_population_pin(
    corrupt_pin,
    reference = fbs_ref,
    years = 1990L
  )

  testthat::expect_false(diag_bad$ok)
  # YUG (+16.1%) and SUD-1956-2011 (-20.4%) breach the 5% reference tolerance;
  # CSK, SUN (-1.5%) and ESP do not.
  testthat::expect_setequal(
    diag_bad$reference_outliers$polity_code,
    c("F248-1947-1991", "SUD-1956-2011")
  )
  yug_row <- dplyr::filter(
    diag_bad$reference_outliers,
    .data$polity_code == "F248-1947-1991"
  )
  testthat::expect_equal(
    yug_row$median_ratio,
    26487416 / 22817000,
    tolerance = 1e-6
  )
  # Maddison ~2x double-count on YUG, SUN and CSK.
  testthat::expect_setequal(
    diag_bad$madison_double_count$area_code,
    c("YUG", "SUN", "CSK")
  )
  # Summed per-capita GDPpc corruption on YUG, SUN and CSK.
  testthat::expect_setequal(
    diag_bad$gdppc_sum_corruption$area_code,
    c("YUG", "SUN", "CSK")
  )
  # Embedded CZE-inside-CSK territorial overlap.
  testthat::expect_equal(nrow(diag_bad$territory_overlaps), 1L)
  testthat::expect_equal(
    diag_bad$territory_overlaps$federation_polity_code,
    "F51-1947-1993"
  )
  testthat::expect_equal(
    diag_bad$territory_overlaps$successor_polity_code,
    "CZE-1993-2025"
  )
})

testthat::test_that(".check_gdp_population_pin passes on a repaired pin fixture and handles optional columns (#930)", {
  # Repaired 1990 slice: Moldova moved from YUG to SUN, SSD included beside SDN
  # so SUD-1956-2011 sums SDN + SSD, CZE dropped in CSK years, Maddison not
  # double-counted, and GDPpc equal to population-weighted GD_pc.
  repaired_pin <- tibble::tribble(
    ~Year, ~area,            ~area_code, ~pop,       ~GDPpc,   ~pop_Madison, ~GD_pc,
    1990L, "Yugoslav SFR",   "YUG",       22007.210,  9000.0,   23016.000,    9000.0,
    1990L, "USSR",           "SUN",      289904.756, 10989.0,  288361.000,   10989.0,
    1990L, "Czechoslovakia", "CSK",       15562.500, 13570.0,   15572.000,   13570.0,
    1990L, "Sudan",          "SDN",       21090.892,  1211.0,   20469.270,    1211.0,
    1990L, "South Sudan",    "SSD",        4750.817,  1211.0,    4750.817,    1211.0,
    1990L, "Spain",          "ESP",       38889.892, 19660.0,   38851.000,   19660.0
  )
  fbs_ref <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1990L, "F248-1947-1991",  22817000,
    1990L, "F228-1945-1991", 289736000,
    1990L, "F51-1947-1993",   15562000,
    1990L, "SUD-1956-2011",   26494000,
    1990L, "ESP-1800-2025",   39203000
  )

  diag_ok <- whep:::.check_gdp_population_pin(
    repaired_pin,
    reference = fbs_ref,
    years = 1990L
  )
  testthat::expect_true(diag_ok$ok)
  testthat::expect_equal(nrow(diag_ok$reference_outliers), 0L)
  testthat::expect_equal(nrow(diag_ok$madison_double_count), 0L)
  testthat::expect_equal(nrow(diag_ok$gdppc_sum_corruption), 0L)
  testthat::expect_equal(nrow(diag_ok$territory_overlaps), 0L)

  # Minimal pin without reference or Maddison/GDPpc columns still runs cleanly.
  minimal_pin <- dplyr::select(repaired_pin, "Year", "area", "area_code", "pop")
  diag_min <- whep:::.check_gdp_population_pin(minimal_pin, years = 1990L)
  testthat::expect_true(diag_min$ok)

  # Missing required columns abort cleanly via .pop_parse() / .check_columns().
  testthat::expect_error(
    whep:::.check_gdp_population_pin(tibble::tibble(x = 1)),
    "gdp_population"
  )
  testthat::expect_error(
    whep:::.check_gdp_population_pin(
      minimal_pin,
      reference = tibble::tibble(year = 1990L)
    ),
    "reference"
  )
})

testthat::test_that("read_population preserves restricted provenance and folded-source parity", {
  pin <- tibble::tribble(
    ~Year, ~area_code, ~pop,  ~Source_pop,
    2010L, "ESP",      46000, "Original",
    2010L, "SDN",      34000, "Original",
    2010L, "SSD",      9000,  "Linear interpolation"
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "FRA-1919-2025", 63000000
  )
  fbs <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ANT-1961-2010", 200000
  )
  pin_res <- whep::whep_carry_access(
    dplyr::mutate(pin, data_access = "restricted")
  )
  out <- suppressMessages(whep::read_population(
    years = 2010L,
    population_source = "pin_wpp_fbs_fallback",
    data = list(
      gdp_population = pin_res,
      wpp_population = wpp,
      fbs_population = fbs
    )
  ))
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  sud <- out[out$polity_code == "SUD-1956-2011", ]
  testthat::expect_equal(sud$population, 43e6)
  testthat::expect_identical(sud$source_pop, "Linear interpolation + Original")

  # Restricted fallback-only input propagates provenance as well.
  wpp_res <- whep::whep_carry_access(
    dplyr::mutate(wpp, data_access = "restricted")
  )
  out_wpp <- suppressMessages(whep::read_population(
    years = 2010L,
    population_source = "pin_wpp_fallback",
    data = list(gdp_population = pin, wpp_population = wpp_res)
  ))
  testthat::expect_identical(whep::whep_data_access(out_wpp), "restricted")
  testthat::expect_null(attr(out_wpp, ".internal.selfref", exact = TRUE))
})

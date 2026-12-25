# WHAT A POLITY RE-SYNC MAY DO TO A BUILD, PINNED WITHOUT BUILDING (whep#444).
#
# `.aggregate_to_polities()` drops every row whose `area_code`/`year` resolves
# to no polity, and it groups by `polity_name` beside `polity_area_code`. So a
# change to the shipped crosswalk moves published quantities through exactly
# two doors:
#
#   1. COVERAGE -- an area-year that used to resolve stops resolving (or
#      starts), so source rows leave or enter the build.
#   2. LABEL SPLIT -- two areas folded into one bucket stop sharing a
#      `polity_name`, so the bucket is emitted as several rows instead of
#      summed into one. That is whep#480, reverted in whep#561:
#      `polity_area_code` was unchanged for all 266 areas and mass conserved,
#      and the build broke anyway.
#
# Neither door is visible to a value-neutrality check, and finding out which
# one a vintage opened used to cost two ~9-minute full-range `get_wide_cbs()`
# builds. Both are decidable from `polity_area_crosswalk` alone, offline, in
# about a second -- so they are decided here.
#
# Both are tripwires: they are meant to fail on a deliberate re-sync, and the
# maintainer is meant to re-state the new expectation rather than delete them.

# The default `build_commodity_balances()` window, which is what the published
# wide CBS covers. `.add_polity_columns_dt()` floors the lookup year at its
# 1961 back-cast anchor, so pre-1961 rows resolve to the 1961 territory.
.resolution_grid <- function(years = 1850:2023) {
  cw <- whep::polity_area_crosswalk
  areas <- sort(unique(stats::na.omit(cw$area_code)))
  grid <- data.table::CJ(area_code = areas, year = years)
  whep:::.add_polity_columns_dt(
    grid,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE
  )
}

testthat::test_that("only the documented unmapped areas fail to resolve", {
  resolved <- .resolution_grid()

  gaps <- resolved[is.na(polity_code), c("area_code", "year"), with = FALSE]

  #   15  Belgium-Luxembourg   -- reports jointly only to 1999.
  #   151 Netherlands Antilles -- dissolved in 2010.
  #   351 China                -- FAOSTAT statistical aggregate.
  #   12 uninhabited / adjustment codes with no polity in whep-polities once
  #       the fabio_row_fold fallback to ROW-1850-2025 is retired (Policy 2).
  unmapped_codes <- c(
    24L,
    30L,
    31L,
    34L,
    92L,
    111L,
    139L,
    152L,
    232L,
    242L,
    252L,
    254L,
    351L
  )
  expected <- rbind(
    data.frame(area_code = 15L, year = 2000:2023),
    data.frame(area_code = 151L, year = 2011:2023),
    expand.grid(area_code = unmapped_codes, year = 1850:2023)
  )

  testthat::expect_setequal(
    paste(gaps$area_code, gaps$year),
    paste(expected$area_code, expected$year)
  )

  # Non-vacuity: the grid really was resolved, not empty.
  testthat::expect_equal(
    sum(!is.na(resolved$polity_code)),
    nrow(resolved) - nrow(expected)
  )
})

testthat::test_that("every area carries one polity name per year, no split buckets", {
  resolved <- .resolution_grid()
  resolved <- resolved[!is.na(polity_area_code)]

  labels <- resolved[,
    list(n_labels = data.table::uniqueN(polity_name)),
    by = c("polity_area_code", "year")
  ]
  split_buckets <- sort(unique(labels$polity_area_code[labels$n_labels > 1L]))

  testthat::expect_equal(split_buckets, integer(0))
})

# WHAT A MISSING `polity_code` MEANS, AND WHAT IT DOES NOT (whep#875).
#
# `polity_area_crosswalk` is keyed on reporting areas, not on polities: the
# builder starts from `regions_full.csv` and asks which polity each area names,
# so a polity gets a row only if some area names it. Reading an absent polity as
# a coverage gap is what #875 did, and the two tests below pin the reason it is
# not one. They are tripwires: a re-sync that makes either fail is telling the
# maintainer that an absence stopped being structural.

.live_polity_attrs <- function() {
  attrs <- tibble::as_tibble(sf::st_drop_geometry(whep::polities))
  attrs[whep:::.polity_is_live(attrs$wiki_status), , drop = FALSE]
}

.absent_from_crosswalk <- function() {
  live <- .live_polity_attrs()
  absent <- live[
    !live$polity_code %in% whep::polity_area_crosswalk$polity_code,
  ]
  dplyr::mutate(
    absent,
    polity_prefix = sub("-[0-9]{4}-[0-9]{4}$", "", .data$polity_code)
  )
}

testthat::test_that("an absent polity is one no reporting area names", {
  testthat::skip_if_not_installed("sf")

  absent <- .absent_from_crosswalk()

  # Non-vacuity, and the scale of the thing: absence is ordinary. 176 of the
  # 735 live polities have no row, only 7 of them aggregates, so the 7 are a
  # slice of a normal phenomenon rather than a class of their own. It was 8
  # until whep#860 gave `F206-2011-2025` a row keyed on the aggregation bucket.
  testthat::expect_gt(nrow(absent), 100L)
  #
  # 7 -> 21 with whep-polities d45990a3 (#1306), 21 -> 62 with
  # whep-polities@f480240b (#1671), 62 -> 87 with whep-polities@e106d404
  # (PR #770), and 87 -> 88 with whep-polities@0d8dbab7 (PR #771), which added
  # FAOF-1960-1961. None is a FAOSTAT area, so none has a crosswalk row to be
  # absent from.
  testthat::expect_equal(sum(absent$polity_type == "aggregate"), 88L)

  # The invariant that makes absence structural: no absent AGGREGATE carries a
  # prefix that any reporting area carries, so the row space has no slot to put
  # it in. Were one to appear, the crosswalk really would be omitting a polity
  # some area names, and that would be the bug #875 assumed.
  prefixes <- unique(whep::polity_area_crosswalk$legacy_polity_prefix)
  aggregates <- absent[absent$polity_type == "aggregate", ]
  testthat::expect_equal(
    intersect(aggregates$polity_prefix, prefixes),
    character(0)
  )
})

testthat::test_that("absent aggregates are label-reachable but for three", {
  testthat::skip_if_not_installed("sf")

  absent <- .absent_from_crosswalk()
  aggregates <- absent[absent$polity_type == "aggregate", ]
  reachable <- aggregates$polity_code %in%
    whep::polity_label_aliases$polity_code

  # Combined pre-FAOSTAT reporting units resolve by the LABEL route instead of
  # by a FAOSTAT area code: they never had a reporting area code to be absent
  # from. The newly minted aggregate FAOF-1960-1961 in whep-polities@0d8dbab7
  # is label-reachable (85 of 88).
  testthat::expect_setequal(
    aggregates$polity_code[reachable],
    c(
      "ADCSOC-1886-1967",
      "AEFXG-1919-1960",
      "AOI-1936-1941",
      "ATGKNA-1937-1960",
      "AUS-XVIC-1901-2025",
      "BBRN-1888-1963",
      "BFCM-1920-1960",
      "BFCM-1960-1961",
      "BTFTO-1920-1957",
      "BURIC-1934-1954",
      "CANUSA-1886-1949",
      "CCKCXR-1888-1958",
      "CHNMC-1932-1945",
      "CHNT-1947-1949",
      "CHNTW-1932-1945",
      "CHT-1949-1950",
      "CHT-1950-2025",
      "CMRAEF-1919-1960",
      "CODRU-1922-1960",
      "COKTKL-1926-1965",
      "EGYSYR-1925-1961",
      "ESP-PEN-1833-2025",
      "ESP-PENC-1833-2025",
      "ESP-XPL-1833-2025",
      "FAOF-1960-1961",
      "FMSSG-1909-1946",
      "FNA-1912-1956",
      "FWI-1816-2025",
      "GABCOG-1912-1919",
      "GABCOG-1919-1960",
      "GCT-1919-1956",
      "GEI-1892-1916",
      "GEI-1916-1976",
      "GKMT-1884-1912",
      "GKMT-1912-1916",
      "GKMT-1916-1917",
      "GMIC-1899-1914",
      "HIM4-1913-2025",
      "IDN-BO-1951-1963",
      "IDN-JMS-1800-1949",
      "IDN-JO-1951-1963",
      "IDN-JS-1800-1949",
      "IDNG-1949-1963",
      "INDCH-1954-1975",
      "INDPAK-1947-1949",
      "INDPAK-1949-1971",
      "JAMCYM-1863-1962",
      "JAMLCA-1937-1962",
      "JAMTCA-1873-1962",
      "JAMVCT-1937-1962",
      "KEUG-1907-1924",
      "KEUG-1924-1962",
      "KORP-1948-1953",
      "KORP-1953-2025",
      "LBY-CF-1943-1963",
      "MARSM-1912-1956",
      "MARTUN-1911-1956",
      "MASG-1946-1963",
      "MDGCOM-1886-1960",
      "MSRKNA-1937-1960",
      "NGBC-1916-1960",
      "NGNC-1916-1961",
      "NRUBAN-1900-1952",
      "NZI-1926-1965",
      "PAPNG-1920-1949",
      "PMS-1909-1946",
      "RHOD-1911-1953",
      "RPM-1934-1952",
      "SENMLI-1919-1944",
      "SGPCC-1903-1956",
      "SGPCXR-1900-1958",
      "SOMBI-1908-1960",
      "SSM-1914-1945",
      "SYL-1920-1944",
      "SYL-1944-1953",
      "SYL-1953-1967",
      "TCDCAF-1906-1912",
      "TCDCAF-1912-1919",
      "TCDCAF-1919-1960",
      "UKCD-1800-2025",
      "USA-FLLA-1845-2025",
      "VNM-AC-1887-1954",
      "VNM-AT-1887-1954",
      "VNM-CT-1887-1954",
      "WIF-1958-1962"
    )
  )

  # `F206-2011-2025` is retired from the unfolded crosswalk (Policy 2,
  # whep#680), while `SJM-1930-2025` is now reached via area 260.
  testthat::expect_setequal(
    aggregates$polity_code[!reachable],
    c("EGYSUD-1934-1956", "F206-2011-2025", "PRT-CON-1800-2025")
  )
  testthat::expect_false(
    "F206-2011-2025" %in% whep::polity_area_crosswalk$polity_code
  )
})

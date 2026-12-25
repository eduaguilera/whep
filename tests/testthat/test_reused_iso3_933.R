# Offline tests for opt-in reused-ISO3 partition descent, Kosovo (XKX)
# recovery in read_wpp_population(), and diagnose_reused_iso3_partitions()
# (eduaguilera/whep#933).

.ri3_test_wpp_raw <- function() {
  tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "SDN",      "Country/Area", 2010L, 0L,           5L,          17700,    17700,
    "SSD",      "Country/Area", 2010L, 0L,           5L,          4870,     4870,
    "SDN",      "Country/Area", 2012L, 0L,           5L,          18200,    18200,
    "SSD",      "Country/Area", 2012L, 0L,           5L,          5100,     5100,
    "PAK",      "Country/Area", 1970L, 0L,           5L,          30000,    30000,
    "BGD",      "Country/Area", 1970L, 0L,           5L,          34500,    34500,
    "SRB",      "Country/Area", 1990L, 0L,           5L,          3750,     3850,
    "MNE",      "Country/Area", 1990L, 0L,           5L,          300,      310,
    "XKX",      "Country/Area", 1990L, 0L,           5L,          990,      980,
    "SRB",      "Country/Area", 2007L, 0L,           5L,          3650,     3830,
    "MNE",      "Country/Area", 2007L, 0L,           5L,          305,      315,
    "XKX",      "Country/Area", 2007L, 0L,           5L,          900,      907,
    "SRB",      "Country/Area", 2010L, 0L,           5L,          3600,     3780,
    "XKX",      "Country/Area", 2010L, 0L,           5L,          890,      898,
    "BES",      "Country/Area", 2010L, 0L,           5L,          10,       10,
    "SXM",      "Country/Area", 2010L, 0L,           5L,          16,       17,
    "GGY",      "Country/Area", 2010L, 0L,           5L,          30,       31,
    "BLM",      "Country/Area", 2010L, 0L,           5L,          4,        5
  )
}

.ri3_test_live_iso3 <- function() {
  p <- whep::polities
  live <- p$end_year >= max(p$end_year, na.rm = TRUE)
  sort(unique(p$iso3_code[live & !is.na(p$iso3_code)]))
}

testthat::test_that("stop_at_iso3 default matches legacy successor walks", {
  vocab <- .ri3_test_live_iso3()
  targets <- c(
    "SUD-1956-2011",
    "PAK-1949-1971",
    "SRB-2006-2008",
    "SCG-1992-2006",
    "F248-1947-1991",
    "F51-1947-1993",
    "BEL-1831-2025"
  )

  default_stops <- whep:::.successor_stop_map(targets, vocab)
  explicit_stops <- whep:::.successor_stop_map(
    targets,
    vocab,
    reused_iso3_policy = "stop_at_iso3"
  )
  testthat::expect_identical(explicit_stops, default_stops)

  default_iso <- whep:::.successor_iso3_map(targets, vocab)
  explicit_iso <- whep:::.successor_iso3_map(
    targets,
    vocab,
    reused_iso3_policy = "stop_at_iso3"
  )
  testthat::expect_identical(explicit_iso, default_iso)
  testthat::expect_identical(explicit_iso[["SUD-1956-2011"]], "SDN")
  testthat::expect_identical(explicit_iso[["PAK-1949-1971"]], "PAK")
  testthat::expect_identical(explicit_iso[["SRB-2006-2008"]], "SRB")
  testthat::expect_identical(explicit_iso[["SCG-1992-2006"]], c("MNE", "SRB"))

  reach_default <- whep::population_source_reach(vocab)
  reach_explicit <- whep::population_source_reach(
    vocab,
    reused_iso3_policy = "stop_at_iso3"
  )
  testthat::expect_identical(reach_explicit, reach_default)
})

testthat::test_that("descend_partition recovers sibling successors cleanly", {
  vocab <- .ri3_test_live_iso3()
  census <- whep:::.successor_code_reuse()

  desc_iso <- whep:::.successor_iso3_map(
    c(census$polity_code, "SCG-1992-2006", "F51-1947-1993", "BEL-1831-2025"),
    vocab,
    reused_iso3_policy = "descend_partition"
  )

  # Direct reused-ISO3 partitions recover all missing parts without duplicates.
  testthat::expect_identical(desc_iso[["SUD-1956-2011"]], c("SDN", "SSD"))
  testthat::expect_identical(desc_iso[["PAK-1949-1971"]], c("BGD", "PAK"))
  testthat::expect_identical(desc_iso[["NLD-1800-1830"]], c("LUX", "NLD"))
  testthat::expect_identical(desc_iso[["KOR-1945-1948"]], c("KOR", "PRK"))
  testthat::expect_identical(desc_iso[["BCM-1916-1961"]], c("CMR", "NGA"))
  testthat::expect_identical(desc_iso[["SGP-1946-1963"]], c("MYS", "SGP"))
  testthat::expect_identical(desc_iso[["SRB-2006-2008"]], c("KOS", "SRB"))
  testthat::expect_identical(desc_iso[["SAU-1924-2000"]], c("SAU", "YEM"))
  testthat::expect_identical(desc_iso[["DEU-1871-1919"]], c("DEU", "POL"))
  testthat::expect_identical(desc_iso[["CHN-1800-1860"]], c("CHN", "HKG"))

  # Nested reused-ISO3 partitions and converging branches stay deduplicated.
  testthat::expect_identical(
    desc_iso[["COL-1800-1830"]],
    c("COL", "ECU", "PAN", "VEN")
  )
  testthat::expect_identical(desc_iso[["COL-1830-1903"]], c("COL", "PAN"))
  testthat::expect_identical(
    desc_iso[["ZWE-1900-1953"]],
    c("MWI", "ZMB", "ZWE")
  )
  testthat::expect_identical(desc_iso[["CHN-1914-1921"]], "CHN")

  # Transitive federation walks through SRB-2006-2008 recover Kosovo.
  testthat::expect_identical(
    desc_iso[["SCG-1992-2006"]],
    c("KOS", "MNE", "SRB")
  )
  testthat::expect_identical(
    desc_iso[["F248-1947-1991"]],
    c("BIH", "HRV", "KOS", "MKD", "MNE", "SRB", "SVN")
  )

  # Non-reused polities remain unchanged.
  testthat::expect_identical(desc_iso[["F51-1947-1993"]], c("CZE", "SVK"))
  testthat::expect_identical(desc_iso[["BEL-1831-2025"]], "BEL")

  # No ISO3 code is ever duplicated in any descended result.
  testthat::expect_true(all(vapply(
    desc_iso,
    \(codes) identical(codes, unique(codes)),
    logical(1)
  )))
})

testthat::test_that("population_source_reach reflects descend_partition", {
  vocab_with_kos <- .ri3_test_live_iso3()
  vocab_no_kos <- setdiff(vocab_with_kos, "KOS")

  desc_full <- whep::population_source_reach(
    vocab_with_kos,
    reused_iso3_policy = "descend_partition"
  )
  sud <- dplyr::filter(desc_full, .data$polity_code == "SUD-1956-2011")
  testthat::expect_identical(sud$reach, "successor")
  testthat::expect_identical(sud$iso3_reached, "SDN, SSD")
  testthat::expect_false(sud$extent_exceeds_iso3)

  scg <- dplyr::filter(desc_full, .data$polity_code == "SCG-1992-2006")
  testthat::expect_identical(scg$iso3_reached, "KOS, MNE, SRB")
  testthat::expect_false(scg$extent_exceeds_iso3)

  # Without KOS in vocabulary, descending still misses Kosovo and stays flagged.
  desc_missing_kos <- whep::population_source_reach(
    vocab_no_kos,
    reused_iso3_policy = "descend_partition"
  )
  scg_miss <- dplyr::filter(
    desc_missing_kos,
    .data$polity_code == "SCG-1992-2006"
  )
  testthat::expect_identical(scg_miss$iso3_reached, "MNE, SRB")
  testthat::expect_true(scg_miss$extent_exceeds_iso3)
})

testthat::test_that("read_wpp_population retains XKX only when opted in", {
  raw <- .ri3_test_wpp_raw()

  # Legacy default drops XKX, BES, SXM, GGY, and BLM.
  legacy <- suppressMessages(whep::read_wpp_population(data = raw))
  legacy_explicit <- suppressMessages(
    whep::read_wpp_population(data = raw, polity_resolution = "crosswalk")
  )
  testthat::expect_identical(legacy_explicit, legacy)
  testthat::expect_false("XKX" %in% legacy$iso3c)
  testthat::expect_false("KOS-2008-2025" %in% legacy$polity_code)
  testthat::expect_false(any(c("BES", "SXM", "GGY", "BLM") %in% legacy$iso3c))

  # Opt-in polity_resolution = "polities" recovers XKX -> KOS-2008-2025 plus
  # BES/SXM/GGY, while still dropping truly absent BLM with a message.
  testthat::expect_message(
    opted <- whep::read_wpp_population(
      data = raw,
      polity_resolution = "polities"
    ),
    "BLM"
  )
  testthat::expect_false(anyNA(opted$polity_code))
  testthat::expect_false("BLM" %in% opted$iso3c)
  testthat::expect_true(all(c("XKX", "BES", "SXM", "GGY") %in% opted$iso3c))

  kos <- dplyr::filter(opted, .data$iso3c == "XKX")
  testthat::expect_identical(sort(kos$year), c(1990L, 2007L, 2010L))
  testthat::expect_true(all(kos$polity_code == "KOS-2008-2025"))
  testthat::expect_equal(
    kos$population[order(kos$year)],
    c(1970, 1807, 1788) * 1000
  )

  # Pre-split crosswalk collapse for SDN+SSD in 2010 stays intact.
  sdn_2010 <- dplyr::filter(
    opted,
    .data$year == 2010L,
    .data$iso3c %in% c("SDN", "SSD")
  )
  testthat::expect_true(all(sdn_2010$polity_code == "SUD-1956-2011"))

  # Total persons conserved for all mapped territories (everything except BLM).
  expected_total <- raw |>
    dplyr::filter(.data$ISO3_code != "BLM") |>
    dplyr::summarise(pop = sum((.data$PopMale + .data$PopFemale) * 1000)) |>
    dplyr::pull("pop")
  testthat::expect_equal(sum(opted$population), expected_total)

  # age_sex grain and Kosovo-only input also work cleanly.
  kos_only <- dplyr::filter(raw, .data$ISO3_code == "XKX")
  age_sex <- whep::read_wpp_population(
    by = "age_sex",
    data = kos_only,
    polity_resolution = "polities"
  )
  testthat::expect_true(all(age_sex$polity_code == "KOS-2008-2025"))
  testthat::expect_setequal(unique(age_sex$sex), c("m", "f"))
  testthat::expect_equal(sum(age_sex$population), sum(kos$population))
})

testthat::test_that("diagnose_reused_iso3_partitions offline invariants hold", {
  diag_tbl <- whep::diagnose_reused_iso3_partitions()
  census <- whep:::.successor_code_reuse()

  testthat::expect_setequal(diag_tbl$polity_code, census$polity_code)
  testthat::expect_identical(
    diag_tbl$polity_code,
    sort(unique(diag_tbl$polity_code))
  )
  testthat::expect_true(all(diag_tbl$n_iso3_descend >= diag_tbl$n_iso3_stop))
  testthat::expect_false(any(c("pop_stop", "pop_descend") %in% names(diag_tbl)))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      diag_tbl,
      columns = c(
        "polity_code",
        "own_iso3",
        "direct_successors",
        "direct_missed_iso3",
        "in_crosswalk",
        "crosswalk_dependents",
        "iso3_stop",
        "iso3_descend",
        "recovered_iso3",
        "unreached_iso3"
      )
    )
    pointblank::expect_col_vals_not_null(
      diag_tbl,
      columns = c("polity_code", "own_iso3", "n_iso3_stop", "n_iso3_descend")
    )
  }

  srb <- dplyr::filter(diag_tbl, .data$polity_code == "SRB-2006-2008")
  testthat::expect_false(srb$in_crosswalk)
  testthat::expect_identical(
    srb$crosswalk_dependents,
    "F248-1947-1991; F248-1991-1992; SCG-1992-2006"
  )
  testthat::expect_identical(srb$iso3_stop, "SRB")
  testthat::expect_identical(srb$iso3_descend, "KOS, SRB")
  testthat::expect_identical(srb$recovered_iso3, "KOS")
  testthat::expect_true(is.na(srb$unreached_iso3))

  sud <- dplyr::filter(diag_tbl, .data$polity_code == "SUD-1956-2011")
  testthat::expect_true(sud$in_crosswalk)
  testthat::expect_identical(sud$crosswalk_dependents, "SUD-1956-2011")
  testthat::expect_identical(sud$recovered_iso3, "SSD")

  # Skipping crosswalk yields FALSE / NA without error.
  no_cw <- whep::diagnose_reused_iso3_partitions(crosswalk = NULL)
  testthat::expect_false(any(no_cw$in_crosswalk))
  testthat::expect_true(all(is.na(no_cw$crosswalk_dependents)))
})

testthat::test_that("diagnose_reused_iso3_partitions quantifies WPP diffs", {
  raw <- .ri3_test_wpp_raw()
  wpp_legacy <- suppressMessages(
    whep::read_wpp_population(data = raw, polity_resolution = "crosswalk")
  )
  wpp_pol <- suppressMessages(
    whep::read_wpp_population(data = raw, polity_resolution = "polities")
  )

  # Under legacy WPP (XKX dropped), SRB-2006-2008 cannot recover Kosovo.
  d_leg <- whep::diagnose_reused_iso3_partitions(wpp_population = wpp_legacy)
  srb_leg <- dplyr::filter(d_leg, .data$polity_code == "SRB-2006-2008")
  testthat::expect_identical(srb_leg$unreached_iso3, "KOS")
  testthat::expect_true(is.na(srb_leg$recovered_iso3))
  testthat::expect_equal(srb_leg$pop_year, 2007L)
  testthat::expect_equal(srb_leg$pop_diff, 0)

  # Under polity_resolution = "polities" (XKX retained), SRB recovers Kosovo,
  # SUD recovers SSD, and PAK recovers BGD with exact population deltas.
  d_pol <- whep::diagnose_reused_iso3_partitions(wpp_population = wpp_pol)
  srb_pol <- dplyr::filter(d_pol, .data$polity_code == "SRB-2006-2008")
  testthat::expect_identical(srb_pol$recovered_iso3, "KOS")
  testthat::expect_true(is.na(srb_pol$unreached_iso3))
  testthat::expect_equal(srb_pol$pop_year, 2007L)
  testthat::expect_equal(srb_pol$pop_stop, (3650 + 3830) * 1000)
  testthat::expect_equal(srb_pol$pop_diff, (900 + 907) * 1000)
  testthat::expect_equal(
    srb_pol$pop_descend,
    srb_pol$pop_stop + srb_pol$pop_diff
  )

  sud_pol <- dplyr::filter(d_pol, .data$polity_code == "SUD-1956-2011")
  testthat::expect_equal(sud_pol$pop_year, 2010L)
  testthat::expect_equal(sud_pol$pop_stop, (17700 + 17700) * 1000)
  testthat::expect_equal(sud_pol$pop_diff, (4870 + 4870) * 1000)

  pak_pol <- dplyr::filter(d_pol, .data$polity_code == "PAK-1949-1971")
  testthat::expect_equal(pak_pol$pop_year, 1970L)
  testthat::expect_equal(pak_pol$pop_stop, (30000 + 30000) * 1000)
  testthat::expect_equal(pak_pol$pop_diff, (34500 + 34500) * 1000)

  # Pre-1950 partition has no WPP overlap and reports NA population columns.
  nld_pol <- dplyr::filter(d_pol, .data$polity_code == "NLD-1800-1830")
  testthat::expect_true(is.na(nld_pol$pop_year))
  testthat::expect_true(is.na(nld_pol$pop_diff))

  # Mismatched iso3_codes (KOS in vocab, absent in wpp_legacy) never returns a
  # silently partial sum for pop_descend.
  d_mismatch <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("SRB", "KOS"),
    wpp_population = wpp_legacy
  )
  srb_mm <- dplyr::filter(d_mismatch, .data$polity_code == "SRB-2006-2008")
  testthat::expect_identical(srb_mm$iso3_descend, "KOS, SRB")
  testthat::expect_true(is.na(srb_mm$pop_descend))
})

testthat::test_that("diagnose_reused_iso3_partitions handles zero partitions", {
  clean_pol <- tibble::tribble(
    ~polity_code, ~polity_name, ~iso3_code, ~start_year, ~end_year, ~successor,
    "AAA-1900-2000", "A old", "AAA", 1900L, 2000L, "AAA-2000-2025",
    "AAA-2000-2025", "A new", "AAA", 2000L, 2025L, NA_character_
  )
  empty_no_wpp <- whep::diagnose_reused_iso3_partitions(
    polities = clean_pol,
    crosswalk = NULL
  )
  testthat::expect_identical(nrow(empty_no_wpp), 0L)
  testthat::expect_false("pop_diff" %in% names(empty_no_wpp))

  empty_with_wpp <- whep::diagnose_reused_iso3_partitions(
    polities = clean_pol,
    crosswalk = NULL,
    wpp_population = tibble::tibble(
      year = 2010L,
      iso3c = "AAA",
      population = 1000
    )
  )
  testthat::expect_identical(nrow(empty_with_wpp), 0L)
  testthat::expect_true("pop_diff" %in% names(empty_with_wpp))
})

testthat::test_that("invalid policies and inputs abort cleanly", {
  testthat::expect_error(
    whep:::.successor_iso3_map(
      "SUD-1956-2011",
      c("SDN", "SSD"),
      reused_iso3_policy = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.successor_stop_map(
      "SUD-1956-2011",
      c("SDN", "SSD"),
      reused_iso3_policy = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::population_source_reach("SDN", reused_iso3_policy = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::read_wpp_population(
      data = .ri3_test_wpp_raw(),
      polity_resolution = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(iso3_codes = character(0)),
    class = "whep_bad_iso3_vocabulary"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(max_depth = 0L),
    class = "whep_reused_iso3_depth"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(polities = list()),
    class = "whep_reused_iso3_polities"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      wpp_population = tibble::tibble(year = 2010L)
    ),
    "iso3c"
  )
})

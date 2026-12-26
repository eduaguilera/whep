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

testthat::test_that("reused ISO3 disambiguation handles transition years and interval tie-breaking", {
  # Half-open [start_year, end_year) transition boundaries on real polities
  res_real <- whep:::.ri3_resolve_iso3_year_polity(
    c("SDN", "SDN", "SSD", "SSD", "SRB", "SRB", "XKX", "XKX", "XKX"),
    c(2010L, 2011L, 2010L, 2011L, 2007L, 2008L, 1990L, 2008L, 2035L)
  )
  testthat::expect_identical(
    res_real,
    c(
      "SUD-1956-2011",
      "SDN-2011-2025",
      "SSD-2011-2025",
      "SSD-2011-2025",
      "SRB-2006-2008",
      "SRB-2008-2025",
      "KOS-2008-2025",
      "KOS-2008-2025",
      "KOS-2008-2025"
    )
  )

  # Pakistan partition boundary: 1970 active on PAK-1949-1971, 1971 switches
  pak_70_71 <- whep:::.ri3_resolve_iso3_year_polity(
    c("PAK", "PAK"),
    c(1970L, 1971L)
  )
  testthat::expect_identical(pak_70_71[[1L]], "PAK-1949-1971")
  testthat::expect_false(identical(pak_70_71[[2L]], "PAK-1949-1971"))
  testthat::expect_true(startsWith(pak_70_71[[2L]], "PAK-"))

  # Empty, NA, and unknown ISO3 inputs resolve cleanly without error
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity(character(0), integer(0)),
    character(0)
  )
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity(
      c(NA_character_, "SDN", "ZZZ"),
      c(2010L, NA_integer_, 2010L)
    ),
    c(NA_character_, NA_character_, NA_character_)
  )

  # Synthetic tie-breaking across active overlap, future fallback, and past fallback
  pol_ov <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~start_year, ~end_year, ~successor,
    "AAA-1900-2025", "Long",       "AAA",      1900L,       2025L,     NA_character_,
    "AAA-2000-2025", "Short",      "AAA",      2000L,       2025L,     NA_character_,
    "AAA-1950-2010", "EarlierEnd", "AAA",      1950L,       2010L,     NA_character_,
    "BBB-1980-2010", "B1",         "BBB",      1980L,       2010L,     NA_character_,
    "BBB-1980-2020", "B2",         "BBB",      1980L,       2020L,     NA_character_
  )
  # Active in 2005: latest end_year (2025), then shortest span (25 vs 125)
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity("AAA", 2005L, polities = pol_ov),
    "AAA-2000-2025"
  )
  # Future in 1850: nearest start_year (1900)
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity("AAA", 1850L, polities = pol_ov),
    "AAA-1900-2025"
  )
  # Future tie on start_year in 1970: latest end_year (2020 vs 2010)
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity("BBB", 1970L, polities = pol_ov),
    "BBB-1980-2020"
  )
  # Past in 2030: most recently ended (2025), then latest start_year (2000)
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity("AAA", 2030L, polities = pol_ov),
    "AAA-2000-2025"
  )
})

testthat::test_that("diagnose_reused_iso3_partitions obeys set, WPP mass, alias, and cycle invariants", {
  diag_tbl <- whep::diagnose_reused_iso3_partitions()
  split_csv <- function(x) {
    if (is.na(x) || !nzchar(x)) {
      character(0)
    } else {
      strsplit(x, ", ", fixed = TRUE)[[1L]]
    }
  }

  # Set-theoretic invariants across every partition row
  for (i in seq_len(nrow(diag_tbl))) {
    s_set <- split_csv(diag_tbl$iso3_stop[[i]])
    d_set <- split_csv(diag_tbl$iso3_descend[[i]])
    r_set <- split_csv(diag_tbl$recovered_iso3[[i]])
    u_set <- split_csv(diag_tbl$unreached_iso3[[i]])

    testthat::expect_identical(length(s_set), diag_tbl$n_iso3_stop[[i]])
    testthat::expect_identical(length(d_set), diag_tbl$n_iso3_descend[[i]])
    testthat::expect_true(all(s_set %in% d_set))
    testthat::expect_identical(r_set, sort(setdiff(d_set, s_set)))
    testthat::expect_identical(
      length(r_set),
      diag_tbl$n_iso3_descend[[i]] - diag_tbl$n_iso3_stop[[i]]
    )
    testthat::expect_identical(length(intersect(u_set, d_set)), 0L)
  }

  # Alias normalization: iso3_codes with "XKX" matches "KOS" identically
  d_xkx <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("SRB", "XKX"),
    crosswalk = NULL
  )
  d_kos <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("SRB", "KOS"),
    crosswalk = NULL
  )
  testthat::expect_identical(d_xkx, d_kos)

  # Duplicate WPP rows (including mixed XKX + KOS in same year) sum cleanly
  # and satisfy pop_descend >= pop_stop, pop_diff, pop_pct_diff, and span bounds.
  wpp_dup <- tibble::tribble(
    ~year, ~iso3c, ~population,
    2007L, "SRB",  4000000,
    2007L, "SRB",  3480000,
    2007L, "XKX",  1000000,
    2007L, "KOS",   807000,
    2010L, "SDN", 35400000,
    2010L, "SSD",  9740000
  )
  d_wpp <- whep::diagnose_reused_iso3_partitions(
    wpp_population = wpp_dup,
    crosswalk = NULL
  )
  srb_row <- dplyr::filter(d_wpp, .data$polity_code == "SRB-2006-2008")
  testthat::expect_equal(srb_row$pop_stop, 7480000)
  testthat::expect_equal(srb_row$pop_descend, 7480000 + 1807000)
  testthat::expect_equal(srb_row$pop_diff, 1807000)
  testthat::expect_equal(
    srb_row$pop_pct_diff,
    100 * 1807000 / 7480000,
    tolerance = 1e-12
  )

  has_pop <- !is.na(d_wpp$pop_year)
  testthat::expect_true(all(
    d_wpp$pop_year[has_pop] >= d_wpp$start_year[has_pop] &
      d_wpp$pop_year[has_pop] < d_wpp$end_year[has_pop]
  ))
  has_both <- !is.na(d_wpp$pop_stop) & !is.na(d_wpp$pop_descend)
  testthat::expect_true(all(
    d_wpp$pop_descend[has_both] >= d_wpp$pop_stop[has_both]
  ))
  testthat::expect_equal(
    d_wpp$pop_diff[has_both],
    d_wpp$pop_descend[has_both] - d_wpp$pop_stop[has_both],
    tolerance = 1e-12
  )

  # Cyclic successor graph terminates cleanly and still recovers sibling ISO3
  pol_cyc <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~start_year, ~end_year, ~successor,
    "AAA-1900-2000", "A1",         "AAA",      1900L,       2000L,     "AAA-2000-2025; BBB-2000-2025",
    "AAA-2000-2025", "A2",         "AAA",      2000L,       2025L,     "AAA-1900-2000",
    "BBB-2000-2025", "B2",         "BBB",      2000L,       2025L,     NA_character_
  )
  d_cyc <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("AAA", "BBB"),
    polities = pol_cyc,
    crosswalk = NULL
  )
  testthat::expect_identical(nrow(d_cyc), 1L)
  testthat::expect_identical(d_cyc$iso3_stop, "AAA")
  testthat::expect_identical(d_cyc$iso3_descend, "AAA, BBB")
  testthat::expect_identical(d_cyc$recovered_iso3, "BBB")
  testthat::expect_true(is.na(d_cyc$unreached_iso3))
})

testthat::test_that("diagnose_reused_iso3_partitions handles sfc, data.table, empty/bad WPP, validation, and mocked reader", {
  # Geometry-carrying sf-like polities table strips sfc cleanly without sf package
  pol_sfc <- whep::polities
  attr(pol_sfc, "sf_column") <- "geom"
  pol_sfc$geom <- structure(
    vector("list", nrow(pol_sfc)),
    class = c("sfc_MULTIPOLYGON", "sfc")
  )
  d_plain <- whep::diagnose_reused_iso3_partitions(crosswalk = NULL)
  d_sfc <- whep::diagnose_reused_iso3_partitions(
    polities = pol_sfc,
    crosswalk = NULL
  )
  testthat::expect_identical(d_sfc, d_plain)

  # data.table inputs preserve immutability, match tibble output, leak no selfref
  wpp_small <- tibble::tibble(
    year = c(2010L, 2010L),
    iso3c = c("SDN", "SSD"),
    population = c(35400000, 9740000)
  )
  dt_pol <- data.table::as.data.table(whep::polities)
  dt_wpp <- data.table::as.data.table(wpp_small)
  dt_cw <- data.table::as.data.table(whep::polity_area_crosswalk)
  snap_pol <- serialize(dt_pol, NULL)
  snap_wpp <- serialize(dt_wpp, NULL)
  snap_cw <- serialize(dt_cw, NULL)

  d_tbl <- whep::diagnose_reused_iso3_partitions(wpp_population = wpp_small)
  d_dt <- whep::diagnose_reused_iso3_partitions(
    wpp_population = dt_wpp,
    polities = dt_pol,
    crosswalk = dt_cw
  )
  testthat::expect_identical(serialize(dt_pol, NULL), snap_pol)
  testthat::expect_identical(serialize(dt_wpp, NULL), snap_wpp)
  testthat::expect_identical(serialize(dt_cw, NULL), snap_cw)
  testthat::expect_identical(d_dt, d_tbl)
  testthat::expect_null(attr(d_dt, ".internal.selfref"))

  # 0-row crosswalk, 0-row WPP, and non-positive/NA/Inf WPP rows stay clean
  d_cw0 <- whep::diagnose_reused_iso3_partitions(
    crosswalk = whep::polity_area_crosswalk[0L, ]
  )
  testthat::expect_false(any(d_cw0$in_crosswalk))
  testthat::expect_true(all(is.na(d_cw0$crosswalk_dependents)))

  d_wpp0 <- whep::diagnose_reused_iso3_partitions(
    wpp_population = wpp_small[0L, ],
    crosswalk = NULL
  )
  testthat::expect_true(all(is.na(d_wpp0$pop_year)))
  testthat::expect_true(all(is.na(d_wpp0$pop_diff)))

  wpp_nonpos <- tibble::tibble(
    year = c(2010L, 2010L, 2010L, 2010L),
    iso3c = c("SDN", "SSD", "PAK", "BGD"),
    population = c(0, -10, NA_real_, Inf)
  )
  testthat::expect_no_warning(
    d_np <- whep::diagnose_reused_iso3_partitions(
      wpp_population = wpp_nonpos,
      crosswalk = NULL
    )
  )
  testthat::expect_true(all(is.na(d_np$pop_diff)))

  # Partition with NA start_year yields NA pop_* cleanly
  pol_na_yr <- tibble::tribble(
    ~polity_code,    ~polity_name,  ~iso3_code, ~start_year, ~end_year, ~successor,
    "SUD-1956-2011", "Sudan",       "SDN",      NA_integer_, 2011L,     "SDN-2011-2025; SSD-2011-2025",
    "SDN-2011-2025", "Sudan new",   "SDN",      2011L,       2025L,     NA_character_,
    "SSD-2011-2025", "South Sudan", "SSD",      2011L,       2025L,     NA_character_
  )
  d_nayr <- whep::diagnose_reused_iso3_partitions(
    wpp_population = wpp_small,
    polities = pol_na_yr,
    crosswalk = NULL
  )
  testthat::expect_true(is.na(d_nayr$pop_year))
  testthat::expect_true(is.na(d_nayr$pop_stop))
  testthat::expect_true(is.na(d_nayr$pop_descend))

  # Additional typed validation aborts
  for (bad_d in list(-1L, 1.5, NA_real_, Inf, "12", c(1L, 2L))) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(max_depth = bad_d),
      class = "whep_reused_iso3_depth"
    )
  }
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(iso3_codes = 123L),
    class = "whep_bad_iso3_vocabulary"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(wpp_population = list(a = 1)),
    class = "whep_reused_iso3_wpp"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      polities = dplyr::select(whep::polities, -"successor")
    ),
    "successor"
  )

  # Offline mocked .wpp_read_file() exercises read_wpp_population(data = NULL)
  # -> diagnose_reused_iso3_partitions() end-to-end without disk or network.
  raw_fix <- .ri3_test_wpp_raw()
  state <- new.env(parent = emptyenv())
  state$called <- 0L
  testthat::local_mocked_bindings(
    .wpp_read_file = function(dir = NULL, ...) {
      state$called <- state$called + 1L
      raw_fix
    },
    .package = "whep"
  )
  wpp_mocked <- suppressMessages(
    whep::read_wpp_population(data = NULL, polity_resolution = "polities")
  )
  testthat::expect_identical(state$called, 1L)
  d_mock <- whep::diagnose_reused_iso3_partitions(wpp_population = wpp_mocked)
  srb_m <- dplyr::filter(d_mock, .data$polity_code == "SRB-2006-2008")
  testthat::expect_identical(srb_m$recovered_iso3, "KOS")
  testthat::expect_equal(srb_m$pop_diff, (900 + 907) * 1000)
})

testthat::test_that("diagnose_reused_iso3_partitions carries restricted provenance on empty and non-empty paths (R1)", {
  pol_nonempty <- tibble::tribble(
    ~polity_code,    ~polity_name,  ~iso3_code, ~start_year, ~end_year, ~successor,
    "SUD-1956-2011", "Sudan",       "SDN",      1956L,       2011L,     "SDN-2011-2025; SSD-2011-2025",
    "SDN-2011-2025", "Sudan new",   "SDN",      2011L,       2025L,     NA_character_,
    "SSD-2011-2025", "South Sudan", "SSD",      2011L,       2025L,     NA_character_
  )
  pol_empty <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~start_year, ~end_year, ~successor,
    "AAA-1950-2025", "A",          "AAA",      1950L,       2025L,     NA_character_
  )
  wpp_small <- tibble::tibble(
    year = c(2010L, 2010L),
    iso3c = c("SDN", "SSD"),
    population = c(35400000, 9740000)
  )
  cw_small <- tibble::tibble(
    polity_code = "SUD-1956-2011",
    polity_name = "Sudan",
    iso3_code = "SDN",
    map_year_start = 1961L,
    map_year_end = 2011L
  )
  mark_r <- function(df) dplyr::mutate(df, data_access = "restricted")

  for (pol_case in list(
    list(name = "nonempty", pol = pol_nonempty),
    list(name = "empty", pol = pol_empty)
  )) {
    res_wpp <- whep::diagnose_reused_iso3_partitions(
      wpp_population = mark_r(wpp_small),
      polities = pol_case$pol,
      crosswalk = cw_small
    )
    res_pol <- whep::diagnose_reused_iso3_partitions(
      wpp_population = wpp_small,
      polities = mark_r(pol_case$pol),
      crosswalk = cw_small
    )
    res_cw <- whep::diagnose_reused_iso3_partitions(
      wpp_population = wpp_small,
      polities = pol_case$pol,
      crosswalk = mark_r(cw_small)
    )
    for (out in list(res_wpp, res_pol, res_cw)) {
      testthat::expect_identical(
        whep::whep_data_access(out),
        "restricted",
        info = pol_case$name
      )
      testthat::expect_error(
        whep::whep_assert_publishable(out),
        class = "whep_restricted_publish"
      )
    }
  }
})

testthat::test_that("diagnose_reused_iso3_partitions handles 0-row or all-NA end_year polities without warning (R2)", {
  d_zero <- testthat::expect_no_warning(
    whep::diagnose_reused_iso3_partitions(
      polities = whep::polities[0L, ],
      crosswalk = NULL
    )
  )
  testthat::expect_identical(nrow(d_zero), 0L)

  pol_na_end <- tibble::tribble(
    ~polity_code,    ~polity_name,  ~iso3_code, ~start_year, ~end_year,   ~successor,
    "SUD-1956-2011", "Sudan",       "SDN",      1956L,       NA_integer_, "SDN-2011-2025; SSD-2011-2025",
    "SDN-2011-2025", "Sudan new",   "SDN",      2011L,       NA_integer_, NA_character_,
    "SSD-2011-2025", "South Sudan", "SSD",      2011L,       NA_integer_, NA_character_
  )
  d_na <- testthat::expect_no_warning(
    whep::diagnose_reused_iso3_partitions(
      polities = pol_na_end,
      crosswalk = NULL
    )
  )
  testthat::expect_identical(nrow(d_na), 1L)
  testthat::expect_identical(d_na$n_iso3_stop, 0L)
  testthat::expect_identical(d_na$n_iso3_descend, 0L)
})

testthat::test_that("diagnose_reused_iso3_partitions rejects non-data-frame crosswalk with typed error (R3)", {
  pol_empty <- whep::polities[0L, ]
  for (bad_cw in list("not_a_df", list(a = 1), 123L)) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(crosswalk = bad_cw),
      class = "whep_reused_iso3_crosswalk"
    )
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        polities = pol_empty,
        crosswalk = bad_cw
      ),
      class = "whep_reused_iso3_crosswalk"
    )
  }
})

testthat::test_that("diagnose_reused_iso3_partitions rejects duplicate, NA, or blank polity_code (R4)", {
  pol_dup <- tibble::tribble(
    ~polity_code,    ~polity_name,  ~iso3_code, ~start_year, ~end_year, ~successor,
    "SUD-1956-2011", "Sudan 1",     "SDN",      1956L,       2011L,     "SDN-2011-2025; SSD-2011-2025",
    "SUD-1956-2011", "Sudan 2",     "SDN",      1956L,       2011L,     "SDN-2011-2025",
    "SDN-2011-2025", "Sudan new",   "SDN",      2011L,       2025L,     NA_character_,
    "SSD-2011-2025", "South Sudan", "SSD",      2011L,       2025L,     NA_character_
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(polities = pol_dup, crosswalk = NULL),
    class = "whep_reused_iso3_polities"
  )

  pol_na <- dplyr::mutate(
    pol_dup[c(1L, 3L, 4L), ],
    polity_code = c(NA_character_, "SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(polities = pol_na, crosswalk = NULL),
    class = "whep_reused_iso3_polities"
  )

  pol_blank <- dplyr::mutate(
    pol_dup[c(1L, 3L, 4L), ],
    polity_code = c("   ", "SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      polities = pol_blank,
      crosswalk = NULL
    ),
    class = "whep_reused_iso3_polities"
  )
})

testthat::test_that("diagnose_reused_iso3_partitions rejects all-NA or blank iso3_codes (R5)", {
  for (bad_iso in list(
    NA_character_,
    c(NA_character_, NA_character_),
    "",
    "   ",
    c("", "  ", NA_character_)
  )) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        iso3_codes = bad_iso,
        crosswalk = NULL
      ),
      class = "whep_bad_iso3_vocabulary"
    )
  }

  # Mixed valid + blank/NA filters out blanks and matches clean vocabulary
  d_clean <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("SDN", "SSD"),
    crosswalk = NULL
  )
  d_mixed <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("SDN", "", "  ", NA_character_, "SSD"),
    crosswalk = NULL
  )
  testthat::expect_identical(d_mixed, d_clean)
})

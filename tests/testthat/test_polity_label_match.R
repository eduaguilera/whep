# Direct offline unit and invariant tests for `R/polity_label_match.R`.
# Complements `test_resolve_polity_label.R` and
# `test_resolve_polity_label_contracts.R` by exercising normalisation regimes,
# argument recycling, empty/NA boundaries, alias specificity & permutation
# invariance, family-outranking rules, combined item-correction scopes,
# cross-country coexistence boundaries, containment cycle/diamond safety, and
# vectorized deduplication invariants.

# -- Fixtures ------------------------------------------------------------------

.plm_base_polities <- function() {
  tibble::tribble(
    ~polity_code, ~polity_name, ~start_year, ~end_year, ~iso3_code,
    ~wiki_status, ~predecessor, ~successor, ~polity_type,
    "AAA-1900-2025", "Alpha", 1900L, 2025L, NA_character_, "reviewed", NA, NA,
    "national",
    "BBB-1900-1950", "Beta (old)", 1900L, 1950L, "BBB", "reviewed", NA,
    "BBB-1950-2025", "national",
    "BBB-1950-2025", "Beta (new)", 1950L, 2025L, "BBB", "reviewed",
    "BBB-1900-1950", NA, "national",
    "BBB-1900-2025", "Beta", 1900L, 2025L, "BBB", "retired", NA, NA,
    "national",
    "CCC-1900-2025", "Foo", 1900L, 2025L, "CCC", "reviewed", NA, NA,
    "national",
    "DDD-1900-2025", "Delta", 1900L, 2025L, "FOO", "reviewed", NA, NA,
    "national",
    "EEE-1900-2025", "Epsilon", 1900L, 2025L, "", "reviewed", NA, NA,
    "national",
    "TST-1900-2025", "Testland", 1900L, 2025L, "TST", "reviewed", NA, NA,
    "national"
  )
}

.plm_resolve <- function(
  label,
  ...,
  aliases,
  polities = .plm_base_polities(),
  corrections = NULL,
  back_cast = TRUE
) {
  whep:::.resolve_polity_label(
    label,
    query = list(...),
    back_cast = back_cast,
    tables = list(
      aliases = aliases,
      polities = polities,
      corrections = corrections
    )
  )
}

# -- Normalisation & key-group helpers -----------------------------------------

testthat::test_that(".norm_polity_label and .norm_polity_name match across all length regimes", {
  base_inputs <- c(
    "The Netherlands",
    "Côte d'Ivoire",
    "Türkiye",
    "São Tomé & Príncipe",
    "Réunion",
    "Åland",
    "The Gambia",
    "The",
    "Athens",
    "Zimbabwe (1900-1953)",
    "Alpha (old) (1900-1950)",
    "(Old) The Foo",
    "  British India [excl. Burma]  ",
    "",
    "   ",
    NA_character_
  )

  # Direct semantic expectations
  lbl_out <- whep:::.norm_polity_label(base_inputs)
  nm_out <- whep:::.norm_polity_name(base_inputs)

  testthat::expect_identical(lbl_out[1L], "netherlands")
  testthat::expect_identical(lbl_out[2L], "cote d ivoire")
  testthat::expect_identical(lbl_out[3L], "turkiye")
  testthat::expect_identical(lbl_out[4L], "sao tome principe")
  testthat::expect_identical(lbl_out[5L], "reunion")
  testthat::expect_identical(lbl_out[6L], "aland")
  testthat::expect_identical(lbl_out[7L], "gambia")
  testthat::expect_identical(lbl_out[8L], "the")
  testthat::expect_identical(lbl_out[9L], "athens")
  testthat::expect_identical(lbl_out[10L], "zimbabwe 1900 1953")
  testthat::expect_identical(lbl_out[13L], "british india excl burma")
  testthat::expect_identical(lbl_out[14:15], c("", ""))
  testthat::expect_true(is.na(lbl_out[16L]))

  testthat::expect_identical(nm_out[10L], "zimbabwe")
  testthat::expect_identical(nm_out[11L], "alpha")
  testthat::expect_identical(nm_out[12L], "foo")

  # Factor input is coerced cleanly
  testthat::expect_identical(
    whep:::.norm_polity_label(factor(c("The Gambia", "Réunion"))),
    c("gambia", "reunion")
  )

  # High-cardinality regime (n > 32, length(u) * 2 >= n) and low-cardinality
  # deduplicated regime (n > 32, length(u) * 2 < n) both match scalar calls
  high_card <- c(base_inputs, paste0("Country-", seq_len(40L), " (1900)"))
  low_card <- rep(base_inputs, times = 5L)

  for (vec in list(high_card, low_card)) {
    testthat::expect_identical(
      whep:::.norm_polity_label(vec),
      vapply(vec, whep:::.norm_polity_label, character(1L), USE.NAMES = FALSE)
    )
    testthat::expect_identical(
      whep:::.norm_polity_name(vec),
      vapply(vec, whep:::.norm_polity_name, character(1L), USE.NAMES = FALSE)
    )
  }
})

testthat::test_that(".alias_keeps_qualifiers, .build_key_groups, .recycle_label_arg, .norm_country_vec", {
  # Qualifier attribute detection
  a_kept <- tibble::tibble(source_label = "x")
  attr(a_kept, "label_key") <- "qualifiers_kept"
  a_none <- tibble::tibble(source_label = "x")
  a_old <- tibble::tibble(source_label = "x")
  attr(a_old, "label_key") <- "stripped"

  testthat::expect_true(whep:::.alias_keeps_qualifiers(a_kept))
  testthat::expect_false(whep:::.alias_keeps_qualifiers(a_none))
  testthat::expect_false(whep:::.alias_keeps_qualifiers(a_old))
  testthat::expect_identical(
    whep:::.alias_label_key(a_kept)("Foo (bar)"),
    "foo bar"
  )
  testthat::expect_identical(
    whep:::.alias_label_key(a_none)("Foo (bar)"),
    "foo"
  )

  # .build_key_groups on empty, all-NA, and mixed duplicate vectors
  g_empty <- whep:::.build_key_groups(character(0L))
  testthat::expect_identical(g_empty$u, character(0L))
  testthat::expect_identical(g_empty$grp, list())

  g_na <- whep:::.build_key_groups(c(NA_character_, NA_character_))
  testthat::expect_identical(g_na$u, character(0L))

  g_mix <- whep:::.build_key_groups(c("b", NA_character_, "a", "b"))
  testthat::expect_identical(g_mix$u, c("b", "a"))
  testthat::expect_identical(g_mix$grp, list(c(1L, 4L), 3L))

  # .norm_country_vec across NULL, scalar, n <= 32, high-card > 32, low-card > 32
  testthat::expect_identical(
    whep:::.norm_country_vec(NULL, 3L),
    rep(NA_character_, 3L)
  )
  testthat::expect_identical(
    whep:::.norm_country_vec(" esp ", 3L),
    rep("ESP", 3L)
  )
  testthat::expect_identical(
    whep:::.norm_country_vec(c(" esp", "fra ", NA_character_), 3L),
    c("ESP", "FRA", NA_character_)
  )
  hc_c <- paste0(" c", seq_len(40L), " ")
  testthat::expect_identical(
    whep:::.norm_country_vec(hc_c, length(hc_c)),
    toupper(trimws(hc_c))
  )
  lc_c <- rep(c(" esp ", " fra", NA_character_), times = 20L)
  testthat::expect_identical(
    whep:::.norm_country_vec(lc_c, length(lc_c)),
    toupper(trimws(lc_c))
  )

  # Argument length mismatch aborts for every query parameter
  for (arg_nm in c("source", "year", "item", "country", "unit", "indicator")) {
    args <- list(label = c("Spain", "France"))
    args[[arg_nm]] <- if (arg_nm == "year") {
      c(2000L, 2001L, 2002L)
    } else {
      c("a", "b", "c")
    }
    testthat::expect_error(
      do.call(whep::resolve_polity_label, args),
      "same length"
    )
  }
})

# -- Empty, NA, and blank label boundaries -------------------------------------

testthat::test_that("resolve_polity_label handles empty, all-NA, and blank labels cleanly", {
  testthat::expect_identical(
    whep::resolve_polity_label(character(0L)),
    character(0L)
  )
  testthat::expect_identical(
    whep::resolve_polity_label(character(0L), source = "faostat", year = 2000L),
    character(0L)
  )

  # Even on length-0 label, invalid back_cast and mismatched lengths still abort
  testthat::expect_error(
    whep::resolve_polity_label(character(0L), back_cast = NA),
    "back_cast"
  )
  testthat::expect_error(
    whep::resolve_polity_label(character(0L), back_cast = "yes"),
    "back_cast"
  )
  testthat::expect_error(
    whep::resolve_polity_label(character(0L), year = c(2000L, 2001L)),
    "same length"
  )
  testthat::expect_error(
    whep::resolve_polity_label(character(0L), country = c("ESP", "FRA")),
    "same length"
  )

  # All-NA and blank/whitespace inputs resolve cleanly to NA without warning
  testthat::expect_no_warning(
    res_na <- whep::resolve_polity_label(
      c(NA_character_, "", "   "),
      year = 2000L
    )
  )
  testthat::expect_identical(res_na, rep(NA_character_, 3L))
})

# -- Alias specificity ranking & permutation invariance ------------------------

testthat::test_that("alias specificity ranking and half-bounded spans are permutation-invariant", {
  aliases <- tibble::tribble(
    ~source_label, ~source,  ~year_start, ~year_end, ~polity_code,
    # Completely unscoped (tier 0)
    "land",        NA,       NA_integer_, NA_integer_, "TIER0-1800-2025",
    # Year-unscoped + source-scoped (tier 1)
    "land",        "src_a",  NA_integer_, NA_integer_, "TIER1-1800-2025",
    # Year-scoped + source-unscoped, wide span 1900-2000 (tier 2, span 100)
    "land",        NA,       1900L,       2000L,       "TIER2W-1900-2000",
    # Year-scoped + source-unscoped, narrow span 1950-1960 (tier 2, span 10)
    "land",        NA,       1950L,       1960L,       "TIER2N-1950-1960",
    # Year-scoped + source-scoped, half-bounded 1940-Inf (tier 3, span Inf)
    "land",        "src_a",  1940L,       NA_integer_, "TIER3H-1940-2025",
    # Year-scoped + source-scoped, narrow span 1952-1958 (tier 3, span 6)
    "land",        "src_a",  1952L,       1958L,       "TIER3N-1952-1958",
    # Half-bounded upper-only rule (-Inf to 1880)
    "early",       "src_b",  NA_integer_, 1880L,       "EARLY-1800-1880",
    # Half-bounded lower-only rule (1990 to Inf)
    "late",        "src_b",  1990L,       NA_integer_, "LATE-1990-2025"
  )
  attr(aliases, "label_key") <- "qualifiers_kept"

  queries <- tibble::tribble(
    ~label,  ~source, ~year,       ~expected,
    # Tier 3 narrow beats Tier 3 half-bounded, Tier 2, Tier 1, Tier 0
    "land",  "src_a", 1955L,       "TIER3N-1952-1958",
    # Tier 3 half-bounded beats Tier 2 narrow (1950-1960) on src_a at 1950
    "land",  "src_a", 1950L,       "TIER3H-1940-2025",
    # Tier 2 narrow beats Tier 2 wide on src_other at 1955
    "land",  "other", 1955L,       "TIER2N-1950-1960",
    # Tier 2 wide beats Tier 1 (year-unscoped + src_a) at 1920!
    "land",  "src_a", 1920L,       "TIER2W-1900-2000",
    # Tier 1 beats Tier 0 when no year-scoped rule covers year (1850) or year is NA
    "land",  "src_a", 1850L,       "TIER1-1800-2025",
    "land",  "src_a", NA_integer_, "TIER1-1800-2025",
    # Tier 0 applies when source has no scoped rule and year is outside/NA
    "land",  "other", 1850L,       "TIER0-1800-2025",
    "land",  "other", NA_integer_, "TIER0-1800-2025",
    # Half-bounded upper-only: 1880 matches, 1881 does not
    "early", "src_b", 1880L,       "EARLY-1800-1880",
    "early", "src_b", 1881L,       NA_character_,
    # Half-bounded lower-only: 1990 matches, 1989 does not
    "late",  "src_b", 1990L,       "LATE-1990-2025",
    "late",  "src_b", 1989L,       NA_character_
  )

  # Must hold under original order, reversed order, and interleaved order
  perms <- list(
    seq_len(nrow(aliases)),
    rev(seq_len(nrow(aliases))),
    c(2L, 6L, 1L, 8L, 3L, 7L, 5L, 4L)
  )
  for (ord in perms) {
    got <- .plm_resolve(
      queries$label,
      source = queries$source,
      year = queries$year,
      aliases = aliases[ord, ]
    )
    testthat::expect_identical(got, queries$expected)
  }
})

# -- Name/ISO3 route guards, retired polities, prefix country, & outranking ----

testthat::test_that("name and ISO3 routes enforce live-only, prefix country, qualifiers, and outranking", {
  empty_aliases <- tibble::tibble(
    source_label = character(),
    source = character(),
    year_start = integer(),
    year_end = integer(),
    polity_code = character()
  )
  attr(empty_aliases, "label_key") <- "qualifiers_kept"

  # 1. Retired BBB-1900-2025 is ignored so live Beta periods resolve cleanly;
  #    without a year, multi-period Beta returns NA while single-period Alpha resolves!
  testthat::expect_identical(
    .plm_resolve(
      c("Beta", "Beta", "Beta", "Alpha"),
      year = c(1930L, 1980L, NA_integer_, NA_integer_),
      aliases = empty_aliases
    ),
    c("BBB-1900-1950", "BBB-1950-2025", NA_character_, "AAA-1900-2025")
  )

  # 2. Country prefix fallback when iso3_code is NA (AAA) or "" (EEE)
  testthat::expect_identical(
    .plm_resolve(
      c("Alpha", "Alpha", "Epsilon", "Epsilon"),
      year = 2000L,
      country = c("AAA", "BBB", "EEE", "AAA"),
      aliases = empty_aliases
    ),
    c("AAA-1900-2025", NA_character_, "EEE-1900-2025", NA_character_)
  )

  # 3. 3-letter label matching a polity_name ("Foo" -> CCC) beats ISO3 ("FOO" -> DDD)
  testthat::expect_identical(
    .plm_resolve("Foo", year = 2000L, aliases = empty_aliases),
    "CCC-1900-2025"
  )

  # 4. Square-bracket qualifier triggers qualified matching and never hits bare Testland
  testthat::expect_identical(
    .plm_resolve(
      c("Testland", "Testland [excl East]", "Testland (excl East)"),
      year = 2000L,
      aliases = empty_aliases
    ),
    c("TST-1900-2025", NA_character_, NA_character_)
  )

  # 5. Curated alias for another source outranking name route:
  #    - Same family ("AAA"): survives
  #    - Different family ("ZZZ") covering year: outranked -> NA
  #    - Different family ("ZZZ") outside year: survives
  #    - Different family ("ZZZ") when year is NA: outranked -> NA
  outrank_aliases <- tibble::tribble(
    ~source_label, ~source,     ~year_start, ~year_end, ~polity_code,
    "Alpha",       "other_src", 1950L,       1960L,     "AAA-1950-1960",
    "Epsilon",     "other_src", 1950L,       1960L,     "ZZZ-1950-1960"
  )
  attr(outrank_aliases, "label_key") <- "qualifiers_kept"

  testthat::expect_identical(
    .plm_resolve(
      c("Alpha", "Epsilon", "Epsilon", "Epsilon"),
      source = "my_src",
      year = c(1955L, 1955L, 1980L, NA_integer_),
      aliases = outrank_aliases
    ),
    c("AAA-1900-2025", NA_character_, "EEE-1900-2025", NA_character_)
  )

  # 6. Declared span beats widened open-end span on a synthetic succession year;
  #    an unsucceeded polity covers its own end_year when alone, and NA after.
  span_pol <- tibble::tribble(
    ~polity_code, ~polity_name, ~start_year, ~end_year, ~iso3_code,
    ~wiki_status, ~predecessor, ~successor, ~polity_type,
    "OLD-1900-1950", "Twinland", 1900L, 1950L, "TWL", "reviewed", NA, NA,
    "national",
    "NEW-1950-2025", "Twinland", 1950L, 2025L, "TWL", "reviewed", NA, NA,
    "national",
    "SOL-1900-1940", "Sololand", 1900L, 1940L, "SOL", "reviewed", NA, NA,
    "national",
    "BAD-1900-2000", "Badspan", NA_integer_, NA_integer_, "BAD", "reviewed",
    NA, NA, "national"
  )
  testthat::expect_identical(
    .plm_resolve(
      c("Twinland", "Twinland", "Sololand", "Sololand", "Badspan"),
      year = c(1949L, 1950L, 1940L, 1941L, 1950L),
      aliases = empty_aliases,
      polities = span_pol
    ),
    c(
      "OLD-1900-1950",
      "NEW-1950-2025",
      "SOL-1900-1940",
      NA_character_,
      NA_character_
    )
  )

  # 7. Empty-string "" in aliases$source behaves as unscoped (same as NA)
  blank_src_al <- tibble::tribble(
    ~source_label, ~source, ~year_start, ~year_end, ~polity_code,
    "blanksrc",    "",      1900L,       2025L,     "AAA-1900-2025"
  )
  attr(blank_src_al, "label_key") <- "qualifiers_kept"
  testthat::expect_identical(
    .plm_resolve(
      "blanksrc",
      source = "any_source",
      year = 2000L,
      aliases = blank_src_al
    ),
    "AAA-1900-2025"
  )
})

# -- Indicator-scoped alias error order & mixed rules --------------------------

testthat::test_that(".filter_alias_idx_indicator preserves alias scope order and handles mixed rules", {
  ind_aliases <- tibble::tribble(
    ~source_label, ~source, ~year_start, ~year_end, ~polity_code,     ~indicator,
    "Testland",    "panel", 1950L,       2020L,     "TST-1900-2025",  "livestock",
    "Testland",    "panel", 1950L,       2020L,     "TST-1900-2025",  "area",
    "Alpha",       "panel", 1950L,       2020L,     "AAA-1900-2025",  "area",
    "Alpha",       "panel", 1950L,       2020L,     "EEE-1900-2025",  NA_character_
  )
  attr(ind_aliases, "label_key") <- "qualifiers_kept"

  # Error message preserves original table order ("livestock" before "area")
  err_fwd <- testthat::expect_error(
    .plm_resolve(
      "Testland",
      source = "panel",
      year = 2000L,
      aliases = ind_aliases
    ),
    class = "whep_error_unscoped_indicator_alias"
  )
  msg_fwd <- conditionMessage(err_fwd)
  testthat::expect_lt(
    regexpr("livestock", msg_fwd, fixed = TRUE),
    regexpr("area", msg_fwd, fixed = TRUE)
  )

  # Reversing the table flips reported order ("area" before "livestock")
  err_rev <- testthat::expect_error(
    .plm_resolve(
      "Testland",
      source = "panel",
      year = 2000L,
      aliases = ind_aliases[rev(seq_len(nrow(ind_aliases))), ]
    ),
    class = "whep_error_unscoped_indicator_alias"
  )
  msg_rev <- conditionMessage(err_rev)
  testthat::expect_lt(
    regexpr("area", msg_rev, fixed = TRUE),
    regexpr("livestock", msg_rev, fixed = TRUE)
  )

  # Mixed scoped + unscoped rules on "Alpha": unmatched indicator falls through
  # to the unscoped alias ("EEE-1900-2025") rather than failing or hitting name
  testthat::expect_identical(
    .plm_resolve(
      c("Alpha", "Alpha"),
      source = "panel",
      year = 2000L,
      indicator = c("area", "yield"),
      aliases = ind_aliases
    ),
    c("AAA-1900-2025", "EEE-1900-2025")
  )

  # Direct call to .filter_alias_idx_indicator on unscoped hits returns unchanged
  ctx <- whep:::.build_label_match_ctx(
    ind_aliases,
    .plm_base_polities(),
    whep:::.norm_polity_label,
    TRUE
  )
  unscoped_idx <- which(!ctx$al_ind_scoped)
  testthat::expect_identical(
    whep:::.filter_alias_idx_indicator(
      unscoped_idx,
      NA_character_,
      ctx,
      c(label = "Alpha", source = "panel", year = "2000")
    ),
    unscoped_idx
  )
})

# -- Item-correction boundary cases & combined unit+indicator scope ------------

testthat::test_that(".apply_label_item_corrections handles combined scopes, nulls, and dirty labels", {
  # NULL rules, 0-row rules, all-NA items, and all-NA rule keys -> unchanged
  unch <- list(
    label = c("a", "b"),
    relabelled = c(FALSE, FALSE),
    unrouted = c(FALSE, FALSE)
  )
  testthat::expect_identical(
    whep:::.apply_label_item_corrections(c("a", "b"), "s", "i", 2000L, NULL),
    unch
  )
  rules_na <- tibble::tribble(
    ~source,       ~source_label, ~item,        ~year_start, ~year_end,
    ~correct_label, ~polity_code,
    NA_character_, "a",           NA_character_, 1900L,      2000L,
    "x",           "AAA-1900-2025"
  )
  testthat::expect_identical(
    whep:::.apply_label_item_corrections(
      c("a", "b"),
      "s",
      "i",
      2000L,
      rules_na[0L, ]
    ),
    unch
  )
  testthat::expect_identical(
    whep:::.apply_label_item_corrections(
      c("a", "b"),
      "s",
      "i",
      2000L,
      rules_na
    ),
    unch
  )

  # Combined unit AND indicator scope on one rule + dirty input label
  rules_both <- tibble::tribble(
    ~source,    ~source_label,    ~item,   ~year_start, ~year_end,
    ~unit,      ~indicator,       ~correct_label, ~polity_code,
    "mitchell", "south africa",   "wheat", 1900L,       1910L,
    "tonnes",   "production",     "natal", "NAT-1895-1910",
    "mitchell", "south africa (excl natal)", "wheat", 1900L, 1910L,
    NA_character_, NA_character_, "cape",  "CAP-1895-1910"
  )

  # Matches only when BOTH unit and indicator equal rule; normalises dirty label
  res_both <- whep:::.apply_label_item_corrections(
    c("  The South Africa! ", "south africa", "south africa", "other"),
    source = "mitchell",
    item = "wheat",
    year = c(1905L, 1905L, 1905L, 1905L),
    rules = rules_both,
    unit = c("tonnes", "ha", "tonnes", "tonnes"),
    indicator = c("production", "production", "area", "production")
  )
  testthat::expect_identical(
    res_both$label,
    c("natal", "south africa", "south africa", "other")
  )
  testthat::expect_identical(res_both$relabelled, c(TRUE, FALSE, FALSE, FALSE))

  # Missing EITHER unit or indicator on a dual-scoped rule aborts
  testthat::expect_error(
    whep:::.apply_label_item_corrections(
      "south africa",
      source = "mitchell",
      item = "wheat",
      year = 1905L,
      rules = rules_both,
      unit = "tonnes",
      indicator = NA_character_
    ),
    class = "whep_error_unscoped_label_item_correction"
  )
  testthat::expect_error(
    whep:::.apply_label_item_corrections(
      "south africa",
      source = "mitchell",
      item = "wheat",
      year = 1905L,
      rules = rules_both,
      unit = NA_character_,
      indicator = "production"
    ),
    class = "whep_error_unscoped_label_item_correction"
  )

  # Qualifier-aware key distinguishes "south africa (excl natal)" from bare label
  res_qual <- whep:::.apply_label_item_corrections(
    "south africa (excl natal)",
    source = "mitchell",
    item = "wheat",
    year = 1905L,
    rules = rules_both,
    key = whep:::.norm_polity_label
  )
  testthat::expect_identical(res_qual$label, "cape")
  testthat::expect_true(res_qual$relabelled)

  # An UNROUTED item correction short-circuits before indicator-scoped aliases
  unr_rule <- tibble::tribble(
    ~source, ~source_label, ~item,    ~year_start, ~year_end,
    ~correct_label, ~polity_code,
    "panel", "Testland",    "cotton", 1950L,       2020L,
    "Testland",     "UNROUTED"
  )
  ind_al <- tibble::tribble(
    ~source_label, ~source, ~year_start, ~year_end, ~polity_code,    ~indicator,
    "Testland",    "panel", 1950L,       2020L,     "TST-1900-2025", "area"
  )
  attr(ind_al, "label_key") <- "qualifiers_kept"
  testthat::expect_no_error(
    unr_res <- .plm_resolve(
      "Testland",
      source = "panel",
      item = "cotton",
      year = 2000L,
      aliases = ind_al,
      corrections = unr_rule
    )
  )
  testthat::expect_true(is.na(unr_res))
})

# -- Cross-country coexistence & ambiguous-name warnings -----------------------

testthat::test_that(".cross_country_polity_names respects exclusive bounds and polity_type", {
  # Empty input -> character(0)
  empty_pol <- tibble::tibble(
    country = character(),
    start_year = integer(),
    join_end_year = integer()
  )
  testthat::expect_identical(
    whep:::.cross_country_polity_names(empty_pol, character(), character()),
    character(0L)
  )

  # Test exact boundary:
  # - "Border" in AAA [1800, 1900) and BBB [1900, 2025): NO overlap -> NOT shared
  # - "Overlap" in AAA [1800, 1901) and BBB [1900, 2025): 1-yr overlap -> SHARED
  # - "Twin" twice in AAA [1900, 2025): same country -> NOT shared
  # - "SubQual" via subnational qualifier in AAA + BBB -> SHARED
  # - "NatQual" via national qualifier in AAA + BBB -> NOT shared
  pol <- tibble::tribble(
    ~country, ~start_year, ~join_end_year,
    "AAA",    1800L,       1900L,
    "BBB",    1900L,       2025L,
    "AAA",    1800L,       1901L,
    "BBB",    1900L,       2025L,
    "AAA",    1900L,       2025L,
    "AAA",    1900L,       2025L,
    "AAA",    1900L,       2025L,
    "BBB",    1900L,       2025L,
    "AAA",    1900L,       2025L,
    "BBB",    1900L,       2025L
  )
  nms <- c(
    "Border",
    "Border",
    "Overlap",
    "Overlap",
    "Twin (North)",
    "Twin (South)",
    "City (SubQual)",
    "SubQual",
    "State (NatQual)",
    "NatQual"
  )
  types <- c(
    "national",
    "national",
    "national",
    "national",
    "subnational",
    "subnational",
    "subnational",
    "subnational",
    "national",
    "national"
  )

  shared <- whep:::.cross_country_polity_names(pol, nms, types)
  testthat::expect_setequal(shared, c("overlap", "subqual"))

  # .warn_ambiguous_polity_names: empty is silent, multi-label sorts & dedups
  testthat::expect_no_warning(
    testthat::expect_null(whep:::.warn_ambiguous_polity_names(character(0L)))
  )
  w <- testthat::expect_warning(
    whep:::.warn_ambiguous_polity_names(c("Zeta", "Alpha", "Zeta")),
    class = "whep_warn_ambiguous_polity_name"
  )
  msg <- conditionMessage(w)
  testthat::expect_match(msg, "2 labels", fixed = TRUE)
  testthat::expect_lt(
    regexpr("Alpha", msg, fixed = TRUE),
    regexpr("Zeta", msg, fixed = TRUE)
  )
})

# -- Containment pruning: year = NA, cycle/diamond safety, and parity ----------

testthat::test_that(".drop_contained_idx handles cycles/diamonds and matches .drop_contained_candidates", {
  # Synthetic diamond + cycle graph:
  # A -> B, A -> C, B -> D, C -> D, D -> B (cycle!)
  # With candidates (A, D, E): A contains B, C, D transitively, so D is dropped
  # and loop terminates cleanly despite B <-> D cycle; E survives.
  edges_c <- tibble::tribble(
    ~container_code, ~member_code, ~start_year, ~end_year,
    "A",             "B",          1900L,       2025L,
    "A",             "C",          1900L,       2025L,
    "B",             "D",          1900L,       2025L,
    "C",             "D",          1900L,       2025L,
    "D",             "B",          1900L,       2025L
  )
  ce_idx <- whep:::.build_key_groups(edges_c$container_code)
  syn_ctx <- list(
    pol_code = c("A", "B", "C", "D", "E"),
    ce_u = ce_idx$u,
    ce_grp = ce_idx$grp,
    ce_mem = edges_c$member_code,
    ce_start = edges_c$start_year,
    ce_end = edges_c$end_year
  )
  kept_yr <- whep:::.drop_contained_idx(c(1L, 4L, 5L), 2000L, syn_ctx)
  testthat::expect_identical(syn_ctx$pol_code[kept_yr], c("A", "E"))

  # year = NA ignores edge years and still drops contained D
  kept_na <- whep:::.drop_contained_idx(c(1L, 4L, 5L), NA_integer_, syn_ctx)
  testthat::expect_identical(syn_ctx$pol_code[kept_na], c("A", "E"))

  # Outside edge years (1850), nothing is dropped
  kept_out <- whep:::.drop_contained_idx(c(1L, 4L, 5L), 1850L, syn_ctx)
  testthat::expect_identical(syn_ctx$pol_code[kept_out], c("A", "D", "E"))

  # Exact parity between .drop_contained_idx() and .drop_contained_candidates()
  # on shipped containment graph (including 2-hop FRA, CHL, LBY and year = NA)
  real_ctx <- whep:::.build_label_match_ctx(
    whep::polity_label_aliases,
    whep::polities,
    whep:::.alias_label_key(whep::polity_label_aliases),
    whep:::.alias_keeps_qualifiers(whep::polity_label_aliases)
  )
  cases <- list(
    list(
      codes = c("FRA-1919-2025", "FRA-67-1919-2025", "FRA-68-1919-2025"),
      yr = 2000L
    ),
    list(codes = c("CHL-1902-2025", "CHL-BI-1976-2025"), yr = NA_integer_),
    list(codes = c("LBY-1951-2025", "CYR-1951-1963"), yr = 1955L),
    list(codes = c("LBY-1951-2025", "CYR-1951-1963"), yr = 1970L),
    list(codes = c("PAN-1903-1979", "CZN-1903-1979"), yr = 1970L)
  )
  for (cs in cases) {
    hit <- match(cs$codes, real_ctx$pol_code)
    got_idx <- real_ctx$pol_code[whep:::.drop_contained_idx(
      hit,
      cs$yr,
      real_ctx
    )]
    got_df <- whep:::.drop_contained_candidates(
      tibble::tibble(polity_code = cs$codes),
      cs$yr
    )$polity_code
    testthat::expect_identical(got_idx, got_df)
  }
})

# -- End-to-end invariants on shipped data -------------------------------------

testthat::test_that("resolve_polity_label satisfies permutation, duplication, and referential invariants", {
  labels <- c(
    "ZAR",
    "Cape Verde",
    "Cape Verde",
    "Netherlands",
    "PAN",
    "FSU",
    "FSU",
    "China",
    "China",
    "RoW",
    "MYS",
    NA_character_
  )
  srcs <- c(
    "mueller-synthetic-n",
    "lassaletta-grassland-share",
    "lassaletta-grassland-share",
    NA_character_,
    NA_character_,
    "lassaletta-grassland-share",
    "lassaletta-grassland-share",
    "faostat",
    "trade-sources",
    "crops-manure-n",
    NA_character_,
    NA_character_
  )
  yrs <- c(
    2000L,
    1970L,
    1990L,
    2000L,
    1970L,
    1980L,
    2000L,
    2000L,
    1900L,
    2000L,
    1950L,
    2000L
  )

  base_res <- whep::resolve_polity_label(labels, source = srcs, year = yrs)

  # Permutation & duplication invariance (exercises vec_group_id dedup mapping)
  idx <- c(12L, 5L, 2L, 1L, 9L, 5L, 3L, 11L, 7L, 4L, 10L, 6L, 8L, 1L, 2L)
  perm_res <- whep::resolve_polity_label(
    labels[idx],
    source = srcs[idx],
    year = yrs[idx]
  )
  testthat::expect_identical(perm_res, base_res[idx])

  # Referential integrity invariant: every non-NA result exists in polities
  non_na <- stats::na.omit(base_res)
  testthat::expect_gt(length(non_na), 0L)
  testthat::expect_true(all(non_na %in% whep::polities$polity_code))
})

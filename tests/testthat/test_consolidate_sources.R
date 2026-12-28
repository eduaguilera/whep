# Tests for consolidate_sources(): the general multi-source panel
# winner-consolidation. Cases mirror the energy-hist tests/test_dedup.R
# synthetic frames (priority, coverage tie-break, quality, hard-drop,
# measure demotion, exemption, continuity override, deterministic ordering).

tier_levels <- c(
  "Observed",
  "Estimated",
  "Interpolated",
  "Modeled",
  "Reconstructed"
)

# Priority wins ----------------------------------------------------------------

testthat::test_that("consolidate_sources keeps the highest-priority source", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "OWID", 10,
    1900, "WLD", "Coal", "Malanima", 20
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Malanima = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  testthat::expect_equal(nrow(won), 1L)
  testthat::expect_equal(won$source, "OWID")
  testthat::expect_equal(won$value, 10)
  testthat::expect_equal(won$n_sources, 2L)
  testthat::expect_equal(won$source_rank, 1L)
})

# NA-valued high-rank row never beats a real lower-rank value ------------------

testthat::test_that("a rank-1 NA does not beat a rank-4 real observation", {
  # OWID (rank 1) reports year 2000 as NA; Malanima (rank 4) reports 20. The
  # consolidated cell must hold Malanima's real 20, not OWID's NA.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    2000, "WLD", "Coal", "OWID", NA_real_,
    2000, "WLD", "Coal", "Malanima", 20
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Malanima = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  testthat::expect_equal(nrow(won), 1L)
  testthat::expect_equal(won$source, "Malanima")
  testthat::expect_equal(won$value, 20)
  testthat::expect_equal(won$source_rank, 4L)

  # A cell wins NA only when every source is missing there.
  all_na <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    2001, "WLD", "Coal", "OWID", NA_real_,
    2001, "WLD", "Coal", "Malanima", NA_real_
  )
  won_na <- whep::consolidate_sources(
    all_na,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Malanima = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(nrow(won_na), 1L)
  testthat::expect_true(is.na(won_na$value))
})

testthat::test_that("continuity override does not reinstate an NA neighbour", {
  # B (rank 1) wins 1901; A (rank 4) flanks 1900 and 1902 but reports 1901 as
  # NA. Continuity must not smooth 1901 back to A's NA, so B keeps the cell.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "A", 10,
    1901, "WLD", "Coal", "A", NA_real_,
    1901, "WLD", "Coal", "B", 99,
    1902, "WLD", "Coal", "A", 12
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  win_1901 <- won[won$year == 1901, ]
  testthat::expect_equal(win_1901$source, "B")
  testthat::expect_equal(win_1901$value, 99)
})

# Coverage tie-break beats alphabetical ----------------------------------------

testthat::test_that("broader coverage breaks an equal-rank tie and beats name order", {
  # Mitchell and Malanima are both rank 4. Mitchell covers three years,
  # Malanima only the contested one. Ascending name order would pick Malanima
  # (M-a < M-i), so a Mitchell winner proves coverage decides.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "Mitchell", 30,
    1901, "WLD", "Coal", "Mitchell", 31,
    1902, "WLD", "Coal", "Mitchell", 32,
    1901, "WLD", "Coal", "Malanima", 99
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Mitchell = 4L, Malanima = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  win_1901 <- won[won$year == 1901, ]
  testthat::expect_equal(win_1901$source, "Mitchell")
  testthat::expect_equal(win_1901$value, 31)

  # With coverage off, the equal-rank tie falls straight to ascending source
  # name: Malanima wins the contested 1901 cell. Continuity override is disabled
  # here so the isolated flip is not reverted, isolating the name-order path.
  won_no_cov <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Mitchell = 4L, Malanima = 4L),
    .by = c("region", "category"),
    tie_break = list(coverage = FALSE),
    continuity_override = FALSE,
    verbose = FALSE
  )
  testthat::expect_equal(
    won_no_cov[won_no_cov$year == 1901, ]$source,
    "Malanima"
  )
})

# Positive-only coverage -------------------------------------------------------

# A mostly-zero series and a shorter all-positive one, both rank 4, contesting
# 1902. Non-missing coverage counts the zeros (5 > 3) and picks the zero-padded
# source; strictly-positive coverage counts only real quantities (3 > 1) and
# picks the shorter one. The source names are chosen so that in each direction
# the expected winner is NOT the one ascending name order would pick, which
# rules out the name-order fallback deciding the cell.
zero_padded_panel <- function(wide_source, narrow_source) {
  tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "GBR", "Biomass", wide_source, 0,
    1901, "GBR", "Biomass", wide_source, 0,
    1902, "GBR", "Biomass", wide_source, 5,
    1903, "GBR", "Biomass", wide_source, 0,
    1904, "GBR", "Biomass", wide_source, 0,
    1901, "GBR", "Biomass", narrow_source, 7,
    1902, "GBR", "Biomass", narrow_source, 8,
    1903, "GBR", "Biomass", narrow_source, 9
  )
}

consolidate_zero_padded <- function(panel, coverage) {
  whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Zeta = 4L, Beta = 4L, Alpha = 4L, Zulu = 4L),
    .by = c("region", "category"),
    tie_break = list(coverage = coverage),
    verbose = FALSE
  )
}

testthat::test_that("coverage counts non-missing cells by default", {
  # Zeta pads four zero-years around a single real 1902 value; Beta reports
  # three real years. Non-missing coverage is 5 vs 3, so Zeta takes 1902 even
  # though ascending name order would have picked Beta.
  panel <- zero_padded_panel("Zeta", "Beta")

  default <- consolidate_zero_padded(panel, coverage = TRUE)
  win_1902 <- default[default$year == 1902, ]
  testthat::expect_equal(win_1902$source, "Zeta")
  testthat::expect_equal(win_1902$value, 5)

  # `TRUE` and "nonmissing" are the same option spelled two ways.
  spelled <- consolidate_zero_padded(panel, coverage = "nonmissing")
  testthat::expect_equal(spelled, default)

  # Omitting `tie_break` entirely must match the explicit default.
  implicit <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Zeta = 4L, Beta = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(implicit, default)
})

testthat::test_that("coverage = 'positive' flips a tie the zeros would decide", {
  # Same shape, names swapped so the strictly-positive winner is the one
  # ascending name order would NOT pick: Alpha pads zeros, Zulu reports three
  # real years. Positive coverage is 1 vs 3, so Zulu takes 1902.
  panel <- zero_padded_panel("Alpha", "Zulu")

  nonmissing <- consolidate_zero_padded(panel, coverage = TRUE)
  testthat::expect_equal(nonmissing[nonmissing$year == 1902, ]$source, "Alpha")

  positive <- consolidate_zero_padded(panel, coverage = "positive")
  win_1902 <- positive[positive$year == 1902, ]
  testthat::expect_equal(win_1902$source, "Zulu")
  testthat::expect_equal(win_1902$value, 8)

  # The zero-padded source still wins the years only it reports: positive
  # coverage changes the tie-break, not which cells exist.
  testthat::expect_equal(positive[positive$year == 1900, ]$source, "Alpha")
  testthat::expect_equal(positive[positive$year == 1900, ]$value, 0)
})

testthat::test_that("coverage option is validated", {
  panel <- zero_padded_panel("Alpha", "Zulu")

  testthat::expect_error(
    consolidate_zero_padded(panel, coverage = "nonzero"),
    "must be"
  )
  testthat::expect_error(
    consolidate_zero_padded(panel, coverage = c("positive", "positive")),
    "must be"
  )

  # Strict positivity is undefined for a non-numeric value column.
  chr_panel <- panel
  chr_panel$value <- as.character(chr_panel$value)
  testthat::expect_error(
    consolidate_zero_padded(chr_panel, coverage = "positive"),
    "numeric value column"
  )
})

# Quality preference -----------------------------------------------------------

testthat::test_that("quality_col decides an equal-rank, equal-coverage tie", {
  # Etemad (Estimated) and Malanima (Observed) are both rank 4 and each covers
  # exactly the one test year. Etemad sorts first by name, so a Malanima winner
  # proves the Observed quality level wins.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value, ~tier,
    1900, "WLD", "Coal", "Etemad", 40, "Estimated",
    1900, "WLD", "Coal", "Malanima", 41, "Observed"
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Etemad = 4L, Malanima = 4L),
    .by = c("region", "category"),
    tie_break = list(quality_col = "tier", quality_levels = tier_levels),
    verbose = FALSE
  )

  testthat::expect_equal(nrow(won), 1L)
  testthat::expect_equal(won$source, "Malanima")
  testthat::expect_equal(won$tier, "Observed")
})

# Hard drop, including an uncontested pinned source ----------------------------

testthat::test_that("sources ranked >= drop_at are dropped, even uncontested", {
  # Contested cell: OWID (rank 1) wins, Ember (rank 100) is dropped.
  contested <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "OWID", 1,
    1900, "WLD", "Coal", "Ember", 2
  )
  won <- whep::consolidate_sources(
    contested,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Ember = 100L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(won$source, "OWID")
  testthat::expect_equal(won$n_sources, 1L)

  # Uncontested cell of ONLY a pinned source must vanish entirely: this is the
  # failure the pre-consolidation hard drop exists to prevent (a lone pinned
  # source otherwise wins its cell).
  lone <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1850, "WLD", "Coal", "Ember", 5
  )
  won_lone <- whep::consolidate_sources(
    lone,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Ember = 100L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(nrow(won_lone), 0L)
})

# Measure penalty flips a contested cell; a lone demoted source still wins -----

testthat::test_that("measure demotion flips a contested cell but spares a lone reporter", {
  # Etemad reports oil PRODUCTION (measure-mismatched) at rank 1; OWID reports
  # consumption at rank 4. Without demotion Etemad's better rank would win.
  measure_basis <- tibble::tibble(source = "Etemad", category = "Oil")
  contested <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1960, "SAU", "Oil", "Etemad", 2.70,
    1960, "SAU", "Oil", "OWID", 0.036
  )

  # Control: no measure_basis -> Etemad (rank 1) wins.
  won_plain <- whep::consolidate_sources(
    contested,
    value_col = value,
    source_col = source,
    priority = c(Etemad = 1L, OWID = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(won_plain$source, "Etemad")

  # With measure_basis -> the penalty flips the contested cell to OWID.
  won <- whep::consolidate_sources(
    contested,
    value_col = value,
    source_col = source,
    priority = c(Etemad = 1L, OWID = 4L),
    .by = c("region", "category"),
    measure = list(basis = measure_basis),
    verbose = FALSE
  )
  testthat::expect_equal(won$source, "OWID")
  testthat::expect_equal(won$value, 0.036)
  testthat::expect_false(won$measure_demoted)
  testthat::expect_equal(won$effective_rank, 4L)

  # A lone demoted source still wins its own cell (no consumption alternative).
  lone <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "GBR", "Oil", "Etemad", 0.5
  )
  won_lone <- whep::consolidate_sources(
    lone,
    value_col = value,
    source_col = source,
    priority = c(Etemad = 1L, OWID = 4L),
    .by = c("region", "category"),
    measure = list(basis = measure_basis),
    verbose = FALSE
  )
  testthat::expect_equal(won_lone$source, "Etemad")
  testthat::expect_true(won_lone$measure_demoted)
  testthat::expect_equal(won_lone$effective_rank, 1001L)
})

# Exempt keys unaffected by the penalty ----------------------------------------

testthat::test_that("measure_exempt keys keep their base rank", {
  # At world level production equals consumption, so Etemad must not be demoted
  # and its rank-1 series wins the contested WLD cell.
  measure_basis <- tibble::tibble(source = "Etemad", category = "Oil")
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1960, "WLD", "Oil", "Etemad", 1.0,
    1960, "WLD", "Oil", "OWID", 1.1
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Etemad = 1L, OWID = 4L),
    .by = c("region", "category"),
    measure = list(basis = measure_basis, exempt = ~ region == "WLD"),
    verbose = FALSE
  )

  testthat::expect_equal(won$source, "Etemad")
  testthat::expect_false(won$measure_demoted)
})

# Continuity override ----------------------------------------------------------

testthat::test_that("continuity override reverts an isolated single-year flip", {
  # B (rank 1) wins only 1901, flanked by A (rank 4) winning 1900 and 1902.
  # A also reports 1901, so the isolated flip is reverted to A.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "A", 10,
    1901, "WLD", "Coal", "A", 11,
    1901, "WLD", "Coal", "B", 99,
    1902, "WLD", "Coal", "A", 12
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  win_1901 <- won[won$year == 1901, ]
  testthat::expect_equal(win_1901$source, "A")
  testthat::expect_equal(win_1901$value, 11)

  # With the override off, B keeps the isolated 1901 cell.
  won_off <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    continuity_override = FALSE,
    verbose = FALSE
  )
  testthat::expect_equal(won_off[won_off$year == 1901, ]$source, "B")
})

testthat::test_that("continuity never reverts to a measure-demoted source", {
  # Etemad (rank 1, measure-flagged) wins 1900 and 1902 as a lone demoted
  # reporter. OWID (rank 4, measure-consistent) wins the contested 1901 via
  # the penalty. The isolated 1901 flip must NOT be smoothed back to Etemad:
  # continuity never undoes the measure penalty.
  measure_basis <- tibble::tibble(source = "Etemad", category = "Oil")
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "SAU", "Oil", "Etemad", 2.60,
    1901, "SAU", "Oil", "Etemad", 2.70,
    1901, "SAU", "Oil", "OWID", 0.036,
    1902, "SAU", "Oil", "Etemad", 2.80
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Etemad = 1L, OWID = 4L),
    .by = c("region", "category"),
    measure = list(basis = measure_basis),
    verbose = FALSE
  )

  win_1901 <- won[won$year == 1901, ]
  testthat::expect_equal(win_1901$source, "OWID")
  testthat::expect_equal(win_1901$value, 0.036)
  testthat::expect_false(win_1901$measure_demoted)
})

testthat::test_that("continuity override leaves a genuine two-year run in place", {
  # B (rank 1) wins 1901 AND 1902: a real switch, not a single-year tooth.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "A", 10,
    1901, "WLD", "Coal", "A", 11,
    1901, "WLD", "Coal", "B", 98,
    1902, "WLD", "Coal", "A", 12,
    1902, "WLD", "Coal", "B", 99,
    1903, "WLD", "Coal", "A", 13
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  testthat::expect_equal(won[won$year == 1901, ]$source, "B")
  testthat::expect_equal(won[won$year == 1902, ]$source, "B")
})

# Verbose tie reporting ---------------------------------------------------------

testthat::test_that("verbose mode reports name-order tie resolution", {
  # A and B tie on rank, coverage, and (absent) quality in the single 1900
  # cell, so ascending source name decides and verbose mode must say so.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "A", 10,
    1900, "WLD", "Coal", "B", 20
  )

  msgs <- testthat::capture_messages(
    won <- whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(A = 4L, B = 4L),
      .by = c("region", "category"),
      verbose = TRUE
    )
  )

  testthat::expect_true(any(grepl("name resolved 1 cell tie", msgs)))
  testthat::expect_equal(won$source, "A")
})

# Deterministic output ordering ------------------------------------------------

testthat::test_that("output is ordered by .by then time regardless of input order", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1902, "WLD", "Coal", "A", 3,
    1900, "WLD", "Coal", "A", 1,
    1901, "ARG", "Coal", "A", 5,
    1901, "WLD", "Coal", "A", 2
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(A = 1L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  testthat::expect_equal(won$region, c("ARG", "WLD", "WLD", "WLD"))
  testthat::expect_equal(won$year, c(1901, 1900, 1901, 1902))
  testthat::expect_equal(
    names(won),
    c(
      "year",
      "region",
      "category",
      "source",
      "value",
      "n_sources",
      "source_rank",
      "effective_rank",
      "measure_demoted",
      "method_source"
    )
  )
})

# Global (no .by) consolidation ------------------------------------------------

testthat::test_that("consolidate_sources keys cells by time alone when .by is NULL", {
  panel <- tibble::tribble(
    ~year, ~source, ~value,
    1900, "OWID", 10,
    1900, "Malanima", 20,
    1901, "Malanima", 21
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Malanima = 4L),
    .by = NULL,
    verbose = FALSE
  )

  testthat::expect_equal(nrow(won), 2L)
  testthat::expect_equal(won[won$year == 1900, ]$source, "OWID")
  testthat::expect_equal(won[won$year == 1901, ]$source, "Malanima")
})

# Duplicate rows abort ---------------------------------------------------------

testthat::test_that("consolidate_sources aborts on duplicate source-cell rows", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "OWID", 10,
    1900, "WLD", "Coal", "OWID", 12
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(OWID = 1L),
      .by = c("region", "category"),
      verbose = FALSE
    ),
    "one row per source per cell"
  )
})

# Per-source quality variants --------------------------------------------------

# BOKU contributes two data-tier variants of the same 1919 cell (an Estimated
# and an Interpolated figure), the pattern the energy-hist panel carries into
# its own tier tie-break. IEA reports the cell once at a worse priority.
variant_panel <- tibble::tribble(
  ~year, ~region, ~category, ~source, ~value, ~tier,
  1919, "AUT", "Food_feed", "BOKU", 1.5, "Estimated",
  1919, "AUT", "Food_feed", "BOKU", 9.9, "Interpolated",
  1919, "AUT", "Food_feed", "IEA", 3.0, "Observed"
)

consolidate_variants <- function(panel, levels = tier_levels, ...) {
  whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(BOKU = 2L, IEA = 5L),
    .by = c("region", "category"),
    tie_break = list(
      quality_col = "tier",
      quality_levels = levels,
      quality_variants = TRUE
    ),
    ...
  )
}

testthat::test_that("quality_variants keeps a source's best tier variant", {
  won <- consolidate_variants(variant_panel, verbose = FALSE)

  # BOKU outranks IEA, and its Estimated variant outranks its Interpolated one.
  testthat::expect_equal(nrow(won), 1L)
  testthat::expect_equal(won$source, "BOKU")
  testthat::expect_equal(won$tier, "Estimated")
  testthat::expect_equal(won$value, 1.5)
  # The collapsed variant must not inflate the contesting-source count.
  testthat::expect_equal(won$n_sources, 2L)

  # The variant is chosen by `quality_levels` order, not by row order: reversing
  # the ordering hands the cell to the Interpolated row.
  reversed <- consolidate_variants(
    variant_panel,
    levels = rev(tier_levels),
    verbose = FALSE
  )
  testthat::expect_equal(reversed$tier, "Interpolated")
  testthat::expect_equal(reversed$value, 9.9)
})

testthat::test_that("quality_variants is opt-in and off by default", {
  # The same panel aborts under the default: a source with two rows in one cell
  # is a double-count until the caller says otherwise.
  testthat::expect_error(
    whep::consolidate_sources(
      variant_panel,
      value_col = value,
      source_col = source,
      priority = c(BOKU = 2L, IEA = 5L),
      .by = c("region", "category"),
      tie_break = list(quality_col = "tier", quality_levels = tier_levels),
      verbose = FALSE
    ),
    "one row per source per cell"
  )

  # It also needs a quality column to resolve the variants with.
  testthat::expect_error(
    whep::consolidate_sources(
      variant_panel,
      value_col = value,
      source_col = source,
      priority = c(BOKU = 2L, IEA = 5L),
      .by = c("region", "category"),
      tie_break = list(quality_variants = TRUE),
      verbose = FALSE
    ),
    "requires `tie_break\\$quality_col`"
  )
})

testthat::test_that("quality_variants still aborts on unresolvable duplicates", {
  # Two rows sharing source, cell AND tier are a true duplicate, not a variant.
  same_tier <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value, ~tier,
    1919, "AUT", "Food_feed", "BOKU", 1.5, "Estimated",
    1919, "AUT", "Food_feed", "BOKU", 9.9, "Estimated"
  )
  testthat::expect_error(
    consolidate_variants(same_tier, verbose = FALSE),
    "one row per source per cell and quality level"
  )

  # Two variants whose tiers are both outside `quality_levels` tie for best
  # rank, and resolving that would need a tie-break the caller never stated.
  unlisted <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value, ~tier,
    1919, "AUT", "Food_feed", "BOKU", 1.5, "Guessed",
    1919, "AUT", "Food_feed", "BOKU", 9.9, "Assumed"
  )
  testthat::expect_error(
    consolidate_variants(unlisted, verbose = FALSE),
    "tie on best quality rank"
  )
})

testthat::test_that("verbose mode reports resolved quality variants", {
  msgs <- testthat::capture_messages(
    consolidate_variants(variant_panel, verbose = TRUE)
  )
  testthat::expect_true(any(grepl("Resolved 1 per-source cell variant", msgs)))
})

testthat::test_that("positive coverage counts the surviving best variant", {
  # Pins the ordering of the two options: variants are resolved BEFORE coverage
  # is counted. BOKU's 1919 coverage therefore comes from the Estimated 0 that
  # wins its variant contest, not from the Interpolated 4 that loses it, so
  # BOKU covers one positive year against Zed's two and Zed takes 1919 --
  # against the ascending name order, which would have picked BOKU.
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value, ~tier,
    1919, "AUT", "Food_feed", "BOKU", 0, "Estimated",
    1919, "AUT", "Food_feed", "BOKU", 4, "Interpolated",
    1920, "AUT", "Food_feed", "BOKU", 3, "Estimated",
    1919, "AUT", "Food_feed", "Zed", 9, "Observed",
    1920, "AUT", "Food_feed", "Zed", 8, "Observed"
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(BOKU = 4L, Zed = 4L),
    .by = c("region", "category"),
    tie_break = list(
      coverage = "positive",
      quality_col = "tier",
      quality_levels = tier_levels,
      quality_variants = TRUE
    ),
    verbose = FALSE
  )

  win_1919 <- won[won$year == 1919, ]
  testthat::expect_equal(win_1919$source, "Zed")
  testthat::expect_equal(win_1919$value, 9)
  testthat::expect_equal(win_1919$n_sources, 2L)
})

testthat::test_that("quality_variants is inert on a panel without variants", {
  # Turning the option on must not change a panel that already holds one row
  # per source per cell: the resolution only ever drops losing variants.
  panel <- variant_panel[variant_panel$tier != "Interpolated", ]

  opted_in <- consolidate_variants(panel, verbose = FALSE)
  plain <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(BOKU = 2L, IEA = 5L),
    .by = c("region", "category"),
    tie_break = list(quality_col = "tier", quality_levels = tier_levels),
    verbose = FALSE
  )

  testthat::expect_equal(opted_in, plain)
})

# Scoped priority (issue 393) --------------------------------------------------

# One source pinned above the other inside a single category. The same two
# sources contest both categories, so whatever the scope does in Coal it must
# not do in Oil -- which is the whole point of scoping rather than restating
# the source's global rank.
scoped_panel <- tibble::tribble(
  ~year, ~region, ~category, ~source, ~value,
  1900, "WLD", "Coal", "OWID", 10,
  1900, "WLD", "Coal", "Smil", 20,
  1900, "WLD", "Oil", "OWID", 30,
  1900, "WLD", "Oil", "Smil", 40
)

scoped_priority <- tibble::tribble(
  ~source, ~category, ~rank,
  "OWID", NA_character_, 1L,
  "Smil", NA_character_, 4L,
  "Smil", "Coal", 0L
)

testthat::test_that("a scoped priority entry outranks its source's own tier", {
  won <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = scoped_priority,
    .by = c("region", "category"),
    verbose = FALSE
  )

  coal <- won[won$category == "Coal", ]
  oil <- won[won$category == "Oil", ]

  # Scoped rank 0 wins Coal; the unscoped rank 4 still loses Oil.
  testthat::expect_equal(coal$source, "Smil")
  testthat::expect_equal(coal$value, 20)
  testthat::expect_equal(coal$source_rank, 0L)
  testthat::expect_equal(coal$method_source, "priority_scoped")
  testthat::expect_equal(oil$source, "OWID")
  testthat::expect_equal(oil$value, 30)
  testthat::expect_equal(oil$source_rank, 1L)
  testthat::expect_equal(oil$method_source, "priority")
})

testthat::test_that("priority_scope = 'source' reads the table unscoped", {
  # The sensitivity run: the same table with its scoped entries ignored is
  # exactly what it expressed before scoping existed, so Coal reverts to OWID.
  unscoped <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = scoped_priority,
    .by = c("region", "category"),
    priority_scope = "source",
    verbose = FALSE
  )

  testthat::expect_equal(unscoped$source, c("OWID", "OWID"))
  testthat::expect_equal(unscoped$value, c(10, 30))
  testthat::expect_equal(unique(unscoped$method_source), "priority")

  # And it matches what the plain named vector of the unscoped ranks gives.
  plain <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, Smil = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(unscoped, plain)
})

testthat::test_that("priority_scope rejects an unknown value", {
  testthat::expect_error(
    whep::consolidate_sources(
      scoped_panel,
      value_col = value,
      source_col = source,
      priority = scoped_priority,
      .by = c("region", "category"),
      priority_scope = "category",
      verbose = FALSE
    ),
    class = "rlang_error"
  )
})

testthat::test_that("a wider priority table must name its rank column", {
  # Silently taking column 2 as the rank and discarding the rest is how a
  # scope key becomes a published number from the wrong source.
  unnamed <- tibble::tribble(
    ~src, ~rnk, ~category,
    "OWID", 1L, NA_character_,
    "Smil", 4L, NA_character_
  )

  testthat::expect_error(
    whep::consolidate_sources(
      scoped_panel,
      value_col = value,
      source_col = source,
      priority = unnamed,
      .by = c("region", "category"),
      verbose = FALSE
    ),
    "scoped `priority` table needs"
  )
})

testthat::test_that("a priority key column absent from data aborts", {
  bad <- tibble::tribble(
    ~source, ~sector, ~rank,
    "OWID", NA_character_, 1L,
    "Smil", "Industry", 0L
  )

  testthat::expect_error(
    whep::consolidate_sources(
      scoped_panel,
      value_col = value,
      source_col = source,
      priority = bad,
      .by = c("region", "category"),
      verbose = FALSE
    ),
    "key column"
  )
})

testthat::test_that("duplicate priority entries abort rather than pick one", {
  dup <- tibble::tribble(
    ~source, ~category, ~rank,
    "OWID", NA_character_, 1L,
    "OWID", NA_character_, 9L,
    "Smil", NA_character_, 4L
  )

  testthat::expect_error(
    whep::consolidate_sources(
      scoped_panel,
      value_col = value,
      source_col = source,
      priority = dup,
      .by = c("region", "category"),
      verbose = FALSE
    ),
    "more than one rank"
  )
})

testthat::test_that("equally specific priority entries that disagree abort", {
  # `Smil` x Coal and `Smil` x WLD are both one key deep and give different
  # ranks, so the winner would depend on the order of the priority table.
  ambiguous <- tibble::tribble(
    ~source, ~category, ~region, ~rank,
    "OWID", NA_character_, NA_character_, 1L,
    "Smil", "Coal", NA_character_, 0L,
    "Smil", NA_character_, "WLD", 3L
  )

  testthat::expect_error(
    whep::consolidate_sources(
      scoped_panel,
      value_col = value,
      source_col = source,
      priority = ambiguous,
      .by = c("region", "category"),
      verbose = FALSE
    ),
    "equally specific"
  )
})

testthat::test_that("the most specific matching priority entry wins", {
  # Two keys deep beats one key deep, so no abort and the deepest rank applies.
  nested <- tibble::tribble(
    ~source, ~category, ~region, ~rank,
    "OWID", NA_character_, NA_character_, 1L,
    "Smil", NA_character_, NA_character_, 4L,
    "Smil", "Coal", NA_character_, 3L,
    "Smil", "Coal", "WLD", 0L
  )

  won <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = nested,
    .by = c("region", "category"),
    verbose = FALSE
  )

  coal <- won[won$category == "Coal", ]
  testthat::expect_equal(coal$source, "Smil")
  testthat::expect_equal(coal$source_rank, 0L)
})

testthat::test_that("an empty scoped priority table falls back for every row", {
  # Nothing matches, so every source takes the documented `drop_at - 1L`
  # fallback rather than erroring on a table with no rows to index by.
  empty <- tibble::tibble(
    source = character(0),
    category = character(0),
    rank = integer(0)
  )

  won <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = empty,
    .by = c("region", "category"),
    drop_at = 10L,
    verbose = FALSE
  )

  testthat::expect_equal(nrow(won), 2L)
  testthat::expect_equal(unique(won$source_rank), 9L)
  # All ranks equal, so the name order settles both cells.
  testthat::expect_equal(won$source, c("OWID", "OWID"))
})

testthat::test_that("verbose reports how many rows took a scoped rank", {
  testthat::expect_message(
    whep::consolidate_sources(
      scoped_panel,
      value_col = value,
      source_col = source,
      priority = scoped_priority,
      .by = c("region", "category"),
      verbose = TRUE
    ),
    "scope-specific priority rank"
  )
})

# Continuity exemption (issue 393) ---------------------------------------------

# Anchor is a 20-year milestone grid meant to be interpolated between; Annual
# reports every year at a lower priority. Every anchor sits inside Annual's run
# and so reads as an isolated single-year flip.
anchor_panel <- tibble::tribble(
  ~year, ~region, ~category, ~source, ~value,
  1900, "WLD", "Coal", "Annual", 1,
  1900, "WLD", "Coal", "Anchor", 100,
  1901, "WLD", "Coal", "Annual", 2,
  1902, "WLD", "Coal", "Annual", 3,
  1903, "WLD", "Coal", "Annual", 4,
  1904, "WLD", "Coal", "Annual", 5,
  1905, "WLD", "Coal", "Annual", 6,
  1905, "WLD", "Coal", "Anchor", 105,
  1906, "WLD", "Coal", "Annual", 7,
  1907, "WLD", "Coal", "Annual", 8
)

testthat::test_that("continuity strips a sparse source's anchors by default", {
  won <- whep::consolidate_sources(
    anchor_panel,
    value_col = value,
    source_col = source,
    priority = c(Anchor = 1L, Annual = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )

  # 1900 is the series start, so it has no preceding period and survives; 1905
  # sits inside Annual's run, is read as an isolated flip and is reverted.
  testthat::expect_equal(won$source[won$year == 1905], "Annual")
  testthat::expect_equal(won$value[won$year == 1905], 6)
})

testthat::test_that("continuity exempt keeps a sparse source's anchors", {
  won <- whep::consolidate_sources(
    anchor_panel,
    value_col = value,
    source_col = source,
    priority = c(Anchor = 1L, Annual = 4L),
    .by = c("region", "category"),
    continuity_override = list(exempt = ~ source == "Anchor"),
    verbose = FALSE
  )

  testthat::expect_equal(won$source[won$year == 1905], "Anchor")
  testthat::expect_equal(won$value[won$year == 1905], 105)
  testthat::expect_equal(won$method_source[won$year == 1905], "priority")
  # The exemption changes nothing where the override was not going to fire.
  testthat::expect_equal(won$source[won$year == 1903], "Annual")
})

testthat::test_that("continuity adjacency chooses what counts as flanking", {
  # A half-step time axis: the flanking periods sit 0.5 apart, so "step" sees
  # no adjacency and leaves the flip, while "within" reverts it.
  fine <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900.0, "WLD", "Coal", "A", 1,
    1900.5, "WLD", "Coal", "A", 2,
    1900.5, "WLD", "Coal", "B", 99,
    1901.0, "WLD", "Coal", "A", 3
  )

  step <- whep::consolidate_sources(
    fine,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  within <- whep::consolidate_sources(
    fine,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    continuity_override = list(adjacency = "within"),
    verbose = FALSE
  )

  testthat::expect_equal(step$source[step$year == 1900.5], "B")
  testthat::expect_equal(within$source[within$year == 1900.5], "A")
  testthat::expect_equal(
    within$method_source[within$year == 1900.5],
    "continuity"
  )
})

testthat::test_that("continuity_override validates its options", {
  testthat::expect_error(
    whep::consolidate_sources(
      anchor_panel,
      value_col = value,
      source_col = source,
      priority = c(Anchor = 1L, Annual = 4L),
      .by = c("region", "category"),
      continuity_override = list(adjacency = "loose"),
      verbose = FALSE
    ),
    class = "rlang_error"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      anchor_panel,
      value_col = value,
      source_col = source,
      priority = c(Anchor = 1L, Annual = 4L),
      .by = c("region", "category"),
      continuity_override = "yes",
      verbose = FALSE
    ),
    "must be"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      anchor_panel,
      value_col = value,
      source_col = source,
      priority = c(Anchor = 1L, Annual = 4L),
      .by = c("region", "category"),
      continuity_override = list(exempt = "source == 'Anchor'"),
      verbose = FALSE
    ),
    "one-sided formula"
  )
})

# Coverage grain (issue 393) ---------------------------------------------------

# Broad and Thin are the same rank. Inside the contested subcategory Thin
# covers more years, but across the whole category Broad covers far more, so
# the two grains decide the tie differently.
grain_panel <- tibble::tribble(
  ~year, ~region, ~category, ~subcategory, ~source, ~value,
  1900, "WLD", "Coal", "Hard", "Broad", 1,
  1901, "WLD", "Coal", "Hard", "Broad", 2,
  1900, "WLD", "Coal", "Soft", "Broad", 3,
  1901, "WLD", "Coal", "Soft", "Broad", 4,
  1902, "WLD", "Coal", "Soft", "Broad", 5,
  1903, "WLD", "Coal", "Soft", "Broad", 6,
  1900, "WLD", "Coal", "Hard", "Thin", 99,
  1901, "WLD", "Coal", "Hard", "Thin", 98,
  1902, "WLD", "Coal", "Hard", "Thin", 97
)

testthat::test_that("coverage_by counts coverage at a coarser grain", {
  cell_grain <- whep::consolidate_sources(
    grain_panel,
    value_col = value,
    source_col = source,
    priority = c(Broad = 4L, Thin = 4L),
    .by = c("region", "category", "subcategory"),
    continuity_override = FALSE,
    verbose = FALSE
  )
  coarse <- whep::consolidate_sources(
    grain_panel,
    value_col = value,
    source_col = source,
    priority = c(Broad = 4L, Thin = 4L),
    .by = c("region", "category", "subcategory"),
    tie_break = list(coverage_by = c("region", "category")),
    continuity_override = FALSE,
    verbose = FALSE
  )

  hard <- function(won) won[won$subcategory == "Hard" & won$year == 1900, ]

  # At the cell grain Thin covers 3 Hard years against Broad's 2 and wins.
  testthat::expect_equal(hard(cell_grain)$source, "Thin")
  testthat::expect_equal(hard(cell_grain)$method_source, "coverage")
  # At the category grain Broad covers 6 cells against Thin's 3 and wins.
  testthat::expect_equal(hard(coarse)$source, "Broad")
  testthat::expect_equal(hard(coarse)$method_source, "coverage")
})

testthat::test_that("coverage_by = character(0) counts across the panel", {
  won <- whep::consolidate_sources(
    grain_panel,
    value_col = value,
    source_col = source,
    priority = c(Broad = 4L, Thin = 4L),
    .by = c("region", "category", "subcategory"),
    tie_break = list(coverage_by = character(0)),
    continuity_override = FALSE,
    verbose = FALSE
  )

  hard <- won[won$subcategory == "Hard" & won$year == 1900, ]
  testthat::expect_equal(hard$source, "Broad")
})

testthat::test_that("coverage_by must be a subset of .by", {
  testthat::expect_error(
    whep::consolidate_sources(
      grain_panel,
      value_col = value,
      source_col = source,
      priority = c(Broad = 4L, Thin = 4L),
      .by = c("region", "category", "subcategory"),
      tie_break = list(coverage_by = c("region", "year")),
      verbose = FALSE
    ),
    "not in `.by`"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      grain_panel,
      value_col = value,
      source_col = source,
      priority = c(Broad = 4L, Thin = 4L),
      .by = c("region", "category", "subcategory"),
      tie_break = list(coverage_by = 1L),
      verbose = FALSE
    ),
    "character vector"
  )
})

# method_source provenance (issue 393) -----------------------------------------

testthat::test_that("method_source names the stage that decided each cell", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~tier, ~value,
    # Only one source reports 1900.
    1900, "WLD", "Coal", "A", "Observed", 1,
    # The higher-ranked source reports 1901 as NA.
    1901, "WLD", "Coal", "A", "Observed", 2,
    1901, "WLD", "Coal", "B", "Observed", NA_real_,
    # Plain rank decides 1902.
    1902, "WLD", "Coal", "A", "Observed", 3,
    1902, "WLD", "Coal", "C", "Observed", 30,
    # Equal rank and equal coverage, decided by quality tier, at 1903.
    1903, "WLD", "Coal", "D", "Observed", 4,
    1903, "WLD", "Coal", "E", "Modeled", 40
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, C = 1L, A = 4L, D = 4L, E = 4L),
    .by = c("region", "category"),
    tie_break = list(
      coverage = FALSE,
      quality_col = "tier",
      quality_levels = tier_levels
    ),
    continuity_override = FALSE,
    verbose = FALSE
  )

  testthat::expect_equal(
    won$method_source,
    c("sole_source", "nonmissing", "priority", "quality")
  )
  testthat::expect_equal(won$source, c("A", "A", "C", "D"))
})

testthat::test_that("method_source reports a name-order tie and a reversion", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "Aaa", 1,
    1900, "WLD", "Coal", "Bbb", 2
  )

  won <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(Aaa = 4L, Bbb = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(won$method_source, "name_order")

  flip <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    1900, "WLD", "Coal", "A", 10,
    1901, "WLD", "Coal", "A", 11,
    1901, "WLD", "Coal", "B", 99,
    1902, "WLD", "Coal", "A", 12
  )
  reverted <- whep::consolidate_sources(
    flip,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(
    reverted$method_source[reverted$year == 1901],
    "continuity"
  )
})

testthat::test_that("method_source is a reserved output column", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value, ~method_source,
    1900, "WLD", "Coal", "A", 1, "mine"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(A = 1L),
      .by = c("region", "category"),
      verbose = FALSE
    ),
    "reserved output column"
  )
})

# Precision pooling mode (Policies 7 & 8) --------------------------------------

testthat::test_that("mode = 'priority' preserves bitwise parity with default", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source,    ~fao_flag, ~value,
    1900,  "WLD",   "Coal",    "A",        "A",       10,
    1901,  "WLD",   "Coal",    "A",        "A",       11,
    1901,  "WLD",   "Coal",    "B",        "E",       99,
    1902,  "WLD",   "Coal",    "A",        "A",       12,
    1900,  "SAU",   "Oil",     "Etemad",   "I",       2.70,
    1900,  "SAU",   "Oil",     "OWID",     "A",       0.036
  )
  prio <- c(B = 1L, Etemad = 1L, A = 4L, OWID = 4L)
  mb <- tibble::tibble(source = "Etemad", category = "Oil")

  default_res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = c("region", "category"),
    measure = list(basis = mb),
    verbose = FALSE
  )
  explicit_res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = c("region", "category"),
    measure = list(basis = mb),
    mode = "priority",
    include_uncertainty = FALSE,
    verbose = FALSE
  )

  testthat::expect_identical(explicit_res, default_res)
  testthat::expect_equal(
    names(explicit_res),
    c(
      "year",
      "region",
      "category",
      "source",
      "fao_flag",
      "value",
      "n_sources",
      "source_rank",
      "effective_rank",
      "measure_demoted",
      "method_source"
    )
  )
  testthat::expect_false("method_consolidation" %in% names(explicit_res))
  testthat::expect_false("value_sd_log" %in% names(explicit_res))
  testthat::expect_false("conflict_flag" %in% names(explicit_res))

  unc_res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = c("region", "category"),
    measure = list(basis = mb),
    mode = "priority",
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  testthat::expect_identical(
    unc_res[names(default_res)],
    default_res
  )
  testthat::expect_true(all(
    c("value_sd_log", "conflict_flag") %in% names(unc_res)
  ))
  row_1901 <- unc_res[unc_res$region == "WLD" & unc_res$year == 1901, ]
  testthat::expect_equal(row_1901$value_sd_log, 0.03)
  testthat::expect_true(row_1901$conflict_flag)
  row_oil <- unc_res[unc_res$region == "SAU" & unc_res$year == 1900, ]
  testthat::expect_equal(row_oil$value_sd_log, 0.03)
  testthat::expect_false(row_oil$conflict_flag)
})

testthat::test_that("mode = 'precision' matches analytical inverse-variance pooling", {
  panel <- tibble::tribble(
    ~year, ~region, ~source,    ~fao_flag, ~unit, ~value,
    2020,  "ESP",   "faostat",  "A",       "t",   100,
    2020,  "ESP",   "estimate", "E",       "t",   110
  )

  plain <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    verbose = FALSE
  )
  with_unc <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  w_a <- 1 / 0.03^2
  w_e <- 1 / 0.15^2
  expected_val <- exp((w_a * log(100) + w_e * log(110)) / (w_a + w_e))
  expected_sd <- 1 / sqrt(w_a + w_e)

  testthat::expect_equal(nrow(plain), 1L)
  testthat::expect_equal(plain$value, expected_val)
  testthat::expect_equal(plain$source, "estimate,faostat")
  testthat::expect_equal(plain$n_sources, 2L)
  testthat::expect_equal(plain$unit, "t")
  testthat::expect_equal(plain$fao_flag, "A")
  testthat::expect_equal(plain$method_source, "precision_pooled")
  testthat::expect_equal(plain$method_consolidation, "precision")
  testthat::expect_true(is.na(plain$source_rank))
  testthat::expect_true(is.na(plain$effective_rank))
  testthat::expect_false(plain$measure_demoted)
  testthat::expect_false("value_sd_log" %in% names(plain))
  testthat::expect_false("conflict_flag" %in% names(plain))

  testthat::expect_equal(with_unc$value, expected_val)
  testthat::expect_equal(with_unc$value_sd_log, expected_sd)
  testthat::expect_false(with_unc$conflict_flag)
  testthat::expect_lt(abs(with_unc$value - 100), abs(with_unc$value - 110))
})

testthat::test_that("mode = 'precision' supports custom reliability tables and vectors", {
  panel_flag <- tibble::tribble(
    ~year, ~region, ~source, ~flag,      ~value,
    2020,  "FRA",   "s1",    "high",     100,
    2020,  "FRA",   "s2",    "low",      120
  )
  rel_flag <- tibble::tribble(
    ~flag,  ~obs_sd_log,
    "high", 0.05,
    "low",  0.25
  )

  res_flag <- whep::consolidate_sources(
    panel_flag,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    reliability = rel_flag,
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  w1 <- 1 / 0.05^2
  w2 <- 1 / 0.25^2
  expected_val <- exp((w1 * log(100) + w2 * log(120)) / (w1 + w2))
  expected_sd <- 1 / sqrt(w1 + w2)

  testthat::expect_equal(res_flag$value, expected_val)
  testthat::expect_equal(res_flag$value_sd_log, expected_sd)

  # Named numeric vector keyed by source gives identical weights without flags.
  panel_no_flag <- panel_flag[c("year", "region", "source", "value")]
  res_vec <- whep::consolidate_sources(
    panel_no_flag,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    reliability = c(s1 = 0.05, s2 = 0.25),
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(res_vec$value, expected_val)
  testthat::expect_equal(res_vec$value_sd_log, expected_sd)

  # Data frame keyed by source_col gives identical weights.
  rel_src <- tibble::tibble(source = c("s1", "s2"), obs_sd_log = c(0.05, 0.25))
  res_src <- whep::consolidate_sources(
    panel_no_flag,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    reliability = rel_src,
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(res_src, res_vec)

  # Data frame keyed by both source and flag with wildcard fallback.
  rel_both <- tibble::tribble(
    ~source,       ~flag,        ~obs_sd_log,
    "s1",          "high",       0.05,
    "s2",          NA_character_, 0.25
  )
  res_both <- whep::consolidate_sources(
    panel_flag,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    reliability = rel_both,
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(res_both$value, expected_val)
  testthat::expect_equal(res_both$value_sd_log, expected_sd)

  # Per-row obs_sd_log column in data with NA falling back to fao_flag.
  panel_sd <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~obs_sd_log, ~value,
    2020,  "FRA",   "s1",    "I",       0.05,        100,
    2020,  "FRA",   "s2",    "I",       NA_real_,    120
  )
  res_sd <- whep::consolidate_sources(
    panel_sd,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(res_sd$value, expected_val)
  testthat::expect_equal(res_sd$value_sd_log, expected_sd)

  # No flag column and reliability = NULL uses equal default_sd = 0.20.
  res_eq <- whep::consolidate_sources(
    panel_no_flag,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(res_eq$value, sqrt(100 * 120))
  testthat::expect_equal(res_eq$value_sd_log, 0.20 / sqrt(2))
})

testthat::test_that("mode = 'precision' flags inter-source conflicts beyond conflict_z", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "ESP",   "s1",    "A",       100,
    2020,  "ESP",   "s2",    "A",       102,
    2021,  "ESP",   "s1",    "A",       100,
    2021,  "ESP",   "s2",    "A",       150
  )

  msgs <- testthat::capture_messages(
    res <- whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      conflict_z = 3,
      include_uncertainty = TRUE,
      verbose = TRUE
    )
  )

  testthat::expect_equal(res$conflict_flag, c(FALSE, TRUE))
  testthat::expect_equal(
    res$method_source,
    c("precision_pooled", "precision_conflict")
  )
  testthat::expect_true(any(grepl("inter-source conflict.*1 cell", msgs)))

  # Raising conflict_z above the observed |z| (~9.56) clears the conflict.
  relaxed <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    conflict_z = 12,
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(relaxed$conflict_flag, c(FALSE, FALSE))
  testthat::expect_equal(
    relaxed$method_source,
    c("precision_pooled", "precision_pooled")
  )
})

testthat::test_that("mode = 'precision' passes single-source cells through unchanged", {
  panel <- tibble::tribble(
    ~year, ~region, ~source,    ~fao_flag, ~unit, ~value,
    2019,  "ESP",   "faostat",  "A",       "t",   123.456789,
    2020,  "ESP",   "estimate", "E",       "t",   50
  )

  res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  testthat::expect_identical(res$value, c(123.456789, 50))
  testthat::expect_equal(res$source, c("faostat", "estimate"))
  testthat::expect_equal(res$fao_flag, c("A", "E"))
  testthat::expect_equal(res$unit, c("t", "t"))
  testthat::expect_equal(res$n_sources, c(1L, 1L))
  testthat::expect_equal(res$method_source, c("sole_source", "sole_source"))
  testthat::expect_equal(res$method_consolidation, c("precision", "precision"))
  testthat::expect_equal(res$value_sd_log, c(0.03, 0.15))
  testthat::expect_equal(res$conflict_flag, c(FALSE, FALSE))

  # Global (.by = NULL) passthrough and pooling works identically.
  global_res <- whep::consolidate_sources(
    panel[c("year", "source", "fao_flag", "value")],
    value_col = value,
    source_col = source,
    .by = NULL,
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(global_res$value, c(123.456789, 50))
  testthat::expect_equal(
    global_res$method_source,
    c("sole_source", "sole_source")
  )
})

testthat::test_that("mode = 'precision' handles NA, all-zero, and mixed zero cells", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "A",     "s1",    "A",       NA_real_,
    2020,  "A",     "s2",    "E",       NA_real_,
    2021,  "A",     "s1",    "A",       NA_real_,
    2021,  "A",     "s2",    "E",       50,
    2020,  "B",     "s1",    "A",       0,
    2020,  "B",     "s2",    "E",       0,
    2021,  "B",     "s1",    "A",       0,
    2020,  "C",     "s1",    "A",       100,
    2020,  "C",     "s2",    "I",       0
  )

  res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  r_na <- res[res$region == "A" & res$year == 2020, ]
  testthat::expect_true(is.na(r_na$value))
  testthat::expect_true(is.na(r_na$source))
  testthat::expect_equal(r_na$n_sources, 0L)
  testthat::expect_equal(r_na$method_source, "all_missing")
  testthat::expect_true(is.na(r_na$value_sd_log))
  testthat::expect_false(r_na$conflict_flag)

  r_one <- res[res$region == "A" & res$year == 2021, ]
  testthat::expect_identical(r_one$value, 50)
  testthat::expect_equal(r_one$source, "s2")
  testthat::expect_equal(r_one$fao_flag, "E")
  testthat::expect_equal(r_one$n_sources, 1L)
  testthat::expect_equal(r_one$method_source, "nonmissing")
  testthat::expect_equal(r_one$value_sd_log, 0.15)
  testthat::expect_false(r_one$conflict_flag)

  r_zero <- res[res$region == "B" & res$year == 2020, ]
  testthat::expect_equal(r_zero$value, 0)
  testthat::expect_equal(r_zero$source, "s1,s2")
  testthat::expect_equal(r_zero$n_sources, 2L)
  testthat::expect_equal(r_zero$method_source, "precision_pooled")
  testthat::expect_equal(r_zero$value_sd_log, 0)
  testthat::expect_false(r_zero$conflict_flag)

  r_single_zero <- res[res$region == "B" & res$year == 2021, ]
  testthat::expect_equal(r_single_zero$value, 0)
  testthat::expect_equal(r_single_zero$n_sources, 1L)
  testthat::expect_equal(r_single_zero$method_source, "sole_source")
  testthat::expect_equal(r_single_zero$value_sd_log, 0)
  testthat::expect_false(r_single_zero$conflict_flag)

  r_mix <- res[res$region == "C" & res$year == 2020, ]
  testthat::expect_gt(r_mix$value, 90)
  testthat::expect_equal(r_mix$n_sources, 2L)
  testthat::expect_equal(r_mix$method_source, "precision_conflict")
  testthat::expect_true(r_mix$conflict_flag)
  testthat::expect_true(is.finite(r_mix$value_sd_log))
})

testthat::test_that("mode = 'precision' honours hard drop, measure demotion, variants, and row order", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source,  ~fao_flag, ~value,
    1960,  "SAU",   "Oil",     "Etemad", "A",       2.70,
    1960,  "SAU",   "Oil",     "OWID",   "E",       0.036,
    1960,  "SAU",   "Oil",     "Pinned", "A",       999,
    1900,  "GBR",   "Oil",     "Etemad", "A",       0.5,
    1960,  "ESP",   "Coal",    "S1",     "A",       100,
    1960,  "ESP",   "Coal",    "S2",     "E",       108
  )
  mb <- tibble::tibble(source = "Etemad", category = "Oil")
  panel_snapshot <- tibble::as_tibble(lapply(panel, data.table::copy))

  res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, S1 = 1L, S2 = 2L, Etemad = 3L, Pinned = 100L),
    .by = c("region", "category"),
    measure = list(basis = mb),
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  # Caller's input tibble must never be mutated in place.
  testthat::expect_identical(panel, panel_snapshot)

  # Pinned source is dropped before pooling; Etemad is excluded by measure
  # demotion so OWID passes through uncorrupted.
  sau <- res[res$region == "SAU", ]
  testthat::expect_identical(sau$value, 0.036)
  testthat::expect_equal(sau$source, "OWID")
  testthat::expect_equal(sau$n_sources, 1L)
  testthat::expect_false(sau$measure_demoted)
  testthat::expect_false(sau$conflict_flag)

  # Lone demoted reporter is preserved.
  gbr <- res[res$region == "GBR", ]
  testthat::expect_identical(gbr$value, 0.5)
  testthat::expect_equal(gbr$source, "Etemad")
  testthat::expect_true(gbr$measure_demoted)

  # Reversed and scrambled input rows produce bitwise-identical output.
  n <- nrow(panel)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  res_rev <- whep::consolidate_sources(
    panel[rev(seq_len(n)), ],
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, S1 = 1L, S2 = 2L, Etemad = 3L, Pinned = 100L),
    .by = c("region", "category"),
    measure = list(basis = mb),
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  res_scr <- whep::consolidate_sources(
    panel[scramble, ],
    value_col = value,
    source_col = source,
    priority = c(OWID = 1L, S1 = 1L, S2 = 2L, Etemad = 3L, Pinned = 100L),
    .by = c("region", "category"),
    measure = list(basis = mb),
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(res_rev, res)
  testthat::expect_identical(res_scr, res)

  # All-dropped input returns a properly typed zero-row tibble.
  pinned_only <- panel[panel$source == "Pinned", ]
  empty_res <- whep::consolidate_sources(
    pinned_only,
    value_col = value,
    source_col = source,
    priority = c(Pinned = 100L),
    .by = c("region", "category"),
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(nrow(empty_res), 0L)
  testthat::expect_identical(names(empty_res), names(res))
})

testthat::test_that("mode = 'precision' resolves quality_variants before pooling", {
  rel_tier <- tibble::tribble(
    ~flag,          ~obs_sd_log,
    "Observed",     0.03,
    "Estimated",    0.15,
    "Interpolated", 0.25
  )

  res <- whep::consolidate_sources(
    variant_panel,
    value_col = value,
    source_col = source,
    .by = c("region", "category"),
    tie_break = list(
      quality_col = "tier",
      quality_levels = tier_levels,
      quality_variants = TRUE
    ),
    mode = "precision",
    reliability = rel_tier,
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  # BOKU collapses to Estimated (1.5, sd=0.15) before pooling with IEA (3.0, sd=0.03).
  w_boku <- 1 / 0.15^2
  w_iea <- 1 / 0.03^2
  expected_val <- exp((w_boku * log(1.5) + w_iea * log(3.0)) / (w_boku + w_iea))

  testthat::expect_equal(res$n_sources, 2L)
  testthat::expect_equal(res$source, "BOKU,IEA")
  testthat::expect_equal(res$value, expected_val)
  testthat::expect_true(res$conflict_flag)
})

testthat::test_that("consolidate_sources validates mode, reliability, conflict_z, and uncertainty args", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "ESP",   "s1",    "A",       100,
    2020,  "ESP",   "s2",    "E",       105
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "median",
      verbose = FALSE
    ),
    class = "rlang_error"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "priority",
      verbose = FALSE
    ),
    "required"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      conflict_z = 0,
      verbose = FALSE
    ),
    "conflict_z"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      include_uncertainty = "yes",
      verbose = FALSE
    ),
    "include_uncertainty"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      reliability = c(0.05, 0.15),
      verbose = FALSE
    ),
    "uniquely named"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      reliability = tibble::tibble(
        flag = c("A", "A"),
        obs_sd_log = c(0.03, 0.05)
      ),
      verbose = FALSE
    ),
    "duplicate"
  )

  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      reliability = c(s1 = -0.05),
      verbose = FALSE
    ),
    "finite and positive"
  )

  no_flag <- panel[c("year", "region", "source", "value")]
  testthat::expect_error(
    whep::consolidate_sources(
      no_flag,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      reliability = tibble::tibble(flag = "A", obs_sd_log = 0.03),
      verbose = FALSE
    ),
    "keyed on flag"
  )

  neg_panel <- panel
  neg_panel$value[1] <- -10
  testthat::expect_error(
    whep::consolidate_sources(
      neg_panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      verbose = FALSE
    ),
    "Negative"
  )

  chr_panel <- panel
  chr_panel$value <- as.character(chr_panel$value)
  testthat::expect_error(
    whep::consolidate_sources(
      chr_panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      verbose = FALSE
    ),
    "numeric value column"
  )

  clash_panel <- panel
  clash_panel$method_consolidation <- "x"
  testthat::expect_error(
    whep::consolidate_sources(
      clash_panel,
      value_col = value,
      source_col = source,
      .by = "region",
      mode = "precision",
      verbose = FALSE
    ),
    "reserved output column"
  )
})

testthat::test_that("vectorized precision pooling matches pool_sources_precision and preserves inputs", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2000L, "R1",    "s1",    "A",       100,
    2000L, "R1",    "s2",    "E",       112,
    2000L, "R1",    "s3",    "I",       95,
    2000L, "R1",    "s4",    "T",       104,
    2001L, "R1",    "s1",    "A",       0,
    2001L, "R1",    "s2",    "E",       0,
    2002L, "R1",    "s1",    "A",       0,
    2002L, "R1",    "s2",    "E",       50,
    2003L, "R1",    "s1",    "A",       NA_real_,
    2003L, "R1",    "s2",    "E",       NA_real_,
    2004L, "R1",    "s2",    "E",       250
  )
  panel_orig <- data.table::copy(panel)
  corr_tbl <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "s1",      "s2",      0.55,
    "s2",      "s3",      0.30
  )

  for (sc in list(NULL, corr_tbl)) {
    res <- whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "region",
      time_col = year,
      mode = "precision",
      include_uncertainty = TRUE,
      source_correlation = sc,
      verbose = FALSE
    )
    ref <- whep::pool_sources_precision(
      panel,
      value_col = value,
      source_col = source,
      time_col = year,
      .by = "region",
      options = list(flag_col = "fao_flag"),
      source_correlation = sc
    )
    testthat::expect_equal(res$value, ref$value, tolerance = 1e-12)
    testthat::expect_equal(res$value_sd_log, ref$sd_log, tolerance = 1e-12)
    testthat::expect_identical(res$source, ref$sources)
    testthat::expect_identical(res$n_sources, ref$n_sources)
    testthat::expect_identical(res$conflict_flag, ref$conflict)
    testthat::expect_null(attr(res, ".internal.selfref"))
  }

  # Caller input columns must never be reordered in place
  testthat::expect_identical(panel, panel_orig)

  # Restricted provenance carries through priority and precision modes
  panel_r <- whep:::.mark_restricted_derived(panel)
  res_pr <- whep::consolidate_sources(
    panel_r,
    value_col = value,
    source_col = source,
    priority = c(s1 = 1L, s2 = 2L, s3 = 3L, s4 = 4L),
    .by = "region",
    time_col = year,
    verbose = FALSE
  )
  res_pc <- whep::consolidate_sources(
    panel_r,
    value_col = value,
    source_col = source,
    .by = "region",
    time_col = year,
    mode = "precision",
    verbose = FALSE
  )
  testthat::expect_identical(whep::whep_data_access(res_pr), "restricted")
  testthat::expect_identical(whep::whep_data_access(res_pc), "restricted")
})

# Offline invariants, edge cases, validation, and provenance -------------------

testthat::test_that("priority mode is deterministic across row permutations and idempotent", {
  panel <- tibble::tribble(
    ~year, ~region, ~category, ~source,  ~tier,          ~value,
    1900,  "WLD",   "Coal",    "OWID",   "Observed",     10,
    1900,  "WLD",   "Coal",    "Smil",   "Estimated",    20,
    1901,  "WLD",   "Coal",    "OWID",   "Observed",     11,
    1901,  "WLD",   "Coal",    "Smil",   "Estimated",    21,
    1901,  "WLD",   "Coal",    "Malan",  "Observed",     99,
    1902,  "WLD",   "Coal",    "OWID",   "Observed",     12,
    1902,  "WLD",   "Coal",    "Smil",   "Estimated",    22,
    1900,  "SAU",   "Oil",     "Etemad", "Observed",     2.7,
    1900,  "SAU",   "Oil",     "OWID",   "Estimated",    0.04,
    1901,  "SAU",   "Oil",     "Etemad", "Observed",     2.8
  )
  prio <- tibble::tribble(
    ~source,  ~category,     ~rank,
    "Malan",  NA_character_, 0L,
    "Etemad", NA_character_, 1L,
    "OWID",   NA_character_, 2L,
    "Smil",   NA_character_, 4L,
    "Smil",   "Coal",        1L
  )
  mb <- tibble::tibble(source = "Etemad", category = "Oil")

  run_one <- function(df) {
    whep::consolidate_sources(
      df,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = c("region", "category"),
      measure = list(basis = mb),
      tie_break = list(quality_col = "tier", quality_levels = tier_levels),
      verbose = FALSE
    )
  }

  base <- run_one(panel)
  n <- nrow(panel)
  perm1 <- rev(seq_len(n))
  perm2 <- c(seq(3L, n, by = 3L), seq(1L, n, by = 3L), seq(2L, n, by = 3L))
  testthat::expect_identical(run_one(panel[perm1, ]), base)
  testthat::expect_identical(run_one(panel[perm2, ]), base)
  testthat::expect_null(attr(base, ".internal.selfref"))

  # Conservation of unique surviving cell count.
  n_cells <- nrow(dplyr::distinct(panel, region, category, year))
  testthat::expect_identical(nrow(base), n_cells)
  testthat::expect_true(all(base$n_sources >= 1L))
  testthat::expect_identical(sum(base$n_sources), nrow(panel))

  # Idempotency: re-consolidating the consolidated winners keeps exact values.
  stripped <- base[names(panel)]
  again <- run_one(stripped)
  testthat::expect_identical(again$source, base$source)
  testthat::expect_identical(again$value, base$value)
  testthat::expect_true(all(again$n_sources == 1L))
  testthat::expect_true(all(again$method_source == "sole_source"))
})

testthat::test_that("precision pooling obeys convex-hull, scale, variance, and dominance invariants", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~obs_sd_log, ~value,
    2000L, "R1",    "s1",    0.10,        100,
    2000L, "R1",    "s2",    0.20,        140,
    2000L, "R1",    "s3",    0.15,        120,
    2001L, "R1",    "s1",    0.10,        80,
    2001L, "R1",    "s2",    0.10,        80,
    2002L, "R1",    "s1",    0.05,        50,
    2002L, "R1",    "s2",    0.25,        90,
    2002L, "R1",    "s3",    0.25,        70,
    2002L, "R1",    "s4",    0.25,        60,
    2002L, "R1",    "s5",    0.25,        85
  )

  res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )

  # Convex-hull bounds: pooled value lies in [min(v_i), max(v_i)] per cell,
  # and variance strictly decreases below min(sd_i) under independence.
  bounds <- panel |>
    dplyr::summarise(
      v_min = min(value),
      v_max = max(value),
      sd_min = min(obs_sd_log),
      .by = c("region", "year")
    ) |>
    dplyr::arrange(region, year)
  testthat::expect_true(all(
    res$value >= bounds$v_min - 1e-12 & res$value <= bounds$v_max + 1e-12
  ))
  testthat::expect_true(all(res$value_sd_log < bounds$sd_min))

  # Agreement cell: identical values pool to exact value with no conflict.
  r2001 <- res[res$year == 2001L, ]
  testthat::expect_equal(r2001$value, 80, tolerance = 1e-12)
  testthat::expect_false(r2001$conflict_flag)

  # Scale equivariance: scaling values by alpha > 0 scales pooled value by
  # alpha and leaves log-SD and conflict_flag strictly invariant.
  alpha <- 3.5
  res_scaled <- whep::consolidate_sources(
    dplyr::mutate(panel, value = value * alpha),
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(res_scaled$value, alpha * res$value, tolerance = 1e-11)
  testthat::expect_equal(
    res_scaled$value_sd_log,
    res$value_sd_log,
    tolerance = 1e-12
  )
  testthat::expect_identical(res_scaled$conflict_flag, res$conflict_flag)

  # Higher-precision dominance: tightening s1's SD pulls pooled value closer to
  # s1 (100) in 2000.
  tight <- panel
  tight$obs_sd_log[tight$year == 2000L & tight$source == "s1"] <- 0.02
  res_tight <- whep::consolidate_sources(
    tight,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_lt(
    abs(res_tight$value[res_tight$year == 2000L] - 100),
    abs(res$value[res$year == 2000L] - 100)
  )

  # Positive source correlation strictly inflates pooled SD vs rho = 0 (no
  # double-counting of shared information), yet stays <= min(sd_i) for equal
  # SDs in 2001.
  sc <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "s1",      "s2",      0.6,
    "s2",      "s3",      0.3,
    "s4",      "s5",      0.4
  )
  res_corr <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    source_correlation = sc,
    verbose = FALSE
  )
  # Equal-SD correlated pair (2001, rho = 0.6): exact GLS SD = s*sqrt((1+rho)/2),
  # strictly above independent s/sqrt(2) (no double-counting) and below s.
  sd_2001_corr <- res_corr$value_sd_log[res_corr$year == 2001L]
  sd_2001_ind <- res$value_sd_log[res$year == 2001L]
  testthat::expect_equal(
    sd_2001_corr,
    0.10 * sqrt((1 + 0.6) / 2),
    tolerance = 1e-12
  )
  testthat::expect_gt(sd_2001_corr, sd_2001_ind)
  testthat::expect_lt(sd_2001_corr, 0.10)

  # Exact parity with pool_sources_precision() across k = 2, 3, 5 correlated.
  ref_corr <- whep::pool_sources_precision(
    panel,
    value_col = value,
    source_col = source,
    time_col = year,
    .by = "region",
    options = list(sd_col = "obs_sd_log"),
    source_correlation = sc
  )
  testthat::expect_equal(res_corr$value, ref_corr$value, tolerance = 1e-12)
  testthat::expect_equal(
    res_corr$value_sd_log,
    ref_corr$sd_log,
    tolerance = 1e-12
  )
  testthat::expect_identical(res_corr$conflict_flag, ref_corr$conflict)

  # Precision-mode idempotency on consolidated single-row-per-cell output.
  re_in <- res[c("year", "region", "source", "value")]
  re_in$obs_sd_log <- res$value_sd_log
  re_out <- whep::consolidate_sources(
    re_in,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(re_out$value, res$value)
  testthat::expect_identical(re_out$value_sd_log, res$value_sd_log)
  testthat::expect_true(all(re_out$method_source == "sole_source"))
})

testthat::test_that("correlated pooling matches pool_sources_precision for k=3,4,5 and mixed zero", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2000L, "R1",    "s1",    "A",       100,
    2000L, "R1",    "s2",    "E",       112,
    2000L, "R1",    "s3",    "I",       95,
    2001L, "R1",    "s1",    "A",       100,
    2001L, "R1",    "s2",    "E",       112,
    2001L, "R1",    "s3",    "I",       95,
    2001L, "R1",    "s4",    "T",       104,
    2002L, "R1",    "s1",    "A",       100,
    2002L, "R1",    "s2",    "E",       112,
    2002L, "R1",    "s3",    "I",       95,
    2002L, "R1",    "s4",    "T",       104,
    2002L, "R1",    "s5",    "F",       98,
    2003L, "R1",    "s1",    "A",       0,
    2003L, "R1",    "s2",    "E",       100,
    2003L, "R1",    "s3",    "I",       120,
    2004L, "R1",    "s4",    "T",       50,
    2004L, "R1",    "s6",    "E",       55
  )
  sc <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "s1",      "s2",      0.5,
    "s2",      "s3",      0.3,
    "s4",      "s5",      0.4
  )
  res <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    source_correlation = sc,
    verbose = FALSE
  )
  ref <- whep::pool_sources_precision(
    panel,
    value_col = value,
    source_col = source,
    time_col = year,
    .by = "region",
    options = list(flag_col = "fao_flag"),
    source_correlation = sc
  )
  testthat::expect_equal(res$value, ref$value, tolerance = 1e-12)
  testthat::expect_equal(res$value_sd_log, ref$sd_log, tolerance = 1e-12)
  testthat::expect_identical(res$source, ref$sources)
  testthat::expect_identical(res$conflict_flag, ref$conflict)
})

testthat::test_that("priority shapes, NA scope keys, agreeing ties, and fallback ranks work", {
  # 2-column priority df with custom column names AND reversed (rank, source).
  p_custom <- tibble::tibble(src = c("OWID", "Smil"), rnk = c(1L, 4L))
  p_rev <- tibble::tibble(rank = c(1L, 4L), source = c("OWID", "Smil"))
  r_custom <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = p_custom,
    .by = c("region", "category"),
    verbose = FALSE
  )
  r_rev <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = p_rev,
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_identical(r_custom, r_rev)

  # Named numeric vector, empty named vector, and NA rank fallback to drop_at-1.
  r_num <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = c(OWID = 1, Smil = NA_real_),
    .by = c("region", "category"),
    drop_at = 20L,
    verbose = FALSE
  )
  testthat::expect_equal(r_num$source, c("OWID", "OWID"))

  r_empty_vec <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = stats::setNames(integer(0), character(0)),
    .by = c("region", "category"),
    drop_at = 15L,
    verbose = FALSE
  )
  testthat::expect_equal(unique(r_empty_vec$source_rank), 14L)

  # Two equally specific entries that AGREE on rank do not abort.
  agreeing <- tibble::tribble(
    ~source, ~category,     ~region,       ~rank,
    "OWID",  NA_character_, NA_character_, 2L,
    "Smil",  "Coal",        NA_character_, 1L,
    "Smil",  NA_character_, "WLD",         1L
  )
  r_agree <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = agreeing,
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_equal(r_agree$source, c("Smil", "Smil"))
  testthat::expect_equal(r_agree$source_rank, c(1L, 1L))

  # NA scope key in data falls back to wildcard entry, not scoped entry.
  na_cat <- tibble::tribble(
    ~year, ~region, ~category,     ~source, ~value,
    1900,  "WLD",   NA_character_, "OWID",  10,
    1900,  "WLD",   NA_character_, "Smil",  20
  )
  r_na_cat <- whep::consolidate_sources(
    na_cat,
    value_col = value,
    source_col = source,
    priority = scoped_priority,
    .by = c("region", "category"),
    verbose = FALSE
  )
  testthat::expect_identical(r_na_cat$source, "OWID")
  testthat::expect_identical(r_na_cat$method_source, "priority")

  # priority_scope = "source" when all rows are scoped falls back to drop_at-1.
  only_scoped <- tibble::tribble(
    ~source, ~category, ~rank,
    "Smil",  "Coal",    0L
  )
  r_only_sc <- whep::consolidate_sources(
    scoped_panel,
    value_col = value,
    source_col = source,
    priority = only_scoped,
    .by = c("region", "category"),
    priority_scope = "source",
    drop_at = 12L,
    verbose = FALSE
  )
  testthat::expect_equal(unique(r_only_sc$source_rank), 11L)
})

testthat::test_that("continuity boundaries, multi-group isolation, factors, and verbose work", {
  # Multi-group boundary: last year of group A and first year of group B never
  # flank each other even when years are consecutive.
  two_grp <- tibble::tribble(
    ~year, ~region, ~source, ~value,
    1900,  "ARG",   "A",     10,
    1901,  "ARG",   "B",     99,
    1901,  "ARG",   "A",     11,
    1902,  "BRA",   "A",     12
  )
  r_grp <- whep::consolidate_sources(
    two_grp,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = "region",
    verbose = FALSE
  )
  testthat::expect_identical(
    r_grp$source[r_grp$region == "ARG" & r_grp$year == 1901],
    "B"
  )

  # Non-adjacent gap (2-year step) is NOT reverted under "step" or "within".
  gapped <- tibble::tribble(
    ~year, ~region, ~source, ~value,
    1900,  "WLD",   "A",     10,
    1902,  "WLD",   "A",     12,
    1902,  "WLD",   "B",     99,
    1904,  "WLD",   "A",     14
  )
  for (adj in c("step", "within")) {
    r_gap <- whep::consolidate_sources(
      gapped,
      value_col = value,
      source_col = source,
      priority = c(B = 1L, A = 4L),
      .by = "region",
      continuity_override = list(adjacency = adj),
      verbose = FALSE
    )
    testthat::expect_identical(r_gap$source[r_gap$year == 1902], "B")
  }

  # Flanking source absent in middle period cannot reclaim it; factor source
  # works through continuity; verbose emits drop + continuity messages.
  no_mid <- tibble::tribble(
    ~year, ~region, ~source, ~value,
    1900,  "WLD",   "A",     10,
    1901,  "WLD",   "B",     99,
    1902,  "WLD",   "A",     12
  )
  r_nomid <- whep::consolidate_sources(
    no_mid,
    value_col = value,
    source_col = source,
    priority = c(B = 1L, A = 4L),
    .by = "region",
    verbose = FALSE
  )
  testthat::expect_identical(r_nomid$source[r_nomid$year == 1901], "B")

  fac_flip <- tibble::tribble(
    ~period, ~region, ~src, ~val,
    1900,    "WLD",   "A",  10,
    1901,    "WLD",   "A",  11,
    1901,    "WLD",   "B",  99,
    1901,    "WLD",   "P",  999,
    1902,    "WLD",   "A",  12
  ) |>
    dplyr::mutate(src = factor(src, levels = c("A", "B", "P")))
  msgs <- testthat::capture_messages(
    r_fac <- whep::consolidate_sources(
      fac_flip,
      value_col = val,
      source_col = src,
      time_col = period,
      priority = c(B = 1L, A = 4L, P = 100L),
      .by = "region",
      verbose = TRUE
    )
  )
  testthat::expect_identical(
    as.character(r_fac$src[r_fac$period == 1901]),
    "A"
  )
  testthat::expect_true(any(grepl("Dropped 1 row", msgs)))
  testthat::expect_true(any(grepl("reverted 1 isolated", msgs)))

  # Single-row and 2-row inputs pass continuity early-exit cleanly.
  for (k in c(1L, 2L)) {
    sub_df <- no_mid[seq_len(k), ]
    r_sub <- whep::consolidate_sources(
      sub_df,
      value_col = value,
      source_col = source,
      priority = c(B = 1L, A = 4L),
      .by = "region",
      verbose = FALSE
    )
    testthat::expect_identical(nrow(r_sub), k)
  }
})

testthat::test_that("edge cases: 0-row, Inf/NaN, NA source, uncertainty, data.table aux, mocked rel", {
  # 0-row input in both modes (with and without include_uncertainty) plus
  # restricted provenance propagation.
  base_tbl <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "ESP",   "s1",    "A",       100,
    2020,  "ESP",   "s2",    "E",       110
  )
  res_tbl <- base_tbl |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  empty_res <- res_tbl[0L, ]

  e_pr <- whep::consolidate_sources(
    empty_res,
    value_col = value,
    source_col = source,
    priority = c(s1 = 1L),
    .by = "region",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  e_pc <- whep::consolidate_sources(
    empty_res,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(nrow(e_pr), 0L)
  testthat::expect_identical(nrow(e_pc), 0L)
  testthat::expect_true(all(
    c("value_sd_log", "conflict_flag") %in% names(e_pr)
  ))
  testthat::expect_true("method_consolidation" %in% names(e_pc))
  testthat::expect_identical(whep::whep_data_access(e_pr), "restricted")
  testthat::expect_identical(whep::whep_data_access(e_pc), "restricted")

  # Open input stays unmarked and passes whep_assert_publishable().
  open_out <- whep::consolidate_sources(
    base_tbl,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    verbose = FALSE
  )
  testthat::expect_identical(whep::whep_data_access(open_out), "unknown")
  testthat::expect_no_error(whep::whep_assert_publishable(open_out))

  # Inf / -Inf / NaN in precision mode are treated as non-finite missing.
  nonfin <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "R1",    "s1",    "A",       Inf,
    2020,  "R1",    "s2",    "E",       50,
    2021,  "R1",    "s1",    "A",       -Inf,
    2021,  "R1",    "s2",    "E",       50,
    2022,  "R1",    "s1",    "A",       NaN,
    2022,  "R1",    "s2",    "E",       50,
    2023,  "R1",    "s1",    "A",       Inf
  )
  r_nf <- whep::consolidate_sources(
    nonfin,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(r_nf$value[1L:3L], c(50, 50, 50))
  testthat::expect_equal(r_nf$method_source[1L:3L], rep("nonmissing", 3L))
  testthat::expect_true(is.na(r_nf$value[[4L]]))
  testthat::expect_identical(r_nf$method_source[[4L]], "all_missing")
  testthat::expect_identical(r_nf$n_sources[[4L]], 0L)

  # Priority mode with include_uncertainty = TRUE: zero winner -> sd 0,
  # all-NA -> sd NA, positive correlation raises |z| and flips conflict_flag.
  unc_p <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "R1",    "s1",    "A",       0,
    2021,  "R1",    "s1",    "A",       NA_real_,
    2022,  "R1",    "s1",    "A",       100,
    2022,  "R1",    "s2",    "A",       110
  )
  r_ind <- whep::consolidate_sources(
    unc_p,
    value_col = value,
    source_col = source,
    priority = c(s1 = 1L, s2 = 2L),
    .by = "region",
    include_uncertainty = TRUE,
    conflict_z = 3,
    verbose = FALSE
  )
  r_cor <- whep::consolidate_sources(
    unc_p,
    value_col = value,
    source_col = source,
    priority = c(s1 = 1L, s2 = 2L),
    .by = "region",
    include_uncertainty = TRUE,
    conflict_z = 3,
    source_correlation = tibble::tibble(
      source_a = "s1",
      source_b = "s2",
      rho = 0.85
    ),
    verbose = FALSE
  )
  testthat::expect_equal(r_ind$value_sd_log[[1L]], 0)
  testthat::expect_true(is.na(r_ind$value_sd_log[[2L]]))
  testthat::expect_false(r_ind$conflict_flag[[3L]])
  testthat::expect_true(r_cor$conflict_flag[[3L]])

  # Precedence of (source, flag) reliability table: exact > src > flag > default.
  rel_prec <- tibble::tribble(
    ~source,       ~flag,         ~obs_sd_log,
    "s1",          "A",           0.02,
    "s2",          NA_character_, 0.08,
    NA_character_, "E",           0.12
  )
  prec_p <- tibble::tribble(
    ~year, ~region, ~source, ~flag, ~value,
    2020,  "R1",    "s1",    "A",   100,
    2021,  "R1",    "s2",    "Z",   100,
    2022,  "R1",    "s3",    "E",   100,
    2023,  "R1",    "s4",    "Z",   100
  )
  r_rel <- whep::consolidate_sources(
    prec_p,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    reliability = rel_prec,
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(r_rel$value_sd_log, c(0.02, 0.08, 0.12, 0.20))

  # data.table auxiliary inputs (priority, measure$basis, source_correlation)
  # match tibble inputs with zero selfref leaks.
  p_aux <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~fao_flag, ~value,
    2020,  "ESP",   "Coal",    "s1",    "A",       100,
    2020,  "ESP",   "Coal",    "s2",    "E",       110
  )
  r_dt_pr <- whep::consolidate_sources(
    p_aux,
    value_col = value,
    source_col = source,
    priority = data.table::data.table(source = c("s1", "s2"), rank = c(1L, 2L)),
    .by = c("region", "category"),
    measure = list(
      basis = data.table::data.table(source = "s1", category = "Coal")
    ),
    verbose = FALSE
  )
  r_tb_pr <- whep::consolidate_sources(
    p_aux,
    value_col = value,
    source_col = source,
    priority = tibble::tibble(source = c("s1", "s2"), rank = c(1L, 2L)),
    .by = c("region", "category"),
    measure = list(basis = tibble::tibble(source = "s1", category = "Coal")),
    verbose = FALSE
  )
  testthat::expect_identical(r_dt_pr, r_tb_pr)
  testthat::expect_null(attr(r_dt_pr, ".internal.selfref"))

  r_dt_sc <- whep::consolidate_sources(
    p_aux,
    value_col = value,
    source_col = source,
    .by = c("region", "category"),
    mode = "precision",
    include_uncertainty = TRUE,
    source_correlation = data.table::data.table(
      source_a = "s1",
      source_b = "s2",
      rho = 0.5
    ),
    verbose = FALSE
  )
  testthat::expect_null(attr(r_dt_sc, ".internal.selfref"))

  # Mocked default_flag_reliability() via local_mocked_bindings.
  mock_env <- new.env(parent = emptyenv())
  mock_env$called <- 0L
  testthat::local_mocked_bindings(
    default_flag_reliability = function() {
      mock_env$called <- mock_env$called + 1L
      tibble::tibble(flag = c("A", "E"), obs_sd_log = c(0.10, 0.10))
    },
    .package = "whep"
  )
  r_mock <- whep::consolidate_sources(
    base_tbl,
    value_col = value,
    source_col = source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_gt(mock_env$called, 0L)
  testthat::expect_equal(r_mock$value, sqrt(100 * 110), tolerance = 1e-12)
  testthat::expect_equal(r_mock$value_sd_log, 0.10 / sqrt(2), tolerance = 1e-12)
})

testthat::test_that("consolidate_sources validates all option, schema, and reliability errors", {
  panel <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020,  "ESP",   "s1",    "A",       100,
    2020,  "ESP",   "s2",    "E",       105
  )

  # Missing column in data.
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = missing_val,
      source_col = source,
      priority = c(s1 = 1L),
      verbose = FALSE
    ),
    "not found"
  )

  # Unnamed / unknown option lists.
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      measure = list(1L),
      verbose = FALSE
    ),
    "named list"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      tie_break = list(bogus = TRUE),
      verbose = FALSE
    ),
    "Unknown"
  )

  # Invalid priority shapes: unnamed vector and 1-column data frame.
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(1L, 2L),
      verbose = FALSE
    ),
    "must be named"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = tibble::tibble(source = "s1"),
      verbose = FALSE
    ),
    ">= 2 columns"
  )

  # Invalid measure$basis and measure$exempt.
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      measure = list(basis = tibble::tibble(other = "s1")),
      verbose = FALSE
    ),
    "must contain the source column"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      measure = list(basis = tibble::tibble(source = "s1", missing_k = "x")),
      verbose = FALSE
    ),
    "not in `data`"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      measure = list(exempt = ~ c(TRUE)),
      verbose = FALSE
    ),
    "one logical per row"
  )

  # Invalid tie_break options.
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      tie_break = list(quality_col = "fao_flag"),
      verbose = FALSE
    ),
    "quality_levels"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      tie_break = list(quality_variants = "yes"),
      verbose = FALSE
    ),
    "TRUE.*FALSE"
  )

  # Invalid reliability types/values and invalid obs_sd_log column in data.
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      mode = "precision",
      reliability = "invalid",
      verbose = FALSE
    ),
    "named numeric vector"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      mode = "precision",
      reliability = tibble::tibble(flag = "A", obs_sd_log = "bad"),
      verbose = FALSE
    ),
    "must be numeric"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      mode = "precision",
      reliability = tibble::tibble(other = "A", obs_sd_log = 0.1),
      verbose = FALSE
    ),
    "must contain"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      dplyr::mutate(panel, obs_sd_log = c(0, 0.1)),
      value_col = value,
      source_col = source,
      mode = "precision",
      verbose = FALSE
    ),
    "finite and positive"
  )
  no_flag <- panel[c("year", "region", "source", "value")]
  testthat::expect_error(
    whep::consolidate_sources(
      no_flag,
      value_col = value,
      source_col = source,
      mode = "precision",
      reliability = tibble::tibble(source = "s1", flag = "A", obs_sd_log = 0.1),
      verbose = FALSE
    ),
    "no flag column"
  )

  # Reserved column clash for include_uncertainty columns.
  testthat::expect_error(
    whep::consolidate_sources(
      dplyr::mutate(panel, value_sd_log = 0.1),
      value_col = value,
      source_col = source,
      priority = c(s1 = 1L),
      include_uncertainty = TRUE,
      verbose = FALSE
    ),
    "reserved output column"
  )

  # Invalid source_correlation rho (> 0.99).
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      mode = "precision",
      source_correlation = tibble::tibble(
        source_a = "s1",
        source_b = "s2",
        rho = 1.0
      ),
      verbose = FALSE
    ),
    class = "whep_source_correlation_error"
  )
})

testthat::test_that("data.table reliability works in precision mode (#2162)", {
  panel_tb <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020L, "ESP",   "s1",    "A",       100,
    2020L, "ESP",   "s2",    "E",       110
  )
  rel_tb <- tibble::tibble(flag = c("A", "E"), obs_sd_log = c(0.03, 0.15))
  rel_dt <- data.table::as.data.table(rel_tb)
  res_rel_dt <- whep::consolidate_sources(
    panel_tb,
    value,
    source,
    .by = "region",
    mode = "precision",
    reliability = rel_dt,
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  res_rel_tb <- whep::consolidate_sources(
    panel_tb,
    value,
    source,
    .by = "region",
    mode = "precision",
    reliability = rel_tb,
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(res_rel_dt, res_rel_tb)
  testthat::expect_null(attr(res_rel_dt, ".internal.selfref"))

  dup_rel_dt <- data.table::data.table(
    flag = c("A", "A"),
    obs_sd_log = c(0.03, 0.05)
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel_tb,
      value,
      source,
      .by = "region",
      mode = "precision",
      reliability = dup_rel_dt,
      verbose = FALSE
    ),
    "duplicate key"
  )
})

testthat::test_that("data.table data input strips selfref across modes and 0-row (#2162)", {
  panel_tb <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~value,
    2020L, "ESP",   "s1",    "A",       100,
    2020L, "ESP",   "s2",    "E",       110
  )
  panel_dt <- data.table::as.data.table(panel_tb)
  dt_snap <- data.table::copy(panel_dt)

  res_pr_dt <- whep::consolidate_sources(
    panel_dt,
    value,
    source,
    priority = c(s1 = 1L, s2 = 2L),
    .by = "region",
    verbose = FALSE
  )
  res_pr_tb <- whep::consolidate_sources(
    panel_tb,
    value,
    source,
    priority = c(s1 = 1L, s2 = 2L),
    .by = "region",
    verbose = FALSE
  )
  res_pc_dt <- whep::consolidate_sources(
    panel_dt,
    value,
    source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  res_pc_tb <- whep::consolidate_sources(
    panel_tb,
    value,
    source,
    .by = "region",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  res_0_dt <- whep::consolidate_sources(
    panel_dt[0L, ],
    value,
    source,
    priority = c(s1 = 1L),
    .by = "region",
    verbose = FALSE
  )

  testthat::expect_identical(panel_dt, dt_snap)
  testthat::expect_identical(res_pr_dt, res_pr_tb)
  testthat::expect_identical(res_pc_dt, res_pc_tb)
  for (obj in list(res_pr_dt, res_pc_dt, res_0_dt)) {
    testthat::expect_s3_class(obj, "tbl_df")
    testthat::expect_false(inherits(obj, "data.table"))
    testthat::expect_null(attr(obj, ".internal.selfref"))
  }
})

testthat::test_that("drop_at validates cleanly (#2162)", {
  p1 <- tibble::tibble(
    year = 2020L,
    region = "ESP",
    source = "s1",
    value = 100
  )
  for (bad_drop in list(
    NA_integer_,
    NA_real_,
    NA,
    NaN,
    Inf,
    NULL,
    c(1L, 2L),
    "10"
  )) {
    testthat::expect_error(
      whep::consolidate_sources(
        p1,
        value,
        source,
        priority = c(s1 = 1L),
        .by = "region",
        drop_at = bad_drop,
        verbose = FALSE
      ),
      "drop_at"
    )
  }
})

testthat::test_that("measure$penalty validates cleanly (#2162)", {
  p2 <- tibble::tribble(
    ~year, ~region, ~category, ~source, ~value,
    2020L, "ESP",   "Oil",     "A",     10,
    2020L, "ESP",   "Oil",     "B",     20
  )
  basis_oil <- tibble::tibble(source = "A", category = "Oil")
  for (bad_pen in list(
    NA_integer_,
    NA_real_,
    NaN,
    Inf,
    -5L,
    NULL,
    c(1L, 2L),
    "5"
  )) {
    testthat::expect_error(
      whep::consolidate_sources(
        p2,
        value,
        source,
        priority = c(A = 1L, B = 4L),
        .by = c("region", "category"),
        measure = list(basis = basis_oil, penalty = bad_pen),
        verbose = FALSE
      ),
      "penalty"
    )
  }
})

testthat::test_that("non-numeric time_col aborts when continuity_override is on (#2162)", {
  p_chr_t <- tibble::tribble(
    ~year,     ~region, ~source, ~value,
    "2020-Q1", "ESP",   "A",     10,
    "2020-Q2", "ESP",   "A",     11,
    "2020-Q2", "ESP",   "B",     99,
    "2020-Q3", "ESP",   "A",     12
  )
  testthat::expect_no_warning(testthat::expect_error(
    whep::consolidate_sources(
      p_chr_t,
      value,
      source,
      priority = c(B = 1L, A = 4L),
      .by = "region",
      verbose = FALSE
    ),
    "must be numeric"
  ))
  res_no_cont <- testthat::expect_no_warning(whep::consolidate_sources(
    p_chr_t,
    value,
    source,
    priority = c(B = 1L, A = 4L),
    .by = "region",
    continuity_override = FALSE,
    verbose = FALSE
  ))
  testthat::expect_identical(nrow(res_no_cont), 3L)
})

testthat::test_that("non-numeric obs_sd_log in data aborts without warnings (#2162)", {
  p_chr_sd <- tibble::tribble(
    ~year, ~region, ~source, ~fao_flag, ~obs_sd_log, ~value,
    2020L, "ESP",   "s1",    "A",       "bad",       100,
    2020L, "ESP",   "s2",    "E",       "0.1",       110
  )
  testthat::expect_no_warning(testthat::expect_error(
    whep::consolidate_sources(
      p_chr_sd,
      value,
      source,
      .by = "region",
      mode = "precision",
      verbose = FALSE
    ),
    "must be numeric"
  ))
  testthat::expect_no_warning(testthat::expect_error(
    whep::consolidate_sources(
      p_chr_sd,
      value,
      source,
      priority = c(s1 = 1L, s2 = 2L),
      .by = "region",
      include_uncertainty = TRUE,
      verbose = FALSE
    ),
    "must be numeric"
  ))
})

testthat::test_that("consolidate_sources rejects NaN in obs_sd_log like Inf", {
  obs <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    item_prod_code = 15L,
    element = "production",
    source = c("s1", "s2"),
    value = c(100, 120)
  )
  mk_rel <- function(s) {
    tibble::tibble(source = c("s1", "s2"), obs_sd_log = c(s, 0.2))
  }
  for (bad_sd in c(Inf, NaN)) {
    testthat::expect_error(
      whep::consolidate_sources(
        obs,
        value,
        source,
        .by = c("polity_code", "item_prod_code", "element"),
        mode = "precision",
        reliability = mk_rel(bad_sd),
        verbose = FALSE
      ),
      "finite and positive"
    )
  }
})

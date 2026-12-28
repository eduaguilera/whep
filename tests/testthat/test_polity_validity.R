# Tests for the shared year-validity helpers the gridded cell_polity consumers
# route through (whep#462 introduced them for the water balance, whep#675
# promoted them here so ~8 entry points cannot spell the same thing differently).
#
# Area 277 (South Sudan) is the sharpest case: its only polity SSD-2011-2025
# postdates every historical year, so a cell the present-day crosswalk labels
# 277 is out of span for the whole pre-2011 record. Area 203 (Spain) is in span
# throughout and is the control.

.pv_fixture <- function() {
  tibble::tribble(
    ~area_code, ~year, ~value,
    203L, 1990L, 1,
    203L, 2015L, 2,
    277L, 1990L, 4,
    277L, 2015L, 8
  )
}

testthat::test_that("the gap set names the out-of-span pair and nothing else", {
  gaps <- whep:::.polity_validity_gaps(.pv_fixture())

  testthat::expect_equal(nrow(gaps), 1L)
  testthat::expect_equal(gaps$area_code, 277L)
  testthat::expect_equal(gaps$year, 1990L)
})

testthat::test_that("a back-cast row is not a year-validity gap", {
  # Area 62 Ethiopia PDR's 1850 row carries `ETH-1952-1993` by WHEP's own
  # back-cast convention, which is a modelling question about the convention
  # (whep#748), not the year-less cell crosswalk `polity_validity` exists for.
  table <- tibble::tribble(
    ~area_code, ~year, ~value,
    62L, 1850L, 1,
    277L, 1990L, 2
  )
  reported <- whep::polity_coverage_gaps(table)
  gaps <- whep:::.polity_validity_gaps(table)

  testthat::expect_setequal(reported$area_code, c(62L, 277L))
  testthat::expect_equal(
    reported$gap_kind[reported$area_code == 62L],
    "backcast_anchor"
  )
  testthat::expect_equal(nrow(gaps), 1L)
  testthat::expect_equal(gaps$area_code, 277L)
  # And "drop" keeps the back-cast row, so no published value moves with it.
  testthat::expect_warning(
    out <- whep:::.resolve_polity_validity(table, "drop")
  )
  testthat::expect_equal(out$area_code, 62L)
})

testthat::test_that("a table with no area_code or year has an empty gap set", {
  gaps <- whep:::.polity_validity_gaps(tibble::tibble(value = 1))

  testthat::expect_equal(nrow(gaps), 0L)
  testthat::expect_named(gaps, c("area_code", "year"))
})

testthat::test_that("keep names the stand-in rows instead of staying silent", {
  testthat::expect_warning(
    out <- whep:::.resolve_polity_validity(.pv_fixture(), "keep"),
    "did not exist in that row's year"
  )

  # Every row survives and every value is untouched: "keep" is today's output
  # plus a warning, which is what makes it a safe default.
  testthat::expect_equal(nrow(out), 4L)
  testthat::expect_equal(sum(out$value), 15)
  # And the anachronism it warns about is real: 1990 South Sudan.
  testthat::expect_equal(
    out$reporting_polity_code[out$area_code == 277L & out$year == 1990L],
    "SSD-2011-2025"
  )
})

testthat::test_that("the warning names the count, the codes and the fate", {
  testthat::expect_warning(
    whep:::.resolve_polity_validity(.pv_fixture(), "keep"),
    "1 row over 1 area code"
  )
  testthat::expect_warning(
    whep:::.resolve_polity_validity(.pv_fixture(), "keep"),
    "Area codes: 277"
  )
  testthat::expect_warning(
    whep:::.resolve_polity_validity(.pv_fixture(), "keep"),
    "years 1990-1990.*kept as-is"
  )
  testthat::expect_warning(
    whep:::.resolve_polity_validity(.pv_fixture(), "drop"),
    "they are dropped"
  )
  testthat::expect_warning(
    whep:::.resolve_polity_validity(.pv_fixture(), "flag"),
    "kept and flagged in reporting_polity_out_of_span"
  )
})

testthat::test_that("an all-in-span table warns about nothing", {
  in_span <- dplyr::filter(.pv_fixture(), area_code == 203L)

  testthat::expect_no_warning(
    out <- whep:::.resolve_polity_validity(in_span, "keep")
  )
  testthat::expect_equal(nrow(out), 2L)
})

testthat::test_that("flag marks exactly the out-of-span rows, moving nothing", {
  testthat::skip_if_not_installed("pointblank")
  testthat::expect_warning(
    kept <- whep:::.resolve_polity_validity(.pv_fixture(), "keep")
  )
  testthat::expect_warning(
    flagged <- whep:::.resolve_polity_validity(.pv_fixture(), "flag")
  )

  pointblank::expect_col_exists(flagged, "reporting_polity_out_of_span")
  testthat::expect_equal(
    flagged$reporting_polity_out_of_span,
    flagged$area_code == 277L & flagged$year == 1990L
  )
  # Same rows, same numbers: "flag" is "keep" plus one logical column.
  testthat::expect_equal(
    dplyr::select(flagged, -"reporting_polity_out_of_span"),
    kept
  )
})

testthat::test_that("drop removes only the out-of-span rows", {
  testthat::expect_warning(
    out <- whep:::.resolve_polity_validity(.pv_fixture(), "drop")
  )

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_equal(sum(out$value), 11)
  testthat::expect_false(any(out$area_code == 277L & out$year == 1990L))
  # 277 does not vanish: its 2015 row is in span and stays.
  testthat::expect_true(any(out$area_code == 277L))
})

testthat::test_that("one area_code still maps to one polity bucket", {
  # The whep#561/#563 failure mode: a change that conserves mass while
  # splitting a bucket. None of the three modes may split one.
  modes <- c("keep", "flag", "drop")
  buckets <- purrr::map(modes, function(mode) {
    suppressWarnings(
      whep:::.resolve_polity_validity(.pv_fixture(), mode)
    ) |>
      dplyr::distinct(area_code, polity_area_code) |>
      dplyr::count(area_code)
  })

  purrr::walk(buckets, function(b) testthat::expect_true(all(b$n == 1L)))
})

testthat::test_that("attach_flag serves a table with no polity columns", {
  testthat::expect_warning(
    out <- whep:::.apply_polity_validity(
      .pv_fixture(),
      "flag",
      attach_flag = TRUE
    )
  )

  # The flag arrives, but no reporting-polity column is bolted onto an output
  # whose published schema does not have them.
  testthat::expect_equal(
    out$reporting_polity_out_of_span,
    out$area_code == 277L & out$year == 1990L
  )
  testthat::expect_false("reporting_polity_code" %in% names(out))
  testthat::expect_equal(nrow(out), 4L)
})

testthat::test_that("attach_flag is all-FALSE when nothing is out of span", {
  in_span <- dplyr::filter(.pv_fixture(), area_code == 203L)

  out <- whep:::.apply_polity_validity(in_span, "flag", attach_flag = TRUE)

  testthat::expect_false(any(out$reporting_polity_out_of_span))
})

testthat::test_that("keep leaves a bare table byte-identical", {
  bare <- .pv_fixture()

  testthat::expect_warning(
    out <- whep:::.apply_polity_validity(bare, "keep", attach_flag = TRUE)
  )

  testthat::expect_identical(out, bare)
})

testthat::test_that("validity helpers validate table, mode and flag args", {
  in_span <- dplyr::filter(.pv_fixture(), area_code == 203L)

  testthat::expect_error(
    whep:::.apply_polity_validity(NULL, "keep"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.apply_polity_validity(in_span, "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.resolve_polity_validity(.pv_fixture(), c("keep", "drop")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.apply_polity_validity(in_span, "flag", attach_flag = NA),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.emit_polity_validity(list(
      gaps = tibble::tibble(area_code = 277L, year = 1990L),
      n_rows = 1L,
      polity_validity = "bogus"
    )),
    class = "rlang_error"
  )
})

testthat::test_that(".mark_polity_validity is idempotent and deduplicates", {
  first <- suppressWarnings(
    whep:::.apply_polity_validity(.pv_fixture(), "flag", attach_flag = TRUE)
  )
  second <- suppressWarnings(
    whep:::.apply_polity_validity(first, "flag", attach_flag = TRUE)
  )
  testthat::expect_identical(second, first)

  dup_gaps <- tibble::tibble(
    area_code = c(277L, 277L),
    year = c(1990L, 1990L),
    extra_col = c("a", "b")
  )
  marked <- whep:::.mark_polity_validity(.pv_fixture(), dup_gaps)
  testthat::expect_equal(nrow(marked), nrow(.pv_fixture()))
  testthat::expect_false("extra_col" %in% names(marked))
  testthat::expect_equal(
    marked$reporting_polity_out_of_span,
    marked$area_code == 277L & marked$year == 1990L
  )

  rw <- dplyr::rowwise(.pv_fixture())
  marked_rw <- whep:::.mark_polity_validity(rw, dup_gaps)
  testthat::expect_s3_class(marked_rw, "rowwise_df")
  testthat::expect_equal(
    marked_rw$reporting_polity_out_of_span,
    marked$reporting_polity_out_of_span
  )
})

testthat::test_that("validity helpers keep data.table selfref and access", {
  rdt <- whep::whep_carry_access(
    data.table::data.table(
      area_code = c(203L, 277L),
      year = c(1990L, 1990L),
      data_access = "restricted"
    )
  )
  rdt[, data_access := NULL]

  flagged <- suppressWarnings(
    whep:::.apply_polity_validity(rdt, "flag", attach_flag = TRUE)
  )
  testthat::expect_equal(whep::whep_data_access(flagged), "restricted")
  testthat::expect_false("reporting_polity_out_of_span" %in% names(rdt))
  testthat::expect_no_warning(flagged[, extra := 1L])

  dropped <- suppressWarnings(whep:::.apply_polity_validity(rdt, "drop"))
  testthat::expect_equal(whep::whep_data_access(dropped), "restricted")
  testthat::expect_equal(nrow(dropped), 1L)
  testthat::expect_no_warning(dropped[, extra := 1L])

  r_tbl <- whep::whep_carry_access(
    tibble::tibble(
      area_code = 277L,
      year = 1990L,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  gaps_r <- whep:::.polity_validity_gaps(r_tbl)
  testthat::expect_equal(whep::whep_data_access(gaps_r), "restricted")
})

testthat::test_that(".polity_validity_gaps guards types and empty schema", {
  testthat::expect_error(
    whep:::.polity_validity_gaps(
      tibble::tibble(area_code = 277L, year = factor("2015"))
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_validity_gaps(
      tibble::tibble(area_code = factor("277"), year = 1990L)
    ),
    class = "rlang_error"
  )

  empty_lgl <- whep:::.polity_validity_gaps(
    tibble::tibble(area_code = logical(), year = logical())
  )
  testthat::expect_equal(nrow(empty_lgl), 0L)
  testthat::expect_type(empty_lgl$area_code, "integer")
  testthat::expect_type(empty_lgl$year, "integer")
})

testthat::test_that(".emit_polity_validity formats NA gap years safely", {
  mixed_summary <- list(
    gaps = tibble::tibble(
      area_code = c(277L, 277L),
      year = c(1990L, NA_integer_)
    ),
    n_rows = 2L,
    polity_validity = "keep"
  )
  cnd_mixed <- rlang::catch_cnd(
    whep:::.emit_polity_validity(mixed_summary),
    classes = "warning"
  )
  msg_mixed <- conditionMessage(cnd_mixed)
  testthat::expect_match(msg_mixed, "1990-1990")
  testthat::expect_false(grepl("NA-NA", msg_mixed, fixed = TRUE))

  na_only <- list(
    gaps = tibble::tibble(area_code = 277L, year = NA_integer_),
    n_rows = 1L,
    polity_validity = "keep"
  )
  cnd_na <- rlang::catch_cnd(
    whep:::.emit_polity_validity(na_only),
    classes = "warning"
  )
  msg_na <- conditionMessage(cnd_na)
  testthat::expect_false(grepl("NA-NA|Inf", msg_na))
})

testthat::test_that(".combine_polity_validity handles empty, mixed, huge", {
  empty <- whep:::.combine_polity_validity(list())
  testthat::expect_equal(nrow(empty$gaps), 0L)
  testthat::expect_named(empty$gaps, c("area_code", "year"))
  testthat::expect_equal(empty$n_rows, 0L)

  s1 <- list(
    gaps = tibble::tibble(area_code = 277L, year = 1990L),
    n_rows = 1L,
    polity_validity = "keep"
  )
  s2 <- list(
    gaps = tibble::tibble(area_code = 277L, year = 1991L),
    n_rows = 1L,
    polity_validity = "drop"
  )
  testthat::expect_error(
    whep:::.combine_polity_validity(list(s1, s2)),
    class = "rlang_error"
  )

  big1 <- list(
    gaps = tibble::tibble(area_code = 277L, year = 1990L),
    n_rows = 3e9,
    polity_validity = "keep"
  )
  big2 <- list(
    gaps = tibble::tibble(area_code = 277L, year = 1991L),
    n_rows = 1e9,
    polity_validity = "keep"
  )
  combined_big <- whep:::.combine_polity_validity(list(big1, big2))
  testthat::expect_equal(combined_big$n_rows, 4e9)
})

testthat::test_that("native polity_code tables enforce half-open span in all modes", {
  # Native polity_code-only table (no area_code):
  # - AZE-1991-2025 (open-ended at 2025): 1901 & 2026 out of span; 1991 & 2025 valid.
  # - F51-1947-1993 (succeeded in 1993): 1992 valid; 1993 exclusive (out of span).
  # - ESP-1800-2025 in 2010: valid control.
  # - ZZZ-9999-9999 in 1901: unknown polity, not falsely flagged out of span.
  native_tbl <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "AZE-1991-2025", 1901L, 1,
    "AZE-1991-2025", 1991L, 2,
    "AZE-1991-2025", 2025L, 4,
    "AZE-1991-2025", 2026L, 8,
    "F51-1947-1993", 1992L, 16,
    "F51-1947-1993", 1993L, 32,
    "ESP-1800-2025", 2010L, 64,
    "ZZZ-9999-9999", 1901L, 128
  )
  expected_oos <- c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE)

  gaps <- whep:::.polity_validity_gaps(native_tbl)
  testthat::expect_named(gaps, c("polity_code", "year"))
  testthat::expect_equal(nrow(gaps), 3L)
  testthat::expect_identical(
    gaps$polity_code,
    c("AZE-1991-2025", "AZE-1991-2025", "F51-1947-1993")
  )
  testthat::expect_identical(gaps$year, c(1901L, 2026L, 1993L))

  # "keep" warns and leaves the native table byte-identical.
  testthat::expect_warning(
    kept <- whep:::.apply_polity_validity(
      native_tbl,
      "keep",
      attach_flag = TRUE
    ),
    class = "whep_report"
  )
  testthat::expect_identical(kept, native_tbl)

  # "flag" warns, marks exact out-of-span rows, and moves no values.
  testthat::expect_warning(
    flagged <- whep:::.apply_polity_validity(
      native_tbl,
      "flag",
      attach_flag = TRUE
    ),
    "kept and flagged in reporting_polity_out_of_span"
  )
  testthat::expect_identical(flagged$reporting_polity_out_of_span, expected_oos)
  testthat::expect_identical(
    dplyr::select(flagged, -"reporting_polity_out_of_span"),
    native_tbl
  )

  # "drop" warns and removes only the three out-of-span rows.
  testthat::expect_warning(
    dropped <- whep:::.apply_polity_validity(native_tbl, "drop"),
    "they are dropped"
  )
  testthat::expect_equal(nrow(dropped), 5L)
  testthat::expect_equal(
    sum(dropped$value),
    sum(native_tbl$value[!expected_oos])
  )

  # .resolve_polity_validity() matches .apply_polity_validity() on native input.
  testthat::expect_warning(
    res_keep <- whep:::.resolve_polity_validity(native_tbl, "keep"),
    "did not exist in that row's year"
  )
  testthat::expect_warning(
    res_flag <- whep:::.resolve_polity_validity(native_tbl, "flag"),
    "kept and flagged in reporting_polity_out_of_span"
  )
  testthat::expect_warning(
    res_drop <- whep:::.resolve_polity_validity(native_tbl, "drop"),
    "they are dropped"
  )
  testthat::expect_equal(nrow(res_keep), nrow(native_tbl))
  testthat::expect_identical(
    res_flag$reporting_polity_out_of_span,
    expected_oos
  )
  testthat::expect_equal(nrow(res_drop), 5L)
  testthat::expect_equal(
    sum(res_drop$value),
    sum(native_tbl$value[!expected_oos])
  )

  # All-in-span native table stays silent across all three modes.
  in_span <- native_tbl[!expected_oos, ]
  testthat::expect_no_warning(
    in_flag <- whep:::.apply_polity_validity(
      in_span,
      "flag",
      attach_flag = TRUE
    )
  )
  testthat::expect_false(any(in_flag$reporting_polity_out_of_span))
  testthat::expect_no_warning(
    in_drop <- whep:::.apply_polity_validity(in_span, "drop")
  )
  testthat::expect_identical(in_drop, in_span)
})

testthat::test_that("native polity_code handles data.table, factors, blocks, and bad types", {
  # data.table preserves restricted access, selfref, and immutability.
  rdt <- whep::whep_carry_access(
    data.table::data.table(
      polity_code = c("ESP-1800-2025", "AZE-1991-2025"),
      year = c(2010L, 1901L),
      data_access = "restricted"
    )
  )
  rdt[, data_access := NULL]

  flagged <- suppressWarnings(
    whep:::.apply_polity_validity(rdt, "flag", attach_flag = TRUE)
  )
  testthat::expect_equal(whep::whep_data_access(flagged), "restricted")
  testthat::expect_identical(
    flagged$reporting_polity_out_of_span,
    c(FALSE, TRUE)
  )
  testthat::expect_false("reporting_polity_out_of_span" %in% names(rdt))
  testthat::expect_no_warning(flagged[, extra := 1L])

  dropped <- suppressWarnings(whep:::.apply_polity_validity(rdt, "drop"))
  testthat::expect_equal(whep::whep_data_access(dropped), "restricted")
  testthat::expect_equal(nrow(dropped), 1L)
  testthat::expect_identical(dropped$polity_code, "ESP-1800-2025")
  testthat::expect_no_warning(dropped[, extra := 1L])

  # Factor polity_code and NA year.
  fac_tbl <- tibble::tibble(
    polity_code = factor(c("AZE-1991-2025", "AZE-1991-2025", "ESP-1800-2025")),
    year = c(1901L, NA_integer_, 2010L)
  )
  fac_flag <- suppressWarnings(
    whep:::.apply_polity_validity(fac_tbl, "flag", attach_flag = TRUE)
  )
  testthat::expect_identical(
    fac_flag$reporting_polity_out_of_span,
    c(TRUE, FALSE, FALSE)
  )
  fac_drop <- suppressWarnings(whep:::.apply_polity_validity(fac_tbl, "drop"))
  testthat::expect_equal(nrow(fac_drop), 2L)

  # Empty native schema and invalid polity_code type.
  empty_nat <- whep:::.polity_validity_gaps(
    tibble::tibble(polity_code = character(), year = integer())
  )
  testthat::expect_equal(nrow(empty_nat), 0L)
  testthat::expect_named(empty_nat, c("polity_code", "year"))
  testthat::expect_error(
    whep:::.polity_validity_gaps(
      tibble::tibble(polity_code = 52L, year = 1901L)
    ),
    class = "rlang_error"
  )

  # Multi-block combine + emit preserves native polity_code gaps.
  b1 <- list(
    gaps = tibble::tibble(polity_code = "AZE-1991-2025", year = 1901L),
    n_rows = 2L,
    polity_validity = "flag"
  )
  b2 <- list(
    gaps = tibble::tibble(polity_code = "F51-1947-1993", year = 1993L),
    n_rows = 3L,
    polity_validity = "flag"
  )
  comb <- whep:::.combine_polity_validity(list(b1, b2))
  testthat::expect_equal(nrow(comb$gaps), 2L)
  testthat::expect_named(comb$gaps, c("polity_code", "year"))
  testthat::expect_equal(comb$n_rows, 5L)
  cnd <- rlang::catch_cnd(
    whep:::.emit_polity_validity(comb),
    classes = "warning"
  )
  testthat::expect_s3_class(cnd, "whep_report")
  testthat::expect_match(conditionMessage(cnd), "AZE-1991-2025")
  testthat::expect_match(conditionMessage(cnd), "F51-1947-1993")
})

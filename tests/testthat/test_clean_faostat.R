# test_clean_faostat.R — unit tests for R/clean_faostat.R helpers

# -- Fixtures ------------------------------------------------------------------

.make_constant_series <- function() {
  tibble::tibble(
    area = "Smallland",
    item_prod = "Minor crop",
    year = 2000:2010,
    value = 100
  )
}

.make_tail_series <- function() {
  # Rising trend 2000-2005, then a flat carry-forward tail 2005-2010.
  tibble::tibble(
    area = "Bigland",
    item_prod = "Wheat",
    year = 2000:2010,
    value = c(10, 20, 30, 40, 50, 60, 60, 60, 60, 60, 60)
  )
}

# -- smooth_carry_forward: constant series -------------------------------------

test_that(".smooth_carry_forward leaves a constant series unchanged", {
  by <- c("area", "item_prod")

  flagged <- .make_constant_series() |>
    whep:::.flag_cf_and_spikes(by = by)

  # Sanity: a nonzero constant tail is entirely flagged as carry-forward.
  expect_true(all(flagged$qc_carry_forward))

  smoothed <- whep:::.smooth_carry_forward(flagged, by = by) |>
    tibble::as_tibble()

  expect_false(any(is.nan(smoothed$value)))
  expect_equal(smoothed$value, rep(100, 11))
})

# -- smooth_carry_forward: genuine carry-forward tail --------------------------

test_that(".smooth_carry_forward smooths a flat tail via anchor trend", {
  by <- c("area", "item_prod")

  flagged <- .make_tail_series() |>
    whep:::.flag_cf_and_spikes(by = by)

  smoothed <- whep:::.smooth_carry_forward(flagged, by = by) |>
    tibble::as_tibble()

  expect_false(any(is.nan(smoothed$value)))
  # Non-flagged rising rows are untouched.
  keep <- !flagged$qc_carry_forward
  expect_equal(smoothed$value[keep], flagged$value[keep])
  # The flat tail (years 2005-2010) is replaced by the anchor trend
  # value = 10 * (year - 2000) + 10, extrapolated past the last anchor.
  tail <- flagged$qc_carry_forward
  expect_equal(
    smoothed$value[tail],
    10 * (smoothed$year[tail] - 2000) + 10
  )
})

test_that(".collapse_qc_flags bitmask matches all flag combinations and NA", {
  df <- tibble::tibble(
    qc_carry_forward = c(
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      NA
    ),
    qc_spike = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE),
    qc_fodder_break = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, NA)
  )
  out <- suppressMessages(whep:::.collapse_qc_flags(data.table::copy(df)))
  expect_equal(
    out$qc_flag,
    c(
      NA_character_,
      "carry_forward",
      "spike",
      "carry_forward;spike",
      "fodder_break",
      "carry_forward;fodder_break",
      "spike;fodder_break",
      "carry_forward;spike;fodder_break",
      "spike"
    )
  )
  expect_false(any(
    c("qc_carry_forward", "qc_spike", "qc_fodder_break") %in% names(out)
  ))

  one_col <- tibble::tibble(qc_spike = c(FALSE, TRUE, NA))
  out_one <- suppressMessages(whep:::.collapse_qc_flags(one_col))
  expect_equal(out_one$qc_flag, c(NA_character_, "spike", NA_character_))

  no_col <- tibble::tibble(value = c(1, 2))
  out_none <- suppressMessages(whep:::.collapse_qc_flags(no_col))
  expect_equal(out_none$qc_flag, c(NA_character_, NA_character_))
})

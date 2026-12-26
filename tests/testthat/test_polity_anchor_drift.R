test_that("a pre-anchor row whose label and present-day polity differ drifts", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(area_code = 4L, year = 1850L, value = 1)
  )

  expect_equal(nrow(out), 1L)
  expect_equal(out$anchor_polity_code, "DZA-1919-1962")
  expect_equal(out$reference_polity_code, "DZA-1962-2025")
  expect_equal(out$drift_kind, "interval")
  expect_equal(out$n_rows, 1L)
})

test_that("the data-year polity is reported unfloored beside the anchor", {
  # Within the upstream map era, a year before a custom anchor resolves to its
  # own upstream period rather than the anchor's polity.
  out <- whep::polity_anchor_drift(
    tibble::tibble(area_code = 4L, year = 1961L),
    backcast_anchor = 2000L,
    reference_year = 1961L
  )

  expect_equal(out$anchor_polity_code, "DZA-1962-2025")
  expect_equal(out$data_year_polity_code, "DZA-1919-1962")
  expect_false(out$data_year_polity_code == out$anchor_polity_code)
})

test_that("an area whose territory never changed does not drift", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(area_code = 11L, year = c(1850L, 1900L))
  )

  expect_equal(nrow(out), 0L)
  expect_true(tibble::is_tibble(out))
  expect_named(
    out,
    c(
      "area_code",
      "year",
      "anchor_polity_code",
      "anchor_polity_name",
      "data_year_polity_code",
      "reference_polity_code",
      "reference_polity_name",
      "drift_kind",
      "n_rows"
    )
  )
})

test_that("rows at or after the anchor are not reported", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(area_code = 238L, year = c(1961L, 1970L, 2000L))
  )

  expect_equal(nrow(out), 0L)
})

test_that("a different entity is told apart from a different vintage", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(area_code = c(4L, 181L), year = 1850L)
  )

  kinds <- out |>
    dplyr::select("area_code", "drift_kind") |>
    dplyr::arrange(.data$area_code)
  expect_equal(kinds$area_code, c(4L, 181L))
  expect_equal(kinds$drift_kind, c("interval", "entity"))
})

test_that("an area with no present-day polity is named, not dropped", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(area_code = 15L, year = 1850L)
  )

  expect_equal(out$drift_kind, "unmapped_reference")
  expect_true(is.na(out$reference_polity_code))
  expect_equal(out$anchor_polity_code, "BLX-1850-1999")
})

test_that("rows are counted per (area_code, year) pair", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(
      area_code = c(4L, 4L, 4L),
      year = c(1850L, 1850L, 1851L)
    )
  )

  expect_equal(nrow(out), 2L)
  expect_equal(out$n_rows, c(2L, 1L))
})

test_that("a missing year column aborts rather than reporting no drift", {
  expect_error(
    whep::polity_anchor_drift(tibble::tibble(area_code = 238L)),
    class = "whep_anchor_drift_no_year"
  )
  expect_error(
    whep::polity_anchor_drift(tibble::tibble(year = 1850L)),
    class = "whep_anchor_drift_no_code"
  )
})

test_that("the column names are honoured", {
  out <- whep::polity_anchor_drift(
    tibble::tibble(polity_area_code = 4L, reference_period = 1850L),
    code_column = "polity_area_code",
    year_column = "reference_period"
  )

  expect_equal(out$area_code, 4L)
  expect_equal(out$year, 1850L)
})

test_that("the anchor and the reference year are both selectable", {
  expect_equal(
    nrow(whep::polity_anchor_drift(
      tibble::tibble(area_code = 4L, year = 1850L),
      backcast_anchor = 2000L
    )),
    0L
  )
  expect_equal(
    nrow(whep::polity_anchor_drift(
      tibble::tibble(area_code = 4L, year = 1850L),
      reference_year = 1961L
    )),
    0L
  )
})

test_that("the crosswalk's own back-cast grid drifts for 47 areas", {
  grid <- tidyr::expand_grid(
    area_code = sort(unique(as.integer(whep::polity_area_crosswalk$area_code))),
    year = 1850:1960
  )
  out <- whep::polity_anchor_drift(grid)

  # 52 -> 50 once buckets 206 and 238 are permanently unfolded (Policy 2);
  # 50 -> 47 once `prefix_outside_map` is retired (Estonia 63, Latvia 119 and
  # Lithuania 126 no longer fabricate Soviet-annexation periods at 1961).
  expect_equal(dplyr::n_distinct(out$area_code), 47L)
  expect_setequal(
    unique(out$drift_kind),
    c("entity", "interval", "unmapped_reference")
  )
  by_kind <- out |>
    dplyr::summarise(
      areas = dplyr::n_distinct(.data$area_code),
      .by = "drift_kind"
    )
  # Morocco (area 143) moved from interval drift (MAR-1958-1975 -> MAR-1979-2025)
  # to entity drift (MAR-1958-1975 -> MAR-XESH-1975-2025) in
  # whep-polities@3c8f9007.
  expect_equal(by_kind$areas[by_kind$drift_kind == "entity"], 13L)
  expect_equal(by_kind$areas[by_kind$drift_kind == "interval"], 32L)
  expect_equal(by_kind$areas[by_kind$drift_kind == "unmapped_reference"], 2L)
})

test_that("the answer does not depend on which present-day year is asked", {
  grid <- tidyr::expand_grid(
    area_code = sort(unique(as.integer(whep::polity_area_crosswalk$area_code))),
    year = 1850:1960
  )
  base <- whep::polity_anchor_drift(grid, reference_year = 2023L)

  purrr::walk(
    c(2014L, 2018L, 2024L),
    \(yr) {
      expect_equal(whep::polity_anchor_drift(grid, reference_year = yr), base)
    }
  )
})

test_that("polity_anchor_drift preserves restricted provenance", {
  r_tbl <- whep::whep_carry_access(
    tibble::tibble(
      area_code = 4L,
      year = 1850L,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  out <- whep::polity_anchor_drift(r_tbl)
  expect_equal(whep::whep_data_access(out), "restricted")
  expect_true(inherits(out, "whep_restricted_tbl"))

  out_zero <- whep::polity_anchor_drift(r_tbl[0L, ])
  expect_equal(whep::whep_data_access(out_zero), "restricted")

  r_nodrift <- whep::whep_carry_access(
    tibble::tibble(
      area_code = 11L,
      year = 1850L,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  expect_equal(
    whep::whep_data_access(whep::polity_anchor_drift(r_nodrift)),
    "restricted"
  )

  r_dt <- whep::whep_carry_access(
    data.table::data.table(
      area_code = 4L,
      year = 1850L,
      data_access = "restricted"
    )
  )
  r_dt[, data_access := NULL]
  out_dt <- whep::polity_anchor_drift(r_dt)
  expect_equal(whep::whep_data_access(out_dt), "restricted")
  expect_null(attr(out_dt, ".internal.selfref"))
})

test_that("swapped column names do not collide and identical ones abort", {
  swapped <- tibble::tibble(year = 4L, area_code = 1850L)
  out <- whep::polity_anchor_drift(
    swapped,
    code_column = "year",
    year_column = "area_code"
  )
  expect_equal(out$area_code, 4L)
  expect_equal(out$year, 1850L)

  expect_error(
    whep::polity_anchor_drift(
      tibble::tibble(x = 4L),
      code_column = "x",
      year_column = "x"
    ),
    class = "rlang_error"
  )
})

test_that("factor, bad types, fractional and non-finite inputs behave safely", {
  expect_error(
    whep::polity_anchor_drift(
      tibble::tibble(area_code = factor("4"), year = 1850L)
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(
      tibble::tibble(area_code = 4L, year = factor("1850"))
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(
      tibble::tibble(area_code = "abc", year = 1850L)
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(
      tibble::tibble(area_code = 4L, year = 1960.5)
    ),
    class = "rlang_error"
  )

  expect_no_warning(
    out <- whep::polity_anchor_drift(
      tibble::tibble(
        area_code = c(4, Inf, 4, 4),
        year = c(1850, 1850, -Inf, NaN)
      )
    )
  )
  expect_equal(nrow(out), 1L)
  expect_equal(out$area_code, 4L)
  expect_equal(out$year, 1850L)
})

test_that("invalid table, columns, anchor and reference_year abort cleanly", {
  tbl <- tibble::tibble(area_code = c(4L, 4L), year = c(1850L, 1851L))

  expect_error(
    whep::polity_anchor_drift(list(area_code = 4L, year = 1850L)),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, code_column = c("area_code", "year")),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, code_column = character(0)),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, year_column = c("year", "area_code")),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, year_column = character(0)),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, backcast_anchor = NA_integer_),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, backcast_anchor = Inf),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, backcast_anchor = c(1961L, 2000L)),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, reference_year = NA_integer_),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, reference_year = Inf),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, reference_year = c(1961L, 2023L)),
    class = "rlang_error"
  )
  expect_error(
    whep::polity_anchor_drift(tbl, reference_year = 2023.5),
    class = "rlang_error"
  )
})

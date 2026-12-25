hostile_panel_orders <- function(data) {
  n <- nrow(data)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = data,
    reversed = data[rev(seq_len(n)), ],
    scrambled = data[scramble, ]
  )
}

testthat::test_that("classify_panel_cells enforces strict 5-state precedence", {
  panel <- tibble::tribble(
    ~polity, ~item, ~year, ~value,
    "ESP",   "wht", 2000,  0,
    "ESP",   "wht", 2001,  50,
    "ESP",   "wht", 2002,  NA_real_,
    "ESP",   "wht", 2003,  0,
    "ESP",   "wht", 2004,  120,
    "ESP",   "wht", 2005,  NA_real_,
    "ESP",   "wht", 2006,  Inf
  )

  na_tbl <- tibble::tribble(
    ~polity, ~year,
    "ESP",   2000
  )
  sz_tbl <- tibble::tribble(
    ~polity, ~item, ~year,
    "ESP",   "wht", 2000,
    "ESP",   "wht", 2001,
    "ESP",   "wht", 2002
  )

  res <- classify_panel_cells(
    panel,
    value,
    .by = c("polity", "item"),
    options = list(not_applicable = na_tbl, structural_zeros = sz_tbl)
  )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(
    res$status,
    c(
      "not_applicable",
      "structural_zero",
      "structural_zero",
      "published_zero",
      "observed",
      "missing",
      "missing"
    )
  )
  testthat::expect_true(is.na(res$value[1]))
  testthat::expect_equal(res$value[2:4], c(0, 0, 0))
  testthat::expect_equal(res$value[5], 120)
  testthat::expect_true(is.na(res$value[6]))
})

testthat::test_that("classify_panel_cells measures gap geometry in years", {
  panel <- tibble::tribble(
    ~polity, ~year, ~value,
    "ESP",   1990,  NA_real_,
    "ESP",   1995,  100,
    "ESP",   2000,  NA_real_,
    "ESP",   2002,  NA_real_,
    "ESP",   2010,  200,
    "ESP",   2020,  NA_real_,
    "ISL",   1990,  NA_real_,
    "ISL",   2000,  0
  )

  res <- classify_panel_cells(panel, value, .by = "polity")

  esp <- res |> dplyr::filter(.data$polity == "ESP")
  testthat::expect_equal(
    esp$gap_position,
    c("backward", "observed", "interior", "interior", "observed", "forward")
  )
  testthat::expect_equal(esp$distance, c(5L, 0L, 5L, 7L, 0L, 10L))
  testthat::expect_equal(
    esp$gap_length,
    c(NA_integer_, NA_integer_, 15L, 15L, NA_integer_, NA_integer_)
  )

  isl <- res |> dplyr::filter(.data$polity == "ISL")
  testthat::expect_equal(isl$gap_position, c("unanchored", "unanchored"))
  testthat::expect_true(all(is.na(isl$distance)))
  testthat::expect_true(all(is.na(isl$gap_length)))
})

testthat::test_that("classify_panel_cells splits segment_id at breaks", {
  panel <- tibble::tribble(
    ~polity, ~year, ~value,
    "DEU",   1988,  100,
    "DEU",   1989,  NA_real_,
    "DEU",   1990,  NA_real_,
    "DEU",   1991,  150,
    "DEU",   1992,  NA_real_,
    "DEU",   1993,  NA_real_,
    "FRA",   1990,  80,
    "FRA",   1991,  NA_real_
  )
  breaks <- tibble::tribble(
    ~polity, ~year,
    "DEU",   1990,
    "DEU",   1992,
    "FRA",   1990
  )

  res <- classify_panel_cells(
    panel,
    value,
    .by = "polity",
    options = list(breaks = breaks)
  )

  deu <- res |> dplyr::filter(.data$polity == "DEU")
  testthat::expect_equal(deu$segment_id, c(1L, 1L, 2L, 2L, 3L, 3L))
  testthat::expect_equal(
    deu$gap_position,
    c("observed", "forward", "backward", "observed", "unanchored", "unanchored")
  )
  testthat::expect_equal(
    deu$distance,
    c(0L, 1L, 1L, 0L, NA_integer_, NA_integer_)
  )
  testthat::expect_true(all(is.na(deu$gap_length)))

  fra <- res |> dplyr::filter(.data$polity == "FRA")
  testthat::expect_equal(fra$segment_id, c(1L, 1L))
})

testthat::test_that("classify_panel_cells flags weak obs and flat runs", {
  panel <- tibble::tribble(
    ~polity, ~year, ~value, ~flag,
    "A",     2000,  10,     "A",
    "A",     2001,  10,     "A",
    "A",     2002,  10,     "A",
    "A",     2003,  20,     "A",
    "A",     2004,  20,     "A",
    "A",     2005,  30,     "E",
    "A",     2006,  0,      "I",
    "A",     2007,  NA,     "F",
    "B",     2000,  10,     "A",
    "B",     2001,  10,     "A",
    "B",     2002,  NA,     "A",
    "B",     2003,  10,     "A",
    "B",     2004,  10,     "A",
    "B",     2005,  40,     "Fc",
    "B",     2006,  50,     "X"
  )

  res <- classify_panel_cells(
    panel,
    value,
    .by = "polity",
    options = list(flag_col = "flag", carry_forward_min = 3L)
  )

  a_res <- res |> dplyr::filter(.data$polity == "A")
  testthat::expect_equal(
    a_res$weak_obs,
    c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )

  b_res <- res |> dplyr::filter(.data$polity == "B")
  testthat::expect_equal(
    b_res$weak_obs,
    c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE)
  )

  res_4 <- classify_panel_cells(
    panel,
    value,
    .by = "polity",
    options = list(flag_col = "flag", carry_forward_min = 4L)
  )
  a_res_4 <- res_4 |> dplyr::filter(.data$polity == "A")
  testthat::expect_equal(
    a_res_4$weak_obs,
    c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )
})

testthat::test_that("classify_panel_cells is invariant to input row order", {
  panel <- tibble::tribble(
    ~polity, ~year, ~value, ~flag,
    "ESP",   2000,  10,     "A",
    "ESP",   2001,  10,     "A",
    "ESP",   2002,  10,     "A",
    "ESP",   2003,  NA,     "M",
    "ESP",   2005,  20,     "E",
    "FRA",   2000,  NA,     "M",
    "FRA",   2002,  50,     "A",
    "FRA",   2004,  0,      "A",
    "FRA",   2006,  NA,     "M"
  )
  breaks <- tibble::tibble(polity = "FRA", year = 2004)

  out <- purrr::map(
    hostile_panel_orders(panel),
    \(x) {
      classify_panel_cells(
        x,
        value,
        .by = "polity",
        options = list(flag_col = "flag", breaks = breaks)
      )
    }
  )

  testthat::expect_identical(out$reversed, out$as_given)
  testthat::expect_identical(out$scrambled, out$as_given)
})

testthat::test_that("classify_panel_cells handles empty and bad inputs", {
  empty <- tibble::tibble(
    polity = character(0),
    year = integer(0),
    value = numeric(0)
  )
  res <- classify_panel_cells(empty, value, .by = "polity")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_named(
    res,
    c(
      "polity",
      "year",
      "value",
      "status",
      "weak_obs",
      "segment_id",
      "gap_position",
      "distance",
      "gap_length"
    )
  )

  df <- tibble::tibble(year = c(2000, 2001), value = c(1, 2))
  testthat::expect_error(classify_panel_cells(df, missing_col), "not found")
  testthat::expect_error(
    classify_panel_cells(
      tibble::tibble(year = c("2000", "2001"), value = c(1, 2)),
      value
    ),
    "numeric"
  )
  testthat::expect_error(
    classify_panel_cells(
      tibble::tibble(year = c(2000, NA_real_), value = c(1, 2)),
      value
    ),
    "missing"
  )
  testthat::expect_error(
    classify_panel_cells(df, value, options = list(unknown_opt = 1)),
    "Unknown"
  )
  testthat::expect_error(
    classify_panel_cells(df, value, options = list(carry_forward_min = 1L)),
    "carry_forward_min"
  )
  testthat::expect_error(
    classify_panel_cells(
      df,
      value,
      options = list(breaks = tibble::tibble(bad_col = 2000))
    ),
    "bad_col"
  )
})

testthat::test_that("classify_panel_cells does not mutate caller inputs", {
  base_df <- tibble::tribble(
    ~polity_code,    ~year, ~flag, ~value,
    "FRA-1870-1940", 2021L, "E",   220,
    "ESP-1846-1914", 2022L, "A",   100,
    "FRA-1870-1940", 2020L, "A",   NA_real_,
    "ESP-1846-1914", 2020L, "A",   100,
    "ESP-1846-1914", 2021L, "A",   100
  )
  brk_df <- tibble::tibble(polity_code = "ESP-1846-1914", year = 2021L)
  sz_df <- tibble::tibble(polity_code = "FRA-1870-1940", year = 2020L)

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_res <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    x_in <- conv(unserialize(serialize(base_df, NULL)))
    brk_in <- conv(unserialize(serialize(brk_df, NULL)))
    sz_in <- conv(unserialize(serialize(sz_df, NULL)))
    snap_x <- serialize(x_in, NULL)
    snap_brk <- serialize(brk_in, NULL)
    snap_sz <- serialize(sz_in, NULL)

    res <- classify_panel_cells(
      x_in,
      value,
      .by = "polity_code",
      options = list(
        flag_col = "flag",
        breaks = brk_in,
        structural_zeros = sz_in
      )
    )
    testthat::expect_identical(serialize(x_in, NULL), snap_x)
    testthat::expect_identical(serialize(brk_in, NULL), snap_brk)
    testthat::expect_identical(serialize(sz_in, NULL), snap_sz)
    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_true("polity_code" %in% names(res))
    if (is.null(ref_res)) {
      ref_res <- res
    } else {
      testthat::expect_identical(res, ref_res)
    }
  }
})

testthat::test_that("classify_panel_cells handles NA keys, dup times and access", {
  panel <- tibble::tribble(
    ~polity,       ~year, ~value,
    "ESP",         2000L, NA_real_,
    "ESP",         2000L, 100,
    "ESP",         2005L, NA_real_,
    "ESP",         2005L, 120,
    NA_character_, 2000L, NA_real_,
    NA_character_, 2001L, 50
  )
  na_keys <- tibble::tibble(
    polity = c(NA_character_, "ESP"),
    year = c(2000, 1999)
  )
  brk_keys <- tibble::tibble(year = 2005)
  res <- whep::classify_panel_cells(
    panel,
    value,
    .by = "polity",
    options = list(not_applicable = na_keys, breaks = brk_keys)
  )
  # NA key in na_keys never matches NA polity row (na_matches = "never")
  na_rows <- res[is.na(res$polity), ]
  testthat::expect_equal(na_rows$status, c("missing", "observed"))
  testthat::expect_equal(na_rows$gap_position, c("backward", "observed"))
  # Duplicate timestamp in ESP 2000: findInterval gives forward dist = 0
  esp_2000 <- res[!is.na(res$polity) & res$year == 2000L, ]
  testthat::expect_equal(esp_2000$gap_position, c("forward", "observed"))
  testthat::expect_equal(esp_2000$distance, c(0L, 0L))
  testthat::expect_null(attr(res, ".internal.selfref"))

  # Single-row panel with .by = NULL
  one_row <- tibble::tibble(year = 2000L, value = 42)
  res_one <- whep::classify_panel_cells(one_row, value)
  testthat::expect_equal(res_one$status, "observed")
  testthat::expect_equal(res_one$segment_id, 1L)
  testthat::expect_false(res_one$weak_obs)

  # Restricted provenance propagation (non-empty and empty)
  res_in <- whep::whep_carry_access(
    dplyr::mutate(one_row, data_access = "restricted")
  )
  out_res <- whep::classify_panel_cells(res_in, value)
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")
  out_empty <- whep::classify_panel_cells(res_in[0L, ], value)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
})

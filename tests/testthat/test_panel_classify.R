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

testthat::test_that("classify_panel_cells satisfies closed-enum & geometry invariants", {
  panel <- tibble::tribble(
    ~polity, ~item, ~yr,  ~val,     ~flag,
    "ESP",   "wht", 1990, NA_real_, "E",
    "ESP",   "wht", 1995, 100,      "A",
    "ESP",   "wht", 1998, 0,        "I",
    "ESP",   "wht", 2000, -50,      "A",
    "ESP",   "wht", 2002, Inf,      "F",
    "ESP",   "wht", 2004, -Inf,     "Im",
    "ESP",   "wht", 2006, NaN,      "Fc",
    "ESP",   "wht", 2010, 200,      "P",
    "ESP",   "wht", 2015, NA_real_, "A",
    "FRA",   "wht", 1990, 50,       "A",
    "FRA",   "wht", 1995, NA_real_, "A",
    "FRA",   "wht", 2000, 75,       "A",
    "FRA",   "wht", 2005, NA_real_, "A",
    "ISL",   "wht", 1990, 0,        "E",
    "ISL",   "wht", 2000, NA_real_, "I"
  )
  na_tbl <- tibble::tibble(polity = "FRA", yr = 2005)
  sz_tbl <- tibble::tibble(polity = "ESP", item = "wht", yr = 1998)
  brk_tbl <- tibble::tibble(polity = "FRA", yr = 2000)

  # Grouped input must still return an ungrouped tibble
  res <- whep::classify_panel_cells(
    dplyr::group_by(panel, .data$polity),
    value_col = "val",
    time_col = "yr",
    .by = c("polity", "item"),
    options = list(
      flag_col = "flag",
      not_applicable = na_tbl,
      structural_zeros = sz_tbl,
      breaks = brk_tbl
    )
  )

  testthat::expect_false(dplyr::is_grouped_df(res))
  testthat::expect_equal(nrow(res), nrow(panel))
  testthat::expect_null(attr(res, ".internal.selfref"))

  valid_st <- c(
    "observed",
    "published_zero",
    "structural_zero",
    "not_applicable",
    "missing"
  )
  valid_gp <- c("observed", "backward", "interior", "forward", "unanchored")
  testthat::expect_true(all(res$status %in% valid_st))
  testthat::expect_false(anyNA(res$status))
  testthat::expect_true(all(res$gap_position %in% valid_gp))
  testthat::expect_false(anyNA(res$gap_position))
  testthat::expect_false(anyNA(res$weak_obs))

  # Bijection invariants on unique-timestamp segments
  is_obs <- res$status == "observed"
  testthat::expect_identical(res$gap_position == "observed", is_obs)
  testthat::expect_identical(!is.na(res$distance) & res$distance == 0L, is_obs)
  testthat::expect_identical(
    res$gap_position == "unanchored",
    is.na(res$distance)
  )
  is_int <- res$gap_position == "interior"
  testthat::expect_identical(is_int, !is.na(res$gap_length))
  # Triangle / midpoint bound: 1 <= distance <= floor(gap_length / 2)
  testthat::expect_true(all(res$distance[is_int] >= 1L))
  testthat::expect_true(all(
    res$distance[is_int] <= floor(res$gap_length[is_int] / 2)
  ))

  # weak_obs is TRUE only on observed rows (never on zero/missing/NA)
  testthat::expect_true(all(!res$weak_obs[!is_obs]))

  # Inf, -Inf, NaN all classify as "missing"
  esp_bad <- res[res$polity == "ESP" & res$yr %in% c(2002, 2004, 2006), ]
  testthat::expect_equal(esp_bad$status, rep("missing", 3L))

  # segment_id starts at 1L in every group and increments by 0 or 1
  for (pol in unique(res$polity)) {
    segs <- res$segment_id[res$polity == pol]
    testthat::expect_equal(segs[[1L]], 1L)
    if (length(segs) > 1L) {
      testthat::expect_true(all(diff(segs) %in% c(0L, 1L)))
    }
  }

  # 0-row grouped_df also returns ungrouped tibble
  res_g0 <- whep::classify_panel_cells(
    dplyr::group_by(panel[0L, ], .data$polity),
    val,
    time_col = yr,
    .by = "polity"
  )
  testthat::expect_false(dplyr::is_grouped_df(res_g0))
  testthat::expect_equal(nrow(res_g0), 0L)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_in_set(res, "status", valid_st)
    pointblank::expect_col_vals_in_set(res, "gap_position", valid_gp)
    pointblank::expect_col_vals_not_null(res, "segment_id")
    pointblank::expect_col_vals_not_null(res, "weak_obs")
  }
})

testthat::test_that("classify_panel_cells weak flags, negative/zero runs & keys", {
  # Every documented weak flag sets weak_obs on observed rows only
  all_flags <- c(
    "E",
    "I",
    "F",
    "Im",
    "Fc",
    "P",
    "A",
    "Official",
    "",
    "X",
    "*",
    "M",
    NA_character_
  )
  flg_tbl <- tibble::tibble(
    year = 2000L + seq_along(all_flags),
    value = seq_along(all_flags) * 10,
    flag = factor(all_flags, exclude = NULL)
  )
  res_flg <- whep::classify_panel_cells(
    flg_tbl,
    value,
    options = list(flag_col = "flag")
  )
  testthat::expect_equal(
    res_flg$weak_obs,
    c(rep(TRUE, 6L), rep(FALSE, 7L))
  )

  # Negative flat runs and zero flat runs are NOT flagged as carry-forward;
  # positive flat runs do NOT bridge across .by group boundaries
  runs_tbl <- tibble::tribble(
    ~grp, ~year, ~value,
    "N",  2000L, -10,
    "N",  2001L, -10,
    "N",  2002L, -10,
    "N",  2003L, -10,
    "Z",  2000L, 0,
    "Z",  2001L, 0,
    "Z",  2002L, 0,
    "G1", 2000L, 50,
    "G1", 2001L, 50,
    "G2", 2002L, 50,
    "G2", 2003L, 50
  )
  res_runs <- whep::classify_panel_cells(
    runs_tbl,
    value,
    .by = "grp",
    options = list(carry_forward_min = 3L)
  )
  testthat::expect_true(all(!res_runs$weak_obs))
  testthat::expect_equal(
    res_runs$status[res_runs$grp == "N"],
    rep("observed", 4L)
  )
  testthat::expect_equal(
    res_runs$status[res_runs$grp == "Z"],
    rep("published_zero", 3L)
  )

  # Exact carry_forward_min = 2L boundary flags G1 and G2 runs
  res_cf2 <- whep::classify_panel_cells(
    runs_tbl,
    value,
    .by = "grp",
    options = list(carry_forward_min = 2L)
  )
  testthat::expect_true(all(res_cf2$weak_obs[res_cf2$grp %in% c("G1", "G2")]))
  testthat::expect_true(all(!res_cf2$weak_obs[res_cf2$grp %in% c("N", "Z")]))

  # Key matching: int vs double mismatch, factor fallback, Date, duplicate keys,
  # 0-row key_tbl, all-NA key_tbl, POSIXct .by non-radix sort, break on last row
  key_panel <- tibble::tibble(
    grp = as.POSIXct(
      rep(c("2020-01-01", "2020-01-02"), each = 3L),
      tz = "UTC"
    ),
    polity = rep(c("ESP", "FRA"), each = 3L),
    obs_date = as.Date(c(
      "2000-01-01",
      "2001-01-01",
      "2002-01-01",
      "2000-01-01",
      "2001-01-01",
      "2002-01-01"
    )),
    year = rep(c(2000L, 2001L, 2002L), times = 2L),
    value = c(10, 20, 30, 40, 50, NA_real_)
  )
  res_keys <- whep::classify_panel_cells(
    key_panel[rev(seq_len(nrow(key_panel))), ],
    value,
    .by = "grp",
    options = list(
      # Factor vs character triggers dplyr::left_join fallback
      structural_zeros = tibble::tibble(
        polity = factor(c("ESP", "ESP")),
        year = c(2000, 2000)
      ),
      # Date key match
      not_applicable = tibble::tibble(
        obs_date = as.Date(c("2001-01-01", NA)),
        polity = c("FRA", "ESP")
      ),
      # Double year matching integer year; break on last row of each group
      breaks = tibble::tibble(year = c(2002, 2002))
    )
  )
  esp_rows <- res_keys[res_keys$polity == "ESP", ]
  fra_rows <- res_keys[res_keys$polity == "FRA", ]
  testthat::expect_equal(
    esp_rows$status,
    c("structural_zero", "observed", "observed")
  )
  testthat::expect_equal(esp_rows$segment_id, c(1L, 1L, 2L))
  testthat::expect_equal(
    fra_rows$status,
    c("observed", "not_applicable", "missing")
  )
  testthat::expect_equal(fra_rows$segment_id, c(1L, 1L, 2L))
  testthat::expect_identical(fra_rows$gap_position[[3L]], "unanchored")

  # 0-row and all-NA key tables match nothing
  res_nokey <- whep::classify_panel_cells(
    tibble::tibble(polity = "ESP", year = 2000L, value = 10),
    value,
    .by = "polity",
    options = list(
      not_applicable = tibble::tibble(polity = character(0), year = integer(0)),
      structural_zeros = tibble::tibble(
        polity = NA_character_,
        year = NA_integer_
      ),
      breaks = tibble::tibble(year = NA_real_)
    )
  )
  testthat::expect_identical(res_nokey$status, "observed")
  testthat::expect_identical(res_nokey$segment_id, 1L)

  # Duplicate timestamp without break with both left and right observed anchors
  dup_mid <- tibble::tribble(
    ~polity, ~year, ~value,
    "ESP",   1995L, 50,
    "ESP",   2000L, NA_real_,
    "ESP",   2000L, 100,
    "ESP",   2005L, 200
  )
  res_dm <- whep::classify_panel_cells(dup_mid, value, .by = "polity")
  testthat::expect_equal(
    res_dm$gap_position,
    c("observed", "interior", "observed", "observed")
  )
  testthat::expect_equal(res_dm$distance, c(0L, 0L, 0L, 0L))
  testthat::expect_equal(
    res_dm$gap_length,
    c(NA_integer_, 5L, NA_integer_, NA_integer_)
  )
})

testthat::test_that("classify_panel_cells restricted dt & all abort branches", {
  # Restricted data.table (non-empty and 0-row) propagates access cleanly
  dt_in <- data.table::data.table(
    polity = c("FRA", "ESP"),
    year = c(2001L, 2000L),
    value = c(20, 10),
    data_access = c("restricted", "restricted")
  )
  dt_r <- whep::whep_carry_access(dt_in)[, data_access := NULL]
  snap <- serialize(dt_r, NULL)

  res_dt <- whep::classify_panel_cells(dt_r, value, .by = "polity")
  testthat::expect_identical(serialize(dt_r, NULL), snap)
  testthat::expect_identical(whep::whep_data_access(res_dt), "restricted")
  testthat::expect_s3_class(res_dt, "whep_restricted_tbl")
  testthat::expect_null(attr(res_dt, ".internal.selfref"))

  res_dt0 <- whep::classify_panel_cells(dt_r[0L, ], value, .by = "polity")
  testthat::expect_identical(whep::whep_data_access(res_dt0), "restricted")
  testthat::expect_s3_class(res_dt0, "whep_restricted_tbl")
  testthat::expect_null(attr(res_dt0, ".internal.selfref"))

  # Exhaustive validation abort paths
  df <- tibble::tibble(polity = c("A", "A"), year = c(2000, 2001), value = 1:2)
  testthat::expect_error(whep::classify_panel_cells("not_df", value))
  testthat::expect_error(whep::classify_panel_cells(df, NULL))
  testthat::expect_error(whep::classify_panel_cells(df, value, time_col = NULL))
  testthat::expect_error(whep::classify_panel_cells(df, value, .by = 123))
  testthat::expect_error(
    whep::classify_panel_cells(df, value, .by = NA_character_)
  )
  testthat::expect_error(whep::classify_panel_cells(df, value, .by = ""))
  testthat::expect_error(whep::classify_panel_cells(df, value, .by = "nope"))
  testthat::expect_error(
    whep::classify_panel_cells(
      tibble::tibble(year = c(2000, Inf), value = c(1, 2)),
      value
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      tibble::tibble(year = c(2000, NaN), value = c(1, 2)),
      value
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(df, value, options = "bad")
  )
  testthat::expect_error(
    whep::classify_panel_cells(df, value, options = list(3L))
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(carry_forward_min = 2.5)
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(carry_forward_min = Inf)
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(carry_forward_min = NA_integer_)
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(carry_forward_min = c(2L, 3L))
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(df, value, options = list(flag_col = "missing"))
  )
  testthat::expect_error(
    whep::classify_panel_cells(df, value, options = list(flag_col = 1L))
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(not_applicable = "bad")
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(structural_zeros = tibble::tibble())
    )
  )
  testthat::expect_error(
    whep::classify_panel_cells(
      df,
      value,
      options = list(not_applicable = tibble::tibble(nope = 1))
    )
  )
})

# Regression tests for PC-1, PC-2, PC-3 ---------------------------------------

testthat::test_that("PC-1: duplicate timestamps at a break keep one segment & row-order invariance", {
  # Mid-series break with duplicate timestamps at 2005
  p_a <- tibble::tribble(
    ~polity, ~year, ~value,
    "ESP",   2000L, 10,
    "ESP",   2005L, 20,
    "ESP",   2005L, NA_real_,
    "ESP",   2006L, 30
  )
  p_b <- p_a[c(1L, 3L, 2L, 4L), ]
  brks <- tibble::tibble(year = 2005L)

  res_a <- whep::classify_panel_cells(
    p_a,
    value,
    .by = "polity",
    options = list(breaks = brks)
  )
  res_b <- whep::classify_panel_cells(
    p_b,
    value,
    .by = "polity",
    options = list(breaks = brks)
  )

  testthat::expect_equal(res_a$segment_id, c(1L, 2L, 2L, 2L))
  testthat::expect_equal(res_b$segment_id, c(1L, 2L, 2L, 2L))

  # Geometry of the NA row at 2005 is invariant to permutation of duplicates
  na_a <- res_a[res_a$status == "missing", ]
  na_b <- res_b[res_b$status == "missing", ]
  testthat::expect_identical(na_a$gap_position, "interior")
  testthat::expect_identical(na_b$gap_position, "interior")
  testthat::expect_identical(na_a$distance, 0L)
  testthat::expect_identical(na_b$distance, 0L)
  testthat::expect_identical(na_a$gap_length, 1L)
  testthat::expect_identical(na_b$gap_length, 1L)

  # Group-start break with duplicate timestamps stays in segment 1L
  p_start <- tibble::tribble(
    ~polity, ~year, ~value,
    "ESP",   2005L, 20,
    "ESP",   2005L, NA_real_,
    "ESP",   2005L, 25,
    "ESP",   2006L, 30
  )
  res_start <- whep::classify_panel_cells(
    p_start,
    value,
    .by = "polity",
    options = list(breaks = brks)
  )
  testthat::expect_equal(res_start$segment_id, c(1L, 1L, 1L, 1L))
})

testthat::test_that("PC-2: non-numeric value_col aborts cleanly without coercion warning", {
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::classify_panel_cells(
        tibble::tibble(year = c(2000L, 2001L), value = c("10", "bad")),
        value
      ),
      regexp = "numeric"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::classify_panel_cells(
        tibble::tibble(year = integer(0), value = character(0)),
        value
      ),
      regexp = "numeric"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::classify_panel_cells(
        tibble::tibble(year = c(2000L, 2001L), value = c(TRUE, FALSE)),
        value
      ),
      regexp = "numeric"
    )
  )

  # All-NA logical value_col (and 0-row logical) remain valid numeric outputs
  res_na <- whep::classify_panel_cells(
    tibble::tibble(year = c(2000L, 2001L), value = c(NA, NA)),
    value
  )
  testthat::expect_equal(res_na$status, c("missing", "missing"))
  testthat::expect_true(is.numeric(res_na$value))

  res_l0 <- whep::classify_panel_cells(
    tibble::tibble(year = integer(0), value = logical(0)),
    value
  )
  testthat::expect_equal(nrow(res_l0), 0L)
  testthat::expect_true(is.numeric(res_l0$value))
})

testthat::test_that("PC-3: carry_forward_min > integer max aborts cleanly", {
  df <- tibble::tibble(year = 2000L:2002L, value = c(10, 10, 10))
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::classify_panel_cells(
        df,
        value,
        options = list(carry_forward_min = 1e12)
      ),
      regexp = "carry_forward_min"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::classify_panel_cells(
        df,
        value,
        options = list(carry_forward_min = .Machine$integer.max + 1)
      ),
      regexp = "carry_forward_min"
    )
  )
  res_max <- whep::classify_panel_cells(
    df,
    value,
    options = list(carry_forward_min = .Machine$integer.max)
  )
  testthat::expect_true(all(!res_max$weak_obs))
})

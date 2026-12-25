# The "correct" setting of `hist_trade_scale` (whep#1085, whep#1117).
#
# A synthetic miniature of the three populations the real pins hold above the
# world bound: a USA cotton-lint series with two ten-fold years interleaved
# with correct ones, a tobacco-products row that no partner books at all, and a
# British import that is consistent with its own mirror.
.x10_rows <- function() {
  tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value,
    1900L, "USA",  767L,             "export", 2000e3,
    1901L, "USA",  767L,             "export", 20000e3,
    1902L, "USA",  767L,             "export", 2100e3,
    1903L, "USA",  767L,             "export", 21000e3,
    1904L, "USA",  767L,             "export", 2200e3,
    1900L, "GBR",  767L,             "import", 2500e3,
    1901L, "GBR",  767L,             "import", 2500e3,
    1902L, "GBR",  767L,             "import", 2500e3,
    1903L, "GBR",  767L,             "import", 2500e3,
    1904L, "GBR",  767L,             "import", 2500e3,
    1903L, "USA",  831L,             "export", 115000e3,
    1901L, "GBR",  773L,             "import", 500e3,
    1901L, "RUS",  773L,             "export", 600e3
  ) |>
    data.table::as.data.table()
}

.x10_reference <- function() {
  tibble::tribble(
    ~item_code_trade, ~element, ~world_max,
    767L,             "export", 9000e3,
    767L,             "import", 9000e3,
    831L,             "export", 725e3,
    773L,             "import", 300e3,
    773L,             "export", 900e3
  ) |>
    data.table::as.data.table()
}

.x10_classified <- function() {
  rows <- .x10_rows()
  rows[
    .x10_reference(),
    world_max := i.world_max,
    on = c(
      "item_code_trade",
      "element"
    )
  ]
  whep:::.classify_hist_trade_scale(rows)
}

test_that("a ten-fold year proven by its mirror and neighbours is x10", {
  cls <- .x10_classified()
  usa <- cls[iso3c == "USA" & item_code_trade == 767L]

  expect_equal(
    usa[year %in% c(1901L, 1903L), hist_trade_class],
    c(
      "x10",
      "x10"
    )
  )
  # The correct years in between are within the bound and never classified.
  expect_true(all(is.na(usa[!year %in% c(1901L, 1903L), hist_trade_class])))
  # Partner side is GBR's import; the neighbours are the clean USA years.
  expect_equal(usa[year == 1901L, mirror], 2500e3)
  expect_equal(usa[year == 1901L, neighbour], 2100e3)
})

test_that("a row no partner books is not a mass", {
  cls <- .x10_classified()

  expect_equal(cls[item_code_trade == 831L, hist_trade_class], "not_mass")
  expect_equal(cls[item_code_trade == 831L, mirror], 0)
})

test_that("a row consistent with its own mirror is unexplained", {
  cls <- .x10_classified()
  gbr <- cls[iso3c == "GBR" & item_code_trade == 773L]

  expect_equal(gbr$hist_trade_class, "unexplained")
})

test_that("a ten-fold row with no clean neighbour is not corrected", {
  rows <- .x10_rows()[
    !(iso3c == "USA" &
      item_code_trade == 767L &
      year %in% c(1900L, 1902L, 1904L))
  ]
  rows[
    .x10_reference(),
    world_max := i.world_max,
    on = c(
      "item_code_trade",
      "element"
    )
  ]
  cls <- whep:::.classify_hist_trade_scale(rows)

  expect_equal(
    cls[iso3c == "USA" & item_code_trade == 767L, hist_trade_class],
    c("unexplained", "unexplained")
  )
})

test_that("a neighbour ratio that is not one power of ten is not x10", {
  rows <- .x10_rows()
  # 100x its neighbours: ten-fold would still leave it ten times too large.
  rows[
    iso3c == "USA" & year == 1901L & item_code_trade == 767L,
    value := 8500e3 * 10
  ]
  rows[
    .x10_reference(),
    world_max := i.world_max,
    on = c(
      "item_code_trade",
      "element"
    )
  ]
  cls <- whep:::.classify_hist_trade_scale(rows)

  expect_true(
    cls[iso3c == "USA" & year == 1901L, hist_trade_class] != "x10"
  )
})

test_that("correct divides the x10 rows by ten and drops the rest", {
  expect_message(
    expect_warning(
      out <- whep:::.screen_hist_trade_scale(
        .x10_rows(),
        .x10_reference(),
        method = "correct"
      ),
      class = "whep_hist_trade_scale"
    ),
    class = "whep_hist_trade_correct"
  )

  usa <- out[iso3c == "USA" & item_code_trade == 767L][order(year)]
  expect_equal(usa$value, c(2000e3, 2000e3, 2100e3, 2100e3, 2200e3))
  expect_false(831L %in% out$item_code_trade)
  expect_false(any(out$iso3c == "GBR" & out$item_code_trade == 773L))
  # The unflagged rows, including the whole partner side, are untouched.
  expect_equal(sum(out[iso3c == "GBR"]$value), 5 * 2500e3)
  expect_setequal(names(out), names(.x10_rows()))
})

test_that("correct records per row what it did", {
  suppressMessages(suppressWarnings(
    out <- whep:::.screen_hist_trade_scale(
      .x10_rows(),
      .x10_reference(),
      method = "correct"
    )
  ))
  log <- attr(out, "hist_trade_scale_log")

  expect_s3_class(log, "tbl_df")
  expect_equal(nrow(log), 4L)
  expect_setequal(
    log$hist_trade_scale_action,
    c("divided_by_10", "dropped_not_mass", "dropped_unexplained")
  )
  x10 <- log[log$hist_trade_scale_action == "divided_by_10", ]
  expect_equal(x10$value_used, x10$value_published / 10)
  expect_true(all(
    log$value_used[log$hist_trade_scale_action != "divided_by_10"] == 0
  ))
  expect_true(all(log$method_hist_trade_scale == "correct"))
})

test_that("report and drop log their flagged rows without classifying", {
  suppressWarnings({
    kept <- whep:::.screen_hist_trade_scale(
      .x10_rows(),
      .x10_reference(),
      method = "report"
    )
    dropped <- whep:::.screen_hist_trade_scale(
      .x10_rows(),
      .x10_reference(),
      method = "drop"
    )
  })

  expect_equal(sum(kept$value), sum(.x10_rows()$value))
  expect_true(all(
    attr(kept, "hist_trade_scale_log")$hist_trade_scale_action == "kept"
  ))
  expect_true(all(
    attr(dropped, "hist_trade_scale_log")$hist_trade_scale_action == "dropped"
  ))
  expect_true(all(is.na(attr(kept, "hist_trade_scale_log")$hist_trade_class)))
  expect_equal(nrow(dropped), nrow(.x10_rows()) - 4L)
})

test_that("correct classifies on neighbours outside the kept years", {
  suppressMessages(suppressWarnings(
    out <- whep:::.screen_hist_trade_scale(
      .x10_rows(),
      .x10_reference(),
      method = "correct",
      keep_years = 1901L
    )
  ))

  expect_equal(unique(out$year), 1901L)
  expect_equal(out[iso3c == "USA" & item_code_trade == 767L, value], 2000e3)
  expect_equal(attr(out, "hist_trade_scale_log")$year, c(1901L, 1901L))
})

test_that(".hist_trade_read_years widens only for correct", {
  expect_equal(whep:::.hist_trade_read_years(1950:1960, "report"), 1950:1960)
  expect_null(whep:::.hist_trade_read_years(NULL, "correct"))
  expect_equal(whep:::.hist_trade_read_years(1950:1960, "correct"), 1945:1965)
})

test_that(".read_historical_trade reads wider and trims back for correct", {
  asked <- NULL
  pin <- tibble::tribble(
    ~iso3, ~year, ~item_code, ~measurement, ~value,
    "USA", 1900L, 767,        "1000 MT",    2000,
    "USA", 1901L, 767,        "1000 MT",    20000,
    "USA", 1902L, 767,        "1000 MT",    2100
  )
  partner <- tibble::tribble(
    ~iso3, ~year, ~item_code, ~measurement, ~value,
    "GBR", 1900L, 767,        "1000 MT",    2500,
    "GBR", 1901L, 767,        "1000 MT",    2500,
    "GBR", 1902L, 767,        "1000 MT",    2500
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      asked <<- years
      rows <- if (pin_alias == "historical-trade-exports") pin else partner
      data.table::as.data.table(rows[rows$year %in% years, ])
    }
  )

  suppressMessages(suppressWarnings(
    out <- whep:::.read_historical_trade(
      years = 1901L,
      reference = .x10_reference(),
      scale_screen = "correct"
    )
  ))

  expect_equal(asked, 1896:1906)
  expect_equal(unique(out$year), 1901L)
  usa <- out[out$area_code == 231L & out$element == "export", ]
  expect_equal(sum(usa$value), 2000e3)
  log <- attr(out, "hist_trade_scale_log")
  expect_equal(log$hist_trade_scale_action, "divided_by_10")
})

test_that("\"correct\" is the default hist_trade_scale", {
  expect_identical(whep:::.hist_trade_scale_choices()[[1]], "correct")
  expect_identical(
    whep::cbs_options()$hist_trade_scale,
    "correct"
  )
})

test_that("historical trade pins match documented frozen versions (#1329)", {
  hist_pins <- whep::whep_inputs |>
    dplyr::filter(
      alias %in% c("historical-trade-exports", "historical-trade-imports")
    ) |>
    dplyr::arrange(alias)

  expect_identical(
    hist_pins$alias,
    c("historical-trade-exports", "historical-trade-imports")
  )
  expect_identical(
    hist_pins$version,
    c("20260325T121518Z-d548c", "20260325T121523Z-72a63")
  )
  expect_identical(hist_pins$access, c("public", "public"))
})

test_that("integer values work cleanly without crash or truncation", {
  dt_int <- data.table::data.table(
    year = c(
      1900L,
      1901L,
      1910L,
      1911L,
      1912L,
      1900L,
      1901L,
      1910L,
      1911L,
      1912L
    ),
    iso3c = c(rep("USA", 5L), rep("GBR", 5L)),
    item_code_trade = 767L,
    element = c(rep("export", 5L), rep("import", 5L)),
    value = c(
      2000L,
      20005L,
      2000L,
      2200L,
      21005L,
      2500L,
      2500L,
      2500L,
      2500L,
      2500L
    ),
    world_max = 9000L
  )

  cls <- whep:::.classify_hist_trade_scale(dt_int)
  expect_identical(
    cls[iso3c == "USA" & year %in% c(1901L, 1912L), hist_trade_class],
    c("x10", "x10")
  )
  cor <- testthat::expect_no_warning(whep:::.correct_hist_trade_scale(cls))
  expect_equal(
    cor[iso3c == "USA" & year == 1901L, value],
    2000.5
  )
  lg <- whep:::.hist_trade_scale_log(cls, "correct")
  expect_equal(lg$value_used, c(2000.5, 2100.5))
})

test_that(".hist_trade_mirror sums duplicate own rows per reporter", {
  dt_dup <- data.table::data.table(
    year = c(1901L, 1901L, 1901L, 1901L),
    iso3c = c("USA", "USA", "USA", "GBR"),
    item_code_trade = 767L,
    element = c("export", "import", "import", "import"),
    value = c(500, 100, 200, 50),
    world_max = 9000
  )
  expect_equal(whep:::.hist_trade_mirror(dt_dup), c(50, 0, 0, 500))
})

test_that("NA values stay unflagged and pre-existing flagged column survives", {
  dt_na <- data.table::data.table(
    year = c(1900L, 1901L, 1900L, 1901L),
    iso3c = c("USA", "USA", "GBR", "GBR"),
    item_code_trade = 767L,
    element = c("export", "export", "import", "import"),
    value = c(2000, NA_real_, 2500, 2500),
    world_max = 9000,
    flagged = c("keep1", "keep2", "keep3", "keep4")
  )
  cls <- whep:::.classify_hist_trade_scale(dt_na)
  expect_true(all(is.na(cls$hist_trade_class)))
  expect_identical(cls$flagged, dt_na$flagged)
  cor <- whep:::.correct_hist_trade_scale(cls)
  expect_identical(nrow(cor), 4L)
})

test_that("negative unflagged values emit no NaNs warning", {
  dt_neg <- data.table::data.table(
    year = c(1900L, 1901L, 1900L, 1901L),
    iso3c = c("USA", "USA", "GBR", "GBR"),
    item_code_trade = 767L,
    element = c("export", "export", "import", "import"),
    value = c(2000, -5, 2500, 2500),
    world_max = 9000
  )
  cls <- testthat::expect_no_warning(whep:::.classify_hist_trade_scale(dt_neg))
  expect_true(all(is.na(cls$hist_trade_class)))
})

test_that("NA or unknown keys never cross-match in mirror or neighbour", {
  dt_el <- data.table::data.table(
    year = c(1901L, 1901L),
    iso3c = c("USA", "GBR"),
    item_code_trade = 767L,
    element = c("other", NA_character_),
    value = c(100, 500),
    world_max = 9000
  )
  expect_equal(whep:::.hist_trade_mirror(dt_el), c(0, 0))

  dt_na_yr <- data.table::data.table(
    year = c(NA_integer_, NA_integer_),
    iso3c = c("USA", "GBR"),
    item_code_trade = 767L,
    element = c("export", "import"),
    value = c(2000, 2500),
    world_max = 9000
  )
  expect_equal(whep:::.hist_trade_mirror(dt_na_yr), c(0, 0))

  dt_na_iso <- data.table::data.table(
    year = c(1900L, 1901L, 1900L, 1901L),
    iso3c = c(NA_character_, NA_character_, "GBR", "GBR"),
    item_code_trade = 767L,
    element = c("export", "export", "import", "import"),
    value = c(2000, 20000, 2500, 2500),
    world_max = 9000
  )
  cls_iso <- whep:::.classify_hist_trade_scale(dt_na_iso)
  expect_true(all(is.na(cls_iso$neighbour[is.na(cls_iso$iso3c)])))
  expect_false(identical(cls_iso$hist_trade_class[2L], "x10"))
})

test_that("hist_trade_scale handles tibbles, restricted access, method", {
  tbl_in <- tibble::tibble(
    year = c(1900L, 1901L, 1900L, 1901L),
    iso3c = c("USA", "USA", "GBR", "GBR"),
    item_code_trade = 767L,
    element = c("export", "export", "import", "import"),
    value = c(2000, 20000, 2500, 2500),
    world_max = 9000
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))

  cls_tbl <- tibble::as_tibble(whep:::.classify_hist_trade_scale(tbl_in)) |>
    whep::whep_carry_access(tbl_in)
  cor_from_tbl <- whep:::.correct_hist_trade_scale(cls_tbl)
  log_from_tbl <- whep:::.hist_trade_scale_log(cls_tbl, "correct")

  expect_identical(whep::whep_data_access(cor_from_tbl), "restricted")
  expect_identical(whep::whep_data_access(log_from_tbl), "restricted")
  expect_equal(cor_from_tbl[iso3c == "USA" & year == 1901L, value], 2000)

  expect_error(
    whep:::.hist_trade_scale_log(cls_tbl, "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep:::.hist_trade_scale_action("x10", "bogus"),
    class = "rlang_error"
  )
})

test_that(".inform_hist_trade_correct handles grouped_df and cli glue", {
  lg_grp <- tibble::tibble(
    hist_trade_scale_action = "divided_by_10",
    value_published = 1e6
  ) |>
    dplyr::group_by(.data$hist_trade_scale_action)
  expect_message(
    whep:::.inform_hist_trade_correct(lg_grp),
    class = "whep_hist_trade_correct"
  )

  lg_glue <- tibble::tibble(
    hist_trade_scale_action = "{stop('boom')}",
    value_published = 1e6
  )
  expect_message(
    whep:::.inform_hist_trade_correct(lg_glue),
    class = "whep_hist_trade_correct"
  )
})

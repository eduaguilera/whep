# Offline invariant and edge-case tests for historical trade scale
# classification (`R/hist_trade_scale.R`) and trade source year expansion
# (`R/sources.R`). Complementary to `test_hist_trade_scale.R`, `test_sources.R`,
# and `test_resolve_polity_label.R`.

test_that(".classify_hist_trade_scale enforces exact world_max, mirror, and 10x threshold boundaries", {
  # 1. value == world_max is strictly unflagged; barely above is flagged.
  # 2. val / 10 == world_max passes condition 1 ("x10");
  #    val / 10 == world_max + 1 fails condition 1 while passing mirror -> "unexplained".
  # 3. val == mirror is consistent with partner side -> "unexplained".
  # 4. val / 10 == mirror passes mirror check -> "x10";
  #    val / 10 > mirror fails mirror check -> "not_mass" (even with clean neighbour).
  # 5. world_max = NA stays unflagged and can still serve as a clean neighbour.
  dt <- tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value,    ~world_max,
    # Series 101: exact world_max unflagged + clean neighbour; exact 10*wmax -> x10;
    #             10*wmax + 10 -> unexplained (val/10 = 1001 > wmax = 1000, <= mirror = 2000).
    1900L, "USA",  101L,             "export", 1000,      1000,
    1901L, "USA",  101L,             "export", 10000,     1000,
    1902L, "USA",  101L,             "export", 10010,     1000,
    1900L, "GBR",  101L,             "import", 2000,      5000,
    1901L, "GBR",  101L,             "import", 2000,      5000,
    1902L, "GBR",  101L,             "import", 2000,      5000,
    # Series 102: exact mirror boundaries (val == mirror -> unexplained;
    #             val/10 == mirror -> x10; val/10 > mirror -> not_mass).
    1900L, "USA",  102L,             "export", 1000,      NA_real_,
    1901L, "USA",  102L,             "export", 2000,      1500,
    1902L, "USA",  102L,             "export", 10000,     1500,
    1903L, "USA",  102L,             "export", 10001,     1500,
    1900L, "GBR",  102L,             "import", 1000,      5000,
    1901L, "GBR",  102L,             "import", 2000,      5000,
    1902L, "GBR",  102L,             "import", 1000,      5000,
    1903L, "GBR",  102L,             "import", 1000,      5000
  ) |>
    data.table::as.data.table()

  cls <- whep:::.classify_hist_trade_scale(dt)

  s101 <- cls[iso3c == "USA" & item_code_trade == 101L][order(year)]
  expect_identical(
    s101$hist_trade_class,
    c(NA_character_, "x10", "unexplained")
  )
  expect_equal(s101$neighbour, c(1000, 1000, 1000))

  s102 <- cls[iso3c == "USA" & item_code_trade == 102L][order(year)]
  expect_identical(
    s102$hist_trade_class,
    c(NA_character_, "unexplained", "x10", "not_mass")
  )
  # Year 1900 had world_max = NA and value == mirror == 1000: qualifies as clean neighbour.
  expect_equal(s102$neighbour, c(1000, 1000, 1000, 1000))
})

test_that(".classify_hist_trade_scale enforces 5-year window, log10 ratio band, and clean-neighbour isolation", {
  # Exact +/- 5-year window vs +/- 6-year exclusion.
  win_dt <- tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value, ~world_max,
    # Series 201: clean neighbour at year - 5 (1900) -> x10 at 1905.
    1900L, "USA",  201L,             "export", 500,    1000,
    1905L, "USA",  201L,             "export", 5000,   1000,
    1900L, "GBR",  201L,             "import", 600,    5000,
    1905L, "GBR",  201L,             "import", 600,    5000,
    # Series 202: clean neighbour at year + 5 (1910) -> x10 at 1905.
    1905L, "USA",  202L,             "export", 5000,   1000,
    1910L, "USA",  202L,             "export", 500,    1000,
    1905L, "GBR",  202L,             "import", 600,    5000,
    1910L, "GBR",  202L,             "import", 600,    5000,
    # Series 203: clean neighbours only at year - 6 (1899) and year + 6 (1911) -> unexplained.
    1899L, "USA",  203L,             "export", 500,    1000,
    1905L, "USA",  203L,             "export", 5000,   1000,
    1911L, "USA",  203L,             "export", 500,    1000,
    1899L, "GBR",  203L,             "import", 600,    5000,
    1905L, "GBR",  203L,             "import", 600,    5000,
    1911L, "GBR",  203L,             "import", 600,    5000
  ) |>
    data.table::as.data.table()

  cls_win <- whep:::.classify_hist_trade_scale(win_dt)
  expect_identical(
    cls_win[iso3c == "USA" & year == 1905L][order(
      item_code_trade
    )]$hist_trade_class,
    c("x10", "x10", "unexplained")
  )
  expect_true(is.na(
    cls_win[iso3c == "USA" & item_code_trade == 203L & year == 1905L]$neighbour
  ))

  # Power-of-10 band: |log10(val / nbr) - 1| <= 0.5 -> ratio in [10^0.5, 10^1.5].
  # Keep val = 5000, world_max = 1000, mirror = 600; vary clean neighbour.
  band_ratios <- c(10^0.499, 10^0.501, 10^1.499, 10^1.501)
  band_nbrs <- 5000 / band_ratios
  band_dt <- data.table::data.table(
    year = c(
      rep(c(1900L, 1901L), length(band_nbrs)),
      rep(c(1900L, 1901L), length(band_nbrs))
    ),
    iso3c = c(
      rep("USA", 2L * length(band_nbrs)),
      rep("GBR", 2L * length(band_nbrs))
    ),
    item_code_trade = rep(
      rep(301L:304L, each = 2L),
      times = 2L
    ),
    element = c(
      rep("export", 2L * length(band_nbrs)),
      rep("import", 2L * length(band_nbrs))
    ),
    value = c(
      as.double(rbind(band_nbrs, rep(5000, length(band_nbrs)))),
      as.double(rbind(
        pmax(band_nbrs, 600),
        rep(600, length(band_nbrs))
      ))
    ),
    world_max = rep(
      as.double(rbind(
        pmax(band_nbrs, 2000),
        rep(1000, length(band_nbrs))
      )),
      times = 2L
    )
  )
  cls_band <- whep:::.classify_hist_trade_scale(band_dt)
  expect_identical(
    cls_band[iso3c == "USA" & year == 1901L][order(
      item_code_trade
    )]$hist_trade_class,
    c("unexplained", "x10", "x10", "unexplained")
  )

  # Clean-neighbour eligibility & series isolation:
  # - value == 0 excluded from neighbours;
  # - unflagged row with value > mirror excluded from neighbours;
  # - even count of clean neighbours returns exact median;
  # - other reporter / item / element never leaks into neighbour.
  elig_dt <- tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value, ~world_max,
    1900L, "USA",  401L,             "export", 0,      1000,
    1901L, "USA",  401L,             "export", 800,    1000,
    1902L, "USA",  401L,             "export", 200,    1000,
    1903L, "USA",  401L,             "export", 400,    1000,
    1904L, "USA",  401L,             "export", 3000,   1000,
    1900L, "GBR",  401L,             "import", 500,    5000,
    1901L, "GBR",  401L,             "import", 500,    5000,
    1902L, "GBR",  401L,             "import", 500,    5000,
    1903L, "GBR",  401L,             "import", 500,    5000,
    1904L, "GBR",  401L,             "import", 500,    5000,
    # Same item & year window, opposite element (import) and different reporter (FRA):
    1902L, "USA",  401L,             "import", 9999,   20000,
    1902L, "FRA",  401L,             "export", 9999,   20000
  ) |>
    data.table::as.data.table()

  cls_elig <- whep:::.classify_hist_trade_scale(elig_dt)
  usa_1904 <- cls_elig[
    iso3c == "USA" &
      item_code_trade == 401L &
      element == "export" &
      year == 1904L
  ]
  # Eligible clean neighbours: 1902 (200) and 1903 (400) -> median = 300.
  # 1900 (value == 0) and 1901 (800 > mirror 500) are excluded.
  expect_equal(usa_1904$neighbour, 300)
  expect_identical(usa_1904$hist_trade_class, "x10")
})

test_that(".classify_hist_trade_scale handles 0-row, zero, negative, non-finite, and extreme scales without warnings", {
  # 0-row inputs across all helpers.
  empty_dt <- data.table::data.table(
    year = integer(),
    iso3c = character(),
    item_code_trade = integer(),
    element = character(),
    value = numeric(),
    world_max = numeric()
  )
  cls0 <- whep:::.classify_hist_trade_scale(empty_dt)
  expect_identical(nrow(cls0), 0L)
  expect_true(all(
    c("mirror", "neighbour", "hist_trade_class") %in% names(cls0)
  ))
  expect_identical(whep:::.hist_trade_mirror(empty_dt), numeric(0L))
  expect_identical(whep:::.hist_trade_clean_neighbour(cls0), numeric(0L))
  cor0 <- whep:::.correct_hist_trade_scale(cls0)
  expect_identical(nrow(cor0), 0L)
  expect_false(any(
    c("mirror", "neighbour", "hist_trade_class") %in% names(cor0)
  ))
  log0 <- whep:::.hist_trade_scale_log(cls0, "correct")
  expect_identical(nrow(log0), 0L)
  expect_no_message(whep:::.inform_hist_trade_correct(log0))

  # Zero, flagged negative, negative partner mirror, Inf, -Inf, NaN, world_max = Inf.
  edge_dt <- tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value,  ~world_max,
    # Zero value with zero world_max -> unflagged; positive with zero world_max -> flagged.
    1900L, "USA",  501L,             "export", 0,       0,
    1901L, "USA",  501L,             "export", 5,       0,
    1901L, "GBR",  501L,             "import", 10,      100,
    # Flagged negative value (-500 > -1000) with positive mirror -> unexplained, no NaN warning.
    1900L, "USA",  502L,             "export", -500,    -1000,
    1900L, "GBR",  502L,             "import", 100,     1000,
    # Negative partner mirror -> not_mass, zero warnings.
    1900L, "USA",  503L,             "export", 500,     100,
    1900L, "GBR",  503L,             "import", -200,    1000,
    # Inf value -> not_mass, and Inf never corrupts partner mirror!
    1900L, "USA",  504L,             "export", Inf,     1000,
    1900L, "FRA",  504L,             "export", 200,     1000,
    1900L, "GBR",  504L,             "import", 500,     1000,
    # -Inf and NaN stay unflagged and do not corrupt mirrors; world_max = Inf never flags.
    1901L, "USA",  504L,             "export", -Inf,    1000,
    1901L, "FRA",  504L,             "export", NaN,     1000,
    1901L, "DEU",  504L,             "export", 1e12,    Inf,
    1901L, "GBR",  504L,             "import", 300,     1000
  ) |>
    data.table::as.data.table()

  cls_edge <- expect_no_warning(whep:::.classify_hist_trade_scale(edge_dt))
  expect_true(is.na(
    cls_edge[item_code_trade == 501L & year == 1900L]$hist_trade_class
  ))
  expect_identical(
    cls_edge[
      iso3c == "USA" & item_code_trade == 501L & year == 1901L
    ]$hist_trade_class,
    "unexplained"
  )
  expect_identical(
    cls_edge[iso3c == "USA" & item_code_trade == 502L]$hist_trade_class,
    "unexplained"
  )
  expect_identical(
    cls_edge[iso3c == "USA" & item_code_trade == 503L]$hist_trade_class,
    "not_mass"
  )
  expect_identical(
    cls_edge[
      iso3c == "USA" & item_code_trade == 504L & year == 1900L
    ]$hist_trade_class,
    "not_mass"
  )
  # GBR's 1900 import mirror sees only finite FRA export (200), never USA's Inf.
  expect_equal(
    cls_edge[iso3c == "GBR" & item_code_trade == 504L & year == 1900L]$mirror,
    200
  )
  # -Inf, NaN, and world_max = Inf remain unflagged.
  expect_true(all(is.na(
    cls_edge[item_code_trade == 504L & year == 1901L]$hist_trade_class
  )))
  expect_equal(
    cls_edge[iso3c == "GBR" & item_code_trade == 504L & year == 1901L]$mirror,
    1e12
  )

  # Positive scale-invariance (homogeneity of degree 0) across 12 orders of magnitude.
  base_dt <- tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value, ~world_max,
    1900L, "USA",  767L,             "export", 200,    900,
    1901L, "USA",  767L,             "export", 2000,   900,
    1900L, "GBR",  767L,             "import", 250,    900,
    1901L, "GBR",  767L,             "import", 250,    900,
    1901L, "USA",  831L,             "export", 5000,   500,
    1901L, "GBR",  773L,             "import", 500,    300,
    1901L, "RUS",  773L,             "export", 600,    900
  ) |>
    data.table::as.data.table()
  cls_base <- whep:::.classify_hist_trade_scale(base_dt)

  for (scale_k in c(1e-9, 1e9)) {
    scaled_dt <- data.table::copy(base_dt)
    scaled_dt[, `:=`(value = value * scale_k, world_max = world_max * scale_k)]
    cls_s <- whep:::.classify_hist_trade_scale(scaled_dt)
    expect_identical(cls_s$hist_trade_class, cls_base$hist_trade_class)
    expect_equal(cls_s$mirror, cls_base$mirror * scale_k, tolerance = 1e-10)
    expect_equal(
      cls_s$neighbour,
      cls_base$neighbour * scale_k,
      tolerance = 1e-10
    )
  }
})

test_that(".classify_hist_trade_scale is deterministic, permutation-invariant, non-mutating, and conserves mass with its log", {
  # Multi-reporter table where USA has BOTH export and import for the same item/year.
  dt <- tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value, ~world_max,
    1900L, "USA",  767L,             "export", 200,    900,
    1901L, "USA",  767L,             "export", 2000,   900,
    1901L, "USA",  767L,             "import", 9999,   20000,
    1900L, "GBR",  767L,             "import", 150,    900,
    1900L, "FRA",  767L,             "import", 100,    900,
    1901L, "GBR",  767L,             "import", 150,    900,
    1901L, "FRA",  767L,             "import", 100,    900,
    1901L, "USA",  831L,             "export", 5000,   500,
    1901L, "GBR",  773L,             "import", 500,    300,
    1901L, "RUS",  773L,             "export", 600,    900
  ) |>
    data.table::as.data.table()

  # Caller immutability + determinism across repeated calls.
  snap <- serialize(dt, NULL)
  cls1 <- whep:::.classify_hist_trade_scale(dt)
  cls2 <- whep:::.classify_hist_trade_scale(dt)
  expect_identical(serialize(dt, NULL), snap)
  expect_identical(cls1, cls2)

  # Mirror excludes own opposite flow (USA's 9999 import excluded from USA export mirror).
  usa_exp <- cls1[
    iso3c == "USA" & item_code_trade == 767L & element == "export"
  ]
  expect_equal(usa_exp$mirror, c(250, 250))
  expect_identical(usa_exp$hist_trade_class, c(NA_character_, "x10"))

  # Row-permutation invariance across multiple shuffles.
  key_cols <- c("year", "iso3c", "item_code_trade", "element")
  ref_ord <- data.table::copy(cls1)
  data.table::setorderv(ref_ord, key_cols)
  perms <- list(
    rev(seq_len(nrow(dt))),
    c(5L, 2L, 9L, 1L, 8L, 3L, 10L, 4L, 7L, 6L),
    c(10L, 6L, 2L, 8L, 4L, 9L, 5L, 1L, 7L, 3L)
  )
  for (ord in perms) {
    got <- whep:::.classify_hist_trade_scale(dt[ord])
    data.table::setorderv(got, key_cols)
    expect_identical(got, ref_ord)
  }

  # Conservation and world-bound invariants between classify, correct, and log.
  cls_snap <- serialize(cls1, NULL)
  cor <- whep:::.correct_hist_trade_scale(cls1)
  expect_identical(serialize(cls1, NULL), cls_snap)
  lg_cor <- whep:::.hist_trade_scale_log(cls1, "correct")
  lg_rep <- whep:::.hist_trade_scale_log(cls1, "report")
  lg_drp <- whep:::.hist_trade_scale_log(cls1, "drop")

  n_flagged <- sum(
    !is.na(cls1$world_max) & !is.na(cls1$value) & cls1$value > cls1$world_max
  )
  expect_identical(nrow(lg_cor), n_flagged)
  expect_identical(nrow(lg_rep), n_flagged)
  expect_identical(nrow(lg_drp), n_flagged)

  # Exact row-drop and mass conservation against the provenance log.
  expect_identical(
    nrow(cls1) - nrow(cor),
    sum(lg_cor$hist_trade_scale_action != "divided_by_10")
  )
  expect_equal(
    sum(cls1$value) - sum(cor$value),
    sum(lg_cor$value_published - lg_cor$value_used),
    tolerance = 1e-10
  )
  # Every surviving row after correction obeys the world bound.
  expect_true(all(is.na(cor$world_max) | cor$value <= cor$world_max))
  expect_false(any(
    c("hist_trade_class", "mirror", "neighbour") %in% names(cor)
  ))
  expect_equal(sum(lg_rep$value_used), sum(lg_rep$value_published))
  expect_equal(sum(lg_drp$value_used), 0)
})

test_that("hist_trade_scale helpers abort cleanly on non-data.frame and missing required columns", {
  for (bad_in in list(list(a = 1), seq_len(3L), NULL)) {
    expect_error(
      whep:::.classify_hist_trade_scale(bad_in),
      regexp = "must be a data frame"
    )
    expect_error(
      whep:::.hist_trade_mirror(bad_in),
      regexp = "must be a data frame"
    )
    expect_error(
      whep:::.hist_trade_clean_neighbour(bad_in),
      regexp = "must be a data frame"
    )
    expect_error(
      whep:::.correct_hist_trade_scale(bad_in),
      regexp = "must be a data frame"
    )
    expect_error(
      whep:::.hist_trade_scale_log(bad_in, "correct"),
      regexp = "must be a data frame"
    )
    expect_error(
      whep:::.inform_hist_trade_correct(bad_in),
      regexp = "must be a data frame"
    )
  }

  stub <- tibble::tibble(year = 1900L)
  expect_error(
    whep:::.classify_hist_trade_scale(stub),
    class = "whep_missing_column",
    regexp = "world_max"
  )
  expect_error(
    whep:::.hist_trade_mirror(stub),
    class = "whep_missing_column",
    regexp = "iso3c"
  )
  expect_error(
    whep:::.hist_trade_clean_neighbour(stub),
    class = "whep_missing_column",
    regexp = "mirror"
  )
  expect_error(
    whep:::.correct_hist_trade_scale(stub),
    class = "whep_missing_column",
    regexp = "hist_trade_class"
  )
  expect_error(
    whep:::.hist_trade_scale_log(stub, "report"),
    class = "whep_missing_column",
    regexp = "world_max"
  )
  expect_error(
    whep:::.inform_hist_trade_correct(stub),
    class = "whep_missing_column",
    regexp = "hist_trade_scale_action"
  )
})

test_that("expand_trade_sources satisfies exact row-count, year-bound, step, and no-silent-drop invariants", {
  # Mix of single-year, freq > span, exact multiple, non-divisible span,
  # fractional step, duplicate identical rows, non-filter NAs (kept),
  # and filter-column NAs (excluded cleanly even if timeline is inverted).
  src <- tibble::tribble(
    ~Name,         ~Trade,        ~Info_Format,     ~Timeline_Start, ~Timeline_End, ~Timeline_Freq, ~`Imp/Exp`,    ~SACO_link,       ~Notes,
    "single_1",    "t1",          "year",           1900,            1900,          1,              "Imp",         NA_character_,    "n1",
    "single_10",   "t2",          "year",           1905,            1905,          10,             "Exp",         "",               "n2",
    "wide_step",   "t3",          "partial_series", 1900,            1903,          10,             "Imp",         "https://saco/1", "n3",
    "exact_mul",   "t4",          "year",           1900,            1906,          2,              "Imp",         "https://saco/2", "n4",
    "non_div",     "t5",          "year",           1900,            1905,          2,              "Exp",         NA_character_,    "n5",
    "frac_step",   "t6",          "partial_series", 1900,            1901,          0.5,            "Imp",         NA_character_,    "n6",
    "dup_row",     "t7",          "year",           1910,            1911,          1,              "Imp",         "https://saco/7", "dup",
    "dup_row",     "t7",          "year",           1910,            1911,          1,              "Imp",         "https://saco/7", "dup",
    NA_character_, "t8",          NA_character_,    1920,            1921,          1,              NA_character_, NA_character_,    "na_meta",
    "drop_na_t",   NA_character_, "year",           1950,            1900,          0,              "Imp",         NA_character_,    "dropped"
  )

  expanded <- whep::expand_trade_sources(src) |>
    dplyr::ungroup()

  # Only the row with NA in `Trade` is filtered out; all 9 valid rows survive.
  valid_src <- src[seq_len(9L), ]
  exp_counts <- as.integer(
    floor(
      (valid_src$Timeline_End - valid_src$Timeline_Start) /
        valid_src$Timeline_Freq
    ) +
      1L
  )
  expect_identical(nrow(expanded), sum(exp_counts))
  expect_identical(sort(unique(expanded$No)), seq_len(9L))

  # Per-source invariants: exact count, min/max bounds, constant step, metadata intact.
  per_no <- expanded |>
    dplyr::summarise(
      n = dplyr::n(),
      min_yr = min(.data$Year),
      max_yr = max(.data$Year),
      start = dplyr::first(.data$Timeline_Start),
      end = dplyr::first(.data$Timeline_End),
      freq = dplyr::first(.data$Timeline_Freq),
      step_ok = if (dplyr::n() > 1L) {
        all(abs(diff(.data$Year) - dplyr::first(.data$Timeline_Freq)) < 1e-12)
      } else {
        TRUE
      },
      notes = dplyr::first(.data$Notes),
      .by = "No"
    ) |>
    dplyr::arrange(.data$No)

  expect_identical(per_no$n, exp_counts)
  expect_equal(per_no$min_yr, valid_src$Timeline_Start)
  expect_true(all(per_no$max_yr <= per_no$end))
  expect_true(all((per_no$end - per_no$max_yr) < per_no$freq))
  expect_true(all(per_no$step_ok))
  expect_identical(per_no$notes, valid_src$Notes)

  # Duplicate input rows (No 7 and 8) keep distinct No with 2 rows each, no cross-join.
  expect_identical(sum(expanded$No == 7L), 2L)
  expect_identical(sum(expanded$No == 8L), 2L)

  # Derived column invariants: ImpExp, In_Saco, Name suffixing.
  expect_identical(expanded$ImpExp, expanded$`Imp/Exp`)
  expect_type(expanded$In_Saco, "integer")
  expect_identical(expanded$In_Saco, as.integer(!is.na(expanded$SACO_link)))
  expect_identical(
    dplyr::filter(expanded, .data$No == 4L)$Name,
    c("exact_mul_1900", "exact_mul_1902", "exact_mul_1904", "exact_mul_1906")
  )
  expect_identical(
    dplyr::filter(expanded, .data$No == 6L)$Name,
    rep("frac_step", 3L)
  )
  expect_true(all(is.na(dplyr::filter(expanded, .data$No == 9L)$Name)))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_in_set(expanded, "In_Saco", c(0L, 1L))
    pointblank::expect_col_vals_not_null(expanded, c("No", "Year", "Trade"))
  }
})

test_that("expand_trade_sources resolves year-aware reporter polities across regime transitions without dropping unknown reporters", {
  src <- tibble::tribble(
    ~Name,     ~Reporter,     ~Trade, ~Info_Format, ~Timeline_Start, ~Timeline_End, ~Timeline_Freq, ~`Imp/Exp`, ~SACO_link,
    "fr_src",  "France",      "t1",   "year",       1917L,           1920L,         1L,             "Imp",      NA_character_,
    "de_src",  "Germany",     "t2",   "year",       1918L,           1920L,         1L,             "Exp",      NA_character_,
    "cn_src",  "China",       "t3",   "year",       1945L,           1950L,         5L,             "Imp",      NA_character_,
    "unk_src", "Atlantis",    "t4",   "year",       1900L,           1901L,         1L,             "Imp",      NA_character_,
    "na_rep",  NA_character_, "t5",   "year",       1900L,           1900L,         1L,             "Imp",      NA_character_
  )

  out1 <- whep::expand_trade_sources(src) |> dplyr::ungroup()
  out2 <- whep::expand_trade_sources(src) |> dplyr::ungroup()
  expect_identical(out1, out2)
  expect_identical(nrow(out1), 4L + 3L + 2L + 2L + 1L)

  expect_identical(
    dplyr::filter(out1, .data$Reporter == "France")$reporting_polity_code,
    c("FRA-1871-1919", "FRA-1871-1919", "FRA-1919-2025", "FRA-1919-2025")
  )
  expect_identical(
    dplyr::filter(out1, .data$Reporter == "Germany")$reporting_polity_code,
    c("DEU-1871-1919", "DEU-1919-1920", "DEU-1920-1938")
  )
  expect_identical(
    dplyr::filter(out1, .data$Reporter == "China")$reporting_polity_code,
    c("CHN-1945-1947", "CHN-1950-2025")
  )
  # Unrecognized and NA reporters are kept with NA_character_ polity.
  expect_identical(
    dplyr::filter(
      out1,
      .data$Name %in% c("unk_src_1900", "unk_src_1901")
    )$reporting_polity_code,
    c(NA_character_, NA_character_)
  )
  expect_identical(
    dplyr::filter(out1, .data$Name == "na_rep_1900")$reporting_polity_code,
    NA_character_
  )

  # Caller data.table is never mutated.
  dt_in <- data.table::as.data.table(src)
  snap <- serialize(dt_in, NULL)
  out_dt <- whep::expand_trade_sources(dt_in) |> dplyr::ungroup()
  expect_identical(serialize(dt_in, NULL), snap)
  expect_identical(out_dt, out1)
})

test_that("R/sources.R timeline, zero-row type, safe-year, and reporter helpers handle edge cases and aborts", {
  # 0-row Year type preservation in .expand_trade_years() (integer vs numeric)
  # and pre-existing No/Year column handling.
  z_int <- tibble::tibble(
    No = integer(),
    Year = integer(),
    Timeline_Start = integer(),
    Timeline_End = integer(),
    Timeline_Freq = integer()
  )
  out_zi <- whep:::.expand_trade_years(z_int)
  expect_identical(nrow(out_zi), 0L)
  expect_type(out_zi$Year, "integer")
  expect_type(out_zi$No, "integer")

  z_dbl <- tibble::tibble(
    Timeline_Start = integer(),
    Timeline_End = integer(),
    Timeline_Freq = numeric()
  )
  out_zd <- whep:::.expand_trade_years(z_dbl)
  expect_identical(nrow(out_zd), 0L)
  expect_type(out_zd$Year, "double")

  # Uncovered invalid-timeline abort branches.
  base <- tibble::tibble(
    Name = "src_a",
    Trade = "t1",
    Info_Format = "year",
    Timeline_Start = 1900,
    Timeline_End = 1902,
    Timeline_Freq = 1,
    `Imp/Exp` = "Imp",
    SACO_link = NA_character_
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_Start = "1900")),
    class = "whep_sources_invalid_timeline",
    regexp = "must be numeric"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_Freq = -1)),
    class = "whep_sources_invalid_timeline",
    regexp = "positive.*src_a"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_Start = -Inf)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_End = -Inf)),
    class = "whep_sources_invalid_timeline"
  )
  # In R, is.na(NaN) is TRUE: expand_trade_sources() filters NaN timelines out
  # before expansion, whereas .expand_trade_years() aborts on NaN directly.
  expect_identical(
    nrow(whep::expand_trade_sources(dplyr::mutate(base, Timeline_Freq = NaN))),
    0L
  )
  expect_error(
    whep:::.expand_trade_years(dplyr::mutate(base, Timeline_Freq = NaN)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep:::.expand_trade_years(dplyr::mutate(base, Timeline_Start = NaN)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep:::.expand_trade_years(dplyr::mutate(base, Timeline_End = NaN)),
    class = "whep_sources_invalid_timeline"
  )

  # .expand_trade_years() without Name column reports numeric row index, and
  # aborts cleanly when a timeline column is missing.
  no_name_bad <- tibble::tibble(
    Timeline_Start = c(1900, 1905),
    Timeline_End = c(1902, 1901),
    Timeline_Freq = c(1, 1)
  )
  expect_error(
    whep:::.expand_trade_years(no_name_bad),
    class = "whep_sources_invalid_timeline",
    regexp = "2"
  )
  expect_error(
    whep:::.expand_trade_years(dplyr::select(no_name_bad, -"Timeline_End")),
    regexp = "Timeline_End"
  )

  # .add_reporter_polity() non-data-frame abort and missing Year fallback.
  expect_error(
    whep:::.add_reporter_polity(list(Reporter = "France", Year = 1900L)),
    class = "whep_sources_input_error"
  )
  no_yr <- whep:::.add_reporter_polity(tibble::tibble(Reporter = "France"))
  expect_identical(no_yr$reporting_polity_code, NA_character_)

  # .safe_year_int() handles integer passthrough, non-finite, out-of-range, and text.
  expect_identical(
    whep:::.safe_year_int(c(1900L, NA_integer_)),
    c(1900L, NA_integer_)
  )
  expect_identical(
    expect_no_warning(whep:::.safe_year_int(
      c(1900, NA_real_, NaN, Inf, -Inf, 1e12, -1e12)
    )),
    c(
      1900L,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_
    )
  )
  expect_identical(
    expect_no_warning(whep:::.safe_year_int(c("1900", "abc", NA_character_))),
    c(1900L, NA_integer_, NA_integer_)
  )
})

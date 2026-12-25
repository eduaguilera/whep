# Offline unit and edge-case tests for `.cbs_fill_destinies()` and helpers
# in `R/cbs_balance.R`.

.make_destiny_row <- function(
  year,
  area,
  area_code,
  item_cbs,
  item_cbs_code,
  element,
  value,
  source = "FAOSTAT_FBS_New"
) {
  tibble::tibble(
    year = as.integer(year),
    area = as.character(area),
    area_code = as.integer(area_code),
    item_cbs = as.character(item_cbs),
    item_cbs_code = as.numeric(item_cbs_code),
    element = as.character(element),
    value = as.numeric(value),
    source = as.character(source)
  )
}

test_that(".cbs_fill_destinies interpolates multi-year gaps and extrapolates", {
  # Anchors at 2001 (80/20 food/feed) and 2005 (40/60 food/feed).
  # Gaps at 2000 (carry backward), 2002-2004 (linear interp), 2006 (forward).
  years <- 2000:2006
  supply <- .make_destiny_row(
    year = years,
    area = "Testland",
    area_code = 10L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "domestic_supply",
    value = rep(100, length(years))
  )
  food <- .make_destiny_row(
    year = years,
    area = "Testland",
    area_code = 10L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "food",
    value = c(0, 80, 0, 0, 0, 40, 0)
  )
  feed <- .make_destiny_row(
    year = years,
    area = "Testland",
    area_code = 10L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "feed",
    value = c(0, 20, 0, 0, 0, 60, 0)
  )

  cbs_in <- dplyr::bind_rows(supply, food, feed)
  cbs_copy <- data.table::copy(cbs_in)
  res <- whep:::.cbs_fill_destinies(cbs_in)

  # Caller input must not be mutated
  expect_identical(cbs_in, cbs_copy)
  expect_identical(
    names(res),
    c(
      "year",
      "area",
      "area_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "source",
      "value"
    )
  )

  food_out <- res |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element == "food") |>
    dplyr::arrange(.data$year) |>
    dplyr::pull(.data$value)
  feed_out <- res |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element == "feed") |>
    dplyr::arrange(.data$year) |>
    dplyr::pull(.data$value)

  expect_equal(food_out, c(80, 80, 70, 60, 50, 40, 40), tolerance = 1e-12)
  expect_equal(feed_out, c(20, 20, 30, 40, 50, 60, 60), tolerance = 1e-12)
  # Conservation invariant: sum(destinies) == domestic_supply every year
  expect_equal(food_out + feed_out, rep(100, length(years)), tolerance = 1e-12)
})

test_that(".cbs_fill_destinies falls back to global share on all-NA series", {
  # Area 1 has zero destinies in all years (all-NA shares); Area 2 reports
  # 75% food / 25% feed. Area 1 must inherit the world 75/25 split.
  cbs_in <- tibble::tribble(
    ~year, ~area,    ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    2010L, "NoData", 1L,         "Wheat and products",   2511,           "domestic_supply", 200,    "FBS",
    2010L, "NoData", 1L,         "Wheat and products",   2511,           "food",            0,      "FBS",
    2010L, "NoData", 1L,         "Wheat and products",   2511,           "feed",            0,      "FBS",
    2011L, "NoData", 1L,         "Wheat and products",   2511,           "domestic_supply", 400,    "FBS",
    2011L, "NoData", 1L,         "Wheat and products",   2511,           "food",            0,      "FBS",
    2011L, "NoData", 1L,         "Wheat and products",   2511,           "feed",            0,      "FBS",
    2010L, "World",  2L,         "Wheat and products",   2511,           "domestic_supply", 100,    "FBS",
    2010L, "World",  2L,         "Wheat and products",   2511,           "food",            75,     "FBS",
    2010L, "World",  2L,         "Wheat and products",   2511,           "feed",            25,     "FBS",
    2011L, "World",  2L,         "Wheat and products",   2511,           "domestic_supply", 100,    "FBS",
    2011L, "World",  2L,         "Wheat and products",   2511,           "food",            75,     "FBS",
    2011L, "World",  2L,         "Wheat and products",   2511,           "feed",            25,     "FBS"
  )

  res <- whep:::.cbs_fill_destinies(cbs_in) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$area_code == 1L, .data$element != "domestic_supply") |>
    dplyr::arrange(.data$year, .data$element)

  expect_equal(res$element, c("feed", "food", "feed", "food"))
  expect_equal(res$value, c(50, 150, 100, 300), tolerance = 1e-12)
})

test_that(".cbs_fill_destinies handles single-year series and zero supply", {
  cbs_in <- tibble::tribble(
    ~year, ~area,      ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    2015L, "SingleYr", 1L,         "Wheat and products",   2511,           "domestic_supply", 100,    "FBS",
    2015L, "SingleYr", 1L,         "Wheat and products",   2511,           "food",            60,     "FBS",
    2015L, "SingleYr", 1L,         "Wheat and products",   2511,           "feed",            40,     "FBS",
    2015L, "ZeroSup",  2L,         "Wheat and products",   2511,           "domestic_supply", 0,      "FBS",
    2015L, "ZeroSup",  2L,         "Wheat and products",   2511,           "production",      50,     "FBS",
    2015L, "ZeroSup",  2L,         "Wheat and products",   2511,           "food",            30,     "FBS",
    2015L, "ZeroSup",  2L,         "Wheat and products",   2511,           "feed",            20,     "FBS"
  )

  res <- whep:::.cbs_fill_destinies(cbs_in) |> tibble::as_tibble()

  single <- res |>
    dplyr::filter(.data$area_code == 1L, .data$element != "domestic_supply") |>
    dplyr::arrange(.data$element)
  expect_equal(single$element, c("feed", "food"))
  expect_equal(single$value, c(40, 60), tolerance = 1e-12)

  # Zero domestic_supply drops all destiny rows while keeping positive balance
  zero_sup <- res |> dplyr::filter(.data$area_code == 2L)
  expect_equal(zero_sup$element, "production")
  expect_equal(zero_sup$value, 50)
})

test_that(".cbs_fill_destinies special-cases OPR items and NA comm_group", {
  items <- whep::items_full
  opr_row <- items[
    !is.na(items$comm_group) &
      items$comm_group == "Other processing residues",
  ][1L, ]
  na_cg_row <- items[is.na(items$comm_group), ][1L, ]

  cbs_in <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs,          ~item_cbs_code,          ~element,          ~value, ~source,
    2010L, "A",   1L,         opr_row$item_cbs,   opr_row$item_cbs_code,   "domestic_supply", 100,    "FBS",
    2010L, "A",   1L,         opr_row$item_cbs,   opr_row$item_cbs_code,   "food",            80,     "FBS",
    2010L, "A",   1L,         opr_row$item_cbs,   opr_row$item_cbs_code,   "feed",            20,     "FBS",
    2010L, "A",   1L,         na_cg_row$item_cbs, na_cg_row$item_cbs_code, "domestic_supply", 100,    "FBS",
    2010L, "A",   1L,         na_cg_row$item_cbs, na_cg_row$item_cbs_code, "food",            60,     "FBS",
    2010L, "A",   1L,         na_cg_row$item_cbs, na_cg_row$item_cbs_code, "feed",            40,     "FBS"
  )

  res <- whep:::.cbs_fill_destinies(cbs_in) |> tibble::as_tibble()

  # OPR item assigns 100% of domestic supply to feed
  opr_dest <- res |>
    dplyr::filter(
      .data$item_cbs == opr_row$item_cbs,
      .data$element != "domestic_supply"
    )
  expect_equal(opr_dest$element, "feed")
  expect_equal(opr_dest$value, 100, tolerance = 1e-12)

  # NA comm_group item has NA dest_share, falling back to global share (60/40)
  na_dest <- res |>
    dplyr::filter(
      .data$item_cbs == na_cg_row$item_cbs,
      .data$element != "domestic_supply"
    ) |>
    dplyr::arrange(.data$element)
  expect_equal(na_dest$element, c("feed", "food"))
  expect_equal(na_dest$value, c(40, 60), tolerance = 1e-12)
})

test_that(".cbs_fill_destinies deduplicates multi-source destiny keys", {
  # Two sources report the same (year, area_code, item, element) key.
  # Shares are averaged, values summed for global shares, and first source kept.
  cbs_in <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    2010L, "A",   1L,         "Wheat and products",   2511,           "domestic_supply", 100,    "FAOSTAT_FBS_New",
    2010L, "A",   1L,         "Wheat and products",   2511,           "food",            60,     "FAOSTAT_FBS_New",
    2010L, "A",   1L,         "Wheat and products",   2511,           "food",            20,     "FAOSTAT_CBS",
    2010L, "A",   1L,         "Wheat and products",   2511,           "feed",            20,     "FAOSTAT_FBS_New"
  )

  res <- whep:::.cbs_fill_destinies(cbs_in) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element == "food")

  # sum_dests = 60 + 20 + 20 = 100; food shares = 0.6 and 0.2 -> mean = 0.4
  expect_equal(nrow(res), 1L)
  expect_equal(res$value, 40, tolerance = 1e-12)
  expect_equal(res$source, "FAOSTAT_FBS_New")
})

test_that(".cbs_fill_destinies resolves multi-label area_codes deterministically", {
  cbs_in <- tibble::tribble(
    ~year, ~area,                 ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    1960L, "Algeria (1919-1962)", 4L,         "Wheat and products",   2511,           "domestic_supply", 100,    "FAOSTAT_CBS",
    1960L, "Algeria (1919-1962)", 4L,         "Wheat and products",   2511,           "food",            100,    "FAOSTAT_CBS",
    2010L, "Algeria",             4L,         "Wheat and products",   2511,           "domestic_supply", 200,    "FAOSTAT_FBS_New",
    2010L, "Algeria",             4L,         "Wheat and products",   2511,           "food",            200,    "FAOSTAT_FBS_New"
  )

  res <- whep:::.cbs_fill_destinies(cbs_in) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element == "food")

  # FAOSTAT_FBS_New outranks FAOSTAT_CBS in .cbs_area_label_source_order()
  expect_equal(unique(res$area), "Algeria")
  expect_equal(sort(res$value), c(100, 200))
})

test_that(".cbs_fill_destinies handles empty input and anchor-only years", {
  empty_in <- .make_destiny_row(
    integer(0),
    character(0),
    integer(0),
    character(0),
    numeric(0),
    character(0),
    numeric(0),
    character(0)
  )
  empty_res <- whep:::.cbs_fill_destinies(empty_in)
  expect_equal(nrow(empty_res), 0L)
  expect_identical(
    names(empty_res),
    c(
      "year",
      "area",
      "area_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "source",
      "value"
    )
  )

  # Anchor in 1995 (no domestic_supply in 1995) carried to 2000 (has supply
  # but no destiny row).
  sparse_in <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    1995L, "A",   1L,         "Wheat and products",   2511,           "food",            30,     "FBS",
    1995L, "A",   1L,         "Wheat and products",   2511,           "feed",            70,     "FBS",
    2000L, "A",   1L,         "Wheat and products",   2511,           "domestic_supply", 500,    "FBS"
  )
  sparse_res <- whep:::.cbs_fill_destinies(sparse_in) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$year == 2000L, .data$element != "domestic_supply") |>
    dplyr::arrange(.data$element)
  expect_equal(sparse_res$element, c("feed", "food"))
  expect_equal(sparse_res$value, c(350, 150), tolerance = 1e-12)
})

test_that(".cbs_fill_destinies handles NA item_cbs_code and mixed fallback", {
  # Ethanol has NA item_cbs_code in whep::items_full
  eth_in <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    2010L, "A",   1L,         "Ethanol", NA_real_,       "domestic_supply", 100,    "FBS",
    2010L, "A",   1L,         "Ethanol", NA_real_,       "other_uses",      100,    "FBS",
    2011L, "A",   1L,         "Ethanol", NA_real_,       "domestic_supply", 250,    "FBS",
    2011L, "A",   1L,         "Ethanol", NA_real_,       "other_uses",      0,      "FBS"
  )
  eth_res <- whep:::.cbs_fill_destinies(eth_in) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$year == 2011L, .data$element == "other_uses")
  expect_equal(eth_res$value, 250, tolerance = 1e-12)

  # Direct call to .assemble_cbs_destinies() with mixed elem_cat exercises
  # fallback branch without error.
  bal_mix <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source, ~elem_cat, ~dest_share,
    2010L, "A",   1L,         "Wheat and products",   2511,           "domestic_supply", 100,    "FBS",   "balance", NA_real_,
    2010L, "A",   1L,         "Wheat and products",   2511,           "food",            50,     "FBS",   "destiny", 0.5
  )
  dest_mix <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~elem_cat, ~dest_share,
    2010L, "A",   1L,         "Wheat and products",   2511,           "feed",   50,     "FBS",   "destiny", 0.5
  )
  mix_res <- whep:::.assemble_cbs_destinies(bal_mix, dest_mix) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element != "domestic_supply") |>
    dplyr::arrange(.data$element)
  expect_equal(mix_res$element, c("feed", "food"))
  expect_equal(mix_res$value, c(50, 50), tolerance = 1e-12)
})

test_that(".cbs_fill_destinies runs natively on polity_code with zero diff vs area_code", {
  years <- 2000:2006
  area_in <- dplyr::bind_rows(
    .make_destiny_row(
      year = years,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511,
      element = "domestic_supply",
      value = rep(100, length(years))
    ),
    .make_destiny_row(
      year = years,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511,
      element = "food",
      value = c(0, 80, 0, 0, 0, 40, 0)
    ),
    .make_destiny_row(
      year = years,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511,
      element = "feed",
      value = c(0, 20, 0, 0, 0, 60, 0)
    ),
    # Second polity with all-zero destinies exercising global-share fallback
    .make_destiny_row(
      year = c(2001L, 2005L),
      area = "France",
      area_code = 68L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511,
      element = "domestic_supply",
      value = c(200, 300)
    ),
    .make_destiny_row(
      year = c(2001L, 2005L),
      area = "France",
      area_code = 68L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511,
      element = "food",
      value = c(0, 0)
    ),
    .make_destiny_row(
      year = c(2001L, 2005L),
      area = "France",
      area_code = 68L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511,
      element = "feed",
      value = c(0, 0)
    ),
    # Anchor-only year (1995) carried to partial-skeleton supply year (2000)
    .make_destiny_row(
      year = 1995L,
      area = "Germany",
      area_code = 79L,
      item_cbs = "Barley and products",
      item_cbs_code = 2513,
      element = "food",
      value = 30
    ),
    .make_destiny_row(
      year = 1995L,
      area = "Germany",
      area_code = 79L,
      item_cbs = "Barley and products",
      item_cbs_code = 2513,
      element = "feed",
      value = 70
    ),
    .make_destiny_row(
      year = 2000L,
      area = "Germany",
      area_code = 79L,
      item_cbs = "Barley and products",
      item_cbs_code = 2513,
      element = "domestic_supply",
      value = 500
    )
  )

  pol_map <- c(
    "203" = "ESP-1800-2025",
    "68" = "FRA-1919-2025",
    "79" = "DEU-1990-2025"
  )
  pol_in <- area_in |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area", -"area_code")
  pol_copy <- data.table::copy(pol_in)

  res_area <- whep:::.cbs_fill_destinies(area_in) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "source",
      "value"
    ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )

  res_pol <- whep:::.cbs_fill_destinies(pol_in) |>
    tibble::as_tibble() |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )

  expect_identical(pol_in, pol_copy)
  expect_false("area_code" %in% names(res_pol))
  expect_false("area" %in% names(res_pol))
  expect_identical(
    names(res_pol),
    c(
      "year",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "source",
      "value"
    )
  )
  expect_equal(nrow(res_pol), nrow(res_area))
  expect_equal(max(abs(res_pol$value - res_area$value)), 0)
  expect_identical(res_pol, res_area)

  # Supply-use conservation invariant: sum(destinies) == domestic_supply
  sums <- res_pol |>
    dplyr::summarise(
      ds = sum(.data$value[.data$element == "domestic_supply"]),
      dest = sum(.data$value[.data$element != "domestic_supply"]),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  expect_equal(sums$dest, sums$ds, tolerance = 1e-12)

  # Empty polity-only input keeps clean polity schema
  empty_pol <- whep:::.cbs_fill_destinies(pol_in[0L, ])
  expect_equal(nrow(empty_pol), 0L)
  expect_identical(names(empty_pol), names(res_pol))
})

test_that(".cbs_fill_destinies resolves multi-label polity_code deterministically", {
  pol_in <- tibble::tribble(
    ~year, ~area,        ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,          ~value, ~source,
    2000L, "Spain old",  "ESP-1800-2025", "Wheat and products", 2511,           "domestic_supply", 100,    "FAOSTAT_CBS",
    2000L, "Spain old",  "ESP-1800-2025", "Wheat and products", 2511,           "food",            100,    "FAOSTAT_CBS",
    2010L, "Spain",      "ESP-1800-2025", "Wheat and products", 2511,           "domestic_supply", 200,    "FAOSTAT_FBS_New",
    2010L, "Spain",      "ESP-1800-2025", "Wheat and products", 2511,           "food",            200,    "FAOSTAT_FBS_New"
  )
  res <- whep:::.cbs_fill_destinies(pol_in) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element == "food")

  expect_false("area_code" %in% names(res))
  expect_equal(unique(res$area), "Spain")
  expect_equal(sort(res$value), c(100, 200))
})

test_that(".cbs_final_balance runs natively on polity_code and conserves supply-use", {
  base_area <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,         ~item_cbs_code, ~element,          ~value, ~source,
    2017L, "Spain", 203L,       "Palmkernel Cake", 2595L,          "import",          1000,   "FAOSTAT_FBS_New",
    2017L, "Spain", 203L,       "Palmkernel Cake", 2595L,          "domestic_supply", 1000,   "FAOSTAT_FBS_New",
    2017L, "Spain", 203L,       "Palmkernel Cake", 2595L,          "feed",            1000,   "FAOSTAT_FBS_New",
    2017L, "Spain", 203L,       "Palmkernel Cake", 2595L,          "food",            5,      "FAOSTAT_FBS_New"
  )
  base_pol <- base_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area", -"area_code")

  out_area <- whep:::.cbs_final_balance(base_area, years = 2017L) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$element)
  out_pol <- whep:::.cbs_final_balance(base_pol, years = 2017L) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$element)

  expect_false("area_code" %in% names(out_pol))
  expect_true("polity_code" %in% names(out_pol))
  expect_equal(out_pol$element, out_area$element)
  expect_equal(out_pol$value, out_area$value)
  expect_equal(out_pol$source, out_area$source)

  wide_pol <- out_pol |>
    whep:::.pivot_cbs_wide() |>
    whep::ensure_columns(
      tibble::tibble(
        production = double(),
        import = double(),
        export = double(),
        food = double(),
        feed = double(),
        seed = double(),
        other_uses = double(),
        processing = double(),
        processing_primary = double()
      ),
      defaults = list(
        production = 0,
        import = 0,
        export = 0,
        food = 0,
        feed = 0,
        seed = 0,
        other_uses = 0,
        processing = 0,
        processing_primary = 0
      )
    )
  expect_true(all(whep::check_supply_use_balance(wide_pol)$balanced))
})

test_that(".format_cbs_output runs natively on polity_code with exact legacy parity", {
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2015L, 203L,       2511L,          "production", 100,    "FAOSTAT_prod",    "A",
    2015L, 203L,       2511L,          "production", 200,    "FAOSTAT_CBS_Old", "A",
    2015L, 203L,       2511L,          "food",       300,    "FAOSTAT_FBS_New", "I"
  )
  cbs_pol <- cbs_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  out_area <- whep:::.format_cbs_output(cbs_area) |>
    dplyr::arrange(.data$element)
  out_pol <- whep:::.format_cbs_output(cbs_pol) |>
    dplyr::arrange(.data$element)

  expect_false("area_code" %in% names(out_pol))
  expect_true(all(
    c("polity_code", "reporting_polity_code", "reporting_polity_name") %in%
      names(out_pol)
  ))
  expect_equal(out_pol$reporting_polity_code, out_area$reporting_polity_code)
  expect_equal(out_pol$value, out_area$value)
  expect_equal(out_pol$source, out_area$source)
  expect_equal(out_pol$fao_flag, out_area$fao_flag)

  # reporting_polity_code-only input promotes cleanly to polity_code
  cbs_rep <- dplyr::rename(cbs_pol, reporting_polity_code = "polity_code")
  out_rep <- whep:::.format_cbs_output(cbs_rep) |>
    dplyr::arrange(.data$element)
  expect_identical(out_rep, out_pol)
})

test_that(".cbs_final_balance repairs DS clamp, default destiny, and provenance edge cases", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,         ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    # Row 1: negative domestic_supply + negative balance -> DS clamped to 0, export recomputed
    2017L, "ESP-1800-2025", "Wheat and products", 2511,        "production",      100,    "FAOSTAT_prod",    "A",
    2017L, "ESP-1800-2025", "Wheat and products", 2511,        "import",          10,     "FAOSTAT_FBS_New", "E",
    2017L, "ESP-1800-2025", "Wheat and products", 2511,        "export",          20,     "FAOSTAT_FBS_New", "E",
    2017L, "ESP-1800-2025", "Wheat and products", 2511,        "domestic_supply", -30,    "FAOSTAT_FBS_New", "I",
    2017L, "ESP-1800-2025", "Wheat and products", 2511,        "food",            150,    "FAOSTAT_FBS_New", "I",
    # Row 2: default_prone oilseed cake (default_destiny = Feed) with partial food
    2017L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "import",          1000,   "FAOSTAT_FBS_New", "A",
    2017L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "domestic_supply", 1000,   "FAOSTAT_FBS_New", "A",
    2017L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "food",            25,     "FAOSTAT_FBS_New", "E",
    # Row 3: out-of-scope year must be excluded
    2010L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "import",          500,    "FAOSTAT_CBS",     "A",
    2010L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "domestic_supply", 500,    "FAOSTAT_CBS",     "A"
  )

  # Explicit src_lookup carrying legacy area_code resolves onto polity_code
  src_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~source,        ~fao_flag,
    2017L, 203L,       2511,           "production", "LUT_PROD",     "X",
    2017L, 203L,       2595,           "import",     "LUT_IMP",      "Y"
  )

  out <- whep:::.cbs_final_balance(cbs, years = 2017L, src_lookup = src_leg) |>
    tibble::as_tibble()

  expect_true(all(out$year == 2017L))
  expect_false(any(out$value == 0))

  # Row 1: DS was clamped to 0 (so dropped by value != 0); export = 100 + 10 - 0 - 0 = 110
  w_exp <- out$value[out$item_cbs_code == 2511 & out$element == "export"]
  expect_equal(w_exp, 110)
  expect_equal(
    out$source[out$item_cbs_code == 2511 & out$element == "production"],
    "LUT_PROD"
  )
  expect_equal(
    out$fao_flag[out$item_cbs_code == 2511 & out$element == "production"],
    "X"
  )
  expect_true(is.na(out$source[
    out$item_cbs_code == 2595 & out$element == "feed"
  ]))

  # Row 2: Palmkernel Cake balances with feed = 975, food = 25
  pk <- out |>
    dplyr::filter(.data$item_cbs_code == 2595) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "value"
    ) |>
    whep:::.pivot_cbs_wide() |>
    whep::ensure_columns(
      tibble::tibble(
        production = double(),
        import = double(),
        export = double(),
        food = double(),
        feed = double(),
        seed = double(),
        other_uses = double(),
        processing = double(),
        processing_primary = double()
      ),
      defaults = list(
        production = 0,
        import = 0,
        export = 0,
        food = 0,
        feed = 0,
        seed = 0,
        other_uses = 0,
        processing = 0,
        processing_primary = 0
      )
    )
  expect_equal(pk$feed, 975)
  expect_equal(pk$food, 25)
  expect_true(all(whep::check_supply_use_balance(pk)$balanced))

  # Empty year scope returns 0 rows with full provenance columns
  out_empty <- whep:::.cbs_final_balance(cbs, years = 1999L)
  expect_equal(nrow(out_empty), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "element",
      "value",
      "source",
      "fao_flag"
    ) %in%
      names(out_empty)
  ))

  # Empty src_lookup attaches NA provenance cleanly
  out_nosrc <- whep:::.cbs_final_balance(
    cbs,
    years = 2017L,
    src_lookup = src_leg[0L, ]
  )
  expect_true(all(is.na(out_nosrc$source)))
  expect_true(all(is.na(out_nosrc$fao_flag)))

  # src_lookup with NA key exercises merge fallback cleanly
  src_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~source,
    2017L, "ESP-1800-2025", 2595,           "import",     "FROM_FALLBACK",
    2017L, NA_character_,   2595,           "import",     "NA_ROW"
  )
  out_fb <- whep:::.cbs_final_balance(cbs, years = 2017L, src_lookup = src_na)
  expect_equal(
    out_fb$source[out_fb$item_cbs_code == 2595 & out_fb$element == "import"],
    "FROM_FALLBACK"
  )
})

# One polity grazes cattle (dairy) and sheep, producing milk, bovine
# meat and mutton. Cattle eat 75% of the grass, sheep 25%.
.grazing_inputs <- function() {
  list(
    grass_land = tibble::tibble(
      year = 2010L,
      polity_code = "ARM-1991-2025",
      value = 100
    ),
    grazer_intake = tibble::tibble(
      year = 2010L,
      polity_code = "ARM-1991-2025",
      live_anim_code = c(960L, 976L),
      value = c(75, 25)
    ),
    livestock_production = tibble::tibble(
      year = 2010L,
      polity_code = "ARM-1991-2025",
      live_anim_code = c(960L, 960L, 976L, 976L),
      item_cbs_code = c(2848L, 2731L, 2732L, 2748L),
      value = c(90, 10, 5, 1)
    )
  )
}

testthat::test_that("forward allocation conserves all grazing land", {
  testthat::skip_if_not_installed("pointblank")
  inp <- .grazing_inputs()
  out <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    inp$livestock_production
  )

  out |>
    pointblank::expect_col_exists(
      c("year", "polity_code", "item_cbs_code", "value", "method_allocation")
    )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(sum(out$value), 100)
  testthat::expect_true(all(out$method_allocation == "all"))
})

testthat::test_that("intake share drives the split across animals", {
  inp <- .grazing_inputs()
  out <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    inp$livestock_production
  )

  # Cattle ate 75% -> 75 ha across milk (90 t) and bovine meat (10 t):
  # milk 67.5, bovine meat 7.5. Sheep ate 25% -> 25 ha across mutton (5 t)
  # and hides (1 t): mutton 20.83, hides 4.17.
  by_item <- out |> dplyr::arrange(item_cbs_code)
  testthat::expect_equal(
    by_item$value,
    c(7.5, 20.833333, 4.166667, 67.5),
    tolerance = 1e-5
  )
})

testthat::test_that("meat_milk keeps all land on meat and dairy items", {
  inp <- .grazing_inputs()
  out <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    inp$livestock_production,
    products = "meat_milk"
  )

  # Hides (2748) are excluded; sheep's 25 ha now all lands on mutton.
  testthat::expect_false(2748L %in% out$item_cbs_code)
  testthat::expect_equal(sum(out$value), 100)
  mutton <- out |> dplyr::filter(item_cbs_code == 2732L)
  testthat::expect_equal(mutton$value, 25)
})

testthat::test_that("animals that did not graze receive no land", {
  inp <- .grazing_inputs()
  # Add a granivore (broilers, 1053) producing poultry meat but absent
  # from grass intake: it must not receive grazing land.
  prod <- dplyr::bind_rows(
    inp$livestock_production,
    tibble::tibble(
      year = 2010L,
      polity_code = "ARM-1991-2025",
      live_anim_code = 1053L,
      item_cbs_code = 2734L,
      value = 500
    )
  )
  out <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    prod
  )

  testthat::expect_false(2734L %in% out$item_cbs_code)
  testthat::expect_equal(sum(out$value), 100)
})

testthat::test_that("intake without eligible output is surfaced not dropped", {
  grass_land <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    value = 100
  )
  # Cattle graze 75% of the land and produce milk; sheep graze the other
  # 25% but produce no eligible output at all. The second-stage join must
  # not silently drop the sheep's grazing land.
  grazer_intake <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    live_anim_code = c(960L, 976L),
    value = c(75, 25)
  )
  production <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    live_anim_code = 960L,
    item_cbs_code = 2848L,
    value = 90
  )
  testthat::expect_warning(
    out <- whep::allocate_grazing_to_products(
      grass_land,
      grazer_intake,
      production
    ),
    "25% of grazing land"
  )
  # The 25 ha is surfaced by the warning, never attributed to cattle milk
  # and never left as an NA output item.
  testthat::expect_false(anyNA(out$item_cbs_code))
  testthat::expect_equal(sum(out$value), 75)
})

testthat::test_that("full output coverage stays silent", {
  inp <- .grazing_inputs()
  testthat::expect_no_warning(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      inp$grazer_intake,
      inp$livestock_production
    )
  )
})

testthat::test_that("forward footprint routes grazing land to meat consumers", {
  testthat::skip_if_not_installed("pointblank")
  grass_land <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    value = 200
  )
  grazer_intake <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    value = 100
  )
  production <- tibble::tibble(
    year = 2010L,
    polity_code = c("AUS-1901-2025", "CHN-1950-2025"),
    live_anim_code = c(961L, 961L),
    item_cbs_code = c(2731L, 2731L),
    value = c(100, 0)
  )
  # AUS exports 40% of its bovine meat to CHN.
  trade <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    partner_polity_code = "CHN-1950-2025",
    item_cbs_code = 2731L,
    value = 40
  )

  fp <- whep::build_grazing_feed_footprint(
    year = 2010L,
    data = list(
      grass_land = grass_land,
      grazer_intake = grazer_intake,
      livestock_production = production,
      trade = trade
    )
  )

  fp |>
    pointblank::expect_col_exists(
      c("polity_code", "item_cbs_code", "value", "method")
    )
  by_pol <- fp |> dplyr::arrange(polity_code)
  # 60% of 200 ha stays with producer AUS, 40% follows the meat to CHN.
  testthat::expect_equal(by_pol$value, c(120, 80))
  testthat::expect_equal(sum(fp$value), 200)
  testthat::expect_true(all(fp$method == "grazing_feed_allocation"))
})

testthat::test_that("missing columns are reported", {
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      tibble::tibble(polity_code = "ARM-1991-2025", value = 1),
      tibble::tibble(
        year = 1L,
        polity_code = "ARM-1991-2025",
        live_anim_code = 1L,
        value = 1
      ),
      tibble::tibble(
        year = 1L,
        polity_code = "ARM-1991-2025",
        live_anim_code = 1L,
        item_cbs_code = 1L,
        value = 1
      )
    ),
    "grass_land"
  )
})

testthat::test_that("grazing land with no grazer intake is surfaced", {
  grass_land <- tibble::tibble(
    year = 2010L,
    polity_code = c("AUS-1901-2025", "ISL-1944-2025"),
    value = c(100, 50)
  )
  # ISL has grassland but no grazer intake -> 1/3 unattributable.
  grazer_intake <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    value = 80
  )
  testthat::expect_warning(
    whep:::.warn_unattributed_land(grass_land, grazer_intake),
    "33.3% of grazing land"
  )
  # Full coverage must stay silent.
  testthat::expect_no_warning(
    whep:::.warn_unattributed_land(
      dplyr::filter(grass_land, polity_code == "AUS-1901-2025"),
      grazer_intake
    )
  )
})

testthat::test_that("example output is a tidy tibble", {
  testthat::skip_if_not_installed("pointblank")
  ex <- whep::build_grazing_feed_footprint(example = TRUE)
  ex |>
    pointblank::expect_col_exists(
      c("polity_code", "item_cbs_code", "value", "method")
    )
  testthat::expect_true(all(ex$method == "grazing_feed_allocation"))
  testthat::expect_true(all(ex$value > 0))
})

# ---- whep#1034: a moved feed-type or unit label ------------------------------

.grazing_raw_intake <- function(grass = "grass") {
  tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    feed_type = c(grass, "residues", "crops"),
    intake_dry_matter = c(60, 40, 25)
  )
}

.grazing_raw_production <- function(unit = "tonnes") {
  tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    item_cbs_code = 2731L,
    unit = c(unit, "heads"),
    value = c(100, 50)
  )
}

# Grass land and trade are supplied; intake and production go through the
# package's own raw-input builders, reading the mocked tables.
.grazing_footprint_from <- function(intake, production) {
  testthat::with_mocked_bindings(
    whep::build_grazing_feed_footprint(
      year = 2010L,
      data = list(
        grass_land = tibble::tibble(
          year = 2010L,
          polity_code = "AUS-1901-2025",
          value = 200
        ),
        trade = tibble::tibble(
          polity_code = "AUS-1901-2025",
          partner_polity_code = "CHN-1950-2025",
          item_cbs_code = 2731L,
          value = 40
        )
      )
    ),
    get_feed_intake = function(...) intake,
    get_primary_production = function(...) production
  )
}

testthat::test_that("the raw-input builders price a keyed input", {
  fp <- .grazing_footprint_from(
    .grazing_raw_intake(),
    .grazing_raw_production()
  )
  testthat::expect_equal(sum(fp$value), 200)
})

testthat::test_that("a moved grass label cannot ship as a grazing footprint", {
  intake <- .grazing_raw_intake(grass = "Grass")
  unguarded <- testthat::with_mocked_bindings(
    .grazing_footprint_from(intake, .grazing_raw_production()),
    check_labels_supplied = function(data, ...) invisible(data)
  )
  # Unguarded, the residues alone carry the whole 200 ha: the land is conserved
  # and the footprint looks complete while grass never entered it.
  expect_supplied_guard(
    identity = isTRUE(all.equal(sum(unguarded$value), 200)) &&
      all(unguarded$method == "grazing_feed_allocation"),
    guard = .grazing_footprint_from(intake, .grazing_raw_production()),
    class = "whep_absent_label"
  )
})

testthat::test_that("a moved output unit cannot ship as an empty footprint", {
  production <- .grazing_raw_production(unit = "t")
  unguarded <- testthat::with_mocked_bindings(
    suppressWarnings(
      .grazing_footprint_from(.grazing_raw_intake(), production)
    ),
    check_labels_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = sum(unguarded$value) == 0 && all(unguarded$value >= 0),
    guard = .grazing_footprint_from(.grazing_raw_intake(), production),
    class = "whep_absent_label"
  )
})

testthat::test_that("polity-native grazing allocation and footprint conserve grazing land", {
  grass_land <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    value = 200
  )
  grazer_intake <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    live_anim_code = c(960L, 976L),
    value = c(75, 25)
  )
  livestock_prod <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    live_anim_code = c(960L, 976L),
    item_cbs_code = c(2731L, 2732L),
    value = c(100, 50)
  )
  trade <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    partner_polity_code = "SDN-2011-2025",
    item_cbs_code = 2731L,
    value = 40
  )

  alloc <- whep::allocate_grazing_to_products(
    grass_land,
    grazer_intake,
    livestock_prod
  )
  testthat::expect_false("area_code" %in% names(alloc))
  testthat::expect_equal(sum(alloc$value), 200, tolerance = 1e-6)

  fp <- whep::build_grazing_feed_footprint(
    year = 2015L,
    data = list(
      grass_land = grass_land,
      grazer_intake = grazer_intake,
      livestock_production = livestock_prod,
      trade = trade
    )
  )
  testthat::expect_false("area_code" %in% names(fp))
  testthat::expect_true("polity_code" %in% names(fp))
  testthat::expect_equal(sum(fp$value), 200, tolerance = 1e-6)
  testthat::expect_equal(
    fp$value[fp$polity_code == "SDN-2011-2025"],
    60,
    tolerance = 1e-6
  )
})

testthat::test_that("grazing raw builders run purely on polity_code with parity", {
  # Mock all four upstream builders returning pure polity_code (zero area_code).
  mat <- matrix(
    c(0, 40, 0, 0),
    nrow = 2L,
    byrow = TRUE,
    dimnames = list(
      c("AUS-1901-2025", "CHN-1950-2025"),
      c("AUS-1901-2025", "CHN-1950-2025")
    )
  )
  btd_pol <- tibble::tibble(
    year = 2015L,
    item_cbs_code = 2731L,
    bilateral_trade = list(mat)
  )
  ext_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    impact_u = 200
  )
  intake_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    feed_type = c("grass", "residues", "crops"),
    intake_dry_matter = c(60, 40, 25)
  )
  prod_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    item_cbs_code = 2731L,
    unit = c("tonnes", "heads"),
    value = c(100, 50)
  )

  fp_pol <- testthat::with_mocked_bindings(
    whep::build_grazing_feed_footprint(year = 2015L),
    build_grassland_land_extension = function(...) ext_pol,
    get_feed_intake = function(...) intake_pol,
    get_primary_production = function(...) prod_pol,
    get_bilateral_trade = function(...) btd_pol
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_false("area_code" %in% names(fp_pol))
  testthat::expect_equal(
    fp_pol$polity_code,
    c("AUS-1901-2025", "CHN-1950-2025")
  )
  testthat::expect_equal(fp_pol$value, c(120, 80), tolerance = 1e-12)
  testthat::expect_equal(sum(fp_pol$value), 200, tolerance = 1e-12)

  # Boundary-1 resolution when year-bearing legacy area_code tables are passed
  # alongside native polity_code trade.
  fp_mixed <- whep::build_grazing_feed_footprint(
    year = 2015L,
    data = list(
      grass_land = tibble::tibble(
        year = 2015L,
        polity_code = "AUS-1901-2025",
        value = 200
      ),
      grazer_intake = tibble::tibble(
        year = 2015L,
        area_code = 10L,
        live_anim_code = 961L,
        value = 100
      ),
      livestock_production = tibble::tibble(
        year = 2015L,
        area_code = c(10L, 41L),
        live_anim_code = c(961L, 961L),
        item_cbs_code = c(2731L, 2731L),
        value = c(100, 0)
      ),
      trade = tibble::tibble(
        polity_code = "AUS-1901-2025",
        partner_polity_code = "CHN-1950-2025",
        item_cbs_code = 2731L,
        value = 40
      )
    )
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_false("area_code" %in% names(fp_mixed))
  testthat::expect_equal(fp_mixed$value, fp_pol$value, tolerance = 1e-12)
  testthat::expect_equal(fp_mixed$polity_code, fp_pol$polity_code)
})

# ---- whep#1034: unmatched or vacuous grazer intake and production ------------

testthat::test_that("unmatched or vacuous grazer_intake cannot yield a silent empty allocation", {
  inp <- .grazing_inputs()

  # Wrong year on grazer_intake (same polity_code, so even .warn_unattributed_land
  # stayed silent in build_grazing_feed_footprint).
  wrong_year <- dplyr::mutate(inp$grazer_intake, year = .data$year + 1L)
  unguarded_yr <- testthat::with_mocked_bindings(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      wrong_year,
      inp$livestock_production
    ),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded_yr) == 0L && sum(unguarded_yr$value) == 0,
    guard = whep::allocate_grazing_to_products(
      inp$grass_land,
      wrong_year,
      inp$livestock_production
    )
  )

  # All-zero intake values.
  zero_intake <- dplyr::mutate(inp$grazer_intake, value = 0)
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      zero_intake,
      inp$livestock_production
    ),
    class = "whep_absent_input"
  )

  # Empty grazer_intake stays a legitimate empty input (not a key mismatch).
  testthat::expect_no_error(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      inp$grazer_intake[0, , drop = FALSE],
      inp$livestock_production
    )
  )
})

testthat::test_that("unmatched eligible livestock_production aborts instead of dropping all grazing land", {
  inp <- .grazing_inputs()
  # Eligible production exists, but keyed on mismatched live_anim_code.
  wrong_anim <- dplyr::mutate(
    inp$livestock_production,
    live_anim_code = .data$live_anim_code + 9000L
  )
  unguarded <- testthat::with_mocked_bindings(
    suppressWarnings(
      whep::allocate_grazing_to_products(
        inp$grass_land,
        inp$grazer_intake,
        wrong_anim
      )
    ),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded) == 0L && sum(unguarded$value) == 0,
    guard = whep::allocate_grazing_to_products(
      inp$grass_land,
      inp$grazer_intake,
      wrong_anim
    )
  )

  # Empty livestock_production (no eligible outputs) stays allowed and warns.
  testthat::expect_warning(
    out_empty <- whep::allocate_grazing_to_products(
      inp$grass_land,
      inp$grazer_intake,
      inp$livestock_production[0, , drop = FALSE]
    ),
    "100% of grazing land"
  )
  testthat::expect_equal(nrow(out_empty), 0L)
})

testthat::test_that("vectorized grazing allocation harmonizes keys, splits zero-intake equally, and carries restricted provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  inp <- .grazing_inputs()

  # Double year in grass_land joins cleanly against integer year in intake/prod.
  grass_dbl <- dplyr::mutate(inp$grass_land, year = as.numeric(year)) |>
    whep::whep_carry_access(tag)
  out_r <- whep::allocate_grazing_to_products(
    grass_dbl,
    inp$grazer_intake,
    inp$livestock_production
  )
  testthat::expect_true(inherits(out_r, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_r, ".internal.selfref"))
  testthat::expect_equal(sum(out_r$value), 100, tolerance = 1e-12)

  # Restricted provenance from grazer_intake or livestock_production also carries.
  out_r2 <- whep::allocate_grazing_to_products(
    inp$grass_land,
    whep::whep_carry_access(inp$grazer_intake, tag),
    inp$livestock_production
  )
  out_r3 <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    whep::whep_carry_access(inp$livestock_production, tag)
  )
  testthat::expect_true(inherits(out_r2, "whep_restricted_tbl"))
  testthat::expect_true(inherits(out_r3, "whep_restricted_tbl"))

  # A polity with zero intake alongside a polity with positive intake gets equal
  # split across its animals (.safe_share fallback), conserving total land.
  grass_2 <- dplyr::bind_rows(
    inp$grass_land,
    tibble::tibble(year = 2010L, polity_code = "BRA-1909-2025", value = 60)
  )
  intake_2 <- dplyr::bind_rows(
    inp$grazer_intake,
    tibble::tibble(
      year = 2010L,
      polity_code = "BRA-1909-2025",
      live_anim_code = c(960L, 976L),
      value = c(0, -5)
    )
  )
  prod_2 <- dplyr::bind_rows(
    inp$livestock_production,
    tibble::tibble(
      year = 2010L,
      polity_code = "BRA-1909-2025",
      live_anim_code = c(960L, 976L),
      item_cbs_code = c(2848L, 2732L),
      value = c(10, 10)
    )
  )
  out_eq <- whep::allocate_grazing_to_products(grass_2, intake_2, prod_2)
  bra <- out_eq |>
    dplyr::filter(polity_code == "BRA-1909-2025") |>
    dplyr::arrange(item_cbs_code)
  testthat::expect_equal(bra$value, c(30, 30), tolerance = 1e-12)
  testthat::expect_equal(sum(out_eq$value), 160, tolerance = 1e-12)
})

# ---- Offline mathematical invariants & edge cases ----------------------------

testthat::test_that("allocate_grazing_to_products obeys conservation, homogeneity, additivity, and order invariance", {
  # Multi-year, multi-polity, multiple grass rows per polity, and two cattle
  # classes (960, 961) sharing outputs (2731 bovine meat, 2848 milk).
  grass <- tibble::tribble(
    ~year, ~polity_code,    ~value,
    2010L, "AUS-1901-2025", 120,
    2010L, "AUS-1901-2025", 80,
    2010L, "BRA-1909-2025", 150,
    2011L, "AUS-1901-2025", 250
  )
  intake <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~value,
    2010L, "AUS-1901-2025", 960L,            30,
    2010L, "AUS-1901-2025", 960L,            30,
    2010L, "AUS-1901-2025", 961L,            40,
    2010L, "BRA-1909-2025", 961L,            50,
    2010L, "BRA-1909-2025", 976L,            50,
    2011L, "AUS-1901-2025", 960L,            80,
    2011L, "AUS-1901-2025", 976L,            20
  )
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~value,
    2010L, "AUS-1901-2025", 960L,            2848L,          80,
    2010L, "AUS-1901-2025", 960L,            2731L,          20,
    2010L, "AUS-1901-2025", 961L,            2731L,          60,
    2010L, "AUS-1901-2025", 961L,            2748L,          40,
    2010L, "BRA-1909-2025", 961L,            2731L,          100,
    2010L, "BRA-1909-2025", 976L,            2732L,          40,
    2010L, "BRA-1909-2025", 976L,            2748L,          10,
    2011L, "AUS-1901-2025", 960L,            2848L,          100,
    2011L, "AUS-1901-2025", 976L,            2732L,          50
  )

  out_all <- whep::allocate_grazing_to_products(grass, intake, prod, "all") |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  out_mm <- whep::allocate_grazing_to_products(
    grass,
    intake,
    prod,
    "meat_milk"
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)

  # Exact per-(year, polity) land conservation under both product modes.
  grass_tot <- grass |>
    dplyr::summarise(
      expected = sum(.data$value),
      .by = c("year", "polity_code")
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  for (res in list(out_all, out_mm)) {
    testthat::expect_true(all(is.finite(res$value)))
    testthat::expect_true(all(res$value > 0))
    got_tot <- res |>
      dplyr::summarise(
        actual = sum(.data$value),
        .by = c("year", "polity_code")
      ) |>
      dplyr::arrange(.data$year, .data$polity_code)
    testthat::expect_equal(
      got_tot$actual,
      grass_tot$expected,
      tolerance = 1e-12
    )
  }

  # Hand-verified exact shares for AUS 2010 ("all"):
  # Total grass = 200; 960 eats 60/100 -> 120 ha (96 milk, 24 beef);
  # 961 eats 40/100 -> 80 ha (48 beef, 32 hides). Pooled beef = 72 ha.
  aus_10 <- out_all |>
    dplyr::filter(.data$year == 2010L, .data$polity_code == "AUS-1901-2025")
  testthat::expect_equal(
    aus_10$value,
    c(72, 32, 96),
    tolerance = 1e-12
  )

  # Under "meat_milk", hides (2748) drop and meat/milk items absorb >= "all".
  testthat::expect_false(2748L %in% out_mm$item_cbs_code)
  comp <- dplyr::left_join(
    dplyr::rename(out_mm, mm_val = "value"),
    dplyr::select(
      out_all,
      "year",
      "polity_code",
      "item_cbs_code",
      all_val = "value"
    ),
    by = c("year", "polity_code", "item_cbs_code")
  )
  testthat::expect_true(all(comp$mm_val >= comp$all_val - 1e-12))

  # Degree-1 homogeneity in grass_land, degree-0 homogeneity in intake & prod.
  k <- 3.5
  out_k <- whep::allocate_grazing_to_products(
    dplyr::mutate(grass, value = .data$value * k),
    dplyr::mutate(intake, value = .data$value * 7),
    dplyr::mutate(prod, value = .data$value * 11),
    "all"
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(out_k$value, out_all$value * k, tolerance = 1e-12)

  # Additivity / pooling: pre-aggregated grass and intake match split rows.
  grass_pool <- grass |>
    dplyr::summarise(value = sum(.data$value), .by = c("year", "polity_code"))
  intake_pool <- intake |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("year", "polity_code", "live_anim_code")
    )
  out_pool <- whep::allocate_grazing_to_products(
    grass_pool,
    intake_pool,
    prod
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(out_pool, out_all, tolerance = 1e-12)

  # Row-order permutation invariance across all three inputs.
  out_rev <- whep::allocate_grazing_to_products(
    grass[rev(seq_len(nrow(grass))), ],
    intake[rev(seq_len(nrow(intake))), ],
    prod[rev(seq_len(nrow(prod))), ]
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(out_rev, out_all, tolerance = 1e-12)
})

testthat::test_that("meat_milk warns when an animal only produces non-meat/milk co-products", {
  grass <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    value = 100
  )
  intake <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    live_anim_code = c(960L, 976L),
    value = c(60, 40)
  )
  # Sheep (976) only produce hides (2748), not meat or milk.
  prod <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    live_anim_code = c(960L, 976L),
    item_cbs_code = c(2848L, 2748L),
    value = c(50, 10)
  )

  out_all <- testthat::expect_no_warning(
    whep::allocate_grazing_to_products(grass, intake, prod, products = "all")
  )
  testthat::expect_equal(sum(out_all$value), 100, tolerance = 1e-12)

  testthat::expect_warning(
    out_mm <- whep::allocate_grazing_to_products(
      grass,
      intake,
      prod,
      products = "meat_milk"
    ),
    "40% of grazing land"
  )
  testthat::expect_equal(out_mm$item_cbs_code, 2848L)
  testthat::expect_equal(out_mm$value, 60, tolerance = 1e-12)
})

testthat::test_that("build_grazing_feed_footprint conserves land across multi-hop trade and scaling", {
  # 3-country trade network with re-export:
  # AUS produces 100 t beef on 200 ha (intensity 2 ha/t), exports 50 t to BRA.
  # BRA produces 50 t beef on 50 ha + imports 50 t from AUS -> total supply 100 t
  # carrying 50 + 100 = 150 ha (intensity 1.5 ha/t); exports 40 t to CHN.
  # Expected consumption footprints:
  # AUS: 50 t * 2.0 = 100 ha
  # BRA: 60 t * 1.5 = 90 ha
  # CHN: 40 t * 1.5 = 60 ha  (sum = 250 ha == total grazing land).
  grass <- tibble::tibble(
    year = 2010L,
    polity_code = c("AUS-1901-2025", "BRA-1909-2025"),
    value = c(200, 50)
  )
  intake <- tibble::tibble(
    year = 2010L,
    polity_code = c("AUS-1901-2025", "BRA-1909-2025"),
    live_anim_code = c(961L, 961L),
    value = c(100, 100)
  )
  prod <- tibble::tibble(
    year = 2010L,
    polity_code = c("AUS-1901-2025", "BRA-1909-2025", "CHN-1950-2025"),
    live_anim_code = c(961L, 961L, 961L),
    item_cbs_code = c(2731L, 2731L, 2731L),
    value = c(100, 50, 0)
  )
  trade <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "AUS-1901-2025", "BRA-1909-2025",      2731L,          50,
    "BRA-1909-2025", "CHN-1950-2025",      2731L,          40
  )

  fp <- whep::build_grazing_feed_footprint(
    year = 2010L,
    data = list(
      grass_land = grass,
      grazer_intake = intake,
      livestock_production = prod,
      trade = trade
    )
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_identical(
    fp$polity_code,
    c("AUS-1901-2025", "BRA-1909-2025", "CHN-1950-2025")
  )
  testthat::expect_equal(fp$value, c(100, 90, 60), tolerance = 1e-10)
  testthat::expect_equal(sum(fp$value), sum(grass$value), tolerance = 1e-10)

  # Scaling grass_land by k scales every consumer's footprint by k.
  k <- 2.5
  fp_k <- whep::build_grazing_feed_footprint(
    year = 2010L,
    data = list(
      grass_land = dplyr::mutate(grass, value = .data$value * k),
      grazer_intake = intake,
      livestock_production = prod,
      trade = trade
    )
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(fp_k$value, fp$value * k, tolerance = 1e-10)

  # Zero trade keeps 100% of allocated grazing land at producers.
  empty_trade <- trade[0L, , drop = FALSE]
  fp_no_trade <- whep::build_grazing_feed_footprint(
    year = 2010L,
    data = list(
      grass_land = grass,
      grazer_intake = intake,
      livestock_production = prod,
      trade = empty_trade
    )
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    fp_no_trade$polity_code,
    c("AUS-1901-2025", "BRA-1909-2025")
  )
  testthat::expect_equal(fp_no_trade$value, c(200, 50), tolerance = 1e-10)
})

testthat::test_that("intake_basis selects grass vs grazer_forage and filters years in mocked readers", {
  # Cattle (960) eat 80 grass + 20 residues = 100; sheep (976) eat 20 grass +
  # 80 residues = 100; granivore pigs (1049) eat 500 residues (must be excluded
  # under grazer_forage). Include a distractor year 2011 in all mocked readers.
  ext_raw <- tibble::tribble(
    ~year, ~polity_code,    ~impact_u,
    2010L, "AUS-1901-2025", 200,
    2011L, "AUS-1901-2025", 999
  )
  intake_raw <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~feed_type, ~intake_dry_matter,
    2010L, "AUS-1901-2025", 960L,            "grass",    80,
    2010L, "AUS-1901-2025", 960L,            "residues", 20,
    2010L, "AUS-1901-2025", 976L,            "grass",    20,
    2010L, "AUS-1901-2025", 976L,            "residues", 80,
    2010L, "AUS-1901-2025", 1049L,           "residues", 500,
    2011L, "AUS-1901-2025", 960L,            "grass",    1000
  )
  prod_raw <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "AUS-1901-2025", 960L,            2848L,          "tonnes", 100,
    2010L, "AUS-1901-2025", 976L,            2732L,          "tonnes", 50,
    2010L, "AUS-1901-2025", 1049L,           2733L,          "tonnes", 200,
    2011L, "AUS-1901-2025", 960L,            2848L,          "tonnes", 500
  )
  mat_zero <- matrix(
    0,
    nrow = 2L,
    ncol = 2L,
    dimnames = list(
      c("AUS-1901-2025", "CHN-1950-2025"),
      c("AUS-1901-2025", "CHN-1950-2025")
    )
  )
  btd_raw <- tibble::tibble(
    year = c(2010L, 2010L, 2011L),
    item_cbs_code = c(2848L, 2732L, 2848L),
    bilateral_trade = list(mat_zero, mat_zero, mat_zero)
  )

  testthat::local_mocked_bindings(
    build_grassland_land_extension = function(years, ...) {
      dplyr::filter(ext_raw, .data$year %in% years)
    },
    get_feed_intake = function(years, ...) {
      dplyr::filter(intake_raw, .data$year %in% years)
    },
    get_primary_production = function(...) prod_raw,
    get_bilateral_trade = function(...) btd_raw
  )

  fp_forage <- whep::build_grazing_feed_footprint(
    year = 2010L,
    intake_basis = "grazer_forage"
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  fp_grass <- whep::build_grazing_feed_footprint(
    year = 2010L,
    intake_basis = "grass"
  ) |>
    dplyr::arrange(.data$item_cbs_code)

  # grazer_forage: 960 (100) vs 976 (100) -> 50/50 split (100 mutton, 100 milk).
  # Granivore 1049 (pork 2733) gets 0.
  testthat::expect_false(2733L %in% fp_forage$item_cbs_code)
  testthat::expect_equal(fp_forage$item_cbs_code, c(2732L, 2848L))
  testthat::expect_equal(fp_forage$value, c(100, 100), tolerance = 1e-10)

  # grass only: 960 (80) vs 976 (20) -> 20% mutton (40), 80% milk (160).
  testthat::expect_equal(fp_grass$item_cbs_code, c(2732L, 2848L))
  testthat::expect_equal(fp_grass$value, c(40, 160), tolerance = 1e-10)
  testthat::expect_equal(sum(fp_grass$value), 200, tolerance = 1e-10)
})

testthat::test_that("grazing functions handle 0-row, zero/negative land, data.table, and validation errors", {
  gl0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    value = numeric()
  )
  gi0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    live_anim_code = integer(),
    value = numeric()
  )
  lp0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    live_anim_code = integer(),
    item_cbs_code = integer(),
    value = numeric()
  )
  tr0 <- tibble::tibble(
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    value = numeric()
  )
  tag <- tibble::tibble(data_access = "restricted")

  # 0-row inputs preserve schema, carry restricted provenance, and emit no selfref.
  alloc0 <- whep::allocate_grazing_to_products(
    whep::whep_carry_access(gl0, tag),
    gi0,
    lp0
  )
  testthat::expect_identical(nrow(alloc0), 0L)
  testthat::expect_named(
    alloc0,
    c("year", "polity_code", "item_cbs_code", "value", "method_allocation")
  )
  testthat::expect_identical(whep::whep_data_access(alloc0), "restricted")
  testthat::expect_null(attr(alloc0, ".internal.selfref"))

  fp0 <- whep::build_grazing_feed_footprint(
    year = 2010L,
    data = list(
      grass_land = whep::whep_carry_access(gl0, tag),
      grazer_intake = gi0,
      livestock_production = lp0,
      trade = tr0
    )
  )
  testthat::expect_identical(nrow(fp0), 0L)
  testthat::expect_named(
    fp0,
    c("polity_code", "item_cbs_code", "value", "method")
  )
  testthat::expect_identical(whep::whep_data_access(fp0), "restricted")
  testthat::expect_null(attr(fp0, ".internal.selfref"))

  # Zero or negative grass_land yields 0 rows cleanly.
  inp <- .grazing_inputs()
  for (v in c(0, -50, NA_real_)) {
    out_v <- whep::allocate_grazing_to_products(
      dplyr::mutate(inp$grass_land, value = v),
      inp$grazer_intake,
      inp$livestock_production
    )
    testthat::expect_identical(nrow(out_v), 0L)
  }

  # Zero and negative livestock_production rows are excluded while positive
  # outputs still absorb 100% of their animal's grazing land.
  prod_mixed <- dplyr::bind_rows(
    inp$livestock_production,
    tibble::tibble(
      year = 2010L,
      polity_code = "ARM-1991-2025",
      live_anim_code = c(960L, 976L),
      item_cbs_code = c(2735L, 2735L),
      value = c(0, -10)
    )
  )
  out_clean <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    inp$livestock_production
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  out_mixed <- whep::allocate_grazing_to_products(
    inp$grass_land,
    inp$grazer_intake,
    prod_mixed
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_equal(out_mixed, out_clean, tolerance = 1e-12)

  # data.table inputs match tibble results and are never mutated in place.
  gl_dt <- data.table::as.data.table(inp$grass_land)
  gi_dt <- data.table::as.data.table(inp$grazer_intake)
  lp_dt <- data.table::as.data.table(inp$livestock_production)
  gl_s <- data.table::copy(gl_dt)
  gi_s <- data.table::copy(gi_dt)
  lp_s <- data.table::copy(lp_dt)
  out_dt <- whep::allocate_grazing_to_products(gl_dt, gi_dt, lp_dt) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_identical(gl_dt, gl_s)
  testthat::expect_identical(gi_dt, gi_s)
  testthat::expect_identical(lp_dt, lp_s)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt, out_clean, tolerance = 1e-12)

  # Validation abort paths for invalid arguments and missing columns.
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      inp$grazer_intake,
      inp$livestock_production,
      products = "dairy_only"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_grazing_feed_footprint(year = 2010L, products = "dairy_only"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_grazing_feed_footprint(year = 2010L, intake_basis = "hay"),
    class = "rlang_error"
  )
  for (bad_yr in list(NA, NA_integer_, c(2010L, 2011L), "2010", NULL)) {
    testthat::expect_error(
      whep::build_grazing_feed_footprint(year = bad_yr),
      class = "rlang_error"
    )
  }
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      dplyr::select(inp$grazer_intake, -"live_anim_code"),
      inp$livestock_production
    ),
    "grazer_intake"
  )
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      inp$grass_land,
      inp$grazer_intake,
      dplyr::select(inp$livestock_production, -"item_cbs_code")
    ),
    "livestock_production"
  )
})

testthat::test_that("build_grazing_feed_footprint propagates restricted provenance from every input and reader", {
  tag <- tibble::tibble(data_access = "restricted")
  mat <- matrix(
    c(0, 40, 0, 0),
    nrow = 2L,
    byrow = TRUE,
    dimnames = list(
      c("AUS-1901-2025", "CHN-1950-2025"),
      c("AUS-1901-2025", "CHN-1950-2025")
    )
  )
  btd_pol <- tibble::tibble(
    year = 2015L,
    item_cbs_code = 2731L,
    bilateral_trade = list(mat)
  )
  ext_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    impact_u = 200
  )
  intake_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    feed_type = c("grass", "residues"),
    intake_dry_matter = c(60, 40)
  )
  prod_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    item_cbs_code = 2731L,
    unit = "tonnes",
    value = 100
  )

  # Propagates from each mocked raw reader individually.
  for (which_r in c("ext", "intake", "prod", "btd")) {
    fp_r <- testthat::with_mocked_bindings(
      whep::build_grazing_feed_footprint(year = 2015L),
      build_grassland_land_extension = function(...) {
        if (which_r == "ext") whep::whep_carry_access(ext_pol, tag) else ext_pol
      },
      get_feed_intake = function(...) {
        if (which_r == "intake") {
          whep::whep_carry_access(intake_pol, tag)
        } else {
          intake_pol
        }
      },
      get_primary_production = function(...) {
        if (which_r == "prod") {
          whep::whep_carry_access(prod_pol, tag)
        } else {
          prod_pol
        }
      },
      get_bilateral_trade = function(...) {
        if (which_r == "btd") whep::whep_carry_access(btd_pol, tag) else btd_pol
      }
    )
    testthat::expect_identical(whep::whep_data_access(fp_r), "restricted")
    testthat::expect_null(attr(fp_r, ".internal.selfref"))
  }

  # Propagates from injected trade even when all other inputs are public.
  trade_r <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    partner_polity_code = "CHN-1950-2025",
    item_cbs_code = 2731L,
    value = 40
  ) |>
    whep::whep_carry_access(tag)
  fp_tr <- whep::build_grazing_feed_footprint(
    year = 2015L,
    data = list(
      grass_land = tibble::tibble(
        year = 2015L,
        polity_code = "AUS-1901-2025",
        value = 200
      ),
      grazer_intake = tibble::tibble(
        year = 2015L,
        polity_code = "AUS-1901-2025",
        live_anim_code = 961L,
        value = 100
      ),
      livestock_production = tibble::tibble(
        year = 2015L,
        polity_code = "AUS-1901-2025",
        live_anim_code = 961L,
        item_cbs_code = 2731L,
        value = 100
      ),
      trade = trade_r
    )
  )
  testthat::expect_identical(whep::whep_data_access(fp_tr), "restricted")

  # data.table parity and immutability on build_grazing_feed_footprint().
  gl_dt <- data.table::data.table(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    value = 200
  )
  gi_dt <- data.table::data.table(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    value = 100
  )
  lp_dt <- data.table::data.table(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    item_cbs_code = 2731L,
    value = 100
  )
  tr_dt <- data.table::data.table(
    polity_code = "AUS-1901-2025",
    partner_polity_code = "CHN-1950-2025",
    item_cbs_code = 2731L,
    value = 40
  )
  snaps <- lapply(list(gl_dt, gi_dt, lp_dt, tr_dt), data.table::copy)
  fp_dt <- whep::build_grazing_feed_footprint(
    year = 2015L,
    data = list(
      grass_land = gl_dt,
      grazer_intake = gi_dt,
      livestock_production = lp_dt,
      trade = tr_dt
    )
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(gl_dt, snaps[[1L]])
  testthat::expect_identical(gi_dt, snaps[[2L]])
  testthat::expect_identical(lp_dt, snaps[[3L]])
  testthat::expect_identical(tr_dt, snaps[[4L]])
  testthat::expect_null(attr(fp_dt, ".internal.selfref"))
  testthat::expect_equal(fp_dt$value, c(120, 80), tolerance = 1e-12)

  # Non-finite trade value aborts cleanly through compute_footprint_balance().
  for (bad_v in c(NA_real_, NaN, Inf)) {
    testthat::expect_error(
      whep::build_grazing_feed_footprint(
        year = 2015L,
        data = list(
          grass_land = tibble::as_tibble(gl_dt),
          grazer_intake = tibble::as_tibble(gi_dt),
          livestock_production = tibble::as_tibble(lp_dt),
          trade = dplyr::mutate(tibble::as_tibble(tr_dt), value = bad_v)
        )
      ),
      "finite"
    )
  }

  # reporting_polity_code inputs normalize with exact parity to polity_code.
  alloc_rpc <- whep::allocate_grazing_to_products(
    dplyr::rename(
      tibble::as_tibble(gl_dt),
      reporting_polity_code = "polity_code"
    ),
    dplyr::rename(
      tibble::as_tibble(gi_dt),
      reporting_polity_code = "polity_code"
    ),
    dplyr::rename(
      tibble::as_tibble(lp_dt),
      reporting_polity_code = "polity_code"
    )
  )
  alloc_pol <- whep::allocate_grazing_to_products(
    tibble::as_tibble(gl_dt),
    tibble::as_tibble(gi_dt),
    tibble::as_tibble(lp_dt)
  )
  testthat::expect_identical(alloc_rpc, alloc_pol)
})

# Regression tests for bugs 8-13 cataloged in #2158 ---------------------------

testthat::test_that("build_grazing_feed_footprint ignores NA co-producer production consistently", {
  testthat::expect_warning(
    fp <- whep::build_grazing_feed_footprint(
      year = 2010L,
      data = list(
        grass_land = tibble::tibble(
          year = 2010L,
          polity_code = "AUS-1901-2025",
          value = 200
        ),
        grazer_intake = tibble::tibble(
          year = 2010L,
          polity_code = "AUS-1901-2025",
          live_anim_code = c(960L, 961L),
          value = c(50, 50)
        ),
        livestock_production = tibble::tibble(
          year = 2010L,
          polity_code = "AUS-1901-2025",
          live_anim_code = c(960L, 961L),
          item_cbs_code = c(2731L, 2731L),
          value = c(100, NA_real_)
        ),
        trade = tibble::tibble(
          polity_code = "AUS-1901-2025",
          partner_polity_code = "CHN-1950-2025",
          item_cbs_code = 2731L,
          value = 40
        )
      )
    ),
    "50% of grazing land"
  )
  fp <- dplyr::arrange(fp, .data$polity_code)

  testthat::expect_identical(
    fp$polity_code,
    c("AUS-1901-2025", "CHN-1950-2025")
  )
  testthat::expect_equal(fp$value, c(60, 40), tolerance = 1e-12)
  testthat::expect_equal(sum(fp$value), 100, tolerance = 1e-12)
})

testthat::test_that(".warn_unattributed_land counts unique countries across pooled grass rows", {
  gl_one <- tibble::tibble(
    year = c(2010L, 2010L, 2010L),
    polity_code = c("AUS-1901-2025", "ISL-1944-2025", "ISL-1944-2025"),
    value = c(100, 25, 25)
  )
  gi <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    value = 80
  )
  testthat::expect_warning(
    whep:::.warn_unattributed_land(gl_one, gi),
    "33.3% of grazing land is in 1 country"
  )

  gl_two <- tibble::tibble(
    year = rep(2010L, 4L),
    polity_code = c(
      "AUS-1901-2025",
      "ISL-1944-2025",
      "ISL-1944-2025",
      "NOR-1905-2025"
    ),
    value = c(100, 20, 30, 50)
  )
  testthat::expect_warning(
    whep:::.warn_unattributed_land(gl_two, gi),
    "50% of grazing land is in 2 countries"
  )
})

testthat::test_that("build_grazing_feed_footprint validates required columns before warning", {
  base_data <- list(
    grass_land = tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      value = 100
    ),
    grazer_intake = tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      live_anim_code = 960L,
      value = 10
    ),
    livestock_production = tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      live_anim_code = 960L,
      item_cbs_code = 2731L,
      value = 10
    ),
    trade = tibble::tibble(
      polity_code = "AUS-1901-2025",
      partner_polity_code = "CHN-1950-2025",
      item_cbs_code = 2731L,
      value = 0
    )
  )

  d_no_gl <- base_data
  d_no_gl$grass_land <- dplyr::select(d_no_gl$grass_land, -"polity_code")
  testthat::expect_error(
    whep::build_grazing_feed_footprint(year = 2010L, data = d_no_gl),
    "grass_land.*polity_code"
  )

  d_no_gi <- base_data
  d_no_gi$grazer_intake <- dplyr::select(d_no_gi$grazer_intake, -"polity_code")
  testthat::expect_error(
    whep::build_grazing_feed_footprint(year = 2010L, data = d_no_gi),
    "grazer_intake.*polity_code"
  )
})

testthat::test_that("grazing allocation and footprint reject infinite values in inputs", {
  gl <- tibble::tibble(year = 2010L, polity_code = "AUS-1901-2025", value = 100)
  gi <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = c(960L, 976L),
    value = c(75, 25)
  )
  lp <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    live_anim_code = c(960L, 976L),
    item_cbs_code = c(2848L, 2732L),
    value = c(10, 10)
  )
  tr <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    partner_polity_code = "CHN-1950-2025",
    item_cbs_code = 2848L,
    value = 0
  )

  for (bad_v in c(Inf, -Inf)) {
    testthat::expect_error(
      whep::allocate_grazing_to_products(
        dplyr::mutate(gl, value = bad_v),
        gi,
        lp
      ),
      class = "whep_grazing_nonfinite"
    )
    testthat::expect_error(
      whep::allocate_grazing_to_products(
        gl,
        dplyr::mutate(gi, value = c(bad_v, 25)),
        lp
      ),
      class = "whep_grazing_nonfinite"
    )
    testthat::expect_error(
      whep::allocate_grazing_to_products(
        gl,
        gi,
        dplyr::mutate(lp, value = c(bad_v, 10))
      ),
      class = "whep_grazing_nonfinite"
    )
    testthat::expect_error(
      whep::build_grazing_feed_footprint(
        year = 2010L,
        data = list(
          grass_land = gl,
          grazer_intake = dplyr::mutate(gi, value = c(bad_v, 25)),
          livestock_production = lp,
          trade = tr
        )
      ),
      class = "whep_grazing_nonfinite"
    )
  }
})

testthat::test_that("build_grazing_feed_footprint filters multi-year injected data to target year", {
  tag <- tibble::tibble(data_access = "restricted")
  gl_multi <- tibble::tibble(
    year = c(2010L, 2011L),
    polity_code = "AUS-1901-2025",
    value = c(100, 200)
  ) |>
    whep::whep_carry_access(tag)
  gi_multi <- tibble::tibble(
    year = c(2010L, 2011L),
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    value = c(50, 50)
  )
  lp_multi <- tibble::tibble(
    year = c(2010L, 2011L),
    polity_code = "AUS-1901-2025",
    live_anim_code = 961L,
    item_cbs_code = 2731L,
    value = c(100, 100)
  )
  tr_multi <- tibble::tibble(
    year = c(2010L, 2011L),
    polity_code = "AUS-1901-2025",
    partner_polity_code = "CHN-1950-2025",
    item_cbs_code = 2731L,
    value = c(40, 20)
  )

  fp_10 <- whep::build_grazing_feed_footprint(
    year = 2010L,
    data = list(
      grass_land = gl_multi,
      grazer_intake = gi_multi,
      livestock_production = lp_multi,
      trade = tr_multi
    )
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(sum(fp_10$value), 100, tolerance = 1e-12)
  testthat::expect_equal(fp_10$value, c(60, 40), tolerance = 1e-12)
  testthat::expect_identical(whep::whep_data_access(fp_10), "restricted")

  fp_11 <- whep::build_grazing_feed_footprint(
    year = 2011L,
    data = list(
      grass_land = gl_multi,
      grazer_intake = gi_multi,
      livestock_production = lp_multi,
      trade = tr_multi
    )
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(sum(fp_11$value), 200, tolerance = 1e-12)
  testthat::expect_equal(fp_11$value, c(160, 40), tolerance = 1e-12)
})

testthat::test_that("build_grazing_feed_footprint rejects infinite year values before calling builders", {
  testthat::local_mocked_bindings(
    build_grassland_land_extension = function(...) {
      cli::cli_abort("upstream_builder_reached")
    }
  )
  for (bad_yr in c(Inf, -Inf)) {
    testthat::expect_error(
      whep::build_grazing_feed_footprint(year = bad_yr),
      "finite"
    )
  }
})

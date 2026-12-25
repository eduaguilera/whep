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

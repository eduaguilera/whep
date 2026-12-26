.annual_water_inventory <- function() {
  polity <- tibble::tibble(year = 2000L, area_code = 203L) |>
    whep::add_polity_code() |>
    dplyr::pull(.data$polity_code)
  tibble::tibble(
    exposure_id = c("adult", "young"),
    year = 2000L,
    reporting_polity_code = polity,
    item_cbs_code = 960L,
    cohort = c("lactating", "young"),
    production_system = "fixture",
    animal_days = c(100, 40),
    period_start = as.Date("2000-01-01"),
    period_end = as.Date("2000-12-31"),
    inventory_source = "Illustrative independent annual cohort inventory",
    inventory_scope = "Illustrative whole herd; both cohorts supplied"
  )
}

.annual_water_ledger <- function() {
  .annual_water_inventory() |>
    dplyr::select(-inventory_source, -inventory_scope) |>
    dplyr::mutate(
      quantity_basis = "net_consumptive_blue_water",
      consumption_m3 = c(3, 1),
      coverage_direct_water = "complete",
      consumption_source = "Illustrative net water balance",
      consumption_basis = "measured",
      water_origin = "surface_or_groundwater",
      consumption_boundary = "net_freshwater_consumption",
      boundary_source = "Illustrative matched withdrawals and returns",
      exposure_source = "Illustrative cohort observations"
    )
}

test_that("annual volumes retain inventory and are not multiplied by heads", {
  x <- .annual_water_ledger()
  out <- whep::as_annual_livestock_water(x, .annual_water_inventory())
  expect_equal(out$impact_u, c(3, 1))
  expect_equal(out$animal_days, c(100, 40))
  expect_equal(out$reporting_polity_code, x$reporting_polity_code)
  expect_equal(out$quantity_basis, x$quantity_basis)
  expect_true(all(out$coverage_status == "matched"))
  expect_equal(attr(out, "exposure_inventory"), .annual_water_inventory())
})

test_that("an entirely missing cohort is visible despite balanced volumes", {
  x <- .annual_water_ledger()[1, ]
  expect_error(
    whep::as_annual_livestock_water(x, .annual_water_inventory()),
    class = "whep_annual_water_coverage"
  )
  expect_warning(
    out <- whep::as_annual_livestock_water(
      x,
      .annual_water_inventory(),
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  expect_equal(nrow(out), 2L)
  expect_equal(out$coverage_status, c("matched", "missing_exposure"))
  expect_true(is.na(out$impact_u[2]))
  expect_equal(sum(out$impact_u, na.rm = TRUE), 3)
})

test_that("requirements and intake are retained but never summed as consumption", {
  x <- .annual_water_ledger() |>
    dplyr::mutate(quantity_basis = c("requirement", "free_drinking_intake"))
  expect_error(
    whep::as_annual_livestock_water(x, .annual_water_inventory()),
    class = "whep_annual_water_coverage"
  )
  expect_warning(
    out <- whep::as_annual_livestock_water(
      x,
      .annual_water_inventory(),
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  expect_equal(out$quantity_basis, x$quantity_basis)
  expect_true(all(is.na(out$impact_u)))
  expect_true(all(out$coverage_status == "incompatible_quantity"))
})

test_that("identity, scope and exposure cannot be silently changed", {
  x <- .annual_water_ledger()
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::bind_rows(x, x[1, ]),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_identity"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, animal_days = animal_days + 1),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_identity"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, exposure_id = c("extra", "young")),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_identity"
  )
  bad <- dplyr::mutate(
    .annual_water_inventory(),
    reporting_polity_code = "not-a-polity"
  )
  expect_error(
    whep::as_annual_livestock_water(x, bad),
    class = "whep_annual_water_polity"
  )
})

test_that("unknown components, origin and consumption remain gaps", {
  x <- .annual_water_ledger() |>
    dplyr::mutate(coverage_direct_water = "service_unknown")
  expect_error(
    whep::as_annual_livestock_water(x, .annual_water_inventory()),
    class = "whep_annual_water_coverage"
  )
  x <- .annual_water_ledger() |>
    dplyr::mutate(water_origin = "unknown")
  expect_error(
    whep::as_annual_livestock_water(x, .annual_water_inventory()),
    class = "whep_annual_water_coverage"
  )
  x <- .annual_water_ledger() |>
    dplyr::mutate(consumption_m3 = NA_real_)
  expect_error(
    whep::as_annual_livestock_water(x, .annual_water_inventory()),
    class = "whep_annual_water_coverage"
  )
})

test_that("real Cardot study is not silently annualized", {
  # Cardot et al. 2008 Tables 1, 3 and 4, doi:10.3168/jds.2007-0204.
  # Actual reported cow-days and rounded means; not raw individual records.
  study <- tibble::tibble(
    animal_days = 1837,
    item_cbs_code = 960L,
    cohort = "lactating",
    production_system = "free_stall_tmr",
    dry_matter_intake_kg_day = 20.6,
    milk_kg_day = 26.5,
    diet_dry_matter_percent = 48.1,
    minimum_temperature_c = 0.1,
    rainfall_mm_day = 1.3,
    assessment_period = "2003–2005 winter trials"
  ) |>
    whep::estimate_dairy_drinking()
  expect_equal(study$drinking_m3, 153.933252)
  expect_error(
    whep::as_annual_livestock_water(
      study,
      .annual_water_inventory()
    ),
    class = "whep_annual_water_scope"
  )
  x <- .annual_water_ledger() |>
    dplyr::mutate(period_start = as.Date("1999-12-01"))
  expect_error(
    whep::as_annual_livestock_water(x, .annual_water_inventory()),
    class = "whep_annual_water_scope"
  )
})

test_that("unknown withdrawal conversion remains visible under partial coverage", {
  x <- .annual_water_ledger() |>
    dplyr::mutate(quantity_basis = "withdrawal", consumption_m3 = NA_real_)
  expect_warning(
    out <- whep::as_annual_livestock_water(
      x,
      .annual_water_inventory(),
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  expect_true(all(out$coverage_status == "missing_consumption"))
  expect_true(all(is.na(out$impact_u)))
})

test_that("withdrawal conversion must be explicit and arithmetically consistent", {
  x <- .annual_water_ledger() |>
    dplyr::mutate(
      quantity_basis = "withdrawal",
      drinking_m3 = c(5, 1),
      service_m3 = c(1, 1),
      drinking_fraction = 0.5,
      service_fraction = 0.5
    )
  out <- whep::as_annual_livestock_water(x, .annual_water_inventory())
  expect_equal(out$impact_u, c(3, 1))
  expect_equal(out$drinking_fraction, x$drinking_fraction)
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, drinking_fraction = 2),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, consumption_m3 = 777),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_input"
  )
})

test_that("annual output collisions and invalid periods cannot erase context", {
  x <- .annual_water_ledger()
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, impact_u = 777),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, year = 2000.5),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_scope"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, period_end = as.Date("1999-12-31")),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_scope"
  )
})

test_that("known zero consumption and empty scopes are preserved", {
  x <- .annual_water_ledger() |>
    dplyr::mutate(consumption_m3 = 0)
  out <- whep::as_annual_livestock_water(x, .annual_water_inventory())
  expect_equal(out$impact_u, c(0, 0))
  expect_true(all(out$coverage_status == "matched"))
  out <- whep::as_annual_livestock_water(x[0, ], .annual_water_inventory()[0, ])
  expect_equal(nrow(out), 0L)
  expect_type(out$impact_u, "double")
})

test_that("canonical final reporting years remain distinct from future years", {
  inventory <- .annual_water_inventory()[rep(1, 3), ] |>
    dplyr::mutate(
      exposure_id = c("ussr", "blx", "sudan"),
      year = c(1991L, 1999L, 2011L),
      reporting_polity_code = c(
        "F228-1945-1991",
        "BLX-1850-1999",
        "SUD-1956-2011"
      ),
      period_start = as.Date(paste0(year, "-01-01")),
      period_end = as.Date(paste0(year, "-12-31"))
    )
  context <- .annual_water_ledger()[rep(1, 3), ] |>
    dplyr::select(-dplyr::any_of(names(inventory)))
  ledger <- dplyr::bind_cols(
    dplyr::select(inventory, -inventory_source, -inventory_scope),
    context
  )
  out <- whep::as_annual_livestock_water(ledger, inventory)
  expect_equal(out$reporting_polity_code, inventory$reporting_polity_code)
  expect_true(all(out$polity_year_basis == "declared_reporting_year"))
  inventory <- dplyr::mutate(
    inventory,
    year = year + 1L,
    period_start = as.Date(paste0(year, "-01-01")),
    period_end = as.Date(paste0(year, "-12-31"))
  )
  expect_error(
    whep::as_annual_livestock_water(ledger, inventory),
    class = "whep_annual_water_polity"
  )
})

test_that("invalid quantities and missing boundary sources cannot be covered", {
  x <- .annual_water_ledger()
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, consumption_m3 = -1),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, consumption_m3 = Inf),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(x, boundary_source = ""),
      .annual_water_inventory()
    ),
    class = "whep_annual_water_coverage"
  )
  inventory <- dplyr::mutate(.annual_water_inventory(), animal_days = 0)
  x <- dplyr::mutate(x, animal_days = 0, consumption_m3 = NA_real_)
  expect_error(
    whep::as_annual_livestock_water(x, inventory),
    class = "whep_annual_water_coverage"
  )
})

test_that("eligible impact is typed separately from the original ledger basis", {
  out <- whep::as_annual_livestock_water(
    .annual_water_ledger(),
    .annual_water_inventory()
  )
  expect_equal(out$impact_quantity_basis, rep("net_consumptive_blue_water", 2))
})


test_that("annual water excludes derived caches but keeps source evidence", {
  ledger <- .annual_water_ledger()
  inventory <- .annual_water_inventory()
  attr(ledger, "source_manifest") <- list(source = "ledger evidence")
  attr(inventory, "source_manifest") <- list(source = "inventory evidence")
  clean <- whep::as_annual_livestock_water(ledger, inventory)
  cache <- list(unrelated_cbs = as.raw(rep(0:255, length.out = 100000)))
  attr(ledger, ".cb_extracts") <- cache
  attr(inventory, ".cb_extracts") <- cache
  out <- whep::as_annual_livestock_water(ledger, inventory)
  expect_null(attr(out, ".cb_extracts"))
  expect_null(attr(attr(out, "source_water_ledger"), ".cb_extracts"))
  expect_null(attr(attr(out, "exposure_inventory"), ".cb_extracts"))
  expect_identical(out, clean)
  expect_identical(length(serialize(out, NULL)), length(serialize(clean, NULL)))
  expect_identical(attr(ledger, ".cb_extracts"), cache)
  expect_identical(attr(inventory, ".cb_extracts"), cache)
  expect_identical(
    attr(attr(out, "source_water_ledger"), "source_manifest"),
    attr(ledger, "source_manifest")
  )
  expect_identical(
    attr(attr(out, "exposure_inventory"), "source_manifest"),
    attr(inventory, "source_manifest")
  )
})

test_that("annual water preserves caller data.tables and restricted access", {
  led_tbl <- .annual_water_ledger()
  inv_tbl <- .annual_water_inventory()
  ref <- whep::as_annual_livestock_water(led_tbl, inv_tbl)

  led_dt <- data.table::as.data.table(led_tbl)
  inv_dt <- data.table::as.data.table(inv_tbl)
  attr(led_dt, ".cb_extracts") <- list(tag = 1L)
  snap_led <- serialize(led_dt, NULL)
  snap_inv <- serialize(inv_dt, NULL)

  out_dt <- whep::as_annual_livestock_water(led_dt, inv_dt)
  expect_identical(serialize(led_dt, NULL), snap_led)
  expect_identical(serialize(inv_dt, NULL), snap_inv)
  expect_s3_class(out_dt, "tbl_df")
  expect_null(attr(out_dt, ".internal.selfref"))
  expect_equal(out_dt, ref, ignore_attr = TRUE)
  expect_identical(names(out_dt), names(ref))
  expect_null(attr(attr(out_dt, "source_water_ledger"), ".cb_extracts"))

  led_res <- whep::whep_carry_access(
    dplyr::mutate(led_tbl, data_access = "restricted")
  )
  out_res <- whep::as_annual_livestock_water(led_res, inv_tbl)
  expect_identical(whep::whep_data_access(out_res), "restricted")
  expect_s3_class(out_res, "whep_restricted_tbl")
})

test_that("annual water handles shuffled rows, type promotion and non-ASCII", {
  inv <- .annual_water_inventory()
  inv$cohort <- c("Espa\u00f1a", "  trimmed ")
  led <- .annual_water_ledger()
  led$cohort <- inv$cohort
  led$year <- as.double(led$year)
  led_shuf <- led[c(2L, 1L), ]

  out <- whep::as_annual_livestock_water(led_shuf, inv)
  expect_identical(out$exposure_id, inv$exposure_id)
  expect_type(out$year, "double")
  expect_equal(out$impact_u, c(3, 1))

  led_nbsp <- dplyr::mutate(led, boundary_source = "\u00a0")
  expect_error(
    whep::as_annual_livestock_water(led_nbsp, inv),
    class = "whep_annual_water_coverage"
  )
})

test_that("scaling, conservation, withdrawal bounds, and idempotency hold", {
  inv <- .annual_water_inventory()
  led <- .annual_water_ledger()
  base <- whep::as_annual_livestock_water(led, inv)

  # Idempotency across repeated calls.
  expect_identical(whep::as_annual_livestock_water(led, inv), base)

  # Positive homogeneity on consumption_m3 scales impact_u linearly by k.
  k <- 2.5
  out_k <- whep::as_annual_livestock_water(
    dplyr::mutate(led, consumption_m3 = .data$consumption_m3 * k),
    inv
  )
  expect_equal(out_k$impact_u, base$impact_u * k, tolerance = 1e-12)
  expect_identical(out_k$animal_days, base$animal_days)
  expect_identical(out_k$coverage_status, base$coverage_status)

  # Scaling animal_days in lockstep leaves extensive impact_u invariant.
  inv_10x <- dplyr::mutate(inv, animal_days = .data$animal_days * 10)
  led_10x <- dplyr::mutate(led, animal_days = .data$animal_days * 10)
  out_10x <- whep::as_annual_livestock_water(led_10x, inv_10x)
  expect_identical(out_10x$impact_u, base$impact_u)
  expect_equal(out_10x$animal_days, base$animal_days * 10)

  # Withdrawal mode scaling, boundary fractions (0 and 1), and conservation.
  w_led <- led |>
    dplyr::mutate(
      quantity_basis = "withdrawal",
      drinking_m3 = c(8, 4),
      service_m3 = c(4, 2),
      drinking_fraction = c(0.25, 1),
      service_fraction = c(0.75, 0),
      consumption_m3 = c(8 * 0.25 + 4 * 0.75, 4 * 1 + 2 * 0)
    )
  w_base <- whep::as_annual_livestock_water(w_led, inv)
  expect_equal(w_base$impact_u, c(5, 4))
  expect_equal(
    sum(w_base$impact_u),
    sum(
      w_led$drinking_m3 *
        w_led$drinking_fraction +
        w_led$service_m3 * w_led$service_fraction
    )
  )
  w_scaled <- w_led |>
    dplyr::mutate(
      drinking_m3 = .data$drinking_m3 * 3,
      service_m3 = .data$service_m3 * 3,
      consumption_m3 = .data$consumption_m3 * 3
    )
  w_out3 <- whep::as_annual_livestock_water(w_scaled, inv)
  expect_equal(w_out3$impact_u, w_base$impact_u * 3)

  # Zero withdrawal quantities with zero fractions yield zero impact_u.
  w_zero <- w_led |>
    dplyr::mutate(
      drinking_m3 = 0,
      service_m3 = 0,
      drinking_fraction = 0,
      service_fraction = 0,
      consumption_m3 = 0
    )
  out_wz <- whep::as_annual_livestock_water(w_zero, inv)
  expect_equal(out_wz$impact_u, c(0, 0))
  expect_true(all(out_wz$coverage_status == "matched"))
})

test_that("coverage_status taxonomy and precedence order hold under partial", {
  inv_one <- .annual_water_inventory()[1L, ]
  ids <- c(
    "ok",
    "miss_cons",
    "bad_bnd",
    "bad_orig",
    "bad_cov",
    "bad_qb",
    "miss_exp",
    "multi_fault"
  )
  inv <- inv_one[rep(1L, length(ids)), ] |>
    dplyr::mutate(exposure_id = ids)
  led_one <- .annual_water_ledger()[1L, ]
  led <- led_one[rep(1L, length(ids) - 1L), ] |>
    dplyr::mutate(exposure_id = setdiff(ids, "miss_exp"))
  led$consumption_m3[led$exposure_id == "miss_cons"] <- NA_real_
  led$consumption_boundary[led$exposure_id == "bad_bnd"] <- "gross_withdrawal"
  led$water_origin[led$exposure_id == "bad_orig"] <- "precipitation"
  led$coverage_direct_water[led$exposure_id == "bad_cov"] <- "drinking_only"
  led$quantity_basis[led$exposure_id == "bad_qb"] <- "requirement"
  # multi_fault has every defect except missing_exposure; incompatible_quantity
  # takes highest precedence among present rows.
  mf <- led$exposure_id == "multi_fault"
  led$consumption_m3[mf] <- NA_real_
  led$consumption_boundary[mf] <- "gross_withdrawal"
  led$water_origin[mf] <- "unknown"
  led$coverage_direct_water[mf] <- "partial"
  led$quantity_basis[mf] <- "requirement"

  expect_warning(
    out <- whep::as_annual_livestock_water(led, inv, coverage = "partial"),
    class = "whep_annual_water_partial"
  )
  expect_identical(
    out$coverage_status,
    c(
      "matched",
      "missing_consumption",
      "unresolved_boundary",
      "incompatible_origin",
      "incomplete_components",
      "incompatible_quantity",
      "missing_exposure",
      "incompatible_quantity"
    )
  )
  expect_equal(out$impact_u[1L], 3)
  expect_true(all(is.na(out$impact_u[-1L])))
  expect_identical(out$impact_quantity_basis[1L], "net_consumptive_blue_water")
  expect_true(all(is.na(out$impact_quantity_basis[-1L])))
  expect_true(all(out$method_livestock_water == "supplied_annual_consumption"))

  # Empty ledger against non-empty inventory aborts or marks all missing.
  expect_error(
    whep::as_annual_livestock_water(led[0L, ], inv),
    class = "whep_annual_water_coverage"
  )
  expect_warning(
    out_empty <- whep::as_annual_livestock_water(
      led[0L, ],
      inv,
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  expect_identical(nrow(out_empty), nrow(inv))
  expect_true(all(out_empty$coverage_status == "missing_exposure"))
  expect_true(all(is.na(out_empty$impact_u)))

  # Each provenance column independently triggers unresolved_boundary.
  for (col in c("consumption_source", "consumption_basis", "boundary_source")) {
    bad_prov <- .annual_water_ledger()
    bad_prov[[col]] <- c("ok", "   ")
    expect_warning(
      out_p <- whep::as_annual_livestock_water(
        bad_prov,
        .annual_water_inventory(),
        coverage = "partial"
      ),
      class = "whep_annual_water_partial"
    )
    expect_identical(out_p$coverage_status, c("matched", "unresolved_boundary"))
  }
})

test_that("scope, identity, polity, withdrawal, and reserved column aborts hold", {
  inv <- .annual_water_inventory()
  led <- .annual_water_ledger()

  # Invalid coverage argument aborts via arg_match.
  expect_error(whep::as_annual_livestock_water(led, inv, coverage = "ignore"))

  # Every reserved generated column collides and aborts.
  reserved <- c(
    "impact_u",
    "impact_quantity_basis",
    "coverage_status",
    "method_livestock_water",
    "polity_year_basis",
    ".record_present"
  )
  for (col in reserved) {
    bad_r <- led
    bad_r[[col]] <- 1
    expect_error(
      whep::as_annual_livestock_water(bad_r, inv),
      class = "whep_annual_water_input"
    )
  }

  # Missing required columns in ledger or inventory abort with expected class.
  expect_error(
    whep::as_annual_livestock_water(dplyr::select(led, -"water_origin"), inv),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(
      led,
      dplyr::select(inv, -"inventory_scope")
    ),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(led, dplyr::select(inv, -"period_end")),
    class = "whep_annual_water_scope"
  )

  # Reversed dates within same year, non-Date dates, Inf Date, negative/Inf
  # animal_days, and NaN consumption_m3 abort cleanly.
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(
        led,
        period_start = as.Date("2000-06-01"),
        period_end = as.Date("2000-05-01")
      ),
      dplyr::mutate(
        inv,
        period_start = as.Date("2000-06-01"),
        period_end = as.Date("2000-05-01")
      )
    ),
    class = "whep_annual_water_scope"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(led, period_start = "2000-01-01"),
      dplyr::mutate(inv, period_start = "2000-01-01")
    ),
    class = "whep_annual_water_scope"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(led, period_end = as.Date(Inf, origin = "1970-01-01")),
      dplyr::mutate(inv, period_end = as.Date(Inf, origin = "1970-01-01"))
    ),
    class = "whep_annual_water_scope"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(led, animal_days = -5),
      dplyr::mutate(inv, animal_days = -5)
    ),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(led, consumption_m3 = c(NaN, 1)),
      inv
    ),
    class = "whep_annual_water_input"
  )

  # Duplicate exposure_id in inventory and key mismatches abort.
  expect_error(
    whep::as_annual_livestock_water(led, dplyr::bind_rows(inv, inv[1L, ])),
    class = "whep_annual_water_identity"
  )
  expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(led, cohort = c("wrong", "young")),
      inv
    ),
    class = "whep_annual_water_identity"
  )

  # Leap-year single-day exposure succeeds and stamps territorial_period.
  inv_leap <- dplyr::mutate(
    inv[1L, ],
    reporting_polity_code = "DEU-1990-2025",
    period_start = as.Date("2000-02-29"),
    period_end = as.Date("2000-02-29")
  )
  led_leap <- dplyr::mutate(
    led[1L, ],
    reporting_polity_code = "DEU-1990-2025",
    period_start = as.Date("2000-02-29"),
    period_end = as.Date("2000-02-29")
  )
  out_leap <- whep::as_annual_livestock_water(led_leap, inv_leap)
  expect_identical(out_leap$polity_year_basis, "territorial_period")

  # Year strictly before polity start_year aborts with whep_annual_water_polity.
  inv_pre <- dplyr::mutate(
    inv_leap,
    year = 1985L,
    period_start = as.Date("1985-01-01"),
    period_end = as.Date("1985-12-31")
  )
  led_pre <- dplyr::mutate(
    led_leap,
    year = 1985L,
    period_start = as.Date("1985-01-01"),
    period_end = as.Date("1985-12-31")
  )
  expect_error(
    whep::as_annual_livestock_water(led_pre, inv_pre),
    class = "whep_annual_water_polity"
  )

  # Withdrawal mode aborts on missing columns, service_fraction > 1, or negative.
  w_miss <- dplyr::mutate(led, quantity_basis = "withdrawal")
  expect_error(
    whep::as_annual_livestock_water(w_miss, inv),
    class = "whep_annual_water_input"
  )
  w_bad_sf <- w_miss |>
    dplyr::mutate(
      drinking_m3 = c(2, 1),
      service_m3 = c(2, 1),
      drinking_fraction = 0.5,
      service_fraction = 1.5
    )
  expect_error(
    whep::as_annual_livestock_water(w_bad_sf, inv),
    class = "whep_annual_water_input"
  )
  w_neg <- w_miss |>
    dplyr::mutate(
      drinking_m3 = c(-2, 1),
      service_m3 = c(2, 1),
      drinking_fraction = 0.5,
      service_fraction = 0.5
    )
  expect_error(
    whep::as_annual_livestock_water(w_neg, inv),
    class = "whep_annual_water_input"
  )
})

test_that("large n > 64 fast path, list columns, and inventory restricted provenance hold", {
  inv_one <- .annual_water_inventory()[1L, ]
  led_one <- .annual_water_ledger()[1L, ]

  # Exercise n > 64 unique-cache fast path in .annual_water_known() and
  # .annual_water_labels() with all-valid, all-invalid, and mixed NA/blank rows.
  n_big <- 80L
  inv80 <- inv_one[rep(1L, n_big), ]
  inv80$exposure_id <- paste0("exp_", seq_len(n_big))
  led80 <- led_one[rep(1L, n_big), ]
  led80$exposure_id <- inv80$exposure_id
  out80_ok <- whep::as_annual_livestock_water(led80, inv80)
  expect_identical(nrow(out80_ok), n_big)
  expect_true(all(out80_ok$coverage_status == "matched"))

  led80_mix <- led80
  led80_mix$consumption_source[c(10L, 50L)] <- NA_character_
  led80_mix$boundary_source[c(20L, 60L)] <- "   "
  expect_warning(
    out80_mix <- whep::as_annual_livestock_water(
      led80_mix,
      inv80,
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  bad_idx <- c(10L, 20L, 50L, 60L)
  expect_true(all(out80_mix$coverage_status[bad_idx] == "unresolved_boundary"))
  expect_true(all(out80_mix$coverage_status[-bad_idx] == "matched"))

  inv80_bad <- inv80
  inv80_bad$inventory_scope[40L] <- "  "
  expect_error(
    whep::as_annual_livestock_water(led80, inv80_bad),
    class = "whep_annual_water_input"
  )

  # List-column on ledger is sliced safely under row shuffling and partial mode.
  inv <- .annual_water_inventory()
  led <- .annual_water_ledger()
  led$notes <- list(c("a", "b"), "c")
  out_list <- whep::as_annual_livestock_water(led[c(2L, 1L), ], inv)
  expect_identical(out_list$notes, list(c("a", "b"), "c"))
  expect_warning(
    out_part_list <- whep::as_annual_livestock_water(
      led[1L, ],
      inv,
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  expect_identical(out_part_list$notes, list(c("a", "b"), NULL))

  # Restricted provenance propagates from inventory alone (including dt).
  inv_res <- whep::whep_carry_access(
    dplyr::mutate(inv, data_access = "restricted")
  )
  out_inv_res <- whep::as_annual_livestock_water(
    .annual_water_ledger(),
    inv_res
  )
  expect_identical(whep::whep_data_access(out_inv_res), "restricted")
  expect_s3_class(out_inv_res, "whep_restricted_tbl")

  inv_dt_res <- whep::whep_carry_access(
    data.table::as.data.table(dplyr::mutate(inv, data_access = "restricted"))
  )
  out_dt_res <- whep::as_annual_livestock_water(
    .annual_water_ledger(),
    inv_dt_res
  )
  expect_identical(whep::whep_data_access(out_dt_res), "restricted")
  expect_s3_class(out_dt_res, "whep_restricted_tbl")
  expect_null(attr(out_dt_res, ".internal.selfref"))

  # Direct .annual_water_polity(basis_only = FALSE) preserves dt immutability
  # and restricted provenance.
  pol_dt <- whep:::.annual_water_polity(inv_dt_res, basis_only = FALSE)
  expect_identical(whep::whep_data_access(pol_dt), "restricted")
  expect_null(attr(pol_dt, ".internal.selfref"))
  expect_true(all(pol_dt$polity_year_basis == "territorial_period"))
})

test_that("withdrawal arithmetic tolerates IEEE 754 rounding", {
  inv <- .annual_water_inventory()[1L, ]
  led <- .annual_water_ledger()[1L, ] |>
    dplyr::mutate(
      quantity_basis = "withdrawal",
      drinking_m3 = 0.1,
      service_m3 = 0.2,
      drinking_fraction = 1,
      service_fraction = 1,
      consumption_m3 = 0.3
    )
  out <- whep::as_annual_livestock_water(led, inv)
  expect_identical(out$coverage_status, "matched")
  expect_equal(out$impact_u, 0.3)

  led_bad <- dplyr::mutate(led, consumption_m3 = 0.301)
  expect_error(
    whep::as_annual_livestock_water(led_bad, inv),
    class = "whep_annual_water_input"
  )
})

test_that("non-character label columns (factors, numeric IDs) abort", {
  inv <- .annual_water_inventory()
  led <- .annual_water_ledger()

  inv_blank_fac <- dplyr::mutate(inv, inventory_scope = factor(c("", "   ")))
  expect_error(
    whep::as_annual_livestock_water(led, inv_blank_fac),
    class = "whep_annual_water_input"
  )

  inv_val_fac <- dplyr::mutate(inv, inventory_scope = factor(inventory_scope))
  expect_error(
    whep::as_annual_livestock_water(led, inv_val_fac),
    class = "whep_annual_water_input"
  )

  inv_num_id <- dplyr::mutate(inv, exposure_id = c(1, 2))
  led_num_id <- dplyr::mutate(led, exposure_id = c(1, 2))
  expect_error(
    whep::as_annual_livestock_water(led_num_id, inv_num_id),
    class = "whep_annual_water_input"
  )
  expect_error(
    whep::as_annual_livestock_water(led_num_id[0L, ], inv_num_id[0L, ]),
    class = "whep_annual_water_input"
  )
})

# backcast_synthetic_n_smil(): consolidated Smil (2001) pre-1961 synthetic N
# backcast (whep#1827, whep#1303). Fully offline with hand-built fixtures.

# Full-world two-polity anchor fixture whose 1961-1965 mean equals Smil's
# linearly interpolated 1961-1965 mean (15.6 Mt N = 15,600,000 t N:
# 1960 anchor 10.5 Mt and 1965 anchor 19.0 Mt give 12.2, 13.9, 15.6, 17.3,
# 19.0 Mt across 1961:1965).
.snb_full_anchor_fixture <- function() {
  tidyr::expand_grid(
    year = 1961L:1965L,
    tibble::tribble(
      ~polity_code,    ~synthetic_n_t,
      "ESP-1800-2025", 3.9e6,
      "FRA-1919-2025", 11.7e6
    )
  ) |>
    dplyr::bind_rows(tibble::tribble(
      ~year, ~polity_code,    ~synthetic_n_t,
      2010L, "ESP-1800-2025", 1.0e6,
      2010L, "FRA-1919-2025", 2.2e6
    ))
}

.snb_smil_expected_yearly <- function() {
  tibble::tibble(year = 1913L:1965L) |>
    dplyr::left_join(
      whep::smil_2001_synthetic_n_global |>
        dplyr::transmute(
          year = as.integer(.data$year),
          global_t = .data$global_kt_n * 1000
        ),
      by = "year"
    ) |>
    whep::fill_linear(global_t, time_col = year)
}

testthat::test_that("backcast_synthetic_n_smil conserves Smil global total across 1913-1960", {
  faostat <- .snb_full_anchor_fixture()
  out <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = 1913L:1960L
  )

  testthat::expect_true(all(out$method_synthetic_n == "smil_2001_backcast"))
  testthat::expect_identical(sort(unique(out$year)), 1913L:1960L)
  testthat::expect_setequal(
    unique(out$polity_code),
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  annual <- out |>
    dplyr::summarise(
      total_t = sum(.data$synthetic_n_t),
      .by = "year"
    ) |>
    dplyr::inner_join(.snb_smil_expected_yearly(), by = "year")

  # Non-vacuous: all 48 years 1913:1960 entered the comparison.
  testthat::expect_identical(nrow(annual), 48L)
  testthat::expect_lt(max(abs(annual$total_t - annual$global_t)), 1e-9)

  # Shares are 1/4 Spain and 3/4 France in every year.
  esp_1950 <- out$synthetic_n_t[
    out$year == 1950L & out$polity_code == "ESP-1800-2025"
  ]
  fra_1950 <- out$synthetic_n_t[
    out$year == 1950L & out$polity_code == "FRA-1919-2025"
  ]
  testthat::expect_equal(esp_1950, 3.7e6 * 0.25, tolerance = 1e-9)
  testthat::expect_equal(fra_1950, 3.7e6 * 0.75, tolerance = 1e-9)
})

testthat::test_that("#1303 divisor fix uses 15.6 Mt Smil window mean (not 19.0 Mt 1965 anchor)", {
  # Spain has 156 t/yr in 1961-1965. With the 1960 Smil anchor included, the
  # 1961-1965 interpolated Smil mean is 15.6 Mt = 15,600,000 t, giving share
  # 1e-5 and 1950 synthetic N = 3,700,000 * 1e-5 = 37 t. Without the 1960
  # anchor (19.0 Mt), it would be 30.38 t (~22% low).
  faostat <- tibble::tibble(
    year = 1961L:1965L,
    polity_code = "ESP-1800-2025",
    synthetic_n_t = 156
  )
  out <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = c(1913L, 1950L, 1960L),
    share_divisor = "smil_window"
  )
  testthat::expect_equal(
    out$synthetic_n_t[match(c(1913L, 1950L, 1960L), out$year)],
    c(7e3, 3.7e6, 10.5e6) * (156 / 15.6e6),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$synthetic_n_t[out$year == 1950L],
    37,
    tolerance = 1e-12
  )
})

testthat::test_that("share_divisor = 'faostat_window' closes exactly to Smil global total", {
  partial <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    1961L, "ESP-1800-2025", 100,
    1962L, "ESP-1800-2025", 100,
    1963L, "ESP-1800-2025", 100,
    1964L, "ESP-1800-2025", 100,
    1965L, "ESP-1800-2025", 100,
    1961L, "FRA-1919-2025", 300,
    1962L, "FRA-1919-2025", 300,
    1963L, "FRA-1919-2025", 300,
    1964L, "FRA-1919-2025", 300,
    1965L, "FRA-1919-2025", 300
  )
  out <- whep::backcast_synthetic_n_smil(
    faostat_synth = partial,
    years = 1913L:1960L,
    share_divisor = "faostat_window"
  )
  annual <- out |>
    dplyr::summarise(total_t = sum(.data$synthetic_n_t), .by = "year") |>
    dplyr::inner_join(.snb_smil_expected_yearly(), by = "year")
  testthat::expect_identical(nrow(annual), 48L)
  testthat::expect_lt(max(abs(annual$total_t - annual$global_t)), 1e-9)
})

testthat::test_that("post-1960 FAOSTAT values stay untouched and pre-1913 returns zero", {
  faostat <- .snb_full_anchor_fixture()
  out <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = c(1900L, 1912L, 1913L, 1950L, 1961L, 2010L)
  )

  pre <- dplyr::filter(out, .data$year < 1913L)
  testthat::expect_identical(nrow(pre), 4L)
  testthat::expect_true(all(pre$synthetic_n_t == 0))
  testthat::expect_true(all(pre$method_synthetic_n == "zero_pre_haber_bosch"))

  smil <- dplyr::filter(out, .data$year >= 1913L, .data$year < 1961L)
  testthat::expect_identical(nrow(smil), 4L)
  testthat::expect_true(all(smil$method_synthetic_n == "smil_2001_backcast"))
  testthat::expect_true(all(smil$synthetic_n_t > 0))

  obs <- dplyr::filter(out, .data$year >= 1961L)
  testthat::expect_true(all(obs$method_synthetic_n == "faostat"))
  expected_obs <- dplyr::filter(faostat, .data$year %in% c(1961L, 2010L)) |>
    dplyr::arrange(.data$year, .data$polity_code)
  testthat::expect_identical(obs$year, expected_obs$year)
  testthat::expect_identical(obs$polity_code, expected_obs$polity_code)
  testthat::expect_equal(
    obs$synthetic_n_t,
    expected_obs$synthetic_n_t,
    tolerance = 0
  )

  # Requesting only <1913 years works without failing.
  pre_only <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = 1900L
  )
  testthat::expect_identical(nrow(pre_only), 2L)
  testthat::expect_true(all(pre_only$synthetic_n_t == 0))
  testthat::expect_true(all(
    pre_only$method_synthetic_n == "zero_pre_haber_bosch"
  ))
})

testthat::test_that("backcast_synthetic_n_smil matches .ryr_smil_backcast bit-for-bit", {
  faostat <- tibble::tribble(
    ~year, ~polity_code,     ~synthetic_n_t,
    1961L, "ESP-1800-2025",  156,
    1962L, "ESP-1800-2025",  156,
    1963L, "ESP-1800-2025",  156,
    1964L, "ESP-1800-2025",  156,
    1965L, "ESP-1800-2025",  156,
    1961L, "F228-1945-1991", 1000,
    1962L, "F228-1945-1991", 1000,
    1963L, "F228-1945-1991", 1000,
    1964L, "F228-1945-1991", 1000,
    1965L, "F228-1945-1991", 1000,
    2010L, "ESP-1800-2025",  1000
  )
  ryr <- whep:::.ryr_smil_backcast(faostat) |>
    dplyr::arrange(.data$year, .data$polity_code)
  snb <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = 1913L:1960L,
    share_divisor = "smil_window"
  ) |>
    dplyr::arrange(.data$year, .data$polity_code)

  testthat::expect_identical(nrow(snb), nrow(ryr))
  testthat::expect_identical(snb$year, ryr$year)
  testthat::expect_identical(snb$polity_code, ryr$polity_code)
  testthat::expect_identical(snb$synthetic_n_t, ryr$synthetic_n_t)
})

testthat::test_that("raw FAOSTAT pin and legacy area_code inputs match native polity_code", {
  raw_pin <- tibble::tibble(
    Year = rep(1961L:1965L, 2L),
    `Area Code` = rep(c(203L, 68L), each = 5L),
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = rep(c(3.9e6, 11.7e6), each = 5L)
  )
  legacy_area <- tibble::tibble(
    year = rep(1961L:1965L, 2L),
    area_code = rep(c(203L, 68L), each = 5L),
    synthetic_n_t = rep(c(3.9e6, 11.7e6), each = 5L)
  )
  native <- .snb_full_anchor_fixture() |>
    dplyr::filter(.data$year <= 1965L)

  out_raw <- whep::backcast_synthetic_n_smil(raw_pin, years = c(1950L, 1961L))
  out_leg <- whep::backcast_synthetic_n_smil(
    legacy_area,
    years = c(1950L, 1961L)
  )
  out_nat <- whep::backcast_synthetic_n_smil(native, years = c(1950L, 1961L))

  testthat::expect_identical(out_raw, out_nat)
  testthat::expect_identical(out_leg, out_nat)
})

testthat::test_that("custom anchor_years interpolates between bracketing Smil anchors", {
  # With anchor_years = 1961:1963, 1965 must still bracket the interpolation
  # (giving 12.2, 13.9, 15.6 Mt -> mean 13.9 Mt, NOT 10.5 Mt flat carry).
  faostat <- tibble::tibble(
    year = 1961L:1963L,
    polity_code = "ESP-1800-2025",
    synthetic_n_t = 13.9e6
  )
  out <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = 1950L,
    anchor_years = 1961L:1963L
  )
  testthat::expect_equal(out$synthetic_n_t, 3.7e6, tolerance = 1e-9)
})

testthat::test_that("backcast_synthetic_n_smil validates arguments and fails loudly on missing anchors", {
  faostat <- .snb_full_anchor_fixture()

  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, years = 1950.5),
    class = "whep_synthetic_n_backcast_years"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, years = integer()),
    class = "whep_synthetic_n_backcast_years"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, years = 1950L, anchor_years = NA),
    class = "whep_synthetic_n_backcast_anchor"
  )
  # Filtered 2010-only FAOSTAT table cannot anchor 1950.
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      dplyr::filter(faostat, .data$year == 2010L),
      years = 1950L
    ),
    class = "whep_synthetic_n_backcast_anchor"
  )
  # Requesting only observed >=1961 works without anchor years.
  obs_only <- whep::backcast_synthetic_n_smil(
    dplyr::filter(faostat, .data$year == 2010L),
    years = 2010L
  )
  testthat::expect_identical(nrow(obs_only), 2L)
  testthat::expect_true(all(obs_only$method_synthetic_n == "faostat"))

  # Invalid smil_global and invalid faostat_synth abort with typed classes.
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      smil_global = tibble::tibble(year = 1913L)
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1913L, 1955L),
        global_kt_n = c(7, 6300)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      tibble::tibble(polity_code = "ESP-1800-2025"),
      years = 1950L
    ),
    class = "whep_synthetic_n_backcast_input"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      share_divisor = "bogus"
    ),
    "share_divisor"
  )
})

testthat::test_that("backcast_synthetic_n_smil example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::backcast_synthetic_n_smil(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "synthetic_n_t",
      "method_synthetic_n"
    )
  )
  testthat::expect_setequal(
    unique(out$method_synthetic_n),
    c("zero_pre_haber_bosch", "smil_2001_backcast", "faostat")
  )
  testthat::expect_false(anyNA(out$reporting_polity_code))
})

testthat::test_that("backcast_synthetic_n_smil handles empty, single-anchor, NA rows, DT immutability, and access", {
  # Empty observed input with observed-only years
  empty_obs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    synthetic_n_t = double()
  )
  out_empty <- whep::backcast_synthetic_n_smil(empty_obs, years = 1970L)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_null(attr(out_empty, ".internal.selfref", exact = TRUE))

  # Single-row smil_global (1 anchor year) and NA/negative rows dropped cleanly
  smil_one <- tibble::tibble(year = 1961L, global_kt_n = 1000)
  fao_na <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    1961L, "ESP-1800-2025", 100000,
    1961L, NA_character_,   50000,
    1961L, "FRA-1919-2025", NA_real_,
    1961L, "DEU-1949-1990", -10
  )
  out_one <- whep::backcast_synthetic_n_smil(
    fao_na,
    years = c(1960L, 1961L),
    smil_global = smil_one,
    anchor_years = 1961L
  )
  testthat::expect_identical(unique(out_one$polity_code), "ESP-1800-2025")
  testthat::expect_equal(
    out_one$synthetic_n_t[out_one$year == 1960L],
    0
  )

  # Caller data.table immutability and zero .internal.selfref leakage
  fao_dt <- data.table::as.data.table(.snb_full_anchor_fixture())
  fao_snap <- data.table::copy(fao_dt)
  out_dt <- whep::backcast_synthetic_n_smil(fao_dt, years = c(1950L, 1961L))
  testthat::expect_identical(fao_dt, fao_snap)
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  data.table::set(fao_dt, i = 1L, j = "synthetic_n_t", value = 1)
  testthat::expect_equal(
    out_dt$synthetic_n_t[
      out_dt$year == 1961L & out_dt$polity_code == "ESP-1800-2025"
    ],
    3.9e6
  )

  # Restricted provenance propagates through backcast_synthetic_n_smil()
  fao_res <- whep::whep_carry_access(
    .snb_full_anchor_fixture(),
    tibble::tibble(data_access = "restricted")
  )
  out_res <- whep::backcast_synthetic_n_smil(fao_res, years = c(1950L, 1961L))
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
})

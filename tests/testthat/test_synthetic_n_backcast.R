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

testthat::test_that("synthetic N backcast obeys scaling, proportionality, unit parity, and non-negativity", {
  fao <- .snb_full_anchor_fixture()
  yrs <- c(1913L, 1930L, 1950L, 1960L)
  base_smil <- whep::backcast_synthetic_n_smil(
    fao,
    years = yrs,
    share_divisor = "smil_window"
  )
  base_fao <- whep::backcast_synthetic_n_smil(
    fao,
    years = yrs,
    share_divisor = "faostat_window"
  )

  # Non-negativity and exact constant polity-to-polity ratio across all years.
  testthat::expect_true(all(base_smil$synthetic_n_t >= 0))
  esp <- base_smil$synthetic_n_t[base_smil$polity_code == "ESP-1800-2025"]
  fra <- base_smil$synthetic_n_t[base_smil$polity_code == "FRA-1919-2025"]
  testthat::expect_equal(fra / esp, rep(3, length(yrs)), tolerance = 1e-12)

  # Scaling FAOSTAT inputs by k scales smil_window linearly, while
  # faostat_window stays strictly invariant (shares re-normalise to 1).
  k <- 2.5
  fao_scaled <- dplyr::mutate(fao, synthetic_n_t = .data$synthetic_n_t * k)
  sc_smil <- whep::backcast_synthetic_n_smil(
    fao_scaled,
    years = yrs,
    share_divisor = "smil_window"
  )
  sc_fao <- whep::backcast_synthetic_n_smil(
    fao_scaled,
    years = yrs,
    share_divisor = "faostat_window"
  )
  testthat::expect_equal(
    sc_smil$synthetic_n_t,
    base_smil$synthetic_n_t * k,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    sc_fao$synthetic_n_t,
    base_fao$synthetic_n_t,
    tolerance = 1e-9
  )

  # Scaling smil_global by c leaves smil_window invariant (numerator and
  # anchor-window denominator both scale by c), while faostat_window scales by c.
  c_scale <- 4
  smil_t <- whep::smil_2001_synthetic_n_global |>
    dplyr::transmute(
      year = .data$year,
      global_t = .data$global_kt_n * 1000 * c_scale
    )
  gs_smil <- whep::backcast_synthetic_n_smil(
    fao,
    years = yrs,
    smil_global = smil_t,
    share_divisor = "smil_window"
  )
  gs_fao <- whep::backcast_synthetic_n_smil(
    fao,
    years = yrs,
    smil_global = smil_t,
    share_divisor = "faostat_window"
  )
  testthat::expect_equal(
    gs_smil$synthetic_n_t,
    base_smil$synthetic_n_t,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    gs_fao$synthetic_n_t,
    base_fao$synthetic_n_t * c_scale,
    tolerance = 1e-9
  )

  # global_t column and unsorted smil_global match global_kt_n bit-for-bit.
  smil_rev <- whep::smil_2001_synthetic_n_global |>
    dplyr::transmute(year = .data$year, global_t = .data$global_kt_n * 1000) |>
    dplyr::arrange(dplyr::desc(.data$year))
  out_rev <- whep::backcast_synthetic_n_smil(
    fao,
    years = yrs,
    smil_global = smil_rev
  )
  testthat::expect_identical(out_rev, base_smil)
})

testthat::test_that("default years = NULL and mocked whep_read_file() work offline", {
  fao <- .snb_full_anchor_fixture()
  out_def <- whep::backcast_synthetic_n_smil(fao)
  expected_yrs <- c(1913L:1965L, 2010L)
  testthat::expect_identical(sort(unique(out_def$year)), expected_yrs)
  # Sorted by (year, polity_code) with unique keys.
  testthat::expect_identical(
    out_def,
    dplyr::arrange(out_def, .data$year, .data$polity_code)
  )
  testthat::expect_false(anyDuplicated(out_def[c("year", "polity_code")]) > 0L)

  # Mocked whep_read_file() exercises the faostat_synth = NULL reader path.
  calls <- new.env(parent = emptyenv())
  calls$aliases <- character()
  raw_pin <- tibble::tibble(
    Year = rep(1961L:1965L, 2L),
    `Area Code` = rep(c(203L, 68L), each = 5L),
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = rep(c(3.9e6, 11.7e6), each = 5L)
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      calls$aliases <- c(calls$aliases, alias)
      raw_pin
    },
    .package = "whep"
  )
  out_mock <- whep::backcast_synthetic_n_smil(years = c(1950L, 1961L))
  out_ref <- whep::backcast_synthetic_n_smil(
    faostat_synth = raw_pin,
    years = c(1950L, 1961L)
  )
  testthat::expect_identical(calls$aliases, "faostat-fertilizer-nutrients")
  testthat::expect_identical(out_mock, out_ref)
})

testthat::test_that("backcast handles duplicates, alt schemas, zero-anchor polities, pre-1913 edge cases, and DT inputs", {
  fao <- .snb_full_anchor_fixture()
  ref <- whep::backcast_synthetic_n_smil(fao, years = c(1950L, 1961L))

  # Duplicate (year, polity_code) rows sum cleanly before anchoring & output.
  fao_split <- dplyr::bind_rows(
    dplyr::mutate(fao, synthetic_n_t = .data$synthetic_n_t * 0.4),
    dplyr::mutate(fao, synthetic_n_t = .data$synthetic_n_t * 0.6)
  )
  testthat::expect_equal(
    whep::backcast_synthetic_n_smil(fao_split, years = c(1950L, 1961L)),
    ref,
    tolerance = 1e-9
  )

  # Alternative schemas: Year/Value, year/n_t, reporting_polity_code.
  fao_yv <- dplyr::rename(fao, Year = "year", Value = "synthetic_n_t")
  fao_nt <- dplyr::rename(fao, n_t = "synthetic_n_t")
  fao_rpc <- dplyr::rename(fao, reporting_polity_code = "polity_code")
  testthat::expect_identical(
    whep::backcast_synthetic_n_smil(fao_yv, years = c(1950L, 1961L)),
    ref
  )
  testthat::expect_identical(
    whep::backcast_synthetic_n_smil(fao_nt, years = c(1950L, 1961L)),
    ref
  )
  testthat::expect_identical(
    whep::backcast_synthetic_n_smil(fao_rpc, years = c(1950L, 1961L)),
    ref
  )

  # Inf and NaN rows drop cleanly on native input; 0-anchor polity stays out of
  # backcast/pre-1913 while keeping its 0 observed row.
  fao_mix <- dplyr::bind_rows(
    fao,
    tibble::tribble(
      ~year, ~polity_code,    ~synthetic_n_t,
      1961L, "ITA-1947-2025", 0,
      1962L, "ITA-1947-2025", 0,
      1961L, "DEU-1949-1990", Inf,
      1961L, "GBR-1922-2025", NaN
    )
  )
  out_mix <- whep::backcast_synthetic_n_smil(
    fao_mix,
    years = c(1900L, 1950L, 1961L)
  )
  testthat::expect_false(
    "ITA-1947-2025" %in% out_mix$polity_code[out_mix$year < 1961L]
  )
  testthat::expect_true(
    "ITA-1947-2025" %in% out_mix$polity_code[out_mix$year == 1961L]
  )
  testthat::expect_false(
    any(c("DEU-1949-1990", "GBR-1922-2025") %in% out_mix$polity_code)
  )

  # Empty input with pre-1913 years or years = NULL (when first_smil == anchor)
  # returns valid 0-row schema with reporting polity metadata.
  emp <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    synthetic_n_t = double()
  )
  out_pre0 <- whep::backcast_synthetic_n_smil(emp, years = 1900L)
  testthat::expect_identical(nrow(out_pre0), 0L)
  testthat::expect_true("reporting_polity_code" %in% names(out_pre0))

  smil_61 <- tibble::tibble(year = 1961L, global_kt_n = 1000)
  out_null0 <- whep::backcast_synthetic_n_smil(
    emp,
    years = NULL,
    smil_global = smil_61,
    anchor_years = 1961L
  )
  testthat::expect_identical(nrow(out_null0), 0L)

  # Pre-1913 only with non-anchor observations falls back to observed polities.
  obs_2010 <- dplyr::filter(fao, .data$year == 2010L)
  pre_fb <- whep::backcast_synthetic_n_smil(obs_2010, years = 1900L)
  testthat::expect_setequal(
    pre_fb$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_true(all(pre_fb$synthetic_n_t == 0))
  testthat::expect_true(all(
    pre_fb$method_synthetic_n == "zero_pre_haber_bosch"
  ))

  # Zero Smil anchor window aborts under smil_window, succeeds under
  # faostat_window.
  smil_z <- tibble::tibble(
    year = c(1913L, 1961L, 1965L),
    global_t = c(100, 0, 0)
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      fao,
      years = 1950L,
      smil_global = smil_z,
      share_divisor = "smil_window"
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  out_fz <- whep::backcast_synthetic_n_smil(
    fao,
    years = 1950L,
    smil_global = smil_z,
    share_divisor = "faostat_window"
  )
  testthat::expect_equal(
    sum(out_fz$synthetic_n_t),
    100 * (11 / 48),
    tolerance = 1e-9
  )

  # data.table raw pin, legacy area_code, and smil_global stay immutable.
  dt_raw <- data.table::data.table(
    Year = 1961L:1965L,
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = 3.9e6
  )
  dt_leg <- data.table::data.table(
    year = 1961L:1965L,
    area_code = 203L,
    synthetic_n_t = 3.9e6
  )
  dt_smil <- data.table::data.table(
    year = c(1913L, 1965L),
    global_kt_n = c(7, 19000)
  )
  snap_raw <- data.table::copy(dt_raw)
  snap_leg <- data.table::copy(dt_leg)
  snap_smil <- data.table::copy(dt_smil)
  out_r <- whep::backcast_synthetic_n_smil(
    dt_raw,
    years = 1950L,
    smil_global = dt_smil
  )
  out_l <- whep::backcast_synthetic_n_smil(
    dt_leg,
    years = 1950L,
    smil_global = dt_smil
  )
  testthat::expect_identical(out_r, out_l)
  testthat::expect_identical(dt_raw, snap_raw)
  testthat::expect_identical(dt_leg, snap_leg)
  testthat::expect_identical(dt_smil, snap_smil)
  testthat::expect_null(attr(out_r, ".internal.selfref", exact = TRUE))
})

testthat::test_that("backcast validates typed error classes and carries restricted access from smil_global and raw pins", {
  fao <- .snb_full_anchor_fixture()

  # Typed input errors
  testthat::expect_error(
    whep::backcast_synthetic_n_smil("not-a-df", years = 1950L),
    class = "whep_synthetic_n_backcast_input"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      tibble::tibble(year = 1961L, polity_code = "ESP-1800-2025"),
      years = 1950L
    ),
    class = "whep_synthetic_n_backcast_input"
  )

  # Typed years / anchor_years errors
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(fao, years = c(1950L, Inf)),
    class = "whep_synthetic_n_backcast_years"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(fao, years = "1950"),
    class = "whep_synthetic_n_backcast_years"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(fao, years = 1950L, anchor_years = 1961.5),
    class = "whep_synthetic_n_backcast_anchor"
  )

  # Typed smil_global errors
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      fao,
      years = 1950L,
      smil_global = tibble::tibble(year = integer(), global_kt_n = numeric())
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      fao,
      years = 1950L,
      smil_global = tibble::tibble(global_kt_n = 100)
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      fao,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1913L, 1913L, 1965L),
        global_kt_n = c(7, 8, 19000)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      fao,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1913L, 1965L),
        global_kt_n = c(-1, 19000)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      fao,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1913L, 1965L),
        global_t = c(7000, Inf)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )

  # Restricted provenance from smil_global and from raw pin
  r_tag <- tibble::tibble(data_access = "restricted")
  r_smil <- whep::whep_carry_access(
    tibble::tibble(year = c(1913L, 1965L), global_t = c(7000, 19e6)),
    r_tag
  )
  out_rsmil <- whep::backcast_synthetic_n_smil(
    fao,
    years = 1950L,
    smil_global = r_smil
  )
  testthat::expect_s3_class(out_rsmil, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_rsmil), "restricted")

  r_raw <- whep::whep_carry_access(
    tibble::tibble(
      Year = 1961L:1965L,
      `Area Code` = 203L,
      Element = "Agricultural Use",
      Item = "Nutrient nitrogen N (total)",
      Value = 3.9e6
    ),
    r_tag
  )
  out_rraw <- whep::backcast_synthetic_n_smil(r_raw, years = c(1950L, 1961L))
  testthat::expect_s3_class(out_rraw, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_rraw), "restricted")
})

testthat::test_that(".snb_check_smil rejects fractional, Inf, out-of-range, and non-numeric years without warnings", {
  fao <- .snb_full_anchor_fixture()
  bad_years <- list(
    c(1913, 1950.5, 1965),
    c(1913, Inf, 1965),
    c(1913, -Inf, 1965),
    c(1913, 1e12, 1965),
    c(1913, NA_real_, 1965),
    c("1913", "1950", "1965")
  )
  for (yrs in bad_years) {
    smil_bad <- tibble::tibble(year = yrs, global_kt_n = c(7, 3700, 19000))
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::backcast_synthetic_n_smil(
          fao,
          years = 1950L,
          smil_global = smil_bad
        ),
        class = "whep_synthetic_n_backcast_smil"
      )
    )
  }

  smil_chr_val <- tibble::tibble(
    year = c(1913L, 1965L),
    global_kt_n = c("7", "bad")
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::backcast_synthetic_n_smil(
        fao,
        years = 1950L,
        smil_global = smil_chr_val
      ),
      class = "whep_synthetic_n_backcast_smil"
    )
  )
})

testthat::test_that("Inf values in raw FAOSTAT pin and polity_code+Element+Item inputs drop cleanly like native input", {
  native_ref <- whep::backcast_synthetic_n_smil(
    tibble::tibble(
      year = c(1961L, 1962L),
      polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
      synthetic_n_t = c(100, Inf)
    ),
    years = c(1950L, 1961L, 1962L)
  )

  # Raw FAOSTAT pin with Inf in a separate year matches native input bit-exact.
  raw_inf <- tibble::tibble(
    Year = c(1961L, 1962L),
    `Area Code` = c(203L, 203L),
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = c(100, Inf)
  )
  out_raw <- whep::backcast_synthetic_n_smil(
    raw_inf,
    years = c(1950L, 1961L, 1962L)
  )
  testthat::expect_true(all(is.finite(out_raw$synthetic_n_t)))
  testthat::expect_identical(out_raw, native_ref)

  # Same-year Inf row must not poison a finite sibling row, and DT stays intact.
  raw_dup_dt <- data.table::data.table(
    Year = c(1961L, 1961L),
    `Area Code` = c(203L, 203L),
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = c(100, Inf)
  )
  snap_dt <- data.table::copy(raw_dup_dt)
  out_dup <- whep::backcast_synthetic_n_smil(
    raw_dup_dt,
    years = c(1950L, 1961L)
  )
  testthat::expect_identical(raw_dup_dt, snap_dt)
  testthat::expect_identical(out_dup, native_ref)

  # polity_code + Element + Item with Value = Inf or synthetic_n_t = Inf.
  pol_el_val <- tibble::tibble(
    year = c(1961L, 1962L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = c(100, Inf)
  )
  pol_el_syn <- dplyr::rename(pol_el_val, synthetic_n_t = "Value")
  testthat::expect_identical(
    whep::backcast_synthetic_n_smil(pol_el_val, years = c(1950L, 1961L, 1962L)),
    native_ref
  )
  testthat::expect_identical(
    whep::backcast_synthetic_n_smil(pol_el_syn, years = c(1950L, 1961L, 1962L)),
    native_ref
  )

  # All-Inf raw pin on observed-only years returns valid 0-row output.
  raw_all_inf <- tibble::tibble(
    Year = 1961L,
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = Inf
  )
  out_empty <- whep::backcast_synthetic_n_smil(raw_all_inf, years = 1961L)
  testthat::expect_identical(nrow(out_empty), 0L)
})

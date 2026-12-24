testthat::test_that(".check_int_yields_pin flags 10x-1000x stretches, seams, bio outliers, and spike-guard inversions (#1657)", {
  # Mirrors verified defects from international-yields 20260325T112220Z-b6167:
  # - Area 33 / item 56 (Canada maize): 1000x-too-low 1948-1959 stretch with a
  #   single right-scale 1952 value (spike-guard false-positive inversion).
  # - Area 156 / item 44 (NZ barley): 10x-too-low 1865-1874 stretch with a
  #   single right-scale 1869 value (spike-guard false-positive inversion).
  # - Area 223 / item 15 (Turkiye wheat): isolated 1940 true-positive spike
  #   (30.4 t/ha among ~0.8 t/ha neighbors matching the 1961-1965 anchor).
  # - Area 106 / item 260 (Italy olives): 300x-too-high 1905-1909 stretch
  #   (>= 100 t/ha dropped on ingest).
  # - Area 225 / item 568 (UAE cantaloupes): anchor itself corrupted at ~0.25
  #   t/ha while peers sit near 16 t/ha (caught by global crop envelope).
  # - Area 44 / item 116 (Colombia potatoes): smooth century-long yield growth
  #   from 1.5 to 11.4 t/ha with no discontinuity (must NOT fail `scale_breaks`).
  yrs_can <- 1948L:1965L
  can_maize <- tibble::tibble(
    area_code = 33L,
    item_code = 56L,
    year = yrs_can,
    yield = c(
      0.0034,
      0.0035,
      0.0031,
      0.0034,
      4.29,
      0.0042,
      0.0037,
      0.0043,
      0.0037,
      0.0039,
      0.0041,
      0.0043,
      4.49,
      4.58,
      4.77,
      4.11,
      5.06,
      5.01
    )
  )

  yrs_nz <- c(1865L:1879L, 1961L:1965L)
  nz_barley <- tibble::tibble(
    area_code = 156L,
    item_code = 44L,
    year = yrs_nz,
    yield = c(
      0.15,
      0.16,
      0.16,
      0.16,
      1.81,
      0.15,
      0.14,
      0.12,
      0.17,
      0.18,
      2.28,
      1.78,
      1.62,
      1.45,
      1.55,
      2.92,
      2.59,
      2.69,
      3.44,
      3.01
    )
  )

  yrs_tur <- c(1935L:1945L, 1961L:1965L)
  tur_wheat <- tibble::tibble(
    area_code = 223L,
    item_code = 15L,
    year = yrs_tur,
    yield = c(
      0.74,
      0.89,
      0.89,
      0.89,
      0.78,
      30.38,
      0.63,
      0.78,
      0.80,
      0.67,
      0.75,
      0.91,
      1.08,
      1.27,
      1.05,
      1.07
    )
  )

  yrs_ita <- c(1905L:1914L, 1961L:1965L)
  ita_olives <- tibble::tibble(
    area_code = 106L,
    item_code = 260L,
    year = yrs_ita,
    yield = c(
      650,
      688,
      701,
      653,
      728,
      1.03,
      1.51,
      0.69,
      1.11,
      1.21,
      1.83,
      1.39,
      2.33,
      1.52,
      1.80
    )
  )

  # Global melon peers (item 568) define a realistic post-1960 crop envelope
  # (~15-20 t/ha) so UAE's anchor-corrupted 0.12-0.27 t/ha series triggers
  # `bio_outliers` even though its ratio_to_anchor is ~0.5x.
  melon_peers <- tibble::tibble(
    area_code = rep(1L:20L, each = 5L),
    item_code = 568L,
    year = rep(1961L:1965L, times = 20L),
    yield = seq(12, 24, length.out = 100L)
  )
  uae_melons <- tibble::tibble(
    area_code = 225L,
    item_code = 568L,
    year = 1955L:1965L,
    yield = c(
      0.12,
      0.13,
      0.14,
      0.15,
      0.16,
      0.17,
      0.24,
      0.26,
      0.25,
      0.27,
      0.27
    )
  )

  # Smooth secular yield growth (no jump, inside biological envelope).
  smooth_pot <- tibble::tibble(
    area_code = 44L,
    item_code = 116L,
    year = 1850L:1965L,
    yield = 1.4 * (11.5 / 1.4)^((seq_along(1850L:1965L) - 1) / 115)
  )
  pot_peers <- tibble::tibble(
    area_code = rep(50L:69L, each = 5L),
    item_code = 116L,
    year = rep(1961L:1965L, times = 20L),
    yield = seq(8, 22, length.out = 100L)
  )

  fixture <- dplyr::bind_rows(
    can_maize,
    nz_barley,
    tur_wheat,
    ita_olives,
    melon_peers,
    uae_melons,
    smooth_pot,
    pot_peers
  )

  res <- whep:::.check_int_yields_pin(fixture)

  testthat::expect_false(res$ok)

  # 1. Sustained power-of-10 scale breaks catch Canada maize, NZ barley, and
  #    Italy olives while keeping smooth Colombia potatoes out of scale_breaks.
  sb_keys <- paste(
    res$scale_breaks$area_code,
    res$scale_breaks$item_code,
    sep = "/"
  )
  testthat::expect_true(all(c("33/56", "156/44", "106/260") %in% sb_keys))
  testthat::expect_false("44/116" %in% sb_keys)

  can_sb <- dplyr::filter(
    res$scale_breaks,
    .data$area_code == 33L,
    .data$item_code == 56L
  )
  testthat::expect_equal(nrow(can_sb), 1L)
  testthat::expect_equal(can_sb$stretch_class, "pow10_scale_break")
  testthat::expect_equal(can_sb$nearest_pow10, 1000)
  testthat::expect_equal(can_sb$bridged_years, "1952")

  nz_sb <- dplyr::filter(
    res$scale_breaks,
    .data$area_code == 156L,
    .data$item_code == 44L
  )
  testthat::expect_equal(nrow(nz_sb), 1L)
  testthat::expect_equal(nz_sb$stretch_class, "pow10_scale_break")
  testthat::expect_equal(nz_sb$nearest_pow10, 10)
  testthat::expect_equal(nz_sb$bridged_years, "1869")

  # Smooth secular trend appears in `sustained_stretches` as its own class.
  pot_st <- dplyr::filter(
    res$sustained_stretches,
    .data$area_code == 44L,
    .data$item_code == 116L
  )
  testthat::expect_equal(nrow(pot_st), 1L)
  testthat::expect_equal(pot_st$stretch_class, "smooth_secular_trend")

  # 2. Persistent seams catch 1960 (Canada maize), 1875 (NZ barley), and 1910
  #    (Italy olives), and do NOT misclassify Turkiye's 1-year 1940 spike as a
  #    persistent seam.
  seam_keys <- paste(
    res$persistent_seams$area_code,
    res$persistent_seams$item_code,
    res$persistent_seams$seam_year,
    sep = "/"
  )
  testthat::expect_true(all(
    c("33/56/1960", "156/44/1875", "106/260/1910") %in% seam_keys
  ))
  testthat::expect_false(any(res$persistent_seams$area_code == 223L))

  # 3. Biological envelope catches UAE cantaloupes (corrupted 1961-1965 anchor).
  testthat::expect_true(any(
    res$bio_outliers$area_code == 225L &
      res$bio_outliers$item_code == 568L &
      res$bio_outliers$side == "bio_low"
  ))

  # 4. Spike-guard audit distinguishes the 2 false-positive inversions (Canada
  #    maize 1952, NZ barley 1869) from the 1 true-positive spike (Turkiye 1940).
  inv_keys <- paste(
    res$spike_inversions$area_code,
    res$spike_inversions$item_code,
    res$spike_inversions$year,
    sep = "/"
  )
  testthat::expect_setequal(inv_keys, c("33/56/1952", "156/44/1869"))

  tur_sp <- dplyr::filter(
    res$spike_guard_audit,
    .data$area_code == 223L,
    .data$item_code == 15L,
    .data$year == 1940L
  )
  testthat::expect_equal(nrow(tur_sp), 1L)
  testthat::expect_equal(tur_sp$verdict, "true_positive_spike")

  # 5. Dropped >= 100 t/ha audit flags Italy olives as a scale break.
  ita_drop <- dplyr::filter(
    res$dropped_high_yield,
    .data$area_code == 106L,
    .data$item_code == 260L
  )
  testthat::expect_equal(nrow(ita_drop), 1L)
  testthat::expect_true(ita_drop$is_scale_break)
})

testthat::test_that(".check_int_yields_pin passes on repaired yields and handles legitimate high-yield crops, empty inputs, and validation errors (#1657)", {
  # Repaired series: Canada maize rescaled x1000, NZ barley rescaled x10, plus
  # legitimate high-yield mushrooms (>= 100 t/ha matching its 1961-1965 anchor).
  repaired <- dplyr::bind_rows(
    tibble::tibble(
      area_code = 33L,
      item_code = 56L,
      year = 1948L:1965L,
      yield = seq(3.4, 5.0, length.out = 18L)
    ),
    tibble::tibble(
      area_code = 156L,
      item_code = 44L,
      year = 1865L:1965L,
      yield = seq(1.5, 3.0, length.out = 101L)
    ),
    tibble::tibble(
      area_code = 150L,
      item_code = 449L,
      year = 1950L:1965L,
      yield = seq(900, 1300, length.out = 16L)
    )
  )

  res_ok <- whep:::.check_int_yields_pin(repaired)
  testthat::expect_true(res_ok$ok)
  testthat::expect_equal(nrow(res_ok$scale_breaks), 0L)
  testthat::expect_equal(nrow(res_ok$persistent_seams), 0L)
  testthat::expect_equal(nrow(res_ok$bio_outliers), 0L)
  testthat::expect_equal(nrow(res_ok$spike_inversions), 0L)

  # Legitimate high-yield mushrooms appear in dropped_high_yield without a
  # scale-break flag.
  mush <- dplyr::filter(
    res_ok$dropped_high_yield,
    .data$area_code == 150L,
    .data$item_code == 449L
  )
  testthat::expect_equal(nrow(mush), 1L)
  testthat::expect_false(mush$is_scale_break)

  # Empty / all-zero input returns a valid empty diagnostic structure.
  empty_in <- tibble::tibble(
    year = c(1950L, 1961L),
    area_code = c(1L, 1L),
    item_code = c(15L, 15L),
    yield = c(0, NA_real_)
  )
  res_empty <- whep:::.check_int_yields_pin(empty_in)
  testthat::expect_true(res_empty$ok)
  testthat::expect_equal(nrow(res_empty$scale_breaks), 0L)

  # Validation aborts cleanly on bad inputs and unknown threshold names.
  testthat::expect_error(
    whep:::.check_int_yields_pin(list(year = 1950L)),
    "data frame"
  )
  testthat::expect_error(
    whep:::.check_int_yields_pin(tibble::tibble(year = 1950L)),
    "international_yields"
  )
  testthat::expect_error(
    whep:::.check_int_yields_pin(repaired, thresholds = list(bogus = 1)),
    "Unknown threshold"
  )
  testthat::expect_error(
    whep:::.check_int_yields_pin(repaired, thresholds = 5),
    "named list"
  )
})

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

# ---- diagnose_int_yield_seam_jumps() tests (whep#1544) ----------------------

.make_cane_seam_fixture <- function() {
  tibble::tribble(
    ~polity_code,       ~item_prod_code, ~year, ~yield, ~ha,
    # India (100/156): 1948-1949 ~31-32.5, drops 0.325x in 1950, jumps 2.767x in 1960
    "IND-1949-2025",    156L,            1948L, 30.99,  2180000,
    "IND-1949-2025",    156L,            1949L, 32.52,  2200000,
    "IND-1949-2025",    156L,            1950L, 10.56,  2220000,
    "IND-1949-2025",    156L,            1955L, 14.32,  2328987,
    "IND-1949-2025",    156L,            1956L, 15.65,  2345698,
    "IND-1949-2025",    156L,            1957L, 16.47,  2362482,
    "IND-1949-2025",    156L,            1958L, 16.51,  2379219,
    "IND-1949-2025",    156L,            1959L, 16.15,  2395977,
    "IND-1949-2025",    156L,            1960L, 44.69,  2412762,
    "IND-1949-2025",    156L,            1961L, 45.59,  2413000,
    "IND-1949-2025",    156L,            1962L, 42.33,  2456000,
    # Pakistan (165/156): jumps 6.259x in 1960, no opposite internal break
    "PAK-WP-1949-1971", 156L,            1955L, 2.15,   350000,
    "PAK-WP-1949-1971", 156L,            1956L, 2.95,   355000,
    "PAK-WP-1949-1971", 156L,            1957L, 3.12,   360000,
    "PAK-WP-1949-1971", 156L,            1958L, 4.47,   366000,
    "PAK-WP-1949-1971", 156L,            1959L, 4.70,   372000,
    "PAK-WP-1949-1971", 156L,            1960L, 29.40,  380000,
    "PAK-WP-1949-1971", 156L,            1961L, 29.99,  388100,
    "PAK-WP-1949-1971", 156L,            1962L, 32.31,  444300,
    # Myanmar (28/156): jumps 4.641x in 1960
    "MMR-1885-2025",    156L,            1955L, 3.47,   25000,
    "MMR-1885-2025",    156L,            1956L, 6.08,   25500,
    "MMR-1885-2025",    156L,            1957L, 8.29,   26000,
    "MMR-1885-2025",    156L,            1958L, 6.69,   26400,
    "MMR-1885-2025",    156L,            1959L, 6.33,   26800,
    "MMR-1885-2025",    156L,            1960L, 29.39,  27000,
    "MMR-1885-2025",    156L,            1961L, 29.98,  27093,
    "MMR-1885-2025",    156L,            1962L, 31.37,  34720
  )
}

testthat::test_that("diagnose_int_yield_seam_jumps detects 1960 cane basis jumps and internal reversals (#1544)", {
  cane <- .make_cane_seam_fixture()

  res <- whep::diagnose_int_yield_seam_jumps(cane)

  testthat::expect_equal(nrow(res$events), 3L)
  testthat::expect_identical(
    res$events$polity_code,
    c("PAK-WP-1949-1971", "MMR-1885-2025", "IND-1949-2025")
  )
  testthat::expect_true(all(res$events$seam_year == 1960L))
  testthat::expect_true(all(res$events$direction == "up"))
  testthat::expect_true(all(res$events$jump_class == "persistent_step_up"))
  testthat::expect_true(all(!res$events$is_near_pow10))

  ind_ev <- dplyr::filter(res$events, .data$polity_code == "IND-1949-2025")
  testthat::expect_equal(ind_ev$step_ratio, 44.69 / 16.15, tolerance = 1e-4)
  testthat::expect_equal(ind_ev$post_anchor, 44.69)
  testthat::expect_equal(ind_ev$pre_median, 16.15)
  testthat::expect_equal(
    ind_ev$pre_to_post_ratio,
    16.15 / 44.69,
    tolerance = 1e-4
  )
  testthat::expect_true(ind_ev$has_internal_reversal)
  testthat::expect_identical(ind_ev$internal_break_year, 1950L)
  testthat::expect_gt(ind_ev$max_yield_rebased, 85)

  pak_ev <- dplyr::filter(res$events, .data$polity_code == "PAK-WP-1949-1971")
  testthat::expect_equal(pak_ev$step_ratio, 29.40 / 4.70, tolerance = 1e-4)
  testthat::expect_equal(pak_ev$post_anchor, 29.99)
  testthat::expect_equal(pak_ev$rebase_factor, 29.99 / 4.70, tolerance = 1e-4)
  testthat::expect_false(pak_ev$has_internal_reversal)
  testthat::expect_true(is.na(pak_ev$internal_break_year))

  # Policy 18 default: legacy leaves every yield and production untouched
  testthat::expect_equal(res$rows$yield_adjusted, res$rows$yield_legacy)
  testthat::expect_false(any(res$rows$adjusted))
  testthat::expect_identical(unique(res$rows$method_int_yield_seam), "legacy")
  testthat::expect_equal(res$summary$delta_pre_prod_t, 0)
  testthat::expect_equal(res$summary$pre_prod_ratio, 1)
  testthat::expect_equal(res$summary$n_events_internal_rev, 1L)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(
    res$events,
    c("polity_code", "seam_year", "step_ratio", "rebase_factor", "jump_class")
  )
  pointblank::expect_col_vals_in_set(
    res$treatment_comparison,
    "treatment",
    c("legacy", "flag_only", "rebase_to_post1960")
  )
})

testthat::test_that("diagnose_int_yield_seam_jumps compares legacy, flag_only, and rebase_to_post1960 cleanly (#1544)", {
  cane <- .make_cane_seam_fixture()

  res_leg <- whep::diagnose_int_yield_seam_jumps(cane, treatment = "legacy")
  res_flg <- whep::diagnose_int_yield_seam_jumps(cane, treatment = "flag_only")
  res_reb <- whep::diagnose_int_yield_seam_jumps(
    cane,
    treatment = "rebase_to_post1960"
  )

  # flag_only preserves yields identically to legacy while stamping provenance
  testthat::expect_equal(res_flg$rows$yield_adjusted, res_leg$rows$yield_legacy)
  testthat::expect_false(any(res_flg$rows$adjusted))
  testthat::expect_identical(
    unique(res_flg$rows$method_int_yield_seam),
    "flag_only"
  )

  # rebase_to_post1960 rescales pre-seam rows only, preserves relative growth,
  # and lands seam_year - 1 exactly on post_anchor (1960-1962 median)
  pak_rows <- dplyr::filter(
    res_reb$rows,
    .data$polity_code == "PAK-WP-1949-1971"
  )
  pak_pre <- dplyr::filter(pak_rows, .data$year < 1960L)
  pak_post <- dplyr::filter(pak_rows, .data$year >= 1960L)

  testthat::expect_true(all(pak_pre$adjusted))
  testthat::expect_false(any(pak_post$adjusted))
  testthat::expect_equal(pak_post$yield_adjusted, pak_post$yield_legacy)
  testthat::expect_equal(
    pak_pre$yield_adjusted[pak_pre$year == 1959L],
    29.99,
    tolerance = 1e-6
  )
  leg_growth <- pak_pre$yield_legacy[-1L] / pak_pre$yield_legacy[-nrow(pak_pre)]
  adj_growth <- pak_pre$yield_adjusted[-1L] /
    pak_pre$yield_adjusted[-nrow(pak_pre)]
  testthat::expect_equal(adj_growth, leg_growth, tolerance = 1e-10)
  testthat::expect_identical(
    unique(res_reb$rows$method_int_yield_seam),
    "rebase_to_post1960"
  )

  # treatment_comparison matches individual treatment runs identically
  cmp <- res_leg$treatment_comparison
  testthat::expect_identical(
    cmp$treatment,
    c("legacy", "flag_only", "rebase_to_post1960")
  )
  testthat::expect_equal(cmp$delta_pre_prod_t[cmp$treatment == "legacy"], 0)
  testthat::expect_equal(cmp$delta_pre_prod_t[cmp$treatment == "flag_only"], 0)
  testthat::expect_equal(
    cmp$delta_pre_prod_t[cmp$treatment == "rebase_to_post1960"],
    res_reb$summary$delta_pre_prod_t
  )
  testthat::expect_equal(
    cmp$pre_prod_ratio[cmp$treatment == "rebase_to_post1960"],
    res_reb$summary$pre_prod_ratio
  )
  testthat::expect_gt(
    cmp$pre_prod_ratio[cmp$treatment == "rebase_to_post1960"],
    2.7
  )
})

testthat::test_that("diagnose_int_yield_seam_jumps detects downward jumps, 1961 seams, pow10 breaks, and rejects false positives (#1544)", {
  # Mix of:
  # - China cane (41/156): downward 1960 jump (54.8 -> 22.2)
  # - Mauritius cane (137/156): downward 1960 jump with >= 100 t/ha pre-1960
  # - Paraguay cane (169/156): upward 1961 seam jump (14.13 -> 29.00)
  # - Canada maize (33/56): 1000x pow10_scale_break at 1960
  # - Flat series (France wheat): must NOT flag
  # - Smooth secular growth (Colombia potatoes): must NOT flag
  # - Transient 1-year 1960 dip (Uruguay sorghum): must NOT flag
  mixed <- dplyr::bind_rows(
    tibble::tibble(
      area_code = 41L,
      item_code = 156L,
      year = seq.int(1955L, 1962L),
      yield = c(53.0, 54.0, 52.0, 46.2, 54.8, 22.2, 22.6, 22.4)
    ),
    tibble::tibble(
      area_code = 137L,
      item_code = 156L,
      year = seq.int(1955L, 1962L),
      yield = c(148.0, 155.0, 152.0, 145.2, 156.2, 61.3, 62.5, 56.5)
    ),
    tibble::tibble(
      area_code = 169L,
      item_code = 156L,
      year = seq.int(1956L, 1963L),
      yield = c(12.2, 14.2, 19.6, 22.0, 14.13, 29.0, 30.0, 30.4)
    ),
    tibble::tibble(
      area_code = 33L,
      item_code = 56L,
      year = seq.int(1955L, 1962L),
      yield = c(0.0043, 0.0037, 0.0039, 0.0041, 0.0043, 4.49, 4.58, 4.77)
    ),
    tibble::tibble(
      area_code = 68L,
      item_code = 15L,
      year = seq.int(1955L, 1963L),
      yield = c(2.2, 2.3, 2.25, 2.4, 2.35, 2.5, 2.45, 2.6, 2.55)
    ),
    tibble::tibble(
      area_code = 44L,
      item_code = 116L,
      year = seq.int(1850L, 1965L),
      yield = 1.4 * (11.5 / 1.4)^((seq_len(116L) - 1) / 115)
    ),
    tibble::tibble(
      area_code = 234L,
      item_code = 83L,
      year = seq.int(1955L, 1963L),
      yield = c(1.0, 1.1, 1.2, 1.8, 2.20, 0.64, 2.00, 1.50, 1.40)
    )
  )

  res <- whep::diagnose_int_yield_seam_jumps(mixed)
  ev <- res$events

  testthat::expect_equal(nrow(ev), 4L)
  testthat::expect_setequal(ev$area_code, c(33L, 41L, 137L, 169L))
  # Flat, gradual, and transient 1-year dip stay unflagged
  testthat::expect_false(any(ev$area_code %in% c(68L, 44L, 234L)))

  can_ev <- dplyr::filter(ev, .data$area_code == 33L)
  testthat::expect_identical(can_ev$jump_class, "pow10_scale_break")
  testthat::expect_true(can_ev$is_near_pow10)
  testthat::expect_equal(can_ev$nearest_pow10, 1000)

  pry_ev <- dplyr::filter(ev, .data$area_code == 169L)
  testthat::expect_identical(pry_ev$seam_year, 1961L)
  testthat::expect_identical(pry_ev$direction, "up")
  testthat::expect_identical(pry_ev$jump_class, "persistent_step_up")

  chn_ev <- dplyr::filter(ev, .data$area_code == 41L)
  testthat::expect_identical(chn_ev$direction, "down")
  testthat::expect_identical(chn_ev$jump_class, "persistent_step_down")

  # Direction filtering isolates up vs down
  res_up <- whep::diagnose_int_yield_seam_jumps(mixed, direction = "up")
  res_dn <- whep::diagnose_int_yield_seam_jumps(mixed, direction = "down")
  testthat::expect_setequal(res_up$events$area_code, c(33L, 169L))
  testthat::expect_setequal(res_dn$events$area_code, c(41L, 137L))

  # yield_cap = 100 mirrors .read_int_yields() and drops Mauritius pre-1960
  res_cap <- whep::diagnose_int_yield_seam_jumps(
    mixed,
    thresholds = list(yield_cap = 100)
  )
  testthat::expect_false(137L %in% res_cap$events$area_code)
  testthat::expect_setequal(res_cap$events$area_code, c(33L, 41L, 169L))
})

testthat::test_that("diagnose_int_yield_seam_jumps handles separate harvested_area, missing windows, duplicates, empty inputs, and errors (#1544)", {
  # Separate harvested_area table on legacy area_code + item_code
  raw_y <- tibble::tibble(
    area_code = c(100L, 100L, 100L, 100L, 100L, 100L, 100L),
    item_code = 156L,
    year = c(1958L, 1958L, 1959L, 1960L, 1961L, 1962L, 1957L),
    yield = c(16.0, 17.0, 16.0, 48.0, 48.0, 48.0, 16.0)
  )
  ha_tbl <- tibble::tibble(
    area_code = 100L,
    item_code = 156L,
    year = seq.int(1957L, 1962L),
    ha = rep(1000, 6L)
  )
  res_ha <- whep::diagnose_int_yield_seam_jumps(
    raw_y,
    harvested_area = ha_tbl,
    treatment = "rebase_to_post1960"
  )
  testthat::expect_equal(nrow(res_ha$events), 1L)
  # Duplicate 1958 averaged to 16.5; rebase_factor = 48 / 16 = 3
  testthat::expect_equal(res_ha$events$rebase_factor, 3)
  testthat::expect_equal(
    res_ha$events$pre_prod_legacy_t,
    1000 * (16.0 + 16.5 + 16.0)
  )
  testthat::expect_equal(
    res_ha$events$pre_prod_rebased_t,
    3 * 1000 * (16.0 + 16.5 + 16.0)
  )
  testthat::expect_equal(res_ha$events$implied_prod_ratio, 3)
  # Without ha, production columns are NA while implied_prod_ratio == rebase_factor
  res_no_ha <- whep::diagnose_int_yield_seam_jumps(raw_y)
  testthat::expect_true(is.na(res_no_ha$events$pre_prod_legacy_t))
  testthat::expect_equal(res_no_ha$events$implied_prod_ratio, 3)

  # Missing pre/post window observations produce zero events without crashing
  sparse <- tibble::tribble(
    ~polity_code,       ~item_prod_code, ~year, ~yield,
    "IND-1949-2025",    156L,            1959L, 16.0,
    "IND-1949-2025",    156L,            1960L, 45.0,
    "PAK-WP-1949-1971", 156L,            1958L, 4.0,
    "PAK-WP-1949-1971", 156L,            1959L, 4.5,
    "MMR-1885-2025",    156L,            1960L, 29.4,
    "MMR-1885-2025",    156L,            1961L, 30.0
  )
  res_sparse <- whep::diagnose_int_yield_seam_jumps(sparse)
  testthat::expect_equal(nrow(res_sparse$events), 0L)
  testthat::expect_equal(res_sparse$summary$n_series_scanned, 3L)

  # reporting_polity_code column and multi-seam collision (largest min_fold wins)
  rep_pol <- tibble::tribble(
    ~reporting_polity_code, ~item_prod_code, ~year, ~yield,
    "ARG-1902-2025",        667L,            1955L, 0.10,
    "ARG-1902-2025",        667L,            1956L, 0.10,
    "ARG-1902-2025",        667L,            1957L, 0.10,
    "ARG-1902-2025",        667L,            1958L, 0.10,
    "ARG-1902-2025",        667L,            1959L, 0.10,
    "ARG-1902-2025",        667L,            1960L, 0.25,
    "ARG-1902-2025",        667L,            1961L, 1.00,
    "ARG-1902-2025",        667L,            1962L, 1.00,
    "ARG-1902-2025",        667L,            1963L, 1.00
  )
  res_col <- whep::diagnose_int_yield_seam_jumps(rep_pol)
  testthat::expect_equal(nrow(res_col$events), 1L)
  testthat::expect_identical(res_col$events$polity_code, "ARG-1902-2025")
  testthat::expect_identical(res_col$events$seam_year, 1961L)

  # Empty / non-positive input returns clean zero-row structure
  empty_in <- tibble::tibble(
    polity_code = c("IND-1949-2025", "IND-1949-2025"),
    item_prod_code = c(156L, 156L),
    year = c(1959L, 1960L),
    yield = c(0, NA_real_)
  )
  res_empty <- whep::diagnose_int_yield_seam_jumps(empty_in)
  testthat::expect_equal(nrow(res_empty$events), 0L)
  testthat::expect_equal(nrow(res_empty$rows), 0L)
  testthat::expect_equal(nrow(res_empty$treatment_comparison), 3L)
  testthat::expect_equal(res_empty$summary$n_series_scanned, 0L)

  # Invalid inputs and thresholds abort with classed errors
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(list(year = 1960L)),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(tibble::tibble(year = 1960L)),
    class = "whep_iys_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      tibble::tibble(year = 1960L, yield = 10, polity_code = "IND-1949-2025")
    ),
    class = "whep_iys_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      tibble::tibble(year = 1960L, yield = 10, item_prod_code = 156L)
    ),
    class = "whep_iys_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(raw_y, harvested_area = 1),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      harvested_area = tibble::tibble(year = 1960L)
    ),
    class = "whep_iys_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(raw_y, treatment = "bogus"),
    "must be one of"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(raw_y, direction = "sideways"),
    "must be one of"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(raw_y, thresholds = 5),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(raw_y, thresholds = list(1960L)),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(raw_y, thresholds = list(bogus = 1)),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      thresholds = list(step_ratio = 1)
    ),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      thresholds = list(seam_years = integer())
    ),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      harvested_area = tibble::tibble(year = 1960L, ha = 100, area_code = 100L)
    ),
    class = "whep_iys_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      harvested_area = tibble::tibble(year = 1960L, ha = 100, item_code = 156L)
    ),
    class = "whep_iys_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      thresholds = list(window_ratio = 0.5)
    ),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      thresholds = list(pre_window = 0L)
    ),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      thresholds = list(pow10_dex_tol = 0)
    ),
    class = "whep_iys_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_int_yield_seam_jumps(
      raw_y,
      thresholds = list(yield_cap = -5)
    ),
    class = "whep_iys_invalid_arg"
  )
})

testthat::test_that("diagnose_int_yield_seam_jumps preserves whep_restricted_tbl provenance (#1544)", {
  cane <- .make_cane_seam_fixture()
  cane_no_ha <- cane[, c("polity_code", "item_prod_code", "year", "yield")]
  ha_tbl <- cane[, c("polity_code", "item_prod_code", "year", "ha")]

  # Public inputs stay unmarked
  res_pub <- whep::diagnose_int_yield_seam_jumps(cane)
  for (nm in names(res_pub)) {
    testthat::expect_identical(whep::whep_data_access(res_pub[[nm]]), "unknown")
  }

  # Restricted `data` propagates to all 4 output tibbles and blocks publish
  restricted_cane <- whep:::.mark_access(cane, "restricted")
  res_r1 <- whep::diagnose_int_yield_seam_jumps(restricted_cane)
  for (nm in names(res_r1)) {
    testthat::expect_s3_class(res_r1[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(res_r1[[nm]]),
      "restricted"
    )
    testthat::expect_error(
      whep::whep_assert_publishable(res_r1[[nm]]),
      class = "whep_restricted_publish"
    )
  }

  # Restricted `harvested_area` also propagates provenance
  restricted_ha <- whep:::.mark_access(ha_tbl, "restricted")
  res_r2 <- whep::diagnose_int_yield_seam_jumps(
    cane_no_ha,
    harvested_area = restricted_ha
  )
  for (nm in names(res_r2)) {
    testthat::expect_s3_class(res_r2[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(res_r2[[nm]]),
      "restricted"
    )
  }

  # Restricted empty input also propagates provenance
  empty_r <- whep:::.mark_access(cane[0L, ], "restricted")
  res_re <- whep::diagnose_int_yield_seam_jumps(empty_r)
  for (nm in names(res_re)) {
    testthat::expect_s3_class(res_re[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(res_re[[nm]]),
      "restricted"
    )
  }
})

testthat::test_that(".iyd helpers enforce pow10 symmetry, jump bounds, and threshold overrides", {
  # Invalid / non-positive / non-finite ratios return NA info and FALSE.
  for (bad_r in c(0, -10, NA_real_, Inf, -Inf, NaN)) {
    info <- whep:::.iyd_pow10_info(bad_r, 0.18)
    testthat::expect_true(is.na(info$nearest))
    testthat::expect_true(is.na(info$dex_err))
    testthat::expect_false(info$is_pow10)
  }

  # Unit ratio has k = 0 -> is_pow10 must be FALSE even though dex_err == 0.
  u_info <- whep:::.iyd_pow10_info(1, 0.18)
  testthat::expect_equal(u_info$nearest, 1)
  testthat::expect_equal(u_info$dex_err, 0)
  testthat::expect_false(u_info$is_pow10)

  # Reciprocal symmetry invariant across scales.
  for (r in c(2, 10, 14.5, 100, 1000)) {
    fwd <- whep:::.iyd_pow10_info(r, 0.18)
    rev <- whep:::.iyd_pow10_info(1 / r, 0.18)
    testthat::expect_equal(fwd$nearest, rev$nearest)
    testthat::expect_equal(fwd$dex_err, rev$dex_err, tolerance = 1e-12)
    testthat::expect_identical(fwd$is_pow10, rev$is_pow10)
  }

  # Exact dex tolerance boundary around 10^1.
  testthat::expect_true(whep:::.iyd_pow10_info(10^1.17, 0.18)$is_pow10)
  testthat::expect_false(whep:::.iyd_pow10_info(10^1.19, 0.18)$is_pow10)

  # Consecutive jump helper handles < 2 rows, non-consecutive years, and both signs.
  testthat::expect_equal(whep:::.iyd_max_consec_jump(integer(), numeric()), 1)
  testthat::expect_equal(whep:::.iyd_max_consec_jump(1950L, 5), 1)
  testthat::expect_equal(
    whep:::.iyd_max_consec_jump(c(1950L, 1952L, 1955L), c(1, 50, 0.5)),
    1
  )
  testthat::expect_equal(
    whep:::.iyd_max_consec_jump(c(1950L, 1951L, 1952L), c(4, 1, 2)),
    4
  )

  # Valid threshold overrides merge cleanly without disturbing other defaults.
  thr <- whep:::.iyd_thresholds(list(step_ratio = 4, min_stretch_len = 3L))
  testthat::expect_equal(thr$step_ratio, 4)
  testthat::expect_identical(thr$min_stretch_len, 3L)
  testthat::expect_equal(thr$low_ratio, 0.2)
  testthat::expect_equal(thr$yield_cap, 100)
})

testthat::test_that(".check_int_yields_pin classifies every stretch class and splits gaps accurately", {
  # 1. pow10_scale_break WITHOUT a consecutive seam (gap 1951-1960, 100x low)
  p10_gap <- tibble::tibble(
    area_code = 10L,
    item_code = 15L,
    year = c(seq.int(1945L, 1950L), seq.int(1961L, 1965L)),
    yield = c(rep(0.02, 6L), rep(2.0, 5L))
  )

  # 2. discontinuous_scale_break via high side with NO seam (gap 1951-1960, 6x high)
  hi_gap <- tibble::tibble(
    area_code = 11L,
    item_code = 15L,
    year = c(seq.int(1945L, 1950L), seq.int(1961L, 1965L)),
    yield = c(rep(12.0, 6L), rep(2.0, 5L))
  )

  # 3. discontinuous_scale_break via non-pow10 persistent seam (5.5x step,
  #    dex_err = |log10(5.5) - 1| = 0.26 > 0.18)
  non_p10_seam <- tibble::tibble(
    area_code = 12L,
    item_code = 15L,
    year = seq.int(1955L, 1965L),
    yield = c(rep(1.0, 5L), rep(5.5, 6L))
  )

  # 4. discontinuous_scale_break via edge jump >= step_ratio without persistent seam
  edge_jump <- tibble::tibble(
    area_code = 13L,
    item_code = 15L,
    year = c(seq.int(1950L, 1953L), 1954L, seq.int(1961L, 1965L)),
    yield = c(0.3, 0.3, 0.3, 0.3, 1.5, rep(2.0, 5L))
  )

  # 5. bio_scale_outlier: smooth low stretch (no seam, max_jump < 3) below
  #    bio_low_mult * crop_p50 while peers sit at 20 t/ha
  bio_low_smooth <- tibble::tibble(
    area_code = 14L,
    item_code = 568L,
    year = seq.int(1955L, 1965L),
    yield = c(0.10, 0.12, 0.14, 0.16, 0.20, 0.40, rep(0.80, 5L))
  )
  peers_568 <- tibble::tibble(
    area_code = rep(seq.int(100L, 109L), each = 5L),
    item_code = 568L,
    year = rep(seq.int(1961L, 1965L), times = 10L),
    yield = rep(20.0, 50L)
  )

  # 6. Gap splitting vs bridging:
  #    - 1945-1946 low, 1947-1948 normal (gap = 2 <= max_gap_years -> bridged)
  #    - 1949-1950 low, 1951-1953 normal (gap = 3 > max_gap_years -> split!)
  #    - 1954-1955 low
  gap_series <- tibble::tibble(
    area_code = 15L,
    item_code = 15L,
    year = c(seq.int(1945L, 1955L), seq.int(1961L, 1965L)),
    yield = c(
      0.3,
      0.3,
      1.8,
      1.8,
      0.3,
      0.3,
      1.8,
      1.8,
      1.8,
      0.3,
      0.3,
      rep(2.0, 5L)
    )
  )

  # 7. Single-year low outlier (< min_stretch_len = 2) -> must NOT produce stretch
  single_low <- tibble::tibble(
    area_code = 16L,
    item_code = 15L,
    year = c(1955L, 1956L, 1957L, seq.int(1961L, 1965L)),
    yield = c(2.0, 0.2, 2.0, rep(2.0, 5L))
  )

  raw <- dplyr::bind_rows(
    p10_gap,
    hi_gap,
    non_p10_seam,
    edge_jump,
    bio_low_smooth,
    peers_568,
    gap_series,
    single_low
  )
  res <- whep:::.check_int_yields_pin(raw)
  st <- res$sustained_stretches

  testthat::expect_false(res$ok)

  cls_of <- function(ac) {
    st$stretch_class[st$area_code == ac]
  }
  testthat::expect_identical(cls_of(10L), "pow10_scale_break")
  testthat::expect_identical(cls_of(11L), "discontinuous_scale_break")
  testthat::expect_identical(cls_of(12L), "discontinuous_scale_break")
  testthat::expect_identical(cls_of(13L), "discontinuous_scale_break")
  testthat::expect_identical(cls_of(14L), "bio_scale_outlier")
  testthat::expect_length(cls_of(16L), 0L)

  # Area 15 splits into exactly 2 stretches: 1945-1950 (2 bridged) and 1954-1955
  g15 <- dplyr::filter(st, .data$area_code == 15L) |>
    dplyr::arrange(.data$start_year)
  testthat::expect_equal(nrow(g15), 2L)
  testthat::expect_identical(g15$start_year, c(1945L, 1954L))
  testthat::expect_identical(g15$end_year, c(1950L, 1955L))
  testthat::expect_identical(g15$n_bridged, c(2L, 0L))
  testthat::expect_identical(g15$bridged_years, c("1947,1948", ""))
})

testthat::test_that(".check_int_yields_pin handles post-1961-only, unanchored, bio_high, duplicates, and spike prefilter non-hits", {
  # Post-1961-only input -> ok = TRUE, all diagnostic tables 0 rows.
  post_only <- tibble::tibble(
    area_code = 1L,
    item_code = 15L,
    year = seq.int(1962L, 1966L),
    yield = c(2.0, 2.1, 2.2, 2.3, 2.4)
  )
  res_post <- whep:::.check_int_yields_pin(post_only)
  testthat::expect_true(res_post$ok)
  testthat::expect_equal(nrow(res_post$sustained_stretches), 0L)
  testthat::expect_equal(nrow(res_post$bio_outliers), 0L)
  testthat::expect_equal(nrow(res_post$spike_guard_audit), 0L)
  testthat::expect_equal(nrow(res_post$dropped_high_yield), 0L)

  # Pre-1962-only input (no anchor, no post-1960 envelope):
  # - isolated spike is stamped "unanchored" (not an inversion -> ok stays TRUE)
  # - >= 100 t/ha series appears in dropped_high_yield with is_scale_break = FALSE
  pre_only <- dplyr::bind_rows(
    tibble::tibble(
      area_code = 2L,
      item_code = 15L,
      year = seq.int(1950L, 1956L),
      yield = c(1.0, 1.1, 1.0, 12.0, 1.0, 1.1, 1.0)
    ),
    tibble::tibble(
      area_code = 3L,
      item_code = 449L,
      year = seq.int(1955L, 1958L),
      yield = c(120, 125, 130, 128)
    )
  )
  res_pre <- whep:::.check_int_yields_pin(pre_only)
  testthat::expect_true(res_pre$ok)
  testthat::expect_equal(nrow(res_pre$bio_outliers), 0L)
  testthat::expect_equal(nrow(res_pre$spike_inversions), 0L)
  testthat::expect_equal(nrow(res_pre$spike_guard_audit), 1L)
  testthat::expect_identical(res_pre$spike_guard_audit$verdict, "unanchored")
  testthat::expect_true(is.na(res_pre$spike_guard_audit$anchor_yield))
  testthat::expect_equal(nrow(res_pre$dropped_high_yield), 1L)
  testthat::expect_false(res_pre$dropped_high_yield$is_scale_break)
  testthat::expect_true(is.na(res_pre$dropped_high_yield$crop_max))

  # bio_high outlier (sustained pre-1962 stretch above global crop_max) vs
  # single-year bio_high (< min_stretch_len -> ignored).
  bio_hi_raw <- dplyr::bind_rows(
    tibble::tibble(
      area_code = rep(seq.int(1L, 5L), each = 5L),
      item_code = 15L,
      year = rep(seq.int(1961L, 1965L), times = 5L),
      yield = rep(5.0, 25L)
    ),
    tibble::tibble(
      area_code = 20L,
      item_code = 15L,
      year = seq.int(1955L, 1957L),
      yield = c(8.0, 9.0, 8.5)
    ),
    tibble::tibble(
      area_code = 21L,
      item_code = 15L,
      year = c(1955L, 1956L, 1957L),
      yield = c(3.0, 9.0, 3.0)
    )
  )
  res_bh <- whep:::.check_int_yields_pin(bio_hi_raw)
  testthat::expect_false(res_bh$ok)
  testthat::expect_equal(nrow(res_bh$bio_outliers), 1L)
  testthat::expect_identical(res_bh$bio_outliers$area_code, 20L)
  testthat::expect_identical(res_bh$bio_outliers$side, "bio_high")

  # Duplicate (area_code, item_code, year) rows are averaged by .iyd_parse_raw().
  dup_raw <- tibble::tibble(
    area_code = 30L,
    item_code = 15L,
    year = c(1958L, 1958L, 1959L, 1960L, seq.int(1961L, 1965L)),
    yield = c(2.0, 6.0, 4.0, 4.0, rep(4.0, 5L))
  )
  res_dup <- whep:::.check_int_yields_pin(dup_raw)
  testthat::expect_true(res_dup$ok)

  # Spike prefilter non-hit: one low year (0.1) puts neighbors (2.0) above
  # 5 * min_win = 0.5, yet exact window median is 2.0 -> 0 spike hits!
  prefilter_raw <- tibble::tibble(
    area_code = 40L,
    item_code = 15L,
    year = seq.int(1950L, 1965L),
    yield = c(2.0, 2.0, 2.0, 0.1, rep(2.0, 12L))
  )
  res_pf <- whep:::.check_int_yields_pin(prefilter_raw)
  testthat::expect_equal(nrow(res_pf$spike_guard_audit), 0L)

  # All yields >= yield_cap: spike audit returns empty cleanly.
  all_cap <- tibble::tibble(
    area_code = 50L,
    item_code = 449L,
    year = seq.int(1955L, 1965L),
    yield = rep(200, 11L)
  )
  res_cap <- whep:::.check_int_yields_pin(all_cap)
  testthat::expect_equal(nrow(res_cap$spike_guard_audit), 0L)
  testthat::expect_equal(nrow(res_cap$dropped_high_yield), 1L)
  testthat::expect_false(res_cap$dropped_high_yield$is_scale_break)

  # Persistent seam exclusions: non-consecutive jump, < 2 post obs, post-1962 seam.
  non_seams <- dplyr::bind_rows(
    tibble::tibble(
      area_code = 60L,
      item_code = 15L,
      year = c(1957L, 1958L, 1960L, 1961L, 1962L),
      yield = c(1.0, 1.0, 10.0, 10.0, 10.0)
    ),
    tibble::tibble(
      area_code = 61L,
      item_code = 15L,
      year = c(1958L, 1959L, 1960L),
      yield = c(1.0, 1.0, 10.0)
    ),
    tibble::tibble(
      area_code = 62L,
      item_code = 15L,
      year = seq.int(1960L, 1966L),
      yield = c(1.0, 1.0, 1.0, 10.0, 10.0, 10.0, 10.0)
    )
  )
  res_ns <- whep:::.check_int_yields_pin(non_seams)
  testthat::expect_equal(nrow(res_ns$persistent_seams), 0L)
})

testthat::test_that("diagnose_int_yield_seam_jumps satisfies scale invariance and accounting identities", {
  cane <- .make_cane_seam_fixture()
  scale_c <- 7.3
  cane_scaled <- dplyr::mutate(cane, yield = .data$yield * scale_c)

  res1 <- whep::diagnose_int_yield_seam_jumps(
    cane,
    treatment = "rebase_to_post1960"
  )
  res2 <- whep::diagnose_int_yield_seam_jumps(
    cane_scaled,
    treatment = "rebase_to_post1960"
  )

  # Scale invariance: every dimensionless ratio and classification is identical.
  testthat::expect_identical(res1$events$polity_code, res2$events$polity_code)
  testthat::expect_identical(res1$events$seam_year, res2$events$seam_year)
  testthat::expect_identical(res1$events$jump_class, res2$events$jump_class)
  testthat::expect_identical(
    res1$events$has_internal_reversal,
    res2$events$has_internal_reversal
  )
  testthat::expect_equal(
    res1$events$step_ratio,
    res2$events$step_ratio,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res1$events$window_ratio,
    res2$events$window_ratio,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res1$events$rebase_factor,
    res2$events$rebase_factor,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res2$events$pre_prod_legacy_t,
    res1$events$pre_prod_legacy_t * scale_c,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    res2$events$delta_pre_prod_t,
    res1$events$delta_pre_prod_t * scale_c,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    res2$events$max_yield_rebased,
    res1$events$max_yield_rebased * scale_c,
    tolerance = 1e-10
  )

  # Summary / rows / events accounting identities across all treatments.
  for (trt in c("legacy", "flag_only", "rebase_to_post1960")) {
    out <- whep::diagnose_int_yield_seam_jumps(cane, treatment = trt)
    s <- out$summary
    testthat::expect_identical(s$n_events, s$n_events_up + s$n_events_down)
    testthat::expect_identical(
      s$n_events,
      s$n_events_pow10 + s$n_events_non_pow10
    )
    testthat::expect_identical(s$n_rows_scanned, nrow(out$rows))
    testthat::expect_identical(s$n_rows_flagged, sum(out$rows$is_flagged))
    testthat::expect_identical(s$n_rows_adjusted, sum(out$rows$adjusted))

    unflg <- dplyr::filter(out$rows, !.data$is_flagged)
    testthat::expect_true(all(unflg$rebase_factor == 1))
    testthat::expect_equal(unflg$yield_adjusted, unflg$yield_legacy)
    testthat::expect_false(any(unflg$adjusted))
    testthat::expect_true(all(is.na(unflg$direction)))
  }

  testthat::expect_equal(
    sum(res1$events$delta_pre_prod_t),
    res1$summary$delta_pre_prod_t,
    tolerance = 1e-6
  )
})

testthat::test_that("diagnose_int_yield_seam_jumps handles downward reversals, seam tie-breaks, and rebase_factor == 1", {
  # 1. Downward 1960 seam with TWO pre-seam upward reversals (1951 & 1954):
  #    must report the latest reversal (1954L) and preserve pre-seam growth.
  dn_rev <- tibble::tibble(
    polity_code = "CHN-1949-2025",
    item_prod_code = 156L,
    year = seq.int(1950L, 1962L),
    yield = c(
      10,
      25,
      24,
      15,
      45,
      50,
      52,
      54,
      53,
      55,
      20,
      21,
      19
    ),
    ha = rep(1000, 13L)
  )
  res_dn <- whep::diagnose_int_yield_seam_jumps(
    dn_rev,
    treatment = "rebase_to_post1960"
  )
  testthat::expect_equal(nrow(res_dn$events), 1L)
  testthat::expect_identical(res_dn$events$direction, "down")
  testthat::expect_true(res_dn$events$has_internal_reversal)
  testthat::expect_identical(res_dn$events$internal_break_year, 1954L)
  testthat::expect_lt(res_dn$events$delta_pre_prod_t, 0)
  dn_pre <- dplyr::filter(res_dn$rows, .data$year < 1960L)
  testthat::expect_equal(
    dn_pre$yield_adjusted[dn_pre$year == 1959L],
    20,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    dn_pre$yield_adjusted[-1L] / dn_pre$yield_adjusted[-nrow(dn_pre)],
    dn_pre$yield_legacy[-1L] / dn_pre$yield_legacy[-nrow(dn_pre)],
    tolerance = 1e-10
  )

  # 2. Non-consecutive pre-seam years yield no internal reversal.
  non_consec <- tibble::tibble(
    polity_code = "BRA-1889-2025",
    item_prod_code = 156L,
    year = c(1955L, 1957L, 1959L, 1960L, 1961L, 1962L),
    yield = c(40, 10, 10, 40, 40, 40)
  )
  res_nc <- whep::diagnose_int_yield_seam_jumps(non_consec)
  testthat::expect_equal(nrow(res_nc$events), 1L)
  testthat::expect_false(res_nc$events$has_internal_reversal)
  testthat::expect_true(is.na(res_nc$events$internal_break_year))

  # 3. Exact min_fold tie between candidate seams 1960 and 1961:
  #    earliest seam_year (1960) wins even when seam_years passed unsorted.
  #    1960: pre_med=1, pre_edge=1, post_edge=2, post_anc=4 -> step=2, win=4 -> min_fold=2
  #    1961: pre_med=1, pre_edge=2, post_edge=4, post_anc=4 -> step=2, win=4 -> min_fold=2
  tie_ser <- tibble::tibble(
    polity_code = "ESP-1939-2025",
    item_prod_code = 156L,
    year = seq.int(1956L, 1963L),
    yield = c(1, 1, 1, 1, 2, 4, 4, 4)
  )
  res_tie <- whep::diagnose_int_yield_seam_jumps(
    tie_ser,
    thresholds = list(seam_years = c(1961L, 1960L))
  )
  testthat::expect_equal(nrow(res_tie$events), 1L)
  testthat::expect_identical(res_tie$events$seam_year, 1960L)

  # 4. rebase_factor == 1 edge case: flagged, yet adjusted == FALSE and delta == 0.
  unit_rb <- tibble::tibble(
    polity_code = "MEX-1917-2025",
    item_prod_code = 156L,
    year = seq.int(1957L, 1962L),
    yield = c(2, 2, 5, 12, 5, 5),
    ha = rep(500, 6L)
  )
  res_u <- whep::diagnose_int_yield_seam_jumps(
    unit_rb,
    treatment = "rebase_to_post1960"
  )
  testthat::expect_equal(nrow(res_u$events), 1L)
  testthat::expect_equal(res_u$events$rebase_factor, 1)
  testthat::expect_identical(res_u$summary$n_rows_flagged, 3L)
  testthat::expect_identical(res_u$summary$n_rows_adjusted, 0L)
  testthat::expect_equal(res_u$summary$delta_pre_prod_t, 0)

  # 5. window_ratio = 1 boundary is valid, and yield == yield_cap is excluded.
  cap_ser <- tibble::tibble(
    polity_code = "CUB-1902-2025",
    item_prod_code = 156L,
    year = seq.int(1957L, 1962L),
    yield = c(10, 10, 10, 50, 50, 50)
  )
  res_w1 <- whep::diagnose_int_yield_seam_jumps(
    cap_ser,
    thresholds = list(window_ratio = 1, yield_cap = 50)
  )
  testthat::expect_equal(nrow(res_w1$events), 0L)
  testthat::expect_identical(res_w1$summary$n_rows_scanned, 3L)
})

testthat::test_that("diagnose_int_yield_seam_jumps covers key fallbacks, ha edge cases, and extra threshold guards", {
  # 1. Key fallback chain:
  #    - NA/blank polity_code -> reporting_polity_code
  #    - both blank -> area_code in crosswalk NOT covering 1961 (area 1, Armenia)
  #    - both blank -> unknown area_code 999999 -> "AREA-999999"
  #    - whitespace-only polity_code with no fallback -> cleanly dropped
  fb_df <- tibble::tribble(
    ~polity_code, ~reporting_polity_code, ~area_code, ~item_prod_code, ~year, ~yield, ~ha,
    NA_character_, "ARG-1902-2025", NA_integer_, 156L, 1958L, 10, 100,
    "",            "ARG-1902-2025", NA_integer_, 156L, 1959L, 10, 100,
    NA_character_, "ARG-1902-2025", NA_integer_, 156L, 1960L, 40, 100,
    NA_character_, "ARG-1902-2025", NA_integer_, 156L, 1961L, 40, 100,
    NA_character_, NA_character_,   1L,          156L, 1958L, 10, 0,
    NA_character_, NA_character_,   1L,          156L, 1959L, 10, 0,
    NA_character_, NA_character_,   1L,          156L, 1960L, 40, 0,
    NA_character_, NA_character_,   1L,          156L, 1961L, 40, 0,
    NA_character_, NA_character_,   999999L,     156L, 1958L, 10, -5,
    NA_character_, NA_character_,   999999L,     156L, 1959L, 10, Inf,
    NA_character_, NA_character_,   999999L,     156L, 1960L, 40, 10,
    NA_character_, NA_character_,   999999L,     156L, 1961L, 40, 10,
    "   ",         NA_character_,   NA_integer_, 156L, 1959L, 10, 10
  )
  res_fb <- whep::diagnose_int_yield_seam_jumps(
    fb_df,
    treatment = "rebase_to_post1960"
  )
  testthat::expect_equal(nrow(res_fb$events), 3L)
  testthat::expect_identical(res_fb$summary$n_rows_scanned, 12L)
  testthat::expect_true("ARG-1902-2025" %in% res_fb$events$polity_code)
  testthat::expect_true("AREA-999999" %in% res_fb$events$polity_code)
  arm_ev <- dplyr::filter(res_fb$events, .data$area_code == 1L)
  testthat::expect_equal(nrow(arm_ev), 1L)
  testthat::expect_true(nzchar(arm_ev$polity_code))
  testthat::expect_false(startsWith(arm_ev$polity_code, "AREA-"))
  # All-zero ha on area 1 gives 0 production and keeps implied_prod_ratio == rebase_factor
  testthat::expect_equal(arm_ev$pre_prod_legacy_t, 0)
  testthat::expect_equal(arm_ev$pre_prod_rebased_t, 0)
  testthat::expect_equal(arm_ev$implied_prod_ratio, 4)
  # Negative/Inf ha on AREA-999999 sanitized to NA -> pre_prod_legacy_t is NA
  unk_ev <- dplyr::filter(res_fb$events, .data$polity_code == "AREA-999999")
  testthat::expect_true(is.na(unk_ev$pre_prod_legacy_t))

  # 2. All-zero ha across entire dataset: summary/comparison pre_prod_ratio is NA (not NaN)
  zero_ha <- dplyr::filter(fb_df, .data$area_code == 1L)
  res_z <- whep::diagnose_int_yield_seam_jumps(
    zero_ha,
    treatment = "rebase_to_post1960"
  )
  testthat::expect_true(is.na(res_z$summary$pre_prod_ratio))
  testthat::expect_false(is.nan(res_z$summary$pre_prod_ratio))
  testthat::expect_true(all(is.na(res_z$treatment_comparison$pre_prod_ratio)))

  # 3. harvested_area edge cases:
  #    - duplicate ha rows are summed
  #    - cross-key match (data on area_code, harvested_area on polity_code)
  #    - 0-row and all-invalid harvested_area preserve inline data$ha
  ac_data <- tibble::tibble(
    area_code = 100L,
    item_code = 156L,
    year = seq.int(1958L, 1961L),
    yield = c(10, 10, 40, 40),
    ha = c(50, 50, 50, 50)
  )
  pol_100 <- whep:::.iys_resolve_polity_anchor(100L, 1961L)
  ha_dup <- tibble::tibble(
    polity_code = pol_100,
    item_prod_code = 156L,
    year = c(1958L, 1958L, 1959L, 1960L, 1961L),
    ha = c(200, 300, 500, 500, 500)
  )
  res_hdup <- whep::diagnose_int_yield_seam_jumps(
    ac_data,
    harvested_area = ha_dup,
    treatment = "rebase_to_post1960"
  )
  testthat::expect_equal(res_hdup$events$pre_prod_legacy_t, (500 + 500) * 10)

  res_h0 <- whep::diagnose_int_yield_seam_jumps(
    ac_data,
    harvested_area = ha_dup[0L, ]
  )
  testthat::expect_equal(res_h0$events$pre_prod_legacy_t, (50 + 50) * 10)

  ha_bad <- dplyr::mutate(ha_dup, ha = -1)
  res_hbad <- whep::diagnose_int_yield_seam_jumps(
    ac_data,
    harvested_area = ha_bad
  )
  testthat::expect_equal(res_hbad$events$pre_prod_legacy_t, (50 + 50) * 10)

  # 4. Data with no candidate seam years returns 0 events without crashing.
  no_seam_yrs <- tibble::tibble(
    polity_code = "FRA-1945-2025",
    item_prod_code = 15L,
    year = seq.int(1970L, 1975L),
    yield = c(3, 3, 3, 4, 4, 4)
  )
  res_nsy <- whep::diagnose_int_yield_seam_jumps(no_seam_yrs)
  testthat::expect_equal(nrow(res_nsy$events), 0L)
  testthat::expect_identical(res_nsy$summary$n_rows_scanned, 6L)

  # 5. Additional threshold validation arms.
  bad_thrs <- list(
    list(post_window = 0L),
    list(min_pre_obs = 1.5),
    list(min_post_obs = NA_integer_),
    list(step_ratio = Inf),
    list(window_ratio = NA_real_),
    list(seam_years = 1960.5),
    list(yield_cap = 0),
    list(pow10_dex_tol = Inf),
    list(step_ratio = 3, 2)
  )
  for (bt in bad_thrs) {
    testthat::expect_error(
      whep::diagnose_int_yield_seam_jumps(ac_data, thresholds = bt),
      class = "whep_iys_invalid_arg"
    )
  }
})

testthat::test_that(".iyd_thresholds rejects unnamed, blank-named, and NA-named overrides", {
  bad_overrides <- list(
    list(5),
    list(step_ratio = 4, 5),
    stats::setNames(list(4), ""),
    stats::setNames(list(4), NA_character_)
  )
  for (ov in bad_overrides) {
    testthat::expect_error(
      whep:::.iyd_thresholds(ov),
      "must be named"
    )
  }

  sample_raw <- tibble::tibble(
    area_code = 1L,
    item_code = 15L,
    year = seq.int(1960L, 1965L),
    yield = rep(2.0, 6L)
  )
  testthat::expect_error(
    whep:::.check_int_yields_pin(sample_raw, thresholds = list(5)),
    "must be named"
  )
})

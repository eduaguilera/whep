# Offline tests for the 2106 ("Other crop residues") crop-composition
# diagnostic (whep#1501). Purely offline: uses package data and inline
# tribble() fixtures, with zero network or pin reads.

.residue_2106_fixture <- function() {
  # Two polities with distinct Wirsenius Table 3.20 feed regimes:
  # - CHN-1950-2025 (East Asia): soybean straw 0.225 feed share, potato tops
  #   0.72 feed share, vegetables via legacy Permanent crops share.
  # - ESP-1800-2025 (West Europe): soybean straw 0.00 feed share, sugar beet
  #   tops 0.81 feed share; plus zero-recovery fodder (2000) and non-2106
  #   items (2105 Straw, 2107 Firewood) that must be ignored.
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2020L, "CHN-1950-2025", 2555L,               2106L,                  1000,   886,
    2020L, "CHN-1950-2025", 2531L,               2106L,                  1000,   200,
    2020L, "CHN-1950-2025", 2605L,               2106L,                  1000,   210,
    2020L, "CHN-1950-2025", 2511L,               2105L,                  2000,   1752,
    2020L, "ESP-1800-2025", 2555L,               2106L,                  1000,   886,
    2020L, "ESP-1800-2025", 2537L,               2106L,                  1000,   162,
    2020L, "ESP-1800-2025", 2000L,               2106L,                  500,    108,
    2020L, "ESP-1800-2025", 2611L,               2107L,                  500,    300
  )
}

testthat::test_that("every herbaceous primary crop routing to 2106 is classified", {
  testthat::skip_if_not_installed("pointblank")
  classes <- whep:::.check_residue_2106_classes()
  source_crops <- whep:::.residue_2106_source_crops()

  pointblank::expect_col_exists(
    classes,
    c(
      "item_cbs_code_crop",
      "residue_class",
      "residue_subgroup",
      "enters_cbs_feed"
    )
  )
  pointblank::expect_col_vals_not_null(classes, "item_cbs_code_crop")
  pointblank::expect_col_vals_in_set(
    classes,
    "residue_class",
    c("fibrous", "non_fibrous")
  )
  pointblank::expect_col_vals_not_null(classes, "enters_cbs_feed")

  testthat::expect_equal(anyDuplicated(classes$item_cbs_code_crop), 0L)
  testthat::expect_true(all(source_crops %in% classes$item_cbs_code_crop))
  testthat::expect_setequal(classes$item_cbs_code_crop, source_crops)

  # Every crop flagged enters_cbs_feed = FALSE is a zero-recovery fodder item.
  non_feed_codes <- classes$item_cbs_code_crop[!classes$enters_cbs_feed]
  testthat::expect_setequal(non_feed_codes, c(2000L, 2001L, 2002L, 2003L))

  # Spot-check canonical fibrous vs non-fibrous crops named in whep#1501.
  cls_of <- function(code) {
    classes$residue_class[match(code, classes$item_cbs_code_crop)]
  }
  testthat::expect_true(
    all(cls_of(c(2555L, 2536L, 2558L, 2552L, 2557L, 328L)) == "fibrous")
  )
  testthat::expect_true(
    all(
      cls_of(c(
        2531L,
        2532L,
        2533L,
        2534L,
        2535L,
        2537L,
        2601L,
        2602L,
        2605L
      )) ==
        "non_fibrous"
    )
  )
})

testthat::test_that(".check_residue_2106_classes aborts on gaps or malformed tables", {
  classes <- whep:::.residue_2106_crop_classes()

  # Dropping a source crop must abort as unclassified.
  missing_one <- dplyr::filter(classes, .data$item_cbs_code_crop != 2532L)
  testthat::expect_error(
    whep:::.check_residue_2106_classes(missing_one),
    class = "whep_residue_2106_unclassified"
  )

  # Missing required column, duplicate code, invalid class/subgroup, NA flag.
  testthat::expect_error(
    whep:::.check_residue_2106_classes(dplyr::select(
      classes,
      -"residue_class"
    )),
    class = "whep_residue_2106_invalid_class"
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(dplyr::bind_rows(
      classes,
      classes[1L, ]
    )),
    class = "whep_residue_2106_invalid_class"
  )
  bad_cls <- dplyr::mutate(
    classes,
    residue_class = replace(.data$residue_class, 1L, "woody")
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(bad_cls),
    class = "whep_residue_2106_invalid_class"
  )
  bad_sub <- dplyr::mutate(
    classes,
    residue_subgroup = replace(.data$residue_subgroup, 1L, "mystery")
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(bad_sub),
    class = "whep_residue_2106_invalid_class"
  )
  bad_flag <- dplyr::mutate(
    classes,
    enters_cbs_feed = replace(.data$enters_cbs_feed, 1L, NA)
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(bad_flag),
    class = "whep_residue_2106_invalid_class"
  )
})

testthat::test_that(".residue_2106_feed_shares conserves mass and captures regional feed split", {
  testthat::skip_if_not_installed("pointblank")
  res <- .residue_2106_fixture()
  out <- whep:::.residue_2106_feed_shares(res, unclassified = "abort")

  pointblank::expect_col_exists(
    out,
    c(
      "year",
      "polity_code",
      "gross_dm_t",
      "gross_fibrous_dm_t",
      "gross_non_fibrous_dm_t",
      "gross_unclassified_dm_t",
      "recovered_dm_t",
      "soil_dm_t",
      "other_uses_dm_t",
      "feed_dm_t",
      "feed_fibrous_dm_t",
      "feed_non_fibrous_dm_t",
      "avail_feed_dm_t",
      "avail_non_fibrous_dm_t",
      "non_fibrous_gross_share",
      "non_fibrous_feed_share"
    )
  )
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(out$gross_unclassified_dm_t, c(0, 0))
  testthat::expect_equal(out$feed_unclassified_dm_t, c(0, 0))

  # Mass conservation invariants across every polity-year row.
  testthat::expect_equal(out$gross_dm_t, out$recovered_dm_t + out$soil_dm_t)
  testthat::expect_equal(
    out$recovered_dm_t,
    out$feed_dm_t + out$other_uses_dm_t
  )
  testthat::expect_equal(
    out$gross_dm_t,
    out$gross_fibrous_dm_t +
      out$gross_non_fibrous_dm_t +
      out$gross_unclassified_dm_t
  )
  testthat::expect_equal(
    out$feed_dm_t,
    out$feed_fibrous_dm_t +
      out$feed_non_fibrous_dm_t +
      out$feed_unclassified_dm_t
  )
  # Wirsenius 2106 distribution loss is 10%.
  testthat::expect_equal(out$avail_feed_dm_t, out$feed_dm_t * 0.90)
  testthat::expect_equal(
    out$avail_non_fibrous_dm_t,
    out$feed_non_fibrous_dm_t * 0.90
  )

  # Non-2106 items (2105 Straw 1752 t, 2107 Firewood 300 t) must be excluded.
  chn <- dplyr::filter(out, .data$polity_code == "CHN-1950-2025")
  esp <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(chn$gross_dm_t, 886 + 200 + 210)
  testthat::expect_equal(esp$gross_dm_t, 886 + 162 + 108)

  # West Europe (ESP): Wirsenius Table 3.20 gives soybean straw 0% feed and
  # fodder (2000) 0% recovery, while sugar beet tops get 81% feed -> 100% of
  # ESP's 2106 CBS feed is non-fibrous even though gross 2106 is mostly soy!
  testthat::expect_lt(esp$non_fibrous_gross_share, 0.25)
  testthat::expect_equal(esp$non_fibrous_feed_share, 1.0)
  testthat::expect_equal(esp$feed_fibrous_dm_t, 0)
  testthat::expect_gt(esp$feed_non_fibrous_dm_t, 0)

  # feed_loss = "none" applies 0% loss.
  no_loss <- whep:::.residue_2106_feed_shares(
    res,
    unclassified = "abort",
    feed_loss = "none"
  )
  testthat::expect_equal(no_loss$avail_feed_dm_t, no_loss$feed_dm_t)
})

testthat::test_that(".diagnose_residue_2106 reconciles with polity shares", {
  res <- .residue_2106_fixture()
  diag <- whep:::.diagnose_residue_2106(res, unclassified = "abort")
  shares <- whep:::.residue_2106_feed_shares(res, unclassified = "abort")

  testthat::expect_equal(sum(diag$gross_dm_t), sum(shares$gross_dm_t))
  testthat::expect_equal(sum(diag$recovered_dm_t), sum(shares$recovered_dm_t))
  testthat::expect_equal(sum(diag$soil_dm_t), sum(shares$soil_dm_t))
  testthat::expect_equal(sum(diag$feed_dm_t), sum(shares$feed_dm_t))
  testthat::expect_equal(sum(diag$avail_feed_dm_t), sum(shares$avail_feed_dm_t))
  testthat::expect_equal(sum(diag$other_uses_dm_t), sum(shares$other_uses_dm_t))
  testthat::expect_equal(sum(diag$gross_share), 1.0)
  testthat::expect_equal(sum(diag$feed_share), 1.0)

  # Fodder crop 2000 has 0 recovery -> 0 feed, 100% soil.
  fodder_row <- dplyr::filter(diag, .data$item_cbs_code_crop == 2000L)
  testthat::expect_equal(fodder_row$feed_dm_t, 0)
  testthat::expect_equal(fodder_row$soil_dm_t, fodder_row$gross_dm_t)
})

testthat::test_that("unclassified 2106 crops warn under report and abort under abort", {
  res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2020L, "CHN-1950-2025", 2555L,               2106L,                  1000,   886,
    2020L, "CHN-1950-2025", 2531L,               2106L,                  1000,   200
  )
  partial_cls <- dplyr::filter(
    whep:::.residue_2106_crop_classes(),
    .data$item_cbs_code_crop != 2555L
  )

  testthat::expect_warning(
    reported <- whep:::.residue_2106_feed_shares(
      res,
      classes = partial_cls,
      unclassified = "report"
    ),
    class = "whep_residue_2106_unclassified"
  )
  testthat::expect_equal(reported$gross_unclassified_dm_t, 886)
  testthat::expect_gt(reported$feed_unclassified_dm_t, 0)
  testthat::expect_equal(
    reported$gross_dm_t,
    reported$gross_fibrous_dm_t +
      reported$gross_non_fibrous_dm_t +
      reported$gross_unclassified_dm_t
  )
  testthat::expect_equal(
    reported$feed_dm_t,
    reported$feed_fibrous_dm_t +
      reported$feed_non_fibrous_dm_t +
      reported$feed_unclassified_dm_t
  )

  testthat::expect_error(
    whep:::.residue_2106_feed_shares(
      res,
      classes = partial_cls,
      unclassified = "abort"
    ),
    class = "whep_residue_2106_unclassified"
  )
  testthat::expect_error(
    whep:::.diagnose_residue_2106(
      res,
      classes = partial_cls,
      unclassified = "abort"
    ),
    class = "whep_residue_2106_unclassified"
  )
})

testthat::test_that("legacy area_code parity, empty inputs, and missing value_dm errors", {
  res_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2010L, "ESP-1800-2025", 2537L,               2106L,                  1000,   162
  )
  res_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2010L, 203L,       2537L,               2106L,                  1000,   162
  )
  testthat::expect_equal(
    whep:::.residue_2106_feed_shares(res_pol, unclassified = "abort"),
    whep:::.residue_2106_feed_shares(res_area, unclassified = "abort")
  )

  # Non-2106-only input returns empty schema cleanly.
  straw_only <- dplyr::mutate(res_pol, item_cbs_code_residue = 2105L)
  empty_shares <- whep:::.residue_2106_feed_shares(straw_only)
  empty_diag <- whep:::.diagnose_residue_2106(straw_only)
  testthat::expect_equal(nrow(empty_shares), 0L)
  testthat::expect_equal(nrow(empty_diag), 0L)
  testthat::expect_true("non_fibrous_feed_share" %in% names(empty_shares))
  testthat::expect_true("residue_subgroup" %in% names(empty_diag))

  # Missing value_dm aborts with the same class as .residue_feed_kgdm().
  no_dm <- dplyr::select(res_pol, -"value_dm")
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(no_dm),
    class = "whep_residue_no_dry_matter"
  )

  # Duplicate crop codes in a custom classification table abort cleanly.
  dup_cls <- dplyr::bind_rows(
    whep:::.residue_2106_crop_classes(),
    whep:::.residue_2106_crop_classes()[1L, ]
  )
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(res_pol, classes = dup_cls),
    class = "whep_residue_2106_invalid_class"
  )
})

testthat::test_that("live default feed eligibility still bars 2106 from Pigs and Poultry", {
  # Guard against accidental change to live feed allocation (whep#1501 is a
  # science decision; this diagnostic leaves live defaults untouched).
  excl <- whep:::.feed_table_exclusions(whep:::.livestock_crosswalk())
  barred_2106 <- excl$livestock_category[excl$item_cbs_code == 2106L]
  testthat::expect_setequal(barred_2106, c("Pigs", "Poultry"))
})

testthat::test_that("multi-year partitions, scaling, linearity, order, and idempotency hold", {
  base_fix <- .residue_2106_fixture()
  multi_yr <- dplyr::bind_rows(
    dplyr::mutate(
      base_fix,
      year = 2019L,
      value = .data$value * 0.8,
      value_dm = .data$value_dm * 0.8
    ),
    base_fix
  )

  sh <- whep:::.residue_2106_feed_shares(multi_yr, unclassified = "abort")
  dg <- whep:::.diagnose_residue_2106(multi_yr, unclassified = "abort")

  # Per-year reconciliation between crop breakdown and polity shares
  sh_yr <- sh |>
    dplyr::summarise(
      gross_dm_t = sum(.data$gross_dm_t),
      recovered_dm_t = sum(.data$recovered_dm_t),
      soil_dm_t = sum(.data$soil_dm_t),
      feed_dm_t = sum(.data$feed_dm_t),
      avail_feed_dm_t = sum(.data$avail_feed_dm_t),
      other_uses_dm_t = sum(.data$other_uses_dm_t),
      .by = "year"
    ) |>
    dplyr::arrange(.data$year)
  dg_yr <- dg |>
    dplyr::summarise(
      gross_dm_t = sum(.data$gross_dm_t),
      recovered_dm_t = sum(.data$recovered_dm_t),
      soil_dm_t = sum(.data$soil_dm_t),
      feed_dm_t = sum(.data$feed_dm_t),
      avail_feed_dm_t = sum(.data$avail_feed_dm_t),
      other_uses_dm_t = sum(.data$other_uses_dm_t),
      gross_share_sum = sum(.data$gross_share),
      feed_share_sum = sum(.data$feed_share),
      .by = "year"
    ) |>
    dplyr::arrange(.data$year)

  testthat::expect_equal(dg_yr$gross_dm_t, sh_yr$gross_dm_t)
  testthat::expect_equal(dg_yr$recovered_dm_t, sh_yr$recovered_dm_t)
  testthat::expect_equal(dg_yr$soil_dm_t, sh_yr$soil_dm_t)
  testthat::expect_equal(dg_yr$feed_dm_t, sh_yr$feed_dm_t)
  testthat::expect_equal(dg_yr$avail_feed_dm_t, sh_yr$avail_feed_dm_t)
  testthat::expect_equal(dg_yr$other_uses_dm_t, sh_yr$other_uses_dm_t)
  testthat::expect_equal(dg_yr$gross_share_sum, c(1, 1))
  testthat::expect_equal(dg_yr$feed_share_sum, c(1, 1))
  testthat::expect_true(all(
    sh$non_fibrous_gross_share >= 0 & sh$non_fibrous_gross_share <= 1
  ))
  testthat::expect_true(all(
    sh$non_fibrous_feed_share >= 0 & sh$non_fibrous_feed_share <= 1
  ))

  # Positive homogeneity (scaling invariance of shares, exact scaling of mass)
  scale_k <- 3.5
  scaled_in <- dplyr::mutate(
    base_fix,
    value = .data$value * scale_k,
    value_dm = .data$value_dm * scale_k
  )
  sh_base <- whep:::.residue_2106_feed_shares(base_fix, unclassified = "abort")
  sh_sc <- whep:::.residue_2106_feed_shares(scaled_in, unclassified = "abort")
  dg_base <- whep:::.diagnose_residue_2106(base_fix, unclassified = "abort")
  dg_sc <- whep:::.diagnose_residue_2106(scaled_in, unclassified = "abort")

  testthat::expect_equal(sh_sc$gross_dm_t, sh_base$gross_dm_t * scale_k)
  testthat::expect_equal(sh_sc$feed_dm_t, sh_base$feed_dm_t * scale_k)
  testthat::expect_equal(
    sh_sc$avail_feed_dm_t,
    sh_base$avail_feed_dm_t * scale_k
  )
  testthat::expect_equal(
    sh_sc$non_fibrous_gross_share,
    sh_base$non_fibrous_gross_share
  )
  testthat::expect_equal(
    sh_sc$non_fibrous_feed_share,
    sh_base$non_fibrous_feed_share
  )
  testthat::expect_equal(dg_sc$gross_share, dg_base$gross_share)
  testthat::expect_equal(dg_sc$feed_share, dg_base$feed_share)

  # Duplicate-key additivity: splitting a row preserves exact totals
  split_in <- dplyr::bind_rows(
    dplyr::mutate(
      base_fix[1L, ],
      value = .data$value * 0.4,
      value_dm = .data$value_dm * 0.4
    ),
    dplyr::mutate(
      base_fix[1L, ],
      value = .data$value * 0.6,
      value_dm = .data$value_dm * 0.6
    ),
    base_fix[-1L, ]
  )
  testthat::expect_equal(
    whep:::.residue_2106_feed_shares(split_in, unclassified = "abort"),
    sh_base
  )
  testthat::expect_equal(
    whep:::.diagnose_residue_2106(split_in, unclassified = "abort"),
    dg_base
  )

  # Row-order invariance and idempotency
  rev_in <- base_fix[rev(seq_len(nrow(base_fix))), ]
  testthat::expect_equal(
    whep:::.residue_2106_feed_shares(rev_in, unclassified = "abort"),
    sh_base
  )
  testthat::expect_equal(
    whep:::.diagnose_residue_2106(rev_in, unclassified = "abort"),
    dg_base
  )
  testthat::expect_identical(
    whep:::.residue_2106_feed_shares(base_fix, unclassified = "abort"),
    sh_base
  )
})

testthat::test_that("feed_loss methods, validation errors, and unclassified report diag work", {
  base_fix <- .residue_2106_fixture()
  sh_wirs <- whep:::.residue_2106_feed_shares(
    base_fix,
    unclassified = "abort",
    feed_loss = "wirsenius"
  )
  sh_flat <- whep:::.residue_2106_feed_shares(
    base_fix,
    unclassified = "abort",
    feed_loss = "flat"
  )
  sh_none <- whep:::.residue_2106_feed_shares(
    base_fix,
    unclassified = "abort",
    feed_loss = "none"
  )
  testthat::expect_equal(sh_wirs$avail_feed_dm_t, sh_flat$avail_feed_dm_t)
  testthat::expect_equal(sh_wirs$avail_feed_dm_t, sh_none$avail_feed_dm_t * 0.9)
  testthat::expect_true(all(sh_none$avail_feed_dm_t >= sh_wirs$avail_feed_dm_t))

  dg_none <- whep:::.diagnose_residue_2106(
    base_fix,
    unclassified = "abort",
    feed_loss = "none"
  )
  testthat::expect_equal(dg_none$avail_feed_dm_t, dg_none$feed_dm_t)

  # Invalid feed_loss and unclassified abort via arg_match
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(base_fix, feed_loss = "bogus"),
    "arg_match|must be one of|bogus"
  )
  testthat::expect_error(
    whep:::.diagnose_residue_2106(base_fix, feed_loss = "bogus"),
    "arg_match|must be one of|bogus"
  )
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(base_fix, unclassified = "drop"),
    "arg_match|must be one of|drop"
  )
  testthat::expect_error(
    whep:::.diagnose_residue_2106(base_fix, unclassified = "drop"),
    "arg_match|must be one of|drop"
  )

  # .diagnose_residue_2106 unclassified = "report" warns and keeps share sum 1
  partial_cls <- dplyr::filter(
    whep:::.residue_2106_crop_classes(),
    .data$item_cbs_code_crop != 2555L
  )
  testthat::expect_warning(
    dg_rep <- whep:::.diagnose_residue_2106(
      base_fix,
      classes = partial_cls,
      unclassified = "report"
    ),
    class = "whep_residue_2106_unclassified"
  )
  uncl_row <- dplyr::filter(dg_rep, .data$item_cbs_code_crop == 2555L)
  testthat::expect_identical(uncl_row$residue_class, "unclassified")
  testthat::expect_identical(uncl_row$residue_subgroup, "unclassified")
  testthat::expect_equal(sum(dg_rep$gross_share), 1)
  testthat::expect_equal(sum(dg_rep$feed_share), 1)

  # Additional .check_residue_2106_classes() invalid table guards
  cls <- whep:::.residue_2106_crop_classes()
  testthat::expect_error(
    whep:::.check_residue_2106_classes(NULL),
    class = "whep_residue_2106_invalid_class"
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(dplyr::mutate(
      cls,
      item_cbs_code_crop = replace(.data$item_cbs_code_crop, 1L, NA_integer_)
    )),
    class = "whep_residue_2106_invalid_class"
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(dplyr::mutate(
      cls,
      residue_class = replace(.data$residue_class, 1L, NA_character_)
    )),
    class = "whep_residue_2106_invalid_class"
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(dplyr::mutate(
      cls,
      residue_subgroup = replace(.data$residue_subgroup, 1L, NA_character_)
    )),
    class = "whep_residue_2106_invalid_class"
  )
  testthat::expect_error(
    whep:::.check_residue_2106_classes(dplyr::mutate(
      cls,
      enters_cbs_feed = as.integer(.data$enters_cbs_feed)
    )),
    class = "whep_residue_2106_invalid_class"
  )
  empty_ip <- whep::items_prod_full[0L, ]
  testthat::expect_identical(
    whep:::.residue_2106_source_crops(empty_ip),
    integer(0L)
  )
})

testthat::test_that("edge cases: 0-row, zeros/negatives/NAs, zero-feed, dt, and restricted access", {
  base_fix <- .residue_2106_fixture()

  # True 0-row input returns typed empty tibbles
  empty_in <- base_fix[0L, ]
  testthat::expect_identical(
    nrow(whep:::.residue_2106_feed_shares(empty_in)),
    0L
  )
  testthat::expect_identical(nrow(whep:::.diagnose_residue_2106(empty_in)), 0L)

  # Zero, negative, NA value, and NA polity rows are filtered out cleanly
  edge_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,    ~value_dm,
    2020L, "ESP-1800-2025", 2000L,               2106L,                  500,       108,
    2020L, "ESP-1800-2025", 2537L,               2106L,                  0,         0,
    2020L, "ESP-1800-2025", 2537L,               2106L,                  -100,      -16,
    2020L, "ESP-1800-2025", 2537L,               2106L,                  NA_real_,  10,
    2020L, NA_character_,   2537L,               2106L,                  1000,      162
  )
  sh_fod <- whep:::.residue_2106_feed_shares(edge_in, unclassified = "abort")
  dg_fod <- whep:::.diagnose_residue_2106(edge_in, unclassified = "abort")
  testthat::expect_identical(nrow(sh_fod), 1L)
  testthat::expect_equal(sh_fod$gross_dm_t, 108)
  testthat::expect_equal(sh_fod$feed_dm_t, 0)
  testthat::expect_equal(sh_fod$non_fibrous_gross_share, 0)
  testthat::expect_true(is.na(sh_fod$non_fibrous_feed_share))
  testthat::expect_equal(dg_fod$gross_share, 1)
  testthat::expect_true(is.na(dg_fod$feed_share))

  # value > 0 with value_dm = 0 or NA yields NA shares (no NaN/Inf)
  zero_dm <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2020L, "CHN-1950-2025", 2555L,               2106L,                  1000,   NA_real_,
    2020L, "ESP-1800-2025", 2537L,               2106L,                  1000,   0
  )
  sh_zdm <- whep:::.residue_2106_feed_shares(zero_dm, unclassified = "abort")
  testthat::expect_true(all(is.na(sh_zdm$non_fibrous_gross_share)))
  testthat::expect_true(all(is.na(sh_zdm$non_fibrous_feed_share)))

  # reporting_polity_code parity and missing territorial key error
  rep_in <- dplyr::rename(base_fix, reporting_polity_code = "polity_code")
  testthat::expect_identical(
    whep:::.residue_2106_feed_shares(rep_in, unclassified = "abort"),
    whep:::.residue_2106_feed_shares(base_fix, unclassified = "abort")
  )
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(dplyr::select(base_fix, -"polity_code")),
    class = "whep_missing_polity_key"
  )

  # data.table immutability and clean tibble output (no selfref)
  dt_in <- data.table::as.data.table(base_fix)
  snap_dt <- serialize(dt_in, NULL)
  sh_dt <- whep:::.residue_2106_feed_shares(dt_in, unclassified = "abort")
  dg_dt <- whep:::.diagnose_residue_2106(dt_in, unclassified = "abort")
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  testthat::expect_s3_class(sh_dt, "tbl_df")
  testthat::expect_s3_class(dg_dt, "tbl_df")
  testthat::expect_null(attr(sh_dt, ".internal.selfref"))
  testthat::expect_null(attr(dg_dt, ".internal.selfref"))

  # Restricted provenance on non-empty residues propagates to shares and diag
  r_in <- whep::whep_carry_access(
    base_fix,
    tibble::tibble(data_access = "restricted")
  )
  sh_r <- whep:::.residue_2106_feed_shares(r_in, unclassified = "abort")
  dg_r <- whep:::.diagnose_residue_2106(r_in, unclassified = "abort")
  testthat::expect_identical(whep::whep_data_access(sh_r), "restricted")
  testthat::expect_identical(whep::whep_data_access(dg_r), "restricted")
})

testthat::test_that("residue 2106 fixes empty/RHS provenance, custom residue_class, and Inf values", {
  base_fix <- .residue_2106_fixture()
  r_tag <- tibble::tibble(data_access = "restricted")

  # Bug 11: restricted provenance carries on empty returns and RHS classes
  r_empty <- whep::whep_carry_access(base_fix[0L, ], r_tag)
  r_non2106 <- whep::whep_carry_access(
    dplyr::mutate(base_fix[1L, ], item_cbs_code_residue = 2105L),
    r_tag
  )
  r_cls <- whep::whep_carry_access(whep:::.residue_2106_crop_classes(), r_tag)

  testthat::expect_identical(
    whep::whep_data_access(whep:::.residue_2106_feed_shares(r_empty)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.diagnose_residue_2106(r_empty)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.residue_2106_feed_shares(r_non2106)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.diagnose_residue_2106(r_non2106)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.residue_2106_feed_shares(
      base_fix,
      classes = r_cls,
      unclassified = "abort"
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.diagnose_residue_2106(
      base_fix,
      classes = r_cls,
      unclassified = "abort"
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.residue_2106_feed_shares(
      base_fix[0L, ],
      classes = r_cls
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.check_residue_2106_classes(classes = r_cls)),
    "restricted"
  )

  # Bug 12: unvalidated custom residue_class aborts rather than breaking partition
  bad_cls <- dplyr::mutate(
    whep:::.residue_2106_crop_classes(),
    residue_class = ifelse(
      .data$item_cbs_code_crop == 2555L,
      "woody",
      .data$residue_class
    )
  )
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(base_fix, classes = bad_cls),
    class = "whep_residue_2106_invalid_class"
  )
  testthat::expect_error(
    whep:::.diagnose_residue_2106(base_fix, classes = bad_cls),
    class = "whep_residue_2106_invalid_class"
  )
  na_cls <- dplyr::mutate(
    whep:::.residue_2106_crop_classes(),
    residue_class = replace(.data$residue_class, 1L, NA_character_)
  )
  testthat::expect_error(
    whep:::.residue_2106_feed_shares(base_fix, classes = na_cls),
    class = "whep_residue_2106_invalid_class"
  )

  # Bug 13: Inf in value or value_dm is filtered so mass conservation always holds
  inf_res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2020L, "CHN-1950-2025", 2555L,               2106L,                  Inf,    886,
    2020L, "CHN-1950-2025", 2605L,               2106L,                  1000,   Inf,
    2020L, "CHN-1950-2025", 2531L,               2106L,                  1000,   200
  )
  sh_inf <- whep:::.residue_2106_feed_shares(inf_res, unclassified = "abort")
  dg_inf <- whep:::.diagnose_residue_2106(inf_res, unclassified = "abort")
  testthat::expect_equal(sh_inf$gross_dm_t, 200)
  testthat::expect_equal(
    sh_inf$gross_dm_t,
    sh_inf$recovered_dm_t + sh_inf$soil_dm_t
  )
  testthat::expect_equal(
    sh_inf$recovered_dm_t,
    sh_inf$feed_dm_t + sh_inf$other_uses_dm_t
  )
  testthat::expect_equal(dg_inf$gross_dm_t, 200)
  testthat::expect_equal(
    dg_inf$gross_dm_t,
    dg_inf$recovered_dm_t + dg_inf$soil_dm_t
  )
})

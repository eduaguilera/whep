# Direct offline unit and invariant tests for `R/cbs_balance.R`.
# Complements `test_cbs_fill_destinies.R` and `test_build_cbs.R` by exercising
# key dispatch, skeleton/interpolation branches, dense source indexing,
# Stone-Byron SD/pivoting/seeding/conservation, default-destiny/clamp repairs,
# output formatting, and caller `data.table` immutability.

# -- Territorial key dispatch --------------------------------------------------

testthat::test_that(".cbs_bal_key and .cbs_sb_key_col follow key priority", {
  df_pol <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    area_code = 203L,
    reporting_polity_code = "ESP-1800-2025"
  )
  df_area <- tibble::tibble(
    area_code = 203L,
    reporting_polity_code = "ESP-1800-2025"
  )
  df_rep <- tibble::tibble(reporting_polity_code = "ESP-1800-2025")
  df_none <- tibble::tibble(year = 2010L)

  testthat::expect_identical(whep:::.cbs_bal_key(df_pol), "polity_code")
  testthat::expect_identical(whep:::.cbs_bal_key(df_area), "area_code")
  testthat::expect_identical(
    whep:::.cbs_bal_key(df_rep),
    "reporting_polity_code"
  )
  testthat::expect_identical(whep:::.cbs_bal_key(df_none), "polity_code")

  # .cbs_sb_key_col prefers polity_code when reporting_polity_code is absent,
  # reporting_polity_code when both exist without NA, and falls back when NA.
  df_only_pol <- tibble::tibble(polity_code = "ESP-1800-2025", area_code = 203L)
  df_rep_na <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    reporting_polity_code = NA_character_,
    area_code = 203L
  )
  df_both_na <- tibble::tibble(
    polity_code = NA_character_,
    reporting_polity_code = NA_character_,
    area_code = 203L
  )
  testthat::expect_identical(whep:::.cbs_sb_key_col(df_only_pol), "polity_code")
  testthat::expect_identical(
    whep:::.cbs_sb_key_col(df_pol),
    "reporting_polity_code"
  )
  testthat::expect_identical(whep:::.cbs_sb_key_col(df_rep_na), "polity_code")
  testthat::expect_identical(whep:::.cbs_sb_key_col(df_both_na), "area_code")
  testthat::expect_identical(whep:::.cbs_sb_key_col(df_none), "polity_code")
})

# -- Destiny share computation & area lookup -----------------------------------

testthat::test_that(".compute_destiny_shares conserves shares and guards DT copy", {
  items <- whep::items_full
  opr_item <- items$item_cbs[
    !is.na(items$comm_group) & items$comm_group == "Other processing residues"
  ][1L]
  opr_code <- items$item_cbs_code[
    !is.na(items$comm_group) & items$comm_group == "Other processing residues"
  ][1L]

  # Empty input returns 0-row data.table with numeric dest_share
  empty_dt <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = numeric(),
    element = character(),
    value = numeric()
  )
  empty_out <- whep:::.compute_destiny_shares(empty_dt, key_col = "polity_code")
  testthat::expect_true(data.table::is.data.table(empty_out))
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_true(is.double(empty_out$dest_share))

  dt_in <- data.table::data.table(
    year = c(rep(2015L, 6L), 2015L, 2015L, 2015L, 2015L),
    polity_code = rep("ESP-1800-2025", 10L),
    item_cbs = c(
      rep("Wheat and products", 6L),
      rep("Barley and products", 2L),
      rep(opr_item, 2L)
    ),
    item_cbs_code = c(
      rep(2511, 6L),
      rep(2513, 2L),
      rep(opr_code, 2L)
    ),
    element = c(
      "food",
      "feed",
      "seed",
      "other_uses",
      "processing",
      "processing_primary",
      "food",
      "feed",
      "food",
      "feed"
    ),
    value = c(40, 20, 10, 5, 15, 10, 0, 0, 0, 0)
  )
  snap_in <- serialize(dt_in, NULL)

  # .copy = TRUE must not mutate caller data.table
  out <- whep:::.compute_destiny_shares(
    dt_in,
    .copy = TRUE,
    key_col = "polity_code"
  )
  testthat::expect_identical(serialize(dt_in, NULL), snap_in)
  testthat::expect_false("dest_share" %in% names(dt_in))

  # Share conservation invariant on positive group (6 destiny elements)
  wheat_sh <- out$dest_share[out$item_cbs_code == 2511]
  testthat::expect_equal(sum(wheat_sh), 1, tolerance = 1e-12)
  testthat::expect_equal(
    wheat_sh,
    c(0.4, 0.2, 0.1, 0.05, 0.15, 0.1),
    tolerance = 1e-12
  )

  # All-zero sum_dests gives NA_real_ (not NaN) on non-OPR item
  barley_sh <- out$dest_share[out$item_cbs_code == 2513]
  testthat::expect_true(all(is.na(barley_sh)))
  testthat::expect_false(any(is.nan(barley_sh)))

  # OPR item assigns 1 to feed and 0 to food even when value == 0
  opr_out <- out[out$item_cbs == opr_item]
  testthat::expect_equal(
    opr_out$dest_share[match(c("feed", "food"), opr_out$element)],
    c(1, 0)
  )
})

testthat::test_that(".cbs_destiny_area_lookup and .set_cbs_area_label handle edge labels", {
  # Missing area column returns NULL and .set_cbs_area_label orders year+key
  no_area <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    year = 2015L,
    dest_share = 0.5
  )
  testthat::expect_null(
    whep:::.cbs_destiny_area_lookup(no_area, "polity_code")
  )
  reordered <- whep:::.set_cbs_area_label(
    data.table::copy(no_area),
    NULL,
    "polity_code"
  )
  testthat::expect_identical(names(reordered)[1:2], c("year", "polity_code"))

  # Multi-label without `source` column ranks by (year, area) deterministically
  no_src <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1919-2025"),
    year = c(2010L, 2005L, 2010L),
    area = c("Spain B", "Spain A", NA_character_)
  )
  lut_nosrc <- whep:::.cbs_destiny_area_lookup(no_src, "polity_code")
  testthat::expect_identical(nrow(lut_nosrc), 1L)
  testthat::expect_identical(lut_nosrc$area, "Spain A")

  # Known source outranks unknown source; single-label key preserved alongside
  with_src <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "DEU-1990-2025"),
    year = c(2000L, 2010L, 2010L),
    area = c("Spain unknown", "Spain trade", "Germany"),
    source = c("custom_unranked", "FAOSTAT_trade", "custom_unranked")
  )
  lut_src <- whep:::.cbs_destiny_area_lookup(with_src, "polity_code")
  testthat::expect_identical(
    lut_src$area[match(
      c("ESP-1800-2025", "DEU-1990-2025"),
      lut_src$polity_code
    )],
    c("Spain trade", "Germany")
  )

  # .set_cbs_area_label attaches area in-place and places year, area, key first
  attached <- whep:::.set_cbs_area_label(
    data.table::copy(no_area),
    lut_src,
    "polity_code"
  )
  testthat::expect_identical(
    names(attached)[1:3],
    c("year", "area", "polity_code")
  )
  testthat::expect_identical(attached$area, "Spain trade")
})

# -- Skeleton preparation, dedup, and linear interpolation ---------------------

testthat::test_that(".prep_destiny_skeleton and .finish_destiny_skeleton cover all branches", {
  by_cols <- c(
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element",
    "elem_cat"
  )
  join_keys <- c("year", "polity_code", "item_cbs", "item_cbs_code", "element")

  # 1. Complete branch with reused grp (single elem_cat, no dups, all kept)
  bal_c <- data.table::data.table(
    year = c(2010L, 2011L),
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "domestic_supply",
    value = c(100, 120)
  )
  dest_c <- data.table::data.table(
    year = c(2010L, 2011L),
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "food",
    elem_cat = "destiny",
    dest_share = c(0.8, 0.7),
    value = c(80L, 84L),
    source = "FBS",
    extra_drop = 1L
  )
  skel_c <- whep:::.prep_destiny_skeleton(
    bal_c,
    data.table::copy(dest_c),
    by_cols,
    join_keys,
    "polity_code"
  )
  testthat::expect_identical(skel_c$status, "complete")
  testthat::expect_false(is.null(skel_c$grp))
  testthat::expect_false("extra_drop" %in% names(skel_c$dt))
  testthat::expect_true(is.double(skel_c$dt$value))

  # 2. Full branch (!one_elem_cat: mixed elem_cat for same key-item-element)
  # Includes duplicate keys with NaN mean and an anchor year outside DS.
  dest_full <- data.table::data.table(
    year = c(2009L, 2010L, 2010L),
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "food",
    elem_cat = c("destiny", "destiny", "other_cat"),
    dest_share = c(0.6, NA_real_, NA_real_),
    value = c(60, 0, 0),
    source = c("S0", "S1", "S2")
  )
  skel_f <- whep:::.prep_destiny_skeleton(
    bal_c,
    data.table::copy(dest_full),
    by_cols,
    join_keys,
    "polity_code"
  )
  testthat::expect_identical(skel_f$status, "full")
  target_f <- skel_f$sub_ds[
    skel_f$sub_el,
    on = skel_f$grp_cols,
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  fin_f <- whep:::.finish_destiny_skeleton(skel_f, target_f, by_cols, join_keys)
  # Anchor year 2009 kept + target years 2010 & 2011; 2010 NaN -> NA_real_
  testthat::expect_true(2009L %in% fin_f$year)
  testthat::expect_true(2011L %in% fin_f$year)
  sh_2010 <- fin_f$dest_share[fin_f$year == 2010L]
  testthat::expect_true(all(is.na(sh_2010)))
  testthat::expect_false(any(is.nan(sh_2010)))

  # 3. .dedup_destiny_shares() non-dup coercions (integer/NA/NaN -> double/0/NA)
  dt_coerce <- data.table::data.table(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = "food",
    elem_cat = "destiny",
    dest_share = NaN,
    value = NA_integer_,
    source = "FBS",
    drop_me = "x"
  )
  ded_nd <- whep:::.dedup_destiny_shares(
    dt_coerce,
    dt_coerce[, ..by_cols],
    by_cols,
    join_keys,
    has_dups = FALSE
  )
  testthat::expect_false("drop_me" %in% names(ded_nd))
  testthat::expect_identical(ded_nd$value, 0)
  testthat::expect_true(is.na(ded_nd$dest_share) && !is.nan(ded_nd$dest_share))

  # 4. .dedup_destiny_shares() has_dups = TRUE with distinct elem_cat per key
  dt_dup_ec <- data.table::data.table(
    year = c(2010L, 2010L, 2010L),
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    element = c("food", "food", "feed"),
    elem_cat = c("dest_a", "dest_a", "dest_b"),
    dest_share = c(0.6, 0.8, 0.3),
    value = c(60, 80, 30),
    source = c("FIRST", "SECOND", "THIRD")
  )
  el_tbl <- unique(dt_dup_ec[, ..by_cols])
  ded_d <- whep:::.dedup_destiny_shares(
    dt_dup_ec,
    el_tbl,
    by_cols,
    join_keys,
    has_dups = TRUE
  )
  food_r <- ded_d[ded_d$element == "food"]
  feed_r <- ded_d[ded_d$element == "feed"]
  testthat::expect_equal(food_r$dest_share, 0.7, tolerance = 1e-12)
  testthat::expect_equal(food_r$value, 140)
  testthat::expect_identical(food_r$source, "FIRST")
  testthat::expect_identical(food_r$elem_cat, "dest_a")
  testthat::expect_identical(feed_r$elem_cat, "dest_b")
})

testthat::test_that(".fill_dest_share_linear handles non-uniform gaps, ties, and isolation", {
  # Empty and no-NA fast exits
  empty_dt <- data.table::data.table(
    polity_code = character(),
    element = character(),
    year = integer(),
    dest_share = numeric()
  )
  testthat::expect_identical(
    nrow(whep:::.fill_dest_share_linear(empty_dt, c("polity_code", "element"))),
    0L
  )

  # Unsorted input with non-uniform gap (2000 -> 2001 -> 2004: frac = 1/4),
  # leading/trailing NAs, an all-NA group (must stay NA, never leak from ESP),
  # and a duplicate-year tie (denom == 0 must not become NaN/Inf).
  dt <- data.table::data.table(
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025",
      "DEU-1990-2025",
      "DEU-1990-2025",
      "DEU-1990-2025"
    ),
    element = rep("food", 10L),
    year = c(
      2005L,
      2001L,
      2000L,
      2004L,
      1999L,
      2000L,
      2001L,
      2000L,
      2000L,
      2000L
    ),
    dest_share = c(
      NA_real_,
      NA_real_,
      0.2,
      0.6,
      NA_real_,
      NA_real_,
      NA_real_,
      0.4,
      NA_real_,
      0.8
    )
  )

  out <- whep:::.fill_dest_share_linear(dt, c("polity_code", "element"))

  esp <- out[out$polity_code == "ESP-1800-2025"]
  # Ordered years: 1999 (NOCB 0.2), 2000 (0.2), 2001 (0.2 + 0.4 * 1/4 = 0.3),
  # 2004 (0.6), 2005 (LOCF 0.6)
  testthat::expect_identical(esp$year, c(1999L, 2000L, 2001L, 2004L, 2005L))
  testthat::expect_equal(
    esp$dest_share,
    c(0.2, 0.2, 0.3, 0.6, 0.6),
    tolerance = 1e-12
  )

  # FRA all-NA group stays NA (zero cross-group leakage)
  fra <- out[out$polity_code == "FRA-1919-2025"]
  testthat::expect_true(all(is.na(fra$dest_share)))

  # DEU duplicate year (denom == 0) stays NA rather than NaN/Inf
  deu_na <- out[out$polity_code == "DEU-1990-2025"]$dest_share
  testthat::expect_false(any(is.nan(deu_na) | is.infinite(deu_na)))
})

testthat::test_that(".compute_global_dest_shares and .cbs_fill_destinies guard DT & zero cases", {
  # All-zero/NA input returns 0-row typed global share DT
  dt_zero <- data.table::data.table(
    year = c(2010L, 2010L),
    item_cbs = c("Wheat and products", "Wheat and products"),
    item_cbs_code = c(2511, 2511),
    element = c("food", "feed"),
    value = c(0, NA_real_)
  )
  gs_empty <- whep:::.compute_global_dest_shares(dt_zero)
  testthat::expect_identical(nrow(gs_empty), 0L)
  testthat::expect_true("dest_share_global" %in% names(gs_empty))

  # .cbs_fill_destinies does not mutate a caller data.table; filters blank area
  cbs_dt <- data.table::data.table(
    year = c(2010L, 2010L, 2010L, 2010L, 2010L, 2010L),
    area = c("Spain", "Spain", "Spain", "", "", ""),
    polity_code = c(
      rep("ESP-1800-2025", 3L),
      rep("FRA-1919-2025", 3L)
    ),
    item_cbs = rep("Wheat and products", 6L),
    item_cbs_code = rep(2511, 6L),
    element = c(
      "domestic_supply",
      "food",
      "feed",
      "domestic_supply",
      "food",
      "feed"
    ),
    value = c(100L, 70L, 30L, 50L, 25L, 25L),
    source = rep("FBS", 6L)
  )
  snap_dt <- serialize(cbs_dt, NULL)
  res <- whep:::.cbs_fill_destinies(cbs_dt)
  testthat::expect_identical(serialize(cbs_dt, NULL), snap_dt)
  testthat::expect_true(is.double(res$value))
  # Blank-area rows are dropped when area column is present
  testthat::expect_identical(unique(res$polity_code), "ESP-1800-2025")
  testthat::expect_equal(
    sum(res$value[res$element != "domestic_supply"]),
    100,
    tolerance = 1e-12
  )
})

testthat::test_that(".interpolate_destiny_shares handles partial skeleton on polity_code & area_code", {
  # ESP is complete (2010, 2011 have both food & feed); FRA is partial (2011
  # has domestic_supply but no destiny rows). Verify exact parity between
  # polity_code and area_code joins and DT immutability under .copy = TRUE.
  bal_pol <- data.table::data.table(
    year = c(2010L, 2011L, 2010L, 2011L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025"
    ),
    item_cbs = rep("Wheat and products", 4L),
    item_cbs_code = rep(2511, 4L),
    element = rep("domestic_supply", 4L),
    value = c(100, 120, 200, 300),
    source = rep("FBS", 4L),
    elem_cat = rep("balance", 4L)
  )
  dest_pol <- data.table::data.table(
    year = c(2010L, 2010L, 2011L, 2011L, 2010L, 2010L),
    polity_code = c(
      rep("ESP-1800-2025", 4L),
      rep("FRA-1919-2025", 2L)
    ),
    item_cbs = rep("Wheat and products", 6L),
    item_cbs_code = rep(2511, 6L),
    element = c("food", "feed", "food", "feed", "food", "feed"),
    value = c(80, 20, 90, 30, 120, 80),
    source = rep("FBS", 6L),
    elem_cat = rep("destiny", 6L),
    dest_share = c(0.8, 0.2, 0.75, 0.25, 0.6, 0.4)
  )
  snap_dest <- serialize(dest_pol, NULL)

  out_pol <- whep:::.interpolate_destiny_shares(
    bal_pol,
    dest_pol,
    .copy = TRUE,
    key_col = "polity_code"
  )
  testthat::expect_identical(serialize(dest_pol, NULL), snap_dest)
  fra_2011 <- out_pol[
    out_pol$polity_code == "FRA-1919-2025" & out_pol$year == 2011L
  ]
  testthat::expect_equal(
    fra_2011$dest_share[match(c("food", "feed"), fra_2011$element)],
    c(0.6, 0.4),
    tolerance = 1e-12
  )

  # Same fixture keyed on area_code hits the explicit area_code join arm
  map_ac <- c("ESP-1800-2025" = 203L, "FRA-1919-2025" = 68L)
  bal_ac <- data.table::copy(bal_pol)[,
    area_code := unname(map_ac[polity_code])
  ][, polity_code := NULL]
  dest_ac <- data.table::copy(dest_pol)[,
    area_code := unname(map_ac[polity_code])
  ][, polity_code := NULL]
  out_ac <- whep:::.interpolate_destiny_shares(
    bal_ac,
    dest_ac,
    .copy = TRUE,
    key_col = "area_code"
  )
  fra_ac <- out_ac[out_ac$area_code == 68L & out_ac$year == 2011L]
  testthat::expect_equal(
    fra_ac$dest_share[match(c("food", "feed"), fra_ac$element)],
    c(0.6, 0.4),
    tolerance = 1e-12
  )
})

# -- Dense source lookup & final balance melt ----------------------------------

testthat::test_that(".cbs_encode_key_pair covers character, bounded int, and match fallback", {
  # Character branch
  ec <- whep:::.cbs_encode_key_pair(c("b", "z", "a"), c("a", "b", "a"))
  testthat::expect_identical(ec$k, 2L)
  testthat::expect_identical(ec$x, c(1L, NA_integer_, 0L))
  testthat::expect_identical(ec$y, c(0L, 1L, 0L))

  # Bounded integer / whole double branch (span <= 65536)
  ei <- whep:::.cbs_encode_key_pair(
    c(2015, 2020, 2010.5, 2010),
    c(2010L, 2015L)
  )
  testthat::expect_identical(ei$k, 2L)
  testthat::expect_identical(ei$x, c(1L, NA_integer_, NA_integer_, 0L))
  testthat::expect_identical(ei$y, c(0L, 1L))

  # Fractional double fallback to match()
  ef <- whep:::.cbs_encode_key_pair(c(1.5, 2.5, 3.5), c(2.5, 1.5))
  testthat::expect_identical(ef$k, 2L)
  testthat::expect_identical(ef$x, c(1L, 0L, NA_integer_))
  testthat::expect_identical(ef$y, c(0L, 1L))

  # Large span (> 65536) fallback to match()
  es <- whep:::.cbs_encode_key_pair(c(100000L, 1L, 5L), c(1L, 100000L))
  testthat::expect_identical(es$k, 2L)
  testthat::expect_identical(es$x, c(1L, 0L, NA_integer_))
})

testthat::test_that(".cbs_dense_src_idx handles duplicates, factor elements, and NA keys", {
  cbs_wide <- data.table::data.table(
    year = c(2015L, 2016L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2511L),
    food = c(100, 200),
    feed = c(50, 0)
  )
  measure_cols <- c("food", "feed")
  nz_list <- list(c(1L, 2L), 1L)

  # Duplicate key in src_lookup: dedup_src = FALSE -> NULL; TRUE -> first wins
  src_dup <- data.table::data.table(
    year = c(2015L, 2015L, 2015L),
    polity_code = rep("ESP-1800-2025", 3L),
    item_cbs_code = rep(2511L, 3L),
    element = factor(c("food", "food", "feed")),
    source = c("FIRST", "SECOND", "FEED_SRC")
  )
  testthat::expect_null(
    whep:::.cbs_dense_src_idx(
      cbs_wide,
      nz_list,
      measure_cols,
      src_dup,
      "polity_code",
      dedup_src = FALSE
    )
  )
  idx_ded <- whep:::.cbs_dense_src_idx(
    cbs_wide,
    nz_list,
    measure_cols,
    src_dup,
    "polity_code",
    dedup_src = TRUE
  )
  # Row 1 food -> row 1 ("FIRST"), row 2 food -> NA, row 1 feed -> row 3
  testthat::expect_identical(idx_ded, c(1L, NA_integer_, 3L))

  # Any NA in key columns returns NULL so caller falls back to merge()
  for (col in c("year", "polity_code", "item_cbs_code", "element")) {
    src_na <- data.table::copy(src_dup[c(1L, 3L)])
    src_na[[col]][1L] <- NA
    testthat::expect_null(
      whep:::.cbs_dense_src_idx(
        cbs_wide,
        nz_list,
        measure_cols,
        src_na,
        "polity_code",
        dedup_src = TRUE
      )
    )
  }
})

testthat::test_that(".cbs_final_melt_src handles no-extra src and column collisions", {
  cbs_wide <- data.table::data.table(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    item_cbs = "Wheat and products",
    food = 100,
    feed = 0,
    ds_destinies = 100,
    balance = 0,
    balance2 = 0,
    multi_type = NA_character_,
    default_destiny = "Food",
    destiny_replacement = "ok",
    check = TRUE
  )
  merge_cols <- c("year", "polity_code", "item_cbs_code", "element")

  # src_lookup with no extra columns drops diagnostics and melts non-zeros
  src_min <- data.table::data.table(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "food"
  )
  out_min <- whep:::.cbs_final_melt_src(
    data.table::copy(cbs_wide),
    src_min,
    merge_cols,
    "polity_code"
  )
  testthat::expect_identical(nrow(out_min), 1L)
  testthat::expect_identical(out_min$element, "food")
  testthat::expect_false(any(
    c("ds_destinies", "balance", "balance2", "check") %in% names(out_min)
  ))

  # Column collision (item_cbs also in src_lookup) triggers merge fallback
  src_col <- data.table::data.table(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "food",
    item_cbs = "Wheat and products",
    source = "COLLIDE_SRC"
  )
  out_col <- whep:::.cbs_final_melt_src(
    data.table::copy(cbs_wide),
    src_col,
    merge_cols,
    "polity_code"
  )
  testthat::expect_identical(out_col$source, "COLLIDE_SRC")
})

# -- Final balance dispatch, defer_balance, and DT immutability ----------------

testthat::test_that(".cbs_final_balance supports defer_balance, arg check, and DT immutability", {
  cbs_dt <- data.table::data.table(
    year = rep(2017L, 5L),
    polity_code = rep("ESP-1800-2025", 5L),
    item_cbs = rep("Wheat and products", 5L),
    item_cbs_code = rep(2511L, 5L),
    element = c("production", "import", "export", "domestic_supply", "food"),
    value = c(100, 20, 10, 110, 105),
    source = c(
      "FAOSTAT_prod",
      "FAOSTAT_trade",
      "FAOSTAT_trade",
      "FAOSTAT_FBS_New",
      "FAOSTAT_FBS_New"
    ),
    fao_flag = c("A", "A", "A", "E", "E")
  )
  snap <- serialize(cbs_dt, NULL)

  # Invalid method_balance aborts
  testthat::expect_error(
    whep:::.cbs_final_balance(
      cbs_dt,
      years = 2017L,
      method_balance = "unknown_mode"
    ),
    class = "rlang_error"
  )

  # defer_balance = TRUE skips Stone-Byron solver and returns raw passthrough
  def_out <- whep:::.cbs_final_balance(
    cbs_dt,
    years = 2017L,
    method_balance = "stone_byron_exact",
    defer_balance = TRUE
  )
  testthat::expect_false("method_balance" %in% names(def_out))
  testthat::expect_null(attr(def_out, "balance_reconciliation"))
  testthat::expect_equal(def_out$value[def_out$element == "food"], 105)
  testthat::expect_identical(serialize(cbs_dt, NULL), snap)

  # defer_balance = FALSE runs Stone-Byron and attaches diagnostics
  rec_out <- whep:::.cbs_final_balance(
    cbs_dt,
    years = 2017L,
    method_balance = "stone_byron_exact",
    defer_balance = FALSE
  )
  testthat::expect_true(all(rec_out$method_balance == "stone_byron_exact"))
  diag <- attr(rec_out, "balance_reconciliation")
  testthat::expect_s3_class(diag, "tbl_df")
  testthat::expect_identical(diag$method_balance, "stone_byron_exact")
  testthat::expect_lt(diag$max_abs_residual, 1e-6)
  testthat::expect_identical(serialize(cbs_dt, NULL), snap)

  # Legacy mode also leaves caller data.table untouched
  leg_out <- whep:::.cbs_final_balance(
    cbs_dt,
    years = 2017L,
    method_balance = "legacy"
  )
  testthat::expect_gt(nrow(leg_out), 0L)
  testthat::expect_identical(serialize(cbs_dt, NULL), snap)
})

# -- Stone-Byron SD computation, pivoting, seeding, and conservation -----------

testthat::test_that(".cbs_sb_elem_sd enforces source, flag, unc_lookup, and floor hierarchy", {
  keys <- c("year", "polity_code", "item_cbs_code")

  # Empty input returns numeric(0)
  empty_el <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    source = character(),
    fao_flag = character()
  )
  testthat::expect_identical(
    whep:::.cbs_sb_elem_sd(empty_el, keys),
    numeric(0)
  )

  elem_dt <- data.table::data.table(
    year = rep(2015L, 8L),
    polity_code = rep("ESP-1800-2025", 8L),
    item_cbs_code = c(2511L, 2512L, 2513L, 2514L, 2515L, 2516L, 2517L, 2518L),
    element = c(
      "production",
      "production",
      "production",
      "production",
      "production",
      "unknown_elem",
      "food",
      "feed"
    ),
    value = c(100, 100, 100, 100, 100, 100, 0, NA_real_),
    source = c(
      "FAOSTAT_prod",
      "Processed",
      "historical_fill_ssm",
      "FAOSTAT_prod",
      "FAOSTAT_prod",
      "FAOSTAT_prod",
      "FAOSTAT_FBS_New",
      "FAOSTAT_FBS_New"
    ),
    fao_flag = c(
      NA_character_,
      NA_character_,
      NA_character_,
      "E",
      "M",
      NA,
      NA,
      NA
    )
  )

  # unc_lookup keyed on reporting_polity_code overrides row 4 (flag E) and
  # ignores non-positive/Inf values on row 1.
  unc <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element,     ~value_sd_log,
    2015L, "ESP-1800-2025",        2511L,          "production", 0,
    2015L, "ESP-1800-2025",        2511L,          "production", Inf,
    2015L, "ESP-1800-2025",        2514L,          "production", 0.42
  )

  sds <- whep:::.cbs_sb_elem_sd(elem_dt, keys, unc_lookup = unc)
  # Row 1: official production (0.03), invalid unc ignored -> 100 * 0.03 = 3
  # Row 2: derived "Processed" -> pmax(0.03, 0.25) * 100 = 25
  # Row 3: derived "historical_fill_*" -> 25
  # Row 4: unc_lookup 0.42 overrides fao_flag "E" (0.15) -> 42
  # Row 5: fao_flag "M" (NA obs_sd_log) falls back to official 0.03 -> 3
  # Row 6: unknown element defaults to 0.25 -> 25
  # Row 7: value == 0 floored at 1e-3
  # Row 8: NA value stays NA_real_
  testthat::expect_equal(
    sds[1:7],
    c(3, 25, 25, 42, 3, 25, 1e-3),
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(sds[8L]))

  # Without unc_lookup, row 4 uses fao_flag "E" -> 0.15 * 100 = 15
  sds_no_unc <- whep:::.cbs_sb_elem_sd(elem_dt, keys, unc_lookup = NULL)
  testthat::expect_equal(sds_no_unc[4L], 15, tolerance = 1e-12)

  # Reverse key mapping: elem_dt keyed on reporting_polity_code, unc on polity_code
  elem_rep <- data.table::copy(elem_dt[4L])
  data.table::setnames(elem_rep, "polity_code", "reporting_polity_code")
  unc_pol <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2514L,
    element = "production",
    value_sd_log = 0.33
  )
  testthat::expect_equal(
    whep:::.cbs_sb_elem_sd(
      elem_rep,
      c("year", "reporting_polity_code", "item_cbs_code"),
      unc_lookup = unc_pol
    ),
    33,
    tolerance = 1e-12
  )
})

testthat::test_that(".cbs_reconcile_stone_byron closes balance across modes, duplicates, and seeding", {
  testthat::skip_if_not_installed("pointblank")

  # Pick one item per default_destiny target (Feed, Food, Other_uses, Processing)
  # plus one item with NA default_destiny.
  items <- whep::items_full
  pick_code <- function(dd) {
    as.integer(items$item_cbs_code[
      !is.na(items$default_destiny) &
        items$default_destiny == dd &
        !is.na(items$item_cbs_code)
    ][1L])
  }
  c_feed <- pick_code("Feed")
  c_food <- pick_code("Food")
  c_oth <- pick_code("Other_uses")
  c_proc <- pick_code("Processing")
  c_na <- as.integer(items$item_cbs_code[
    is.na(items$default_destiny) & !is.na(items$item_cbs_code)
  ][1L])

  # Multi-key input exercising:
  # - Key 1 (c_food): unbalanced supply > use with duplicate production rows
  #   carrying mixed flags ("A" and "E"), plus positive stock_variation
  # - Key 2 (c_feed): supply-only -> seeds `feed` with WHEP_default_destiny
  # - Key 3 (c_oth): supply-only -> seeds `other_uses`
  # - Key 4 (c_proc): supply-only -> seeds `processing`
  # - Key 5 (c_na): supply-only with NA default_destiny -> no seeding
  # - Key 6 (2511L): use-only key (no supply rows -> synthetic NA supply col)
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2016L, "ESP-1800-2025", c_food,         "production",      60,     "FAOSTAT_prod",    "A",
    2016L, "ESP-1800-2025", c_food,         "production",      40,     "FAOSTAT_CBS",     "E",
    2016L, "ESP-1800-2025", c_food,         "import",          20,     "FAOSTAT_trade",   "A",
    2016L, "ESP-1800-2025", c_food,         "export",          10,     "FAOSTAT_trade",   "A",
    2016L, "ESP-1800-2025", c_food,         "stock_variation", 5,      "FAOSTAT_FBS_New", "I",
    2016L, "ESP-1800-2025", c_food,         "food",            90,     "FAOSTAT_FBS_New", "I",
    2016L, "ESP-1800-2025", c_feed,         "production",      80,     "FAOSTAT_prod",    "A",
    2016L, "ESP-1800-2025", c_oth,          "production",      50,     "FAOSTAT_prod",    "A",
    2016L, "ESP-1800-2025", c_proc,         "production",      40,     "FAOSTAT_prod",    "A",
    2016L, "ESP-1800-2025", c_na,           "production",      30,     "FAOSTAT_prod",    "A",
    2016L, "FRA-1919-2025", 2511L,          "food",            70,     "FAOSTAT_FBS_New", "I"
  )

  # Exact mode (tibble in -> tibble out)
  res_ex <- whep:::.cbs_reconcile_stone_byron(
    cbs,
    method_balance = "stone_byron_exact"
  )
  testthat::expect_s3_class(res_ex, "tbl_df")
  pointblank::expect_col_vals_equal(
    res_ex,
    "method_balance",
    "stone_byron_exact"
  )
  # Zero discrepancy and no method_cbs_account == "source" -> no disc rows
  testthat::expect_false("balance_discrepancy" %in% res_ex$element)

  # Seeded default destinies exist with provenance "WHEP_default_destiny"
  seeded <- dplyr::filter(res_ex, .data$source == "WHEP_default_destiny")
  testthat::expect_setequal(
    seeded$item_cbs_code,
    c(c_feed, c_oth, c_proc)
  )
  testthat::expect_identical(
    seeded$element[match(c(c_feed, c_oth, c_proc), seeded$item_cbs_code)],
    c("feed", "other_uses", "processing")
  )
  testthat::expect_false(c_na %in% seeded$item_cbs_code)

  # Duplicate production rows folded fao_flag ("A" + "E" -> .fold_fao_flag)
  prod_flg <- res_ex$fao_flag[
    res_ex$item_cbs_code == c_food & res_ex$element == "production"
  ]
  testthat::expect_identical(prod_flg, whep:::.fold_fao_flag(c("A", "E")))

  # Conservation invariant on every balanced key in exact mode
  wide_ex <- res_ex |>
    dplyr::filter(.data$item_cbs_code %in% c(c_food, c_feed, c_oth, c_proc)) |>
    tidyr::pivot_wider(
      id_cols = c("year", "polity_code", "item_cbs_code"),
      names_from = "element",
      values_from = "value",
      values_fill = 0
    ) |>
    whep::ensure_columns(
      tibble::tibble(
        production = double(),
        import = double(),
        export = double(),
        stock_variation = double(),
        food = double(),
        feed = double(),
        other_uses = double(),
        processing = double(),
        domestic_supply = double()
      ),
      defaults = list(
        production = 0,
        import = 0,
        export = 0,
        stock_variation = 0,
        food = 0,
        feed = 0,
        other_uses = 0,
        processing = 0,
        domestic_supply = 0
      )
    )
  sup_net <- wide_ex$production +
    wide_ex$import -
    wide_ex$export -
    wide_ex$stock_variation
  use_sum <- wide_ex$food +
    wide_ex$feed +
    wide_ex$other_uses +
    wide_ex$processing
  testthat::expect_equal(wide_ex$domestic_supply, use_sum, tolerance = 1e-6)
  testthat::expect_equal(sup_net, wide_ex$domestic_supply, tolerance = 1e-6)

  # Discrepancy mode: supply - use - balance_discrepancy == 0 on every key
  res_disc <- whep:::.cbs_reconcile_stone_byron(
    cbs,
    method_balance = "stone_byron_discrepancy"
  )
  testthat::expect_true("balance_discrepancy" %in% res_disc$element)
  wide_d <- res_disc |>
    dplyr::filter(.data$item_cbs_code == c_food) |>
    tidyr::pivot_wider(
      id_cols = c("year", "polity_code", "item_cbs_code"),
      names_from = "element",
      values_from = "value",
      values_fill = 0
    )
  testthat::expect_equal(
    wide_d$production +
      wide_d$import -
      wide_d$export -
      wide_d$stock_variation -
      wide_d$domestic_supply,
    wide_d$balance_discrepancy,
    tolerance = 1e-6
  )

  # method_cbs_account == "source" forces balance_discrepancy emission in exact
  cbs_src_acc <- dplyr::mutate(cbs, method_cbs_account = "source")
  res_acc <- whep:::.cbs_reconcile_stone_byron(
    cbs_src_acc,
    method_balance = "stone_byron_exact"
  )
  testthat::expect_true("balance_discrepancy" %in% res_acc$element)

  # data.table in -> immutable data.table out
  cbs_dt <- data.table::as.data.table(cbs[1:6, ])
  snap <- serialize(cbs_dt, NULL)
  res_dt <- whep:::.cbs_reconcile_stone_byron(
    cbs_dt,
    method_balance = "stone_byron_exact"
  )
  testthat::expect_true(data.table::is.data.table(res_dt))
  testthat::expect_identical(serialize(cbs_dt, NULL), snap)

  # Supply-only (no use cols) and use-only (no supply cols) without source/flag
  sup_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2016L, "ESP-1800-2025", c_na,           "production", 10,
    2016L, "ESP-1800-2025", c_na,           "production", 15
  )
  res_so <- whep:::.cbs_reconcile_stone_byron(
    sup_only,
    method_balance = "stone_byron_discrepancy"
  )
  testthat::expect_true("domestic_supply" %in% res_so$element)

  use_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2016L, "ESP-1800-2025", 2511L,          "food",   NA_real_,
    2016L, "ESP-1800-2025", 2511L,          "food",   NA_real_
  )
  res_uo <- whep:::.cbs_reconcile_stone_byron(
    use_only,
    method_balance = "stone_byron_discrepancy"
  )
  testthat::expect_true(is.na(res_uo$value[res_uo$element == "food"]))

  # Invalid method_balance aborts
  testthat::expect_error(
    whep:::.cbs_reconcile_stone_byron(cbs, method_balance = "legacy"),
    class = "rlang_error"
  )
})

# -- Default destiny repair & final balance clamping ---------------------------

testthat::test_that(".fill_default_destiny allocates residual across all 4 targets with 0 floor", {
  dt <- data.table::data.table(
    default_destiny = c(
      "Feed",
      "Food",
      "Other_uses",
      "Processing",
      "Feed",
      "Food"
    ),
    domestic_supply = c(100, 100, 100, 100, 50, 100),
    food = c(20, 0, 10, 0, 80, 10),
    feed = c(0, 30, 0, 25, 0, 0),
    seed = c(5, 0, 0, 0, 0, 0),
    other_uses = c(0, 10, 0, 15, 0, 0),
    processing = c(0, 0, 20, 0, 0, 0),
    processing_primary = c(0, 0, 0, 0, 0, 0)
  )
  dp_mask <- c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)

  out <- whep:::.fill_default_destiny(data.table::copy(dt), dp_mask)

  # Rows 1-4 receive exact domestic_supply - sum(other destinies)
  testthat::expect_equal(out$feed[1L], 75)
  testthat::expect_equal(out$food[2L], 60)
  testthat::expect_equal(out$other_uses[3L], 70)
  testthat::expect_equal(out$processing[4L], 60)
  # Row 5: others (80) > domestic_supply (50) -> floored at 0 (no negative use)
  testthat::expect_equal(out$feed[5L], 0)
  # Row 6: dp_mask is FALSE -> untouched
  testthat::expect_equal(out$food[6L], 10)

  # Conservation on rows 1-4: sum of all destinies == domestic_supply
  dest_sum <- out$food +
    out$feed +
    out$seed +
    out$other_uses +
    out$processing +
    out$processing_primary
  testthat::expect_equal(dest_sum[1:4], out$domestic_supply[1:4])

  # .cbs_apply_default_destiny: no-op when no default_prone failures, repairs
  # and removes temp default_destiny column when dp_mask fires.
  wide_ok <- data.table::data.table(
    item_cbs = "Palmkernel Cake",
    domestic_supply = 100,
    food = 20,
    feed = 80,
    seed = 0,
    other_uses = 0,
    processing = 0,
    processing_primary = 0,
    check = TRUE,
    destiny_replacement = "default_prone"
  )
  res_ok <- whep:::.cbs_apply_default_destiny(data.table::copy(wide_ok))
  testthat::expect_equal(res_ok$feed, 80)
  testthat::expect_false("default_destiny" %in% names(res_ok))

  wide_fix <- data.table::copy(wide_ok)
  wide_fix[, `:=`(feed = 0, check = FALSE)]
  res_fix <- whep:::.cbs_apply_default_destiny(wide_fix)
  testthat::expect_equal(res_fix$feed, 80)
  testthat::expect_false("default_destiny" %in% names(res_fix))
})

testthat::test_that(".cbs_fix_final_balance clamps DS, recomputes export, and handles NA balance", {
  dt <- data.table::data.table(
    production = c(100, 10, 50, 80),
    import = c(20, 5, 10, 10),
    export = c(5L, 50L, 15L, 20L),
    stock_variation = c(10, 30, 0, 0),
    domestic_supply = c(-25, 10, 45, 70),
    balance = c(-10, -5, 0, NA_real_)
  )
  out <- whep:::.cbs_fix_final_balance(data.table::copy(dt))

  testthat::expect_true(is.double(out$export))
  # Row 1: DS clamped -25 -> 0, export = pmax(100 + 20 - 10 - 0, 0) = 110
  testthat::expect_equal(out$domestic_supply[1L], 0)
  testthat::expect_equal(out$export[1L], 110)
  # Row 2: export = pmax(10 + 5 - 30 - 10, 0) = 0 (never negative)
  testthat::expect_equal(out$export[2L], 0)
  # Row 3: balance == 0 -> export untouched
  testthat::expect_equal(out$export[3L], 15)
  # Row 4: NA balance -> export set to NA_real_
  testthat::expect_true(is.na(out$export[4L]))
  # No negative domestic_supply or export anywhere
  testthat::expect_true(all(out$domestic_supply >= 0))
  testthat::expect_true(all(out$export[!is.na(out$export)] >= 0))
})

# -- Output formatting & list-value normalisation ------------------------------

testthat::test_that(".normalise_cbs_values and .format_cbs_output handle list values, NAs, and flags", {
  # List-column value normalisation
  list_df <- tibble::tibble(
    year = c(2015L, 2015L, 2015L),
    polity_code = rep("ESP-1800-2025", 3L),
    item_cbs_code = c(2511L, 2511L, 2511L),
    element = c("food", "feed", "seed"),
    value = list(c(10, NA_real_, 5), c(NA_real_, NA_real_), 20),
    source = rep("FBS", 3L)
  )
  normed <- whep:::.normalise_cbs_values(list_df)
  testthat::expect_equal(normed$value[1L], 15)
  testthat::expect_true(is.na(normed$value[2L]))
  testthat::expect_equal(normed$value[3L], 20)

  # .format_cbs_output drops non-CBS elements, keeps all 11 canonical elements,
  # handles missing fao_flag, all-NA fao_flag, all-NA value groups, and rounds
  # single-ULP noise reproducibly to 7 significant figures.
  cbs_all <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,             ~value,          ~source,
    2015L, "ESP-1800-2025", 2511L,          "domestic_supply",    100 + 1e-12,     "S1",
    2015L, "ESP-1800-2025", 2511L,          "production",         80,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "import",             30,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "export",             10,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "stock_variation",    0,               "S1",
    2015L, "ESP-1800-2025", 2511L,          "food",               50,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "feed",               20,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "seed",               5,               "S1",
    2015L, "ESP-1800-2025", 2511L,          "other_uses",         10,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "processing",         10,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "processing_primary", 5,               "S1",
    2015L, "ESP-1800-2025", 2511L,          "losses",             99,              "S1",
    2015L, "ESP-1800-2025", 2511L,          "balance_discrepancy", 7,              "S1",
    2015L, "ESP-1800-2025", 2513L,          "food",               NA_real_,        "S1"
  )

  out_no_flg <- whep:::.format_cbs_output(cbs_all)
  testthat::expect_s3_class(out_no_flg, "tbl_df")
  testthat::expect_false(any(
    c("losses", "balance_discrepancy") %in% out_no_flg$element
  ))
  testthat::expect_true("processing_primary" %in% out_no_flg$element)
  testthat::expect_true(all(is.na(out_no_flg$fao_flag)))
  testthat::expect_identical(
    out_no_flg$value[
      out_no_flg$item_cbs_code == 2511L &
        out_no_flg$element == "domestic_supply"
    ],
    100
  )
  testthat::expect_true(is.na(
    out_no_flg$value[out_no_flg$item_cbs_code == 2513L]
  ))

  # All-NA fao_flag takes the zero-vocab GForce branch and yields identical output
  cbs_na_flg <- dplyr::mutate(cbs_all, fao_flag = NA_character_)
  out_na_flg <- whep:::.format_cbs_output(cbs_na_flg)
  testthat::expect_identical(out_na_flg, out_no_flg)
})

testthat::test_that(".compute_destiny_shares handles NA comm_group and uncatalogued items without wiping dest_share", {
  # Animal draught (4000) has comm_group = NA in whep::items_full; an
  # uncatalogued item has no match in items_full; an OPR code (2103) matched
  # by item_cbs_code still routes 100% to feed.
  dt <- data.table::data.table(
    year = rep(2010L, 6L),
    polity_code = rep("ESP-1800-2025", 6L),
    item_cbs = c(
      "Animal draught",
      "Animal draught",
      "Custom uncatalogued item",
      "Custom uncatalogued item",
      "Renamed soy hulls",
      "Renamed soy hulls"
    ),
    item_cbs_code = c(4000L, 4000L, 99999L, 99999L, 2103L, 2103L),
    element = c("food", "feed", "food", "feed", "food", "feed"),
    value = c(60, 40, 30, 70, 50, 50)
  )

  out <- whep:::.compute_destiny_shares(dt, key_col = "polity_code")
  ad <- out[out$item_cbs_code == 4000L]
  testthat::expect_equal(
    ad$dest_share[match(c("food", "feed"), ad$element)],
    c(0.6, 0.4),
    tolerance = 1e-12
  )
  cu <- out[out$item_cbs_code == 99999L]
  testthat::expect_equal(
    cu$dest_share[match(c("food", "feed"), cu$element)],
    c(0.3, 0.7),
    tolerance = 1e-12
  )
  opr <- out[out$item_cbs_code == 2103L]
  testthat::expect_equal(
    opr$dest_share[match(c("food", "feed"), opr$element)],
    c(0, 1),
    tolerance = 1e-12
  )
})

.fdom_fixture_prod <- function() {
  dom_2006 <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,         ~unit,    ~value,
    2006L, "REU-1946-2025", 156L,            "production",     "tonnes", 1882261,
    2006L, "GLP-1816-2025", 156L,            "production",     "tonnes",  787286,
    2006L, "MTQ-1816-2025", 156L,            "production",     "tonnes",  165101,
    2006L, "GUF-1946-2025", 156L,            "production",     "tonnes",    6967,
    2006L, "REU-1946-2025", 156L,            "area_harvested", "ha",       25569,
    2006L, "GLP-1816-2025", 156L,            "area_harvested", "ha",       12600,
    2006L, "MTQ-1816-2025", 156L,            "area_harvested", "ha",        3500,
    2006L, "GUF-1946-2025", 156L,            "area_harvested", "ha",         170,
    2006L, "GLP-1816-2025", 486L,            "production",     "tonnes",  111630,
    2006L, "MTQ-1816-2025", 486L,            "production",     "tonnes",  200000,
    2006L, "GLP-1816-2025", 486L,            "area_harvested", "ha",        4365,
    2006L, "MTQ-1816-2025", 486L,            "area_harvested", "ha",        7000,
    2006L, "REU-1946-2025", 388L,            "production",     "tonnes",   18904,
    2006L, "REU-1946-2025", 388L,            "area_harvested", "ha",         807,
    2006L, "FRA-1919-2025", 388L,            "production",     "tonnes",  640582,
    2006L, "FRA-1919-2025", 388L,            "area_harvested", "ha",        4200
  )

  fra_tom_prod <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "FRA-1919-2025",
    item_prod_code = 388L,
    element = "production",
    unit = "tonnes",
    value = rep(650000, 17L)
  )
  fra_tom_ha <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "FRA-1919-2025",
    item_prod_code = 388L,
    element = "area_harvested",
    unit = "ha",
    value = rep(4500, 17L)
  )
  fra_ban_prod <- tibble::tibble(
    year = 2018L:2023L,
    polity_code = "FRA-1919-2025",
    item_prod_code = 486L,
    element = "production",
    unit = "tonnes",
    value = c(190750, 206870, 212140, 228900, 225530, 212460)
  )
  fra_ban_ha <- tibble::tibble(
    year = 2018L:2023L,
    polity_code = "FRA-1919-2025",
    item_prod_code = 486L,
    element = "area_harvested",
    unit = "ha",
    value = c(7500, 7780, 11580, 11480, 10900, 10900)
  )

  dplyr::bind_rows(
    dom_2006,
    fra_tom_prod,
    fra_tom_ha,
    fra_ban_prod,
    fra_ban_ha
  )
}

.fdom_fixture_supp <- function() {
  cane_reu <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "REU-1946-2025",
    item_prod_code = 156L,
    element = "production",
    unit = "tonnes",
    value = rep(1800000, 17L),
    source = "Agreste_SAA"
  )
  cane_glp <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "GLP-1816-2025",
    item_prod_code = 156L,
    element = "production",
    unit = "tonnes",
    value = rep(750000, 17L),
    source = "DAAF_GLP"
  )
  cane_ha <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "REU-1946-2025",
    item_prod_code = 156L,
    element = "area_harvested",
    unit = "ha",
    value = rep(24000, 17L),
    source = "Agreste_SAA"
  )
  ban_all_prod <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "MTQ-1816-2025",
    item_prod_code = 486L,
    element = "production",
    unit = "tonnes",
    value = rep(210000, 17L),
    source = "Eurostat_apro"
  )
  ban_all_ha <- tibble::tibble(
    year = 2007L:2023L,
    polity_code = "MTQ-1816-2025",
    item_prod_code = 486L,
    element = "area_harvested",
    unit = "ha",
    value = rep(9500, 17L),
    source = "Eurostat_apro"
  )

  dplyr::bind_rows(cane_reu, cane_glp, cane_ha, ban_all_prod, ban_all_ha)
}

test_that("diagnose_french_dom_crop_gap classifies absent, delayed, present", {
  prod <- .fdom_fixture_prod()
  res <- whep::diagnose_french_dom_crop_gap(
    prod,
    cutover_year = 2007L,
    baseline_years = 2004L:2006L
  )

  expect_named(res, c("by_item", "summary"))
  by_item <- res$by_item
  expect_s3_class(by_item, "tbl_df")
  expect_s3_class(res$summary, "tbl_df")

  cane_p <- by_item[
    by_item$item_prod_code == 156L & by_item$element == "production",
  ]
  expect_equal(cane_p$status, "absent_in_france")
  expect_equal(cane_p$dom_last_pre_year, 2006L)
  expect_equal(cane_p$dom_last_pre_value, 2841615)
  expect_equal(cane_p$dom_baseline_mean, 2841615)
  expect_equal(cane_p$dom_n_polities_baseline, 4L)
  expect_equal(cane_p$dom_post_n_years, 0L)
  expect_equal(cane_p$dom_post_total, 0)
  expect_false(cane_p$dom_has_post_residual)
  expect_equal(cane_p$france_post_n_years, 0L)
  expect_true(is.na(cane_p$france_post_first_year))
  expect_equal(cane_p$france_post_missing_years, 17L)

  cane_h <- by_item[
    by_item$item_prod_code == 156L & by_item$element == "area_harvested",
  ]
  expect_equal(cane_h$status, "absent_in_france")
  expect_equal(cane_h$dom_last_pre_value, 41839)

  ban_p <- by_item[
    by_item$item_prod_code == 486L & by_item$element == "production",
  ]
  expect_equal(ban_p$status, "delayed_in_france")
  expect_equal(ban_p$dom_last_pre_value, 311630)
  expect_equal(ban_p$france_post_first_year, 2018L)
  expect_equal(ban_p$france_post_last_year, 2023L)
  expect_equal(ban_p$france_post_n_years, 6L)
  expect_equal(ban_p$france_post_missing_years, 11L)

  tom_p <- by_item[
    by_item$item_prod_code == 388L & by_item$element == "production",
  ]
  expect_equal(tom_p$status, "present_in_france")
  expect_equal(tom_p$france_post_first_year, 2007L)
  expect_equal(tom_p$france_post_missing_years, 0L)
  expect_equal(tom_p$france_pre_mean, 640582)

  # Summary invariant: shares sum to 1 per element and totals match by_item
  shares <- res$summary |>
    dplyr::summarise(
      share_sum = sum(.data$share_of_dom_baseline),
      tot_base = sum(.data$dom_baseline_mean_total),
      .by = "element"
    )
  expect_equal(shares$share_sum, c(1, 1), tolerance = 1e-12)
  expect_equal(
    shares$tot_base[shares$element == "production"],
    2841615 + 311630 + 18904
  )
  expect_equal(
    shares$tot_base[shares$element == "area_harvested"],
    41839 + 11365 + 807
  )
})

test_that("diagnose_french_dom_crop_gap flags live post-cutover DOM residuals", {
  prod <- dplyr::bind_rows(
    .fdom_fixture_prod(),
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
      2007L, "REU-1946-2025", 156L,            "production", "tonnes",  50000
    )
  )
  res <- whep::diagnose_french_dom_crop_gap(prod)
  cane <- res$by_item[
    res$by_item$item_prod_code == 156L & res$by_item$element == "production",
  ]
  expect_true(cane$dom_has_post_residual)
  expect_equal(cane$dom_post_n_years, 1L)
  expect_equal(cane$dom_post_total, 50000)

  s_abs <- res$summary[
    res$summary$element == "production" &
      res$summary$status == "absent_in_france",
  ]
  expect_equal(s_abs$n_items_post_residual, 1L)
  expect_equal(s_abs$dom_post_residual_total, 50000)
})

test_that("diagnose handles area_code, reporting_polity_code, unit-only", {
  prod_ac <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
    2006L, 182L,       156L,            NA_integer_,     "tonnes", 1882261,
    2006L, 182L,       867L,            866L,            "tonnes",   12000,
    2006L, 182L,       17530L,          NA_integer_,     "tonnes",     250,
    2006L, 182L,       156L,            NA_integer_,     "t_ha",      73.6,
    2007L, 68L,        15L,             NA_integer_,     "tonnes", 32000000
  )
  res_ac <- whep::diagnose_french_dom_crop_gap(prod_ac)
  expect_equal(res_ac$by_item$item_prod_code, 156L)
  expect_equal(res_ac$by_item$element, "production")
  expect_equal(res_ac$by_item$status, "absent_in_france")

  prod_rpc <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_prod_code, ~unit,    ~value,
    2006L, "REU-1946-2025",        156L,            "tonnes", 1882261,
    2007L, "FRA-1919-2025",        15L,             "tonnes", 32000000
  )
  res_rpc <- whep::diagnose_french_dom_crop_gap(prod_rpc)
  expect_equal(res_rpc$by_item$item_prod_code, 156L)
  expect_equal(res_rpc$by_item$status, "absent_in_france")
})

test_that("diagnose returns typed empty tibbles on empty or non-DOM input", {
  empty_df <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    element = character(),
    unit = character(),
    value = double()
  )
  res_empty <- whep::diagnose_french_dom_crop_gap(empty_df)
  expect_equal(nrow(res_empty$by_item), 0L)
  expect_equal(nrow(res_empty$summary), 0L)

  spain_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2006L, "ESP-1800-2025", 15L,             "production", "tonnes", 5000000
  )
  res_esp <- whep::diagnose_french_dom_crop_gap(spain_only)
  expect_equal(nrow(res_esp$by_item), 0L)
  expect_equal(nrow(res_esp$summary), 0L)
})

test_that("supplement_french_dom_crops default method = none is bitwise identical", {
  prod <- .fdom_fixture_prod()
  supp <- .fdom_fixture_supp()

  out_default <- whep::supplement_french_dom_crops(prod, supp)
  out_explicit <- whep::supplement_french_dom_crops(
    prod,
    supp,
    method = "none"
  )
  out_null_supp <- whep::supplement_french_dom_crops(prod)

  expect_identical(out_default, prod)
  expect_identical(out_explicit, prod)
  expect_identical(out_null_supp, prod)
})

test_that("fold_into_france adds cane 2007-23, bananas 2007-17, skips 2018-23", {
  prod <- .fdom_fixture_prod()
  supp <- .fdom_fixture_supp()

  out <- whep::supplement_french_dom_crops(
    prod,
    supp,
    method = "fold_into_france",
    overlap_policy = "keep_france"
  )

  expect_s3_class(out, "tbl_df")
  expect_true("method_french_dom" %in% names(out))

  # Sugar cane 2007-2023: aggregated REU (1.8M) + GLP (0.75M) = 2.55M t per yr
  fra_cane_p <- out[
    out$polity_code == "FRA-1919-2025" &
      out$item_prod_code == 156L &
      out$element == "production",
  ]
  expect_equal(sort(fra_cane_p$year), 2007L:2023L)
  expect_equal(fra_cane_p$value, rep(2550000, 17L))
  expect_true(all(fra_cane_p$method_french_dom == "fold_into_france"))

  # Sugar cane 2007-2023 area harvested: 24,000 ha per year
  fra_cane_h <- out[
    out$polity_code == "FRA-1919-2025" &
      out$item_prod_code == 156L &
      out$element == "area_harvested",
  ]
  expect_equal(sort(fra_cane_h$year), 2007L:2023L)
  expect_equal(fra_cane_h$value, rep(24000, 17L))

  # Bananas 2007-2017 folded; 2018-2023 preserved from FAOSTAT France untouched
  fra_ban_p <- out[
    out$polity_code == "FRA-1919-2025" &
      out$item_prod_code == 486L &
      out$element == "production",
  ]
  expect_equal(sort(fra_ban_p$year), 2007L:2023L)
  expect_equal(nrow(fra_ban_p), 17L)
  ban_07_17 <- fra_ban_p[fra_ban_p$year <= 2017L, ]
  ban_18_23 <- fra_ban_p[fra_ban_p$year >= 2018L, ]
  expect_equal(ban_07_17$value, rep(210000, 11L))
  expect_true(all(ban_07_17$method_french_dom == "fold_into_france"))
  expect_equal(
    ban_18_23$value[order(ban_18_23$year)],
    c(190750, 206870, 212140, 228900, 225530, 212460)
  )
  expect_true(all(ban_18_23$method_french_dom == "none"))

  # Audit summary checks
  meta <- attr(out, "french_dom_summary")
  expect_equal(meta$method, "fold_into_france")
  expect_equal(meta$overlap_policy, "keep_france")
  expect_equal(meta$target_polity_code, "FRA-1919-2025")
  # 17 cane prod + 17 cane ha + 17 ban prod + 17 ban ha = 68 cells
  expect_equal(meta$n_supplement_cells, 68L)
  # 6 ban prod + 6 ban ha skipped in 2018-2023 = 12 skipped, 56 added
  expect_equal(meta$n_skipped, 12L)
  expect_equal(meta$n_skipped_france_overlap, 12L)
  expect_equal(meta$n_skipped_dom_overlap, 0L)
  expect_equal(meta$n_added, 56L)

  # Exact mass conservation (< 1e-12) for both production and area_harvested
  exp_prod_add <- 17 * 2550000 + 11 * 210000
  exp_ha_add <- 17 * 24000 + 11 * 9500
  before_prod <- sum(prod$value[prod$element == "production"])
  after_prod <- sum(out$value[out$element == "production"])
  before_ha <- sum(prod$value[prod$element == "area_harvested"])
  after_ha <- sum(out$value[out$element == "area_harvested"])

  expect_lt(abs((after_prod - before_prod) - exp_prod_add), 1e-12)
  expect_lt(abs((after_ha - before_ha) - exp_ha_add), 1e-12)
  expect_true(all(meta$by_element$conservation_abs_error < 1e-12))

  # Idempotence under keep_france: second application skips all 68 cells
  out2 <- whep::supplement_french_dom_crops(
    out,
    supp,
    method = "fold_into_france",
    overlap_policy = "keep_france"
  )
  meta2 <- attr(out2, "french_dom_summary")
  expect_equal(meta2$n_added, 0L)
  expect_equal(meta2$n_skipped, 68L)
  expect_equal(out2$value, out$value)
})

test_that("fold_into_france overlap_policy = abort raises classed error", {
  prod <- .fdom_fixture_prod()
  supp <- .fdom_fixture_supp()

  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      supp,
      method = "fold_into_france",
      overlap_policy = "abort"
    ),
    class = "whep_error_french_dom_overlap"
  )

  # Succeeds cleanly when overlapping 2018-2023 bananas are excluded
  supp_clean <- supp[!(supp$item_prod_code == 486L & supp$year >= 2018L), ]
  out <- whep::supplement_french_dom_crops(
    prod,
    supp_clean,
    method = "fold_into_france",
    overlap_policy = "abort"
  )
  meta <- attr(out, "french_dom_summary")
  expect_equal(meta$n_skipped, 0L)
  expect_equal(meta$n_added, 56L)
})

test_that("fold_into_france guards pre-cutover DOM overlap and 0 placeholders", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1882261,
    2007L, "FRA-1919-2025", 156L,            "production", "tonnes",       0
  )
  supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1882261,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000
  )

  out <- whep::supplement_french_dom_crops(
    prod,
    supp,
    method = "fold_into_france",
    overlap_policy = "keep_france"
  )
  meta <- attr(out, "french_dom_summary")
  expect_equal(meta$n_skipped_dom_overlap, 1L)
  expect_equal(meta$n_added, 1L)

  # Zero placeholder in 2007 replaced without duplicating key
  fra_07 <- out[out$polity_code == "FRA-1919-2025" & out$year == 2007L, ]
  expect_equal(nrow(fra_07), 1L)
  expect_equal(fra_07$value, 1800000)
  expect_equal(fra_07$method_french_dom, "fold_into_france")

  # Abort policy also catches pre-cutover DOM overlap
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      supp,
      method = "fold_into_france",
      overlap_policy = "abort"
    ),
    class = "whep_error_french_dom_overlap"
  )
})

test_that("fold_into_france supports unit-only WHEP schema and pre-agg FRA", {
  prod_whep <- tibble::tribble(
    ~year, ~polity_code,    ~area_code, ~item_prod_code, ~item_cbs_code, ~unit,    ~value, ~source,        ~fao_flag,
    2006L, "REU-1946-2025", 182L,       156L,            2536L,          "tonnes", 1882261, "FAOSTAT_prod", "A",
    2007L, "FRA-1919-2025", 68L,        15L,             2511L,          "tonnes", 32000000, "FAOSTAT_prod", "A"
  )
  supp_fra <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,  ~source,
    2007L, "FRA-1919-2025", 156L,            "tonnes", 2700000, "Agreste_SAA_DOM"
  )

  out <- whep::supplement_french_dom_crops(
    prod_whep,
    supp_fra,
    method = "fold_into_france"
  )
  added <- out[out$method_french_dom == "fold_into_france", ]
  expect_equal(nrow(added), 1L)
  expect_equal(added$polity_code, "FRA-1919-2025")
  expect_equal(added$area_code, 68L)
  expect_equal(added$item_prod_code, 156L)
  expect_equal(added$item_cbs_code, 2536L)
  expect_equal(added$unit, "tonnes")
  expect_equal(added$source, "Agreste_SAA_DOM")
  expect_true(is.na(added$fao_flag))
})

test_that("fold_into_france handles empty inputs cleanly", {
  empty_prod <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    element = character(),
    unit = character(),
    value = double()
  )
  empty_supp <- empty_prod

  out_both_empty <- whep::supplement_french_dom_crops(
    empty_prod,
    empty_supp,
    method = "fold_into_france"
  )
  expect_equal(nrow(out_both_empty), 0L)
  expect_true("method_french_dom" %in% names(out_both_empty))

  supp_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000
  )
  out_empty_prod <- whep::supplement_french_dom_crops(
    empty_prod,
    supp_one,
    method = "fold_into_france"
  )
  expect_equal(nrow(out_empty_prod), 1L)
  expect_equal(out_empty_prod$polity_code, "FRA-1919-2025")
  expect_equal(out_empty_prod$value, 1800000)

  prod_one <- .fdom_fixture_prod()
  out_empty_supp <- whep::supplement_french_dom_crops(
    prod_one,
    empty_supp,
    method = "fold_into_france"
  )
  expect_equal(nrow(out_empty_supp), nrow(prod_one))
  expect_true(all(out_empty_supp$method_french_dom == "none"))
})

test_that("validation aborts on missing columns, bad inputs, mixed units", {
  prod <- .fdom_fixture_prod()
  supp <- .fdom_fixture_supp()

  # Missing required columns
  expect_error(
    whep::diagnose_french_dom_crop_gap(dplyr::select(prod, -"value")),
    class = "whep_error_french_dom_input"
  )
  expect_error(
    whep::diagnose_french_dom_crop_gap(dplyr::select(prod, -"polity_code")),
    class = "whep_error_french_dom_input"
  )
  expect_error(
    whep::diagnose_french_dom_crop_gap(
      dplyr::select(prod, -"element", -"unit")
    ),
    class = "whep_error_french_dom_input"
  )
  expect_error(
    whep::diagnose_french_dom_crop_gap(prod, baseline_years = 2006L:2007L),
    class = "whep_error_french_dom_input"
  )
  expect_error(
    whep::diagnose_french_dom_crop_gap(prod, cutover_year = 2007.5),
    class = "whep_error_french_dom_input"
  )

  # NULL / invalid supplement under fold_into_france
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      dom_supplement = NULL,
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      dplyr::select(supp, -"item_prod_code"),
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )

  # Non-DOM polity in supplement
  bad_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "ESP-1800-2025", 156L,            "production", "tonnes",  10000
  )
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      bad_pol,
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )

  # Negative value or yield unit in supplement
  neg_supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes",    -10
  )
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      neg_supp,
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )
  yield_supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,  ~value,
    2007L, "REU-1946-2025", 156L,            "t_ha",   70.0
  )
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      yield_supp,
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )

  # Mixed units within production
  mixed_prod <- dplyr::bind_rows(
    prod,
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit, ~value,
      2006L, "REU-1946-2025", 156L,            "production", "kg",   50000
    )
  )
  expect_error(
    whep::diagnose_french_dom_crop_gap(mixed_prod),
    class = "whep_error_french_dom_mixed_units"
  )

  # Wrong physical dimension (area unit under production)
  wrong_dim <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit, ~value,
    2007L, "REU-1946-2025", 156L,            "production", "ha",   10000
  )
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      wrong_dim,
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_mixed_units"
  )

  # Cross-table unit mismatch (production in tonnes, supplement in 1000 tonnes)
  kt_supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,         ~value,
    2007L, "REU-1946-2025", 156L,            "production", "1000 tonnes",   1800
  )
  expect_error(
    whep::supplement_french_dom_crops(
      prod,
      kt_supp,
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_mixed_units"
  )
})

test_that("diagnostic outputs satisfy pointblank column expectations", {
  skip_if_not_installed("pointblank")

  res <- whep::diagnose_french_dom_crop_gap(.fdom_fixture_prod())
  pointblank::expect_col_exists(
    res$by_item,
    columns = c(
      "item_prod_code",
      "element",
      "dom_baseline_mean",
      "dom_post_total",
      "status"
    )
  )
  pointblank::expect_col_vals_in_set(
    res$by_item,
    columns = "status",
    set = c("absent_in_france", "delayed_in_france", "present_in_france")
  )
  pointblank::expect_col_vals_not_null(
    res$by_item,
    columns = c("item_prod_code", "element", "status")
  )
})


testthat::test_that("French DOM helpers preserve restricted access and handle placeholder/zero-row edge cases", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000,
    2007L, "FRA-1919-2025", 156L,            "production", "tonnes",       0,
    2007L, "FRA-1919-2025", 15L,             "production", "tonnes", 32000000
  )
  supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1750000
  )

  r_prod <- whep::whep_carry_access(
    dplyr::mutate(prod, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  r_supp <- whep::whep_carry_access(
    dplyr::mutate(supp, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  diag_r <- whep::diagnose_french_dom_crop_gap(r_prod)
  testthat::expect_s3_class(diag_r$by_item, "whep_restricted_tbl")
  testthat::expect_s3_class(diag_r$summary, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(diag_r$by_item),
    "restricted"
  )
  testthat::expect_null(attr(diag_r$by_item, ".internal.selfref"))

  diag_empty_r <- whep::diagnose_french_dom_crop_gap(r_prod[0L, , drop = FALSE])
  testthat::expect_identical(
    whep::whep_data_access(diag_empty_r$by_item),
    "restricted"
  )

  folded_r <- whep::supplement_french_dom_crops(
    prod,
    r_supp,
    method = "fold_into_france"
  )
  testthat::expect_s3_class(folded_r, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(folded_r), "restricted")
  testthat::expect_true(is.list(attr(folded_r, "french_dom_summary")))
  testthat::expect_equal(
    folded_r$value[
      folded_r$polity_code == "FRA-1919-2025" & folded_r$item_prod_code == 156L
    ],
    1750000
  )
  testthat::expect_null(attr(folded_r, ".internal.selfref"))
})

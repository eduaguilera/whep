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

testthat::test_that("diagnose_french_dom_crop_gap handles multi-year baselines, element-only, and residual-only items", {
  # Multi-year baseline (2004-2006 -> denom = 3):
  # - Cane (156) present all 3 yrs in REU (mean = (180+210+240)/3 = 210)
  # - Bananas (486) present only 2006 (mean = 300/3 = 100), France has 0 in
  #   2007-2008 and positive in 2009 -> still delayed_in_france
  # - Unknown crop (99999) has ONLY post-cutover DOM residual (no pre rows)
  prod_my <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,         ~value,
    2004L, "REU-1946-2025", 156L,            "Production",     180,
    2005L, "REU-1946-2025", 156L,            "Production",     210,
    2006L, "REU-1946-2025", 156L,            "Production",     240,
    2006L, "GLP-1816-2025", 486L,            "Production",     300,
    2006L, "GLP-1816-2025", 486L,            "Area harvested", 12,
    2007L, "FRA-1919-2025", 486L,            "Production",     0,
    2008L, "FRA-1919-2025", 486L,            "Production",     0,
    2009L, "FRA-1919-2025", 486L,            "Production",     250,
    2007L, "REU-1946-2025", 99999L,          "Production",     45
  )

  res <- whep::diagnose_french_dom_crop_gap(
    prod_my,
    cutover_year = 2007L,
    baseline_years = 2004L:2006L
  )

  # Element-only input defaults unit to "tonnes" / "ha"
  p_rows <- dplyr::filter(res$by_item, .data$element == "production")
  h_rows <- dplyr::filter(res$by_item, .data$element == "area_harvested")
  testthat::expect_true(all(p_rows$unit == "tonnes"))
  testthat::expect_true(all(h_rows$unit == "ha"))

  # Exact 3-year baseline denominator and last-pre values
  cane <- dplyr::filter(p_rows, .data$item_prod_code == 156L)
  testthat::expect_equal(cane$dom_baseline_mean, 210)
  testthat::expect_equal(cane$dom_baseline_years_n, 3L)
  testthat::expect_equal(cane$dom_last_pre_year, 2006L)
  testthat::expect_equal(cane$dom_last_pre_value, 240)
  testthat::expect_identical(cane$status, "absent_in_france")

  # Explicit zeros in France 2007-2008 do not mask delayed_in_france
  ban <- dplyr::filter(p_rows, .data$item_prod_code == 486L)
  testthat::expect_equal(ban$dom_baseline_mean, 100)
  testthat::expect_identical(ban$status, "delayed_in_france")
  testthat::expect_equal(ban$france_post_first_year, 2009L)
  testthat::expect_equal(ban$france_post_missing_years, 2L)

  # Post-cutover residual-only unknown item gets NA name and NA dom_last_pre_year
  unk <- dplyr::filter(p_rows, .data$item_prod_code == 99999L)
  testthat::expect_true(is.na(unk$item_prod_name))
  testthat::expect_true(is.na(unk$dom_last_pre_year))
  testthat::expect_equal(unk$dom_baseline_mean, 0)
  testthat::expect_true(unk$dom_has_post_residual)
  testthat::expect_equal(unk$dom_post_total, 45)

  # Ordering: absent_in_france (desc baseline: 156 then 99999) before delayed (486)
  testthat::expect_identical(p_rows$item_prod_code, c(156L, 99999L, 486L))

  # Residual-only dataset (zero total baseline) gives share_of_dom_baseline = 0
  res_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 50
  )
  out_ro <- whep::diagnose_french_dom_crop_gap(res_only)
  testthat::expect_equal(out_ro$summary$share_of_dom_baseline, 0)
  testthat::expect_equal(out_ro$summary$dom_post_residual_total, 50)

  # Pre-baseline-only or zero-only France/DOM rows return typed empty frames
  zero_dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2000L, "REU-1946-2025", 156L,            "production", "tonnes", 1000,
    2006L, "REU-1946-2025", 156L,            "production", "tonnes", 0,
    2007L, "FRA-1919-2025", 15L,             "production", "tonnes", 1000
  )
  out_zd <- whep::diagnose_french_dom_crop_gap(zero_dom)
  testthat::expect_equal(nrow(out_zd$by_item), 0L)
  testthat::expect_equal(nrow(out_zd$summary), 0L)
  testthat::expect_identical(names(out_zd$by_item), names(res$by_item))
  testthat::expect_identical(names(out_zd$summary), names(res$summary))
  testthat::expect_identical(
    vapply(out_zd$by_item, typeof, character(1L)),
    vapply(res$by_item, typeof, character(1L))
  )
  testthat::expect_identical(
    vapply(out_zd$summary, typeof, character(1L)),
    vapply(res$summary, typeof, character(1L))
  )
})

testthat::test_that("fold_into_france populates optional columns, element style, NA placeholders, and dual overlaps", {
  prod_rich <- tibble::tribble(
    ~year, ~polity_code,    ~reporting_polity_code, ~reporting_polity_name, ~reporting_polity_has_geometry, ~area_code, ~polity_area_code, ~item_prod_code, ~item_cbs_code, ~element,         ~unit,    ~value,   ~source,        ~method_french_dom,
    2006L, "REU-1946-2025", "REU-1946-2025",        "Reunion",              TRUE,                           182,        182L,              156L,            2536L,          "Production",     "tonnes", 1800000,  "FAOSTAT_prod", NA_character_,
    2007L, "FRA-1919-2025", "FRA-1919-2025",        "France",               TRUE,                           68,         68L,               156L,            2536L,          "Production",     "tonnes", NA_real_, "FAOSTAT_prod", "none",
    2007L, "REU-1946-2025", "REU-1946-2025",        "Reunion",              TRUE,                           182,        182L,              156L,            2536L,          "Production",     "tonnes", 0,        "FAOSTAT_prod", NA_character_,
    2008L, "FRA-1919-2025", "FRA-1919-2025",        "France",               TRUE,                           68,         68L,               486L,            2615L,          "Production",     "tonnes", 200000,   "FAOSTAT_prod", NA_character_,
    2008L, "GLP-1816-2025", "GLP-1816-2025",        "Guadeloupe",           TRUE,                           87,         87L,               486L,            2615L,          "Production",     "tonnes", 90000,    "FAOSTAT_prod", NA_character_
  )
  supp_rich <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,         ~unit,     ~value,  ~source,
    2007L, "REU-1946-2025", 156L,            "production",     "tonnes",  1500000, "Agreste_SAA",
    2007L, "GLP-1816-2025", 156L,            "production",     "tonnes",  500000,  "DAAF_GLP",
    2007L, "REU-1946-2025", 156L,            "area_harvested", "1000 ha", 25,      NA_character_,
    2008L, "GLP-1816-2025", 486L,            "production",     "tonnes",  90000,   "Eurostat_apro"
  )

  # Also test data.table input conversion returns a tibble
  out <- whep::supplement_french_dom_crops(
    data.table::as.data.table(prod_rich),
    supp_rich,
    method = "fold_into_france",
    overlap_policy = "keep_france"
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(inherits(out, "data.table"))

  # NA method_french_dom on untouched rows coalesced to "none"
  untouched <- dplyr::filter(out, .data$method_french_dom != "fold_into_france")
  testthat::expect_true(all(untouched$method_french_dom == "none"))

  # Folded cane 2007 replaces NA placeholder, inherits element style, optional
  # columns, double area_code type, and sorted collapsed multi-source string
  added_p <- dplyr::filter(
    out,
    .data$method_french_dom == "fold_into_france",
    .data$element == "Production"
  )
  testthat::expect_equal(nrow(added_p), 1L)
  testthat::expect_equal(added_p$value, 2000000)
  testthat::expect_identical(added_p$reporting_polity_code, "FRA-1919-2025")
  testthat::expect_identical(added_p$reporting_polity_name, "France")
  testthat::expect_true(added_p$reporting_polity_has_geometry)
  testthat::expect_identical(added_p$area_code, 68)
  testthat::expect_identical(added_p$polity_area_code, 68L)
  testthat::expect_identical(added_p$item_cbs_code, 2536L)
  testthat::expect_identical(added_p$source, "Agreste_SAA; DAAF_GLP")

  # Area row inherits "1000 ha" from supp_norm$unit_map and default source
  added_h <- dplyr::filter(
    out,
    .data$method_french_dom == "fold_into_france",
    .data$element == "area_harvested"
  )
  testthat::expect_equal(nrow(added_h), 1L)
  testthat::expect_identical(added_h$unit, "1000 ha")
  testthat::expect_identical(added_h$source, "french_dom_supplement")

  # Dual overlap (2008 bananas in both FRA & GLP) counted under france_overlap
  meta <- attr(out, "french_dom_summary")
  testthat::expect_equal(meta$n_supplement_cells, 3L)
  testthat::expect_equal(meta$n_added, 2L)
  testthat::expect_equal(meta$n_skipped, 1L)
  testthat::expect_equal(meta$n_skipped_france_overlap, 1L)
  testthat::expect_equal(meta$n_skipped_dom_overlap, 0L)
  testthat::expect_equal(
    meta$n_skipped_france_overlap + meta$n_skipped_dom_overlap,
    meta$n_skipped
  )

  # Zero/NA-only supplement produces empty audit summary and leaves values equal
  zero_supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 0,
    2007L, "GLP-1816-2025", 156L,            "production", "tonnes", NA_real_
  )
  out_zs <- whep::supplement_french_dom_crops(
    prod_rich,
    zero_supp,
    method = "fold_into_france"
  )
  meta_zs <- attr(out_zs, "french_dom_summary")
  testthat::expect_equal(meta_zs$n_supplement_cells, 0L)
  testthat::expect_equal(meta_zs$n_added, 0L)
  testthat::expect_equal(nrow(meta_zs$by_element), 0L)

  # Legacy area_code-only + element-only inputs fold cleanly and add polity_code
  prod_leg <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~element,     ~value,
    2006L, 182L,       156L,            "production", 1800000,
    2007L, 68L,        15L,             "production", 32000000
  )
  supp_leg <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~element,     ~value,
    2007L, 182L,       156L,            "production", 1750000,
    2007L, 87L,        156L,            "production", 750000
  )
  out_leg <- whep::supplement_french_dom_crops(
    prod_leg,
    supp_leg,
    method = "fold_into_france"
  )
  testthat::expect_true("polity_code" %in% names(out_leg))
  add_leg <- dplyr::filter(
    out_leg,
    .data$method_french_dom == "fold_into_france"
  )
  testthat::expect_identical(add_leg$polity_code, "FRA-1919-2025")
  testthat::expect_identical(add_leg$area_code, 68L)
  testthat::expect_equal(add_leg$value, 2500000)

  # Restricted production with public supplement propagates access on both paths
  r_prod <- whep::whep_carry_access(
    dplyr::mutate(prod_leg, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  out_rp <- whep::supplement_french_dom_crops(
    r_prod,
    supp_leg,
    method = "fold_into_france"
  )
  testthat::expect_identical(whep::whep_data_access(out_rp), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_rp),
    class = "whep_restricted_publish"
  )
  testthat::expect_silent(whep::whep_assert_publishable(out_leg))
})

testthat::test_that("additional validation and conservation guards abort with classed errors", {
  prod <- .fdom_fixture_prod()
  supp <- .fdom_fixture_supp()

  # Non-data-frame and malformed numeric columns
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap("not_a_df"),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      "not_a_df",
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(
      dplyr::mutate(prod, value = as.character(.data$value))
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(
      dplyr::mutate(
        prod,
        value = replace(.data$value, 1L, Inf)
      )
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(
      dplyr::mutate(prod, year = as.character(.data$year))
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(
      dplyr::mutate(
        prod,
        year = replace(as.double(.data$year), 1L, Inf)
      )
    ),
    class = "whep_error_french_dom_input"
  )

  # cutover_year and baseline_years guards
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(prod, cutover_year = c(2007L, 2008L)),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(prod, cutover_year = NA_integer_),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(prod, baseline_years = integer(0)),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(
      prod,
      baseline_years = c(2005L, NA_integer_)
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(prod, baseline_years = 2005.5),
    class = "whep_error_french_dom_input"
  )

  # Supplement item_prod_code, element, NA polity, and area-unit checks
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      tibble::tibble(
        year = 2007L,
        polity_code = "REU-1946-2025",
        item_prod_code = "bad_code",
        element = "production",
        unit = "tonnes",
        value = 100
      ),
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      tibble::tibble(
        year = 2007L,
        polity_code = "REU-1946-2025",
        item_prod_code = 156L,
        element = "yield",
        unit = "t_ha",
        value = 70
      ),
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      tibble::tibble(
        year = 2007L,
        polity_code = NA_character_,
        item_prod_code = 156L,
        element = "production",
        unit = "tonnes",
        value = 100
      ),
      method = "fold_into_france"
    ),
    class = "whep_missing_polity_key"
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      tibble::tibble(
        year = c(2007L, 2007L),
        polity_code = c("REU-1946-2025", NA_character_),
        item_prod_code = c(156L, 156L),
        element = c("production", "production"),
        unit = c("tonnes", "tonnes"),
        value = c(100, 200)
      ),
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_input"
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      tibble::tibble(
        year = 2007L,
        polity_code = "REU-1946-2025",
        item_prod_code = 156L,
        element = "area_harvested",
        unit = "tonnes",
        value = 100
      ),
      method = "fold_into_france"
    ),
    class = "whep_error_french_dom_mixed_units"
  )
  testthat::expect_error(
    whep::diagnose_french_dom_crop_gap(
      dplyr::bind_rows(
        prod,
        tibble::tibble(
          year = 2006L,
          polity_code = "REU-1946-2025",
          item_prod_code = 156L,
          element = "area_harvested",
          unit = "1000 ha",
          value = 10
        )
      )
    ),
    class = "whep_error_french_dom_mixed_units"
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(prod, supp, method = "unknown")
  )
  testthat::expect_error(
    whep::supplement_french_dom_crops(
      prod,
      supp,
      method = "fold_into_france",
      overlap_policy = "overwrite"
    )
  )

  # Direct conservation guard abort on tampered after_df
  p_small <- tibble::tibble(
    year = 2006L,
    polity_code = "REU-1946-2025",
    item_prod_code = 156L,
    element = "production",
    unit = "tonnes",
    value = 1000
  )
  p_norm <- whep:::.fdom_normalise_measure(p_small, "production", TRUE)
  to_add <- tibble::tibble(
    year = 2007L,
    item_prod_code = 156L,
    element = "production",
    supp_value = 500,
    supp_source = "test"
  )
  skipped <- to_add[0L, , drop = FALSE]
  tampered <- dplyr::bind_rows(
    p_small,
    dplyr::mutate(p_small, year = 2007L, value = 450)
  )
  testthat::expect_error(
    whep:::.fdom_verify_conservation(
      before_df = p_small,
      before_norm = p_norm,
      after_df = tampered,
      after_elem = c("production", "production"),
      to_add = to_add,
      skipped = skipped,
      supp_norm = p_norm
    ),
    class = "whep_error_french_dom_conservation"
  )
})

testthat::test_that("fold_into_france promotes integer value column on fractional or large supplement sums", {
  prod_int <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000L,
    2007L, "FRA-1919-2025", 15L,             "production", "tonnes", 32000000L
  )

  # Fractional supplement value must promote to double instead of truncating
  supp_frac <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000.5
  )
  out_frac <- testthat::expect_no_warning(
    whep::supplement_french_dom_crops(
      prod_int,
      supp_frac,
      method = "fold_into_france"
    )
  )
  testthat::expect_type(out_frac$value, "double")
  added_frac <- dplyr::filter(
    out_frac,
    .data$method_french_dom == "fold_into_france"
  )
  testthat::expect_equal(added_frac$value, 1800000.5)
  testthat::expect_lt(
    attr(out_frac, "french_dom_summary")$by_element$conservation_abs_error,
    1e-12
  )

  # Supplement sum exceeding .Machine$integer.max must promote cleanly to double
  supp_big <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1500000000L,
    2007L, "GLP-1816-2025", 156L,            "production", "tonnes", 1500000000L
  )
  out_big <- testthat::expect_no_warning(
    whep::supplement_french_dom_crops(
      prod_int,
      supp_big,
      method = "fold_into_france"
    )
  )
  testthat::expect_type(out_big$value, "double")
  added_big <- dplyr::filter(
    out_big,
    .data$method_french_dom == "fold_into_france"
  )
  testthat::expect_equal(added_big$value, 3e9)
  testthat::expect_lt(
    attr(out_big, "french_dom_summary")$by_element$conservation_abs_error,
    1e-12
  )

  # Exact in-range integer supplement preserves integer storage
  supp_exact <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000L
  )
  out_exact <- whep::supplement_french_dom_crops(
    prod_int,
    supp_exact,
    method = "fold_into_france"
  )
  testthat::expect_type(out_exact$value, "integer")
})

testthat::test_that("fold_into_france strips data.table attributes including selfref, sorted, and index", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1800000,
    2007L, "FRA-1919-2025", 15L,             "production", "tonnes", 32000000
  )
  supp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
    2007L, "REU-1946-2025", 156L,            "production", "tonnes", 1750000
  )

  prod_dt <- data.table::as.data.table(prod)
  data.table::setkeyv(prod_dt, "year")
  data.table::setindexv(prod_dt, "item_prod_code")
  testthat::expect_false(is.null(attr(prod_dt, ".internal.selfref")))
  testthat::expect_identical(attr(prod_dt, "sorted"), "year")
  testthat::expect_false(is.null(attr(prod_dt, "index")))

  out <- whep::supplement_french_dom_crops(
    prod_dt,
    supp,
    method = "fold_into_france"
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out))
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_null(attr(out, "sorted"))
  testthat::expect_null(attr(out, "index"))

  # Empty-supplement early return also strips data.table attributes
  out_empty <- whep::supplement_french_dom_crops(
    prod_dt,
    supp[0L, , drop = FALSE],
    method = "fold_into_france"
  )
  testthat::expect_s3_class(out_empty, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_empty))
  testthat::expect_null(attr(out_empty, ".internal.selfref"))
  testthat::expect_null(attr(out_empty, "sorted"))
  testthat::expect_null(attr(out_empty, "index"))

  # Restricted keyed data.table strips dt attributes while keeping access tag
  prod_dt_r <- whep::whep_carry_access(
    prod_dt,
    whep:::.mark_restricted_derived(prod)
  )
  out_r <- whep::supplement_french_dom_crops(
    prod_dt_r,
    supp,
    method = "fold_into_france"
  )
  testthat::expect_null(attr(out_r, ".internal.selfref"))
  testthat::expect_null(attr(out_r, "sorted"))
  testthat::expect_null(attr(out_r, "index"))
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
})

testthat::test_that("diagnose_french_dom_crop_gap inherits element unit across NA rows invariant to row order", {
  prod_na_first <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element,         ~unit,         ~value,
    2006L, "REU-1946-2025", 156L,            "production",     NA_character_, 1800,
    2006L, "GLP-1816-2025", 156L,            "production",     "1000 t",       750,
    2006L, "MTQ-1816-2025", 486L,            "production",     NA_character_,  200,
    2006L, "REU-1946-2025", 156L,            "area_harvested", NA_character_,   25,
    2006L, "GLP-1816-2025", 156L,            "area_harvested", "1000 ha",       12,
    2007L, "FRA-1919-2025", 15L,             "production",     "1000 t",     32000
  )
  prod_unit_first <- prod_na_first[rev(seq_len(nrow(prod_na_first))), ]

  res_a <- whep::diagnose_french_dom_crop_gap(prod_na_first)
  res_b <- whep::diagnose_french_dom_crop_gap(prod_unit_first)

  testthat::expect_identical(res_a$by_item, res_b$by_item)
  testthat::expect_identical(res_a$summary, res_b$summary)

  p_items <- dplyr::filter(res_a$by_item, .data$element == "production")
  a_items <- dplyr::filter(res_a$by_item, .data$element == "area_harvested")
  testthat::expect_true(all(p_items$unit == "1000 t"))
  testthat::expect_true(all(a_items$unit == "1000 ha"))

  p_sum <- dplyr::filter(res_a$summary, .data$element == "production")
  testthat::expect_equal(nrow(p_sum), 1L)
  testthat::expect_identical(p_sum$unit, "1000 t")
  testthat::expect_equal(p_sum$dom_baseline_mean_total, 2750)
})

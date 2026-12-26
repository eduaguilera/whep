# test_tobacco_leaf_use.R — tests for R/tobacco_leaf_use.R (whep#1390)

# Two country-years of the tobacco chain in the `.extract_fao()` layout,
# every link balancing on its own, as FAO reports it. The Netherlands-like
# area 150 grows no leaf: it imports 94, exports 28 and books 66 as leaf
# `other_uses`, 54 of which become 831 that is exported again. The
# Ukraine-like area 230 reports more product (55 + 1.5) than leaf use (30),
# so a 1:1 leaf content cannot hold there.
.tobacco_fixture <- function() {
  tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~element,          ~value,
    "NLD-1830-2025", 826L,           "import",          94,
    "NLD-1830-2025", 826L,           "export",          28,
    "NLD-1830-2025", 826L,           "other_uses",      66,
    "NLD-1830-2025", 831L,           "production",      54,
    "NLD-1830-2025", 831L,           "import",          10,
    "NLD-1830-2025", 831L,           "export",          64,
    "UKR-1991-2025", 826L,           "production",      2,
    "UKR-1991-2025", 826L,           "import",          28,
    "UKR-1991-2025", 826L,           "other_uses",      30,
    "UKR-1991-2025", 828L,           "production",      55,
    "UKR-1991-2025", 828L,           "export",          26,
    "UKR-1991-2025", 828L,           "other_uses",      29,
    "UKR-1991-2025", 829L,           "production",      1.5,
    "UKR-1991-2025", 829L,           "other_uses",      1.5,
    "ESP-1800-2025", 836L,           "other_uses",      7
  ) |>
    dplyr::mutate(
      year = 2019L,
      area = polity_code,
      item_cbs = "x",
      unit = "TRUE",
      fao_flag = "A"
    ) |>
    data.table::as.data.table()
}

.tobacco_booked <- function(cbs_new) {
  whep:::.get_fiber_tobacco(
    cbs_new,
    tibble::tribble(
      ~item_code_trade, ~item_cbs,
      826L,             "Tobacco",
      828L,             "Tobacco",
      829L,             "Tobacco",
      831L,             "Tobacco",
      836L,             "Rubber"
    ),
    tibble::tribble(
      ~item_cbs, ~item_cbs_code,
      "Tobacco", 2671L,
      "Rubber",  2672L
    )
  ) |>
    dplyr::filter(item_cbs == "Tobacco") |>
    tidyr::pivot_wider(
      id_cols = polity_code,
      names_from = element,
      values_from = value,
      values_fill = 0
    ) |>
    dplyr::arrange(polity_code)
}

# The stock change the aggregated Tobacco item needs to close, positive
# when stock is withdrawn. Product production is not booked (whep#1276).
.tobacco_gap <- function(wide) {
  wide$other_uses + wide$export - wide$production - wide$import
}

test_that("as_published leaves the leaf's other_uses double-counted", {
  cbs_new <- .tobacco_fixture()
  out <- whep:::.cbs_tobacco_leaf_use(cbs_new, "as_published")

  expect_equal(out, cbs_new)
  # The phantom withdrawal of whep#1390: the leaf made into product is a use
  # once as leaf and again as the product exported or consumed.
  expect_equal(.tobacco_gap(.tobacco_booked(out)), c(54, 56.5))
})

test_that("one_to_one nets product production off the leaf's other_uses", {
  out <- whep:::.cbs_tobacco_leaf_use(.tobacco_fixture(), "one_to_one")
  wide <- .tobacco_booked(out)

  expect_equal(wide$other_uses, c(12, 0 + 29 + 1.5))
  # Area 150 closes. Area 230's products outweigh its leaf use, the leaf use
  # is floored at zero, and the remainder is left visible as a gap rather
  # than booked as a negative use.
  expect_equal(.tobacco_gap(wide), c(0, 26.5))
  expect_true(all(out$value >= 0))
})

test_that("one_to_one touches only the leaf's other_uses", {
  cbs_new <- .tobacco_fixture()
  out <- whep:::.cbs_tobacco_leaf_use(cbs_new, "one_to_one")
  is_leaf_use <- out$item_cbs_code == 826L & out$element == "other_uses"

  key <- c("polity_code", "item_cbs_code", "element")
  untouched <- dplyr::inner_join(
    cbs_new[!(item_cbs_code == 826L & element == "other_uses")],
    out[!is_leaf_use],
    by = key
  )
  expect_equal(nrow(untouched), nrow(cbs_new) - 2L)
  expect_equal(untouched$value.x, untouched$value.y)
  # A netted value is WHEP's, not FAOSTAT's, so it carries no FAOSTAT flag.
  expect_true(all(is.na(out$fao_flag[is_leaf_use])))
  # The input is not modified in place.
  expect_equal(cbs_new$value[3], 66)
})

test_that("one_to_one leaves an area with no manufacture alone", {
  cbs_new <- .tobacco_fixture()[
    !(item_cbs_code %in% c(828L, 829L, 831L) & element == "production")
  ]
  out <- whep:::.cbs_tobacco_leaf_use(cbs_new, "one_to_one")

  expect_equal(
    out[order(polity_code, item_cbs_code, element)],
    cbs_new[order(polity_code, item_cbs_code, element)]
  )
})

test_that("as_published is the default", {
  expect_equal(whep:::.tobacco_leaf_use_choices()[[1]], "as_published")
})

test_that("build_commodity_balances validates tobacco_leaf_use", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(tobacco_leaf_use = "half")
    ),
    class = "rlang_error"
  )
  expect_warning(
    build_commodity_balances(
      .fixed_data = tibble::tibble(
        year = c(2010L, 2011L),
        area = "Spain",
        polity_code = "ESP-1800-2025",
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        element = "import",
        value = c(1, 2),
        source = "FAOSTAT_trade"
      ),
      options = cbs_options(tobacco_leaf_use = "one_to_one")
    ),
    "tobacco_leaf_use"
  )
})

# Policy 11: pure polity_code operation (#1674) ------------------------------

test_that(".cbs_tobacco_leaf_use runs natively on polity_code and reporting_polity_code", {
  pol <- .tobacco_fixture()
  out_pol <- whep:::.cbs_tobacco_leaf_use(pol, "one_to_one")

  expect_false("area_code" %in% names(out_pol))
  expect_true("polity_code" %in% names(out_pol))
  # Input table is not mutated in place.
  expect_equal(pol$value[3], 66)

  # reporting_polity_code-only table also runs cleanly without leaking polity_code.
  rpc <- data.table::copy(pol)
  data.table::setnames(rpc, "polity_code", "reporting_polity_code")
  out_rpc <- whep:::.cbs_tobacco_leaf_use(rpc, "one_to_one")
  expect_false("area_code" %in% names(out_rpc))
  expect_false("polity_code" %in% names(out_rpc))
  expect_equal(
    out_rpc[
      order(reporting_polity_code, item_cbs_code, element),
      .(value, fao_flag)
    ],
    out_pol[order(polity_code, item_cbs_code, element), .(value, fao_flag)]
  )
})

test_that(".cbs_tobacco_leaf_use supports custom leaf_ratio and empty input", {
  cbs_new <- .tobacco_fixture()
  expect_equal(
    whep:::.cbs_tobacco_leaf_use(cbs_new, "as_published", leaf_ratio = 0.5),
    cbs_new
  )

  out_half <- whep:::.cbs_tobacco_leaf_use(
    cbs_new,
    "one_to_one",
    leaf_ratio = 0.5
  )
  wide_half <- .tobacco_booked(out_half)
  # At half leaf ratio, NLD retains 39 and UKR keeps 1.75 leaf plus 30.5 product.
  expect_equal(wide_half$other_uses, c(39, 32.25))
  expect_true(all(out_half$value >= 0))

  empty_in <- cbs_new[0L]
  expect_equal(
    nrow(whep:::.cbs_tobacco_leaf_use(empty_in, "one_to_one")),
    0L
  )

  for (bad in list(0, -0.5, NA_real_, Inf, c(1, 1), "1")) {
    expect_error(
      whep:::.cbs_tobacco_leaf_use(cbs_new, "one_to_one", leaf_ratio = bad),
      class = "whep_error_tobacco_leaf_ratio"
    )
  }
})

# diagnose_tobacco_manufacturing() (whep#1390) --------------------------------

test_that("diagnose_tobacco_manufacturing quantifies NLD and UKR accurately", {
  cbs_new <- .tobacco_fixture()
  res <- whep::diagnose_tobacco_manufacturing(cbs_new)

  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 2L)
  expect_equal(res$polity_code, c("NLD-1830-2025", "UKR-1991-2025"))
  expect_equal(res$year, c(2019L, 2019L))
  expect_equal(res$leaf_production, c(0, 2))
  expect_equal(res$leaf_other_uses, c(66, 30))
  expect_equal(res$manuf_production, c(54, 56.5))
  expect_equal(res$manuf_net_outflow, c(54, 56.5))
  expect_equal(res$deducted_other_uses, c(54, 30))
  expect_equal(res$uncovered_manuf_production, c(0, 26.5))
  expect_equal(res$net_leaf_other_uses_after, c(12, 0))
  expect_equal(res$implied_phantom_withdrawal, c(54, 56.5))
  expect_equal(res$phantom_withdrawal_after, c(0, 26.5))
  expect_equal(res$manuf_codes, c("831", "828,829"))
  expect_equal(
    res$source_mechanism,
    c("reported_production", "reported_production")
  )

  # Exact accounting identities hold on every row.
  expect_equal(
    res$deducted_other_uses + res$uncovered_manuf_production,
    res$manuf_production
  )
  expect_equal(
    res$deducted_other_uses + res$net_leaf_other_uses_after,
    res$leaf_other_uses
  )
  expect_equal(
    res$implied_phantom_withdrawal - res$deducted_other_uses,
    res$phantom_withdrawal_after
  )
  expect_true(all(res$net_leaf_other_uses_after >= 0))

  sm <- attr(res, "summary")
  expect_equal(sm$leaf_ratio, 1)
  expect_equal(sm$n_polity_years, 2L)
  expect_equal(sm$n_polities, 2L)
  expect_equal(sm$total_leaf_other_uses, 96)
  expect_equal(sm$total_manuf_production, 110.5)
  expect_equal(sm$total_deducted_other_uses, 84)
  expect_equal(sm$total_uncovered_manuf, 26.5)
  expect_equal(sm$total_phantom_withdrawal, 110.5)
  expect_equal(sm$total_phantom_after, 26.5)
  expect_equal(sm$unreported_polity_years, 0L)
})

test_that("diagnose_tobacco_manufacturing scales cleanly with leaf_ratio", {
  res <- whep::diagnose_tobacco_manufacturing(
    .tobacco_fixture(),
    leaf_ratio = 0.5
  )

  expect_equal(res$deducted_other_uses, c(27, 28.25))
  expect_equal(res$uncovered_manuf_production, c(0, 0))
  expect_equal(res$net_leaf_other_uses_after, c(39, 1.75))
  expect_equal(res$phantom_withdrawal_after, c(27, 28.25))
  expect_equal(
    res$deducted_other_uses + res$uncovered_manuf_production,
    res$manuf_production * 0.5
  )
  expect_equal(attr(res, "summary")$leaf_ratio, 0.5)
})

test_that("diagnose_tobacco_manufacturing tracks unreported manufacturing", {
  # NLD 2020 shape: leaf other_uses = 49, 831 net outflow = 94 + 11 - 46 = 59,
  # zero reported 831 production; plus a zero-value 829 placeholder row.
  unrep_rows <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2020L, "NLD-1830-2025", 826L,           "import",     60,
    2020L, "NLD-1830-2025", 826L,           "export",     11,
    2020L, "NLD-1830-2025", 826L,           "other_uses", 49,
    2020L, "NLD-1830-2025", 831L,           "import",     46,
    2020L, "NLD-1830-2025", 831L,           "export",     94,
    2020L, "NLD-1830-2025", 831L,           "other_uses", 11,
    2020L, "JOR-1946-2025", 828L,           "production", 0
  ) |>
    dplyr::mutate(unit = "TRUE")
  combined <- dplyr::bind_rows(
    tibble::as_tibble(.tobacco_fixture()) |>
      dplyr::select(
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "value",
        "unit"
      ),
    unrep_rows
  )

  # Default excludes unreported rows from output but summarizes them.
  rep_only <- whep::diagnose_tobacco_manufacturing(combined)
  expect_equal(nrow(rep_only), 2L)
  sm_rep <- attr(rep_only, "summary")
  expect_equal(sm_rep$unreported_polity_years, 1L)
  expect_equal(sm_rep$unreported_polities, 1L)
  expect_equal(sm_rep$unreported_net_outflow, 59)
  expect_equal(sm_rep$unreported_leaf_overlap, 49)
  expect_equal(sm_rep$unreported_phantom_withdrawal, 59)

  # Opt-in includes unreported rows alongside reported rows.
  with_unrep <- whep::diagnose_tobacco_manufacturing(
    combined,
    include_unreported = TRUE
  )
  expect_equal(nrow(with_unrep), 3L)
  nld20 <- dplyr::filter(
    with_unrep,
    .data$year == 2020L & .data$polity_code == "NLD-1830-2025"
  )
  expect_equal(nld20$source_mechanism, "unreported_net_outflow")
  expect_equal(nld20$manuf_production, 0)
  expect_equal(nld20$manuf_net_outflow, 59)
  expect_equal(nld20$deducted_other_uses, 0)
  expect_equal(nld20$implied_phantom_withdrawal, 59)
  expect_equal(nld20$phantom_withdrawal_after, 59)
  expect_equal(nld20$manuf_codes, "")
  expect_equal(attr(with_unrep, "summary")$n_polity_years, 3L)
})

test_that("diagnose_tobacco_manufacturing respects min_year, Policy 11, and empty input", {
  base_tbl <- tibble::as_tibble(.tobacco_fixture())
  pre_2014 <- dplyr::mutate(base_tbl, year = 2012L)
  both_yrs <- dplyr::bind_rows(pre_2014, base_tbl)

  # Default min_year = 2014L excludes 2012; min_year = NULL keeps all years.
  expect_equal(nrow(whep::diagnose_tobacco_manufacturing(both_yrs)), 2L)
  expect_equal(
    nrow(whep::diagnose_tobacco_manufacturing(both_yrs, min_year = NULL)),
    4L
  )

  # Accepts reporting_polity_code (from .extract_fao()) and outputs polity_code.
  rpc_tbl <- dplyr::rename(base_tbl, reporting_polity_code = "polity_code")
  res_rpc <- whep::diagnose_tobacco_manufacturing(rpc_tbl)
  expect_equal(res_rpc$polity_code, c("NLD-1830-2025", "UKR-1991-2025"))
  expect_false("area_code" %in% names(res_rpc))

  # Empty and non-tobacco inputs return zero-row tibble with full schema.
  empty_res <- whep::diagnose_tobacco_manufacturing(base_tbl[0L, ])
  expect_equal(nrow(empty_res), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "leaf_production",
      "leaf_other_uses",
      "manuf_production",
      "deducted_other_uses",
      "uncovered_manuf_production",
      "net_leaf_other_uses_after",
      "implied_phantom_withdrawal",
      "manuf_codes"
    ) %in%
      names(empty_res)
  ))
  expect_equal(attr(empty_res, "summary")$n_polity_years, 0L)

  rubber_only <- dplyr::filter(base_tbl, .data$item_cbs_code == 836L)
  expect_equal(nrow(whep::diagnose_tobacco_manufacturing(rubber_only)), 0L)
})

test_that("diagnose_tobacco_manufacturing aborts on invalid inputs", {
  base_tbl <- tibble::as_tibble(.tobacco_fixture())

  expect_error(
    whep::diagnose_tobacco_manufacturing("not_a_df"),
    class = "whep_error_tobacco_diag_input"
  )
  expect_error(
    whep::diagnose_tobacco_manufacturing(dplyr::select(base_tbl, -"value")),
    class = "whep_error_tobacco_diag_input"
  )
  # Policy 11: area_code-only frame without polity_code/reporting_polity_code aborts.
  area_only <- base_tbl |>
    dplyr::select(-"polity_code") |>
    dplyr::mutate(area_code = 150L)
  expect_error(
    whep::diagnose_tobacco_manufacturing(area_only),
    class = "whep_missing_polity_key"
  )
  expect_error(
    whep::diagnose_tobacco_manufacturing(base_tbl, leaf_ratio = 0),
    class = "whep_error_tobacco_leaf_ratio"
  )
  expect_error(
    whep::diagnose_tobacco_manufacturing(base_tbl, leaf_ratio = NA_real_),
    class = "whep_error_tobacco_leaf_ratio"
  )
  expect_error(
    whep::diagnose_tobacco_manufacturing(base_tbl, min_year = "2014"),
    class = "whep_error_tobacco_diag_input"
  )
  expect_error(
    whep::diagnose_tobacco_manufacturing(base_tbl, include_unreported = "yes"),
    class = "whep_error_tobacco_diag_input"
  )

  # Mixed unit column aborts rather than silently summing incomparable units.
  mixed_unit <- base_tbl
  mixed_unit$unit[1L] <- "1000 No"
  expect_error(
    whep::diagnose_tobacco_manufacturing(mixed_unit),
    "unit"
  )
})

# Edge cases, caller DT immutability & provenance -----------------------------

test_that("tobacco helpers preserve caller DT immutability, NA rows, and provenance", {
  dt_in <- .tobacco_fixture()
  snap_in <- serialize(dt_in, NULL)

  diag <- whep::diagnose_tobacco_manufacturing(dt_in)
  expect_identical(serialize(dt_in, NULL), snap_in)
  expect_null(attr(diag, ".internal.selfref"))
  diag_snap <- serialize(diag, NULL)
  data.table::setorderv(dt_in, c("polity_code", "value"), c(-1L, -1L))
  expect_identical(serialize(diag, NULL), diag_snap)

  dt_in2 <- .tobacco_fixture()
  snap_in2 <- serialize(dt_in2, NULL)
  out_use <- whep:::.cbs_tobacco_leaf_use(dt_in2, "one_to_one")
  expect_identical(serialize(dt_in2, NULL), snap_in2)
  out_snap <- serialize(out_use, NULL)
  data.table::setorderv(dt_in2, "value")
  expect_identical(serialize(out_use, NULL), out_snap)

  # NA keys/codes are skipped cleanly; all 3 manufactured codes combine in bitmask.
  all3 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "ESP-1800-2025", 826L,           "other_uses", 100L,
    2019L, "ESP-1800-2025", 828L,           "production", 10L,
    2019L, "ESP-1800-2025", 829L,           "production", 20L,
    2019L, "ESP-1800-2025", 831L,           "production", 30L,
    NA_integer_, "ESP-1800-2025", 828L,     "production", 50L,
    2019L, NA_character_,   828L,           "production", 50L,
    2019L, "ESP-1800-2025", NA_integer_,    "production", 50L
  )
  d3 <- whep::diagnose_tobacco_manufacturing(all3)
  expect_equal(nrow(d3), 1L)
  expect_equal(d3$manuf_codes, "828,829,831")
  expect_equal(d3$deducted_other_uses, 60)

  # Integer value column promotes cleanly in .cbs_tobacco_leaf_use.
  int_in <- all3[1:4, ]
  int_out <- whep:::.cbs_tobacco_leaf_use(
    int_in,
    "one_to_one",
    leaf_ratio = 0.5
  )
  expect_equal(
    int_out$value[
      int_out$item_cbs_code == 826L & int_out$element == "other_uses"
    ],
    70
  )

  # Restricted provenance propagates on both non-empty and empty paths.
  restr <- whep::whep_carry_access(
    tibble::as_tibble(.tobacco_fixture()) |>
      dplyr::mutate(data_access = "restricted")
  )
  expect_equal(
    whep::whep_data_access(whep::diagnose_tobacco_manufacturing(restr)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep::diagnose_tobacco_manufacturing(restr[0L, ])),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.cbs_tobacco_leaf_use(restr, "one_to_one")),
    "restricted"
  )
})

# ---- Expanded offline invariants and edge cases -----------------------------

test_that("tobacco mass-balance, monotonicity, and cross-function parity hold across leaf_ratio grid", {
  # Multi-year, multi-polity fixture covering partial deduction, capped deduction,
  # zero leaf other_uses, and unreported outflow.
  cbs_multi <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2015L, "NLD-1830-2025", 826L,           "import",     94,
    2015L, "NLD-1830-2025", 826L,           "export",     28,
    2015L, "NLD-1830-2025", 826L,           "other_uses", 66,
    2015L, "NLD-1830-2025", 831L,           "production", 54,
    2015L, "NLD-1830-2025", 831L,           "import",     10,
    2015L, "NLD-1830-2025", 831L,           "export",     64,
    2018L, "UKR-1991-2025", 826L,           "production", 2,
    2018L, "UKR-1991-2025", 826L,           "import",     28,
    2018L, "UKR-1991-2025", 826L,           "other_uses", 30,
    2018L, "UKR-1991-2025", 828L,           "production", 55,
    2018L, "UKR-1991-2025", 828L,           "export",     26,
    2018L, "UKR-1991-2025", 828L,           "other_uses", 29,
    2018L, "UKR-1991-2025", 829L,           "production", 1.5,
    2018L, "UKR-1991-2025", 829L,           "other_uses", 1.5,
    2019L, "ESP-1800-2025", 826L,           "production", 20,
    2019L, "ESP-1800-2025", 826L,           "other_uses", 0,
    2019L, "ESP-1800-2025", 828L,           "production", 12,
    2019L, "ESP-1800-2025", 828L,           "export",     12,
    2020L, "BRA-1909-2025", 826L,           "production", 50,
    2020L, "BRA-1909-2025", 826L,           "other_uses", 40,
    2020L, "BRA-1909-2025", 831L,           "export",     30
  ) |>
    dplyr::mutate(
      area = .data$polity_code,
      item_cbs = "x",
      unit = "TRUE",
      fao_flag = "A"
    )

  ratios <- c(0.25, 0.5, 0.68, 1, 1.5, 2.5)
  prev_ded <- NULL
  prev_unc <- NULL
  prev_net <- NULL
  prev_pha <- NULL

  for (r in ratios) {
    diag <- whep::diagnose_tobacco_manufacturing(cbs_multi, leaf_ratio = r)
    netted <- whep:::.cbs_tobacco_leaf_use(
      cbs_multi,
      method = "one_to_one",
      leaf_ratio = r
    )

    # Row-wise mass-balance and extraction-bound identities.
    expect_true(all(diag$deducted_other_uses >= 0))
    expect_true(all(diag$deducted_other_uses <= pmax(diag$leaf_other_uses, 0)))
    expect_true(all(
      diag$deducted_other_uses <= diag$manuf_production * r + 1e-12
    ))
    expect_true(all(diag$uncovered_manuf_production >= 0))
    expect_true(all(diag$net_leaf_other_uses_after >= 0))
    expect_equal(
      diag$deducted_other_uses + diag$uncovered_manuf_production,
      diag$manuf_production * r
    )
    expect_equal(
      diag$deducted_other_uses + diag$net_leaf_other_uses_after,
      pmax(diag$leaf_other_uses, 0)
    )
    expect_equal(
      diag$implied_phantom_withdrawal - diag$deducted_other_uses,
      diag$phantom_withdrawal_after
    )

    # Cross-function exact parity with .cbs_tobacco_leaf_use().
    leaf_net <- netted[
      netted$item_cbs_code == 826L & netted$element == "other_uses",
    ]
    joined <- dplyr::inner_join(
      diag,
      tibble::as_tibble(leaf_net) |>
        dplyr::select("year", "polity_code", netted_val = "value"),
      by = c("year", "polity_code")
    )
    expect_equal(joined$netted_val, joined$net_leaf_other_uses_after)

    # Summary attribute matches exact column sums and counts.
    sm <- attr(diag, "summary")
    expect_equal(sm$n_polity_years, nrow(diag))
    expect_equal(sm$n_polities, length(unique(diag$polity_code)))
    expect_equal(sm$total_leaf_other_uses, sum(diag$leaf_other_uses))
    expect_equal(sm$total_manuf_production, sum(diag$manuf_production))
    expect_equal(sm$total_deducted_other_uses, sum(diag$deducted_other_uses))
    expect_equal(sm$total_uncovered_manuf, sum(diag$uncovered_manuf_production))
    expect_equal(
      sm$total_phantom_withdrawal,
      sum(diag$implied_phantom_withdrawal)
    )
    expect_equal(sm$total_phantom_after, sum(diag$phantom_withdrawal_after))
    expect_equal(sm$unreported_polity_years, 1L)
    expect_equal(sm$unreported_leaf_overlap, min(40, 30 * r))

    # Monotonicity in leaf_ratio.
    if (!is.null(prev_ded)) {
      expect_true(all(diag$deducted_other_uses >= prev_ded - 1e-12))
      expect_true(all(diag$uncovered_manuf_production >= prev_unc - 1e-12))
      expect_true(all(diag$net_leaf_other_uses_after <= prev_net + 1e-12))
      expect_true(all(diag$phantom_withdrawal_after <= prev_pha + 1e-12))
    }
    prev_ded <- diag$deducted_other_uses
    prev_unc <- diag$uncovered_manuf_production
    prev_net <- diag$net_leaf_other_uses_after
    prev_pha <- diag$phantom_withdrawal_after
  }

  # Summary consistency also holds under include_unreported = TRUE.
  diag_all <- whep::diagnose_tobacco_manufacturing(
    cbs_multi,
    leaf_ratio = 1,
    include_unreported = TRUE
  )
  sm_all <- attr(diag_all, "summary")
  expect_equal(sm_all$n_polity_years, 4L)
  expect_equal(
    sm_all$total_deducted_other_uses,
    sum(diag_all$deducted_other_uses)
  )
  expect_equal(
    sm_all$total_phantom_after,
    sum(diag_all$phantom_withdrawal_after)
  )
})

test_that("diagnose_tobacco_manufacturing covers all 8 manuf_codes bitmask states and ignores zero/NA production", {
  bits_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "ARG-1902-2025", 828L,           "production", 10,
    2019L, "ARG-1902-2025", 829L,           "production", 0,
    2019L, "ARG-1902-2025", 831L,           "production", NA_real_,
    2019L, "BEL-1831-2025", 829L,           "production", 10,
    2019L, "BRA-1909-2025", 831L,           "production", 10,
    2019L, "CAN-1949-2025", 828L,           "production", 5,
    2019L, "CAN-1949-2025", 829L,           "production", 5,
    2019L, "DEU-1990-2025", 828L,           "production", 5,
    2019L, "DEU-1990-2025", 831L,           "production", 5,
    2019L, "ESP-1800-2025", 829L,           "production", 5,
    2019L, "ESP-1800-2025", 831L,           "production", 5,
    2019L, "FRA-1919-2025", 828L,           "production", 5,
    2019L, "FRA-1919-2025", 829L,           "production", 5,
    2019L, "FRA-1919-2025", 831L,           "production", 5,
    2019L, "ITA-1947-2025", 831L,           "export",     12
  )

  res <- whep::diagnose_tobacco_manufacturing(
    bits_tbl,
    include_unreported = TRUE
  )
  expect_equal(
    res$manuf_codes,
    c("828", "829", "831", "828,829", "828,831", "829,831", "828,829,831", "")
  )
  expect_equal(
    res$source_mechanism,
    c(rep("reported_production", 7L), "unreported_net_outflow")
  )
})

test_that("diagnose_tobacco_manufacturing handles single-row, boundary min_year, duplicates, NaN, order-invariance, and bad args", {
  # Single-row inputs for each mechanism.
  one_prod <- tibble::tibble(
    year = 2019,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 828,
    element = "production",
    value = 15
  )
  r_one <- whep::diagnose_tobacco_manufacturing(one_prod)
  expect_identical(nrow(r_one), 1L)
  expect_type(r_one$year, "integer")
  expect_equal(r_one$deducted_other_uses, 0)
  expect_equal(r_one$uncovered_manuf_production, 15)

  one_leaf <- tibble::tibble(
    year = 2019L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 826L,
    element = "other_uses",
    value = 25
  )
  expect_identical(nrow(whep::diagnose_tobacco_manufacturing(one_leaf)), 0L)

  one_unrep <- tibble::tibble(
    year = 2019L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 831L,
    element = "export",
    value = 18
  )
  r_unrep_f <- whep::diagnose_tobacco_manufacturing(one_unrep)
  expect_identical(nrow(r_unrep_f), 0L)
  expect_identical(attr(r_unrep_f, "summary")$unreported_polity_years, 1L)
  r_unrep_t <- whep::diagnose_tobacco_manufacturing(
    one_unrep,
    include_unreported = TRUE
  )
  expect_identical(nrow(r_unrep_t), 1L)
  expect_equal(r_unrep_t$manuf_net_outflow, 18)

  # Boundary min_year: exact match included, future min_year returns empty + provenance.
  restr_one <- whep::whep_carry_access(
    dplyr::mutate(one_prod, data_access = "restricted")
  )
  expect_identical(
    nrow(whep::diagnose_tobacco_manufacturing(restr_one, min_year = 2019L)),
    1L
  )
  fut_empty <- whep::diagnose_tobacco_manufacturing(restr_one, min_year = 2025L)
  expect_identical(nrow(fut_empty), 0L)
  expect_identical(attr(fut_empty, "summary")$min_year, 2025L)
  expect_identical(whep::whep_data_access(fut_empty), "restricted")

  # Duplicates, NaN, and non-chain elements aggregate cleanly and order-invariantly.
  dup_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 30,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 36,
    2019L, "NLD-1830-2025", 826L,           "other_uses", NaN,
    2019L, "NLD-1830-2025", 831L,           "production", 24,
    2019L, "NLD-1830-2025", 831L,           "production", 30,
    2019L, "NLD-1830-2025", 831L,           "residuals",  -54,
    2019L, "NLD-1830-2025", 2511L,          "production", 999
  )
  d_fwd <- whep::diagnose_tobacco_manufacturing(dup_tbl)
  d_rev <- whep::diagnose_tobacco_manufacturing(
    dup_tbl[rev(seq_len(nrow(dup_tbl))), ]
  )
  expect_identical(d_rev, d_fwd)
  expect_equal(d_fwd$leaf_other_uses, 66)
  expect_equal(d_fwd$manuf_production, 54)
  expect_equal(d_fwd$deducted_other_uses, 54)
  expect_equal(d_fwd$net_leaf_other_uses_after, 12)

  # Invalid min_year, include_unreported, and missing required columns abort.
  for (bad_yr in list(Inf, -Inf, NA_real_, c(2014L, 2015L))) {
    expect_error(
      whep::diagnose_tobacco_manufacturing(one_prod, min_year = bad_yr),
      class = "whep_error_tobacco_diag_input"
    )
  }
  for (bad_inc in list(NA, c(TRUE, FALSE), 1L)) {
    expect_error(
      whep::diagnose_tobacco_manufacturing(
        one_prod,
        include_unreported = bad_inc
      ),
      class = "whep_error_tobacco_diag_input"
    )
  }
  for (col in c("year", "item_cbs_code", "element")) {
    expect_error(
      whep::diagnose_tobacco_manufacturing(
        dplyr::select(one_prod, -dplyr::all_of(col))
      ),
      class = "whep_error_tobacco_diag_input"
    )
  }
})

test_that(".cbs_tobacco_leaf_use handles no-leaf path, no fao_flag, multi-year isolation, legacy area_code, and invalid method", {
  # Path with zero 826 other_uses rows: immutable copy and restricted provenance preserved.
  no_leaf_dt <- data.table::data.table(
    year = c(2019L, 2019L),
    polity_code = c("NLD-1830-2025", "NLD-1830-2025"),
    item_cbs_code = c(831L, 836L),
    element = c("production", "other_uses"),
    value = c(54, 7),
    data_access = c("restricted", "restricted")
  )
  no_leaf_res <- whep::whep_carry_access(no_leaf_dt)
  snap_nl <- serialize(no_leaf_res, NULL)
  out_nl <- whep:::.cbs_tobacco_leaf_use(no_leaf_res, "one_to_one")
  expect_identical(serialize(no_leaf_res, NULL), snap_nl)
  expect_equal(out_nl$value, c(54, 7))
  expect_identical(whep::whep_data_access(out_nl), "restricted")

  # Input without fao_flag nets cleanly and does not invent a fao_flag column.
  # Multi-year isolation: 2019 manufacturing never deducts from 2020 leaf.
  multi_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 60,
    2019L, "NLD-1830-2025", 831L,           "production", 25,
    2020L, "NLD-1830-2025", 826L,           "other_uses", 60
  )
  out_tbl <- whep:::.cbs_tobacco_leaf_use(multi_yr, "one_to_one")
  out_dt <- whep:::.cbs_tobacco_leaf_use(
    data.table::as.data.table(multi_yr),
    "one_to_one"
  )
  expect_false("fao_flag" %in% names(out_tbl))
  expect_identical(nrow(out_tbl), nrow(multi_yr))
  expect_equal(
    out_tbl[order(year, item_cbs_code)]$value,
    out_dt[order(year, item_cbs_code)]$value
  )
  expect_equal(
    out_tbl$value[out_tbl$year == 2019L & out_tbl$item_cbs_code == 826L],
    35
  )
  expect_equal(
    out_tbl$value[out_tbl$year == 2020L & out_tbl$item_cbs_code == 826L],
    60
  )

  # Boundary 1: legacy area_code-only input resolves polity_code cleanly.
  legacy_in <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~value,
    2019L, 203L,       826L,           "other_uses", 50,
    2019L, 203L,       831L,           "production", 20
  )
  out_leg <- whep:::.cbs_tobacco_leaf_use(legacy_in, "one_to_one")
  expect_equal(out_leg$value[out_leg$item_cbs_code == 826L], 30)

  # Partial NA polity_code filled from area_code without corrupting valid rows.
  partial_na <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, 203L,       NA_character_,   826L,           "other_uses", 50,
    2019L, 203L,       "ESP-1800-2025", 831L,           "production", 20
  )
  out_part <- whep:::.cbs_tobacco_leaf_use(partial_na, "one_to_one")
  expect_false(anyNA(out_part$polity_code))
  expect_equal(out_part$value[out_part$item_cbs_code == 826L], 30)

  # as_published is strictly idempotent and preserves restricted provenance;
  # unknown method aborts.
  out_pub1 <- whep:::.cbs_tobacco_leaf_use(no_leaf_res, "as_published")
  out_pub2 <- whep:::.cbs_tobacco_leaf_use(out_pub1, "as_published")
  expect_identical(out_pub2, out_pub1)
  expect_identical(whep::whep_data_access(out_pub1), "restricted")
  expect_error(
    whep:::.cbs_tobacco_leaf_use(multi_yr, method = "half"),
    class = "rlang_error"
  )
})

test_that(".cbs_tobacco_leaf_use allocates deductions across duplicate 826 rows without over-deducting (Bug 17)", {
  dup_eq <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 50,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 50,
    2019L, "NLD-1830-2025", 831L,           "production", 40
  )
  out_eq <- whep:::.cbs_tobacco_leaf_use(dup_eq, "one_to_one")
  leaf_eq <- out_eq$value[
    out_eq$item_cbs_code == 826L & out_eq$element == "other_uses"
  ]
  diag_eq <- whep::diagnose_tobacco_manufacturing(dup_eq)
  expect_equal(sum(leaf_eq), 60)
  expect_equal(sum(leaf_eq), diag_eq$net_leaf_other_uses_after)
  expect_equal(100 - sum(leaf_eq), diag_eq$deducted_other_uses)

  # Unequal duplicates allocate proportionally and are row-order invariant.
  dup_un <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 30,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 70,
    2019L, "NLD-1830-2025", 831L,           "production", 40
  )
  out_fwd <- whep:::.cbs_tobacco_leaf_use(dup_un, "one_to_one")
  out_rev <- whep:::.cbs_tobacco_leaf_use(
    dup_un[c(2L, 1L, 3L), ],
    "one_to_one"
  )
  leaf_fwd <- out_fwd$value[out_fwd$item_cbs_code == 826L]
  leaf_rev <- out_rev$value[out_rev$item_cbs_code == 826L]
  expect_equal(leaf_fwd, c(18, 42))
  expect_equal(sort(leaf_rev), sort(leaf_fwd))

  # Manufacturing exceeding combined duplicate leaf floors all positive rows at 0.
  dup_cap <- dplyr::mutate(
    dup_eq,
    value = dplyr::if_else(.data$item_cbs_code == 831L, 120, .data$value)
  )
  out_cap <- whep:::.cbs_tobacco_leaf_use(dup_cap, "one_to_one")
  expect_equal(out_cap$value[out_cap$item_cbs_code == 826L], c(0, 0))
})

test_that(".cbs_tobacco_leaf_use never joins NA polity_code or NA year across unmapped rows (Bug 18)", {
  d_na_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value, ~fao_flag,
    2019L, "ESP-1800-2025", 826L,           "other_uses", 10,     "A",
    2019L, NA_character_,   826L,           "other_uses", 100,    "M",
    2019L, NA_character_,   831L,           "production", 40,     "A"
  )
  out_pol <- whep:::.cbs_tobacco_leaf_use(d_na_pol, "one_to_one")
  na_pol_row <- out_pol[is.na(polity_code) & item_cbs_code == 826L]
  expect_equal(na_pol_row$value, 100)
  expect_identical(na_pol_row$fao_flag, "M")

  d_na_yr <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~element,     ~value,
    NA_integer_, "ESP-1800-2025", 826L,           "other_uses", 100,
    NA_integer_, "ESP-1800-2025", 831L,           "production", 40
  )
  out_yr <- whep:::.cbs_tobacco_leaf_use(d_na_yr, "one_to_one")
  expect_equal(out_yr$value[out_yr$item_cbs_code == 826L], 100)
})

test_that("diagnose_tobacco_manufacturing clamps negative manuf_production and avoids NaN ghost rows (Bugs 19, 20)", {
  # Bug 19: negative manuf_production must not produce negative deductions or inflate leaf.
  d_neg <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 66,
    2019L, "NLD-1830-2025", 831L,           "production", -10,
    2019L, "NLD-1830-2025", 831L,           "export",     40
  )
  diag_neg <- whep::diagnose_tobacco_manufacturing(
    d_neg,
    include_unreported = TRUE
  )
  expect_equal(diag_neg$deducted_other_uses, 0)
  expect_equal(diag_neg$uncovered_manuf_production, 0)
  expect_equal(diag_neg$net_leaf_other_uses_after, 66)
  expect_equal(diag_neg$phantom_withdrawal_after, 106)

  # Bug 20: Inf - Inf = NaN in manuf_net_outflow must not inject all-NA ghost rows.
  d_nan <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2019L, "NLD-1830-2025", 826L,           "other_uses", 66,
    2019L, "NLD-1830-2025", 831L,           "import",     Inf,
    2019L, "NLD-1830-2025", 831L,           "export",     Inf
  )
  diag_nan <- whep::diagnose_tobacco_manufacturing(
    d_nan,
    include_unreported = TRUE
  )
  expect_identical(nrow(diag_nan), 0L)
  expect_identical(attr(diag_nan, "summary")$unreported_polity_years, 0L)
  expect_identical(attr(diag_nan, "summary")$n_polity_years, 0L)
  expect_false(is.na(attr(diag_nan, "summary")$total_leaf_other_uses))
})

test_that(".cbs_tobacco_leaf_use preserves fao_flag on NA/zero/negative leaf rows and keeps negative values (Bug 21)", {
  d_edge <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,   ~fao_flag,
    2019L, "NLD-1830-2025", 826L,           "other_uses", NA_real_, "M",
    2019L, "NLD-1830-2025", 831L,           "production", 40,       "A",
    2019L, "ESP-1800-2025", 826L,           "other_uses", -10,      "E",
    2019L, "ESP-1800-2025", 831L,           "production", 5,        "A",
    2019L, "FRA-1919-2025", 826L,           "other_uses", 0,        "A",
    2019L, "FRA-1919-2025", 831L,           "production", 15,       "A"
  )
  out <- whep:::.cbs_tobacco_leaf_use(d_edge, "one_to_one")
  nld <- out[polity_code == "NLD-1830-2025" & item_cbs_code == 826L]
  esp <- out[polity_code == "ESP-1800-2025" & item_cbs_code == 826L]
  fra <- out[polity_code == "FRA-1919-2025" & item_cbs_code == 826L]

  expect_true(is.na(nld$value))
  expect_identical(nld$fao_flag, "M")
  expect_equal(esp$value, -10)
  expect_identical(esp$fao_flag, "E")
  expect_equal(fra$value, 0)
  expect_identical(fra$fao_flag, "A")
})

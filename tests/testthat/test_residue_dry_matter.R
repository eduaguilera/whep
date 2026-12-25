# whep#1215: the CBS residue items are fresh matter of a crop mix, and
# "Other crop residues" (2106) used to be converted to feed dry matter with one
# item coefficient of 0.90 whatever the crops behind it.

.residue_dm_fixture <- function() {
  # Spain 2010: fresh tomato haulm (DM 0.132) and fresh pea straw (DM 0.90),
  # both booked to 2106, plus wheat straw (DM 0.866) booked to 2105.
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
    ~value_dm,
    2010L, 203L,       2601L,               2106L,                  1000,
    132,
    2010L, 203L,       2547L,               2106L,                  1000,
    900,
    2010L, 203L,       2511L,               2105L,                  500,
    433
  )
}

testthat::test_that(".residue_feed_kgdm is the dry matter of the feed itself", {
  testthat::skip_if_not_installed("pointblank")
  res <- .residue_dm_fixture()
  out <- whep:::.residue_feed_kgdm(res)

  pointblank::expect_col_exists(
    out,
    c("year", "polity_code", "item_cbs_code", "residue_kgdm_kgfm")
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(
    anyDuplicated(out[c("year", "polity_code", "item_cbs_code")]),
    0L
  )

  # The identity it must satisfy: feed DM / feed FM, with each crop's feed
  # share taken from the same split the CBS `feed` element is built from.
  split <- whep:::.residue_recovered_split(res, warn = FALSE)
  other <- split[split$item_cbs_code_residue == 2106L, ]
  expected <- sum(other$feed_dm_t * other$value_dm / other$value) /
    sum(other$feed_dm_t)
  got <- out$residue_kgdm_kgfm[out$item_cbs_code == 2106L]
  testthat::expect_equal(got, expected)
  # Bounded by its crops' own contents, and well below the old flat 0.90.
  testthat::expect_gt(got, 0.132)
  testthat::expect_lt(got, 0.90)

  straw <- out$residue_kgdm_kgfm[out$item_cbs_code == 2105L]
  testthat::expect_equal(straw, 433 / 500)
})

testthat::test_that(".residue_feed_kgdm leaves Firewood and empty input out", {
  testthat::skip_if_not_installed("pointblank")
  res <- .residue_dm_fixture() |>
    dplyr::mutate(item_cbs_code_residue = 2107L)
  out <- whep:::.residue_feed_kgdm(res)
  testthat::expect_equal(nrow(out), 0L)
  pointblank::expect_col_exists(out, "residue_kgdm_kgfm")
})

testthat::test_that(".residue_feed_kgdm refuses residues with no dry matter", {
  res <- dplyr::select(.residue_dm_fixture(), -"value_dm")
  testthat::expect_error(
    whep:::.residue_feed_kgdm(res),
    class = "whep_residue_no_dry_matter"
  )
})

testthat::test_that("residue feed availability uses the crop-mix content", {
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2010L, 203L,       2106L,          1000,
    2010L, 203L,       2591L,          1000
  )
  kgdm <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, 203L,       2106L,          0.5
  )
  flat <- whep:::.build_feed_avail_national(cbs)
  mixed <- whep:::.build_feed_avail_national(cbs, residue_kgdm = kgdm)

  # 1000 t fresh at the mix's 0.5 kg DM/kg, less the 10% crop by-product
  # feed loss (Wirsenius 2000, whep#1420).
  testthat::expect_equal(
    mixed$avail_dm_t[mixed$item_cbs_code == 2106L],
    1000 * 0.9 * 0.5
  )
  # The item's single coefficient is what the old path applied.
  coef <- whep::biomass_coefs$Product_kgDM_kgFM[
    whep::biomass_coefs$Name_biomass == "Other crop residues"
  ]
  testthat::expect_equal(
    flat$avail_dm_t[flat$item_cbs_code == 2106L],
    1000 * 0.9 * coef
  )
  # Non-residue items are untouched.
  testthat::expect_equal(
    mixed$avail_dm_t[mixed$item_cbs_code == 2591L],
    flat$avail_dm_t[flat$item_cbs_code == 2591L]
  )
})

testthat::test_that("residue feed the table does not cover is named", {
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2010L, 203L,       2106L,          1000,
    2010L, 79L,        2106L,          250
  )
  kgdm <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, 203L,       2106L,          0.5
  )
  testthat::expect_warning(
    out <- whep:::.build_feed_avail_national(cbs, residue_kgdm = kgdm),
    "250 t fresh"
  )
  testthat::expect_equal(nrow(out), 2L)
})

testthat::test_that("the reshape returns residue intake to its fresh mass", {
  # Availability divided fresh feed into dry matter with the mix's content, so
  # the reshape must multiply back with the same content, or a tonne of residue
  # leaves the balance as one mass and returns as another.
  result <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_group, ~intake_dm_t,
    2010L, 203L,       2106L,          "residues",  45
  )
  item_kgdm <- tibble::tibble(item_cbs_code = 2106L, product_kgdm_kgfm = 0.9)
  kgdm <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, 203L,       2106L,          0.5
  )
  out <- whep:::.intake_to_fresh_matter(result, item_kgdm, kgdm)
  testthat::expect_equal(out$intake, 90)
  testthat::expect_equal(out$intake_dry_matter, 45)
  flat <- whep:::.intake_to_fresh_matter(result, item_kgdm)
  testthat::expect_equal(flat$intake, 50)
})

testthat::test_that(".residue_feed_kgdm and .apply_residue_kgdm run natively on polity_code with parity", {
  res_area <- .residue_dm_fixture()
  res_pol <- res_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  kgdm_area <- whep:::.residue_feed_kgdm(res_area)
  kgdm_pol <- whep:::.residue_feed_kgdm(res_pol)

  testthat::expect_false("area_code" %in% names(kgdm_pol))
  testthat::expect_false("area_code" %in% names(kgdm_area))
  testthat::expect_identical(unique(kgdm_pol$polity_code), "ESP-1800-2025")
  testthat::expect_equal(kgdm_pol, kgdm_area)

  # Pure polity_code availability and reshape match legacy area_code runs
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2010L, "ESP-1800-2025", 2106L,          1000,
    2010L, "ESP-1800-2025", 2591L,          1000
  )
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2010L, 203L,       2106L,          1000,
    2010L, 203L,       2591L,          1000
  )
  avail_pol <- whep:::.build_feed_avail_national(
    cbs_pol,
    residue_kgdm = kgdm_pol
  )
  avail_area <- whep:::.build_feed_avail_national(
    cbs_area,
    residue_kgdm = kgdm_pol
  )
  testthat::expect_equal(avail_pol$avail_dm_t, avail_area$avail_dm_t)

  res_intake_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed_group, ~intake_dm_t,
    2010L, "ESP-1800-2025", 2106L,          "residues",  45
  )
  item_kgdm <- tibble::tibble(item_cbs_code = 2106L, product_kgdm_kgfm = 0.9)
  fresh_pol <- whep:::.intake_to_fresh_matter(
    res_intake_pol,
    item_kgdm,
    kgdm_pol
  )
  testthat::expect_false("area_code" %in% names(fresh_pol))
  expected_dm <- kgdm_pol$residue_kgdm_kgfm[kgdm_pol$item_cbs_code == 2106L]
  testthat::expect_equal(fresh_pol$intake, 45 / expected_dm)

  # All-NA unresolved polity_code rows return zero-row native schema cleanly
  na_res <- dplyr::mutate(res_pol, polity_code = NA_character_)
  empty_na <- whep:::.residue_feed_kgdm(na_res)
  testthat::expect_identical(nrow(empty_na), 0L)
  testthat::expect_true("polity_code" %in% names(empty_na))
  testthat::expect_false("area_code" %in% names(empty_na))
})

# whep#1608: bilateral origin-weighted residue dry matter, re-exports,
# unresolved policy, provenance and conservation invariants.

testthat::test_that("build_origin_residue_kgdm resolves domestic, imported-only and mixed origins", {
  testthat::skip_if_not_installed("pointblank")
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "FRA-1800-2025", 2105L,          10000,       0,       2000,
    2015L, "THA-1800-2025", 2105L,          8000,        0,       1500,
    2015L, "SGP-1965-2025", 2105L,          0,           1000,    600,
    2015L, "BHR-1800-2025", 2105L,          200,         800,     500
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.870,
    2015L, "THA-1800-2025", 2105L,          0.910,
    2015L, "BHR-1800-2025", 2105L,          0.900
  )
  bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       300,
    2015L, 2105L,          "THA-1800-2025",       "SGP-1965-2025",       700,
    2015L, 2105L,          "FRA-1800-2025",       "BHR-1800-2025",       800
  )

  out <- whep::build_origin_residue_kgdm(
    cbs = cbs,
    domestic_kgdm = dom,
    bilateral_trade = bt,
    unresolved_policy = "abort"
  )

  pointblank::expect_col_exists(
    out,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "residue_kgdm_kgfm",
      "method_residue_dm",
      "domestic_share",
      "import_share",
      "domestic_kgdm_kgfm",
      "import_kgdm_kgfm",
      "bilateral_import_t",
      "bilateral_direct_t",
      "bilateral_reexport_t",
      "bilateral_resolved_share",
      "feed_fm_t",
      "feed_dm_t"
    )
  )
  pointblank::expect_col_vals_in_set(
    out,
    "method_residue_dm",
    c("domestic_mix", "import_origin_mix", "mixed_origin_mix")
  )
  pointblank::expect_col_vals_between(
    out,
    "residue_kgdm_kgfm",
    left = 0,
    right = 1,
    inclusive = c(FALSE, TRUE)
  )

  # Pure domestic: domestic_share == 1, own mix
  fra <- out[out$polity_code == "FRA-1800-2025", ]
  testthat::expect_identical(fra$method_residue_dm, "domestic_mix")
  testthat::expect_equal(fra$domestic_share, 1)
  testthat::expect_equal(fra$import_share, 0)
  testthat::expect_equal(fra$residue_kgdm_kgfm, 0.870)

  # Sub-1e-12 IEEE-754 balancing dust on import stays pure domestic_mix
  dust_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "FRA-1800-2025", 2105L,          1e8,         1e-8,    2e7
  )
  dust_out <- whep::build_origin_residue_kgdm(
    cbs = dust_cbs,
    domestic_kgdm = dom,
    bilateral_trade = NULL,
    unresolved_policy = "abort"
  )
  testthat::expect_identical(dust_out$method_residue_dm, "domestic_mix")
  testthat::expect_equal(dust_out$domestic_share, 1)
  testthat::expect_equal(dust_out$import_share, 0)
  testthat::expect_equal(dust_out$residue_kgdm_kgfm, 0.870)

  # Imported-only: weighted average of FRA (300 @ 0.87) + THA (700 @ 0.91)
  sgp <- out[out$polity_code == "SGP-1965-2025", ]
  expected_sgp <- (300 * 0.870 + 700 * 0.910) / 1000
  testthat::expect_identical(sgp$method_residue_dm, "import_origin_mix")
  testthat::expect_equal(sgp$domestic_share, 0)
  testthat::expect_equal(sgp$import_share, 1)
  testthat::expect_equal(sgp$residue_kgdm_kgfm, expected_sgp)
  testthat::expect_equal(sgp$bilateral_resolved_share, 1)

  # Mixed-origin: 20% domestic (0.90) + 80% imported from FRA (0.87)
  bhr <- out[out$polity_code == "BHR-1800-2025", ]
  expected_bhr <- 0.2 * 0.900 + 0.8 * 0.870
  testthat::expect_identical(bhr$method_residue_dm, "mixed_origin_mix")
  testthat::expect_equal(bhr$domestic_share, 0.2)
  testthat::expect_equal(bhr$import_share, 0.8)
  testthat::expect_equal(bhr$residue_kgdm_kgfm, expected_bhr)

  # Strict dry-matter conservation across all rows
  testthat::expect_equal(
    sum(out$feed_dm_t),
    sum(out$feed_fm_t * out$residue_kgdm_kgfm)
  )
  testthat::expect_equal(out$domestic_share + out$import_share, rep(1, 4L))
})

testthat::test_that("build_origin_residue_kgdm resolves one-hop re-exports and blocks cycles", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2018L, "SGP-1965-2025", 2105L,          0,           400,     200,
    2018L, "BRN-1800-2025", 2105L,          0,           100,     80,
    2018L, "HKG-1898-2025", 2105L,          0,           50,      30,
    2018L, "MAC-1800-2025", 2105L,          0,           40,      25
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2018L, "THA-1800-2025", 2105L,          0.910
  )
  bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    # Direct producer -> SGP (300 t) + unresolved HKG -> SGP (100 t)
    2018L, 2105L,          "THA-1800-2025",       "SGP-1965-2025",       300,
    2018L, 2105L,          "HKG-1898-2025",       "SGP-1965-2025",       100,
    # One-hop re-export: SGP (no domestic mix) -> BRN
    2018L, 2105L,          "SGP-1965-2025",       "BRN-1800-2025",       100,
    # Pure non-producer 2-cycle: HKG <-> MAC (neither has domestic production)
    2018L, 2105L,          "HKG-1898-2025",       "MAC-1800-2025",       40,
    2018L, 2105L,          "MAC-1800-2025",       "HKG-1898-2025",       50
  )

  out_na <- whep::build_origin_residue_kgdm(
    cbs = cbs,
    domestic_kgdm = dom,
    bilateral_trade = bt,
    unresolved_policy = "na"
  )

  # SGP gets direct THA mix (0.91) with 75% bilateral resolution visibility
  sgp <- out_na[out_na$polity_code == "SGP-1965-2025", ]
  testthat::expect_identical(sgp$method_residue_dm, "import_origin_mix")
  testthat::expect_equal(sgp$residue_kgdm_kgfm, 0.910)
  testthat::expect_equal(sgp$bilateral_direct_t, 300)
  testthat::expect_equal(sgp$bilateral_reexport_t, 0)
  testthat::expect_equal(sgp$bilateral_resolved_share, 0.75)

  # BRN resolves 1-hop through entrepot SGP to THA's 0.91
  brn <- out_na[out_na$polity_code == "BRN-1800-2025", ]
  testthat::expect_identical(brn$method_residue_dm, "import_origin_mix")
  testthat::expect_equal(brn$residue_kgdm_kgfm, 0.910)
  testthat::expect_equal(brn$bilateral_direct_t, 0)
  testthat::expect_equal(brn$bilateral_reexport_t, 100)
  testthat::expect_equal(brn$bilateral_resolved_share, 1)

  # Non-producer cycle HKG <-> MAC stays cleanly unresolved without looping
  cyc <- out_na[out_na$polity_code %in% c("HKG-1898-2025", "MAC-1800-2025"), ]
  testthat::expect_identical(
    cyc$method_residue_dm,
    c("unresolved_na", "unresolved_na")
  )
  testthat::expect_true(all(is.na(cyc$residue_kgdm_kgfm)))
  testthat::expect_equal(cyc$bilateral_resolved_share, c(0, 0))
})

testthat::test_that("build_origin_residue_kgdm enforces all three unresolved_policy modes", {
  # Mirrors pre-1986 Singapore polity transitions + mixed polity without bilateral data
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    1962L, "SGP-1946-1963", 2105L,          0,           1408,    1159,
    1963L, "SGP-1963-1965", 2105L,          0,           1040,    768,
    1963L, "CHE-1800-2025", 2105L,          800,         200,     100
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    1963L, "CHE-1800-2025", 2105L,          0.870
  )
  item_ref <- tibble::tibble(item_cbs_code = 2105L, product_kgdm_kgfm = 0.876)

  # 1. "abort" fails loudly naming year-aware polity keys
  err <- testthat::expect_error(
    whep::build_origin_residue_kgdm(
      cbs = cbs,
      domestic_kgdm = dom,
      bilateral_trade = NULL,
      item_kgdm = item_ref,
      unresolved_policy = "abort"
    ),
    class = "whep_unresolved_residue_dm"
  )
  msg <- conditionMessage(err)
  testthat::expect_true(grepl("SGP-1946-1963", msg, fixed = TRUE))
  testthat::expect_true(grepl("SGP-1963-1965", msg, fixed = TRUE))
  testthat::expect_true(grepl("CHE-1800-2025", msg, fixed = TRUE))

  # 2. "na" keeps NA_real_ and stamps unresolved_na without warning
  out_na <- testthat::expect_no_warning(
    whep::build_origin_residue_kgdm(
      cbs = cbs,
      domestic_kgdm = dom,
      bilateral_trade = NULL,
      item_kgdm = item_ref,
      unresolved_policy = "na"
    )
  )
  testthat::expect_true(all(is.na(out_na$residue_kgdm_kgfm)))
  testthat::expect_true(all(is.na(out_na$feed_dm_t)))
  testthat::expect_true(all(out_na$method_residue_dm == "unresolved_na"))

  # 3. "item_fallback" warns with classed warning and falls back cleanly
  testthat::expect_warning(
    out_fb <- whep::build_origin_residue_kgdm(
      cbs = cbs,
      domestic_kgdm = dom,
      bilateral_trade = NULL,
      item_kgdm = item_ref,
      unresolved_policy = "item_fallback"
    ),
    class = "whep_unresolved_residue_dm_fallback"
  )
  testthat::expect_true(all(out_fb$method_residue_dm == "item_fallback"))
  sgp_rows <- out_fb[grepl("^SGP-", out_fb$polity_code), ]
  testthat::expect_equal(sgp_rows$residue_kgdm_kgfm, c(0.876, 0.876))
  che_row <- out_fb[out_fb$polity_code == "CHE-1800-2025", ]
  testthat::expect_equal(che_row$residue_kgdm_kgfm, 0.8 * 0.870 + 0.2 * 0.876)
  testthat::expect_equal(
    sum(out_fb$feed_dm_t),
    sum(out_fb$feed_fm_t * out_fb$residue_kgdm_kgfm)
  )
})

testthat::test_that("build_origin_residue_kgdm accepts bilateral_trade pin schema with export preference", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import,
    2015L, "SGP-1965-2025", 2105L,          0,           500
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.870,
    2015L, "THA-1800-2025", 2105L,          0.910
  )
  bt_pin <- tibble::tribble(
    ~year, ~item_cbs_code, ~reporting_polity_code, ~partner_polity_code, ~element, ~unit,      ~value,
    # Exporter FRA reports 400 t -> SGP; mirror import by SGP reports 100 t (export wins)
    2015L, 2105L,          "FRA-1800-2025",        "SGP-1965-2025",      "export", "tonnes",   400,
    2015L, 2105L,          "SGP-1965-2025",        "FRA-1800-2025",      "import", "tonnes",   100,
    # Import-only report from THA (no exporter mirror -> kept)
    2015L, 2105L,          "SGP-1965-2025",        "THA-1800-2025",      "import", "tonnes",   100,
    # Non-mass row and self-loop must be ignored
    2015L, 2105L,          "THA-1800-2025",        "SGP-1965-2025",      "export", "1000 US$", 9999,
    2015L, 2105L,          "SGP-1965-2025",        "SGP-1965-2025",      "export", "tonnes",   500
  )

  out <- whep::build_origin_residue_kgdm(
    cbs = cbs,
    domestic_kgdm = dom,
    bilateral_trade = bt_pin,
    unresolved_policy = "abort"
  )

  expected <- (400 * 0.870 + 100 * 0.910) / 500
  testthat::expect_equal(out$residue_kgdm_kgfm, expected)
  testthat::expect_equal(out$bilateral_import_t, 500)
  testthat::expect_true(is.na(out$feed_fm_t))
  testthat::expect_true(is.na(out$feed_dm_t))
})

testthat::test_that("build_origin_residue_kgdm handles empty inputs and validates boundaries", {
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    production = numeric(),
    import = numeric(),
    feed = numeric()
  )
  empty_dom <- whep:::.empty_residue_kgdm()
  out_empty <- whep::build_origin_residue_kgdm(empty_cbs, empty_dom)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_true("method_residue_dm" %in% names(out_empty))

  # Zero-feed CBS rows are ignored when `feed` column is supplied
  zero_feed_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "ESP-1800-2025", 2106L,          500,         0,       0
  )
  out_zf <- whep::build_origin_residue_kgdm(
    zero_feed_cbs,
    empty_dom,
    unresolved_policy = "abort"
  )
  testthat::expect_identical(nrow(out_zf), 0L)

  # Negative supply aborts
  neg_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import,
    2015L, "ESP-1800-2025", 2105L,          -10,         0
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(neg_cbs, empty_dom),
    class = "whep_invalid_residue_supply"
  )

  # Out-of-bounds domestic DM content aborts
  ok_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import,
    2015L, "ESP-1800-2025", 2105L,          100,         0
  )
  bad_dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "ESP-1800-2025", 2105L,          1.25
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, bad_dom),
    class = "whep_invalid_residue_kgdm"
  )

  # Bilateral table without polity columns (e.g. country names only) aborts
  bad_bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_name, ~importer_name, ~value,
    2015L, 2105L,          "France",       "Singapore",    100
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      empty_dom,
      bilateral_trade = bad_bt
    ),
    class = "whep_invalid_bilateral_trade"
  )
})

testthat::test_that(".apply_residue_kgdm supports opt-in policy and provenance while preserving defaults", {
  x <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed, ~product_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          1000,  0.876,
    2015L, "SGP-1965-2025", 2105L,          300,   0.876,
    2015L, "SGP-1965-2025", 2591L,          200,   0.900
  )
  kgdm <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm, ~method_residue_dm,
    2015L, "FRA-1800-2025", 2105L,          0.870,              "domestic_mix"
  )

  # Default call preserves exact schema (no method_residue_dm added) and classed warning
  testthat::expect_warning(
    out_def <- whep:::.apply_residue_kgdm(x, kgdm, mass_col = "feed"),
    class = "whep_unresolved_residue_dm_fallback"
  )
  testthat::expect_identical(names(out_def), names(x))
  testthat::expect_equal(out_def$product_kgdm_kgfm, c(0.870, 0.876, 0.900))

  # Opt-in abort fails loudly on unmatched residue row
  testthat::expect_error(
    whep:::.apply_residue_kgdm(x, kgdm, unresolved_policy = "abort"),
    class = "whep_unresolved_residue_dm"
  )

  # Opt-in na + provenance marks unmatched residue NA while leaving non-residue intact
  out_na <- testthat::expect_no_warning(
    whep:::.apply_residue_kgdm(
      x,
      kgdm,
      mass_col = "feed",
      unresolved_policy = "na",
      add_provenance = TRUE
    )
  )
  testthat::expect_equal(out_na$product_kgdm_kgfm, c(0.870, NA_real_, 0.900))
  testthat::expect_identical(
    out_na$method_residue_dm,
    c("domestic_mix", "unresolved_na", NA_character_)
  )

  # build_origin_residue_kgdm() plugs directly into feed availability and reshape
  cbs_full <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "FRA-1800-2025", 2105L,          5000,        0,       1000,
    2015L, "SGP-1965-2025", 2105L,          0,           500,     300
  )
  bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       500
  )
  origin_kgdm <- whep::build_origin_residue_kgdm(
    cbs = cbs_full,
    domestic_kgdm = kgdm,
    bilateral_trade = bt,
    unresolved_policy = "abort"
  )
  avail <- testthat::expect_no_warning(
    whep:::.build_feed_avail_national(cbs_full, residue_kgdm = origin_kgdm)
  )
  sgp_avail <- avail[avail$territory == "SGP-1965-2025", ]
  testthat::expect_equal(sgp_avail$avail_dm_t, 300 * 0.9 * 0.870)

  intake_res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed_group, ~intake_dm_t,
    2015L, "SGP-1965-2025", 2105L,          "residues",  sgp_avail$avail_dm_t
  )
  item_kgdm <- tibble::tibble(item_cbs_code = 2105L, product_kgdm_kgfm = 0.876)
  fresh <- whep:::.intake_to_fresh_matter(intake_res, item_kgdm, origin_kgdm)
  testthat::expect_equal(fresh$intake, 300 * 0.9)
  testthat::expect_equal(fresh$intake_dry_matter, sgp_avail$avail_dm_t)
})

testthat::test_that("residue dry-matter helpers preserve restricted provenance and fast no-residue path", {
  cbs_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed, ~data_access,
      2015L, "FRA-1800-2025", 2105L,          5000,        0,       1000,  "restricted"
    )
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.870
  )
  orig_r <- whep::build_origin_residue_kgdm(
    cbs_r,
    dom,
    unresolved_policy = "abort"
  )
  testthat::expect_identical(whep::whep_data_access(orig_r), "restricted")

  res_r <- whep::whep_carry_access(
    dplyr::mutate(.residue_dm_fixture(), data_access = "restricted")
  )
  feed_r <- whep:::.residue_feed_kgdm(res_r)
  testthat::expect_identical(whep::whep_data_access(feed_r), "restricted")

  # .apply_residue_kgdm fast path when x carries no residue items
  no_res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~product_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2591L,          0.900
  )
  applied <- whep:::.apply_residue_kgdm(
    no_res,
    orig_r,
    add_provenance = TRUE
  )
  testthat::expect_identical(whep::whep_data_access(applied), "restricted")
  testthat::expect_identical(applied$product_kgdm_kgfm, 0.900)
  testthat::expect_true(is.na(applied$method_residue_dm))

  # Duplicate keys in residue_kgdm abort loudly
  dup_kgdm <- dplyr::bind_rows(dom, dom)
  x_res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~product_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.876
  )
  testthat::expect_error(
    whep:::.apply_residue_kgdm(x_res, dup_kgdm),
    class = "whep_duplicate_residue_kgdm"
  )
  testthat::expect_error(
    whep:::.apply_residue_kgdm(x_res, dup_kgdm),
    class = "dplyr_error_join_relationship_many_to_one"
  )
})

# ---- Expanded coverage: residue_dry_matter.R edge cases & invariants ---------

testthat::test_that(".residue_feed_kgdm handles reporting_polity_code, custom items, and edge inputs", {
  base_res <- .residue_dm_fixture() |>
    dplyr::mutate(reporting_polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  ref <- whep:::.residue_feed_kgdm(.residue_dm_fixture())

  # reporting_polity_code resolves identically to polity_code / area_code.
  got_rpc <- whep:::.residue_feed_kgdm(base_res)
  testthat::expect_equal(got_rpc, ref)

  # All-NA reporting_polity_code returns clean 0-row native schema.
  na_rpc <- dplyr::mutate(base_res, reporting_polity_code = NA_character_)
  out_na_rpc <- whep:::.residue_feed_kgdm(na_rpc)
  testthat::expect_identical(nrow(out_na_rpc), 0L)
  testthat::expect_identical(
    names(out_na_rpc),
    c("year", "polity_code", "item_cbs_code", "residue_kgdm_kgfm")
  )

  # Missing all territorial keys aborts loudly with whep_missing_polity_key.
  no_key <- dplyr::select(base_res, -"reporting_polity_code")
  testthat::expect_error(
    whep:::.residue_feed_kgdm(no_key),
    class = "whep_missing_polity_key"
  )

  # Custom feed_items restricts strictly to requested CBS item codes.
  straw_only <- whep:::.residue_feed_kgdm(base_res, feed_items = 2105L)
  testthat::expect_identical(straw_only$item_cbs_code, 2105L)
  testthat::expect_equal(straw_only$residue_kgdm_kgfm, 433 / 500)

  # Zero-row and all-zero-mass inputs preserve schema and restricted access.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  zero_val <- whep::whep_carry_access(
    dplyr::mutate(base_res, value = 0, value_dm = 0),
    tag
  )
  out_zv <- whep:::.residue_feed_kgdm(zero_val)
  testthat::expect_identical(nrow(out_zv), 0L)
  testthat::expect_identical(whep::whep_data_access(out_zv), "restricted")

  empty_res <- whep::whep_carry_access(base_res[0L, ], tag)
  out_empty <- whep:::.residue_feed_kgdm(empty_res)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")

  # Multi-polity convex-combination bound and dry-matter mass conservation.
  multi <- dplyr::bind_rows(
    dplyr::mutate(base_res, polity_code = "ESP-1800-2025"),
    dplyr::mutate(
      base_res,
      year = 2011L,
      polity_code = "DEU-1990-2025",
      value_dm = c(200, 850, 450)
    )
  ) |>
    dplyr::select(-"reporting_polity_code")
  out_multi <- whep:::.residue_feed_kgdm(multi)
  testthat::expect_identical(nrow(out_multi), 4L)
  testthat::expect_true(all(
    out_multi$residue_kgdm_kgfm > 0 & out_multi$residue_kgdm_kgfm <= 1
  ))

  # Group with an NA value_dm drops cleanly instead of biasing the mix.
  na_dm <- dplyr::mutate(
    base_res,
    value_dm = ifelse(
      .data$item_cbs_code_crop == 2547L,
      NA_real_,
      .data$value_dm
    )
  )
  out_na_dm <- whep:::.residue_feed_kgdm(na_dm)
  testthat::expect_identical(out_na_dm$item_cbs_code, 2105L)
})

testthat::test_that("build_origin_residue_kgdm validates all input boundaries and error classes", {
  ok_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "FRA-1800-2025", 2105L,          1000,        0,       200
  )
  ok_dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.870
  )

  # feed_items validation: non-numeric, empty, all-NA abort; duplicates dedup.
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, ok_dom, feed_items = "2105")
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, ok_dom, feed_items = integer())
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, ok_dom, feed_items = NA_integer_)
  )
  dedup_out <- whep::build_origin_residue_kgdm(
    ok_cbs,
    ok_dom,
    feed_items = c(2105L, 2105L)
  )
  testthat::expect_identical(nrow(dedup_out), 1L)

  # cbs boundary validation: non-df, missing cols, negative import/feed, dups.
  testthat::expect_error(
    whep::build_origin_residue_kgdm("not_a_df", ok_dom),
    class = "whep_invalid_residue_supply"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(dplyr::select(ok_cbs, -"import"), ok_dom),
    class = "whep_invalid_residue_supply"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      dplyr::mutate(ok_cbs, import = -1),
      ok_dom
    ),
    class = "whep_invalid_residue_supply"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      dplyr::mutate(ok_cbs, feed = -5),
      ok_dom
    ),
    class = "whep_invalid_residue_supply"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(dplyr::bind_rows(ok_cbs, ok_cbs), ok_dom),
    class = "whep_duplicate_residue_cbs"
  )

  # domestic_kgdm validation: non-df, missing col, 0 boundary, Inf, duplicates;
  # exact 1.0 boundary is valid and NA value rows are dropped cleanly.
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, "not_a_df"),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      dplyr::select(ok_dom, -"residue_kgdm_kgfm")
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      dplyr::mutate(ok_dom, residue_kgdm_kgfm = 0)
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      dplyr::mutate(ok_dom, residue_kgdm_kgfm = Inf)
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, dplyr::bind_rows(ok_dom, ok_dom)),
    class = "whep_duplicate_residue_kgdm"
  )
  one_out <- whep::build_origin_residue_kgdm(
    ok_cbs,
    dplyr::mutate(ok_dom, residue_kgdm_kgfm = 1.0),
    unresolved_policy = "abort"
  )
  testthat::expect_equal(one_out$residue_kgdm_kgfm, 1.0)
  na_dom_out <- whep::build_origin_residue_kgdm(
    ok_cbs,
    dplyr::mutate(ok_dom, residue_kgdm_kgfm = NA_real_),
    unresolved_policy = "na"
  )
  testthat::expect_identical(na_dom_out$method_residue_dm, "unresolved_na")

  # item_kgdm validation: non-df, missing col, out-of-bounds, duplicates, and
  # missing item coefficient under item_fallback.
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, ok_dom, item_kgdm = list()),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      item_kgdm = tibble::tibble(item_cbs_code = 2105L)
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      item_kgdm = tibble::tibble(item_cbs_code = 2105L, product_kgdm_kgfm = 0)
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      item_kgdm = tibble::tibble(
        item_cbs_code = c(2105L, 2105L),
        product_kgdm_kgfm = c(0.85, 0.86)
      )
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      whep:::.empty_residue_kgdm(),
      item_kgdm = tibble::tibble(
        item_cbs_code = 2106L,
        product_kgdm_kgfm = 0.90
      ),
      unresolved_policy = "item_fallback"
    ),
    class = "whep_unresolved_residue_dm"
  )

  # bilateral_trade validation: non-df, missing cols, negative flow.
  testthat::expect_error(
    whep::build_origin_residue_kgdm(ok_cbs, ok_dom, bilateral_trade = 123),
    class = "whep_invalid_bilateral_trade"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      bilateral_trade = tibble::tibble(year = 2015L, item_cbs_code = 2105L)
    ),
    class = "whep_invalid_bilateral_trade"
  )
  bad_neg_bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_polity_code, ~to_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",   "SGP-1965-2025", -10
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      bilateral_trade = bad_neg_bt
    ),
    class = "whep_invalid_bilateral_trade"
  )
})

testthat::test_that("build_origin_residue_kgdm supports from/to edges, pin variants, and 1-hop cutoff", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "SGP-1965-2025", 2105L,          0,           500,     300,
    2015L, "BRN-1800-2025", 2105L,          0,           200,     100,
    2015L, "MDV-1965-2025", 2105L,          0,           100,      50
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.800,
    2015L, "THA-1800-2025", 2105L,          0.900
  )
  # Duplicate directed from/to edges sum; SGP re-exports weighted FRA+THA mix
  # one hop to BRN; 2-hop chain SGP -> BRN -> MDV does NOT propagate to MDV.
  bt_dir <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_polity_code, ~to_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",   "SGP-1965-2025", 100,
    2015L, 2105L,          "FRA-1800-2025",   "SGP-1965-2025", 100,
    2015L, 2105L,          "THA-1800-2025",   "SGP-1965-2025", 300,
    2015L, 2105L,          "SGP-1965-2025",   "BRN-1800-2025", 200,
    2015L, 2105L,          "BRN-1800-2025",   "MDV-1965-2025", 100
  )
  out <- whep::build_origin_residue_kgdm(
    cbs,
    dom,
    bilateral_trade = bt_dir,
    unresolved_policy = "na"
  )
  exp_mix <- (200 * 0.800 + 300 * 0.900) / 500
  sgp <- out[out$polity_code == "SGP-1965-2025", ]
  brn <- out[out$polity_code == "BRN-1800-2025", ]
  mdv <- out[out$polity_code == "MDV-1965-2025", ]
  testthat::expect_equal(sgp$residue_kgdm_kgfm, exp_mix)
  testthat::expect_equal(sgp$bilateral_direct_t, 500)
  testthat::expect_equal(brn$residue_kgdm_kgfm, exp_mix)
  testthat::expect_equal(brn$bilateral_reexport_t, 200)
  testthat::expect_identical(mdv$method_residue_dm, "unresolved_na")
  testthat::expect_true(is.na(mdv$residue_kgdm_kgfm))

  # Pin schema variants: export-only, import-only, fully shadowed import,
  # mixed-case/whitespace element, unit "T"/NA, and unknown element.
  cbs_sgp <- cbs[cbs$polity_code == "SGP-1965-2025", ]
  bt_exp_only <- tibble::tribble(
    ~year, ~item_cbs_code, ~reporting_polity_code, ~partner_polity_code, ~element,   ~unit, ~value,
    2015L, 2105L,          "FRA-1800-2025",        "SGP-1965-2025",      " Export ", "T",   500
  )
  out_exp <- whep::build_origin_residue_kgdm(
    cbs_sgp,
    dom,
    bilateral_trade = bt_exp_only,
    unresolved_policy = "abort"
  )
  testthat::expect_equal(out_exp$residue_kgdm_kgfm, 0.800)

  bt_imp_only <- tibble::tribble(
    ~year, ~item_cbs_code, ~reporting_polity_code, ~partner_polity_code, ~element, ~unit,        ~value,
    2015L, 2105L,          "SGP-1965-2025",        "THA-1800-2025",      "IMPORT", NA_character_, 500
  )
  out_imp <- whep::build_origin_residue_kgdm(
    cbs_sgp,
    dom,
    bilateral_trade = bt_imp_only,
    unresolved_policy = "abort"
  )
  testthat::expect_equal(out_imp$residue_kgdm_kgfm, 0.900)

  # Mirror import fully covered by export edge -> imp_only is 0 rows.
  bt_shadow <- tibble::tribble(
    ~year, ~item_cbs_code, ~reporting_polity_code, ~partner_polity_code, ~element, ~value,
    2015L, 2105L,          "FRA-1800-2025",        "SGP-1965-2025",      "export", 500,
    2015L, 2105L,          "SGP-1965-2025",        "FRA-1800-2025",      "import", 999
  )
  out_sh <- whep::build_origin_residue_kgdm(
    cbs_sgp,
    dom,
    bilateral_trade = bt_shadow,
    unresolved_policy = "abort"
  )
  testthat::expect_equal(out_sh$bilateral_import_t, 500)
  testthat::expect_equal(out_sh$residue_kgdm_kgfm, 0.800)

  # Non-trade element returns empty bilateral; empty domestic leaves resolved 0.
  bt_other <- tibble::tribble(
    ~year, ~item_cbs_code, ~reporting_polity_code, ~partner_polity_code, ~element,     ~value,
    2015L, 2105L,          "FRA-1800-2025",        "SGP-1965-2025",      "production", 500
  )
  out_oth <- whep::build_origin_residue_kgdm(
    cbs_sgp,
    dom,
    bilateral_trade = bt_other,
    unresolved_policy = "na"
  )
  testthat::expect_equal(out_oth$bilateral_import_t, 0)
  out_nodom <- whep::build_origin_residue_kgdm(
    cbs_sgp,
    whep:::.empty_residue_kgdm(),
    bilateral_trade = bt_exp_only,
    unresolved_policy = "na"
  )
  testthat::expect_equal(out_nodom$bilateral_resolved_share, 0)
  testthat::expect_true(is.na(out_nodom$import_kgdm_kgfm))
})

testthat::test_that("build_origin_residue_kgdm handles dust clamp, zero-supply, partial fallback, and truncation", {
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.860
  )
  bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       500,
    2015L, 2105L,          "FRA-1800-2025",       "BHR-1800-2025",       600
  )

  # Sub-1e-12 production dust on pure-import row clamps to pure import_origin_mix.
  dust_imp <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "SGP-1965-2025", 2105L,          1e-8,        1e8,     500
  )
  out_di <- whep::build_origin_residue_kgdm(
    dust_imp,
    dom,
    bilateral_trade = bt,
    unresolved_policy = "abort"
  )
  testthat::expect_identical(out_di$method_residue_dm, "import_origin_mix")
  testthat::expect_equal(out_di$domestic_share, 0)
  testthat::expect_equal(out_di$import_share, 1)
  testthat::expect_equal(out_di$residue_kgdm_kgfm, 0.860)

  # Zero-supply positive-feed row: uses domestic mix if present, else fallback.
  zero_sup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "FRA-1800-2025", 2105L,          0,           0,       50,
    2015L, "MDV-1965-2025", 2105L,          0,           0,       40
  )
  testthat::expect_warning(
    out_zs <- whep::build_origin_residue_kgdm(
      zero_sup,
      dom,
      unresolved_policy = "item_fallback"
    ),
    class = "whep_unresolved_residue_dm_fallback"
  )
  fra_zs <- out_zs[out_zs$polity_code == "FRA-1800-2025", ]
  mdv_zs <- out_zs[out_zs$polity_code == "MDV-1965-2025", ]
  straw_def <- whep:::.default_residue_item_kgdm()
  straw_kgdm <- straw_def$item_kgdm_kgfm[straw_def$item_cbs_code == 2105L]
  testthat::expect_equal(straw_kgdm, 0.8755)
  testthat::expect_identical(fra_zs$method_residue_dm, "domestic_mix")
  testthat::expect_equal(fra_zs$residue_kgdm_kgfm, 0.860)
  testthat::expect_identical(mdv_zs$method_residue_dm, "item_fallback")
  testthat::expect_equal(mdv_zs$residue_kgdm_kgfm, straw_kgdm)

  # Partially unresolved mixed row (missing domestic, known import) preserves
  # the traced import component and substitutes item fallback only for domestic.
  part_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import,
    2015L, "BHR-1800-2025", 2105L,          400,         600
  )
  testthat::expect_warning(
    out_part <- whep::build_origin_residue_kgdm(
      part_cbs,
      dom,
      bilateral_trade = bt,
      unresolved_policy = "item_fallback"
    ),
    "600 t imports"
  )
  testthat::expect_equal(
    out_part$residue_kgdm_kgfm,
    0.4 * straw_kgdm + 0.6 * 0.860
  )

  # > 10 unresolved rows truncate preview cleanly with "(2 more)".
  many_cbs <- tibble::tibble(
    year = 2015L,
    polity_code = sprintf("P%02d-1900-2025", seq_len(12L)),
    item_cbs_code = 2105L,
    production = 0,
    import = 100
  )
  err <- testthat::expect_error(
    whep::build_origin_residue_kgdm(
      many_cbs,
      dom,
      unresolved_policy = "abort"
    ),
    class = "whep_unresolved_residue_dm"
  )
  testthat::expect_true(grepl("(2 more)", conditionMessage(err), fixed = TRUE))
})

testthat::test_that("build_origin_residue_kgdm carries access from all inputs and keeps data.table immutable", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "SGP-1965-2025", 2105L,          0,           500,     300
  )
  dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.870
  )
  bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       500
  )
  ik <- tibble::tibble(item_cbs_code = 2105L, product_kgdm_kgfm = 0.876)

  # Each non-cbs input propagates restricted provenance independently.
  out_dom_r <- whep::build_origin_residue_kgdm(
    cbs,
    whep::whep_carry_access(dom, tag),
    bilateral_trade = bt,
    item_kgdm = ik
  )
  out_bt_r <- whep::build_origin_residue_kgdm(
    cbs,
    dom,
    bilateral_trade = whep::whep_carry_access(bt, tag),
    item_kgdm = ik
  )
  out_ik_r <- whep::build_origin_residue_kgdm(
    cbs,
    dom,
    bilateral_trade = bt,
    item_kgdm = whep::whep_carry_access(ik, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out_dom_r), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_bt_r), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_ik_r), "restricted")

  # Zero-row early return also preserves restricted provenance.
  out_empty_r <- whep::build_origin_residue_kgdm(
    cbs[0L, ],
    whep::whep_carry_access(dom, tag)
  )
  testthat::expect_identical(nrow(out_empty_r), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty_r), "restricted")

  # data.table inputs are never mutated in place.
  cbs_dt <- data.table::as.data.table(cbs)
  dom_dt <- data.table::as.data.table(dom)
  bt_dt <- data.table::as.data.table(bt)
  cbs_snap <- data.table::copy(cbs_dt)
  dom_snap <- data.table::copy(dom_dt)
  bt_snap <- data.table::copy(bt_dt)
  res_dt <- whep::build_origin_residue_kgdm(
    cbs_dt,
    dom_dt,
    bilateral_trade = bt_dt,
    unresolved_policy = "abort"
  )
  testthat::expect_identical(cbs_dt, cbs_snap)
  testthat::expect_identical(dom_dt, dom_snap)
  testthat::expect_identical(bt_dt, bt_snap)
  testthat::expect_equal(res_dt$residue_kgdm_kgfm, 0.870)
})

testthat::test_that(".apply_residue_kgdm and .warn_residue_kgdm_gap cover edge branches", {
  x <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed, ~product_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          1000,  0.876,
    2015L, "SGP-1965-2025", 2105L,           300,  0.876,
    2015L, NA_character_,   2106L,           100,  0.900
  )
  kgdm_nometh <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.850
  )

  # NULL residue_kgdm returns x identically.
  testthat::expect_identical(whep:::.apply_residue_kgdm(x, NULL), x)

  # mass_col = NULL under item_fallback does not warn; missing method column
  # defaults matched rows to "domestic_mix" and gaps (including NA polity) to
  # "item_fallback".
  out_quiet <- testthat::expect_no_warning(
    whep:::.apply_residue_kgdm(
      x,
      kgdm_nometh,
      mass_col = NULL,
      add_provenance = TRUE
    )
  )
  testthat::expect_equal(out_quiet$product_kgdm_kgfm, c(0.850, 0.876, 0.900))
  testthat::expect_identical(
    out_quiet$method_residue_dm,
    c("domestic_mix", "item_fallback", "item_fallback")
  )

  # Custom feed_items restricts updates strictly to 2106L.
  out_custom <- testthat::expect_no_warning(
    whep:::.apply_residue_kgdm(
      x,
      kgdm_nometh,
      feed_items = 2106L,
      add_provenance = TRUE
    )
  )
  testthat::expect_equal(out_custom$product_kgdm_kgfm[1L], 0.876)
  testthat::expect_true(is.na(out_custom$method_residue_dm[1L]))
  testthat::expect_identical(out_custom$method_residue_dm[3L], "item_fallback")

  # 0-row x with add_provenance = TRUE keeps schema and carries access.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  out_zero <- whep:::.apply_residue_kgdm(
    x[0L, ],
    whep::whep_carry_access(kgdm_nometh, tag),
    add_provenance = TRUE
  )
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_true("method_residue_dm" %in% names(out_zero))
  testthat::expect_identical(whep::whep_data_access(out_zero), "restricted")

  # data.table input to .apply_residue_kgdm is not mutated in place.
  x_dt <- data.table::as.data.table(x[1L, ])
  snap_dt <- data.table::copy(x_dt)
  out_dt <- whep:::.apply_residue_kgdm(x_dt, kgdm_nometh)
  testthat::expect_identical(x_dt, snap_dt)
  testthat::expect_equal(out_dt$product_kgdm_kgfm, 0.850)

  # .warn_residue_kgdm_gap warns on uncovered residue rows and stays silent
  # when all residue rows are covered.
  gap_df <- tibble::tribble(
    ~.item_cbs_code, ~residue_kgdm_kgfm, ~feed,
    2105L,           NA_real_,           120,
    2106L,           0.50,               200
  )
  testthat::expect_warning(
    whep:::.warn_residue_kgdm_gap(gap_df, mass_col = "feed"),
    class = "whep_unresolved_residue_dm_fallback"
  )
  ok_df <- dplyr::mutate(gap_df, residue_kgdm_kgfm = 0.85)
  testthat::expect_no_warning(
    whep:::.warn_residue_kgdm_gap(ok_df, mass_col = "feed")
  )
})

# ---- Regression guards: non-finite inputs, DM ratio bounds & DT hygiene -----

testthat::test_that("build_origin_residue_kgdm rejects non-finite supply and trade flows and preserves types", {
  ok_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "SGP-1965-2025", 2105L,          0,           500,     300
  )
  ok_dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.870
  )
  ok_bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       500
  )

  # Inf / -Inf / NaN in cbs production, import, or feed must abort loudly and
  # never bypass unresolved_policy = "abort" or coerce outputs to <lgl> NA.
  for (bad_val in c(Inf, -Inf, NaN)) {
    for (col in c("production", "import", "feed")) {
      bad_cbs <- ok_cbs
      bad_cbs[[col]] <- bad_val
      testthat::expect_error(
        whep::build_origin_residue_kgdm(
          bad_cbs,
          ok_dom,
          unresolved_policy = "abort"
        ),
        class = "whep_invalid_residue_supply"
      )
    }
  }

  # Finite float64 sum overflow (production + import == Inf) must preserve
  # valid shares summing to 1 and typed output columns.
  ovf_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2015L, "FRA-1800-2025", 2105L,          1e308,       1e308,   100
  )
  ovf_bt <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "THA-1800-2025",       "FRA-1800-2025",       500
  )
  ovf_dom <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.860,
    2015L, "THA-1800-2025", 2105L,          0.900
  )
  ovf_out <- whep::build_origin_residue_kgdm(
    ovf_cbs,
    ovf_dom,
    bilateral_trade = ovf_bt,
    unresolved_policy = "abort"
  )
  testthat::expect_equal(ovf_out$domestic_share, 0.5)
  testthat::expect_equal(ovf_out$import_share, 0.5)
  testthat::expect_equal(ovf_out$residue_kgdm_kgfm, 0.880)
  testthat::expect_identical(ovf_out$method_residue_dm, "mixed_origin_mix")

  # Inf / -Inf / NaN in bilateral_trade$value (directed and pin schemas) and
  # summed overflow must abort loudly with whep_invalid_bilateral_trade.
  for (bad_val in c(Inf, -Inf, NaN)) {
    bad_bt <- dplyr::mutate(ok_bt, value = bad_val)
    testthat::expect_error(
      whep::build_origin_residue_kgdm(
        ok_cbs,
        ok_dom,
        bilateral_trade = bad_bt,
        unresolved_policy = "na"
      ),
      class = "whep_invalid_bilateral_trade"
    )
    bad_pin <- tibble::tribble(
      ~year, ~item_cbs_code, ~reporting_polity_code, ~partner_polity_code, ~element, ~value,
      2015L, 2105L,          "FRA-1800-2025",        "SGP-1965-2025",      "export", bad_val
    )
    testthat::expect_error(
      whep::build_origin_residue_kgdm(
        ok_cbs,
        ok_dom,
        bilateral_trade = bad_pin,
        unresolved_policy = "na"
      ),
      class = "whep_invalid_bilateral_trade"
    )
  }
  ovf_bt_dup <- tibble::tribble(
    ~year, ~item_cbs_code, ~exporter_polity_code, ~importer_polity_code, ~value,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       1e308,
    2015L, 2105L,          "FRA-1800-2025",       "SGP-1965-2025",       1e308
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      bilateral_trade = ovf_bt_dup,
      unresolved_policy = "na"
    ),
    class = "whep_invalid_bilateral_trade"
  )

  # NaN in domestic_kgdm or item_kgdm must abort (distinct from genuine NA).
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      dplyr::mutate(ok_dom, residue_kgdm_kgfm = NaN)
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      ok_cbs,
      ok_dom,
      item_kgdm = tibble::tibble(item_cbs_code = 2105L, product_kgdm_kgfm = NaN)
    ),
    class = "whep_invalid_residue_kgdm"
  )
})

testthat::test_that(".residue_feed_kgdm rejects non-finite, negative, zero-DM, and >1 DM-ratio inputs", {
  base_res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2010L, "ESP-1800-2025", 2511L,               2105L,                  500,    433
  )

  invalid_cases <- list(
    dm_gt_fm = dplyr::mutate(base_res, value_dm = 750),
    zero_fm_pos_dm = dplyr::mutate(base_res, value = 0, value_dm = 10),
    zero_dm_pos_fm = dplyr::mutate(base_res, value_dm = 0),
    neg_dm = dplyr::mutate(base_res, value_dm = -50),
    neg_fm = dplyr::mutate(base_res, value = -500, value_dm = -400),
    dm_inf = dplyr::mutate(base_res, value_dm = Inf),
    dm_ninf = dplyr::mutate(base_res, value_dm = -Inf),
    dm_nan = dplyr::mutate(base_res, value_dm = NaN),
    fm_inf = dplyr::mutate(base_res, value = Inf),
    fm_ninf = dplyr::mutate(base_res, value = -Inf),
    fm_nan = dplyr::mutate(base_res, value = NaN)
  )
  for (nm in names(invalid_cases)) {
    testthat::expect_error(
      whep:::.residue_feed_kgdm(invalid_cases[[nm]]),
      class = "whep_invalid_residue_kgdm",
      info = nm
    )
  }

  # Non-data.frame or missing value column aborts cleanly.
  testthat::expect_error(
    whep:::.residue_feed_kgdm(dplyr::select(base_res, -"value")),
    class = "whep_invalid_residue_kgdm"
  )

  # Legitimate boundary cases: value_dm == value stays strictly <= 1.0 (exact
  # 1.0 without IEEE-754 +1 ULP drift), and zero-flow rows alongside positive
  # crops do not abort or bias the ratio.
  exact_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2010L, "ESP-1800-2025", 2511L,               2105L,                  123.456, 123.456,
    2010L, "ESP-1800-2025", 2513L,               2105L,                  0,       0
  )
  out_one <- whep:::.residue_feed_kgdm(exact_one)
  testthat::expect_identical(nrow(out_one), 1L)
  testthat::expect_lte(out_one$residue_kgdm_kgfm, 1)
  testthat::expect_equal(out_one$residue_kgdm_kgfm, 1)
})

testthat::test_that(".apply_residue_kgdm validates bounds and strips data.table attributes", {
  x <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed, ~product_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          1000,  0.876
  )

  # Invalid residue_kgdm_kgfm values abort loudly; genuine NA remains a valid gap.
  for (bad_val in c(0, -0.5, 1.25, Inf, -Inf, NaN)) {
    bad_k <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
      2015L, "FRA-1800-2025", 2105L,          bad_val
    )
    testthat::expect_error(
      whep:::.apply_residue_kgdm(x, bad_k),
      class = "whep_invalid_residue_kgdm"
    )
  }
  na_k <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          NA_real_
  )
  out_na <- whep:::.apply_residue_kgdm(
    x,
    na_k,
    unresolved_policy = "na",
    add_provenance = TRUE
  )
  testthat::expect_true(is.na(out_na$product_kgdm_kgfm))
  testthat::expect_identical(out_na$method_residue_dm, "unresolved_na")

  # 0-row residue_kgdm without method_residue_dm keeps character provenance type.
  empty_k <- whep:::.empty_residue_kgdm()
  out_ek <- whep:::.apply_residue_kgdm(x, empty_k, add_provenance = TRUE)
  testthat::expect_identical(typeof(out_ek$method_residue_dm), "character")
  testthat::expect_identical(out_ek$method_residue_dm, "item_fallback")

  # data.table input returns a clean tibble (no .internal.selfref) while
  # preserving restricted provenance across all return branches.
  tag <- whep::whep_carry_access(
    tibble::tibble(k = 1, data_access = "restricted")
  )
  x_dt <- whep::whep_carry_access(data.table::as.data.table(x), tag)
  ok_k <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2015L, "FRA-1800-2025", 2105L,          0.850
  )
  out_dt <- whep:::.apply_residue_kgdm(x_dt, ok_k)
  testthat::expect_true(tibble::is_tibble(out_dt))
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_dt), "restricted")

  out_dt_null <- whep:::.apply_residue_kgdm(x_dt, NULL)
  testthat::expect_true(tibble::is_tibble(out_dt_null))
  testthat::expect_false(data.table::is.data.table(out_dt_null))
  testthat::expect_null(attr(out_dt_null, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_dt_null), "restricted")

  x_nores_dt <- whep::whep_carry_access(
    data.table::as.data.table(dplyr::mutate(x, item_cbs_code = 2591L)),
    tag
  )
  out_dt_nores <- whep:::.apply_residue_kgdm(x_nores_dt, ok_k)
  testthat::expect_true(tibble::is_tibble(out_dt_nores))
  testthat::expect_false(data.table::is.data.table(out_dt_nores))
  testthat::expect_null(attr(out_dt_nores, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_dt_nores), "restricted")
})
